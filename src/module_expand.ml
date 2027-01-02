open Expr

module StringSet = Set.Make (String)

let option_map f = function None -> None | Some x -> Some (f x)

(** Names, by the place they are in (see {!scoped_key}). *)
type symbols = {
  values : (string, string) Hashtbl.t;
  types : (string, string) Hashtbl.t;
  ctors : (string, string) Hashtbl.t;
  traits : (string, string) Hashtbl.t;
  methods : (string, string) Hashtbl.t;
      (** for a trait's full name and the name of a method, the method's full
          name; methods are among the [values] too *)
  own_methods : (string * string) list;
      (** in a trait or an impl, its methods and their full names *)
  modules : (string, string) Hashtbl.t;
      (** the full name of a module, for its path *)
  seen : symbols option;
      (** what is declared above the definition being expanded: a name does
          not hide another of a module around it, or of a used one, before *)
  file : string;  (** the imported file the definitions are in, or [""] *)
  pasted_at : (string list * string list) option;
      (** in a file whose public names are those of the place [P] where it is
          imported: [P], and the module that has its private names *)
  files : (string, string list) Hashtbl.t;  (** the module that a file is *)
  aliases : (string, string list) Hashtbl.t;
      (** the names of [import ... as], each for the file and place it is in *)
  exports : (string, (string * string, string) Hashtbl.t) Hashtbl.t;
      (** for the module that a file is, the full name for each kind and
          public name outside its modules *)
  privates : (string, string * string list) Hashtbl.t;
      (** for a kind and place, the file and module that know the name *)
  library : (string, unit) Hashtbl.t;  (** the prelude's modules that the program has not replaced *)
  in_files : symbols option;
      (** the names that the files that are modules see: no others of the
          program, and all those of the prelude *)
}

(** [like]: what it shares with other symbols of the same program. *)
let make_symbols ?seen ?in_files ?(like : symbols option) () =
  let shared get size = match like with Some l -> get l | None -> Hashtbl.create size in
  {
    values = Hashtbl.create 256;
    types = Hashtbl.create 256;
    ctors = Hashtbl.create 256;
    traits = Hashtbl.create 128;
    methods = Hashtbl.create 64;
    own_methods = [];
    modules = Hashtbl.create 128;
    seen;
    file = "";
    pasted_at = None;
    files = shared (fun l -> l.files) 16;
    aliases = shared (fun l -> l.aliases) 16;
    exports = (match like with Some l -> l.exports | None -> Hashtbl.create 16);
    privates = (match like with Some l -> l.privates | None -> Hashtbl.create 16);
    library = Hashtbl.create 16;
    in_files;
  }

(** The table for names of [kind]. *)
let table_of (sym : symbols) (kind : string) : (string, string) Hashtbl.t =
  match kind with
  | "value" -> sym.values
  | "constructor" -> sym.ctors
  | "type" -> sym.types
  | "module" -> sym.modules
  | _ -> sym.traits

let path_to_key (path : string list) : string = String.concat "." path

let scoped_key (path : string list) (name : string) : string =
  path_to_key path ^ "|" ^ name

let qualify (path : string list) (name : string) : string =
  if path = [] then name else String.concat "." (path @ [ name ])

let drop_last (path : string list) : string list =
  match List.rev path with [] -> [] | _ :: t -> List.rev t

let split_qualified_name (s : string) : string list =
  String.split_on_char '.' s |> List.filter (fun p -> p <> "")

let rec is_prefix (a : string list) (b : string list) : bool =
  match (a, b) with
  | [], _ -> true
  | x :: a, y :: b -> String.equal x y && is_prefix a b
  | _ -> false

(** Whether the definitions in [path] can use the name of [kind] at [key]. *)
let accessible (sym : symbols) (kind : string) (path : string list) (key : string) : bool =
  match Hashtbl.find_opt sym.privates (kind ^ "|" ^ key) with
  | None -> true
  | Some (file, owner) -> (
      String.equal file sym.file
      && (is_prefix owner path
         || match sym.pasted_at with Some (base, own) -> own = owner && is_prefix base path | None -> false))

let private_error (sym : symbols) (kind : string) (key : string) (name : string) : 'a =
  let place =
    match Hashtbl.find_opt sym.privates (kind ^ "|" ^ key) with
    | Some (file, ([] | [ _ ])) when file <> "" -> Filename.basename file
    | Some (_, []) -> "the main file"
    | Some (_, owner) -> "the module " ^ path_to_key owner
    | None -> "its module"
  in
  failwith (Printf.sprintf "forge: `%s` is private in %s" name place)

(** The place of the private names of [path]. *)
let private_path (sym : symbols) (path : string list) : string list =
  match sym.pasted_at with Some (base, own) when base = path -> own | _ -> path

let resolve_scoped (sym : symbols) ~(kind : string) (path : string list) (name : string) : string option =
  let tbl = table_of sym kind in
  let hidden = ref None in
  let at place =
    let key = scoped_key place name in
    match Hashtbl.find_opt tbl key with
    | None -> None
    | Some _ when not (accessible sym kind path key) ->
        hidden := Some key;
        None
    | Some fq -> (
        match sym.seen with
        | None -> Some fq
        | Some seen -> (
            match Hashtbl.find_opt (table_of seen kind) key with
            (* The name can be another file's before it is defined again. *)
            | Some above when not (String.starts_with ~prefix:"Prelude." fq) -> Some above
            | Some _ -> Some fq
            | None -> None))
  in
  let rec around place =
    let own = private_path sym place in
    match if own == place then None else at own with
    | Some fq -> Some fq
    | None -> (
        match at place with
        | Some fq -> Some fq
        | None -> if place = [] then None else around (drop_last place))
  in
  match (around path, !hidden) with
  (* Outside modules the full name is the name: it would be found later. *)
  | None, Some key when Hashtbl.find_opt tbl key = Some name -> private_error sym kind key name
  | found, _ -> found

(** From the module [from], the full path of the module [rest] in it. *)
let rec inner_module (sym : symbols) (path : string list) (from : string list) (rest : string list) :
    string list option =
  match rest with
  | [] -> Some from
  | name :: rest -> (
      let inner = path_to_key (from @ [ name ]) in
      match Hashtbl.find_opt sym.modules inner with
      | None -> None
      | Some _ when not (accessible sym "module" path inner) -> private_error sym "module" inner name
      | Some full -> inner_module sym path (split_qualified_name full) rest)

let alias_key (file : string) (place : string list) (name : string) : string =
  file ^ "|" ^ scoped_key place name

let find_module_path_from_scope (sym : symbols) (path : string list) (rel : string list) : string list option =
  let imported place =
    match rel with
    | name :: rest -> (
        match Hashtbl.find_opt sym.aliases (alias_key sym.file place name) with
        | Some m -> inner_module sym path m rest
        | None -> None)
    | [] -> None
  in
  let rec around place =
    let own = private_path sym place in
    match imported place with
    | Some m -> Some m
    | None -> (
        match if own == place then None else inner_module sym path own rel with
        | Some m -> Some m
        | None -> (
            match inner_module sym path place rel with
            | Some m -> Some m
            | None -> if place = [] then None else around (drop_last place)))
  in
  around path

(** The modules that [rel] can be, in the order in which they are looked at:
    the program's own, those in the used modules, and the prelude's or one
    that is only defined below. *)
let modules_named (sym : symbols) (path : string list) (uses : string list list) (rel : string list) :
    string list list list =
  let used = List.filter_map (fun u -> inner_module sym path u rel) uses |> List.sort_uniq compare in
  let first_choice m =
    (not (Hashtbl.mem sym.library (List.hd m)))
    && (match sym.seen with
       | None -> true
       | Some seen ->
           Hashtbl.mem seen.modules (path_to_key m)
           || is_prefix m path
           || Hashtbl.fold (fun _ f found -> found || is_prefix f m) sym.files false)
  in
  match find_module_path_from_scope sym path rel with
  | Some m when first_choice m -> [ [ m ]; used ]
  | Some m -> [ used; [ m ] ]
  | None -> [ used ]

let dedup_strings (xs : string list) : string list =
  List.sort_uniq String.compare xs

let resolve_from_uses_exn ~(kind : string) (name : string)
    (candidates : (string * string) list) : string option =
  match candidates with
  | [] -> None
  | [ (_, only) ] -> Some only
  | many ->
      let providers = many |> List.map fst |> dedup_strings in
      failwith
        ("forge: ambiguous " ^ kind ^ " '" ^ name ^ "' from use: "
       ^ String.concat ", " providers)

let resolve_unqualified_from_tbl (tbl : (string, string) Hashtbl.t)
    ~(kind : string) (sym : symbols) (path : string list)
    (uses : string list list)
    (name : string) : string option =
  match resolve_scoped sym ~kind path name with
  | Some fq -> Some fq
  | None ->
      let candidates =
        List.filter_map
          (fun use_path ->
            let key = scoped_key use_path name in
            match Hashtbl.find_opt tbl key with
            | Some fq when accessible sym kind path key -> Some (path_to_key use_path, fq)
            | _ -> None)
          uses
      in
      let uniq =
        candidates
        |> List.sort_uniq (fun (a1, v1) (a2, v2) ->
               let c = String.compare v1 v2 in
               if c <> 0 then c else String.compare a1 a2)
      in
      resolve_from_uses_exn ~kind name uniq

let resolve_qualified_from_tbl (tbl : (string, string) Hashtbl.t)
    ~(kind : string) (sym : symbols) (path : string list) (uses : string list list)
    (segments : string list) : string option =
  match List.rev segments with
  | [] | [ _ ] -> None
  | name :: rev_mod ->
      let module_segs = List.rev rev_mod in
      let hidden = ref None in
      let in_module mod_path =
        let key = scoped_key mod_path name in
        match Hashtbl.find_opt tbl key with
        | Some fq when accessible sym kind path key -> Some (path_to_key mod_path, fq)
        | Some _ ->
            hidden := Some key;
            None
        | None -> None
      in
      let candidates =
        List.map (List.filter_map in_module) (modules_named sym path uses module_segs)
        |> List.find_opt (fun found -> found <> [])
        |> Stdlib.Option.value ~default:[]
        |> List.sort_uniq (fun (a1, v1) (a2, v2) ->
               let c = String.compare v1 v2 in
               if c <> 0 then c else String.compare a1 a2)
      in
      (match (candidates, !hidden) with
      | [], Some key -> private_error sym kind key name
      | _ -> ());
      resolve_from_uses_exn ~kind (String.concat "." segments) candidates

(** The full name of a file's definition is not a name that other files can
    use: [name] stands for nothing if it starts as one. *)
let check_not_hidden (sym : symbols) ~(kind : string) (path : string list) (name : string) : unit =
  match split_qualified_name name with
  | first :: _ :: _ ->
      if Hashtbl.fold (fun _ m found -> found || m = [ first ]) sym.files false
         || Stdlib.Option.is_some (find_module_path_from_scope sym path [ first ])
            && Hashtbl.length sym.files > 0
      then failwith (Printf.sprintf "forge: Unknown %s: %s" kind name)
  | _ -> ()

let resolve_name_with_tbl (tbl : (string, string) Hashtbl.t) ~(kind : string)
    (sym : symbols) (path : string list) (uses : string list list) (name : string)
    : string =
  if String.contains name '.' then
    let segs = split_qualified_name name in
    match resolve_qualified_from_tbl tbl ~kind sym path uses segs with
    | Some fq -> fq
    | None ->
        check_not_hidden sym ~kind path name;
        name
  else
    match resolve_unqualified_from_tbl tbl ~kind sym path uses name with
    | Some fq -> fq
    | None -> name

let resolve_type_name = resolve_name_with_tbl
let resolve_trait_name = resolve_name_with_tbl
let resolve_ctor_name = resolve_name_with_tbl

let resolve_value_or_ctor_name (sym : symbols) (path : string list)
    (uses : string list list) (name : string) : string =
  let kind = "value" in
  if String.contains name '.' then
    let segs = split_qualified_name name in
    (match resolve_qualified_from_tbl sym.values ~kind sym path uses segs with
    | Some fq -> fq
    | None -> (
        match
          resolve_qualified_from_tbl sym.ctors ~kind:"constructor" sym path uses
            segs
        with
        | Some fq -> fq
        | None -> name))
  else
    match
      resolve_unqualified_from_tbl sym.values ~kind sym path uses name
    with
    | Some fq -> fq
    | None -> (
        match
          resolve_unqualified_from_tbl sym.ctors ~kind:"constructor" sym path uses
            name
        with
        | Some fq -> fq
        | None -> name)

let resolve_qualified_value_or_ctor_name (sym : symbols) (path : string list)
    (uses : string list list) (segments : string list) : string option =
  match
    resolve_qualified_from_tbl sym.values ~kind:"value" sym path uses segments
  with
  | Some fq -> Some fq
  | None -> resolve_qualified_from_tbl sym.ctors ~kind:"constructor" sym path uses segments

let resolve_use_path_exn (sym : symbols) (path : string list) (uses : string list list) (raw : string list)
    : string list =
  match List.find_opt (fun found -> found <> []) (modules_named sym path uses raw) with
  | Some [ p ] -> p
  | Some many ->
      failwith
        (Printf.sprintf "forge: ambiguous module '%s' from use: %s" (String.concat "." raw)
           (String.concat ", " (List.map path_to_key many)))
  | None ->
      failwith
        ("forge: unknown module in use: " ^ String.concat "." raw)

let rec bound_ids_in_sub_pat : sub_pat -> string list = function
  | IdPat "_" -> []
  | IdPat s | InfixPat s -> [ s ]
  | Pat p -> bound_ids_in_pat p
  | VectorPat ps -> List.concat (List.map bound_ids_in_pat ps)
  | RecordPat fs -> List.concat (List.map (fun (_, p) -> bound_ids_in_pat p) fs)
  | VariantPat (_, Some p) -> bound_ids_in_pat p
  | VariantPat (_, None) -> []
  | AnnotPat (p, _) -> bound_ids_in_pat p
  | UnitPat | WildcardPat | IntPat _ | CharPat _ | StringPat _ | BoolPat _
  | NilPat ->
      []

and bound_ids_in_pat : pat -> string list = function
  | SubPat sp -> bound_ids_in_sub_pat sp
  | LocPat (_, p) -> bound_ids_in_pat p
  | OrPat ps -> List.concat_map bound_ids_in_pat ps
  | ConsPat (sp, p) -> bound_ids_in_sub_pat sp @ bound_ids_in_pat p

(** The kinds and names that [d] declares where it is. *)
let rec declared_names (d : defn) : (string * string) list =
  let values p = List.map (fun id -> ("value", id)) (bound_ids_in_pat p) in
  let sum (name, _, ctors) = ("type", name) :: List.map (fun (c, _) -> ("constructor", c)) ctors in
  match d with
  | Defn (p, _, _, _, _, _) | DefnRec (p, _, _, _, _, _) -> values p
  | DefnMutRec defs -> List.concat_map (fun (p, _, _, _, _, _) -> values p) defs
  | TypeDef (name, _, _) -> [ ("type", name) ]
  | SumTypeDef (n, p, cs) | SumTypeDefRec (n, p, cs) -> sum (n, p, cs)
  | SumTypeDefMutRec groups -> List.concat_map sum groups
  | ClassDef (name, _, _, items) ->
      ("trait", name) :: List.map (function TraitVal (m, _) | TraitLet (m, _) -> ("value", m)) items
  | ModDef (name, _) -> [ ("module", name) ]
  | Private d -> declared_names d
  | MacroDef _ | InstanceDef _ | UseDef _ | ImportDef _ | ImportAs _ | FileDef _ -> []

(** The key of a name in {!table_of} [kind]. *)
let key_of (kind : string) (path : string list) (name : string) : string =
  if String.equal kind "module" then path_to_key (path @ [ name ]) else scoped_key path name

(** The definitions of a file, in the module [m], see only what the file has. *)
let in_file (sym : symbols) (f : imported_file) (path : string list) : symbols =
  { sym with file = f.path; pasted_at = (if f.pasted then Some (path, path @ [ f.name ]) else None) }

let rec collect_declared_symbols (path : string list) (sym : symbols) (defns : defn list) : unit =
  let declare kind name full =
    Hashtbl.replace (table_of sym kind) (key_of kind path name) full;
    if Hashtbl.find_opt sym.files sym.file = Some path then
      let key = path_to_key path in
      let public =
        match Hashtbl.find_opt sym.exports key with
        | Some t -> t
        | None ->
            let t = Hashtbl.create 64 in
            Hashtbl.replace sym.exports key t;
            t
      in
      if not (Hashtbl.mem sym.privates (kind ^ "|" ^ key_of kind path name)) then
        Hashtbl.replace public (kind, name) full
  in
  List.iter
    (fun d ->
      match d with
      | Private d ->
          let place = private_path sym path in
          List.iter
            (fun (kind, name) ->
              Hashtbl.replace sym.privates (kind ^ "|" ^ key_of kind place name) (sym.file, place))
            (declared_names d);
          collect_declared_symbols place sym [ d ]
      | ImportDef file -> (
          match Hashtbl.find_opt sym.files file with
          | None -> failwith "forge: import statements must be resolved before module expansion"
          | Some m -> (
              match Hashtbl.find_opt sym.exports (path_to_key m) with
              | Some public -> Hashtbl.iter (fun (kind, name) full -> declare kind name full) (Hashtbl.copy public)
              | None -> ()))
      | ImportAs (file, name) -> (
          match Hashtbl.find_opt sym.files file with
          | None -> failwith "forge: import statements must be resolved before module expansion"
          | Some m -> Hashtbl.replace sym.aliases (alias_key sym.file path name) m)
      | FileDef (f, defs) when f.pasted -> collect_declared_symbols path (in_file sym f path) defs
      | FileDef (f, defs) ->
          Hashtbl.replace sym.files f.path [ f.name ];
          let collect sym = collect_declared_symbols [ f.name ] (in_file sym f [ f.name ]) defs in
          collect sym;
          Stdlib.Option.iter collect sym.in_files
      | _ -> (
          List.iter (fun (kind, name) -> declare kind name (qualify path name)) (declared_names d);
          match d with
          | ClassDef (name, _, _, items) ->
              List.iter
                (function
                  | TraitVal (m, _) | TraitLet (m, _) ->
                      Hashtbl.replace sym.methods (scoped_key [ qualify path name ] m) (qualify path m))
                items
          | ModDef (name, nested) -> collect_declared_symbols (path @ [ name ]) sym nested
          | _ -> ()))
    defns

let add_pat_bound_ids (bound : StringSet.t) (p : pat) : StringSet.t =
  List.fold_left (fun acc id -> StringSet.add id acc) bound (bound_ids_in_pat p)

let rec rewrite_compound_type (sym : symbols) (path : string list)
    (uses : string list list) (ct : compound_type) : compound_type =
  match ct with
  | BasicType ft -> BasicType (rewrite_factor_type sym path uses ft)
  | FunctionType (ft, out) ->
      FunctionType
        ( rewrite_factor_type sym path uses ft,
          rewrite_compound_type sym path uses out )

and rewrite_factor_type (sym : symbols) (path : string list)
    (uses : string list list) (ft : factor_type) : factor_type =
  match ft with
  | TypeName n ->
      TypeName (resolve_type_name sym.types ~kind:"type" sym path uses n)
  | TypeApp (name, args) ->
      TypeApp
        ( resolve_type_name sym.types ~kind:"type" sym path uses name,
          List.map (rewrite_compound_type sym path uses) args )
  | ParenFactorType ct -> ParenFactorType (rewrite_compound_type sym path uses ct)
  | VectorType cts ->
      VectorType (List.map (rewrite_compound_type sym path uses) cts)
  | ListType ct -> ListType (rewrite_compound_type sym path uses ct)
  | RecordTypeWritten fields ->
      RecordTypeWritten
        (List.map
           (fun (n, ct) -> (n, rewrite_compound_type sym path uses ct))
           fields)
  | ( IntegerType | StringType | BooleanType | CharType | UnitType | FloatType
    | TypeVarWritten _ ) as t ->
      t

let rewrite_constraints (sym : symbols) (path : string list)
    (uses : string list list) (cs : (string * compound_type) list) :
    (string * compound_type) list =
  List.map
    (fun (cls, ty) ->
      ( resolve_trait_name sym.traits ~kind:"trait" sym path uses cls,
        rewrite_compound_type sym path uses ty ))
    cs

let rec rewrite_sub_pat_local (sym : symbols) (path : string list)
    (uses : string list list) (sp : sub_pat) : sub_pat =
  match sp with
  | VariantPat (name, payload) ->
      VariantPat
        ( resolve_ctor_name sym.ctors ~kind:"constructor" sym path uses name,
          option_map (rewrite_pat_local sym path uses) payload )
  | Pat p -> Pat (rewrite_pat_local sym path uses p)
  | AnnotPat (p, ct) ->
      AnnotPat (rewrite_pat_local sym path uses p, rewrite_compound_type sym path uses ct)
  | VectorPat ps -> VectorPat (List.map (rewrite_pat_local sym path uses) ps)
  | RecordPat fs ->
      RecordPat
        (List.map (fun (n, p) -> (n, rewrite_pat_local sym path uses p)) fs)
  | (IdPat _ | InfixPat _ | UnitPat | WildcardPat | IntPat _ | CharPat _
    | StringPat _ | BoolPat _ | NilPat) as s ->
      s

and rewrite_pat_local (sym : symbols) (path : string list)
    (uses : string list list) (p : pat) : pat =
  match p with
  | SubPat sp -> SubPat (rewrite_sub_pat_local sym path uses sp)
  | LocPat (l, p) -> LocPat (l, rewrite_pat_local sym path uses p)
  | OrPat ps -> OrPat (List.map (rewrite_pat_local sym path uses) ps)
  | ConsPat (sp, rest) ->
      ConsPat
        (rewrite_sub_pat_local sym path uses sp, rewrite_pat_local sym path uses rest)

let rec qualify_sub_pat_top (sym : symbols) (path : string list)
    (uses : string list list) (sp : sub_pat) : sub_pat =
  match sp with
  | IdPat "_" -> IdPat "_"
  | IdPat s -> IdPat (qualify path s)
  | InfixPat s -> InfixPat (qualify path s)
  | VariantPat (name, payload) ->
      VariantPat
        ( resolve_ctor_name sym.ctors ~kind:"constructor" sym path uses name,
          option_map (qualify_pat_top sym path uses) payload )
  | Pat p -> Pat (qualify_pat_top sym path uses p)
  | AnnotPat (p, ct) ->
      AnnotPat (qualify_pat_top sym path uses p, rewrite_compound_type sym path uses ct)
  | VectorPat ps -> VectorPat (List.map (qualify_pat_top sym path uses) ps)
  | RecordPat fs ->
      RecordPat
        (List.map (fun (n, p) -> (n, qualify_pat_top sym path uses p)) fs)
  | (UnitPat | WildcardPat | IntPat _ | CharPat _ | StringPat _ | BoolPat _
    | NilPat) as s ->
      s

and qualify_pat_top (sym : symbols) (path : string list) (uses : string list list)
    (p : pat) : pat =
  match p with
  | SubPat sp -> SubPat (qualify_sub_pat_top sym path uses sp)
  | LocPat (l, p) -> LocPat (l, qualify_pat_top sym path uses p)
  | OrPat ps -> OrPat (List.map (qualify_pat_top sym path uses) ps)
  | ConsPat (sp, rest) ->
      ConsPat
        (qualify_sub_pat_top sym path uses sp, qualify_pat_top sym path uses rest)

let rewrite_id (sym : symbols) (path : string list) (uses : string list list)
    (bound : StringSet.t) (name : string) : string =
  if StringSet.mem name bound then name
  else
    match List.assoc_opt name sym.own_methods with
    | Some full -> full
    | None -> resolve_value_or_ctor_name sym path uses name

let first_segment_is_bound (bound : StringSet.t) (segments : string list) : bool =
  match segments with h :: _ -> StringSet.mem h bound | [] -> false

(** The function that the prelude has for [fq] with one more argument first,
    where it is called: [Array.__get_at] for [Array.get]. *)
let placed (sym : symbols) (path : string list) (uses : string list list) (fq : string) : string option =
  match fq with
  | "Array.get" | "Array.set" ->
      let name = String.sub fq 6 3 in
      resolve_qualified_value_or_ctor_name sym path uses [ "Array"; "__" ^ name ^ "_at" ]
  | _ -> None

(** What to do with [M.x] when the module [M] has no [x]. An editor goes on:
    the type checker then finds the error in this definition alone. *)
let missing_in_module : (string -> unit) ref = ref failwith

(** [M.x], which is not defined, is an error if [M] is a module. *)
let check_module_has (sym : symbols) (path : string list) (uses : string list list) (segs : string list) : unit =
  match List.rev segs with
  | name :: (m :: _ as rev_mod) when m <> "" && m.[0] >= 'A' && m.[0] <= 'Z' ->
      let modules = List.rev rev_mod in
      let found = List.exists (fun l -> l <> []) (modules_named sym path uses modules) in
      if found then !missing_in_module (Printf.sprintf "forge: the module %s has no `%s`" (path_to_key modules) name)
  | _ -> ()

let rec factor_to_qualified_segments : factor -> string list option = function
  | Id s -> Some [ s ]
  | FieldAccess (base, fld, _) -> (
      match factor_to_qualified_segments base with
      | Some xs -> Some (xs @ [ fld ])
      | None -> None)
  | _ -> None

let rec rewrite_expr (sym : symbols) (path : string list)
    (uses : string list list) (bound : StringSet.t) (e : expr) : expr =
  match e with
  | Function (p, ann, body) ->
      let p' = rewrite_pat_local sym path uses p in
      let bound' = add_pat_bound_ids bound p' in
      Function
        ( p',
          option_map (rewrite_compound_type sym path uses) ann,
          rewrite_expr sym path uses bound' body )
  | Ternary (a, b, c) ->
      Ternary
        ( rewrite_expr sym path uses bound a,
          rewrite_expr sym path uses bound b,
          rewrite_expr sym path uses bound c )
  | ConsExpr ce -> ConsExpr (rewrite_cons_expr sym path uses bound ce)
  | Bind (p, ann, e1, e2, rt) ->
      let p' = rewrite_pat_local sym path uses p in
      let bound' = add_pat_bound_ids bound p' in
      Bind
        ( p',
          option_map (rewrite_compound_type sym path uses) ann,
          rewrite_expr sym path uses bound e1,
          rewrite_expr sym path uses bound' e2,
          option_map (rewrite_compound_type sym path uses) rt )
  | BindRec (p, ann, e1, e2, rt) ->
      let p' = rewrite_pat_local sym path uses p in
      let bound' = add_pat_bound_ids bound p' in
      BindRec
        ( p',
          option_map (rewrite_compound_type sym path uses) ann,
          rewrite_expr sym path uses bound' e1,
          rewrite_expr sym path uses bound' e2,
          option_map (rewrite_compound_type sym path uses) rt )
  | BindMutRec (bindings, body) ->
      let bindings' =
        List.map
          (fun (p, ann, rhs, rt, n) ->
            let p' = rewrite_pat_local sym path uses p in
            (p', ann, rhs, rt, n))
          bindings
      in
      let bound' =
        List.fold_left
          (fun acc (p, _, _, _, _) -> add_pat_bound_ids acc p)
          bound bindings'
      in
      let bindings'' =
        List.map
          (fun (p, ann, rhs, rt, n) ->
            ( p,
              option_map (rewrite_compound_type sym path uses) ann,
              rewrite_expr sym path uses bound' rhs,
              option_map (rewrite_compound_type sym path uses) rt,
              n ))
          bindings'
      in
      BindMutRec (bindings'', rewrite_expr sym path uses bound' body)
  | Switch (scrut, branches, pos) ->
      Switch
        ( rewrite_expr sym path uses bound scrut,
          List.map
            (fun (p, rhs) ->
              let p' = rewrite_pat_local sym path uses p in
              let bound' = add_pat_bound_ids bound p' in
              (p', rewrite_expr sym path uses bound' rhs))
            branches,
          pos )
  | Block parts ->
      let rec rewrite_parts bound_acc acc = function
        | [] -> List.rev acc
        | part :: rest -> (
            match part with
            | Expr e0 ->
                let e' = rewrite_expr sym path uses bound_acc e0 in
                rewrite_parts bound_acc (Expr e' :: acc) rest
            | Definition d0 ->
                let d' = rewrite_local_defn sym path uses bound_acc d0 in
                let bound_acc' =
                  List.fold_left
                    (fun b id -> StringSet.add id b)
                    bound_acc (local_defn_bound_ids d0)
                in
                rewrite_parts bound_acc' (Definition d' :: acc) rest)
      in
      Block (rewrite_parts bound [] parts)

and rewrite_cons_expr (sym : symbols) (path : string list)
    (uses : string list list) (bound : StringSet.t) (ce : cons_expr) : cons_expr =
  match ce with
  | Cons (d, ce') ->
      Cons
        ( rewrite_disjunction sym path uses bound d,
          rewrite_cons_expr sym path uses bound ce' )
  | DisjunctionUnderCons d ->
      DisjunctionUnderCons (rewrite_disjunction sym path uses bound d)
  | Pipeline (a, b) ->
      Pipeline
        ( rewrite_cons_expr sym path uses bound a,
          rewrite_cons_expr sym path uses bound b )

and rewrite_disjunction (sym : symbols) (path : string list)
    (uses : string list list) (bound : StringSet.t) (d : disjunction) :
    disjunction =
  match d with
  | Disjunction (a, b) ->
      Disjunction
        ( rewrite_conjunction sym path uses bound a,
          rewrite_disjunction sym path uses bound b )
  | ConjunctionUnderDisjunction a ->
      ConjunctionUnderDisjunction (rewrite_conjunction sym path uses bound a)

and rewrite_conjunction (sym : symbols) (path : string list)
    (uses : string list list) (bound : StringSet.t) (c : conjunction) :
    conjunction =
  match c with
  | Conjunction (a, b) ->
      Conjunction
        ( rewrite_rel_expr sym path uses bound a,
          rewrite_conjunction sym path uses bound b )
  | RelationUnderConjunction a ->
      RelationUnderConjunction (rewrite_rel_expr sym path uses bound a)

and rewrite_rel_expr (sym : symbols) (path : string list)
    (uses : string list list) (bound : StringSet.t) (r : rel_expr) : rel_expr =
  match r with
  | Relation (op, a, b) ->
      Relation
        ( op,
          rewrite_rel_expr sym path uses bound a,
          rewrite_arith_expr sym path uses bound b )
  | CustomRelExpr (op, a, b) ->
      CustomRelExpr
        ( rewrite_id sym path uses bound op,
          rewrite_rel_expr sym path uses bound a,
          rewrite_arith_expr sym path uses bound b )
  | ArithmeticUnderRelExpr a ->
      ArithmeticUnderRelExpr (rewrite_arith_expr sym path uses bound a)

and rewrite_arith_expr (sym : symbols) (path : string list)
    (uses : string list list) (bound : StringSet.t) (a : arith_expr) : arith_expr =
  match a with
  | Plus (l, r) ->
      Plus
        ( rewrite_arith_expr sym path uses bound l,
          rewrite_term sym path uses bound r )
  | Minus (l, r) ->
      Minus
        ( rewrite_arith_expr sym path uses bound l,
          rewrite_term sym path uses bound r )
  | CustomArithExpr (op, l, r) ->
      CustomArithExpr
        ( rewrite_id sym path uses bound op,
          rewrite_arith_expr sym path uses bound l,
          rewrite_term sym path uses bound r )
  | Term t -> Term (rewrite_term sym path uses bound t)

and rewrite_term (sym : symbols) (path : string list) (uses : string list list)
    (bound : StringSet.t) (t : term) : term =
  match t with
  | Mul (a, b) ->
      Mul (rewrite_term sym path uses bound a, rewrite_app_factor sym path uses bound b)
  | Div (a, b, l) ->
      Div (rewrite_term sym path uses bound a, rewrite_app_factor sym path uses bound b, l)
  | Mod (a, b, l) ->
      Mod (rewrite_term sym path uses bound a, rewrite_app_factor sym path uses bound b, l)
  | CustomTerm (op, a, b) ->
      CustomTerm
        ( rewrite_id sym path uses bound op,
          rewrite_term sym path uses bound a,
          rewrite_app_factor sym path uses bound b )
  | Factor af -> Factor (rewrite_app_factor sym path uses bound af)

and rewrite_app_factor (sym : symbols) (path : string list)
    (uses : string list list) (bound : StringSet.t) (af : app_factor) : app_factor =
  match af with
  | Application (a, b) ->
      Application
        ( rewrite_app_factor sym path uses bound a,
          rewrite_factor sym path uses bound b )
  | FactorUnderApplication f ->
      FactorUnderApplication (rewrite_factor sym path uses bound f)

and rewrite_factor (sym : symbols) (path : string list) (uses : string list list)
    (bound : StringSet.t) (f : factor) : factor =
  match f with
  | Id name -> Id (rewrite_id sym path uses bound name)
  | ParenFactor e -> ParenFactor (rewrite_expr sym path uses bound e)
  | Opposite f0 -> Opposite (rewrite_factor sym path uses bound f0)
  | Vector es -> Vector (List.map (rewrite_expr sym path uses bound) es)
  | ListSugar es -> ListSugar (List.map (rewrite_expr sym path uses bound) es)
  | ListEnumeration (a, b) ->
      ListEnumeration
        (rewrite_expr sym path uses bound a, rewrite_expr sym path uses bound b)
  | ListComprehension (body, generators) ->
      let rec rewrite_gens bound_acc acc = function
        | [] -> (List.rev acc, bound_acc)
        | (p, ge) :: rest ->
            let p' = rewrite_pat_local sym path uses p in
            let ge' = rewrite_expr sym path uses bound_acc ge in
            let bound_acc' = add_pat_bound_ids bound_acc p' in
            rewrite_gens bound_acc' ((p', ge') :: acc) rest
      in
      let gens', bound_for_body = rewrite_gens bound [] generators in
      ListComprehension
        (rewrite_expr sym path uses bound_for_body body, gens')
  | RecordLit fields ->
      RecordLit
        (List.map
           (fun (n, e0) -> (n, rewrite_expr sym path uses bound e0))
           fields)
  | RecordUpdate (base, fields) ->
      RecordUpdate
        ( rewrite_expr sym path uses bound base,
          List.map
            (fun (n, e0) -> (n, rewrite_expr sym path uses bound e0))
            fields )
  | FieldAccess (base, fld, pos) as original -> (
      match factor_to_qualified_segments original with
      | Some segs when not (first_segment_is_bound bound segs) -> (
          match resolve_qualified_value_or_ctor_name sym path uses segs with
          | Some fq -> (
              match placed sym path uses fq with
              | Some f -> 
                  let applied = Application (FactorUnderApplication (Id f), Place pos) in
                  ParenFactor
                    (ConsExpr
                       (DisjunctionUnderCons
                          (ConjunctionUnderDisjunction
                             (RelationUnderConjunction (ArithmeticUnderRelExpr (Term (Factor applied)))))))
              | None -> Id fq)
          | _ ->
              check_module_has sym path uses segs;
              FieldAccess (rewrite_factor sym path uses bound base, fld, pos))
      | _ -> FieldAccess (rewrite_factor sym path uses bound base, fld, pos))
  | MacroInvoke (name, args) ->
      MacroInvoke (name, args)
  | (Boolean _ | String _ | Unit | Integer _ | Char _ | FloatFactor _ | Nil | Place _) as x ->
      x

and rewrite_local_defn (sym : symbols) (path : string list)
    (uses : string list list) (bound : StringSet.t) (d : defn) : defn =
  match d with
  | Defn (p, cs, ann, body, rt, n) ->
      Defn
        ( rewrite_pat_local sym path uses p,
          rewrite_constraints sym path uses cs,
          option_map (rewrite_compound_type sym path uses) ann,
          rewrite_expr sym path uses bound body,
          option_map (rewrite_compound_type sym path uses) rt,
          n )
  | DefnRec (p, cs, ann, body, rt, n) ->
      let p' = rewrite_pat_local sym path uses p in
      let bound' = add_pat_bound_ids bound p' in
      DefnRec
        ( p',
          rewrite_constraints sym path uses cs,
          option_map (rewrite_compound_type sym path uses) ann,
          rewrite_expr sym path uses bound' body,
          option_map (rewrite_compound_type sym path uses) rt,
          n )
  | DefnMutRec defs ->
      let pats =
        List.map
          (fun (p, cs, ann, body, rt, n) ->
            ( rewrite_pat_local sym path uses p,
              rewrite_constraints sym path uses cs,
              option_map (rewrite_compound_type sym path uses) ann,
              body,
              option_map (rewrite_compound_type sym path uses) rt,
              n ))
          defs
      in
      let bound' =
        List.fold_left
          (fun acc (p, _, _, _, _, _) -> add_pat_bound_ids acc p)
          bound pats
      in
      DefnMutRec
        (List.map
           (fun (p, cs, ann, body, rt, n) ->
             (p, cs, ann, rewrite_expr sym path uses bound' body, rt, n))
           pats)
  | UseDef _ | ModDef _ | ImportDef _ | ImportAs _ | Private _ | FileDef _ ->
      failwith "forge: use/mod/import are not supported inside expression blocks"
  | MacroDef _ ->
      failwith "forge: macro_rules! is not supported inside expression blocks"
  | _ -> d

and local_defn_bound_ids (d : defn) : string list =
  match d with
  | Defn (p, _, _, _, _, _) | DefnRec (p, _, _, _, _, _) -> bound_ids_in_pat p
  | DefnMutRec defs ->
      List.concat (List.map (fun (p, _, _, _, _, _) -> bound_ids_in_pat p) defs)
  | MacroDef _ -> []
  | _ -> []

(** The full name of the method [m] of [trait]. One that it does not have is an
    error, which can say what else has that name. *)
let method_name (sym : symbols) (path : string list) (uses : string list list) (trait : string) (m : string) :
    string =
  match Hashtbl.find_opt sym.methods (scoped_key [ trait ] m) with
  | Some full -> full
  | None -> resolve_value_or_ctor_name sym path uses m

let qualify_decl_name (path : string list) (name : string) : string =
  if String.contains name '.' then name else qualify path name

(** The name of a type declared as [name] in [path]. *)
let type_decl_name (sym : symbols) (path : string list) (name : string) : string =
  match Hashtbl.find_opt sym.types (scoped_key path name) with
  | Some fq when not (String.contains name '.') -> fq
  | _ -> qualify_decl_name path name

let rewrite_top_defn_non_mod (sym : symbols) (path : string list)
    (uses : string list list) (d : defn) : defn list =
  match d with
  | Defn (p, cs, ann, body, rt, n) ->
      [
        Defn
          ( qualify_pat_top sym path uses p,
            rewrite_constraints sym path uses cs,
            option_map (rewrite_compound_type sym path uses) ann,
            rewrite_expr sym path uses StringSet.empty body,
            option_map (rewrite_compound_type sym path uses) rt,
            n );
      ]
  | DefnRec (p, cs, ann, body, rt, n) ->
      [
        DefnRec
          ( qualify_pat_top sym path uses p,
            rewrite_constraints sym path uses cs,
            option_map (rewrite_compound_type sym path uses) ann,
            rewrite_expr sym path uses StringSet.empty body,
            option_map (rewrite_compound_type sym path uses) rt,
            n );
      ]
  | DefnMutRec defs ->
      let defs' =
        List.map
          (fun (p, cs, ann, body, rt, n) ->
            ( qualify_pat_top sym path uses p,
              rewrite_constraints sym path uses cs,
              option_map (rewrite_compound_type sym path uses) ann,
              rewrite_expr sym path uses StringSet.empty body,
              option_map (rewrite_compound_type sym path uses) rt,
              n ))
          defs
      in
      [ DefnMutRec defs' ]
  | TypeDef (name, args, body) ->
      [
        TypeDef
          ( type_decl_name sym path name,
            args,
            rewrite_compound_type sym path uses body );
      ]
  | SumTypeDef (name, args, ctors) ->
      [
        SumTypeDef
          ( type_decl_name sym path name,
            args,
            List.map
              (fun (c, payload) ->
                ( qualify_decl_name path c,
                  option_map (rewrite_compound_type sym path uses) payload ))
              ctors );
      ]
  | SumTypeDefRec (name, args, ctors) ->
      [
        SumTypeDefRec
          ( type_decl_name sym path name,
            args,
            List.map
              (fun (c, payload) ->
                ( qualify_decl_name path c,
                  option_map (rewrite_compound_type sym path uses) payload ))
              ctors );
      ]
  | SumTypeDefMutRec groups ->
      [
        SumTypeDefMutRec
          (List.map
             (fun (name, args, ctors) ->
               ( type_decl_name sym path name,
                 args,
                 List.map
                   (fun (c, payload) ->
                     ( qualify_decl_name path c,
                       option_map (rewrite_compound_type sym path uses) payload ))
                   ctors ))
             groups);
      ]
  | ClassDef (name, params, requires, items) ->
      let full = qualify path in
      let own_methods = List.map (function TraitVal (m, _) | TraitLet (m, _) -> (m, full m)) items in
      let sym_in = { sym with own_methods } in
      let items' =
        List.map
          (function
            | TraitVal (m, ty) ->
                TraitVal (full m, rewrite_compound_type sym path uses ty)
            | TraitLet (m, e) ->
                TraitLet (full m, rewrite_expr sym_in path uses StringSet.empty e))
          items
      in
      [
        ClassDef
          ( qualify_decl_name path name,
            params,
            rewrite_constraints sym path uses requires,
            items' );
      ]
  | InstanceDef (cls, head_ty, requires, impls) ->
      let trait = resolve_trait_name sym.traits ~kind:"trait" sym path uses cls in
      let full = method_name sym path uses trait in
      let sym_in = { sym with own_methods = List.map (fun (m, _) -> (m, full m)) impls } in
      let impls' =
        List.map
          (fun (m, e) -> (full m, rewrite_expr sym_in path uses StringSet.empty e))
          impls
      in
      [
        InstanceDef
          ( trait,
            rewrite_compound_type sym path uses head_ty,
            rewrite_constraints sym path uses requires,
            impls' );
      ]
  | ModDef _ | UseDef _ | ImportDef _ | ImportAs _ | Private _ | FileDef _ | MacroDef _ ->
      []

let rewrite_top_defns (sym : symbols) (defns : defn list) : defn list =
  (* The uses after [defns], and the definitions, the last first. *)
  let rec go (sym : symbols) (path : string list) (active_uses : string list list) acc = function
    | [] -> (active_uses, acc)
    | (UseDef raw_path as d) :: rest ->
        Loc.enter d;
        let resolved = resolve_use_path_exn sym path active_uses raw_path in
        go sym path (resolved :: active_uses) acc rest
    | ModDef (name, nested) :: rest ->
        let _, acc = go sym (path @ [ name ]) active_uses acc nested in
        Stdlib.Option.iter
          (fun seen -> let full = qualify path name in Hashtbl.replace seen.modules full full)
          sym.seen;
        go sym path active_uses acc rest
    | Private d :: rest ->
        let _, acc = go sym (private_path sym path) active_uses acc [ d ] in
        go sym path active_uses acc rest
    | FileDef (f, defs) :: rest when f.pasted ->
        let uses, acc = go (in_file sym f path) path active_uses acc defs in
        go sym path uses acc rest
    | FileDef (f, defs) :: rest ->
        let within = Stdlib.Option.value sym.in_files ~default:sym in
        let _, acc = go (in_file within f [ f.name ]) [ f.name ] [] acc defs in
        go sym path active_uses acc rest
    | ImportDef _ as d :: rest ->
        declare sym path d;
        go sym path active_uses acc rest
    | ImportAs _ :: rest -> go sym path active_uses acc rest
    | d :: rest ->
        Loc.enter d;
        (* Only the names of a plain [let] are not known in it. *)
        let plain = match d with Defn _ -> true | _ -> false in
        if not plain then declare sym path d;
        let defs = rewrite_top_defn_non_mod sym path active_uses d in
        if plain then declare sym path d;
        List.iter (Loc.copy d) defs;
        go sym path active_uses (List.rev_append defs acc) rest
  and declare sym path d =
    match sym.seen with
    | Some seen ->
        collect_declared_symbols path { seen with file = sym.file; pasted_at = sym.pasted_at } [ d ]
    | None -> ()
  in
  List.rev (snd (go sym [] [] [] defns))

let has_expandables (defns : defn list) : bool =
  List.exists
    (function ModDef _ | UseDef _ | ImportDef _ | ImportAs _ | Private _ | FileDef _ -> true | _ -> false)
    defns

(** Each file gets a name that no module has, from the name it is imported
    with. *)
let name_files (defns : defn list) : defn list =
  let taken = Hashtbl.create 16 and names = Hashtbl.create 16 in
  let rec modules d =
    match d with
    | ModDef (n, ds) ->
        Hashtbl.replace taken n ();
        List.iter modules ds
    | FileDef (_, ds) -> List.iter modules ds
    | Private d -> modules d
    | _ -> ()
  in
  let name_of (f : imported_file) =
    match Hashtbl.find_opt names f.path with
    | Some n -> n
    | None ->
        let rec free i =
          let n = if i = 1 then f.name else Printf.sprintf "%s_%d" f.name i in
          if Hashtbl.mem taken n then free (i + 1) else n
        in
        let n = free 1 in
        Hashtbl.replace taken n ();
        Hashtbl.replace names f.path n;
        n
  in
  let rec rename d =
    match d with
    | FileDef (f, ds) ->
        let name = name_of f in
        FileDef ({ f with name }, List.map rename ds)
    | ModDef (n, ds) ->
        let d' = ModDef (n, List.map rename ds) in
        Loc.copy d d';
        d'
    | d -> d
  in
  let rec has_file = function
    | FileDef _ -> true
    | ModDef (_, ds) -> List.exists has_file ds
    | _ -> false
  in
  (* What the main file calls a file goes before what other files call theirs. *)
  let rec own_imports = function
    | ImportAs (path, name) -> ignore (name_of { path; name; pasted = false })
    | ModDef (_, ds) -> List.iter own_imports ds
    | Private d -> own_imports d
    | _ -> ()
  in
  if not (List.exists has_file defns) then defns
  else (
    List.iter modules defns;
    List.iter own_imports defns;
    List.map rename defns)

(** The definitions outside modules, also those of the files pasted there. *)
let rec outside_modules (defns : defn list) : defn list =
  List.concat_map
    (function
      | FileDef (f, ds) when f.pasted ->
          List.filter (function Private _ -> false | _ -> true) ds |> outside_modules
      | FileDef _ -> []
      | Private d -> outside_modules [ d ]
      | d -> [ d ])
    defns

(** Two traits of one module cannot have a method of the same name, which
    would stand for only one of them. *)
let rec check_methods (defns : defn list) : unit =
  let traits = Hashtbl.create 16 in
  let rec check d =
    match d with
    | ClassDef (trait, _, _, items) ->
        Loc.enter d;
        List.iter
          (function
            | TraitVal (m, _) | TraitLet (m, _) -> (
                match Hashtbl.find_opt traits m with
                | Some other when not (String.equal other trait) ->
                    failwith
                      (Printf.sprintf
                         "forge: the traits %s and %s both have a method `%s`: rename one, or put the traits in \
                          different modules"
                         other trait m)
                | _ -> Hashtbl.replace traits m trait))
          items
    | ModDef (_, ds) -> check_methods ds
    | Private d -> check d
    | FileDef (f, ds) -> if f.pasted then List.iter check ds else check_methods ds
    | _ -> ()
  in
  List.iter check defns

let take_drop (n : int) (l : 'a list) : 'a list * 'a list =
  (List.filteri (fun i _ -> i < n) l, List.filteri (fun i _ -> i >= n) l)

(** The names of the program [user], and those of the modules of [prelude] it
    does not declare again. The top-level names of the prelude stand for
    themselves, so that any name of the program goes before them. *)
let user_symbols ?seen ?in_files (prelude : symbols) (user : defn list) : symbols =
  let sym = make_symbols ?seen ?in_files ~like:prelude () in
  let declared = List.filter_map (function ModDef (name, _) -> Some name | _ -> None) (outside_modules user) in
  let visible key =
    let path = List.hd (String.split_on_char '|' key) in
    path <> "" && not (List.mem (List.hd (String.split_on_char '.' path)) declared)
  in
  let copy from into = Hashtbl.iter (fun k v -> if visible k then Hashtbl.replace into k v) from in
  copy prelude.values sym.values;
  copy prelude.types sym.types;
  copy prelude.ctors sym.ctors;
  copy prelude.traits sym.traits;
  copy prelude.methods sym.methods;
  copy prelude.modules sym.modules;
  Hashtbl.iter (fun k _ -> if not (String.contains k '.') then Hashtbl.replace sym.library k ()) sym.modules;
  collect_declared_symbols [] sym user;
  sym

(** The names that a file which is a module has from the prelude. *)
let file_symbols (prelude : symbols) : symbols =
  let seen = make_symbols ~like:prelude () in
  let sym = user_symbols ~seen prelude [] in
  (* The types that the program replaces, which have another name. *)
  Hashtbl.iter
    (fun key full ->
      if String.starts_with ~prefix:"|" key && String.starts_with ~prefix:"Prelude." full then (
        Hashtbl.replace sym.types key full;
        Hashtbl.replace seen.types key full))
    prelude.types;
  sym

(** Sum types declared in [defns] outside modules, with their constructors. *)
let sum_types (defns : defn list) : (string * string list) list =
  let entry (n, _, cs) = (n, List.sort compare (List.map fst cs)) in
  List.concat_map
    (function
      | SumTypeDef (n, p, cs) | SumTypeDefRec (n, p, cs) -> [ entry (n, p, cs) ]
      | SumTypeDefMutRec group -> List.map entry group
      | TypeDef (n, _, _) -> [ (n, []) ]
      | _ -> [])
    defns

(** Expand the modules of [defns], whose first [prelude] definitions are the
    prelude's. Also gives the number of definitions these become.
    [rename_replaced]: a type of the prelude that the program declares in
    another way is renamed, so that the instances for it are not taken for
    instances of the program's type. One declared in the same way is the same
    type, since functions of the prelude give an [Option], say; but not
    [Result], which only its own module uses. *)
let expand_program_with_prelude ?(rename_replaced = false) ~(prelude : int) (defns : defn list) :
    defn list * int =
  let pre, user = take_drop prelude (Macro_expand.expand_program (name_files defns)) in
  check_methods user;
  if not (has_expandables pre || has_expandables user) then (pre @ user, prelude)
  else
    let pre_seen = make_symbols () in
    let sym = make_symbols ~seen:pre_seen ~like:pre_seen () in
    collect_declared_symbols [] sym pre;
    if rename_replaced then (
      let user_types = sum_types (outside_modules user) in
      List.iter
        (fun (n, ctors) ->
          match List.assoc_opt n user_types with
          | Some ctors' when ctors <> ctors' || String.equal n "Result" ->
              Hashtbl.replace sym.types (scoped_key [] n) ("Prelude." ^ n)
          | _ -> ())
        (sum_types pre));
    let pre' = rewrite_top_defns sym pre in
    let user_sym = user_symbols ~seen:(make_symbols ~like:sym ()) ~in_files:(file_symbols sym) sym user in
    (pre' @ rewrite_top_defns user_sym user, List.length pre')

let expand_program (defns : defn list) : defn list =
  fst (expand_program_with_prelude ~prelude:0 defns)

let collect_active_toplevel_uses (sym : symbols) (defns : defn list) :
    string list list =
  let rec go sym (uses : string list list) = function
    | [] -> uses
    | UseDef raw_path :: rest ->
        let resolved = resolve_use_path_exn sym [] uses raw_path in
        go sym (resolved :: uses) rest
    | FileDef (f, defs) :: rest when f.pasted -> go sym (go (in_file sym f []) uses defs) rest
    | _ :: rest -> go sym uses rest
  in
  go sym [] defns

(** Expand [e], which follows the definitions [prelude] and [user]. *)
let expand_expr_in_context ~(prelude : defn list) ~(user : defn list) (e : expr) : expr =
  let user = List.filteri (fun i _ -> i >= List.length prelude) (name_files (prelude @ user)) in
  let e = Macro_expand.expand_expr_in_context (prelude @ user) e in
  let prelude_sym = make_symbols () in
  collect_declared_symbols [] prelude_sym prelude;
  let sym = user_symbols prelude_sym user in
  let uses = collect_active_toplevel_uses sym user in
  rewrite_expr sym [] uses StringSet.empty e
