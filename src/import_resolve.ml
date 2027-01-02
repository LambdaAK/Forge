open Expr

let path_is_abs (p : string) : bool =
  String.length p > 0 && p.[0] = '/'

let normalize_path (p : string) : string =
  let is_abs = path_is_abs p in
  let parts = String.split_on_char '/' p in
  let stack =
    List.fold_left
      (fun acc part ->
        match part with
        | "" | "." -> acc
        | ".." -> (
            match acc with [] -> [] | _ :: tl -> tl)
        | seg -> seg :: acc)
      [] parts
    |> List.rev
  in
  match (is_abs, stack) with
  | true, [] -> "/"
  | true, xs -> "/" ^ String.concat "/" xs
  | false, [] -> "."
  | false, xs -> String.concat "/" xs

let absolute_path (p : string) : string =
  if Filename.is_relative p then normalize_path (Filename.concat (Sys.getcwd ()) p)
  else normalize_path p

let is_regular_file (p : string) : bool =
  Sys.file_exists p
  &&
  try not (Sys.is_directory p) with _ -> false

let candidate_import_paths ~(base_dir : string) (raw : string) : string list =
  let with_exts =
    if Filename.check_suffix raw ".forge" then [ raw ]
    else [ raw; raw ^ ".forge" ]
  in
  with_exts
  |> List.map (fun p ->
         if Filename.is_relative p then Filename.concat base_dir p else p)
  |> List.map absolute_path
  |> List.sort_uniq String.compare

let resolve_import_target_exn ~(base_dir : string) (raw : string) : string =
  let candidates = candidate_import_paths ~base_dir raw in
  match List.find_opt is_regular_file candidates with
  | Some p -> p
  | None ->
      failwith
        ("forge: import not found: " ^ raw ^ " (looked in "
       ^ String.concat ", " candidates ^ ")")

let read_file (path : string) : string =
  In_channel.with_open_bin path In_channel.input_all

let parse_program_exn ~(path : string) (source : string) : defn list =
  Diag.parse_file_source ~file:path source

let option_map f = function None -> None | Some x -> Some (f x)

(** A file of the program. *)
type loaded = {
  path : string;
  defns : defn list;
  imports : (string * string option) list;
      (** the files it imports, and the names given to them, in order *)
}

(** The name of the module that [path] is when it is not given one. *)
let module_name (path : string) : string =
  let base = Filename.remove_extension (Filename.basename path) in
  let letter c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') in
  let plain = String.map (fun c -> if letter c || (c >= '0' && c <= '9') then c else '_') base in
  String.capitalize_ascii (if plain <> "" && letter plain.[0] then plain else "File_" ^ plain)

(** A name that an import makes known, or that a file defines. *)
type origin = {
  from : string option;  (** the file it is defined in; [None]: the main one *)
  by : defn;
  is_module_file : bool;  (** whether that file is a module *)
}

(** Two files cannot define the same name in one place. [spaces]: for the main
    file and for each file that is a module, its definitions; the files that
    are modules come after those they import. *)
let check_clashes (spaces : (string option * defn list) list) : unit =
  (* For a file that is a module: what is known by importing it *)
  let public : (string, ((string * string) * origin) list) Hashtbl.t = Hashtbl.create 16 in
  let where (o : origin) =
    match Loc.find o.by with
    | Some l ->
        let f, line = !Loc.resolve l in
        Printf.sprintf "%s:%d" (Filename.basename f) line
    | None -> ( match o.from with Some f -> Filename.basename f | None -> "the main file")
  in
  let check_space (file, defns) =
    let names = Hashtbl.create 64 and aliases = Hashtbl.create 8 and exported = ref [] in
    let add place (o : origin) ~shown (kind, name) =
      let key = (place, kind, name) in
      (match Hashtbl.find_opt names key with
      | Some other
        when other.from <> o.from
             (* [mod M] in two files pasted in one place is one module. *)
             && not (kind = "module" && not (other.is_module_file || o.is_module_file)) ->
          failwith
            (Printf.sprintf "forge: `%s` is defined in both %s and %s: import one of the files with `as`" name
               (where other) (where o))
      | _ -> ());
      Hashtbl.replace names key o;
      if shown && place = [] then exported := ((kind, name), o) :: !exported
    in
    let rec go (from : string option) (place : string list) ~(shown : bool) (d : defn) : unit =
      let here by = { from; by; is_module_file = file <> None } in
      match d with
      | ImportDef target ->
          Loc.enter d;
          List.iter
            (fun (name, o) -> add place o ~shown name)
            (Stdlib.Option.value (Hashtbl.find_opt public target) ~default:[])
      | ImportAs (target, name) ->
          Loc.enter d;
          (match Hashtbl.find_opt aliases (from, place, name) with
          | Some (other, _) when other <> target ->
              failwith (Printf.sprintf "forge: two files are imported as `%s`" name)
          | _ -> ());
          Hashtbl.replace aliases (from, place, name) (target, d)
      | FileDef (f, ds) -> List.iter (go (Some f.path) place ~shown) ds
      | Private d ->
          (* The private names of a pasted file are only its own. *)
          if from = file then go from place ~shown:false d
      | _ -> (
          Loc.enter d;
          List.iter (add place (here d) ~shown) (Module_expand.declared_names d);
          match d with
          | ModDef (name, ds) -> List.iter (go from (place @ [ name ]) ~shown) ds
          | _ -> ())
    in
    List.iter (go file [] ~shown:true) defns;
    Hashtbl.iter
      (fun (from, place, name) (_, d) ->
        match Hashtbl.find_opt names (place, "module", name) with
        | Some o when o.from = from || o.is_module_file ->
            Loc.enter d;
            failwith (Printf.sprintf "forge: `%s` is the name of both an import and a module" name)
        | _ -> ())
      aliases;
    Stdlib.Option.iter (fun f -> Hashtbl.replace public f !exported) file
  in
  List.iter check_space spaces

(** [program] with its imports: a file imported with a name becomes a module,
    a [FileDef] before the definitions of the program, and so do the files it
    imports; the definitions of any other take the place of its import. The
    first [prelude] definitions of [program] are not the program's. *)
let resolve_program ?root_file ?(prelude = 0) ~(base_dir : string) (program : defn list) : defn list =
  let base_dir = absolute_path base_dir in
  let root_file = option_map absolute_path root_file in
  let files : (string, loaded) Hashtbl.t = Hashtbl.create 64 in
  let order = ref [] (* the files, each after those it imports, the last first *) in
  (* The imports of [defns], with their files for the paths written, which are
     loaded. [visiting]: the files that import this one, the last first. *)
  let rec read_defns visiting ~base_dir defns : defn list * (string * string option) list =
    let imports = ref [] in
    let import d raw name =
      Loc.enter d;
      let target = resolve_import_target_exn ~base_dir raw in
      if List.mem target visiting then (
        let rec until = function f :: rest -> if f = target then [ f ] else f :: until rest | [] -> [] in
        let cycle = target :: List.rev (until visiting) |> List.tl in
        failwith
          ("forge: import cycle detected at " ^ target ^ " ("
          ^ String.concat " imports " (List.map Filename.basename (cycle @ [ target ]))
          ^ ")"));
      if not (Hashtbl.mem files target) then (
        let parsed = parse_program_exn ~path:target (read_file target) in
        let defns, inner = read_defns (target :: visiting) ~base_dir:(Filename.dirname target) parsed in
        Hashtbl.replace files target { path = target; defns; imports = inner };
        order := target :: !order);
      imports := (target, name) :: !imports;
      target
    in
    let rec one d =
      let d' =
        match d with
        | ImportDef raw -> ImportDef (import d raw None)
        | ImportAs (raw, name) -> ImportAs (import d raw (Some name), name)
        | ModDef (name, nested) -> ModDef (name, List.map one nested)
        | Private (ModDef _ as m) -> Private (one m)
        | d -> d
      in
      if d' != d then Loc.copy d d';
      d'
    in
    let defns = List.map one defns in
    (defns, List.rev !imports)
  in
  let program, imports =
    read_defns (Stdlib.Option.to_list root_file) ~base_dir program
  in
  (* The files that are modules, with the first name that each is given *)
  let modules : (string, unit) Hashtbl.t = Hashtbl.create 16 in
  let names : (string, string) Hashtbl.t = Hashtbl.create 16 in
  let rec make_module path =
    if not (Hashtbl.mem modules path) then (
      Hashtbl.replace modules path ();
      List.iter (fun (f, _) -> make_module f) (Hashtbl.find files path).imports)
  in
  let note (f, name) =
    Stdlib.Option.iter
      (fun n ->
        make_module f;
        if not (Hashtbl.mem names f) then Hashtbl.replace names f n)
      name
  in
  List.iter note imports;
  List.iter (fun f -> List.iter note (Hashtbl.find files f).imports) (List.rev !order);
  let file_def ~pasted path defns =
    let name = match Hashtbl.find_opt names path with Some n -> n | None -> module_name path in
    FileDef ({ path; name; pasted }, defns)
  in
  let pasted = Hashtbl.create 16 in
  let rec paste d =
    match d with
    | ImportDef f when not (Hashtbl.mem modules f) ->
        if Hashtbl.mem pasted f || root_file = Some f then []
        else (
          Hashtbl.replace pasted f ();
          [ file_def ~pasted:true f (List.concat_map paste (Hashtbl.find files f).defns) ])
    | ModDef (name, nested) ->
        let d' = ModDef (name, List.concat_map paste nested) in
        Loc.copy d d';
        [ d' ]
    | Private (ModDef _ as m) ->
        List.map
          (fun m ->
            let d' = Private m in
            Loc.copy d d';
            d')
          (paste m)
    | d -> [ d ]
  in
  let before = List.filteri (fun i _ -> i < prelude) program in
  let own = List.concat_map paste (List.filteri (fun i _ -> i >= prelude) program) in
  let module_files = List.filter (Hashtbl.mem modules) (List.rev !order) in
  let contents f = (Hashtbl.find files f).defns in
  check_clashes (List.map (fun f -> (Some f, contents f)) module_files @ [ (None, own) ]);
  before @ List.map (fun f -> file_def ~pasted:false f (contents f)) module_files @ own
