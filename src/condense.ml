open Expr
open Cexpr
open Forge_class_util
open Module_expand

(** The identifiers of the source, in order, with their byte spans. The queue is
    persistent, so that keeping a copy costs nothing. [starts] has the first
    bytes of the spans still queued for each name (and how many start there), so
    that a name that is not queued is known without a search. *)
module Id_queue = struct
  module Names = Map.Make (String)
  module Starts = Map.Make (Int)

  type item = string * int * int

  type t = {
    front : item list;
    back : item list;  (** the last item first *)
    starts : int Starts.t Names.t;
  }

  let of_list (items : item list) : t =
    let count = function None -> Some 1 | Some n -> Some (n + 1) in
    let add starts (s, a, _) =
      Names.update s
        (fun m -> Some (Starts.update a count (Stdlib.Option.value m ~default:Starts.empty)))
        starts
    in
    { front = items; back = []; starts = List.fold_left add Names.empty items }

  let forget ((s, a, _) : item) (q : t) : t =
    let less = function Some n when n > 1 -> Some (n - 1) | _ -> None in
    let starts =
      Names.update s
        (function
          | None -> None
          | Some m ->
              let m = Starts.update a less m in
              if Starts.is_empty m then None else Some m)
        q.starts
    in
    { q with starts }

  (** The first item, still in [starts], and the others. *)
  let rec next (q : t) : (item * t) option =
    match q.front with
    | i :: front -> Some (i, { q with front })
    | [] -> if q.back = [] then None else next { q with front = List.rev q.back; back = [] }

  let has (name : string) (q : t) : bool = Names.mem name q.starts

  (** Whether [name] is queued with a first byte from [lo] on, and before [hi]. *)
  let has_between (name : string) ~(lo : int) ~(hi : int) (q : t) : bool =
    match Names.find_opt name q.starts with
    | None -> false
    | Some m -> (
        match Starts.find_first_opt (fun a -> a >= lo) m with
        | Some (a, _) -> a < hi
        | None -> false)
end

let id_queue : Id_queue.t option ref = ref None

(** Whether the queue also has the tokens of the imported files. *)
let files_in_queue : bool ref = ref false

(** Source positions for the editor tools (see [Ide]): the byte span of every
    pattern variable, keyed by the pattern node itself (physical identity),
    and the spans of declared and referenced names that do not become
    [EId]s. Filled while the id queue is active. *)
module PatTbl = Hashtbl.Make (struct
  type t = Cexpr.c_pat

  let equal = ( == )
  let hash = Hashtbl.hash
end)

let pat_spans : (int * int) PatTbl.t = PatTbl.create 256

(** [(kind, name, lo, hi)]: kind is ["type_decl"], ["ctor_decl"],
    ["type_ref"], ["trait_ref"] or ["ctor_ref"] (a constructor in a pattern). *)
let name_log : (string * string * int * int) list ref = ref []

(** When [Some n], [pop_id_pos] discards queue heads [(name, a, b)] with
    [String.equal name expected && a < n]. This skips stale [Id] spans from the
    prelude when condensing the user program after the same name appeared in
    the prelude without consuming the corresponding token (duplicate names). *)
let id_user_byte_min : int option ref = ref None

(** First byte offset of the user program after [Prelude.prepend_to_source].
    While condensing prelude defns ([id_user_byte_min] is still [None]), we
    must not discard queue heads in the user region when resolving a name
    mismatch — that would consume user [Id] tokens out of order. *)
let user_region_byte_lo : int option ref = ref None

(** Number of top-level defns that belong to the prelude (same as
    [Prelude.defn_count_when_parsed] when prepended). While condensing defn
    index [< n], we must never [pop] or recover an [Id] whose span lies in the
    user region — otherwise synthesized or late prelude condensation can steal
    the user's tokens (wrong hovers, e.g. [x] typed as [Ordering]). *)
let prelude_defn_cap_count : int option ref = ref None

(** Index of the top-level definition currently being condensed (set in
    [before_top_level_defn]). *)
let current_processing_defn_idx : int ref = ref 0

let in_prelude_id_phase () : bool =
  match !prelude_defn_cap_count with
  | None -> false
  | Some cap -> !current_processing_defn_idx < cap

let id_byte_in_user_region (a : int) : bool =
  match !user_region_byte_lo with
  | Some lo -> a >= lo
  | None -> false

let set_id_queue_from_tokens (tokens : Lex.token list) : unit =
  PatTbl.reset pat_spans;
  name_log := [];
  id_user_byte_min := None;
  user_region_byte_lo := None;
  id_queue :=
    Some
      (Id_queue.of_list
         (List.filter_map
            (fun t ->
              match t.Lex.token_type with
              | Lex.Id s -> Some (s, t.Lex.byte_start, t.Lex.byte_end)
              | _ -> None)
            tokens))

let clear_id_queue () =
  id_queue := None;
  id_user_byte_min := None;
  user_region_byte_lo := None;
  prelude_defn_cap_count := None

let set_id_user_byte_min_lo (lo : int option) : unit = id_user_byte_min := lo

let id_token_name_for_lookup (s : string) : string =
  match String.rindex_opt s '.' with
  | None -> s
  | Some i -> String.sub s (i + 1) (String.length s - i - 1)

let pop_id_pos (expected : string) : (int * int) option =
  match !id_queue with
  | None -> None
  | Some q ->
      let expected_token = id_token_name_for_lookup expected in
      let min_b =
        match !id_user_byte_min with None -> min_int | Some n -> n
      in
      (* A name with no token left (an operator section such as [(+)], or a
         name the front end made up) must not drain the queue. *)
      if not (Id_queue.has expected_token q) then None
      else
      let rec loop q =
        match Id_queue.next q with
        | None -> None
        | Some (((s, a, b) as item), others) ->
          let pop () =
            let q = Id_queue.forget item others in
            id_queue := Some q;
            q
          in
          if not (String.equal s expected_token) then (
            if in_prelude_id_phase () && id_byte_in_user_region a then None
            else
              match !user_region_byte_lo with
              | Some lo
                when (match !id_user_byte_min with None -> true | Some _ -> false)
                     && a >= lo ->
                  None
              | _ -> loop (pop ()))
          else if a < min_b then loop (pop ())
          else if
            match !user_region_byte_lo with
            | Some lo
              when (match !id_user_byte_min with None -> true | Some _ -> false)
                   && a >= lo ->
                true
            | _ -> false
          then None
          else if in_prelude_id_phase () && id_byte_in_user_region a then None
          else (
            ignore (pop ());
            Some (a, b))
      in
      loop q

(** After [pop_id_pos] returns [None] (e.g. resync discarded the user-region
    token), recover [(lo, hi)] for [expected] with [lo >= min_b] if still in
    the queue. *)
let take_id_pos_after_byte (expected : string) (min_b : int) :
    (int * int) option =
  match !id_queue with
  | None -> None
  | Some q ->
      let expected_token = id_token_name_for_lookup expected in
      let hi =
        match !user_region_byte_lo with
        | Some lo when in_prelude_id_phase () -> lo
        | _ -> max_int
      in
      if not (Id_queue.has_between expected_token ~lo:min_b ~hi q) then None
      else
        (* The names passed over go to the end of the queue. *)
        let rec scan passed q =
          match Id_queue.next q with
          | None -> None
          | Some (((s, a, b) as item), others) ->
              if String.equal s expected_token && a >= min_b && a < hi then (
                let q = Id_queue.forget item others in
                id_queue := Some { q with back = passed @ q.back };
                Some (a, b))
              else scan (item :: passed) others
        in
        scan [] q

let eid_from_source (s : string) : c_expr =
  match !id_queue with
  | None -> EId (s, None)
  | Some _ -> (
      let pos = pop_id_pos s in
      let pos =
        match (pos, !id_user_byte_min) with
        | Some _ as r, _ -> r
        | None, Some min_b -> (
            match take_id_pos_after_byte s min_b with
            | Some _ as r -> r
            | None -> None)
        | None, None -> None
      in
      EId (s, pos))

let eid_none (s : string) : c_expr = EId (s, None)

(** Consume the queued token for [name] and log its span under [kind]. *)
let pop_named (kind : string) (name : string) : unit =
  match !id_queue with
  | None -> ()
  | Some _ -> (
      match pop_id_pos name with
      | Some (a, b) -> name_log := (kind, name, a, b) :: !name_log
      | None -> ())

let is_plain_type_var_name (s : string) : bool =
  s <> "" && String.for_all (fun c -> c >= 'a' && c <= 'z') s

(** The annotations [(x : T)] met inside the pattern being condensed, in
    source order once reversed. The pattern's binder ([case] arm, [fn],
    [let ... in]) checks them by wrapping its body in [let (_ : T) = x in]. *)
let pat_annots : (string * compound_type) list ref = ref []

let annot_counter = ref 0

let rec c_pat_bound_vars : c_pat -> string list = function
  | CIdPat "_" -> []
  | CIdPat x -> [ x ]
  | CUnitPat | CWildcardPat | CNilPat | CIntPat _ | CBoolPat _
  | CStringPat _ | CCharPat _ -> []
  | CConsPat (a, b) -> c_pat_bound_vars a @ c_pat_bound_vars b
  | CVectorPat ps -> List.concat_map c_pat_bound_vars ps
  | CRecordPat fs -> List.concat_map (fun (_, p) -> c_pat_bound_vars p) fs
  | CVariantPat (_, None) -> []
  | CVariantPat (_, Some p) -> c_pat_bound_vars p

(** Whether a name that satisfies [wanted] occurs free in [e]; [bound]: the
    names bound around it. *)
let rec exists_free ?(bound = []) (wanted : string -> bool) (e : c_expr) : bool =
  let under_all ps e = exists_free ~bound:(List.concat_map c_pat_bound_vars ps @ bound) wanted e in
  let go = under_all [] in
  let under p e = under_all [ p ] e in
  match e with
  | EId (s, _) -> wanted s && not (List.mem s bound)
  | EApp (a, b) | EBop (_, a, b) | EListEnumeration (a, b) -> go a || go b
  | EFunction (p, _, b) -> under p b
  | EBind (p, _, e1, e2, _) -> go e1 || under p e2
  | EBindRec (p, _, e1, e2, _) -> under p e1 || under p e2
  | EBindMutRec (bs, body) ->
      let under = under_all (List.map (fun (p, _, _, _, _) -> p) bs) in
      List.exists (fun (_, _, e1, _, _) -> under e1) bs || under body
  | ETernary (a, b, c) -> go a || go b || go c
  | ESwitch (s, brs, _) -> go s || List.exists (fun (p, b) -> under p b) brs
  | EVector es -> List.exists go es
  | EListComprehension (body, gens) ->
      let rec gen ps = function
        | [] -> under_all ps body
        | (p, src) :: rest -> under_all ps src || gen (p :: ps) rest
      in
      gen [] gens
  | ERecordLit fs -> List.exists (fun (_, e) -> go e) fs
  | ERecordUpdate (r, fs) -> go r || List.exists (fun (_, e) -> go e) fs
  | EFieldAccess (r, _) -> go r
  | EBool _ | EString _ | EUnit | EInt _ | EChar _ | EFloat _ | ENil -> false

(** Whether [x] occurs free in [e]. *)
let mentions_free (x : string) (e : c_expr) : bool = exists_free (String.equal x) e

(** The patterns without alternatives that [p] stands for, in order. *)
let rec alternatives (p : pat) : pat list =
  match p with
  | OrPat ps -> List.concat_map alternatives ps
  | LocPat (l, p) -> List.map (fun p -> LocPat (l, p)) (alternatives p)
  | SubPat sp -> List.map (fun sp -> SubPat sp) (sub_alternatives sp)
  | ConsPat (a, b) ->
      let bs = alternatives b in
      List.concat_map (fun a -> List.map (fun b -> ConsPat (a, b)) bs) (sub_alternatives a)

and sub_alternatives (sp : sub_pat) : sub_pat list =
  (* One of each list, in every way. *)
  let rec product = function
    | [] -> [ [] ]
    | l :: rest ->
        let rests = product rest in
        List.concat_map (fun x -> List.map (fun r -> x :: r) rests) l
  in
  match sp with
  | VectorPat ps -> List.map (fun ps -> VectorPat ps) (product (List.map alternatives ps))
  | RecordPat fs ->
      List.map
        (fun ps -> RecordPat (List.map2 (fun (f, _) p -> (f, p)) fs ps))
        (product (List.map (fun (_, p) -> alternatives p) fs))
  | Pat p -> List.map (fun p -> Pat p) (alternatives p)
  | VariantPat (c, Some p) -> List.map (fun p -> VariantPat (c, Some p)) (alternatives p)
  | AnnotPat (p, t) -> List.map (fun p -> AnnotPat (p, t)) (alternatives p)
  | sp -> [ sp ]

let rec condense_pat : pat -> c_pat = function
  | SubPat sub_pat -> condense_sub_pat sub_pat
  | LocPat (pos, p) ->
      let cp = condense_pat p in
      Loc.record_pat cp pos;
      cp
  | OrPat _ -> failwith "`|` in a pattern is only allowed in the arms of a `case`"
  | ConsPat (sub_pat, pat) ->
      let a = condense_sub_pat sub_pat in
      CConsPat (a, condense_pat pat)

and condense_sub_pat : sub_pat -> c_pat = function
  | IntPat i -> CIntPat i
  | BoolPat b -> CBoolPat b
  | StringPat s -> CStringPat s
  | UnitPat -> CUnitPat
  | IdPat s ->
      let pos = match !id_queue with None -> None | Some _ -> pop_id_pos s in
      let p = CIdPat s in
      (match pos with Some sp -> PatTbl.add pat_spans p sp | None -> ());
      p
  | NilPat -> CNilPat
  (* [(p)] is grouping, not a one-element tuple (there are none). *)
  | VectorPat [ p ] -> condense_pat p
  | VectorPat pats -> CVectorPat (List.map condense_pat pats)
  | RecordPat fields ->
      CRecordPat (List.map (fun (name, p) -> (name, condense_pat p)) fields)
  | WildcardPat -> CWildcardPat
  | Pat pat -> condense_pat pat
  | InfixPat s ->
      (match !id_queue with
      | None -> ()
      | Some _ -> ignore (pop_id_pos s));
      CIdPat s
  | CharPat c -> CCharPat c
  | VariantPat (name, payload_pat_opt) ->
      pop_named "ctor_ref" name;
      let payload_c_pat_opt =
        match payload_pat_opt with
        | None -> None
        | Some p -> Some (condense_pat p)
      in
      CVariantPat (name, payload_c_pat_opt)
  | AnnotPat (p, ct) -> (
      let rec strip = function
        | SubPat (Pat p) | SubPat (VectorPat [ p ]) | LocPat (_, p) -> strip p
        | p -> p
      in
      match strip p with
      | SubPat (IdPat x) when not (String.equal x "_") ->
          let cp = condense_sub_pat (IdPat x) in
          pat_annots := (x, ct) :: !pat_annots;
          cp
      | SubPat (WildcardPat | IdPat _) ->
          incr annot_counter;
          let x = "__annot_" ^ string_of_int !annot_counter in
          pat_annots := (x, ct) :: !pat_annots;
          CIdPat x
      | _ ->
          failwith
            "syntax error: inside a pattern, only a name or `_` can be \
             annotated, as in `Some (x : Int)`")

(** A block [{ s1; ...; sn }] is a chain of local definitions and statements:
    [let p = e] scopes over the rest of the block, a statement is evaluated
    for its effect ([let _ = e in ...]), and the block's value is that of its
    last part ([()] if that is a definition). *)
let rec whole_type (n : int) (t : mono_type) : mono_type =
  if n = 0 then t else FunctionType (fresh_type_var (), whole_type (n - 1) t)

let rec block_to_lets (parts : c_expr_or_c_defn list) : c_expr =
  let whole n = Stdlib.Option.map (function Mono t -> Mono (whole_type n t) | t -> t) in
  match parts with
    | [] -> EUnit
    | [ Expr e ] -> e
    | Expr e :: rest -> EBind (CWildcardPat, None, e, block_to_lets rest, None)
    | Defn (CDefn (p, _, ann, e1, rt, n)) :: rest -> EBind (p, ann, e1, block_to_lets rest, whole n rt)
    | Defn (CDefnRec (p, _, ann, e1, rt, n)) :: rest ->
        EBindRec (p, ann, e1, block_to_lets rest, whole n rt)
    | Defn (CDefnMutRec ds) :: rest ->
        EBindMutRec
          (List.map (fun (p, _, ann, e1, rt, n) -> (p, ann, e1, whole n rt, n)) ds, block_to_lets rest)
    | Defn _ :: _ -> failwith "a type cannot be declared inside a block"

(* A top-level binding has no body to check annotations in. *)
let condense_top_pat (p : pat) : c_pat =
  let saved = !pat_annots in
  pat_annots := [];
  let cp = condense_pat p in
  let found = !pat_annots <> [] in
  pat_annots := saved;
  if found then
    failwith "syntax error: annotate this definition as a whole, as in `let ((a, b) : (Int, Int)) = ...`"
  else cp

let rec condense_defn : defn -> c_defn = function
  | Defn
      ( pattern,
        class_constraints,
        cto,
        body_expression,
        return_type,
        num_explicit_params ) ->
      let a : c_pat = condense_top_pat pattern in
      let constraints : (string * mono_type) list =
        List.map
          (fun (cls, ct) ->
            pop_named "trait_ref" cls;
            (cls, condense_compound_type ct))
          class_constraints
      in
      let b : c_type option =
        match cto with
        | None -> None
        | Some t -> Some (condense_type t)
      in
      let c, d = condense_params_body num_explicit_params body_expression return_type in
      CDefn (a, constraints, b, c, d, num_explicit_params)
  | DefnRec
      ( pattern,
        class_constraints,
        cto,
        body_expression,
        return_type,
        num_explicit_params ) ->
      let a : c_pat = condense_top_pat pattern in
      let constraints : (string * mono_type) list =
        List.map
          (fun (cls, ct) ->
            pop_named "trait_ref" cls;
            (cls, condense_compound_type ct))
          class_constraints
      in
      let b : c_type option =
        match cto with
        | None -> None
        | Some t -> Some (condense_type t)
      in
      let c, d = condense_params_body num_explicit_params body_expression return_type in
      check_rec_binding [ a ] a c;
      CDefnRec (a, constraints, b, c, d, num_explicit_params)
  | DefnMutRec defns ->
      let condensed_defns =
        List.map
          (fun ( pattern,
                 class_constraints,
                 cto,
                 body_expression,
                 return_type,
                 num_explicit_params ) ->
            let p = condense_top_pat pattern in
            let constraints =
              List.map
                (fun (cls, ct) ->
                  pop_named "trait_ref" cls;
                  (cls, condense_compound_type ct))
                class_constraints
            in
            let t = condense_type_opt cto in
            let body, rt = condense_params_body num_explicit_params body_expression return_type in
            (p, constraints, t, body, rt, num_explicit_params))
          defns
      in
      let names = List.map (fun (p, _, _, _, _, _) -> p) condensed_defns in
      List.iter (fun (p, _, _, body, _, _) -> check_rec_binding names p body) condensed_defns;
      CDefnMutRec condensed_defns
  | TypeDef (name, type_params, ct) ->
      pop_named "type_decl" name;
      List.iter
        (fun p ->
          match !id_queue with
          | None -> ()
          | Some _ -> ignore (pop_id_pos p))
        type_params;
      CTypeAlias (name, type_params, condense_compound_type ct)
  | SumTypeDef (name, type_params, constructors) ->
      pop_named "type_decl" name;
      List.iter
        (fun p ->
          match !id_queue with
          | None -> ()
          | Some _ -> ignore (pop_id_pos p))
        type_params;
      let condensed_constructors =
        List.map
          (fun (cons_name, payload_type_opt) ->
            pop_named "ctor_decl" cons_name;
            ( cons_name,
              match payload_type_opt with
              | None -> None
              | Some ct ->
                  let mono_t = condense_compound_type ct in
                  Some (Mono mono_t) ))
          constructors
      in
      CSumType (name, type_params, condensed_constructors)
  | SumTypeDefRec (name, type_params, constructors) ->
      pop_named "type_decl" name;
      List.iter
        (fun p ->
          match !id_queue with
          | None -> ()
          | Some _ -> ignore (pop_id_pos p))
        type_params;
      let condensed_constructors =
        List.map
          (fun (cons_name, payload_type_opt) ->
            pop_named "ctor_decl" cons_name;
            ( cons_name,
              match payload_type_opt with
              | None -> None
              | Some ct ->
                  let mono_t = condense_compound_type ct in
                  Some (Mono mono_t) ))
          constructors
      in
      CSumTypeRec (name, type_params, condensed_constructors)
  | SumTypeDefMutRec types ->
      let condensed_types =
        List.map
          (fun (name, type_params, constructors) ->
            pop_named "type_decl" name;
            List.iter
              (fun p ->
                match !id_queue with
                | None -> ()
                | Some _ -> ignore (pop_id_pos p))
              type_params;
            let condensed_constructors =
              List.map
                (fun (cons_name, payload_type_opt) ->
                  pop_named "ctor_decl" cons_name;
                  ( cons_name,
                    match payload_type_opt with
                    | None -> None
                    | Some ct ->
                        let mono_t = condense_compound_type ct in
                        Some (Mono mono_t) ))
                constructors
            in
            (name, type_params, condensed_constructors))
          types
      in
      CSumTypeRecMutRec condensed_types
  | ClassDef _ -> failwith "a trait cannot be declared inside a block"
  | InstanceDef _ -> failwith "an impl cannot be written inside a block"
  | MacroDef _ ->
      failwith "internal: MacroDef must be expanded before condense_defn"
  | ModDef _ ->
      failwith "internal: ModDef must be expanded before condense_defn"
  | UseDef _ ->
      failwith "internal: UseDef must be expanded before condense_defn"
  | Private _ | FileDef _ ->
      failwith "internal: Private and FileDef must be expanded before condense_defn"
  | ImportDef _ | ImportAs _ ->
      failwith "internal: ImportDef must be resolved before condense_defn"

(* Every sub-expression is condensed in source order (OCaml evaluates
   constructor arguments right to left): [pop_id_pos] reads the identifier
   tokens in order, and the editor tools rely on the spans it assigns. *)
(* [let f x y : T = body]: the parameters, then the return type, then the
   body, in source order. *)
and condense_params_body (n : int) (body : expr) (rt : compound_type option) : c_expr * c_type option =
  if n <= 0 then
    let t = condense_type_opt rt in
    (condense_expr body, t)
  else
    match body with
    | Function (pat, ct_opt, inner) ->
        let p, check = condense_annotated_pat pat in
        let t = condense_type_opt ct_opt in
        let inner', rt' = condense_params_body (n - 1) inner rt in
        (EFunction (p, t, check inner'), rt')
    | _ ->
        let t = condense_type_opt rt in
        (condense_expr body, t)

(** A recursive binding is made by closing a function over itself: any other
    value would be needed to compute itself. ([let rec x = 5], which does not
    use [x], is just a [let].) [group]: the names defined together. *)
and check_rec_binding (group : c_pat list) (p : c_pat) (body : c_expr) : unit =
  let names = List.concat_map c_pat_bound_vars group in
  match body with
  | EFunction _ -> ()
  | _ when List.exists (fun x -> mentions_free x body) names ->
      failwith
        (match p with
        | CIdPat x ->
            "`let rec " ^ x ^ "` uses its own value but is not a function (as in `let rec " ^ x
            ^ " n = ...`)"
        | _ -> "a `let rec` that uses its own value must define a function")
  | _ -> ()

(* [p], condensed, and the checks of the annotations inside it. *)
and condense_annotated_pat (p : pat) : c_pat * (c_expr -> c_expr) =
  let saved = !pat_annots in
  pat_annots := [];
  let cp = condense_pat p in
  let annots = List.rev_map (fun (x, ct) -> (x, condense_type ct)) !pat_annots in
  pat_annots := saved;
  ( cp,
    fun body ->
      List.fold_right
        (fun (x, t) b -> EBind (CWildcardPat, Some t, EId (x, None), b, None))
        annots body )

and condense_type_opt (cto : compound_type option) : c_type option =
  match cto with None -> None | Some ct -> Some (condense_type ct)

and condense_expr : expr -> c_expr = function
  | Function (pat, ct_opt, expr) ->
      let p, check = condense_annotated_pat pat in
      let t = condense_type_opt ct_opt in
      EFunction (p, t, check (condense_expr expr))
  | Ternary (e1, e2, e3) ->
      let a = condense_expr e1 in
      let b = condense_expr e2 in
      ETernary (a, b, condense_expr e3)
  | ConsExpr ce -> condense_cons_expr ce
  | Bind (pat, cto, e1, e2, return_type) ->
      let p, check = condense_annotated_pat pat in
      let t = condense_type_opt cto in
      let rt = condense_type_opt return_type in
      let a = condense_expr e1 in
      EBind (p, t, a, check (condense_expr e2), rt)
  | BindRec (pat, cto, e1, e2, return_type) ->
      let p = condense_top_pat pat in
      let t = condense_type_opt cto in
      let rt = condense_type_opt return_type in
      let a = condense_expr e1 in
      check_rec_binding [ p ] p a;
      let body = condense_expr e2 in
      (match a with
      | EFunction _ -> EBindRec (p, t, a, body, rt)
      | _ -> EBind (p, t, a, body, rt))
  | BindMutRec (bindings, body) ->
      let condensed_bindings =
        List.map
          (fun (pat, cto, e1, return_type, num_explicit_params) ->
            let p = condense_top_pat pat in
            let t = condense_type_opt cto in
            let rt = condense_type_opt return_type in
            let a = condense_expr e1 in
            (p, t, a, rt, num_explicit_params))
          bindings
      in
      let names = List.map (fun (p, _, _, _, _) -> p) condensed_bindings in
      List.iter (fun (p, _, a, _, _) -> check_rec_binding names p a) condensed_bindings;
      EBindMutRec (condensed_bindings, condense_expr body)
  | Switch (e, branches, pos) ->
      let scrutinee = condense_expr e in
      ESwitch
        ( scrutinee,
          List.concat_map
            (fun (pat, expr) ->
              let arm pat =
                let p, check = condense_annotated_pat pat in
                match condense_expr expr with
                (* The arm must still be seen to have a guard. *)
                | ETernary (guard, e, (EId (n, _) as next)) when String.equal n Env.next_arm ->
                    (p, ETernary (check guard, e, next))
                | e -> (p, check e)
              in
              match alternatives pat with
              | [ pat ] -> [ arm pat ]
              | pats ->
                  (* The arm is written once: each copy reads its tokens. *)
                  let start = !id_queue in
                  let arms =
                    List.map
                      (fun pat ->
                        id_queue := start;
                        arm pat)
                      pats
                  in
                  let vars (p, _) =
                    (* Without the names made for [(_ : Int)], which each copy has of its own *)
                    let written x = x <> "_" && not (String.starts_with ~prefix:"__annot_" x) in
                    List.sort_uniq String.compare (List.filter written (c_pat_bound_vars p))
                  in
                  if List.exists (fun a -> vars a <> vars (List.hd arms)) arms then
                    failwith "the alternatives of a pattern must bind the same variables";
                  arms)
            branches,
          Loc.where pos )
  | Block parts ->
      block_to_lets
        (List.map
           (function
             | Definition d -> Defn (condense_defn d)
             | Expr e -> Expr (condense_expr e))
           parts)

and condense_cons_expr : cons_expr -> c_expr = function
  | Cons (e1, e2) ->
      let a = condense_disjunction e1 in
      EBop (CCons, a, condense_cons_expr e2)
  | DisjunctionUnderCons d -> condense_disjunction d
  | Pipeline (l, r) ->
      let arg = condense_cons_expr l in
      EApp (condense_cons_expr r, arg)

and condense_disjunction : disjunction -> c_expr = function
  | Disjunction (conj, disj) ->
      let a = condense_conjunction conj in
      EBop (COr, a, condense_disjunction disj)
  | ConjunctionUnderDisjunction conj -> condense_conjunction conj

and condense_conjunction : conjunction -> c_expr = function
  | Conjunction (rel_expr, conj) ->
      let a = condense_rel_expr rel_expr in
      EBop (CAnd, a, condense_conjunction conj)
  | RelationUnderConjunction rel_expr -> condense_rel_expr rel_expr

and condense_rel_expr : rel_expr -> c_expr = function
  | Relation (rel_op, rel_expr, arith_expr) ->
      let op = match rel_op with EQ -> CEQ | NE -> CNE | LT -> CLT | GT -> CGT | LE -> CLE | GE -> CGE in
      let a = condense_rel_expr rel_expr in
      EBop (op, a, condense_arith_expr arith_expr)
  | ArithmeticUnderRelExpr arith_expr -> condense_arith_expr arith_expr
  | CustomRelExpr (op_string, rel_expr, arith_expr) ->
      let a = condense_rel_expr rel_expr in
      EApp (EApp (eid_none op_string, a), condense_arith_expr arith_expr)

and condense_arith_expr : arith_expr -> c_expr = function
  | Plus (arith_expr, term) ->
      let a = condense_arith_expr arith_expr in
      EBop (CPlus, a, condense_term term)
  | Minus (arith_expr, term) ->
      let a = condense_arith_expr arith_expr in
      EBop (CMinus, a, condense_term term)
  | Term term -> condense_term term
  | CustomArithExpr (op_string, ae, t) ->
      let a = condense_arith_expr ae in
      if op_string = "^" then EBop (CConcat, a, condense_term t)
      else EApp (EApp (eid_none op_string, a), condense_term t)

and condense_term : term -> c_expr = function
  | Mul (t, af) ->
      let a = condense_term t in
      EBop (CMul, a, condense_app_factor af)
  | Div (t, af, pos) ->
      let a = condense_term t in
      EBop (CDiv (Loc.where pos), a, condense_app_factor af)
  | Mod (t, af, pos) ->
      let a = condense_term t in
      EBop (CMod (Loc.where pos), a, condense_app_factor af)
  | Factor app_factor -> condense_app_factor app_factor
  | CustomTerm (op_string, t, af) ->
      let a = condense_term t in
      EApp (EApp (eid_none op_string, a), condense_app_factor af)

and condense_app_factor : app_factor -> c_expr = function
  | Application (app_factor, factor) ->
      let f = condense_app_factor app_factor in
      EApp (f, condense_factor factor)
  | FactorUnderApplication factor -> condense_factor factor

and condense_factor : factor -> c_expr = function
  | Boolean b -> EBool b
  | String s -> EString s
  | Unit -> EUnit
  | Integer i -> EInt i
  | Char c -> EChar c
  | FloatFactor f -> EFloat f
  | Id s -> eid_from_source s
  | ParenFactor expr -> condense_expr expr
  | Opposite factor -> (
      (* Negative literals are constants; other operands become [0 - e]. *)
      match condense_factor factor with
      | EInt i -> EInt (-i)
      | EFloat f -> EFloat (-.f)
      | e -> EBop (CMinus, EInt 0, e))
  | Vector expressions -> EVector (List.map condense_expr expressions)
  | Nil -> ENil
  | ListSugar e_list ->
      let c_e_list : c_expr list = List.map condense_expr e_list in
      cons_from_list c_e_list
  | ListEnumeration (e1, e2) ->
      let a = condense_expr e1 in
      EListEnumeration (a, condense_expr e2)
  | ListComprehension (e, generators) ->
      let body = condense_expr e in
      EListComprehension (body, List.concat_map condense_generator generators)
  | RecordLit fields ->
      ERecordLit
        (List.map
           (fun (name, expr) ->
             pop_named "field" name;
             (name, condense_expr expr))
           fields)
  | RecordUpdate (record_expr, updates) ->
      let r = condense_expr record_expr in
      ERecordUpdate
        ( r,
          List.map
            (fun (name, expr) ->
              pop_named "field" name;
              (name, condense_expr expr))
            updates )
  | Place pos -> EString (Loc.where pos)
  | FieldAccess (factor, field_name, _) ->
      let base = condense_factor factor in
      pop_named "field" field_name;
      EFieldAccess (base, field_name)
  | MacroInvoke _ ->
      failwith "internal: macro invocation must be expanded before condense_factor"

(* Condense types *)

and condense_factor_type : factor_type -> mono_type = function
  | IntegerType -> IntType
  | StringType -> StringType
  | BooleanType -> BoolType
  | CharType -> CharType
  | UnitType -> UnitType
  | FloatType -> FloatType
  | TypeVarWritten i ->
      (match !id_queue with
      | None -> ()
      | Some _ -> ignore (pop_id_pos i));
      (* When converting a type var, we add the prefix `$written$_` so that the
         name will not conflict with any internal type variables that we use. *)
      if String.equal i "_" then fresh_type_var () else TypeVar ("$written(" ^ i ^ ")")
  | TypeName t ->
      pop_named "type_ref" t;
      TypeName t
  | ParenFactorType expr -> condense_compound_type expr
  | VectorType types -> VectorType (List.map condense_compound_type types)
  | ListType et -> CListType (condense_compound_type et)
  | TypeApp (name, args) -> (
      pop_named (if is_plain_type_var_name name then "tyvar" else "type_ref") name;
      (* [t] and list<t> both denote list types; list<t> avoids a CTypeApp that
         would hit "Type not found: list" during simplification. *)
      match (name, args) with
      | ("list" | "List"), [ elem ] -> CListType (condense_compound_type elem)
      | _ when is_plain_type_var_name name ->
          TCtorApp
            ( Type_arity.written_param_var name,
              List.map condense_compound_type args )
      | _ -> CTypeApp (name, List.map condense_compound_type args))
  | RecordTypeWritten fields ->
      RecordType
        (List.map
           (fun (name, ct) ->
             (match !id_queue with
             | None -> ()
             | Some _ -> ignore (pop_id_pos name));
             (name, condense_compound_type ct))
           fields)

and condense_compound_type : compound_type -> mono_type = function
  | BasicType bt -> condense_factor_type bt
  | FunctionType (i, o) ->
      let a = condense_factor_type i in
      FunctionType (a, condense_compound_type o)

(* Given a type, condense it into a mono_type, then just wrap it as a
   monomorphic c_type *)
and condense_type : compound_type -> c_type = function
  | ct ->
      let mono_t = condense_compound_type ct in
      Mono mono_t

(* The annotations inside the pattern are checked by a guard after it. *)
and condense_generator ((pat, expr) : generator) : (c_pat * c_expr) list =
  let p, check = condense_annotated_pat pat in
  let source = condense_expr expr in
  match check (EBool true) with
  | EBool _ -> [ (p, source) ]
  | guard -> [ (p, source); (CBoolPat true, EBop (CCons, guard, ENil)) ]

and cons_from_list : c_expr list -> c_expr = function
  | [] -> ENil
  | e :: es -> EBop (CCons, e, cons_from_list es)

(** Replace free [EId] keys in [sub] (mapping to arbitrary expressions). *)
let rec subst_c_expr ?(op_of = fun _ op _ _ -> op) (sub : (string * c_expr) list) (e : c_expr) : c_expr =
  let s = subst_c_expr ~op_of sub in
  let subst_c_expr = subst_c_expr ~op_of in
  let remove_captured p =
    let bound = c_pat_bound_vars p in
    List.filter (fun (k, _) -> not (List.mem k bound)) sub
  in
  match e with
  | EId (x, _) -> (
      match List.assoc_opt x sub with
      | Some (EId (y, None)) when String.equal x y -> e
      | Some e' -> e'
      | None -> e)
  | EApp (a, b) -> EApp (s a, s b)
  | EFunction (p, t, b) -> EFunction (p, t, subst_c_expr (remove_captured p) b)
  | EBind (p, t, e1, e2, r) -> EBind (p, t, s e1, subst_c_expr (remove_captured p) e2, r)
  | EBindRec (p, t, e1, e2, r) ->
      let sub' = remove_captured p in
      EBindRec (p, t, subst_c_expr sub' e1, subst_c_expr sub' e2, r)
  | EBindMutRec (bs, body) ->
      let all_bound = List.concat_map (fun (p, _, _, _, _) -> c_pat_bound_vars p) bs in
      let sub' = List.filter (fun (k, _) -> not (List.mem k all_bound)) sub in
      EBindMutRec
        (List.map (fun (p, t, e1, r, n) -> (p, t, subst_c_expr sub' e1, r, n)) bs,
         subst_c_expr sub' body)
  | ETernary (a, b, c) -> ETernary (s a, s b, s c)
  | ESwitch (scr, brs, w) ->
      ESwitch (s scr, List.map (fun (p, e') -> (p, subst_c_expr (remove_captured p) e')) brs, w)
  | EBop (op, a, b) -> EBop (op_of sub op a b, s a, s b)
  | EVector es -> EVector (List.map s es)
  | EListComprehension (e, gens) ->
      (* Each generator binds its names in the ones after it and in [e]. *)
      let sub', gens =
        List.fold_left_map
          (fun sub (p, ge) ->
            let bound = c_pat_bound_vars p in
            (List.filter (fun (k, _) -> not (List.mem k bound)) sub, (p, subst_c_expr sub ge)))
          sub gens
      in
      EListComprehension (subst_c_expr sub' e, gens)
  | ERecordLit fs -> ERecordLit (List.map (fun (n, e') -> (n, s e')) fs)
  | ERecordUpdate (e', fs) ->
      ERecordUpdate (s e', List.map (fun (n, e'') -> (n, s e'')) fs)
  | EFieldAccess (e', f) -> EFieldAccess (s e', f)
  | EListEnumeration (a, b) -> EListEnumeration (s a, s b)
  | (EBool _ | EString _ | EUnit | EInt _ | EChar _ | EFloat _ | ENil) as leaf
    -> leaf

(** The method [meth] of an own instance of [cls], of which the program defines
    the methods [defined]. Where it compares its two arguments with the operator
    that it says the meaning of, as in [(==) a b = a == b] or in
    [compare a b = if a < b then LT else ...], the values themselves are
    compared ([CPlain]): the instance would use itself forever. *)
let compares_own_arguments ~(cls : string) ~(defined : string list) (meth : string) (e : c_expr) : c_expr =
  let itself op =
    match comparison_method op with
    | Some (c, m) ->
        String.equal c cls
        && (String.equal m meth
           || ((String.equal meth "compare" || String.equal meth "==") && not (List.mem m defined)))
    | None -> false
  in
  match e with
  | EFunction (CIdPat a, _, EFunction (CIdPat b, _, _)) when not (String.equal a b) ->
      let arguments sub x y =
        match (x, y) with
        | EId (x, _), EId (y, _) ->
            ((String.equal x a && String.equal y b) || (String.equal x b && String.equal y a))
            && List.mem_assoc x sub && List.mem_assoc y sub
        | _ -> false
      in
      let op_of sub op x y = if itself op && arguments sub x y then CPlain op else op in
      let rec body = function
        | EFunction (p, t, e) when List.mem p [ CIdPat a; CIdPat b ] -> EFunction (p, t, body e)
        | e ->
            (* Each name stands for itself, where it is still the argument. *)
            subst_c_expr ~op_of [ (a, EId (a, None)); (b, EId (b, None)) ] e
      in
      body e
  | e -> e

let sanitize_method_internal (s : string) : string =
  let buf = Buffer.create (String.length s * 3) in
  String.iter
    (fun c ->
      match c with
      | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9') as ch -> Buffer.add_char buf ch
      | '_' -> Buffer.add_string buf "__"
      | ch ->
          Buffer.add_char buf '_';
          Buffer.add_string buf (Printf.sprintf "%02x" (Char.code ch)))
    s;
  Buffer.contents buf

let internal_tc_id (dispatch_cls : string) (meth : string) : string =
  "__forge_tc_" ^ dispatch_cls ^ "_" ^ sanitize_method_internal meth

(** Whether [e] mentions [id] as [EId] (trait dict internals are unique). *)
let expr_refs_c_id : string -> c_expr -> bool = mentions_free

(** Order methods for dict binding: dependencies (other methods named in the
    rhs, at whatever type) come earlier. Self-reference is excluded (handled via [EBindRec]).
    On cycle, return [None] (caller falls back to [EBindMutRec]). *)
let topo_dict_methods (names : string list)
    (condensed : (string * c_expr) list) : (string * c_expr) list option =
  let prereqs m =
    let e = List.assoc m condensed in
    List.filter (fun m' -> (not (String.equal m m')) && expr_refs_c_id m' e) names
  in
  let deg = ref (List.map (fun n -> (n, List.length (prereqs n))) names) in
  let get n = List.assoc n !deg in
  let set n d =
    deg := List.map (fun (x, d0) -> if x = n then (x, d) else (x, d0)) !deg
  in
  let rec go emitted =
    if List.length emitted = List.length names then
      Some (List.map (fun m -> (m, List.assoc m condensed)) (List.rev emitted))
    else
      match
        List.find_opt (fun n -> (not (List.mem n emitted)) && get n = 0) names
      with
      | None -> None
      | Some u ->
          List.iter
            (fun v ->
              if (not (List.mem v emitted)) && List.mem u (prereqs v) then
                set v (get v - 1))
            names;
          go (u :: emitted)
  in
  go []

(** Stable emission order for multi-dict [impl] (unknown classes sort last). *)
let preferred_dict_order = [ "Functor"; "Applicative"; "Monad" ]

let dict_class_rank (c : string) : int =
  let rec go i = function
    | [] -> if c = "" then 2000 else 1000 + Char.code (String.get c 0)
    | h :: t -> if String.equal h c then i else go (i + 1) t
  in
  go 0 preferred_dict_order

type class_entry = {
  params : string list;
  param_arities : (string * int) list;
      (** Declared on this trait only — [CClassDecl]. *)
  declared_triples : (string * mono_type * string) list;
      (** Full method set for [impl Class] (inheritance + defaults). *)
  impl_spec : (string * mono_type * string * expr option) list;
}

let verify_requires_head (our_param : string)
    ((_super, head_ct) : string * compound_type) : unit =
  match head_ct with
  | BasicType (TypeVarWritten v) when v = our_param -> ()
  | BasicType (TypeName v) when v = our_param -> ()
  | _ ->
      failwith
        "forge: requires must use the trait type parameter (e.g. requires \
         Functor<f> when the trait is <f>)"

let merge_inherited_specs
    (acc : (string * mono_type * string * expr option) list)
    (more : (string * mono_type * string * expr option) list) :
    (string * mono_type * string * expr option) list =
  List.fold_left
    (fun a ((n, _, _, _) as item) ->
      if List.exists (fun (n', _, _, _) -> String.equal n' n) a then a
      else item :: a)
    acc more

(** Type aliases seen so far ([type P = { x: Int }], [type Pair<a> = (a, a)]):
    name -> parameters and body. *)
let type_aliases : (string * (string list * mono_type)) list ref = ref []

(** [m] with the aliases expanded, for instance heads and trait method
    signatures (record types are structural: [impl Show for P] is an
    instance for P's record type). *)
let rec expand_aliases (m : mono_type) : mono_type =
  let e = expand_aliases in
  match m with
  | TypeName n | CTypeApp (n, []) -> (
      match List.assoc_opt n !type_aliases with Some ([], body) -> e body | _ -> m)
  | CTypeApp (n, args) -> (
      let args = List.map e args in
      match List.assoc_opt n !type_aliases with
      | Some (params, body) when List.length params = List.length args ->
          let body =
            List.fold_left2
              (fun acc p a -> substitute_mono acc ("$written(" ^ p ^ ")") a)
              body params args
          in
          e body
      | _ -> CTypeApp (n, args))
  | FunctionType (a, b) -> FunctionType (e a, e b)
  | VectorType ts -> VectorType (List.map e ts)
  | CListType t -> CListType (e t)
  | RecordType fs -> RecordType (List.map (fun (n, t) -> (n, e t)) fs)
  | TCtorApp (w, args) -> TCtorApp (w, List.map e args)
  | _ -> m

(** Expand [trait] / [impl] into [CClassDecl] plus dictionary [let]s.
    Definitions must appear in order: each [impl] references a [trait] defined
    earlier in the same file. With [~unique_types:true] (a program, not a REPL
    session), declaring a type twice is an error, though a type of the prelude
    may be replaced. The first [prelude] definitions are the prelude's;
    [user_id_byte_min_after_prelude] is their number, and where the program
    starts in the source the identifier queue was made from. *)
let condense_program ?(user_id_byte_min_after_prelude : (int * int) option) ?(prelude = 0)
    ?(unique_types = false) (defns : defn list) : c_defn list =
  type_aliases := [];
  let prelude = match user_id_byte_min_after_prelude with Some (n, _) -> n | None -> prelude in
  let defns, prelude_n = expand_program_with_prelude ~rename_replaced:unique_types ~prelude defns in
  let user_id_byte_min_after_prelude =
    Stdlib.Option.map (fun (_, d) -> (prelude_n, d)) user_id_byte_min_after_prelude
  in
  user_region_byte_lo :=
    ( match user_id_byte_min_after_prelude with
    | Some (_, d) -> Some d
    | None -> None );
  prelude_defn_cap_count :=
    ( match user_id_byte_min_after_prelude with
    | Some (n, _) -> Some n
    | None -> None );
  let defn_idx = ref 0 in
  let before_top_level_defn () =
    current_processing_defn_idx := !defn_idx;
    match user_id_byte_min_after_prelude with
    | Some (prelude_n, delta) when !defn_idx = prelude_n ->
        id_user_byte_min := Some delta
    | _ -> ()
  in
  let after_top_level_defn () = incr defn_idx in
  let record_ctor_arities (seen : (string * int) list) (d : defn) :
      (string * int) list =
    match d with
    | TypeDef (name, params, _) -> (name, List.length params) :: seen
    | SumTypeDef (name, params, _) -> (name, List.length params) :: seen
    | SumTypeDefRec (name, params, _) -> (name, List.length params) :: seen
    | SumTypeDefMutRec group ->
        List.fold_left
          (fun acc (name, params, _) -> (name, List.length params) :: acc)
          seen group
    | _ -> seen
  in
  let user_types : (string, unit) Hashtbl.t = Hashtbl.create 16 in
  let check_type_names (d : defn) : unit =
    let in_prelude =
      match user_id_byte_min_after_prelude with
      | Some (n, _) -> !defn_idx < n
      | None -> false
    in
    let declare name =
      (* Written in a type, [color] is a type variable. *)
      let own = List.hd (List.rev (String.split_on_char '.' name)) in
      if own <> "" && own.[0] >= 'a' && own.[0] <= 'z' then
        failwith
          (Printf.sprintf "a type's name must start with an upper-case letter: write `%s`, not `%s`"
             (String.capitalize_ascii own) own);
      if unique_types && not in_prelude then
        if Hashtbl.mem user_types name then failwith ("type " ^ name ^ " is already defined")
        else Hashtbl.replace user_types name ()
    in
    let sum (name, _, ctors) =
      declare name;
      ignore
        (List.fold_left
           (fun seen (c, _) ->
             if List.mem c seen then
               failwith ("constructor " ^ c ^ " appears twice in type " ^ name);
             c :: seen)
           [] ctors)
    in
    match d with
    | TypeDef (name, _, _) -> declare name
    | SumTypeDef (n, p, c) | SumTypeDefRec (n, p, c) -> sum (n, p, c)
    | SumTypeDefMutRec group -> List.iter sum group
    | _ -> ()
  in
  (* Give the definitions added to [acc] since the last call the position of
     the source definition they come from, and move on to the next. *)
  let located = ref [] in
  let held_queue = ref None in
  let instance_places : (string, Loc.t) Hashtbl.t = Hashtbl.create 16 in
  let release_queue () =
    if !held_queue <> None then (
      id_queue := !held_queue;
      held_queue := None)
  in
  let next_defn (acc : c_defn list) (rest : defn list) : unit =
    let rec go l =
      if l != !located then
        match l with
        | d :: tl ->
            Loc.record_c d !Loc.current;
            go tl
        | [] -> ()
    in
    go acc;
    located := acc;
    match rest with
    | d :: _ ->
        Loc.enter d;
        (* The queue has no tokens of an imported file, whose definitions would
           take those of the program. *)
        (match (!Loc.current, !id_queue) with
        | _ when !files_in_queue -> ()
        | Some { Loc.file = Some _; _ }, Some q ->
            held_queue := Some q;
            id_queue := None
        | Some { Loc.file = Some _; _ }, None -> ()
        | _ -> release_queue ());
        Loc.name :=
          (match d with
          | Defn (SubPat (IdPat x), _, _, _, _, _) | DefnRec (SubPat (IdPat x), _, _, _, _, _)
          | DefnMutRec ((SubPat (IdPat x), _, _, _, _, _) :: _) ->
              x
          | _ -> "")
    | [] ->
        release_queue ();
        Loc.current := None
  in
  let rec walk (classes : (string * class_entry) list)
      (seen_ctors : (string * int) list) (seen_instances : string list)
      (acc : c_defn list) (defns : defn list) =
    next_defn acc defns;
    match defns with
    | [] -> List.rev acc
    | ClassDef (name, param_specs, requires, items) :: rest ->
        before_top_level_defn ();
        let params = List.map fst param_specs in
        if params = [] then
          failwith "forge: trait needs a type parameter list <a> (MVP)";
        let params_uniq = List.sort_uniq String.compare params in
        if List.length params_uniq <> List.length params then
          failwith "forge: duplicate type parameter in trait";
        if List.exists (fun (n, _) -> String.equal n name) classes then
          failwith ("forge: duplicate trait: " ^ name);
        if List.length params <> 1 then
          failwith
            "forge: exactly one trait type parameter is supported in \
             this MVP";
        let our_param = List.hd params in
        List.iter (verify_requires_head our_param) requires;
        let own_vals =
          List.filter_map
            (function
              | TraitVal (m, ct) -> Some (m, ct)
              | TraitLet _ -> None)
            items
        in
        let own_lets =
          List.filter_map
            (function
              | TraitLet (m, e) -> Some (m, e)
              | TraitVal _ -> None)
            items
        in
        let lets_map = own_lets in
        let inherited =
          List.fold_left
            (fun acc_req (super, _head) ->
              match List.assoc_opt super classes with
              | None ->
                  failwith
                    ("forge: trait " ^ name ^ " requires unknown trait '"
                   ^ super ^ "'")
              | Some super_entry ->
                  merge_inherited_specs acc_req super_entry.impl_spec)
            [] requires
        in
        let own_names = List.map fst own_vals in
        let own_names_uniq = List.sort_uniq String.compare own_names in
        if List.length own_names_uniq <> List.length own_names then
          failwith ("forge: duplicate method name in trait " ^ name);
        List.iter
          (fun (ln, _) ->
            if not (List.mem ln own_names) then
              failwith
                ("forge: trait " ^ name ^ ": default let for '" ^ ln
               ^ "' has no matching val in this trait"))
          lets_map;
        let methods_mono_raw_own =
          List.map (fun (m, ct) -> (m, expand_aliases (condense_compound_type ct))) own_vals
        in
        let inherited_types = List.map (fun (_, mt, _, _) -> mt) inherited in
        let param_arities_inferred =
          Type_arity.infer_inter_param_arities params
            (inherited_types @ List.map snd methods_mono_raw_own)
        in
        let param_arities =
          List.map
            (fun (p, explicit) ->
              let inferred = List.assoc p param_arities_inferred in
              if explicit >= 0 then (
                if inferred > 0 && inferred <> explicit then
                  failwith
                    ("forge: trait " ^ name ^ ": explicit arity for " ^ p
                   ^ " does not match use in method signatures (expected "
                   ^ string_of_int explicit ^ ", inferred "
                   ^ string_of_int inferred ^ ")");
                (p, explicit))
              else (p, inferred))
            param_specs
        in
        let methods_mono_own =
          List.map
            (fun (m, mt) ->
              (m, Type_arity.replace_inter_heads_with_tctor ~params mt))
            methods_mono_raw_own
        in
        let declared_triples =
          List.map (fun (m, mt) -> (m, mt, name)) methods_mono_own
        in
        let own_meth_names = List.map fst own_vals in
        let impl_spec =
          List.filter
            (fun (n, _, _, _) -> not (List.mem n own_meth_names))
            inherited
          @ List.map
              (fun (m, mt) -> (m, mt, name, List.assoc_opt m lets_map))
              methods_mono_own
        in
        let default_lets =
          List.map (fun (m, e) -> (m, condense_expr e)) lets_map
        in
        let decl =
          CClassDecl (name, params, declared_triples, default_lets)
        in
        register_class_methods name (List.map (fun (m, _, _) -> m) declared_triples);
        let entry = { params; param_arities; declared_triples; impl_spec } in
        after_top_level_defn ();
        walk ((name, entry) :: classes) seen_ctors seen_instances (decl :: acc)
          rest
    | InstanceDef (cls, inst_ct, impl_requires, impls) :: rest ->
        before_top_level_defn ();
        (
        match List.assoc_opt cls classes with
        | None ->
            failwith
              ("forge: impl for unknown trait '" ^ cls
             ^ "' - declare the trait above this impl")
        | Some entry -> (
            match entry.params with
            | [ p ] ->
                let inst_mono = expand_aliases (condense_compound_type inst_ct) in
                let arity = List.assoc p entry.param_arities in
                (* [impl C for List], where [C] is for an [f<a>], is [impl C for [a]]. *)
                let inst_mono =
                  match inst_mono with
                  | TypeName "List" when arity = 1 -> CListType (TypeVar "$written(a)")
                  | t -> t
                in
                Type_arity.validate_impl_head ~class_name:cls
                  ~required_arity:arity ~seen_ctors inst_mono;
                let w = Type_arity.written_param_var p in
                let subst mt =
                  Type_arity.substitute_instance_in_mono ~written_var:w
                    ~inst:inst_mono arity mt
                in
                let requires_mono =
                  List.map
                    (fun (req_cls, req_ct) ->
                      match List.assoc_opt req_cls classes with
                      | None ->
                          failwith
                            ("forge: impl requires unknown trait '" ^ req_cls
                           ^ "'")
                      | Some _ -> (req_cls, condense_compound_type req_ct))
                    impl_requires
                in
                let slug = mono_type_slug inst_mono in
                let impl_names = List.map fst impls in
                let impl_uniq = List.sort_uniq String.compare impl_names in
                if List.length impl_uniq <> List.length impl_names then
                  failwith ("forge: duplicate method in impl of " ^ cls);
                List.iter
                  (fun (m, _) ->
                    match
                      List.find_opt
                        (fun (n, _, _, _) -> String.equal n m)
                        entry.impl_spec
                    with
                    | None ->
                        failwith ("forge: impl of " ^ cls ^ " has unknown method: " ^ m)
                    | Some (_, _, d, _) when not (String.equal d cls) ->
                        failwith
                          ("forge: method '" ^ m ^ "' belongs to trait '" ^ d
                         ^ "'; provide it in impl " ^ d ^ " instead")
                    | _ -> ())
                  impls;
                List.iter
                  (fun (m, _, d, def) ->
                    if String.equal d cls then
                      let has_impl = List.mem m impl_names in
                      let has_def =
                        match def with
                        | None -> false
                        | Some _ -> true
                      in
                      if (not has_impl) && not has_def then
                        failwith ("forge: impl of " ^ cls ^ " is missing method: " ^ m))
                  entry.impl_spec;
                let dispatch_classes = [ cls ]
                in
                (* An instance that says how [==] or [<] compare *)
                let own =
                  let compares m result =
                    match List.find_opt (fun (n, _, _, _) -> String.equal n m) entry.impl_spec with
                    | Some (_, mt, d, _) ->
                        String.equal d cls && subst mt = FunctionType (inst_mono, FunctionType (inst_mono, result))
                    | None -> false
                  in
                  !defn_idx >= prelude_n
                  &&
                  match cls with
                  | "Eq" -> compares "==" BoolType
                  | "Ord" ->
                      compares "compare" (CTypeApp ("Ordering", [])) || compares "compare" (TypeName "Ordering")
                  | _ -> false
                in
                let derived = ref false in
                (* In the order of the source, for the identifier queue *)
                let written =
                  lazy
                    (List.map
                       (fun (meth, e) ->
                         let e = condense_expr e in
                         if not own then (meth, e)
                         else (
                           (match e with EFunction (CIdPat "__x", _, _) -> derived := true | _ -> ());
                           (meth, compares_own_arguments ~cls ~defined:impl_names meth e)))
                       impls)
                in
                let expr_for_method (meth : string) : c_expr =
                  match List.assoc_opt meth (Lazy.force written) with
                  | Some e -> e
                  | None -> (
                      match
                        List.find_opt
                          (fun (n, _, _, _) -> String.equal n meth)
                          entry.impl_spec
                      with
                      | Some (_, _, _, Some def) ->
                          (* Its names are in the trait, not here. *)
                          let queue = !id_queue in
                          id_queue := None;
                          Fun.protect ~finally:(fun () -> id_queue := queue) (fun () -> condense_expr def)
                      | _ ->
                          failwith ("forge: internal: missing body for " ^ meth)
                      )
                in
                (* Identity method bodies [fn x -> x] are typed as ['a -> 'a] in
                   isolation; native lowering then defaults ['] to [int]. For
                   forged dicts, pin the parameter type to the trait's domain. *)
                let annotate_identity_efun_from_mono (mt : mono_type)
                    (e : c_expr) : c_expr =
                  match (mt, e) with
                  | ( FunctionType (dom, _),
                      EFunction (CIdPat x, None, EId (y, _)) )
                    when String.equal x y ->
                      EFunction (CIdPat x, Some (Mono dom), EId (y, None))
                  | _, _ -> e
                in
                let build_dict_expr (dispatch_d : string)
                    (fields : (string * mono_type) list) : c_expr =
                  let names = List.map fst fields in
                  let internals =
                    List.map (fun m -> (m, internal_tc_id dispatch_d m)) names
                  in
                  (* A method that uses the name of one, its own or another,
                     means the trait's method, at any type: [compare] of a
                     field in an [impl Ord]. Those that turn out to be this
                     instance's refer to the definitions made here, once the
                     types are known. *)
                  let condensed =
                    List.map
                      (fun m ->
                        (m, annotate_identity_efun_from_mono (List.assoc m fields) (expr_for_method m)))
                      names
                  in
                  let record =
                    ERecordLit
                      (List.map (fun (m, intid) -> (m, eid_none intid)) internals)
                  in
                  (* The type of the method for this instance. (Without it, a
                     recursive method would be generalised over the instance
                     type's parts, and one that only uses the others would be
                     for every instance.) Its variables are its own. *)
                  let method_ann m =
                    let vars : (string * mono_type) list ref = ref [] in
                    let fresh v =
                      match List.assoc_opt v !vars with
                      | Some t -> t
                      | None ->
                          let t = fresh_type_var () in
                          vars := (v, t) :: !vars;
                          t
                    in
                    let rec own (t : mono_type) : mono_type =
                      match t with
                      | TypeVar v -> fresh v
                      | TCtorApp (v, ts) -> (
                          match fresh v with
                          | TypeVar v -> TCtorApp (v, List.map own ts)
                          | _ -> t)
                      | FunctionType (a, b) -> FunctionType (own a, own b)
                      | CListType t -> CListType (own t)
                      | VectorType ts -> VectorType (List.map own ts)
                      | CTypeApp (n, ts) -> CTypeApp (n, List.map own ts)
                      | RecordType fs -> RecordType (List.map (fun (n, t) -> (n, own t)) fs)
                      | FixedPoint (n, t) -> FixedPoint (n, own t)
                      | IntType | BoolType | StringType | CharType | UnitType | FloatType | TypeName _ -> t
                    in
                    Some (Mono (own (List.assoc m fields)))
                  in
                  let bind_chain ordered =
                    List.fold_right
                      (fun (m, e) acc ->
                        let intid = internal_tc_id dispatch_d m in
                        match e with
                        | EFunction _ -> EBindRec (CIdPat intid, method_ann m, e, acc, None)
                        | _ when expr_refs_c_id m e -> EBindRec (CIdPat intid, method_ann m, e, acc, None)
                        | _ -> EBind (CIdPat intid, method_ann m, e, acc, None))
                      ordered record
                  in
                  match topo_dict_methods names condensed with
                  | Some ordered -> bind_chain ordered
                  | None ->
                      EBindMutRec
                        ( List.map
                            (fun (m, intid) ->
                              (CIdPat intid, method_ann m, List.assoc m condensed, None, 0))
                            internals,
                          record )
                in
                let new_seen, new_cdefns =
                  List.fold_left
                    (fun (seen_acc, cdefns_acc) dispatch_d ->
                      let fields_here =
                        List.filter_map
                          (fun (m, mt, d, _) ->
                            if String.equal d dispatch_d then Some (m, mt)
                            else None)
                          entry.impl_spec
                      in
                      let field_types =
                        List.map (fun (m, mt) -> (m, subst mt)) fields_here
                      in
                      let expected = RecordType field_types in
                      let key = dispatch_d ^ "#" ^ slug in
                      if List.mem key seen_acc then
                        failwith
                          ("forge: duplicate impl of " ^ dispatch_d ^ " for "
                         ^ string_of_mono_type inst_mono
                         ^
                         match (Hashtbl.find_opt instance_places key, !Loc.current) with
                         | Some other, Some here when other.Loc.file <> here.Loc.file ->
                             let file, line = !Loc.resolve other in
                             if String.equal file Loc.prelude_file then ""
                             else Printf.sprintf " (the other one is at %s:%d)" (Filename.basename file) line
                         | _ -> "");
                      Stdlib.Option.iter (Hashtbl.replace instance_places key) !Loc.current;
                      let dict_name =
                        dict_for_instance ~class_name:dispatch_d inst_mono
                      in
                      let body = build_dict_expr dispatch_d field_types in
                      (* To require a trait is to require those it requires: with
                         [requires Monoid<w>], the methods can use [++] on a
                         [w]. Only those whose methods are used are added. *)
                      let requires_mono =
                        let used c =
                          match List.assoc_opt c classes with
                          | None -> []
                          | Some e ->
                              List.filter_map
                                (fun (m, _, owner, _) -> if expr_refs_c_id m body then Some owner else None)
                                e.impl_spec
                        in
                        List.fold_left
                          (fun acc (c, t) ->
                            List.fold_left
                              (fun acc owner -> if List.mem (owner, t) acc then acc else acc @ [ (owner, t) ])
                              acc (used c))
                          requires_mono requires_mono
                      in
                      let own = own && not !derived in
                      (match List.find_opt (fun (c, _) -> c <> "Eq" && c <> "Ord") requires_mono with
                      | Some (c, _) when own ->
                          failwith
                            ("forge: impl of " ^ cls ^ " can only require Eq and Ord, not " ^ c
                           ^ ": `==` and `<` use it for every type")
                      | _ -> ());
                      register_instance
                        {
                          inst_own = own;
                          inst_class = dispatch_d;
                          inst_head = inst_mono;
                          inst_dict = dict_name;
                          inst_requires = requires_mono;
                        };
                      let cdefn =
                        CDefn
                          ( CIdPat dict_name,
                            requires_mono,
                            Some (Mono expected),
                            body,
                            None,
                            0 )
                      in
                      (key :: seen_acc, cdefn :: cdefns_acc))
                    (seen_instances, []) dispatch_classes
                in
                after_top_level_defn ();
                walk classes seen_ctors new_seen
                  (List.rev_append new_cdefns acc)
                  rest
            | _ -> failwith "forge: internal trait arity"))
    | (SumTypeDefRec ("List", _, ctors) as d) :: rest
      when List.exists (fun (n, _) -> n = "[]") ctors
           && List.exists (fun (n, _) -> n = "(::)") ctors ->
        (* Still run condensation to keep the lexer id-queue in sync with
           [condense_*] traversal (we discard the result to avoid duplicate List
           definitions in the condensed program). *)
        before_top_level_defn ();
        ignore (condense_defn d);
        after_top_level_defn ();
        walk classes seen_ctors seen_instances acc rest
    | d :: rest ->
        before_top_level_defn ();
        check_type_names d;
        let seen_ctors' = record_ctor_arities seen_ctors d in
        let c = condense_defn d in
        (match c with
        | CTypeAlias (name, params, body) -> type_aliases := (name, (params, body)) :: !type_aliases
        | _ -> ());
        after_top_level_defn ();
        walk classes seen_ctors' seen_instances (c :: acc) rest
  in
  walk [] [] [] [] defns

let rec all_type_vars_in_type : mono_type -> string list = function
  | IntType | FloatType | BoolType | StringType | CharType | UnitType -> []
  | TypeVar v -> [ v ]
  | FunctionType (i, o) ->
      all_type_vars_in_type i @ all_type_vars_in_type o
      |> List.sort_uniq compare
  | VectorType types ->
      List.concat (List.map all_type_vars_in_type types)
      |> List.sort_uniq compare
  | CListType et -> all_type_vars_in_type et
  | TypeName _ -> []
  | CTypeApp (_, args) ->
      List.concat (List.map all_type_vars_in_type args)
      |> List.sort_uniq compare
  | TCtorApp (_, args) ->
      List.concat (List.map all_type_vars_in_type args)
      |> List.sort_uniq compare
  | FixedPoint (_, body) -> all_type_vars_in_type body
  | RecordType fields ->
      List.concat (List.map (fun (_, t) -> all_type_vars_in_type t) fields)
      |> List.sort_uniq compare
