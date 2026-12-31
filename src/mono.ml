(** Typed monomorphisation for the native back end.

    Input: a class-free program (after {!Specialize}). Every top-level
    definition is type-checked again with {!Typecheck.type_logging} on, which
    records the inferred type of every node; under the solution of its
    definition, and the instantiation of the copy being built, every node then
    has a concrete type.

    A polymorphic binding that is not a function ([let xs = \[\]],
    [let (a, b) = ...]) is evaluated once, where it is defined, like any other
    (see {!sharing}).

    Output: a {!Tast.program} in which every polymorphic function (top-level or
    local) is copied once per type it is used at. A type variable that no use
    determines (the element type of an unused [\[\]], say) is [Unit]: by
    parametricity no value of that type is ever inspected. *)

open Cexpr
open Tast
module T = Typecheck
module SM = Map.Make (String)

exception Unsupported of string

let unsupported msg = raise (Unsupported msg)

(* ------------------------------------------------------------------------ *)
(* Types                                                                    *)
(* ------------------------------------------------------------------------ *)

(** A solution (or an instantiation): type variable -> type. *)
type subst = (string, mono_type) Hashtbl.t

let solution (eqs : T.type_equations) : subst =
  let h = Hashtbl.create 256 in
  (match T.reduce_eq eqs [] with
  | s ->
      List.iter
        (fun (k, t) ->
          match k with TypeVar v -> if not (Hashtbl.mem h v) then Hashtbl.add h v t | _ -> ())
        s
  | exception _ -> ());
  h

let rec resolve (s : subst) (t : mono_type) : mono_type =
  let r = resolve s in
  match t with
  | TypeVar v -> (
      match Hashtbl.find_opt s v with
      | Some (TypeVar v') when String.equal v v' -> t
      | Some t' -> r t'
      | None -> t)
  | TCtorApp (w, args) -> (
      let args = List.map r args in
      match r (TypeVar w) with
      | TypeVar w' -> TCtorApp (w', args)
      | TypeName n -> CTypeApp (n, args)
      | CTypeApp (n, pre) -> CTypeApp (n, pre @ args)
      | CListType _ -> ( match args with [ e ] -> CListType e | _ -> TCtorApp (w, args))
      | _ -> TCtorApp (w, args))
  | FunctionType (a, b) -> FunctionType (r a, r b)
  | VectorType ts -> VectorType (List.map r ts)
  | CListType a -> CListType (r a)
  | CTypeApp (n, args) -> CTypeApp (n, List.map r args)
  | FixedPoint (n, b) -> FixedPoint (n, r b)
  | RecordType fs -> RecordType (T.flatten_record_fields (List.map (fun (n, t) -> (n, r t)) fs))
  | IntType | FloatType | BoolType | StringType | CharType | UnitType | TypeName _ -> t

let rec fix_args (name : string) (b : mono_type) : mono_type list option =
  match b with
  | CTypeApp (n, args) when String.equal n name -> Some args
  | FixedPoint (_, b') -> fix_args name b'
  | _ -> None

(** Type declarations ([type_env]) in scope, for aliases. *)
let type_env : T.type_env ref = ref []

let is_sum_def (name : string) (def : mono_type) : bool =
  match def with
  | CTypeApp (n, _) | FixedPoint (n, _) -> String.equal n name
  | _ -> false

let rec subst_named (sub : (string * mono_type) list) (t : mono_type) : mono_type =
  (* [resolve] goes on inside what it puts in, and the types in [sub] can have
     variables of the same names: rename those of [t] first. *)
  let apart = Hashtbl.create 4 and h = Hashtbl.create 4 in
  List.iter
    (fun (v, ty) ->
      Hashtbl.replace apart v (TypeVar ("parameter " ^ v));
      Hashtbl.replace h ("parameter " ^ v) ty)
    sub;
  resolve h (resolve apart t)

(** The canonical concrete form of a type (see {!Tast}). *)
and norm (t : mono_type) : mono_type =
  match t with
  | TypeVar _ | TCtorApp _ -> UnitType
  | IntType | FloatType | BoolType | StringType | CharType | UnitType -> t
  | CListType a -> CListType (norm a)
  | VectorType ts -> VectorType (List.map norm ts)
  | FunctionType (a, b) -> FunctionType (norm a, norm b)
  | RecordType fs ->
      let fs = List.filter (fun (f, _) -> f <> row_field) (T.flatten_record_fields fs) in
      RecordType (List.sort (fun (a, _) (b, _) -> compare a b) (List.map (fun (f, t) -> (f, norm t)) fs))
  | CTypeApp ("List", [ a ]) -> CListType (norm a)
  | CTypeApp (name, args) -> expand_alias name (List.map norm args)
  | TypeName name -> expand_alias name []
  | FixedPoint (name, b) -> (
      match fix_args name b with
      | Some args -> norm (CTypeApp (name, args))
      | None -> CTypeApp (name, []))

and expand_alias (name : string) (args : mono_type list) : mono_type =
  match List.find_opt (fun (n, _, _) -> String.equal n name) !type_env with
  | Some (_, params, def) when (not (is_sum_def name def)) && List.length params = List.length args ->
      norm (subst_named (List.combine params args) def)
  | _ -> CTypeApp (name, args)

let type_key (t : mono_type) : string = C_to_string.string_of_mono_type t

(** Bind the variables of [pat] (a scheme's type) so that it becomes the
    concrete type [t]. *)
let rec match_ty (theta : subst) (pat : mono_type) (t : mono_type) : unit =
  let bind v ty = if not (Hashtbl.mem theta v) then Hashtbl.replace theta v ty in
  let pairs ps ts = if List.length ps = List.length ts then List.iter2 (match_ty theta) ps ts in
  match (pat, t) with
  | TypeVar v, _ -> bind v t
  | TCtorApp (w, ps), CTypeApp (n, ts) when List.length ts >= List.length ps ->
      let k = List.length ts - List.length ps in
      let pre = List.filteri (fun i _ -> i < k) ts in
      let post = List.filteri (fun i _ -> i >= k) ts in
      bind w (if pre = [] then TypeName n else CTypeApp (n, pre));
      pairs ps post
  | TCtorApp (w, [ p ]), CListType e ->
      bind w (CListType UnitType);
      match_ty theta p e
  | FunctionType (a, b), FunctionType (c, d) ->
      match_ty theta a c;
      match_ty theta b d
  | CListType a, CListType b -> match_ty theta a b
  | CTypeApp ("List", [ a ]), _ -> match_ty theta (CListType a) t
  | VectorType ps, VectorType ts -> pairs ps ts
  | CTypeApp (_, ps), CTypeApp (_, ts) -> pairs ps ts
  | FixedPoint (n, b), _ -> (
      match fix_args n b with Some args -> match_ty theta (CTypeApp (n, args)) t | None -> ())
  | RecordType pfs, RecordType tfs -> (
      let pfs = T.flatten_record_fields pfs in
      List.iter
        (fun (f, pt) ->
          if f <> row_field then
            match List.assoc_opt f tfs with Some tt -> match_ty theta pt tt | None -> ())
        pfs;
      match List.assoc_opt row_field pfs with
      | Some (TypeVar r) ->
          bind r (RecordType (List.filter (fun (f, _) -> not (List.mem_assoc f pfs)) tfs))
      | _ -> ())
  | _ -> ()

(** Pair the type variables of [a] with those at the same places in [b]
    (the same type, solved separately: unifying record rows creates fresh
    variables, so two solutions of one set of equations may name them
    differently). *)
let rec align (acc : (string * string) list ref) (a : mono_type) (b : mono_type) : unit =
  let pairs xs ys = if List.length xs = List.length ys then List.iter2 (align acc) xs ys in
  match (a, b) with
  | TypeVar v, TypeVar w -> if not (List.mem_assoc v !acc) then acc := (v, w) :: !acc
  | TCtorApp (v, xs), TCtorApp (w, ys) ->
      if not (List.mem_assoc v !acc) then acc := (v, w) :: !acc;
      pairs xs ys
  | FunctionType (a1, a2), FunctionType (b1, b2) ->
      align acc a1 b1;
      align acc a2 b2
  | CListType x, CListType y | FixedPoint (_, x), FixedPoint (_, y) -> align acc x y
  | VectorType xs, VectorType ys | CTypeApp (_, xs), CTypeApp (_, ys) -> pairs xs ys
  | RecordType fs, RecordType gs ->
      let fs = T.flatten_record_fields fs and gs = T.flatten_record_fields gs in
      List.iter (fun (n, t) -> match List.assoc_opt n gs with Some u -> align acc t u | None -> ()) fs
  | _ -> ()

let rec scheme_parts (t : c_type) : string list * mono_type =
  match t with
  | PolyType (v, t) ->
      let vs, m = scheme_parts t in
      (v :: vs, m)
  | Constrained (_, t) -> scheme_parts t
  | Mono m -> ([], m)

(* ------------------------------------------------------------------------ *)
(* Environment                                                              *)
(* ------------------------------------------------------------------------ *)

let static_env : static_env ref = ref []

(** [\[\]] is a constant constructor, so all its occurrences are one
    physical node; {!freshen} replaces each by [__nil ()], a distinct node
    whose type the type checker records. *)
let nil_name = "__forge_nil"

let nil_scheme : c_type = PolyType ("a", Mono (FunctionType (UnitType, CListType (TypeVar "a"))))
let ctor_env : T.constructor_env ref = ref []

let prims : string list =
  List.filter_map
    (fun (n, v, _) -> match v with BuiltInFunction _ -> Some n | _ -> None)
    Env.built_ins

let ctor_tag (c : string) : int option =
  List.find_map
    (fun (_, _, ctors) ->
      let rec go i = function
        | [] -> None
        | (c', _) :: rest -> if String.equal c c' then Some i else go (i + 1) rest
      in
      go 0 ctors)
    !ctor_env

(** Payload type of constructor [c] in a value of the concrete type [t]. *)
let ctor_payload (c : string) (t : mono_type) : mono_type option =
  match List.assoc_opt c !static_env with
  | None -> unsupported ("unknown constructor " ^ c)
  | Some sch -> (
      let _, m = scheme_parts sch in
      match m with
      | FunctionType (payload, result) ->
          let theta = Hashtbl.create 4 in
          match_ty theta result t;
          Some (norm (resolve theta payload))
      | _ -> None)

(* ------------------------------------------------------------------------ *)
(* Top-level definitions                                                    *)
(* ------------------------------------------------------------------------ *)

type top_kind =
  | KFun of c_expr  (** a function; body is a lambda *)
  | KVal of c_expr  (** a value *)
  | KPat  (** bound by a top-level pattern (monomorphic global) *)
  | KPoly of poly_val  (** a polymorphic value, or bound by the pattern of one *)

(** How the one value of a polymorphic binding serves uses at other types. *)
and sharing =
  | Shared
      (** as it is: the type variables only stand for absent parts (the
          elements of [\[\]], the payload of [None]), so the layout does not
          depend on them *)
  | Absent  (** there is no such value: the binding fails before any use *)
  | PerType  (** it holds polymorphic functions, whose code depends on the type *)

(** A binding [pat = rhs] (not a function) with polymorphic variables. *)
and poly_val = {
  v_pat : c_pat;
  v_rhs : c_expr;
  v_types : (string * mono_type) list;  (** variables of the pattern *)
  v_names : (string * string) list;  (** their names in [v_base] *)
  mutable v_base : bool;  (** used with its type variables set to [Unit] *)
  mutable v_copies : (string * (string * subst)) list;
      (** per variable and type (key): the name for the variable, and the
          instantiation *)
}

and top = { t_name : string; t_vars : string list; t_scheme : mono_type; t_kind : top_kind; t_sol : subst }

let tops : (string, top) Hashtbl.t = Hashtbl.create 256

(** Copy names, by [name|type]. *)
let copies : (string, string) Hashtbl.t = Hashtbl.create 256

(** Monomorphic functions already generated. *)
let generated : (string, unit) Hashtbl.t = Hashtbl.create 256

let funs : item list ref = ref []

(** Top-level names whose definition may print, directly or not. *)
let printing : (string, unit) Hashtbl.t = Hashtbl.create 64

(** The functions for the comparison of values of the types in the program that
    have their own [Eq] or [Ord], by {!own_key}, each with the value that says
    whether the instance is defined yet. *)
let own_functions : (string, string * string) Hashtbl.t = Hashtbl.create 16

let own_key (cls : string) (meth : string) (t : mono_type) : string = cls ^ "." ^ meth ^ "|" ^ type_key t

(** The comparisons in the copies so far that are still to be looked at: the
    trait, the method if the operator itself uses it, and the type. *)
let compared : (string * string option * mono_type) list ref = ref []

let counter = ref 0

let fresh (base : string) : string =
  incr counter;
  Printf.sprintf "%s__%d" base !counter

(* ------------------------------------------------------------------------ *)
(* Expressions                                                              *)
(* ------------------------------------------------------------------------ *)

(** A local variable: its unique name in the output, or a polymorphic
    binding copied per use. *)
type local = LMono of string | LPoly of local_poly | LVal of poly_val

and local_poly = {
  lp_name : string;
  lp_scheme : mono_type;
  lp_copies : (string * (string * subst)) list ref;  (** key -> name, instantiation *)
}

type ctx = { sol : subst; theta : subst; scope : local SM.t }

let ty_of (ctx : ctx) (t : mono_type) : mono_type = norm (resolve ctx.theta (resolve ctx.sol t))

let node_ty (ctx : ctx) (e : c_expr) : mono_type =
  match T.NodeTbl.find_opt T.node_types e with
  | Some t -> ty_of ctx t
  | None -> unsupported ("internal: no type for " ^ C_to_string.string_of_expr e)

let is_lambda = function EFunction _ -> true | _ -> false

(** {2 Polymorphic values} *)

(** The type of [e] under [ctx], its undetermined variables left as they are
    (where {!node_ty} makes them [Unit]). *)
let raw_ty (ctx : ctx) (e : c_expr) : mono_type =
  match T.NodeTbl.find_opt T.node_types e with
  | Some t -> resolve ctx.theta (resolve ctx.sol t)
  | None -> node_ty ctx e

(** [t] with an alias or a recursive type's wrapper at its head removed. *)
let rec head_form (t : mono_type) : mono_type =
  match t with
  | TypeName name -> head_form (CTypeApp (name, []))
  | CTypeApp ("List", [ a ]) -> CListType a
  | CTypeApp (name, args) -> (
      match List.find_opt (fun (n, _, _) -> String.equal n name) !type_env with
      | Some (_, params, def) when (not (is_sum_def name def)) && List.length params = List.length args ->
          head_form (subst_named (List.combine params args) def)
      | _ -> t)
  | FixedPoint (name, b) -> (
      match fix_args name b with Some args -> CTypeApp (name, args) | None -> CTypeApp (name, []))
  | _ -> t

let rec has_var (t : mono_type) : bool =
  match t with
  | TypeVar _ | TCtorApp _ -> true
  | FunctionType (a, b) -> has_var a || has_var b
  | VectorType ts | CTypeApp (_, ts) -> List.exists has_var ts
  | CListType a | FixedPoint (_, a) -> has_var a
  | RecordType fs -> List.exists (fun (_, t) -> has_var t) fs
  | IntType | FloatType | BoolType | StringType | CharType | UnitType | TypeName _ -> false

(** {!ctor_payload} without setting undetermined variables to [Unit]. *)
let raw_payload (c : string) (t : mono_type) : mono_type option =
  match List.assoc_opt c !static_env with
  | None -> None
  | Some sch -> (
      match snd (scheme_parts sch) with
      | FunctionType (payload, result) ->
          let theta = Hashtbl.create 4 in
          match_ty theta result t;
          Some (resolve theta payload)
      | _ -> None)

let sharing_of (t : mono_type) : sharing =
  let rec absent t =
    match head_form t with
    | TypeVar _ | TCtorApp _ -> true
    | VectorType ts -> List.exists absent ts
    | RecordType fs -> List.exists (fun (_, t) -> absent t) (T.flatten_record_fields fs)
    | _ -> false
  in
  let rec has_fun seen t =
    has_var t
    &&
    match head_form t with
    | FunctionType _ -> true
    | CListType a -> has_fun seen a
    | VectorType ts -> List.exists (has_fun seen) ts
    | RecordType fs -> List.exists (fun (_, t) -> has_fun seen t) fs
    | CTypeApp (name, args) as t ->
        List.exists (has_fun seen) args
        || (not (List.mem name seen))
           && List.exists
                (fun (n, _, ctors) ->
                  String.equal n name
                  && List.exists
                       (fun (c, _) ->
                         match raw_payload c t with
                         | Some p -> has_fun (name :: seen) p
                         | None -> false)
                       ctors)
                !ctor_env
    | _ -> false
  in
  if absent t then Absent else if has_fun [] t then PerType else Shared

(** The variables of [p], matched against type [t], with their types. *)
let rec pat_var_types (p : c_pat) (t : mono_type) : (string * mono_type) list =
  match (p, head_form t) with
  | CIdPat "_", _ -> []
  | CIdPat x, _ -> [ (x, t) ]
  | CConsPat (a, b), CListType e | CVariantPat ("::", Some (CVectorPat [ a; b ])), CListType e ->
      pat_var_types a e @ pat_var_types b t
  | CVectorPat ps, VectorType ts when List.length ps = List.length ts ->
      List.concat (List.map2 pat_var_types ps ts)
  | CRecordPat fs, RecordType tfs ->
      let tfs = T.flatten_record_fields tfs in
      List.concat_map
        (fun (f, q) ->
          match List.assoc_opt f tfs with
          | Some ft -> pat_var_types q ft
          | None -> unsupported ("internal: no field " ^ f))
        fs
  | CVariantPat (c, Some q), t' -> (
      match raw_payload c t' with
      | Some pt -> pat_var_types q pt
      | None -> unsupported ("constructor " ^ c ^ " has no payload"))
  | _ -> (
      match Condense.c_pat_bound_vars p with
      | [] -> []
      | _ -> unsupported "internal: a pattern does not have the type of its value")

(** Whether evaluating [e] does nothing but build a value. *)
let rec is_value (e : c_expr) : bool =
  match e with
  | EFunction _ | EInt _ | EFloat _ | EBool _ | EString _ | EChar _ | EUnit | ENil | EId _ -> true
  | EVector es -> List.for_all is_value es
  | ERecordLit fs -> List.for_all (fun (_, x) -> is_value x) fs
  | EBop (CCons, a, b) -> is_value a && is_value b
  | EApp (EId (("Array.__get_at" | "Array.__set_at"), _), EString _) -> true (* a function *)
  | EApp (EId (c, _), a) ->
      (String.equal c nil_name || (ctor_tag c <> None && not (String.equal c Env.ref_constructor)))
      && is_value a
  | _ -> false

(** The primitives that do more than compute a value. *)
let effects =
  [ "print"; "eprint"; "exit"; "prim_read_line"; "prim_read_file"; "write_file"; "append_file";
    "run_command"; "prim_assign"; "prim_array_set"; "now"; "prim_get_env"; "prim_list_dir";
    "prim_random_seed"; "prim_random_int"; "prim_random_float" ]

(** Whether [e] mentions something that may print: a definition that does, or
    a local function (which may be anything). *)
let may_print (ctx : ctx) (e : c_expr) : bool =
  let found = ref false in
  let rec go bound e =
    (match e with
    | EId (x, _) when not (Specialize.SS.mem x bound) ->
        if
          match SM.find_opt x ctx.scope with
          | Some _ -> (
              match head_form (raw_ty ctx e) with FunctionType _ -> true | _ -> false)
          | None -> List.mem x effects || Hashtbl.mem printing x
        then found := true
    | _ -> ());
    ignore (Specialize.map_children (fun b x -> go b x; x) bound e)
  in
  go Specialize.SS.empty e;
  !found

let make_poly (p : c_pat) (rhs : c_expr) (types : (string * mono_type) list)
    (names : (string * string) list) : poly_val =
  { v_pat = p; v_rhs = rhs; v_types = types; v_names = names; v_base = false; v_copies = [] }

(** Bind [names] to fresh unique names. *)
let bind_names (ctx : ctx) (names : string list) : ctx * string list =
  let uniq = List.map (fun n -> (n, fresh n)) names in
  ( { ctx with scope = List.fold_left (fun sc (n, u) -> SM.add n (LMono u) sc) ctx.scope uniq },
    List.map snd uniq )

(** Quantified variables of a local binding's scheme that this copy leaves
    free. *)
let local_poly_scheme (ctx : ctx) (node : c_expr) (x : string) : mono_type option =
  let rhs = match node with EBind (_, _, e1, _, _) | EBindRec (_, _, e1, _, _) -> Some e1 | _ -> None in
  match (T.NodeTbl.find_opt T.node_bindings node, rhs) with
  | None, _ | _, None -> None
  | Some binds, Some e1 -> (
      match (List.assoc_opt x binds, T.NodeTbl.find_opt T.node_types e1) with
      | None, _ | _, None -> None
      | Some sch, Some t1 ->
          let vars, m = scheme_parts sch in
          (* The scheme's variables, named as in this definition's solution. *)
          let m' = resolve ctx.sol t1 in
          let pairs = ref [] in
          align pairs m m';
          let vars =
            List.filter_map
              (fun v ->
                match List.assoc_opt v !pairs with
                | Some w -> ( match resolve ctx.sol (TypeVar w) with TypeVar w' -> Some w' | _ -> None)
                | None -> None)
              vars
          in
          let m = m' in
          let free = List.filter (fun v -> not (Hashtbl.mem ctx.theta v)) vars in
          let rec mentions v t =
            match t with
            | TypeVar w -> String.equal v w
            | TCtorApp (w, ts) -> String.equal v w || List.exists (mentions v) ts
            | FunctionType (a, b) -> mentions v a || mentions v b
            | VectorType ts | CTypeApp (_, ts) -> List.exists (mentions v) ts
            | CListType a | FixedPoint (_, a) -> mentions v a
            | RecordType fs -> List.exists (fun (_, t) -> mentions v t) fs
            | _ -> false
          in
          if List.exists (fun v -> mentions v m) free then Some m else None)

(** Type of the variable a [let] binds (for the expected type of its
    right-hand side). *)
let binder_ty (ctx : ctx) (node : c_expr) (p : c_pat) : mono_type option =
  match p with
  | CIdPat x -> (
      match T.NodeTbl.find_opt T.node_bindings node with
      | Some binds -> (
          match List.assoc_opt x binds with
          | Some sch -> Some (ty_of ctx (snd (scheme_parts sch)))
          | None -> None)
      | None -> None)
  | _ -> None

let rec request (top : top) (occ : mono_type) : expr =
  let global n = { e = Global n; ty = occ } in
  match top.t_kind with
  | KPat | KVal _ -> global top.t_name
  | KPoly v -> use_poly v top.t_name occ (fun n -> Global n)
  | KFun body when top.t_vars = [] ->
      if not (Hashtbl.mem generated top.t_name) then (
        Hashtbl.replace generated top.t_name ();
        let ctx = { sol = top.t_sol; theta = Hashtbl.create 1; scope = SM.empty } in
        let e = conv ctx body in
        funs := Fun (top.t_name, e) :: !funs);
      global top.t_name
  | KFun body -> (
      let key = top.t_name ^ "|" ^ type_key occ in
      match Hashtbl.find_opt copies key with
      | Some n -> global n
      | None ->
          let n = fresh top.t_name in
          Hashtbl.replace copies key n;
          let theta = Hashtbl.create 8 in
          match_ty theta (resolve top.t_sol top.t_scheme) occ;
          let ctx = { sol = top.t_sol; theta; scope = SM.empty } in
          (* [conv] may add other copies to [funs]: read it afterwards. *)
          let e = conv ctx body in
          funs := Fun (n, e) :: !funs;
          global n)

(** Variable [x] of the polymorphic binding [v], used at type [occ]. *)
and use_poly (v : poly_val) (x : string) (occ : mono_type) (mk : string -> desc) : expr =
  let raw = List.assoc x v.v_types in
  let base () =
    v.v_base <- true;
    { e = mk (List.assoc x v.v_names); ty = occ }
  in
  match sharing_of raw with
  | Shared -> base ()
  | Absent when String.equal (type_key (norm raw)) (type_key occ) -> base ()
  | Absent -> absurd occ
  | PerType ->
      let key = x ^ "|" ^ type_key occ in
      let n =
        match List.assoc_opt key v.v_copies with
        | Some (n, _) -> n
        | None ->
            let theta = Hashtbl.create 8 in
            match_ty theta raw occ;
            let n = fresh x in
            v.v_copies <- v.v_copies @ [ (key, (n, theta)) ];
            n
      in
      { e = mk n; ty = occ }

(** An expression of type [t] that is never evaluated: [f ()], where
    [f () = f ()]. *)
and absurd (t : mono_type) : expr =
  let key = "absurd|" ^ type_key t in
  let call n = { e = App ({ e = Global n; ty = FunctionType (UnitType, t) }, { e = Unit; ty = UnitType }); ty = t } in
  match Hashtbl.find_opt copies key with
  | Some n -> call n
  | None ->
      let n = fresh "absurd" in
      Hashtbl.replace copies key n;
      funs :=
        Fun (n, { e = Lam ({ p = PUnit; pty = UnitType }, call n); ty = FunctionType (UnitType, t) }) :: !funs;
      call n

(** The bindings that evaluate [v], once all its uses are known: once, unless
    it holds functions used at several types. Then it is evaluated for each,
    which only printing would make visible, so that is refused. *)
and poly_bindings (ctx : ctx) (v : poly_val) : (pat * expr) list =
  let bind theta names =
    let c = { ctx with theta } in
    let e = conv ~expect:(ty_of c (raw_ty ctx v.v_rhs)) c v.v_rhs in
    (fst (conv_pat ~names c v.v_pat e.ty), e)
  in
  let with_ctx_theta th =
    let t = Hashtbl.copy ctx.theta in
    Hashtbl.iter (Hashtbl.replace t) th;
    t
  in
  let unused_value =
    match v.v_pat with CIdPat _ | CWildcardPat -> is_value v.v_rhs | _ -> false
  in
  let base =
    if v.v_base || (v.v_copies = [] && not unused_value) then [ bind ctx.theta v.v_names ] else []
  in
  if List.length base + List.length v.v_copies > 1 && (not (is_value v.v_rhs)) && may_print ctx v.v_rhs
  then
    unsupported
      ("`" ^ String.concat "`, `" (List.map fst v.v_types)
     ^ "` holds polymorphic functions used at several types, and computing it may print, read or assign");
  base
  @ List.map
      (fun (key, (n, th)) ->
        let x = String.sub key 0 (String.index key '|') in
        bind (with_ctx_theta th) (List.map (fun (y, _) -> (y, if String.equal x y then n else fresh y)) v.v_types))
      v.v_copies

(** [expect]: the type the context requires, used for [\[\]] (all [ENil]
    nodes are the same physical node, so the logged type of one is useless). *)
and conv ?expect (ctx : ctx) (e : c_expr) : expr =
  let ty () = node_ty ctx e in
  let mk d = { e = d; ty = ty () } in
  let dom_cod t = match t with FunctionType (a, b) -> (Some a, Some b) | _ -> (None, None) in
  let elem t = match t with Some (CListType a) -> Some a | _ -> None in
  match e with
  | EInt n -> { e = Int n; ty = IntType }
  | EFloat f -> { e = Float f; ty = FloatType }
  | EBool b -> { e = Bool b; ty = BoolType }
  | EString s -> { e = Str s; ty = StringType }
  | EChar c -> { e = Char c; ty = CharType }
  | EUnit -> { e = Unit; ty = UnitType }
  | ENil -> { e = Nil; ty = (match expect with Some t -> t | None -> CListType UnitType) }
  | EApp (EId (n, _), EUnit) when String.equal n nil_name -> mk Nil
  | EId (x, _) when String.equal x Env.next_arm -> mk (Global x)
  | EId (x, _) -> conv_id ctx e x
  | EApp (a, b) ->
      let a' = conv ctx a in
      let b' = conv ?expect:(fst (dom_cod a'.ty)) ctx b in
      mk (App (a', b'))
  | EFunction (p, _, body) -> (
      match ty () with
      | FunctionType (dom, cod) as t ->
          let tp, ctx' = conv_pat ctx p dom in
          { e = Lam (tp, conv ~expect:cod ctx' body); ty = t }
      | _ -> unsupported "internal: lambda without a function type")
  | EBind (p, _, e1, e2, _) -> conv_let ctx e p e1 e2
  | EBindRec (p, _, e1, e2, _) -> conv_letrec ctx e [ (p, e1) ] e2
  | EBindMutRec (bs, body) -> conv_letrec ctx e (List.map (fun (p, _, e1, _, _) -> (p, e1)) bs) body
  | ETernary (c, a, b) ->
      let t = ty () in
      let c' = conv ctx c in
      let a' = conv ~expect:t ctx a in
      let b' = conv ~expect:t ctx b in
      { e = If (c', a', b'); ty = t }
  | ESwitch (s, brs, w) ->
      let t = ty () in
      let s' = conv ctx s in
      let brs' =
        List.map
          (fun (p, b) ->
            let tp, ctx' = conv_pat ctx p s'.ty in
            (tp, conv ~expect:t ctx' b))
          brs
      in
      { e = Case (s', brs', w); ty = t }
  | EBop (op, a, b) -> (
      let t = ty () in
      match op with
      | CCons ->
          let a' = conv ?expect:(elem (Some t)) ctx a in
          let b' = conv ~expect:t ctx b in
          { e = Bop (op, a', b'); ty = t }
      | _ ->
          (* [xs == \[\]]: each side gives the other its type. *)
          let a' = if a = ENil then None else Some (conv ctx a) in
          let b' = conv ?expect:(Stdlib.Option.map (fun (x : expr) -> x.ty) a') ctx b in
          let a' = match a' with Some x -> x | None -> conv ~expect:b'.ty ctx a in
          (match (op, Forge_class_util.comparison_method op) with
          | _, Some (cls, m) -> compared := (cls, Some m, a'.ty) :: !compared
          | CPlain op, None ->
              Stdlib.Option.iter
                (fun (cls, _) -> compared := (cls, None, a'.ty) :: !compared)
                (Forge_class_util.comparison_method op)
          | _ -> ());
          { e = Bop (op, a', b'); ty = t })
  | EVector es -> (
      match ty () with
      | VectorType ts as t when List.length ts = List.length es ->
          { e = Tuple (List.map2 (fun x et -> conv ~expect:et ctx x) es ts); ty = t }
      | _ -> mk (Tuple (List.map (conv ctx) es)))
  | EListEnumeration (a, b) ->
      let a' = conv ctx a in
      let b' = conv ctx b in
      mk (Range (a', b'))
  | EListComprehension (body, gens) ->
      let gens', ctx' =
        List.fold_left
          (fun (acc, c) (p, src) ->
            let s' = conv c src in
            match s'.ty with
            | CListType elt ->
                let tp, c' = conv_pat c p elt in
                ((tp, s') :: acc, c')
            | _ -> unsupported "internal: comprehension over a non-list")
          ([], ctx) gens
      in
      let t = ty () in
      let body' = conv ?expect:(elem (Some t)) ctx' body in
      { e = Comp (body', List.rev gens'); ty = t }
  | ERecordLit fs ->
      let t = ty () in
      let ft f = match t with RecordType tfs -> List.assoc_opt f tfs | _ -> None in
      let fs' = List.map (fun (f, x) -> (f, conv ?expect:(ft f) ctx x)) fs in
      { e = Record fs'; ty = t }
  | ERecordUpdate (r, fs) ->
      let r' = conv ctx r in
      let ft f = match r'.ty with RecordType tfs -> List.assoc_opt f tfs | _ -> None in
      let fs' = List.map (fun (f, x) -> (f, conv ?expect:(ft f) ctx x)) fs in
      mk (Update (r', fs'))
  | EFieldAccess (r, f) ->
      let r' = conv ctx r in
      mk (Field (r', f))

and conv_id (ctx : ctx) (node : c_expr) (x : string) : expr =
  let occ () = node_ty ctx node in
  match SM.find_opt x ctx.scope with
  | Some (LMono u) -> { e = Var u; ty = occ () }
  | Some (LVal v) -> use_poly v x (occ ()) (fun n -> Var n)
  | Some (LPoly lp) ->
      let t = occ () in
      let key = type_key t in
      let n =
        match List.assoc_opt key !(lp.lp_copies) with
        | Some (n, _) -> n
        | None ->
            let th = Hashtbl.copy ctx.theta in
            match_ty th lp.lp_scheme t;
            let n = fresh lp.lp_name in
            lp.lp_copies := !(lp.lp_copies) @ [ (key, (n, th)) ];
            n
      in
      { e = Var n; ty = t }
  | None -> (
      match Hashtbl.find_opt tops x with
      | Some top ->
          request top (occ ())
      | None -> (
          match ctor_tag x with
          | Some tag -> { e = Ctor (x, tag); ty = occ () }
          | None ->
              if List.mem x prims then { e = Prim x; ty = occ () }
              else unsupported ("unbound name `" ^ x ^ "`")))

and conv_let ctx node p e1 e2 =
  let poly_types =
    if is_lambda e1 then []
    else
      let types =
        match p with
        | CIdPat x -> (
            match local_poly_scheme ctx node x with
            | Some m -> [ (x, resolve ctx.theta m) ]
            | None -> [])
        | _ when Condense.c_pat_bound_vars p = [] -> []
        | _ -> pat_var_types p (raw_ty ctx e1)
      in
      if List.exists (fun (_, t) -> has_var t) types then types else []
  in
  match p with
  | _ when poly_types <> [] ->
      let names = List.map (fun (x, _) -> (x, fresh x)) poly_types in
      let v = make_poly p e1 poly_types names in
      let scope = List.fold_left (fun sc (x, _) -> SM.add x (LVal v) sc) ctx.scope poly_types in
      let body = conv ~expect:(node_ty ctx node) { ctx with scope } e2 in
      List.fold_right
        (fun (tp, e) acc -> { e = Let (tp, e, acc); ty = acc.ty })
        (poly_bindings ctx v) body
  | CIdPat x when local_poly_scheme ctx node x <> None ->
      let scheme = Stdlib.Option.get (local_poly_scheme ctx node x) in
      let lp = { lp_name = x; lp_scheme = scheme; lp_copies = ref [] } in
      let body = conv ~expect:(node_ty ctx node) { ctx with scope = SM.add x (LPoly lp) ctx.scope } e2 in
      List.fold_right
        (fun (_, (n, th)) acc ->
          let c = { ctx with theta = th } in
          let e1' = conv ?expect:(binder_ty c node p) c e1 in
          { e = Let ({ p = PVar n; pty = e1'.ty }, e1', acc); ty = acc.ty })
        !(lp.lp_copies) body
  | _ ->
      let e1' = conv ?expect:(binder_ty ctx node p) ctx e1 in
      let tp, ctx' = conv_pat ctx p e1'.ty in
      let e2' = conv ~expect:(node_ty ctx node) ctx' e2 in
      { e = Let (tp, e1', e2'); ty = e2'.ty }

and conv_letrec ctx node bs body =
  let names =
    List.map
      (fun (p, _) ->
        match p with
        | CIdPat x -> x
        | _ -> unsupported "let rec needs a name")
      bs
  in
  match (bs, names) with
  | [ (_, e1) ], [ x ] when local_poly_scheme ctx node x <> None ->
      let scheme = Stdlib.Option.get (local_poly_scheme ctx node x) in
      let lp = { lp_name = x; lp_scheme = scheme; lp_copies = ref [] } in
      let ctx_rec = { ctx with scope = SM.add x (LPoly lp) ctx.scope } in
      let body' = conv ~expect:(node_ty ctx node) ctx_rec body in
      let rec loop done_ acc =
        match List.filter (fun (k, _) -> not (List.mem k done_)) !(lp.lp_copies) with
        | [] -> List.rev acc
        | (k, (n, th)) :: _ -> loop (k :: done_) ((n, conv { ctx_rec with theta = th } e1) :: acc)
      in
      let group = loop [] [] in
      if group = [] then body' else { e = LetRec (group, body'); ty = body'.ty }
  | _ ->
      let ctx', uniq = bind_names ctx names in
      let group = List.map2 (fun u (p, e1) -> (u, conv ?expect:(binder_ty ctx node p) ctx' e1)) uniq bs in
      let body' = conv ~expect:(node_ty ctx node) ctx' body in
      { e = LetRec (group, body'); ty = body'.ty }

(** Type pattern [p] at [ty]; its variables are bound to fresh names in the
    returned context (kept as they are with [~rename:false], for top-level
    patterns, whose variables are globals), or to those given by [~names]. *)
and conv_pat ?(rename = true) ?(names = []) (ctx : ctx) (p : c_pat) (ty : mono_type) : pat * ctx =
  let scope = ref ctx.scope in
  let var x =
    if List.mem_assoc x names then List.assoc x names
    else if rename then (
      let u = fresh x in
      scope := SM.add x (LMono u) !scope;
      u)
    else x
  in
  let rec go p ty =
    let mk d = { p = d; pty = ty } in
    match p with
    | CIdPat "_" -> mk PWild
    | CIdPat x -> mk (PVar (var x))
    | CWildcardPat -> mk PWild
    | CUnitPat -> mk PUnit
    | CNilPat -> mk PNil
    | CIntPat n -> mk (PInt n)
    | CBoolPat b -> mk (PBool b)
    | CStringPat s -> mk (PStr s)
    | CCharPat c -> mk (PChar c)
    | CConsPat (a, b) -> (
        match ty with
        | CListType t ->
            let a' = go a t in
            mk (PCons (a', go b ty))
        | _ -> unsupported "internal: cons pattern on a non-list")
    | CVectorPat ps -> (
        match ty with
        | VectorType ts when List.length ts = List.length ps -> mk (PTuple (List.map2 go ps ts))
        | _ -> unsupported "internal: tuple pattern on a non-tuple")
    | CRecordPat fs -> (
        match ty with
        | RecordType tfs ->
            mk
              (PRecord
                 (List.map
                    (fun (f, q) ->
                      match List.assoc_opt f tfs with
                      | Some t -> (f, go q t)
                      | None -> unsupported ("internal: no field " ^ f))
                    fs))
        | _ -> unsupported "internal: record pattern on a non-record")
    | CVariantPat ("[]", None) -> mk PNil
    | CVariantPat ("::", Some (CVectorPat [ a; b ])) -> go (CConsPat (a, b)) ty
    | CVariantPat (c, arg) -> (
        match ctor_tag c with
        | None -> unsupported ("unknown constructor " ^ c)
        | Some tag ->
            let payload =
              match arg with
              | None -> None
              | Some q -> (
                  match ctor_payload c ty with
                  | Some pt -> Some (go q pt)
                  | None -> unsupported ("constructor " ^ c ^ " has no payload"))
            in
            mk (PCtor (c, tag, payload)))
  in
  let tp = go p ty in
  (match Loc.where_pat p with "" -> () | w -> PatTbl.replace pat_where tp w);
  (tp, { ctx with scope = !scope })

(* ------------------------------------------------------------------------ *)
(* The program's own Eq and Ord                                             *)
(* ------------------------------------------------------------------------ *)

(** Whether an instance of [head] is for the concrete type [t]. *)
let rec head_fits (head : mono_type) (t : mono_type) : bool =
  let all hs ts = List.compare_lengths hs ts = 0 && List.for_all2 head_fits hs ts in
  match (head_form head, t) with
  | (TypeVar _ | TCtorApp _), _ -> true
  | CTypeApp (n, hs), CTypeApp (n', ts) -> String.equal n n' && all hs ts
  | CListType h, CListType t -> head_fits h t
  | VectorType hs, VectorType ts -> all hs ts
  | FunctionType (a, b), FunctionType (c, d) -> head_fits a c && head_fits b d
  | RecordType hs, RecordType ts ->
      let hs = List.filter (fun (f, _) -> f <> row_field) (T.flatten_record_fields hs) in
      List.compare_lengths hs ts = 0
      && List.for_all (fun (f, h) -> match List.assoc_opt f ts with Some t -> head_fits h t | None -> false) hs
  | h, t -> h = t

(** The own instance of [cls] for [t], if the program has one. *)
let own_instance (cls : string) (t : mono_type) : Forge_class_util.instance option =
  let fitting =
    List.filter
      (fun (i : Forge_class_util.instance) ->
        i.inst_own && String.equal i.inst_class cls
        && Hashtbl.mem tops (Forge_class_util.own_defined i.inst_dict)
        && head_fits i.inst_head t)
      !Forge_class_util.instances
  in
  let variables (i : Forge_class_util.instance) = Forge_class_util.variables_in i.inst_head in
  match List.stable_sort (fun i j -> compare (variables i) (variables j)) fitting with
  | i :: _ -> Some i
  | [] -> None

(** The types of what a value of type [t] holds. *)
let types_inside (t : mono_type) : mono_type list =
  match t with
  | CListType a -> [ a ]
  | VectorType ts -> ts
  | RecordType fs -> List.map snd fs
  | CTypeApp (name, args) -> (
      match List.find_opt (fun (n, _, _) -> String.equal n name) !ctor_env with
      | Some (_, _, ctors) ->
          args @ List.filter_map (fun (c, p) -> if p = None then None else ctor_payload c t) ctors
      | None -> args)
  | _ -> []

(** Make the copies of own methods that the comparisons in {!compared} use, for
    the values compared and for those inside them. [seen]: the types looked at. *)
let copy_own_methods (seen : (string, unit) Hashtbl.t) : unit =
  let use cls m t =
    match own_instance cls t with
    | Some i when not (Hashtbl.mem own_functions (own_key cls m t)) -> (
        let name = Forge_class_util.own_function i.inst_dict m in
        let result = if String.equal m "compare" then CTypeApp ("Ordering", []) else BoolType in
        match (request (Hashtbl.find tops name) (FunctionType (t, FunctionType (t, result)))).e with
        | Global f -> Hashtbl.replace own_functions (own_key cls m t) (f, Forge_class_util.own_defined i.inst_dict)
        | _ -> unsupported "internal: a method is not a function")
    | _ -> ()
  in
  let rec look cls t =
    let key = cls ^ "|" ^ type_key t in
    if not (Hashtbl.mem seen key) then (
      Hashtbl.replace seen key ();
      use cls (if String.equal cls "Eq" then "==" else "compare") t;
      List.iter (look cls) (types_inside t))
  in
  while !compared <> [] do
    let now = !compared in
    compared := [];
    List.iter
      (fun (cls, m, t) ->
        Stdlib.Option.iter (fun m -> use cls m t) m;
        look cls t)
      now
  done

(* ------------------------------------------------------------------------ *)
(* Programs                                                                 *)
(* ------------------------------------------------------------------------ *)

(** The library functions the interpreter defines in Forge ({!Env.code_mapping}:
    [map], [filter], operators as values, ...), as top-level definitions to
    prepend to a program. *)
let builtin_defns () : c_defn list =
  List.map
    (fun (id, code) ->
      let tokens = Lex.lex (code |> String.to_seq |> List.of_seq) in
      let token_types = List.map (fun (t : Lex.token) -> t.token_type) tokens in
      let e =
        match Parser.ExprParser.expr_parser token_types with
        | Some (e, _) -> Loc.in_builtin id (fun () -> Condense.condense_expr e)
        | None -> failwith ("internal: cannot parse the definition of " ^ id)
      in
      let rename inner =
        Specialize.map_free
          (fun x -> if String.equal x inner then Some (EId (id, None)) else None)
          Specialize.SS.empty
      in
      match e with
      | EBindRec (CIdPat inner, _, e1, EId (inner', _), _) when String.equal inner inner' ->
          CDefnRec (CIdPat id, [], None, rename inner e1, None, 0)
      | EBind (CIdPat inner, _, e1, EId (inner', _), _) when String.equal inner inner' ->
          CDefn (CIdPat id, [], None, e1, None, 0)
      | e -> CDefn (CIdPat id, [], None, e, None, 0))
    Env.code_mapping

(** Rebuild every node, so that each occurrence is a distinct physical node
    (the node-type table is keyed by physical identity; {!Specialize} shares
    nodes). [ENil] and [EUnit] are constants and stay shared. *)
let rec freshen (e : c_expr) : c_expr =
  match e with
  | EId (x, l) -> EId (x, l)
  | EInt n -> EInt n
  | EFloat f -> EFloat f
  | EBool b -> EBool b
  | EString s -> EString s
  | EChar c -> EChar c
  | ENil ->
      (* [Sys.opaque_identity]: a constant expression would be allocated
         once, statically, and shared again. *)
      EApp (EId (Sys.opaque_identity nil_name, None), EUnit)
  | EUnit -> e
  | _ -> Specialize.map_children (fun _ x -> freshen x) Specialize.SS.empty e

let freshen_defn (d : c_defn) : c_defn =
  match d with
  | CDefn (p, cs, t, b, r, n) -> CDefn (p, cs, t, freshen b, r, n)
  | CDefnRec (p, cs, t, b, r, n) -> CDefnRec (p, cs, t, freshen b, r, n)
  | CDefnMutRec ds -> CDefnMutRec (List.map (fun (p, cs, t, b, r, n) -> (p, cs, t, freshen b, r, n)) ds)
  | d -> d

(** Monomorphise a class-free program. *)
let program (defs : c_defn list) : program =
  Hashtbl.reset tops;
  Hashtbl.reset copies;
  Hashtbl.reset generated;
  funs := [];
  Hashtbl.reset printing;
  Hashtbl.reset own_functions;
  compared := [];
  counter := 0;
  T.NodeTbl.reset T.node_types;
  T.NodeTbl.reset T.node_bindings;
  static_env := (nil_name, nil_scheme) :: Build_env.build_full_static_env ();
  type_env := [];
  ctor_env := [];
  (* The values, last first. How a polymorphic one is evaluated depends on
     its uses, so each is a thunk, forced when the whole program is known. *)
  let items : (unit -> item list) list ref = ref [] in
  let emit it = items := (fun () -> [ it ]) :: !items in
  let vals = ref [] in
  T.type_logging := true;
  Fun.protect
    ~finally:(fun () -> T.type_logging := false)
    (fun () ->
      List.iter
        (fun d ->
          let d = freshen_defn d in
          Env_index.extend !static_env;
          match T.generate_defn !static_env !type_env d with
          | T.Error err ->
              unsupported
                ("internal: the specialised program does not type-check: "
                ^ T.string_of_type_check_error err)
          | T.Ok (binds, tenv, cenv) -> (
              static_env := binds @ !static_env;
              type_env := tenv @ !type_env;
              ctor_env := cenv @ !ctor_env;
              let sol () = solution !T.last_defn_equations in
              let register name kind s =
                match List.assoc_opt name binds with
                | Some sch ->
                    let vars, m = scheme_parts sch in
                    (* Name the scheme's variables as in [s] (see [align]). *)
                    let body = match kind with KFun b | KVal b -> Some b | KPat | KPoly _ -> None in
                    let vars, m =
                      match body with
                      | Some b -> (
                          match T.NodeTbl.find_opt T.node_types b with
                          | Some t ->
                              let m' = resolve s t in
                              let pairs = ref [] in
                              align pairs m m';
                              ( List.filter_map
                                  (fun v ->
                                    match List.assoc_opt v !pairs with
                                    | Some w -> ( match resolve s (TypeVar w) with TypeVar w' -> Some w' | _ -> None)
                                    | None -> None)
                                  vars,
                                m' )
                          | None -> (vars, m))
                      | None -> (vars, m)
                    in
                    (* A type variable left free at top level (the type
                       checker does not generalise mutually recursive
                       definitions) is as good as quantified. *)
                    let rec free acc t =
                      match t with
                      | TypeVar v -> if List.mem v acc then acc else v :: acc
                      | TCtorApp (w, ts) -> List.fold_left free (if List.mem w acc then acc else w :: acc) ts
                      | FunctionType (a, b) -> free (free acc a) b
                      | VectorType ts | CTypeApp (_, ts) -> List.fold_left free acc ts
                      | CListType a | FixedPoint (_, a) -> free acc a
                      | RecordType fs -> List.fold_left (fun acc (_, t) -> free acc t) acc fs
                      | _ -> acc
                    in
                    let vars = vars @ List.filter (fun v -> not (List.mem v vars)) (free [] (resolve s m)) in
                    Hashtbl.replace tops name
                      { t_name = name; t_vars = vars; t_scheme = m; t_kind = kind; t_sol = s }
                | None -> ()
              in
              let top_ctx s = { sol = s; theta = Hashtbl.create 1; scope = SM.empty } in
              let emit_poly s p body types =
                let v = make_poly p body types (List.map (fun (x, _) -> (x, x)) types) in
                List.iter
                  (fun (x, t) ->
                    Hashtbl.replace tops x
                      { t_name = x; t_vars = []; t_scheme = t; t_kind = KPoly v; t_sol = s })
                  types;
                items :=
                  (fun () -> List.map (fun (p, e) -> Val (p, e)) (poly_bindings (top_ctx s) v)) :: !items
              in
              (match d with
              | CDefn (p, _, _, body, _, _) | CDefnRec (p, _, _, body, _, _) ->
                  if may_print (top_ctx (Hashtbl.create 1)) body then
                    List.iter (fun x -> Hashtbl.replace printing x ()) (Condense.c_pat_bound_vars p)
              | CDefnMutRec ds ->
                  if List.exists (fun (_, _, _, b, _, _) -> may_print (top_ctx (Hashtbl.create 1)) b) ds then
                    List.iter
                      (fun (p, _, _, _, _, _) ->
                        List.iter (fun x -> Hashtbl.replace printing x ()) (Condense.c_pat_bound_vars p))
                      ds
              | _ -> ());
              match d with
              | CDefn (CIdPat x, _, _, body, _, _) | CDefnRec (CIdPat x, _, _, body, _, _)
                when is_lambda body ->
                  register x (KFun body) (sol ())
              | CDefn (CIdPat x, _, _, body, _, _) | CDefnRec (CIdPat x, _, _, body, _, _) -> (
                  let s = sol () in
                  register x (KVal body) s;
                  match Hashtbl.find_opt tops x with
                  | Some top when top.t_vars = [] ->
                      let ctx = { sol = s; theta = Hashtbl.create 1; scope = SM.empty } in
                      let e = conv ~expect:(ty_of ctx top.t_scheme) ctx body in
                      emit (Val ({ p = PVar x; pty = e.ty }, e))
                  | Some top -> emit_poly s (CIdPat x) body [ (x, resolve s top.t_scheme) ]
                  | None -> ())
              | CDefn (p, _, _, body, _, _) | CDefnRec (p, _, _, body, _, _) ->
                  let s = sol () in
                  let ctx = top_ctx s in
                  let vars = Condense.c_pat_bound_vars p in
                  let types = if vars = [] then [] else pat_var_types p (raw_ty ctx body) in
                  if List.exists (fun (_, t) -> has_var t) types then emit_poly s p body types
                  else (
                    List.iter (fun x -> register x KPat s) vars;
                    let e = conv ctx body in
                    emit (Val (fst (conv_pat ~rename:false ctx p e.ty), e)))
              | CDefnMutRec ds ->
                  let s = sol () in
                  List.iter
                    (fun (p, _, _, body, _, _) ->
                      match p with
                      | CIdPat x when is_lambda body -> register x (KFun body) s
                      | _ -> unsupported "mutually recursive definitions must be functions")
                    ds
              | CClassDecl _ | CTypeAlias _ | CSumType _ | CSumTypeRec _ | CSumTypeRecMutRec _ -> ()))
        defs;
      if Hashtbl.fold (fun name _ any -> any || String.starts_with ~prefix:"__forge_own_" name) tops false then (
        (* A method may use a polymorphic value, and a value a method, so
           everything is known only after the values have been built once. *)
        let seen = Hashtbl.create 16 in
        copy_own_methods seen;
        List.iter (fun item -> ignore (item ())) !items;
        copy_own_methods seen);
      (* Last first: building one may use the polymorphic values before it. *)
      List.iter (fun item -> vals := item () @ !vals) !items);
  !vals @ List.rev !funs
