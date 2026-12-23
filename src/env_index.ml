(** An index of the static environment.

    The environment is a list with the latest binding first, so a search from a
    definition goes through every definition before it. The part that belongs to
    the top level only grows: {!extend} indexes it, and the functions below walk
    just the local bindings in front of it. The indexed part is recognised by
    physical equality; an environment that does not end in it is searched as the
    plain list it is, with the same result. *)

open Cexpr
module Names = Map.Make (String)

type t = {
  env : static_env;  (** what is indexed *)
  table : c_type Names.t;
  dictionaries : static_env;  (** the instance dictionaries of [env], in its order *)
  open_types : c_type list;  (** the types of [env] that have free type variables *)
}

let empty = { env = []; table = Names.empty; dictionaries = []; open_types = [] }
let current : t ref = ref empty
let is_dictionary (name : string) : bool = String.starts_with ~prefix:"__forge_dict_" name

(** Whether [t] has type variables that it does not quantify itself. *)
let has_free_variables (t : c_type) : bool =
  let rec mono bound = function
    | TypeVar v -> not (List.mem v bound)
    | TCtorApp (w, args) -> (not (List.mem w bound)) || List.exists (mono bound) args
    | FunctionType (a, b) -> mono bound a || mono bound b
    | VectorType ts | CTypeApp (_, ts) -> List.exists (mono bound) ts
    | CListType t | FixedPoint (_, t) -> mono bound t
    | RecordType fields -> List.exists (fun (_, t) -> mono bound t) fields
    | IntType | FloatType | BoolType | StringType | CharType | UnitType | TypeName _ -> false
  in
  let rec scheme bound = function
    | Mono t -> mono bound t
    | PolyType (v, t) -> scheme (v :: bound) t
    | Constrained (_, t) -> scheme bound t
  in
  scheme [] t

(** The bindings of [env] in front of the indexed part (the last one first),
    and the index of the rest. *)
let split (env : static_env) : static_env * t =
  let rec go local env =
    if env == !current.env then (local, !current)
    else match env with [] -> (local, empty) | b :: rest -> go (b :: local) rest
  in
  go [] env

(** Index [env], an environment of the top level. *)
let extend (env : static_env) : unit =
  let local, index = split env in
  let add index ((name, t) as b) =
    {
      index with
      table = Names.add name t index.table;
      dictionaries = (if is_dictionary name then b :: index.dictionaries else index.dictionaries);
      open_types = (if has_free_variables t then t :: index.open_types else index.open_types);
    }
  in
  current := { (List.fold_left add index local) with env }

(** [List.assoc_opt name env]. *)
let rec find_opt (name : string) (env : static_env) : c_type option =
  if env == !current.env then Names.find_opt name !current.table
  else
    match env with
    | [] -> None
    | (n, t) :: rest -> if String.equal n name then Some t else find_opt name rest

let mem (name : string) (env : static_env) : bool = Stdlib.Option.is_some (find_opt name env)

(** The instance dictionaries bound in [env], in its order. *)
let dictionaries (env : static_env) : static_env =
  let local, index = split env in
  List.fold_left
    (fun acc ((name, _) as b) -> if is_dictionary name then b :: acc else acc)
    index.dictionaries local

(** The types in [env] that have free type variables, in its order. *)
let open_types (env : static_env) : c_type list =
  let local, index = split env in
  List.fold_left (fun acc (_, t) -> if has_free_variables t then t :: acc else acc) index.open_types local
