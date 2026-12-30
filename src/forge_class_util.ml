(** Shared naming for typeclass dictionaries (must stay in sync with
    [condense]). *)

open Cexpr

let rec mono_type_slug (t : mono_type) : string =
  match t with
  | IntType -> "int"
  | BoolType -> "bool"
  | StringType -> "string"
  | CharType -> "char"
  | UnitType -> "unit"
  | FloatType -> "float"
  | TypeVar v ->
      String.map
        (function
          | '(' | ')' | '$' | ' ' -> '_'
          | c -> c)
        v
  | TypeName n -> n
  | CTypeApp (name, args) ->
      name ^ "__" ^ String.concat "__" (List.map mono_type_slug args)
  | TCtorApp (w, args) ->
      mono_type_slug (TypeVar w) ^ "__"
      ^ String.concat "__" (List.map mono_type_slug args)
  | CListType e -> "list__" ^ mono_type_slug e
  | VectorType ts -> "vec__" ^ String.concat "__" (List.map mono_type_slug ts)
  | FunctionType (_, _) -> "fn"
  | RecordType fs ->
      List.filter (fun (f, _) -> not (String.equal f row_field)) fs
      |> List.sort (fun (a, _) (b, _) -> String.compare a b)
      |> List.map (fun (f, t) -> "__" ^ f ^ "_" ^ mono_type_slug t)
      |> String.concat "" |> ( ^ ) "record"
  | FixedPoint (n, b) -> "mu_" ^ n ^ "__" ^ mono_type_slug b

let dict_for_instance ~(class_name : string) (inst_ty : mono_type) : string =
  "__forge_dict_" ^ class_name ^ "_" ^ mono_type_slug inst_ty

(** {1 Instance registry}

    Every [impl] seen by [Condense.condense_program] is recorded with its head
    type (instance type variables are [$written(a)] type variables), its
    dictionary name and the predicates it requires, so the elaborator can
    resolve a predicate [C τ] to a dictionary expression. *)

type instance = {
  inst_class : string;
  inst_head : mono_type;
  inst_dict : string;
  inst_requires : (string * mono_type) list;
  inst_own : bool;
      (** an [impl] of [Eq] or [Ord] that the program has written, for the
          operators to use: the prelude's and the derived ones do what [==]
          and [<] do anyway *)
}

let instances : instance list ref = ref []

(** The [Eq] or [Ord] of any type at all, whose methods are the operators
    [==], [<], ... They compare each value in its type's own way, so an own
    instance that requires [Eq<a>] can be given this whatever [a] is. *)
let any_dict (cls : string) : c_expr =
  let method_of (name, op) =
    let x n = EId (n, None) in
    (name, EFunction (CIdPat "__a", None, EFunction (CIdPat "__b", None, EBop (op, x "__a", x "__b"))))
  in
  ERecordLit
    (List.map method_of
       (match cls with
       | "Eq" -> [ ("==", CEQ); ("!=", CNE) ]
       | "Ord" -> [ ("compare", CCompare); ("<", CLT); ("<=", CLE); (">", CGT); (">=", CGE) ]
       | _ -> invalid_arg "any_dict"))

(** The trait's method that a comparison is. *)
let comparison_method (op : c_bop) : (string * string) option =
  match op with
  | CEQ -> Some ("Eq", "==")
  | CNE -> Some ("Eq", "!=")
  | CLT -> Some ("Ord", "<")
  | CLE -> Some ("Ord", "<=")
  | CGT -> Some ("Ord", ">")
  | CGE -> Some ("Ord", ">=")
  | CCompare -> Some ("Ord", "compare")
  | _ -> None

(** In a compiled program: the function that is the method [m] of the own
    instance [dict], and the value that is [true] once [dict] is defined (a
    comparison computed before that does not use it). *)
let own_function (dict : string) (m : string) : string = "__forge_own_" ^ dict ^ "_" ^ m

let own_defined (dict : string) : string = "__forge_own_" ^ dict

(** The number of type variables in [t]: of the instances that fit a type, the
    one with the fewest is for the fewest types. *)
let rec variables_in (t : mono_type) : int =
  let all ts = List.fold_left (fun n t -> n + variables_in t) 0 ts in
  match t with
  | TypeVar _ -> 1
  | TCtorApp (_, ts) -> 1 + all ts
  | CTypeApp (_, ts) | VectorType ts -> all ts
  | CListType t | FixedPoint (_, t) -> variables_in t
  | FunctionType (a, b) -> all [ a; b ]
  | RecordType fs -> all (List.map snd fs)
  | IntType | BoolType | StringType | CharType | UnitType | FloatType | TypeName _ -> 0

let register_instance (i : instance) : unit =
  instances :=
    i :: List.filter (fun j -> not (String.equal j.inst_dict i.inst_dict)) !instances

(** Methods dispatched through each class's dictionary (from [trait]
    declarations), in declaration order. *)
let class_methods : (string * string list) list ref = ref []

let register_class_methods (cls : string) (methods : string list) : unit =
  class_methods := (cls, methods) :: List.remove_assoc cls !class_methods

(** Name under which the interpreter also binds a class method, so that
    elaborated code can refer to it even where a local variable shadows the
    method's own name. *)
let method_alias (cls : string) (meth : string) : string =
  "__forge_method_" ^ cls ^ "_" ^ meth
