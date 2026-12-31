type c_pat =
  | CIntPat of int
  | CBoolPat of bool
  | CNilPat
  | CConsPat of c_pat * c_pat
  | CWildcardPat
  | CVectorPat of c_pat list
  | CRecordPat of (string * c_pat) list
    (* { x: pat, y: pat } — field order in source is arbitrary *)
  | CCharPat of char
  | CStringPat of string
  | CIdPat of string
  | CUnitPat
  | CVariantPat of string * c_pat option
(* Constructor name and optional payload pattern *)

type c_bop =
  | CPlus
  | CMinus
  | CMul
  | CDiv of string  (** where: see {!Loc.where} *)
  | CMod of string
  | CEQ
  | CNE
  | CLT
  | CGT
  | CLE
  | CGE
  | CAnd
  | COr
  | CCons
  | CConcat
  | CCompare
      (** [compare] at any type, which the program cannot write: as [CLT] and
          the others, but with an order for NaN too *)
  | CPlain of c_bop
      (** a comparison that does not use the operands' own [Eq] or [Ord], only
          those of their parts: see {!Condense.compares_own_arguments} *)

(* Type variables are represented as strings *)
type type_var = string

(* Monomorphic types - no universal quantifiers *)
type mono_type =
  | IntType
  | FloatType
  | BoolType
  | StringType
  | CharType
  | UnitType
  | TypeVar of type_var
  | TypeName of string
  | FunctionType of mono_type * mono_type
  | VectorType of mono_type list
  | CListType of mono_type
  | CTypeApp of string * mono_type list
  (* Application of a trait type parameter used as a type constructor
     ([TCtorApp (w, args)] ~ [w] in [Constrained] preds). *)
  | TCtorApp of string * mono_type list
  | FixedPoint of string * mono_type
  | RecordType of (string * mono_type) list

(* the string is the name of the type constructor, and mono_type list is the
   list of arguments*)
(* FixedPoint(type_name, body) represents μtype_name.body, where body contains
   recursive references to type_name via TypeName or CTypeApp *)

(* Polymorphic types - universal quantifiers only at the top level *)
type c_type =
  | Mono of mono_type
  | PolyType of type_var * c_type (* Represents ∀x.τ *)
  | Constrained of (string * mono_type) list * c_type
      (** Typeclass constraints [(class_name, type)] ... before inner scheme. *)

and c_defn =
  | CDefn of
      c_pat
      * (string * mono_type) list
      * c_type option
      * c_expr
      * c_type option
      * int
    (* pat, constraints, type_annotation, body, return_type,
       num_explicit_params *)
  | CDefnRec of
      c_pat
      * (string * mono_type) list
      * c_type option
      * c_expr
      * c_type option
      * int
    (* pat, constraints, type_annotation, body, return_type,
       num_explicit_params *)
  | CDefnMutRec of
      (c_pat
      * (string * mono_type) list
      * c_type option
      * c_expr
      * c_type option
      * int)
      list
    (* mutually recursive definitions *)
  (** Trait: method types + optional default [let] bodies (for hover).
      Triple is [(method, mono type, dispatch_class)] — [dispatch_class] selects
      which dictionary receives the method at [impl] time. *)
  | CClassDecl of
      string * string list * (string * mono_type * string) list * (string * c_expr) list
  | CTypeAlias of string * string list * mono_type
  | CSumType of string * string list * (string * c_type option) list
  | CSumTypeRec of string * string list * (string * c_type option) list
  | CSumTypeRecMutRec of
      (string * string list * (string * c_type option) list) list
(* mutually recursive sum types *)

and c_switch_branch = c_pat * c_expr

and c_expr_or_c_defn =
  | Expr of c_expr
  | Defn of c_defn

and c_expr =
  | EFunction of c_pat * c_type option * c_expr
  | EBind of
      c_pat
      * c_type option
      * c_expr
      * c_expr
      * c_type option (* pat, type_annotation, e1, e2, return_type *)
  | EBindRec of
      c_pat
      * c_type option
      * c_expr
      * c_expr
      * c_type option (* pat, type_annotation, e1, e2, return_type *)
  | EBindMutRec of
      (c_pat * c_type option * c_expr * c_type option * int) list
      * c_expr (* mutually recursive bindings and body *)
  | ETernary of c_expr * c_expr * c_expr
  | ESwitch of c_expr * c_switch_branch list * string  (** where: see {!Loc.where} *)
  | EBool of bool
  | EString of string
  | EUnit
  | EInt of int
  | EChar of char
  | EFloat of float
  | EId of string * (int * int) option
      (** optional [(byte_start, byte_end)] in the pre-prelude source buffer *)
  | EApp of c_expr * c_expr
  | EBop of c_bop * c_expr * c_expr
  | EVector of c_expr list
  | ENil
  | EListEnumeration of c_expr * c_expr
  | EListComprehension of c_expr * (c_pat * c_expr) list
  | ERecordLit of (string * c_expr) list
  | ERecordUpdate of
      c_expr * (string * c_expr) list (* { expr with field = value, ... } *)
  | EFieldAccess of c_expr * string

and value =
  | IntegerValue of int64  (** 64 bits, wrapping, as in native code *)
  | FloatValue of float
  | StringValue of string
  | BooleanValue of bool
  | CharValue of char
  | UnitValue
  | FunctionClosure of env * c_pat * c_type option * c_expr
  | RecursiveFunctionClosure of env ref * c_pat * c_type option * c_expr
  | VectorValue of value list
  | ListValue of value list
  | BuiltInFunction of builtin_function
      (** Resolve [class_name, method_name] at apply-time using instance dicts
          in the env. *)
  | TypeClassMethod of string * string
      (** Curried typeclass method call waiting for an argument that reveals the
          instance shape. Stores already-applied arguments. *)
  | TypeClassMethodPending of string * string * value list
  | VariantValue of string * value option
  | Contents of value ref  (** what a [Ref] holds: the payload of its constructor *)
  | Elements of value array
      (** what an [Array] that is not empty holds: the payload of its constructor *)
  | RecordValue of (string * value) list
  | EnvIndex of (string, value) Hashtbl.t
      (** Not a value: an entry of an environment holding every binding after
          it (see [Ceval.index_env]). *)
(* Constructor name and optional payload value *)

and builtin_function =
  | Print
  | Eprint
  | ReadLine
  | ReadFile
  | WriteFile of bool  (** whether to append *)
  | WriteFilePartial of bool * string
  | Args
  | Assign
  | AssignPartial of value
  | ArrayOp of string * value list  (** its name, and the arguments so far, the last first *)
  | Now
  | GetEnv
  | ListDir
  | RandomSeed
  | RandomInt
  | RandomFloat
  | RunCommand
  | RunCommandPartial of string
  | Exit
  | StrToFloat
  | IntToString
  | StringToInt
  | IntToFloat
  | FloatToInt
  | FloatToString
  | CharToString
  | StringToList
  | Map
  | Filter
  | ReduceLeft
  | ReduceRight
  | StrLength
  | FloatOp of string
  | FloatOpPartial of string * float
  | FloatMath of string
  | CharToInt
  | IntToChar
  | ListToString
  | StrSlice
  | StrSlicePartial1 of string
  | StrSlicePartial2 of string * int
  | GenericEq
  | GenericEqPartial of value
  | GenericCompare
  | GenericComparePartial of value

and env = (string * value) list

type static_env = (string * c_type) list
type c_program = c_defn list

(** Record types are rows: a [RecordType] whose field list contains the
    pseudo-field [row_field] (bound to a type variable, or to another record
    type once solved) is {e open} — it has at least the listed fields. Record
    literals and annotations are closed; field access, record update and
    record patterns produce open records. *)
let row_field = "$row"

(** Explicit fields and the row variable/extension of a record type. *)
let split_record (fields : (string * 'a) list) : (string * 'a) list * 'a option =
  ( List.filter (fun (n, _) -> n <> row_field) fields,
    List.assoc_opt row_field fields )

let ( => ) (t1 : mono_type) (t2 : mono_type) : mono_type = FunctionType (t1, t2)
let counter : int ref = ref 0

let fresh_type_var : unit -> mono_type =
 fun () ->
  counter := !counter + 1;
  (* Predicates are sorted by these names, which must be the order the
     variables were made in each time a definition is inferred: "t1000" would
     come before "t999". *)
  TypeVar (Printf.sprintf "t%012d" !counter)

(** [t123]-style names from {!fresh_type_var}; remapped to [a], [b], … for display. *)
let is_internal_metavar_name (v : string) : bool =
  String.length v >= 2
  && v.[0] = 't'
  &&
  let rest = String.sub v 1 (String.length v - 1) in
  rest <> "" && String.for_all (fun c -> c >= '0' && c <= '9') rest

(* Type application: applies a polymorphic type to a monomorphic type *)
let rec apply_type (func : c_type) (arg : mono_type) : c_type =
  match func with
  | PolyType (var, body) -> substitute_type body var arg
  | Constrained _ ->
      failwith "Cannot apply type: Constrained is not a type function"
  | Mono _ -> failwith "Cannot apply monomorphic type"

(* Type substitution: replaces type variables with types *)
and substitute_type (t : c_type) (var : type_var) (replacement : mono_type) :
    c_type =
  match t with
  | Constrained (ps, body) ->
      Constrained
        ( List.map (fun (c, ty) -> (c, substitute_mono ty var replacement)) ps,
          substitute_type body var replacement )
  | Mono (TypeVar v) -> if v = var then Mono replacement else t
  | Mono (FunctionType (t1, t2)) ->
      Mono
        (FunctionType
           ( substitute_mono t1 var replacement,
             substitute_mono t2 var replacement ))
  | Mono (VectorType ts) ->
      Mono
        (VectorType (List.map (fun t -> substitute_mono t var replacement) ts))
  | Mono (CListType t) -> Mono (CListType (substitute_mono t var replacement))
  | Mono (CTypeApp (name, args)) ->
      Mono
        (CTypeApp
           (name, List.map (fun arg -> substitute_mono arg var replacement) args))
  | Mono (TCtorApp (w, args)) ->
      Mono (substitute_mono (TCtorApp (w, args)) var replacement)
  | Mono (FixedPoint (name, body)) ->
      Mono (FixedPoint (name, substitute_mono body var replacement))
  | Mono (RecordType fields) ->
      Mono
        (RecordType
           (List.map
              (fun (name, t) -> (name, substitute_mono t var replacement))
              fields))
  | Mono t -> Mono t
  | PolyType (v, body) ->
      if v = var then t else PolyType (v, substitute_type body var replacement)

and substitute_mono (t : mono_type) (var : type_var) (replacement : mono_type) :
    mono_type =
  match t with
  | TypeVar v -> if v = var then replacement else t
  | FunctionType (t1, t2) ->
      FunctionType
        (substitute_mono t1 var replacement, substitute_mono t2 var replacement)
  | VectorType ts ->
      VectorType (List.map (fun t -> substitute_mono t var replacement) ts)
  | CListType t -> CListType (substitute_mono t var replacement)
  | CTypeApp (name, args) ->
      CTypeApp
        (name, List.map (fun arg -> substitute_mono arg var replacement) args)
  | TCtorApp (w, args) ->
      let w' =
        if w = var then
          match replacement with
          | TypeVar v -> v
          | _ -> w
        else w
      in
      TCtorApp
        (w', List.map (fun arg -> substitute_mono arg var replacement) args)
  | FixedPoint (name, body) ->
      FixedPoint (name, substitute_mono body var replacement)
  | RecordType fields ->
      RecordType
        (List.map
           (fun (name, t) -> (name, substitute_mono t var replacement))
           fields)
  | _ -> t

let rec string_of_mono_type : mono_type -> string = function
  | IntType -> "Int"
  | FloatType -> "Float"
  | BoolType -> "Bool"
  | StringType -> "String"
  | CharType -> "Char"
  | UnitType -> "Unit"
  | TypeVar v -> v
  | FunctionType (t1, t2) ->
      let t1_str = string_of_mono_type t1 in
      let t2_str = string_of_mono_type t2 in
      t1_str ^ " -> " ^ t2_str
  | VectorType ts ->
      let ts_str = List.map string_of_mono_type ts in
      "[" ^ String.concat ", " ts_str ^ "]"
  | CListType t -> "List<" ^ string_of_mono_type t ^ ">"
  | TypeName v -> v
  | CTypeApp (name, args) ->
      if args = [] then name
      else
        let args_str = List.map string_of_mono_type args in
        name ^ "<" ^ String.concat ", " args_str ^ ">"
  | TCtorApp (w, args) ->
      let head =
        if
          String.length w > 9
          && String.sub w 0 9 = "$written("
          && String.ends_with ~suffix:")" w
        then String.sub w 9 (String.length w - 10)
        else w
      in
      if args = [] then head
      else
        let args_str = List.map string_of_mono_type args in
        head ^ "<" ^ String.concat ", " args_str ^ ">"
  | FixedPoint (_, body) -> string_of_mono_type body
  | RecordType fields ->
      let field_strs =
        (* Open records ({x: a | r}) are displayed by their known fields. *)
        List.filter_map
          (fun (name, t) ->
            if name = "$row" then None else Some (name ^ ": " ^ string_of_mono_type t))
          fields
      in
      "{" ^ String.concat ", " field_strs ^ "}"

let rec string_of_type : c_type -> string = function
  | Mono t -> string_of_mono_type t
  | PolyType (var, body) -> "∀" ^ var ^ ". " ^ string_of_type body
  | Constrained (ps, body) ->
      String.concat ", "
        (List.map (fun (cls, ty) -> cls ^ " " ^ string_of_mono_type ty) ps)
      ^ " => " ^ string_of_type body

(* Types form a lambda calculus. Here are functions that help us manipulate
   types in this lambda calculus. *)

(** [get_mono_type_vars t] returns a list of all unique type variable names
    appearing in the monomorphic type [t].

    This function recursively traverses the type structure and collects all
    [TypeVar v] occurrences, removing duplicates.

    @param t The monomorphic type to extract variables from
    @return A list of unique type variable names (strings) appearing in [t] *)
let get_mono_type_vars (t : mono_type) : string list =
  let rec aux t acc =
    match t with
    | IntType | FloatType | BoolType | StringType | CharType | UnitType -> acc
    | TypeVar v -> if List.mem v acc then acc else v :: acc
    | FunctionType (t1, t2) -> aux t1 (aux t2 acc)
    | VectorType ts -> List.fold_left (fun a t -> aux t a) acc ts
    | CListType t' -> aux t' acc
    | TypeName _ -> acc
    | CTypeApp (_, args) -> List.fold_left (fun a t -> aux t a) acc args
    | TCtorApp (_, args) -> List.fold_left (fun a t -> aux t a) acc args
    | FixedPoint (_, body) -> aux body acc
    | RecordType fields -> List.fold_left (fun a (_, t) -> aux t a) acc fields
  in
  aux t [] |> List.rev
