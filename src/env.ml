open Cexpr

(* definitions of initial dynamic and static environments *)

(** [| p when g -> e] is [| p -> if g then e else __next_arm]: a [case] whose
    arm gives this name goes on to the next one. *)
let next_arm = "__next_arm"

(** The constructor of [Ref]: applying it makes a new reference. *)
let ref_constructor = "Ref__"

(** The constructor of an empty [Array]. *)
let array_constructor = "Array__"

(** The constructors of [Map]: the shape of the tree says nothing about what a
    map holds, so maps are compared entry by entry. *)
let empty_map = "EmptyMap"

let map_node = "MapNode"

(** What makes something that can be changed: a value it is used to compute
    has one type. *)
let makes_mutable (x : string) : bool = String.equal x ref_constructor || String.equal x "prim_array_make"

let built_ins : (string * value * c_type) list =
  [
    ("print", BuiltInFunction Print, Mono (StringType => UnitType));
    (next_arm, UnitValue, PolyType ("a", Mono (TypeVar "a")));
    ("eprint", BuiltInFunction Eprint, Mono (StringType => UnitType));
    ("args", BuiltInFunction Args, Mono (UnitType => CListType StringType));
    ("exit", BuiltInFunction Exit, Mono (IntType => UnitType));
    (* Wrapped by the prelude: a list of at most one string stands for an
       [Option]. *)
    ("prim_read_line", BuiltInFunction ReadLine, Mono (UnitType => CListType StringType));
    ("prim_read_file", BuiltInFunction ReadFile, Mono (StringType => CListType StringType));
    ("prim_str_to_float", BuiltInFunction StrToFloat, Mono (StringType => CListType FloatType));
    ("write_file", BuiltInFunction (WriteFile false), Mono (StringType => (StringType => BoolType)));
    ("append_file", BuiltInFunction (WriteFile true), Mono (StringType => (StringType => BoolType)));
    (* [:=] in the prelude, which gives it its type *)
    ( "prim_assign",
      BuiltInFunction Assign,
      PolyType ("r", PolyType ("a", Mono (TypeVar "r" => (TypeVar "a" => UnitType)))) );
    (* Those of the module [Array] in the prelude, which gives them their types *)
    ( "prim_array_make",
      BuiltInFunction (ArrayOp ("make", [])),
      PolyType ("r", PolyType ("a", Mono (IntType => (TypeVar "a" => TypeVar "r")))) );
    ( "prim_array_length",
      BuiltInFunction (ArrayOp ("length", [])),
      PolyType ("r", Mono (TypeVar "r" => IntType)) );
    ( "prim_array_get",
      BuiltInFunction (ArrayOp ("get", [])),
      PolyType ("r", PolyType ("a", Mono (StringType => (TypeVar "r" => (IntType => TypeVar "a"))))) );
    ( "prim_array_set",
      BuiltInFunction (ArrayOp ("set", [])),
      PolyType
        ("r", PolyType ("a", Mono (StringType => (TypeVar "r" => (IntType => (TypeVar "a" => UnitType)))))) );
    ("now", BuiltInFunction Now, Mono (UnitType => FloatType));
    ("prim_get_env", BuiltInFunction GetEnv, Mono (StringType => CListType StringType));
    ("prim_list_dir", BuiltInFunction ListDir, Mono (StringType => CListType (CListType StringType)));
    ("prim_random_seed", BuiltInFunction RandomSeed, Mono (IntType => UnitType));
    ("prim_random_int", BuiltInFunction RandomInt, Mono (IntType => IntType));
    ("prim_random_float", BuiltInFunction RandomFloat, Mono (UnitType => FloatType));
    ( "run_command",
      BuiltInFunction RunCommand,
      Mono (StringType => (CListType StringType => IntType)) );
    ("int_to_str", BuiltInFunction IntToString, Mono (IntType => StringType));
    ("int_to_float", BuiltInFunction IntToFloat, Mono (IntType => FloatType));
    ("float_to_int", BuiltInFunction FloatToInt, Mono (FloatType => IntType));
    ("float_to_str", BuiltInFunction FloatToString, Mono (FloatType => StringType));
    ("char_to_str", BuiltInFunction CharToString, Mono (CharType => StringType));
    ("+.", BuiltInFunction (FloatOp "+."), Mono (FloatType => (FloatType => FloatType)));
    ("-.", BuiltInFunction (FloatOp "-."), Mono (FloatType => (FloatType => FloatType)));
    ("*.", BuiltInFunction (FloatOp "*."), Mono (FloatType => (FloatType => FloatType)));
    ("/.", BuiltInFunction (FloatOp "/."), Mono (FloatType => (FloatType => FloatType)));
    ("sqrt", BuiltInFunction (FloatMath "sqrt"), Mono (FloatType => FloatType));
    ("char_to_int", BuiltInFunction CharToInt, Mono (CharType => IntType));
    ("int_to_char", BuiltInFunction IntToChar, Mono (IntType => CharType));
    ("string_of_list", BuiltInFunction ListToString, Mono (CListType CharType => StringType));
    ("exp", BuiltInFunction (FloatMath "exp"), Mono (FloatType => FloatType));
    ("log", BuiltInFunction (FloatMath "log"), Mono (FloatType => FloatType));
    ( "string_to_list",
      BuiltInFunction StringToList,
      Mono (StringType => CListType CharType) );
    ("str_length", BuiltInFunction StrLength, Mono (StringType => IntType));
    ( "str_slice",
      BuiltInFunction StrSlice,
      Mono (StringType => (IntType => (IntType => StringType))) );
    (* Built-in type constructors - these represent the types themselves when used as values *)
    (* Using a fresh type variable that will be unified during type checking *)
    ("Bool", UnitValue, Mono BoolType);
    ("Int", UnitValue, Mono IntType);
    ("String", UnitValue, Mono StringType);
    ("Char", UnitValue, Mono CharType);
    ("Float", UnitValue, Mono FloatType);
    ("Unit", UnitValue, Mono UnitType);
    (* Equality primitives for Eq typeclass *)
    ("int_eq", BuiltInFunction GenericEq, Mono (IntType => (IntType => BoolType)));
    ( "float_eq",
      BuiltInFunction GenericEq,
      Mono (FloatType => (FloatType => BoolType)) );
    ( "str_eq",
      BuiltInFunction GenericEq,
      Mono (StringType => (StringType => BoolType)) );
    ( "char_eq",
      BuiltInFunction GenericEq,
      Mono (CharType => (CharType => BoolType)) );
    ( "bool_eq",
      BuiltInFunction GenericEq,
      Mono (BoolType => (BoolType => BoolType)) );
    ( "unit_eq",
      BuiltInFunction GenericEq,
      Mono (UnitType => (UnitType => BoolType)) );
    (* Compare primitives for Ord typeclass — return Ordering (LT|EQ|GT) *)
    ( "int_compare",
      BuiltInFunction GenericCompare,
      Mono (IntType => (IntType => CTypeApp ("Ordering", []))) );
    ( "float_compare",
      BuiltInFunction GenericCompare,
      Mono (FloatType => (FloatType => CTypeApp ("Ordering", []))) );
    ( "str_compare",
      BuiltInFunction GenericCompare,
      Mono (StringType => (StringType => CTypeApp ("Ordering", []))) );
    ( "char_compare",
      BuiltInFunction GenericCompare,
      Mono (CharType => (CharType => CTypeApp ("Ordering", []))) );
    ( "bool_compare",
      BuiltInFunction GenericCompare,
      Mono (BoolType => (BoolType => CTypeApp ("Ordering", []))) );
    ( "unit_compare",
      BuiltInFunction GenericCompare,
      Mono (UnitType => (UnitType => CTypeApp ("Ordering", []))) );
    (* Arithmetic operators *)
    ("+", UnitValue, Mono (IntType => (IntType => IntType)));
    ("-", UnitValue, Mono (IntType => (IntType => IntType)));
    ("*", UnitValue, Mono (IntType => (IntType => IntType)));
    ("/", UnitValue, Mono (IntType => (IntType => IntType)));
    ("%", UnitValue, Mono (IntType => (IntType => IntType)));
    (* Comparison operators *)
    ("<", UnitValue, Mono (IntType => (IntType => BoolType)));
    (">", UnitValue, Mono (IntType => (IntType => BoolType)));
    ("<=", UnitValue, Mono (IntType => (IntType => BoolType)));
    (">=", UnitValue, Mono (IntType => (IntType => BoolType)));
    ("==", UnitValue, Mono (IntType => (IntType => BoolType)));
    ("!=", UnitValue, Mono (IntType => (IntType => BoolType)));
    (* Logical operators *)
    ("&&", UnitValue, Mono (BoolType => (BoolType => BoolType)));
    ("||", UnitValue, Mono (BoolType => (BoolType => BoolType)));
  ]

let built_ins_values : (string * value) list =
  List.map (fun (id, v, _) -> (id, v)) built_ins

let built_ins_types : (string * c_type) list =
  List.map (fun (id, _, t) -> (id, t)) built_ins

let code_mapping : (string * string) list =
  [
    ("not", {|
fn a -> if a then false else true
|});
    ("::", {|fn a -> fn b -> a :: b|});
    ( "map",
      {|let rec map f arr =
case arr do
  | [] -> []
  | h :: t -> f h :: map f t
in
map|}
    );
    ( "filter",
      {|let rec filter f arr =
case arr do
  | [] -> []
  | h :: t -> if f h then h :: filter f t else filter f t
in
filter|}
    );
    ( "reduce_left",
      {|let rec fold f acc lst =
      case lst do
      | [] -> acc
      | h :: t -> fold f (f acc h) t
      in fold
    |}
    );
    ( "reduce_right",
      {|let rec fold f lst acc =
      case lst do
      | [] -> acc
      | h :: t -> f h (fold f t acc)
      in fold|}
    );
    ("+", {|fn a -> fn b -> a + b|});
    ("-", {|fn a -> fn b -> a - b|});
    ("*", {|fn a -> fn b -> a * b|});
    ("/", {|fn a -> fn b -> a / b|});
    ("%", {|fn a -> fn b -> a % b|});
    ("<", {|fn a -> fn b -> a < b|});
    (">", {|fn a -> fn b -> a > b|});
    ("<=", {|fn a -> fn b -> a <= b|});
    (">=", {|fn a -> fn b -> a >= b|});
    ("==", {|fn a -> fn b -> a == b|});
    ("!=", {|fn a -> fn b -> if a == b then false else true|});
    ("^", {|fn a -> fn b -> a ^ b|});
    ("&&", {|fn a -> fn b -> a && b|});
    ("||", {|fn a -> fn b -> a || b|});
    ( "list_length",
      {|let rec list_length lst = case lst do | [] -> 0 | _ :: t -> 1 + list_length t in list_length|}
    );
    ("list_head", {|let head = fn lst -> case lst do | h :: _ -> h in head|});
    ("list_tail", {|let tail = fn lst -> case lst do | _ :: t -> t in tail|});
    ( "list_nth",
      {|let rec nth lst n = case lst do | h :: t -> if n == 0 then h else nth t (n - 1) in nth|}
    );
    ("tuple_fst", {|fn p -> case p do | (a, b) -> a|});
    ("tuple_snd", {|fn p -> case p do | (a, b) -> b|});
  ]

(* definitions of the REPL *)
