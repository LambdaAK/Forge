open Lex
open Condense
open Cexpr
open Env
open Forge_class_util
open Parser.ExprParser

(** [eval_error] represents different kinds of errors that can occur during
    expression evaluation.
    - [PatternMatchError (p, v)] occurs when a pattern [p] fails to match a
      value [v]
    - [BinaryOpError (op, v1, v2)] occurs when a binary operation [op] cannot be
      applied to values [v1] and [v2]
    - [UnboundVariable s] occurs when trying to access a variable [s] that is
      not defined in the environment
    - [TypeError s] occurs when there is a type-related error, with description
      [s]
    - [OtherError s] represents any other evaluation error, with description [s]
*)
type eval_error =
  | PatternMatchError of c_pat * value
  | BinaryOpError of c_bop * value * value
  | UnboundVariable of string
  | TypeError of string
  | OtherError of string
  | Located of string * string  (** where (see {!Loc.where}), message *)

(** [eval_result] is a monad that represents the result of an evaluation.
    - [Ok x] represents a successful evaluation with result [x]
    - [Error e] represents a failed evaluation with error [e] *)
type 'a eval_result =
  | Ok of 'a
  | Error of eval_error

(** [return x] lifts a value [x] into the eval_result monad.
    @param x The value to lift
    @return An eval_result containing the value *)
let return (x : 'a) : 'a eval_result = Ok x

(** [>>=] is the bind operation for the eval_result monad. It chains together
    computations that may fail. If the first computation fails, the error is
    propagated. Otherwise, the result is passed to the next computation.

    @param x The first computation
    @param f The function to apply to the result of the first computation
    @return The result of applying f to x's value, or the error if x failed *)
let ( >>= ) (x : 'a eval_result) (f : 'a -> 'b eval_result) : 'b eval_result =
  match x with
  | Ok x -> f x
  | Error e -> Error e

(** [let*] is a syntactic sugar for the bind operation. It allows writing
    monadic code in a more readable style. For example:
    {[
      let* x = expr1 in
      let* y = expr2 in
      return (x + y)
    ]} *)
let ( let* ) = ( >>= )

(** What [args ()] gives. *)
let program_args : string list ref = ref []

(** The constructor [name], applied to [v]. *)
let construct (name : string) (v : value) : value =
  VariantValue (name, Some (if String.equal name Env.ref_constructor then Contents (ref v) else v))

(** Random numbers: SplitMix64, as in the C runtime, so that a seed gives the
    same numbers in both. *)
let random_state : int64 option ref = ref None

let random_bits () : int64 =
  let open Int64 in
  let s =
    match !random_state with
    | Some s -> s
    | None -> logxor (bits_of_float (Unix.gettimeofday ())) (shift_left (of_int (Unix.getpid ())) 32)
  in
  let s = add s 0x9E3779B97F4A7C15L in
  random_state := Some s;
  let z = mul (logxor s (shift_right_logical s 30)) 0xBF58476D1CE4E5B9L in
  let z = mul (logxor z (shift_right_logical z 27)) 0x94D049BB133111EBL in
  logxor z (shift_right_logical z 31)

(** From 0 to [n - 1], each as likely as the others. *)
let random_int (n : int64) : int64 =
  let limit = Int64.sub Int64.max_int (Int64.rem Int64.max_int n) in
  let rec draw () =
    let x = Int64.shift_right_logical (random_bits ()) 1 in
    if Int64.compare x limit < 0 then Int64.rem x n else draw ()
  in
  draw ()

(** [f] on the elements that an array holds and the index [i], if it has it. *)
let in_array (where : value) (held : value option) (i : int64) (f : value array -> int -> value) : value eval_result =
  let vs = match held with Some (Elements vs) -> vs | _ -> [||] in
  let n = Array.length vs in
  if Int64.compare i 0L >= 0 && Int64.compare i (Int64.of_int n) < 0 then Ok (f vs (Int64.to_int i))
  else
    let where = match where with StringValue w -> w | _ -> "" in
    Error (Located (where, Printf.sprintf "no index %Ld in an array of length %d" i n))

(** Run a program, found on the PATH, and wait for it: as [ls_run_command] in
    the C runtime. *)
let run_command (program : string) (args : string list) : int =
  flush stdout;
  let system_signal n =
    let numbers =
      [ (Sys.sigabrt, 6); (Sys.sigalrm, 14); (Sys.sigfpe, 8); (Sys.sighup, 1); (Sys.sigill, 4);
        (Sys.sigint, 2); (Sys.sigkill, 9); (Sys.sigpipe, 13); (Sys.sigquit, 3); (Sys.sigsegv, 11);
        (Sys.sigterm, 15); (Sys.sigtrap, 5) ]
    in
    match List.assoc_opt n numbers with Some n -> n | None -> abs n
  in
  let rec wait pid =
    match Unix.waitpid [] pid with
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> wait pid
    | _, Unix.WEXITED n -> n
    | _, (Unix.WSIGNALED n | Unix.WSTOPPED n) -> 128 + system_signal n
  in
  if program = "" || List.exists (fun s -> String.contains s '\000') (program :: args) then 127
  else
    match
      Unix.create_process program (Array.of_list (program :: args)) Unix.stdin Unix.stdout Unix.stderr
    with
    | pid -> wait pid
    | exception Unix.Unix_error _ -> 127

(** A line without its final newline, or [None] at the end of the input. *)
let read_line_raw (ic : in_channel) : string option =
  match input_line ic with l -> Some l | exception End_of_file -> None

(** [-]digits[.digits][e[+-]digits]: what [str_to_float] accepts (the same in
    the native runtime). *)
let is_float_text (s : string) : bool =
  let n = String.length s in
  let rec digits i = if i < n && s.[i] >= '0' && s.[i] <= '9' then digits (i + 1) else i in
  let sign cs i = if i < n && List.mem s.[i] cs then i + 1 else i in
  let start = sign [ '-' ] 0 in
  let i = digits start in
  i > start
  &&
  let i = if i < n && s.[i] = '.' then digits (i + 1) else i in
  let i =
    if i < n && (s.[i] = 'e' || s.[i] = 'E') then
      let j = sign [ '+'; '-' ] (i + 1) in
      let k = digits j in
      if k > j then k else i
    else i
  in
  i = n

(** The value a pattern must match does not. *)
let no_match (p : c_pat) : 'a eval_result = Error (Located (Loc.where_pat p, "no pattern matched"))

(** [unwrap_eval_result result] unwraps an eval_result, returning the value if
    successful or failing with an error message if the result is an error.
    @param result The eval_result to unwrap
    @return The unwrapped value
    @raise Failure if the result is an error *)
let unwrap_eval_result (result : 'a eval_result) : 'a =
  match result with
  | Ok x -> x
  | Error _ -> failwith "unwrap_eval_result: error"

(** [string_of_env env] converts an environment to a string representation.
    @param env The environment to convert
    @return A string representation of the environment *)

let string_of_forge_float : float -> string = Lex.string_of_forge_float

(** [float_to_int]: truncation toward zero; out-of-range values give the
    nearest integer and [nan] gives 0 (as the native runtime's
    [ls_float_to_int]). *)
let int64_of_forge_float (f : float) : int64 =
  if Float.is_nan f then 0L
  else if f >= 0x1p63 then Int64.max_int
  else if f <= -0x1p63 then Int64.min_int
  else Int64.of_float f

(** [i] clamped to the indices of [s] (0 to its length). *)
let clamp_index (s : string) (i : int64) : int =
  if Int64.compare i 0L < 0 then 0
  else if Int64.compare i (Int64.of_int (String.length s)) > 0 then String.length s
  else Int64.to_int i

let rec string_of_env (env : env) =
  List.fold_left
    (fun acc (id, v) -> acc ^ "(" ^ id ^ ", " ^ string_of_value v ^ ") ")
    "" env

(** [string_of_value v] converts a value to its string representation.
    @param v The value to convert
    @return A string representation of the value *)
and string_of_value = function
  | IntegerValue i -> Int64.to_string i
  | FloatValue f -> string_of_float f
  | StringValue s -> "\"" ^ s ^ "\""
  | CharValue c -> "'" ^ String.make 1 c ^ "'"
  | BooleanValue b -> string_of_bool b
  | UnitValue -> "()"
  | FunctionClosure _
  | RecursiveFunctionClosure _
  | BuiltInFunction _
  | TypeClassMethod _
  | TypeClassMethodPending _ -> "function"
  | VectorValue values ->
      let values_string : string =
        values |> List.map string_of_value |> String.concat ", "
      in
      "(" ^ values_string ^ ")"
  | ListValue values ->
      let values_string : string =
        values |> List.map string_of_value |> String.concat ", "
      in
      "[" ^ values_string ^ "]"
  | RecordValue fields ->
      let field_strs =
        List.map (fun (name, v) -> name ^ ": " ^ string_of_value v) fields
      in
      "{" ^ String.concat ", " field_strs ^ "}"
  | EnvIndex _ -> "<environment>"
  | Contents r -> string_of_value !r
  | Elements vs -> string_of_value (ListValue (Array.to_list vs))
  | VariantValue (c, None) when String.equal c Env.array_constructor -> "Array []"
  | VariantValue (c, Some vs) when String.equal c Env.array_constructor -> "Array " ^ string_of_value vs
  | VariantValue (cons_name, None) -> cons_name
  | VariantValue (cons_name, Some payload) ->
      let cons_name = if String.equal cons_name Env.ref_constructor then "ref" else cons_name in
      let payload_str = string_of_value payload in
      let needs_parens =
        match payload with
        | VariantValue (_, Some _) -> true
        | VariantValue (c, None) -> String.equal c Env.array_constructor
        | _ -> false
      in
      if needs_parens then cons_name ^ " (" ^ payload_str ^ ")"
      else cons_name ^ " " ^ payload_str

(** [bind_pat p v] attempts to match a pattern [p] against a value [v]. If
    successful, returns Some bindings where bindings is a list of (id, value)
    pairs. If unsuccessful, returns None.
    @param p The pattern to match
    @param v The value to match against
    @return Some bindings if match successful, None otherwise *)
and bind_pat (p : c_pat) (v : value) : env option =
  match (p, v) with
  | CUnitPat, UnitValue -> Some []
  | CWildcardPat, _ -> Some []
  | CIdPat s, _ -> Some [ (s, v) ]
  | CIntPat i, IntegerValue j -> if Int64.equal (Int64.of_int i) j then Some [] else None
  | CStringPat s, StringValue t -> if s = t then Some [] else None
  | CCharPat c, CharValue v -> if c = v then Some [] else None
  | CBoolPat b, BooleanValue c -> if b = c then Some [] else None
  | CNilPat, ListValue [] -> Some []
  | CConsPat (p1, p2), ListValue (v1 :: v2) -> (
      match bind_pat p1 v1 with
      | None -> None
      | Some bindings -> (
          match bind_pat p2 (ListValue v2) with
          | None -> None
          | Some bindings' -> Some (bindings @ bindings')))
  | CVectorPat patterns, VectorValue values -> (
      match (patterns, values) with
      | [], [] -> Some []
      | p :: pt, v :: vt -> (
          match bind_pat p v with
          | None -> None
          | Some bindings -> (
              match bind_pat (CVectorPat pt) (VectorValue vt) with
              | None -> None
              | Some bindings' -> Some (bindings @ bindings')))
      | _ -> None)
  | CRecordPat field_pats, RecordValue fields ->
      let rec go acc = function
        | [] -> Some acc
        | (nm, p) :: rest -> (
            match List.assoc_opt nm fields with
            | None -> None
            | Some v -> (
                match bind_pat p v with
                | None -> None
                | Some b -> go (b @ acc) rest))
      in
      go [] field_pats
  | CVariantPat (cons_name, None), VariantValue (v_cons_name, None) ->
      if cons_name = v_cons_name then Some [] else None
  | ( CVariantPat (cons_name, Some payload_pat),
      VariantValue (v_cons_name, Some payload_v) ) ->
      if cons_name = v_cons_name then
        bind_pat payload_pat (match payload_v with Contents r -> !r | v -> v)
      else None
  | _ -> None

(** [bind_static p t] attempts to match the pattern [p] against the type [t] in
    a static (type-level) context. If the pattern matches the type, it returns
    [Some bindings], where [bindings] is a list of (variable name, type) pairs
    for each identifier bound in the pattern. If the pattern does not match the
    type, it returns [None].

    - [CUnitPat, UnitType]: matches the unit pattern to the unit type, returns
      empty bindings.
    - [CWildcardPat, _]: wildcard pattern matches any type, returns empty
      bindings.
    - [CIdPat s, _]: identifier pattern matches any type, binds the identifier
      to the type.
    - [CVectorPat patterns, VectorType types]: recursively matches each pattern
      in the vector to the corresponding type in the vector type. Returns the
      combined bindings if all match, otherwise [None].
    - [_]: any other pattern-type combination does not match, returns [None]. *)

and bind_static (p : c_pat) (t : c_type) : (string * c_type) list option =
  (* Helper to extract the monomorphic type from a c_type, if possible *)
  let rec get_mono_type (t : c_type) : mono_type option =
    match t with
    | Mono m -> Some m
    | PolyType (_, t') -> get_mono_type t'
    | Constrained (_, t') -> get_mono_type t'
  in
  match p with
  | CUnitPat -> (
      match get_mono_type t with
      | Some UnitType -> Some []
      | _ -> None)
  | CCharPat _ -> (
      match get_mono_type t with
      | Some CharType -> Some []
      | _ -> None)
  | CWildcardPat -> Some []
  | CIdPat s -> Some [ (s, t) ]
  | CVectorPat patterns -> (
      match get_mono_type t with
      | Some (VectorType types) -> (
          match (patterns, types) with
          | [], [] -> Some []
          | p :: pt, t :: tt -> (
              match bind_static p (Mono t) with
              | None -> None
              | Some bindings -> (
                  match bind_static (CVectorPat pt) (Mono (VectorType tt)) with
                  | None -> None
                  | Some bindings' -> Some (bindings @ bindings')))
          | _ -> None)
      | _ -> None)
  | CRecordPat field_pats -> (
      match get_mono_type t with
      | Some (RecordType rfields) ->
          let rec go acc = function
            | [] -> Some acc
            | (nm, p) :: rest -> (
                match List.assoc_opt nm rfields with
                | None -> None
                | Some rt -> (
                    match bind_static p (Mono rt) with
                    | None -> None
                    | Some b -> go (b @ acc) rest))
          in
          go [] field_pats
      | _ -> None)
  | CVariantPat (_cons_name, payload_pat_opt) -> (
      (* For constructor patterns, we need to check if the type is a sum type *)
      (* For now, we'll just bind the payload if present *)
      match (payload_pat_opt, get_mono_type t) with
      | None, Some (CTypeApp _) -> Some [] (* Nullary constructor *)
      | Some payload_pat, Some (CTypeApp _) ->
          (* Constructor with payload - we need to extract the payload type *)
          (* For now, use a fresh type variable for the payload *)
          bind_static payload_pat (Mono (TypeVar "$payload"))
      | _ -> None)
  | CNilPat -> (
      match get_mono_type t with
      | Some (CListType _) -> Some []
      | _ -> None)
  | CConsPat (p1, p2) -> (
      match get_mono_type t with
      | Some (CListType elem) -> (
          match bind_static p1 (Mono elem) with
          | None -> None
          | Some b1 -> (
              match bind_static p2 (Mono (CListType elem)) with
              | None -> None
              | Some b2 -> Some (b1 @ b2)))
      | _ -> None)
  | CIntPat _ | CBoolPat _ | CStringPat _ -> None

(** Best-effort reification of a runtime value into a [mono_type] for typeclass
    dictionary lookup (scalars, lists, vectors, records of supported shapes). *)
let rec mono_type_of_value (v : value) : mono_type option =
  match v with
  | IntegerValue _ -> Some IntType
  | BooleanValue _ -> Some BoolType
  | StringValue _ -> Some StringType
  | CharValue _ -> Some CharType
  | FloatValue _ -> Some FloatType
  | UnitValue -> Some UnitType
  | ListValue [] -> None
  | ListValue (x :: xs) -> (
      match mono_type_of_value x with
      | Some et ->
          if
            List.for_all
              (fun y ->
                match mono_type_of_value y with
                | Some et' -> et' = et
                | None -> false)
              xs
          then Some (CListType et)
          else None
      | None -> None)
  | VectorValue vs ->
      let rec go acc = function
        | [] -> Some (VectorType (List.rev acc))
        | h :: t -> (
            match mono_type_of_value h with
            | Some m -> go (m :: acc) t
            | None -> None)
      in
      go [] vs
  | RecordValue fields -> (
      let rec map_fields = function
        | [] -> Some []
        | (nm, fv) :: rest -> (
            match mono_type_of_value fv with
            | None -> None
            | Some t -> (
                match map_fields rest with
                | None -> None
                | Some tl -> Some ((nm, t) :: tl)))
      in
      match map_fields fields with
      | Some pairs -> Some (RecordType pairs)
      | None -> None)
  | VariantValue _
  | FunctionClosure _
  | RecursiveFunctionClosure _
  | BuiltInFunction _
  | TypeClassMethod _
  | TypeClassMethodPending _ | EnvIndex _ | Contents _ | Elements _ -> None

(** Declaration index of every constructor seen so far (filled when sum types
    are evaluated): constructors compare in declaration order, as in OCaml and
    in native code. *)
let ctor_order : (string, int) Hashtbl.t = Hashtbl.create 64

exception Compare_functions

(** The entries of the map [m] in the order of their keys, then [rest]. *)
let rec map_entries (m : value) (rest : value list) : value list =
  match m with
  | VariantValue (_, Some (VectorValue [ l; k; v; r; _ ])) ->
      map_entries l (VectorValue [ k; v ] :: map_entries r rest)
  | _ -> rest

(** {2 The program's own [Eq] and [Ord]}

    A comparison uses the instances the program has written, for the values it
    is given and for those inside them. Types are gone here, so a value's shape
    says which instance is for it. An instance counts once it is defined. *)

type own_instance = {
  own_class : string;
  own_head : mono_type;
  own_methods : (string * value) list;
}

(** Those with the fewest type variables first. *)
let own_instances : own_instance list ref = ref []

(** The type each constructor is of: its name, parameters, and the type of what
    the constructor holds. *)
let ctor_types : (string, string * string list * mono_type option) Hashtbl.t = Hashtbl.create 64

(** Whether [v] can be of type [t]. Of a list, the first element is enough. *)
let rec fits (v : value) (t : mono_type) : bool =
  match (t, v) with
  | (TypeVar _ | TCtorApp _), _ -> true
  | IntType, IntegerValue _
  | FloatType, FloatValue _
  | BoolType, BooleanValue _
  | StringType, StringValue _
  | CharType, CharValue _
  | UnitType, UnitValue
  | ( FunctionType _,
      ( FunctionClosure _ | RecursiveFunctionClosure _ | BuiltInFunction _ | TypeClassMethod _
      | TypeClassMethodPending _ ) ) ->
      true
  | CListType t, ListValue vs | CTypeApp ("Array", [ t ]), ListValue vs -> ( match vs with [] -> true | v :: _ -> fits v t)
  | CTypeApp ("Array", [ t ]), Elements vs -> Array.length vs = 0 || fits vs.(0) t
  | CTypeApp ("Ref", [ t ]), Contents r -> fits !r t
  | VectorType ts, VectorValue vs -> List.compare_lengths ts vs = 0 && List.for_all2 fits vs ts
  | RecordType ts, RecordValue vs ->
      let ts = List.filter (fun (f, _) -> not (String.equal f row_field)) ts in
      List.compare_lengths ts vs = 0
      && List.for_all (fun (f, t) -> match List.assoc_opt f vs with Some v -> fits v t | None -> false) ts
  | FixedPoint (_, t), _ -> fits v t
  | TypeName n, _ -> fits v (CTypeApp (n, []))
  | CTypeApp (n, args), VariantValue (c, held) -> (
      match Hashtbl.find_opt ctor_types c with
      | Some (n', params, holds) when String.equal n n' -> (
          match (held, holds) with
          | Some v, Some t when List.compare_lengths params args = 0 ->
              List.for_all (function TypeVar _ -> true | _ -> false) args
              || fits_with (List.combine params args) v t
          | _ -> true)
      | _ -> false)
  | _ -> false

(** {!fits}, where the type variables of [t] stand for the types in [sub]. *)
and fits_with (sub : (string * mono_type) list) (v : value) (t : mono_type) : bool =
  let find x =
    let is (p, _) = String.equal p x || String.equal ("$written(" ^ p ^ ")") x in
    Stdlib.Option.map snd (List.find_opt is sub)
  in
  let rec put t =
    match t with
    | TypeVar x -> Stdlib.Option.value ~default:t (find x)
    | FunctionType (a, b) -> FunctionType (put a, put b)
    | VectorType ts -> VectorType (List.map put ts)
    | CListType t -> CListType (put t)
    | CTypeApp (n, ts) -> CTypeApp (n, List.map put ts)
    | RecordType fs -> RecordType (List.map (fun (f, t) -> (f, put t)) fs)
    | FixedPoint (n, t) -> FixedPoint (n, put t)
    | t -> t
  in
  fits v (put t)

(** The method [m] of the program's own instance of [cls] for [a] and [b]. *)
let own_method (cls : string) (m : string) (a : value) (b : value) : value option =
  match (!own_instances, a) with
  | [], _ | _, (IntegerValue _ | StringValue _ | CharValue _ | BooleanValue _ | FloatValue _ | UnitValue) -> None
  | all, _ ->
      let is_for i =
        String.equal i.own_class cls && fits a i.own_head && fits b i.own_head
        &&
        (* Two empty lists can be of any type. *)
        match (a, b) with ListValue [], ListValue [] -> false | _ -> true
      in
      Stdlib.Option.bind (List.find_opt is_for all) (fun i -> List.assoc_opt m i.own_methods)

exception Own_method_failed of eval_error

(** Give a method two arguments ([eval_c_expr] is defined below). *)
let call_method : (value -> value -> value -> value) ref = ref (fun _ _ _ -> UnitValue)

(** What a comparison is for: [==], [<] and the others, or [compare]. *)
type comparison = Equality | Order | Total_order

(** The comparison used by [==], [!=], [<], [<=], [>], [>=]: in the way of the
    values' own instance if there is one, else {!compare_parts}. *)
let rec compare_values (what : comparison) (a : value) (b : value) : int =
  let cls, m = match what with Equality -> ("Eq", "==") | Order | Total_order -> ("Ord", "compare") in
  match own_method cls m a b with
  | None -> compare_parts what a b
  | Some f -> (
      match !call_method f a b with
      | BooleanValue equal -> if equal then 0 else 1
      | VariantValue ("LT", _) -> -1
      | VariantValue ("EQ", _) -> 0
      | _ -> 1)

(** Structural comparison: lexicographic on tuples, lists and records (fields
    in name order); constructors by declaration order, then payload. Comparing
    functions is an error (as in OCaml).

    A NaN is unordered: comparing it with anything, itself included, gives a
    positive result. Callers therefore only test [= 0], [< 0] and [<= 0], and
    get [>] and [>=] by swapping the operands, so that every operator except
    [!=] is false on a NaN. Only for [Total_order] is it equal to itself, and
    below every other float. *)
and compare_parts (what : comparison) (a : value) (b : value) : int =
  let compare_values = compare_values what in
  let compare_value_lists = compare_value_lists what in
  match (a, b) with
  | IntegerValue x, IntegerValue y -> Int64.compare x y
  | FloatValue x, FloatValue y ->
      if what = Total_order then compare x y else if x < y then -1 else if x = y then 0 else 1
  | StringValue x, StringValue y -> compare x y
  | CharValue x, CharValue y -> compare x y
  | BooleanValue x, BooleanValue y -> compare x y
  | UnitValue, UnitValue -> 0
  | VectorValue xs, VectorValue ys | ListValue xs, ListValue ys -> compare_value_lists xs ys
  | RecordValue fs, RecordValue gs ->
      let sorted l = List.map snd (List.sort (fun (x, _) (y, _) -> String.compare x y) l) in
      compare_value_lists (sorted fs) (sorted gs)
  | Contents a, Contents b -> compare_values !a !b
  | Elements a, Elements b -> compare_value_lists (Array.to_list a) (Array.to_list b)
  | VariantValue (c, _), VariantValue _ when String.equal c Env.empty_map || String.equal c Env.map_node ->
      compare_value_lists (map_entries a []) (map_entries b [])
  | VariantValue (c1, p1), VariantValue (c2, p2) -> (
      let c =
        match (Hashtbl.find_opt ctor_order c1, Hashtbl.find_opt ctor_order c2) with
        | Some i1, Some i2 -> compare i1 i2
        | _ -> String.compare c1 c2
      in
      if c <> 0 then c
      else
        match (p1, p2) with
        | Some x, Some y -> compare_values x y
        | None, None -> 0
        | None, Some _ -> -1
        | Some _, None -> 1)
  | ( ( FunctionClosure _ | RecursiveFunctionClosure _ | BuiltInFunction _
      | TypeClassMethod _ | TypeClassMethodPending _ ),
      _ )
  | ( _,
      ( FunctionClosure _ | RecursiveFunctionClosure _ | BuiltInFunction _
      | TypeClassMethod _ | TypeClassMethodPending _ ) ) ->
      raise Compare_functions
  | _ -> compare a b

and compare_value_lists (what : comparison) (xs : value list) (ys : value list) : int =
  match (xs, ys) with
  | [], [] -> 0
  | [], _ -> -1
  | _, [] -> 1
  | x :: xt, y :: yt ->
      let c = compare_values what x y in
      if c <> 0 then c else compare_value_lists what xt yt

let resolve_tc_method_value (_env : env) (v : value) : value =
  (* Keep overloaded methods symbolic until we see call arguments. Eagerly
     picking an arbitrary dictionary here breaks higher-order uses (e.g.
     [map show [1,2]]). *)
  v

(** Make the garbage collector suit the evaluator. Evaluation recurses on
    the OCaml stack, and every minor collection scans the whole stack, so with
    the default minor heap (256k words) a recursion a million calls deep
    spends most of its time collecting, and the cost grows with the square of
    the depth. A 64 MB minor heap makes collections rare.

    For the same reason the stack is limited to 128 MB (several million
    nested calls), not OCaml's 1 GB: endless recursion would otherwise run
    for minutes, and take gigabytes, before it is reported. [FORGE_STACK_MB]
    changes the limit, as in native programs. Left alone when
    [OCAMLRUNPARAM] is set. *)
let tune_gc () : unit =
  if Sys.getenv_opt "OCAMLRUNPARAM" = None then
    let stack_mb =
      match Stdlib.Option.bind (Sys.getenv_opt "FORGE_STACK_MB") int_of_string_opt with
      | Some n when n > 0 -> n
      | _ -> 128
    in
    Gc.set
      {
        (Gc.get ()) with
        minor_heap_size = 8 * 1024 * 1024;
        stack_limit = stack_mb * 1024 * 1024 / (Sys.word_size / 8);
      }

(** Instance dictionaries ([__forge_dict_...]) are bound once, at top level,
    and never change. They are recorded here as they are defined, so that
    run-time dispatch can find one even from a closure created before it
    (the prelude's functions, the list builtins). A function call evaluates
    its body in the closure's own environment. *)
let global_dicts : (string, value) Hashtbl.t = Hashtbl.create 64

(** The registered dictionaries, most recent first (the order of an env). *)
let global_dict_list : (string * value) list ref = ref []

let reset_global_dicts () =
  Hashtbl.reset global_dicts;
  own_instances := [];
  global_dict_list := []

let is_instance_dict_name (name : string) : bool =
  String.starts_with ~prefix:"__forge_dict_" name

(** Record the instance dictionaries bound in [new_env] above [old_env]. *)
let register_global_dicts (new_env : env) (old_env : env) : unit =
  let rec go l =
    if l != old_env then
      match l with
      | [] -> ()
      | (name, v) :: rest ->
          go rest;
          if is_instance_dict_name name then (
            Hashtbl.replace global_dicts name v;
            global_dict_list := (name, v) :: !global_dict_list)
  in
  go new_env

(** An environment is a list, most recent binding first. Every so often the
    interpreter adds an index entry holding all the bindings after it, so that
    looking up a global (a built-in, a prelude function or constructor) does
    not walk the whole list. *)
let index_key = "\000index"

let rec env_lookup (s : string) (env : env) : value option =
  match env with
  | [] -> None
  | (_, EnvIndex t) :: _ -> Hashtbl.find_opt t s
  | (k, v) :: rest -> if String.equal k s then Some v else env_lookup s rest

let index_env (env : env) : env =
  let t = Hashtbl.create 1024 in
  let rec fill = function
    | [] -> ()
    | (_, EnvIndex t0) :: _ -> Hashtbl.iter (fun k v -> if not (Hashtbl.mem t k) then Hashtbl.replace t k v) t0
    | (k, v) :: rest ->
        if not (Hashtbl.mem t k) then Hashtbl.replace t k v;
        fill rest
  in
  fill env;
  (index_key, EnvIndex t) :: env

(** A dictionary by name: the environment's binding, else the registry. *)
let lookup_dict (env : env) (name : string) : value option =
  match env_lookup name env with
  | Some v -> Some v
  | None -> Hashtbl.find_opt global_dicts name

(** [eval_c_expr ce env] evaluates a condensed expression [ce] in the context of
    environment [env].
    @param ce The condensed expression to evaluate
    @param env The environment to evaluate in
    @return The result of evaluation *)
let rec eval_c_expr (ce : c_expr) (env : env) : value eval_result =
  match ce with
  | EInt i -> IntegerValue (Int64.of_int i) |> return
  | EFloat f -> FloatValue f |> return
  | EString s -> StringValue s |> return
  | EChar c -> CharValue c |> return
  | EBool b -> BooleanValue b |> return
  | ENil -> ListValue [] |> return
  | EUnit -> UnitValue |> return
  | EId (s, _) -> (
      (* Check if this is a nullary constructor (VariantValue) *)
      match env_lookup s env with
      | Some (VariantValue (cons_name, None)) ->
          VariantValue (cons_name, None) |> return
      | Some v -> v |> return
      | None -> (
          match if is_instance_dict_name s then Hashtbl.find_opt global_dicts s else None with
          | Some v -> v |> return
          | None -> Error (UnboundVariable s)))
  | EBop (op, e1, e2) -> eval_bop op e1 e2 env
  | EFunction (p, _, e) -> FunctionClosure (env, p, None, e) |> return
  | EListEnumeration (e1, e2) -> eval_list_enumeration e1 e2 env
  | EListComprehension (e, generators) ->
      let* envs = generate_envs_from_generators generators env in
      let rec eval_envs acc = function
        | [] -> return (List.rev acc)
        | en :: rest ->
            let* v = eval_c_expr e en in
            eval_envs (v :: acc) rest
      in
      let* values = eval_envs [] envs in
      ListValue values |> return
  | EVector expressions ->
      (* evaluate each sub expression to a value, collecting results *)
      let rec eval_vector acc = function
        | [] -> return (VectorValue (List.rev acc))
        | e :: rest ->
            let* v = eval_c_expr e env in
            eval_vector (v :: acc) rest
      in
      eval_vector [] expressions
  | ESwitch (e, branches, w) -> (
      let* v_raw : value = eval_c_expr e env in
      let v = resolve_tc_method_value env v_raw in
      (* see if v matches any pattern in branches *)
      let rec take_arm = function
        | [] -> Error (Located (w, "no pattern matched"))
        | (p, e) :: rest -> (
            match (bind_pat p v, e) with
            | None, _ -> take_arm rest
            | Some bindings, ETernary (guard, e, EId (n, _)) when String.equal n next_arm -> (
                let* g = eval_c_expr guard (bindings @ env) in
                match g with
                | BooleanValue true -> eval_c_expr e (bindings @ env)
                | _ -> take_arm rest)
            | Some bindings, e -> eval_c_expr e (bindings @ env))
      in
      take_arm branches)
  | ETernary (e1, e2, e3) -> (
      let* v1 : value = eval_c_expr e1 env in
      match v1 with
      | BooleanValue true -> eval_c_expr e2 env
      | BooleanValue false -> eval_c_expr e3 env
      | _ -> Error (OtherError "eval_c_expr: ETernary"))
  | EApp (e1, e2) -> (
      let* v1 : value = eval_c_expr e1 env in
      let* v2_raw : value = eval_c_expr e2 env in
      let v2 = resolve_tc_method_value env v2_raw in
      match v1 with
      | BuiltInFunction f -> eval_builtin f v2
      | FunctionClosure (env', p, _, e) -> (
          let env_for_body = env' in
          (* Check if this is a constructor function by checking the pattern *)
          (* Constructor functions have a special pattern name starting with "__constructor_" *)
          match p with
          | CIdPat pattern_name
            when String.length pattern_name > 14
                 && String.sub pattern_name 0 14 = "__constructor_" ->
              (* Extract the constructor name *)
              let cons_name =
                String.sub pattern_name 14 (String.length pattern_name - 14)
              in
              (* This is a constructor - create VariantValue *)
              construct cons_name v2 |> return
          | _ -> (
              (* Regular function application *)
              match bind_pat p v2 with
              | Some env'' -> eval_c_expr e (env'' @ env_for_body)
              | None -> no_match p))
      (* recursive function *)
      | RecursiveFunctionClosure (env'_ref, p, _, e) -> (
          let env' : env = !env'_ref in
          let env_for_body = env' in
          match bind_pat p v2 with
          | Some env'' -> eval_c_expr e (env'' @ env_for_body)
          | None -> no_match p)
      | TypeClassMethod (cls_name, method_name) ->
          dispatch_typeclass_method_args env cls_name method_name [ v2 ]
      | TypeClassMethodPending (cls_name, method_name, applied_args) ->
          dispatch_typeclass_method_args env cls_name method_name
            (applied_args @ [ v2 ])
      | _ -> Error (OtherError "eval_c_expr: EApp"))
  | EBind (pattern, _, e1, e2, _) ->
      (* We have let p = e1 in e2. We can convert this to (fun p -> e2) e1 and
         evaluate that instead. As far as dynamic semantics go, they are the
         same thing! *)

      (* construct the modified expression *)
      let modified_expr = EApp (EFunction (pattern, None, e2), e1) in
      (* evaluate the modified expression *)
      eval_c_expr modified_expr env
  | EBindRec (pattern, _, e1, e2, _) -> (
      let* v1 : value = eval_c_expr e1 env in
      let v1_rec =
        match v1 with
        | FunctionClosure (closure_env, closure_pat, _, closure_body) ->
            RecursiveFunctionClosure
              (ref closure_env, closure_pat, None, closure_body)
        | _ -> v1 (* not a function, so the rec doesn't really mean anything *)
      in

      (* backpatch *)
      match v1_rec with
      | RecursiveFunctionClosure (env_ref, _, _, _) -> (
          let recursive_bindings_option : env option =
            bind_pat pattern v1_rec
          in
          match recursive_bindings_option with
          | None -> no_match pattern
          | Some recursive_bindings ->
              env_ref := recursive_bindings @ env;
              eval_c_expr e2 (recursive_bindings @ env))
      | _ -> (
          (* evaluate a regular let expression *)
          let new_bindings_option : env option = bind_pat pattern v1_rec in
          match new_bindings_option with
          | None -> no_match pattern
          | Some new_bindings -> eval_c_expr e2 (new_bindings @ env)))
  | EBindMutRec (bindings, body) ->
      (* For mutually recursive bindings: 1. Evaluate all bodies to get closures
         2. Create recursive closures for all of them 3. Create bindings for all
         of them 4. Backpatch all environment references 5. Evaluate body in the
         extended environment *)

      (* First pass: evaluate bodies and create recursive closures *)
      let* bindings_and_refs =
        let rec process_bindings acc = function
          | [] -> return (List.rev acc)
          | (pat, _, expr, _, _) :: rest -> (
              let* value = eval_c_expr expr env in
              let value_rec, env_ref_opt =
                match value with
                | FunctionClosure (closure_env, closure_pat, _, closure_body) ->
                    let env_ref = ref closure_env in
                    ( RecursiveFunctionClosure
                        (env_ref, closure_pat, None, closure_body),
                      Some env_ref )
                | _ -> (value, None)
              in
              match bind_pat pat value_rec with
              | None ->
                  no_match pat
              | Some new_bindings ->
                  process_bindings ((new_bindings, env_ref_opt) :: acc) rest)
        in
        process_bindings [] bindings
      in

      (* Collect all bindings *)
      let all_bindings = List.flatten (List.map fst bindings_and_refs) in

      (* Second pass: backpatch all recursive function closures *)
      let () =
        List.iter
          (fun (_, env_ref_opt) ->
            match env_ref_opt with
            | Some env_ref -> env_ref := all_bindings @ env
            | None -> ())
          bindings_and_refs
      in

      (* Evaluate body in the extended environment *)
      eval_c_expr body (all_bindings @ env)
  | ERecordLit fields ->
      (* Evaluate each field expression and create a record value *)
      let rec eval_fields acc = function
        | [] -> return (RecordValue (List.rev acc))
        | (name, expr) :: rest ->
            let* value = eval_c_expr expr env in
            eval_fields ((name, value) :: acc) rest
      in
      eval_fields [] fields
  | ERecordUpdate (record_expr, updates) -> (
      (* Evaluate the record, then overlay the updates *)
      let* record_value = eval_c_expr record_expr env in
      match record_value with
      | RecordValue fields ->
          let rec apply_updates acc = function
            | [] -> return (RecordValue acc)
            | (field_name, field_expr) :: rest ->
                let* field_value = eval_c_expr field_expr env in
                let updated =
                  (field_name, field_value)
                  :: List.filter (fun (n, _) -> n <> field_name) acc
                in
                apply_updates updated rest
          in
          apply_updates fields updates
      | _ -> Error (OtherError "Record update on non-record value"))
  | EFieldAccess (record_expr, field_name) -> (
      (* Evaluate the record expression and extract the field *)
      let* record_value = eval_c_expr record_expr env in
      match record_value with
      | RecordValue fields -> (
          match List.assoc_opt field_name fields with
          | Some v -> return v
          | None ->
              Error
                (OtherError ("Field " ^ field_name ^ " not found in record")))
      | _ -> Error (OtherError "Field access on non-record value"))

and apply_function_value env v_fn v_arg : value eval_result =
  let v_arg = resolve_tc_method_value env v_arg in
  match v_fn with
  | BuiltInFunction f -> eval_builtin f v_arg
  | FunctionClosure (env', p, _, e) -> (
      let env_for_body = env' in
      match p with
      | CIdPat pattern_name
        when String.length pattern_name > 14
             && String.sub pattern_name 0 14 = "__constructor_" ->
          let cons_name =
            String.sub pattern_name 14 (String.length pattern_name - 14)
          in
          construct cons_name v_arg |> return
      | _ -> (
          match bind_pat p v_arg with
          | Some env'' -> eval_c_expr e (env'' @ env_for_body)
          | None -> no_match p))
  | RecursiveFunctionClosure (env'_ref, p, _, e) -> (
      let env' : env = !env'_ref in
      let env_for_body = env' in
      match bind_pat p v_arg with
      | Some env'' -> eval_c_expr e (env'' @ env_for_body)
      | None -> no_match p)
  | TypeClassMethod (cls_name, method_name) ->
      dispatch_typeclass_method_args env cls_name method_name [ v_arg ]
  | TypeClassMethodPending (cls_name, method_name, applied_args) ->
      dispatch_typeclass_method_args env cls_name method_name
        (applied_args @ [ v_arg ])
  | _ -> Error (OtherError "apply_function_value: not callable")

and dispatch_typeclass_method_args env cls_name method_name (args : value list)
    : value eval_result =
  let is_pending_value = function
    | TypeClassMethodPending _ -> true
    | _ -> false
  in
  let is_acceptable_result (v : value) : bool =
    if is_pending_value v then false
    else
      match (cls_name, method_name) with
      | "Show", "show" -> (
          match v with
          | StringValue _ -> true
          | _ -> false)
      | _ -> true
  in
  let apply_all (method_fn : value) : value eval_result =
    let rec go fn = function
      | [] -> return fn
      | arg :: rest ->
          let* fn' = apply_function_value env fn arg in
          go fn' rest
    in
    go method_fn args
  in
  let method_for_dict (dict_name : string) : value option =
    match lookup_dict env dict_name with
    | Some (RecordValue fields) -> List.assoc_opt method_name fields
    | Some ((FunctionClosure _ | RecursiveFunctionClosure _) as dict_fn) -> (
        (* An instance with [requires] clauses is a function of the required
           dictionaries; at run time, give it dispatching dictionaries. *)
        let requires =
          match
            List.find_opt
              (fun i -> String.equal i.inst_dict dict_name)
              !Forge_class_util.instances
          with
          | Some i -> List.filter (fun (_, t) -> match t with TypeVar _ -> true | _ -> false) i.inst_requires
          | None -> []
        in
        let dynamic_dict (cls : string) : value =
          let methods =
            match List.assoc_opt cls !Forge_class_util.class_methods with
            | Some ms -> ms
            | None -> []
          in
          RecordValue (List.map (fun m -> (m, TypeClassMethod (cls, m))) methods)
        in
        let rec apply_all fn = function
          | [] -> Some fn
          | (cls, _) :: rest -> (
              match apply_function_value env fn (dynamic_dict cls) with
              | Ok fn' -> apply_all fn' rest
              | Error _ -> None)
        in
        match apply_all dict_fn requires with
        | Some (RecordValue fields) -> List.assoc_opt method_name fields
        | _ -> None)
    | _ -> None
  in
  let forge_dict_slug ~(class_name : string) (dict_name : string) :
      string option =
    let p = "__forge_dict_" ^ class_name ^ "_" in
    if String.starts_with ~prefix:p dict_name then
      Some
        (String.sub dict_name (String.length p)
           (String.length dict_name - String.length p))
    else None
  in
  let dict_candidate_matches_tau ~(dict_name : string) ~(class_name : string)
      (tau : mono_type) : bool =
    match forge_dict_slug ~class_name dict_name with
    | None -> false
    | Some sfx -> (
        let sfx_starts (pre : string) = String.starts_with ~prefix:pre sfx in
        match tau with
        | TypeVar _ -> true
        | IntType -> sfx_starts "int" || sfx_starts "Int"
        | FloatType -> sfx_starts "float" || sfx_starts "Float"
        | BoolType -> sfx_starts "bool" || sfx_starts "Bool"
        | StringType -> sfx_starts "string" || sfx_starts "String"
        | CharType -> sfx_starts "char" || sfx_starts "Char"
        | UnitType -> sfx_starts "unit" || sfx_starts "Unit"
        | CListType _ -> sfx_starts "list"
        | CTypeApp (n, _) -> sfx_starts n || sfx_starts (n ^ "__")
        | FixedPoint (n, _) -> sfx_starts ("mu_" ^ n) || sfx_starts n
        | _ -> true)
  in
  let try_from_tau (tau : mono_type) : value eval_result option =
    let dict_name = dict_for_instance ~class_name:cls_name tau in
    let try_apply_method (method_fn : value) : value eval_result option =
      match apply_all method_fn with
      | Ok v when not (is_acceptable_result v) -> None
      | result -> Some result
    in
    let prefix = "__forge_dict_" ^ cls_name ^ "_" in
    let rec scan = function
      | [] -> None
      | (k, _) :: rest ->
          if
            String.starts_with ~prefix k
            && dict_candidate_matches_tau ~dict_name:k ~class_name:cls_name
                 tau
          then
            match method_for_dict k with
            | Some method_fn -> (
                match try_apply_method method_fn with
                | Some result -> Some result
                | None -> scan rest)
            | None -> scan rest
          else scan rest
    in
    match method_for_dict dict_name with
    | Some method_fn -> (
        match try_apply_method method_fn with
        | Some result -> Some result
        | None -> ( match scan env with Some r -> Some r | None -> scan !global_dict_list))
    | None -> ( match scan env with Some r -> Some r | None -> scan !global_dict_list)
  in
  let try_from_list_shape () : value eval_result option =
    let prefix = "__forge_dict_" ^ cls_name ^ "_list__" in
    let rec scan = function
      | [] -> None
      | (k, _) :: rest ->
          if String.starts_with ~prefix k then
            match method_for_dict k with
            | Some method_fn -> (
                match apply_all method_fn with
                | Ok v when not (is_acceptable_result v) -> scan rest
                | Ok v -> Some (Ok v)
                | result -> Some result)
            | None -> scan rest
          else scan rest
    in
    match scan env with Some r -> Some r | None -> scan !global_dict_list
  in
  let try_any_dict_for_class () : value eval_result option =
    let prefix = "__forge_dict_" ^ cls_name ^ "_" in
    let rec scan = function
      | [] -> None
      | (k, _) :: rest ->
          if String.starts_with ~prefix k then
            (match method_for_dict k with
            | Some method_fn -> (
                match apply_all method_fn with
                | Ok v when not (is_acceptable_result v) -> scan rest
                | Ok v -> Some (Ok v)
                | Error _ -> scan rest)
            | None -> scan rest)
          else scan rest
    in
    match scan env with Some r -> Some r | None -> scan !global_dict_list
  in
  (* Prefer later arguments first: for curried methods like fold_left, the class
     key often appears near the end (the container argument). *)
  let rec try_args = function
    | [] -> None
    | arg :: rest -> (
        match mono_type_of_value arg with
        | Some tau -> (
            match try_from_tau tau with
            | Some (Ok v) -> Some (Ok v)
            | Some (Error _) | None -> (
                match arg with
                | ListValue _ -> (
                    match try_from_list_shape () with
                    | Some (Ok v) -> Some (Ok v)
                    | Some (Error _) | None -> try_args rest)
                | VariantValue _ -> (
                    match try_any_dict_for_class () with
                    | Some (Ok v) -> Some (Ok v)
                    | Some (Error _) | None -> try_args rest)
                | _ -> try_args rest))
        | None -> (
            match arg with
            | ListValue _ -> (
                match try_from_list_shape () with
                | Some (Ok v) -> Some (Ok v)
                | Some (Error _) | None -> try_args rest)
            | VariantValue _ -> (
                match try_any_dict_for_class () with
                | Some (Ok v) -> Some (Ok v)
                | Some (Error _) | None -> try_args rest)
            | _ -> try_args rest))
  in
  match try_args (List.rev args) with
  | Some result -> result
  | None -> return (TypeClassMethodPending (cls_name, method_name, args))

(** A trait method whose instance nothing determined (e.g. [pure 7] printed
    without saying which [Applicative]) reached an operation that needs its
    value. *)
and ambiguous_method (cls : string) (m : string) : value eval_result =
  Error
    (OtherError
       (Printf.sprintf
          "ambiguous type: cannot tell which `%s` instance `%s` should use here (add a type annotation)"
          cls m))

and eval_builtin (f : builtin_function) (v : value) : value eval_result =
  match (f, v) with
  | Print, StringValue s ->
      print_string s;
      (* Show whole lines at once, as a terminal's line buffering would. *)
      if String.ends_with ~suffix:"\n" s then flush stdout;
      return UnitValue
  | Eprint, StringValue s ->
      flush stdout;
      prerr_string s;
      flush stderr;
      return UnitValue
  | ReadLine, UnitValue -> (
      flush stdout;
      match read_line_raw stdin with
      | Some l -> return (ListValue [ StringValue l ])
      | None -> return (ListValue []))
  | ReadFile, StringValue path -> (
      match In_channel.with_open_bin path In_channel.input_all with
      | s -> return (ListValue [ StringValue s ])
      | exception Sys_error _ -> return (ListValue []))
  | WriteFile append, StringValue path -> BuiltInFunction (WriteFilePartial (append, path)) |> return
  | WriteFilePartial (append, path), StringValue s -> (
      let mode = if append then Open_append else Open_trunc in
      match
        Out_channel.with_open_gen [ Open_wronly; Open_creat; Open_binary; mode ] 0o666 path (fun oc ->
            output_string oc s)
      with
      | () -> return (BooleanValue true)
      | exception Sys_error _ -> return (BooleanValue false))
  | Assign, r -> BuiltInFunction (AssignPartial r) |> return
  | AssignPartial (VariantValue (_, Some (Contents r))), v ->
      r := v;
      return UnitValue
  | ArrayOp ("length", _), VariantValue (_, vs) ->
      return (IntegerValue (Int64.of_int (match vs with Some (Elements vs) -> Array.length vs | _ -> 0)))
  | ArrayOp ("make", [ IntegerValue n ]), v -> (
      if Int64.compare n 0L < 0 then
        Error (OtherError (Printf.sprintf "an array cannot have the length %Ld" n))
      else if Int64.equal n 0L then return (VariantValue (Env.array_constructor, None))
      else if Int64.compare n (Int64.of_int Sys.max_array_length) > 0 then Error (OtherError "out of memory")
      else
        match Array.make (Int64.to_int n) v with
        | vs -> return (VariantValue (Env.array_constructor, Some (Elements vs)))
        | exception Out_of_memory -> Error (OtherError "out of memory"))
  | ArrayOp ("get", [ VariantValue (_, vs); where ]), IntegerValue i ->
      in_array where vs i (fun vs i -> vs.(i))
  | ArrayOp ("set", [ IntegerValue i; VariantValue (_, vs); where ]), v ->
      in_array where vs i (fun vs i -> vs.(i) <- v; UnitValue)
  | ArrayOp (op, args), v -> return (BuiltInFunction (ArrayOp (op, v :: args)))
  | Now, UnitValue -> return (FloatValue (Unix.gettimeofday ()))
  | GetEnv, StringValue name ->
      let valid = not (String.contains name '\000' || String.contains name '=') in
      return
        (ListValue
           (match if valid then Sys.getenv_opt name else None with Some v -> [ StringValue v ] | None -> []))
  | ListDir, StringValue path ->
      return
        (ListValue
           (match if String.contains path '\000' then None else Some (Sys.readdir path) with
           | None | (exception Sys_error _) -> []
           | Some names ->
               Array.sort String.compare names;
               [ ListValue (List.map (fun n -> StringValue n) (Array.to_list names)) ]))
  | RandomSeed, IntegerValue n ->
      random_state := Some n;
      return UnitValue
  | RandomInt, IntegerValue n ->
      if Int64.compare n 1L < 0 then
        Error (OtherError (Printf.sprintf "Random.int needs a number above 0, not %Ld" n))
      else return (IntegerValue (random_int n))
  | RandomFloat, UnitValue ->
      return (FloatValue (Int64.to_float (Int64.shift_right_logical (random_bits ()) 11) *. 0x1p-53))
  | RunCommand, StringValue program -> BuiltInFunction (RunCommandPartial program) |> return
  | RunCommandPartial program, ListValue args ->
      let args = List.map (function StringValue s -> s | _ -> "") args in
      return (IntegerValue (Int64.of_int (run_command program args)))
  | Args, UnitValue -> return (ListValue (List.map (fun a -> StringValue a) !program_args))
  | Exit, IntegerValue n -> Stdlib.exit (Int64.to_int (Int64.logand n 255L))
  | StrToFloat, StringValue s ->
      return (ListValue (if is_float_text s then [ FloatValue (float_of_string s) ] else []))
  | IntToString, IntegerValue i -> StringValue (Int64.to_string i) |> return
  | IntToFloat, IntegerValue i -> FloatValue (Int64.to_float i) |> return
  | FloatToInt, FloatValue f -> IntegerValue (int64_of_forge_float f) |> return
  | FloatToString, FloatValue f -> StringValue (string_of_forge_float f) |> return
  | CharToString, CharValue c -> StringValue (String.make 1 c) |> return
  | CharToInt, CharValue c -> IntegerValue (Int64.of_int (Char.code c)) |> return
  | IntToChar, IntegerValue i ->
      if Int64.compare i 0L < 0 || Int64.compare i 255L > 0 then Error (OtherError "int_to_char: character code out of range")
      else CharValue (Char.chr (Int64.to_int i)) |> return
  | ListToString, ListValue cs ->
      StringValue (String.of_seq (List.to_seq (List.map (function CharValue c -> c | _ -> '?') cs))) |> return
  | StringToList, StringValue s ->
      let char_list =
        s |> String.to_seq |> List.of_seq |> List.map (fun c -> CharValue c)
      in
      ListValue char_list |> return
  | StrLength, StringValue s -> IntegerValue (Int64.of_int (String.length s)) |> return
  | FloatOp op, FloatValue a -> BuiltInFunction (FloatOpPartial (op, a)) |> return
  | FloatOpPartial (op, a), FloatValue b ->
      FloatValue
        (match op with
        | "+." -> a +. b
        | "-." -> a -. b
        | "*." -> a *. b
        | _ -> a /. b)
      |> return
  | FloatMath f, FloatValue x ->
      FloatValue (match f with "sqrt" -> sqrt x | "exp" -> exp x | _ -> log x) |> return
  | StrSlice, StringValue s -> BuiltInFunction (StrSlicePartial1 s) |> return
  | StrSlicePartial1 s, IntegerValue start ->
      BuiltInFunction (StrSlicePartial2 (s, clamp_index s start)) |> return
  | StrSlicePartial2 (s, start), IntegerValue len ->
      let len = min (clamp_index s len) (String.length s - start) in
      StringValue (String.sub s start len) |> return
  | GenericEq, v -> BuiltInFunction (GenericEqPartial v) |> return
  | GenericEqPartial v1, v2 -> BooleanValue (v1 = v2) |> return
  | GenericCompare, v -> BuiltInFunction (GenericComparePartial v) |> return
  | GenericComparePartial v1, v2 ->
      let c = compare v1 v2 in
      if c < 0 then VariantValue ("LT", None) |> return
      else if c > 0 then VariantValue ("GT", None) |> return
      else VariantValue ("EQ", None) |> return
  | StrLength, _ -> Error (OtherError "str_length: expected string")
  | StrSlice, _ -> Error (OtherError "str_slice: expected string")
  | StrSlicePartial1 _, _ -> Error (OtherError "str_slice: expected int")
  | StrSlicePartial2 _, _ -> Error (OtherError "str_slice: expected int")
  | _, (TypeClassMethod (cls, m) | TypeClassMethodPending (cls, m, _)) -> ambiguous_method cls m
  | _ -> Error (OtherError "eval_builtin: unimplemented")

and generate_envs_from_generators generators env : env list eval_result =
  match generators with
  | [] -> return [ env ]
  | (p, e) :: t -> (
      let* v = eval_c_expr e env in
      match v with
      | ListValue values ->
          let rec collect_envs acc = function
            | [] -> return (List.flatten (List.rev acc))
            | value :: rest -> (
                match bind_pat p value with
                | None -> collect_envs acc rest
                | Some bindings ->
                    let new_env = bindings @ env in
                    let* envs = generate_envs_from_generators t new_env in
                    collect_envs (envs :: acc) rest)
          in
          collect_envs [] values
      | _ ->
          Error
            (OtherError "generate_envs_from_generators: expected a list value"))

and eval_bop (op : c_bop) (e1 : c_expr) (e2 : c_expr) (env : env) :
    value eval_result =
  match op with
  | CAnd -> (
      let* v1 : value = eval_c_expr e1 env in
      match v1 with
      | BooleanValue false -> BooleanValue false |> return
      | BooleanValue true -> eval_c_expr e2 env
      | _ -> Error (OtherError "eval_bop: CAnd expects boolean operands"))
  | COr -> (
      let* v1 : value = eval_c_expr e1 env in
      match v1 with
      | BooleanValue true -> BooleanValue true |> return
      | BooleanValue false -> eval_c_expr e2 env
      | _ -> Error (OtherError "eval_bop: COr expects boolean operands"))
  | _ -> (
      let* v1 : value = eval_c_expr e1 env in
      let* v2 : value = eval_c_expr e2 env in
      match (op, v1, v2) with
      | CPlus, IntegerValue a, IntegerValue b -> IntegerValue (Int64.add a b) |> return
      | CMinus, IntegerValue a, IntegerValue b -> IntegerValue (Int64.sub a b) |> return
      | CMul, IntegerValue a, IntegerValue b -> IntegerValue (Int64.mul a b) |> return
      | CDiv w, IntegerValue a, IntegerValue b ->
          if Int64.equal b 0L then Error (Located (w, "division by zero"))
          else IntegerValue (Int64.div a b) |> return
      | CMod w, IntegerValue a, IntegerValue b ->
          if Int64.equal b 0L then Error (Located (w, "division by zero"))
          else IntegerValue (Int64.rem a b) |> return
      | CConcat, StringValue s1, StringValue s2 ->
          StringValue (s1 ^ s2) |> return
      | (CEQ | CNE | CLT | CLE | CGT | CGE | CCompare | CPlain _), a, b -> (
          let own =
            match comparison_method op with Some (cls, m) -> own_method cls m a b | None -> None
          in
          let op = match op with CPlain op -> op | op -> op in
          match
            match (own, op) with
            | Some f, _ -> !call_method f a b
            | None, CEQ -> BooleanValue (compare_parts Equality a b = 0)
            | None, CNE -> BooleanValue (compare_parts Equality a b <> 0)
            | None, CLT -> BooleanValue (compare_parts Order a b < 0)
            | None, CLE -> BooleanValue (compare_parts Order a b <= 0)
            | None, CGT -> BooleanValue (compare_parts Order b a < 0)
            | None, CGE -> BooleanValue (compare_parts Order b a <= 0)
            | None, _ ->
                let c = compare_parts Total_order a b in
                VariantValue ((if c < 0 then "LT" else if c > 0 then "GT" else "EQ"), None)
          with
          | exception Compare_functions -> Error (OtherError "cannot compare functions")
          | exception Own_method_failed e -> Error e
          | v -> v |> return)
      | CCons, v, ListValue vs -> ListValue (v :: vs) |> return
      | _ -> Error (OtherError "eval_bop: unimplemented"))

and eval_list_enumeration e1 e2 env : value eval_result =
  let* v1 = eval_c_expr e1 env in
  let* v2 = eval_c_expr e2 env in
  match (v1, v2) with
  | IntegerValue a, IntegerValue b ->
      let rec down_from i acc =
        if Int64.compare i a < 0 then acc
        else down_from (Int64.pred i) (IntegerValue i :: acc)
      in
      ListValue (down_from b []) |> return
  | _ -> Error (OtherError "eval_list_enumeration: expected two integers")

(* let eval_c_empty_env (s : string) : value = eval_c_expr (s |> list_of_string
   |> lex |> parse_expr |> fst |> condense_expr) [] *)

and eval_c_empty_env (s : string) : value eval_result =
  let tokens = s |> list_of_string |> lex in
  let token_types = List.map (fun t -> t.token_type) tokens in
  let parse_result = expr_parser token_types in
  match parse_result with
  | None -> Error (OtherError "eval_c_empty_env: parsing failed")
  | Some (e, _) ->
      let c_e = condense_expr e in
      eval_c_expr c_e []

and initial_env () : (string * value) list eval_result =
  reset_global_dicts ();
  let rec map_env acc = function
    | [] -> Ok (List.rev acc @ built_ins_values)
    | (id, code) :: rest -> (
        match Loc.in_builtin id (fun () -> eval_c_empty_env code) with
        | Ok v -> map_env ((id, v) :: acc) rest
        | Error e ->
            Error
              (OtherError
                 ("initial_env: failed to evaluate code for " ^ id ^ ": "
                 ^
                 match e with
                 | OtherError msg -> msg
                 | _ -> "")))
  in
  map_env [] code_mapping

(* env code *)

and c_eval_ce (ce : c_expr) : string eval_result =
  let* initial_env = initial_env () in
  match eval_c_expr ce initial_env with
  | Ok v -> string_of_value v |> return
  | Error _ -> Error (OtherError "c_eval_ce: evaluation failed")

and c_eval (s : string) : string eval_result =
  let tokens = s |> list_of_string |> lex in
  let token_types = List.map (fun t -> t.token_type) tokens in
  let parse_result = expr_parser token_types in
  match parse_result with
  | None -> Error (OtherError "c_eval: parsing failed")
  | Some (e, _) -> (
      let c_e = condense_expr e in
      let* initial_env = initial_env () in
      match eval_c_expr c_e initial_env with
      | Ok v -> string_of_value v |> return
      | Error _ -> Error (OtherError "c_eval: evaluation failed"))

and create_generic_type : c_pat -> c_type = function
  | CUnitPat -> Mono UnitType
  | CWildcardPat -> Mono (fresh_type_var ())
  | CIdPat _ -> Mono (fresh_type_var ())
  | CIntPat _ -> Mono IntType
  | CCharPat _ -> Mono CharType
  | CStringPat _ -> Mono StringType
  | CBoolPat _ -> Mono BoolType
  | CNilPat -> Mono (CListType (fresh_type_var ()))
  | CConsPat _ -> Mono (CListType (fresh_type_var ()))
  | CVectorPat patterns ->
      Mono
        (VectorType
           (List.map
              (fun p ->
                match create_generic_type p with
                | Mono t -> t
                | PolyType (_, _) | Constrained _ ->
                    failwith
                      "Polymorphic types not supported in create_generic_type \
                       for vectors")
              patterns))
  | CRecordPat fields ->
      Mono
        (RecordType
           (List.map
              (fun (name, p) ->
                ( name,
                  match create_generic_type p with
                  | Mono t -> t
                  | PolyType (_, _) | Constrained _ ->
                      failwith
                        "Polymorphic types not supported in \
                         create_generic_type for records" ))
              fields))
  | CVariantPat (_cons_name, payload_pat_opt) -> (
      match payload_pat_opt with
      | None -> Mono (fresh_type_var ()) (* Nullary constructor *)
      | Some payload_pat -> create_generic_type payload_pat)

(** [expr_of_pat p] converts a pattern [p] of type [c_pat] into a corresponding
    expression of type [c_expr]. This is useful for cases where a pattern needs
    to be treated as an expression, such as in pattern matching code generation
    or evaluation. Note that wildcard patterns are not allowed and will raise an
    exception.

    @param p The pattern to convert
    @return The corresponding expression
    @raise Failure if the pattern is a wildcard (CWildcardPat) *)
and expr_of_pat : c_pat -> c_expr = function
  | CUnitPat -> EUnit
  | CWildcardPat -> failwith "expr_of_pat: wildcard pattern not allowed"
  | CIdPat s -> EId (s, None)
  | CIntPat i -> EInt i
  | CCharPat c -> EChar c
  | CStringPat s -> EString s
  | CBoolPat b -> EBool b
  | CNilPat -> ENil
  | CConsPat (p1, p2) -> EBop (CCons, expr_of_pat p1, expr_of_pat p2)
  | CVectorPat patterns -> EVector (List.map expr_of_pat patterns)
  | CRecordPat fields ->
      ERecordLit (List.map (fun (name, p) -> (name, expr_of_pat p)) fields)
  | CVariantPat (cons_name, payload_pat_opt) -> (
      (* Constructor patterns can't be directly converted to expressions *)
      (* For now, we'll create an identifier expression for the constructor *)
      match payload_pat_opt with
      | None -> EId (cons_name, None)
      | Some payload_pat -> EApp (EId (cons_name, None), expr_of_pat payload_pat))

(** [eval_defn d env] evaluates a definition [d] in the context of environment
    [env].
    @param d The definition to evaluate
    @param env The environment to evaluate in
    @return The new bindings introduced by the definition *)
and eval_defn (d : c_defn) (env : env) : env eval_result =
  match eval_defn_core d env with
  | Ok env' ->
      register_global_dicts env' env;
      let* () = register_own_instance d in
      Ok env'
  | Error e -> Error e

(** Let the operators use the instance that [d] defines, if it is one of the
    program's own. *)
and register_own_instance (d : c_defn) : unit eval_result =
  match d with
  | (CDefn (CIdPat name, _, _, _, _, _) | CDefnRec (CIdPat name, _, _, _, _, _)) when is_instance_dict_name name -> (
      match
        ( List.find_opt (fun i -> i.inst_own && String.equal i.inst_dict name) !Forge_class_util.instances,
          Hashtbl.find_opt global_dicts name )
      with
      | Some i, Some dict -> (
          (call_method :=
             fun f a b ->
               let result =
                 let* f = apply_function_value [] f a in
                 apply_function_value [] f b
               in
               match result with Ok v -> v | Error e -> raise (Own_method_failed e));
          let rec given f = function
            | [] -> return f
            | (cls, _) :: rest ->
                let* any = eval_c_expr (any_dict cls) [] in
                let* f = apply_function_value [] f any in
                given f rest
          in
          let* dict = given dict i.inst_requires in
          match dict with
          | RecordValue own_methods ->
              let own = { own_class = i.inst_class; own_head = i.inst_head; own_methods } in
              let others =
                List.filter
                  (fun o -> not (String.equal o.own_class own.own_class && o.own_head = own.own_head))
                  !own_instances
              in
              let variables o = variables_in o.own_head in
              own_instances := List.stable_sort (fun a b -> compare (variables a) (variables b)) (own :: others);
              return ()
          | _ -> return ())
      | _ -> return ())
  | _ -> return ()

and mono_type_of_scheme (t : c_type) : mono_type =
  match t with Mono t -> t | PolyType (_, t) | Constrained (_, t) -> mono_type_of_scheme t

(** Note the constructors of a sum type: their order, and what they hold. *)
and register_constructors ((name, params, ctors) : string * string list * (string * c_type option) list) : unit =
  List.iteri
    (fun i (c, holds) ->
      Hashtbl.replace ctor_order c i;
      Hashtbl.replace ctor_types c (name, params, Stdlib.Option.map mono_type_of_scheme holds))
    ctors

and eval_defn_core (d : c_defn) (env : env) : env eval_result =
  let rec backpatch_recursive_closures (new_bindings : env) (v : value) : unit =
    match v with
    | RecursiveFunctionClosure (env_ref, _, _, _) ->
        env_ref := new_bindings @ !env_ref
    | RecordValue fields ->
        List.iter
          (fun (_, field_v) -> backpatch_recursive_closures new_bindings field_v)
          fields
    | VectorValue vs | ListValue vs ->
        List.iter (backpatch_recursive_closures new_bindings) vs
    | IntegerValue _ | FloatValue _ | StringValue _ | BooleanValue _
    | CharValue _ | UnitValue | FunctionClosure _ | BuiltInFunction _
    | TypeClassMethod _ | TypeClassMethodPending _ | VariantValue _ | EnvIndex _ | Contents _ | Elements _ -> ()
  in
  match d with
  | CDefn (pat, _, _, body, _, _) -> (
      (* Evaluate the body in the current environment *)
      let* value = eval_c_expr body env in
      (* Try to bind the pattern to the value *)
      match bind_pat pat value with
      | None -> no_match pat
      | Some new_bindings ->
          List.iter
            (fun (_, v) -> backpatch_recursive_closures new_bindings v)
            new_bindings;
          new_bindings |> return)
  | CDefnRec (pat, _, _, body, _, _) -> (
      (* For recursive definitions, we need to create a recursive closure *)
      let* value = eval_c_expr body env in
      let value_rec =
        match value with
        | FunctionClosure (closure_env, closure_pat, _, closure_body) ->
            RecursiveFunctionClosure
              (ref closure_env, closure_pat, None, closure_body)
        | _ ->
            value (* not a function, so the rec doesn't really mean anything *)
      in
      (* Try to bind the pattern to the recursive value *)
      match bind_pat pat value_rec with
      | None -> no_match pat
      | Some new_bindings ->
          (* If it's a recursive function, backpatch the environment *)
          (match value_rec with
          | RecursiveFunctionClosure (env_ref, _, _, _) ->
              env_ref := new_bindings @ env
          | _ -> ());
          new_bindings |> return)
  | CDefnMutRec defns ->
      (* For mutually recursive definitions: 1. Create recursive closures for
         all functions 2. Create bindings for all of them 3. Backpatch all
         environment references *)

      (* First pass: create bindings with temporary values and collect closure
         refs *)
      let* initial_bindings_and_refs =
        let rec process_defns acc = function
          | [] -> return (List.rev acc)
          | (pat, _, _, body, _, _) :: rest -> (
              let* value = eval_c_expr body env in
              let value_rec, env_ref_opt =
                match value with
                | FunctionClosure (closure_env, closure_pat, _, closure_body) ->
                    let env_ref = ref closure_env in
                    ( RecursiveFunctionClosure
                        (env_ref, closure_pat, None, closure_body),
                      Some env_ref )
                | _ -> (value, None)
              in
              match bind_pat pat value_rec with
              | None ->
                  no_match pat
              | Some new_bindings ->
                  process_defns ((new_bindings, env_ref_opt) :: acc) rest)
        in
        process_defns [] defns
      in

      (* Collect all bindings *)
      let all_bindings =
        List.flatten (List.map fst initial_bindings_and_refs)
      in

      (* Second pass: backpatch all recursive function closures *)
      let () =
        List.iter
          (fun (_, env_ref_opt) ->
            match env_ref_opt with
            | Some env_ref -> env_ref := all_bindings @ env
            | None -> ())
          initial_bindings_and_refs
      in

      return all_bindings
  | CClassDecl (_trait_name, params, methods, _default_lets) -> (
      match params with
      | [ _ ] ->
          let bindings =
            List.concat_map
              (fun (mname, _, dispatch_cls) ->
                [
                  (mname, TypeClassMethod (dispatch_cls, mname));
                  (method_alias dispatch_cls mname, TypeClassMethod (dispatch_cls, mname));
                ])
              methods
          in
          return bindings
      | _ -> return [])
  | CTypeAlias _ ->
      (* doesn't do anything *)
      return []
  | CSumType (type_name, type_params, constructors) ->
      register_constructors (type_name, type_params, constructors);
      (* Create constructor functions in the dynamic environment *)
      (* Each constructor is a function that creates a VariantValue *)
      (* For constructors with payload: function that takes payload and returns VariantValue *)
      (* For nullary constructors: just the VariantValue itself *)
      let constructor_bindings =
        List.map
          (fun (cons_name, payload_type_opt) ->
            match payload_type_opt with
            | None ->
                (* Nullary constructor - it's just a value, not a function *)
                (cons_name, VariantValue (cons_name, None))
            | Some _ ->
                (* Constructor with payload - create a function that wraps payload in VariantValue *)
                (* We'll use a special pattern to mark this as a constructor function *)
                (* The function takes the payload and we'll handle it specially in EApp *)
                ( cons_name,
                  FunctionClosure
                    ( [],
                      (* Use a special pattern that we can recognize as a
                         constructor *)
                      CIdPat ("__constructor_" ^ cons_name),
                      None,
                      (* The body doesn't matter - we'll handle constructor
                         application specially *)
                      EUnit ) ))
          constructors
      in
      return constructor_bindings
  | CSumTypeRec (type_name, type_params, constructors) ->
      register_constructors (type_name, type_params, constructors);
      (* Recursive sum types work the same way at runtime as regular sum types.
         The recursion is handled at the type level via FixedPoint. Constructors
         implicitly perform the "fold" operation, and pattern matching performs
         the "unfold" operation. *)
      let constructor_bindings =
        List.map
          (fun (cons_name, payload_type_opt) ->
            match payload_type_opt with
            | None ->
                (* Nullary constructor - it's just a value, not a function *)
                (cons_name, VariantValue (cons_name, None))
            | Some _ ->
                (* Constructor with payload - create a function that wraps
                   payload in VariantValue *)
                ( cons_name,
                  FunctionClosure
                    ([], CIdPat ("__constructor_" ^ cons_name), None, EUnit) ))
          constructors
      in
      return constructor_bindings
  | CSumTypeRecMutRec types ->
      List.iter register_constructors types;
      (* Mutually recursive sum types work the same way at runtime as regular
         recursive sum types. Create constructor bindings for all types. *)
      let all_constructor_bindings =
        List.concat_map
          (fun (_type_name, _type_params, constructors) ->
            List.map
              (fun (cons_name, payload_type_opt) ->
                match payload_type_opt with
                | None ->
                    (* Nullary constructor *)
                    (cons_name, VariantValue (cons_name, None))
                | Some _ ->
                    (* Constructor with payload *)
                    ( cons_name,
                      FunctionClosure
                        ([], CIdPat ("__constructor_" ^ cons_name), None, EUnit)
                    ))
              constructors)
          types
      in
      return all_constructor_bindings

and string_of_bop = function
  | CPlus -> "+"
  | CMinus -> "-"
  | CMul -> "*"
  | CDiv _ -> "/"
  | CMod _ -> "%"
  | CConcat -> "^"
  | CEQ -> "=="
  | CNE -> "!="
  | CLT -> "<"
  | CLE -> "<="
  | CGT -> ">"
  | CGE -> ">="
  | CAnd -> "&&"
  | COr -> "||"
  | CCons -> "::"
  | CCompare -> "compare"
  | CPlain op -> string_of_bop op

and string_of_pat = function
  | CUnitPat -> "()"
  | CWildcardPat -> "_"
  | CIdPat s -> s
  | CIntPat i -> string_of_int i
  | CCharPat c -> "'" ^ String.make 1 c ^ "'"
  | CStringPat s -> "\"" ^ s ^ "\""
  | CBoolPat b -> string_of_bool b
  | CNilPat -> "[]"
  | CConsPat (p1, p2) -> string_of_pat p1 ^ " :: " ^ string_of_pat p2
  | CVectorPat ps -> "(" ^ String.concat ", " (List.map string_of_pat ps) ^ ")"
  | CRecordPat fs ->
      "{"
      ^ String.concat ", "
          (List.map (fun (n, p) -> n ^ ": " ^ string_of_pat p) fs)
      ^ "}"
  | CVariantPat (cons_name, None) -> cons_name
  | CVariantPat (cons_name, Some payload_pat) ->
      cons_name ^ " " ^ string_of_pat payload_pat

and string_of_eval_error = function
  | PatternMatchError (p, v) ->
      "Pattern match error: " ^ string_of_pat p ^ " != " ^ string_of_value v
  | BinaryOpError (op, v1, v2) ->
      "Binary operation error: " ^ string_of_bop op ^ " " ^ string_of_value v1
      ^ " " ^ string_of_value v2
  | UnboundVariable s -> "Unbound variable: " ^ s
  | TypeError s -> "Type error: " ^ s
  | OtherError s -> "Error: " ^ s
  | Located (w, s) ->
      "Error: " ^ if String.starts_with ~prefix:"in " w then s ^ " " ^ w else s
