type rel_op =
  | EQ
  | NE
  | LT
  | GT
  | LE
  | GE

(* Type applications

   There is type currying, but, there is no partial application A type always
   gets fully evaluated.

   In the representation for a polymorphic type, it is not recursive. It is
   parameterized by a list of type variables of fixed length

   Syntax for type application is `pair<t1, t2>`, where t1 and t2 are
   mono_type. *)

type compound_type =
  | FunctionType of factor_type * compound_type
  | BasicType of factor_type

and factor_type =
  | IntegerType
  | StringType
  | BooleanType
  | CharType
  | UnitType
  | FloatType
  | TypeVarWritten of string (* a, b, … in type position; "_" for one not written *)
  | TypeName of string (* t, u, etc. *)
  | ParenFactorType of compound_type
  | VectorType of compound_type list
  | ListType of compound_type
  | TypeApp of string * compound_type list
  | RecordTypeWritten of (string * compound_type) list (* {x: int, y: bool} *)

(** Where something was written: an imported file ([None] for the main one)
    and a line. [None] when not known (code made by a macro, the REPL). *)
type pos = (string option * int) option

type pat =
  | ConsPat of sub_pat * pat
  | SubPat of sub_pat
  | LocPat of pos * pat (* a pattern that can fail to match *)
  | OrPat of pat list (* [p | q], in a [case] *)

and sub_pat =
  | IdPat of string
  | UnitPat
  | VectorPat of pat list
  | RecordPat of (string * pat) list (* { x: pat, y: pat } *)
  | WildcardPat
  | IntPat of int
  | CharPat of char
  | StringPat of string
  | BoolPat of bool
  | NilPat
  | Pat of pat
  | InfixPat of string
  | VariantPat of string * pat option
  | AnnotPat of pat * compound_type (* (p : T), inside a larger pattern *)

type defn =
  | Defn of pat * (string * compound_type) list * compound_type option * expr * compound_type option * int (* pat, constraints, type_annotation, body, return_type, num_explicit_params *)
  | DefnRec of pat * (string * compound_type) list * compound_type option * expr * compound_type option * int (* pat, constraints, type_annotation, body, return_type, num_explicit_params *)
  | DefnMutRec of (pat * (string * compound_type) list * compound_type option * expr * compound_type option * int) list (* mutually recursive definitions *)
  | MacroDef of string * macro_arm list
  | ClassDef of
      string
      * (string * int) list
      * (string * compound_type) list
      * trait_item list
  | InstanceDef of
      string * compound_type * (string * compound_type) list * (string * expr) list
  | TypeDef of string * string list * compound_type
  | SumTypeDef of string * string list * (string * compound_type option) list
  | SumTypeDefRec of string * string list * (string * compound_type option) list
  | SumTypeDefMutRec of (string * string list * (string * compound_type option) list) list (* mutually recursive sum types *)
  | ModDef of string * defn list
  | UseDef of string list
  | ImportDef of string
      (** the path as written; once the imports are resolved, the file of a
          {!FileDef}, whose public names are also names here *)
  | ImportAs of string * string  (** the path (or file, as above) and the name given to it *)
  | Private of defn  (** known only in the file and the module it is in *)
  | FileDef of imported_file * defn list  (** made when the imports are resolved *)

and imported_file = {
  path : string;
  name : string;  (** the module it is, unique once [Module_expand.name_files] has run *)
  pasted : bool;
      (** its public names are those of the place where it is imported, as
          [import "file"] does; else it is a module of its own *)
}

and switch_branch = pat * expr

and macro_fragment_kind =
  | MacroExpr
  | MacroPat
  | MacroType
  | MacroIdent
  | MacroTT
  | MacroLiteral

and macro_param = string * macro_fragment_kind

and macro_matcher =
  | MacroMatcherParams of macro_param list
  | MacroMatcherRepeat of macro_param * bool (* bool=true means +, false means * *)

and macro_arm = macro_tt list * macro_tt list

and expr_or_defn =
  | Expr of expr
  | Definition of defn

and expr =
  | Function of pat * compound_type option * expr
  | Ternary of expr * expr * expr
  | ConsExpr of cons_expr
  | Bind of pat * compound_type option * expr * expr * compound_type option (* pat, type_annotation, e1, e2, return_type *)
  | BindRec of pat * compound_type option * expr * expr * compound_type option (* pat, type_annotation, e1, e2, return_type *)
  | BindMutRec of (pat * compound_type option * expr * compound_type option * int) list * expr (* mutually recursive bindings and body *)
  | Switch of expr * switch_branch list * pos
  | Block of expr_or_defn list

(** Trait member: abstract [val] or default [let] (body may use [BindRec] desugar). *)
and trait_item =
  | TraitVal of string * compound_type
  | TraitLet of string * expr

and cons_expr =
  (* :: *)
  | Cons of disjunction * cons_expr
  | DisjunctionUnderCons of disjunction
  (* [|>] left-associative: [a |> b |> c] is [(a |> b) |> c] → [c (b a)] *)
  | Pipeline of cons_expr * cons_expr

and disjunction =
  (* || *)
  | Disjunction of conjunction * disjunction
  | ConjunctionUnderDisjunction of conjunction

and conjunction =
  (* && *)
  | Conjunction of rel_expr * conjunction
  | RelationUnderConjunction of rel_expr

and rel_expr =
  (* =... <... >... *)
  | Relation of rel_op * rel_expr * arith_expr
  | CustomRelExpr of string * rel_expr * arith_expr
  | ArithmeticUnderRelExpr of arith_expr

and arith_expr =
  (* +... -... *)
  | Plus of arith_expr * term
  | Minus of arith_expr * term
  | CustomArithExpr of string * arith_expr * term
  | Term of term

and term =
  (* *... /... %... *)
  | Mul of term * app_factor
  | Div of term * app_factor * pos
  | Mod of term * app_factor * pos
  | CustomTerm of string * term * app_factor
  | Factor of app_factor

and app_factor =
  | Application of app_factor * factor
  | FactorUnderApplication of factor

and factor =
  | Boolean of bool
  | String of string
  | Unit
  | Integer of int
  | Char of char
  | FloatFactor of float
  | Id of string
  | ParenFactor of expr
  | Opposite of factor
  | Vector of expr list
  | Nil
  | ListSugar of expr list (* list represents a list literal like [1;2;3;4;5] *)
  | ListEnumeration of expr * expr
  | ListComprehension of expr * generator list
  | RecordLit of (string * expr) list
  | RecordUpdate of expr * (string * expr) list (* { expr with field = value, ... } *)
  | FieldAccess of factor * string * pos
  | Place of pos (* where that is, as a string: an argument the compiler adds *)
  | MacroInvoke of string * macro_tt list

and generator = pat * expr

and macro_delim =
  | MacroParen
  | MacroBracket
  | MacroBrace

and macro_tt =
  | MacroTTToken of Lex.token_type
  | MacroTTGroup of macro_delim * macro_tt list

type program = defn list
