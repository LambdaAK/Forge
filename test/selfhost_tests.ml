(** The compiler written in Forge ([selfhost/]) against the one in OCaml: they
    must do the same on every Forge program here, on odd texts, and on random
    ones. *)

open OUnit2
open Forge_test_util
open Language.Expr
module Lex = Language.Lex

(* The tokens as [selfhost/token.forge] prints them. *)

let quoted (s : string) : string =
  let char c =
    let n = Char.code c in
    if n < 32 || n > 126 || c = '\\' then Printf.sprintf "\\%d;" n else String.make 1 c
  in
  "\"" ^ String.concat "" (List.map char (List.of_seq (String.to_seq s))) ^ "\""

let kind_text : Lex.token_type -> string =
  let open Lex in
  function
  | Integer n -> "int " ^ string_of_int n
  | FloatToken f -> "float " ^ Language.Ceval.string_of_forge_float f
  | Boolean b -> "bool " ^ string_of_bool b
  | CharToken c -> "char " ^ quoted (String.make 1 c)
  | StringToken s -> "string " ^ quoted s
  | Id s -> "id " ^ s
  | Relop s -> "relop " ^ s
  | Addop s -> "addop " ^ s
  | Mulop s -> "mulop " ^ s
  | Logop s -> "logop " ^ s
  | Bang -> "macro !"
  | t -> Lex.source_of_token_type t

let tokens (source : string) : string =
  match Lex.lex (List.of_seq (String.to_seq source)) with
  | exception Lex.Lex_error (message, line) -> Printf.sprintf "error, line %d: %s\n" line message
  | tokens ->
      String.concat ""
        (List.map
           (fun (t : Lex.token) ->
             Printf.sprintf "%d %d-%d %s\n" t.line t.byte_start t.byte_end (kind_text t.token_type))
           tokens)

(* The syntax tree as [selfhost/ast.forge] prints it. The two trees are shaped
   differently: the one in OCaml has a type for each level of precedence. *)

let node name parts = "(" ^ String.concat " " (name :: parts) ^ ")"
let listed f l = "[" ^ String.concat " " (List.map f l) ^ "]"
let maybe f = function None -> "-" | Some x -> f x
let line_text : pos -> string = function Some (None, line) -> string_of_int line | _ -> "?"
let number = string_of_int

let rec ty = function
  | BasicType t -> simple_ty t
  | FunctionType (a, b) -> node "->" [ simple_ty a; ty b ]

and simple_ty = function
  | IntegerType -> "Int"
  | StringType -> "String"
  | BooleanType -> "Bool"
  | CharType -> "Char"
  | UnitType -> "Unit"
  | FloatType -> "Float"
  | TypeVarWritten n -> node "var" [ n ]
  | TypeName n -> node "name" [ n ]
  | TypeApp (n, ts) -> node "app" [ n; listed ty ts ]
  | VectorType ts -> node "tuple" [ listed ty ts ]
  | ListType t -> node "list" [ ty t ]
  | RecordTypeWritten fs -> node "record" [ listed (fun (n, t) -> node n [ ty t ]) fs ]
  | ParenFactorType t -> node "paren" [ ty t ]

let rec pat = function
  | ConsPat (p, q) -> node "::" [ sub_pat p; pat q ]
  | SubPat p -> sub_pat p
  | LocPat (pos, p) -> node ("@" ^ line_text pos) [ pat p ]
  | OrPat ps -> node "or" [ listed pat ps ]

and sub_pat = function
  | IdPat n -> n
  | InfixPat n -> node "op" [ n ]
  | UnitPat -> "()"
  | WildcardPat -> "wildcard"
  | IntPat n -> number n
  | CharPat c -> node "char" [ quoted (String.make 1 c) ]
  | StringPat s -> quoted s
  | BoolPat b -> node "bool" [ string_of_bool b ]
  | NilPat -> "nil"
  | Pat p -> pat p
  | VectorPat ps -> node "tuple" [ listed pat ps ]
  | RecordPat fs -> node "record" [ listed (fun (n, p) -> node n [ pat p ]) fs ]
  | VariantPat (n, p) -> node "constructor" [ n; maybe pat p ]
  | AnnotPat (p, t) -> node "typed" [ pat p; ty t ]

let rec tree = function
  | MacroTTToken t -> kind_text t
  | MacroTTGroup (d, ts) ->
      node (match d with MacroParen -> "parens" | MacroBracket -> "brackets" | MacroBrace -> "braces") [ listed tree ts ]

let constraint_ (n, t) = node n [ ty t ]

let rec expr = function
  | Function (p, t, e) -> node "fn" [ pat p; maybe ty t; expr e ]
  | Ternary (a, b, c) -> node "if" [ expr a; expr b; expr c ]
  | ConsExpr e -> cons e
  | Bind (p, t, e, body, result) -> node "let" [ pat p; maybe ty t; expr e; expr body; maybe ty result ]
  | BindRec (p, t, e, body, result) -> node "letrec" [ pat p; maybe ty t; expr e; expr body; maybe ty result ]
  | BindMutRec (bs, body) ->
      let binding (p, t, e, result, n) = node "bind" [ pat p; maybe ty t; expr e; maybe ty result; number n ] in
      node "letrecs" [ listed binding bs; expr body ]
  | Switch (e, l, pos) -> node ("case@" ^ line_text pos) [ expr e; arms l ]
  | Block items -> node "block" [ listed (function Expr e -> node "do" [ expr e ] | Definition d -> defn d) items ]

and arms l = listed (fun (p, e) -> node "arm" [ pat p; expr e ]) l

and cons = function
  | Cons (a, b) -> node "::" [ disjunction a; cons b ]
  | DisjunctionUnderCons e -> disjunction e
  | Pipeline (a, b) -> node "|>" [ cons a; cons b ]

and disjunction = function
  | Disjunction (a, b) -> node "||" [ conjunction a; disjunction b ]
  | ConjunctionUnderDisjunction e -> conjunction e

and conjunction = function
  | Conjunction (a, b) -> node "&&" [ relation a; conjunction b ]
  | RelationUnderConjunction e -> relation e

and relation = function
  | Relation (op, a, b) ->
      let op = match op with EQ -> "==" | NE -> "!=" | LT -> "<" | GT -> ">" | LE -> "<=" | GE -> ">=" in
      node op [ relation a; sum b ]
  | CustomRelExpr (op, a, b) -> node op [ relation a; sum b ]
  | ArithmeticUnderRelExpr e -> sum e

and sum = function
  | Plus (a, b) -> node "+" [ sum a; term b ]
  | Minus (a, b) -> node "-" [ sum a; term b ]
  | CustomArithExpr (op, a, b) -> node op [ sum a; term b ]
  | Term e -> term e

and term = function
  | Mul (a, b) -> node "*" [ term a; application b ]
  | Div (a, b, pos) -> node ("/@" ^ line_text pos) [ term a; application b ]
  | Mod (a, b, pos) -> node ("%@" ^ line_text pos) [ term a; application b ]
  | CustomTerm (op, a, b) -> node op [ term a; application b ]
  | Factor e -> application e

and application = function
  | Application (f, x) -> node "apply" [ application f; factor x ]
  | FactorUnderApplication e -> factor e

and factor = function
  | Boolean b -> node "bool" [ string_of_bool b ]
  | String s -> quoted s
  | Unit -> "()"
  | Integer n -> number n
  | Char c -> node "char" [ quoted (String.make 1 c) ]
  | FloatFactor f -> node "float" [ Lex.string_of_forge_float f ]
  | Id n -> n
  | ParenFactor e -> node "paren" [ expr e ]
  | Opposite e -> node "negate" [ factor e ]
  | Vector es -> node "tuple" [ listed expr es ]
  | Nil -> "nil"
  | ListSugar es -> node "list" [ listed expr es ]
  | ListEnumeration (a, b) -> node "range" [ expr a; expr b ]
  | ListComprehension (e, gs) -> node "comprehension" [ expr e; arms gs ]
  | RecordLit fs -> node "record" [ fields fs ]
  | RecordUpdate (e, fs) -> node "update" [ expr e; fields fs ]
  | Place _ -> "place"
  | FieldAccess (e, n, _) -> node "field" [ factor e; n ]
  | MacroInvoke (n, ts) -> node "macro" [ n; listed tree ts ]

and fields fs = listed (fun (n, e) -> node n [ expr e ]) fs

and defn d =
  let binding (p, cs, t, e, result, n) =
    [ pat p; listed constraint_ cs; maybe ty t; expr e; maybe ty result; number n ]
  in
  let sum (n, ps, cs) = node "sum" [ n; listed Fun.id ps; listed (fun (c, t) -> node c [ maybe ty t ]) cs ] in
  match d with
  | Defn (p, cs, t, e, result, n) -> node "def" (binding (p, cs, t, e, result, n))
  | DefnRec (p, cs, t, e, result, n) -> node "defrec" [ listed (fun b -> node "bind" (binding b)) [ (p, cs, t, e, result, n) ] ]
  | DefnMutRec bs -> node "defrec" [ listed (fun b -> node "bind" (binding b)) bs ]
  | MacroDef (n, rules) ->
      node "macro_rules" [ n; listed (fun (a, b) -> node "rule" [ listed tree a; listed tree b ]) rules ]
  | ClassDef (n, ps, supers, ms) ->
      let member = function TraitVal (n, t) -> node "val" [ n; ty t ] | TraitLet (n, e) -> node "let" [ n; expr e ] in
      node "trait" [ n; listed (fun (p, k) -> node p [ number k ]) ps; listed constraint_ supers; listed member ms ]
  | InstanceDef (n, t, supers, ms) ->
      node "impl" [ n; ty t; listed constraint_ supers; listed (fun (n, e) -> node n [ expr e ]) ms ]
  | TypeDef (n, ps, t) -> node "type" [ n; listed Fun.id ps; ty t ]
  | SumTypeDef (n, ps, cs) -> sum (n, ps, cs)
  | SumTypeDefRec (n, ps, cs) -> node "sumrec" [ listed sum [ (n, ps, cs) ] ]
  | SumTypeDefMutRec ss -> node "sumrec" [ listed sum ss ]
  | ModDef (n, ds) -> node "mod" [ n; listed defn_line ds ]
  | UseDef path -> node "use" [ String.concat "." path ]
  | ImportDef path -> node "import" [ quoted path ]

and defn_line d =
  let line = match Language.Loc.find d with Some l -> number l.line | None -> "?" in
  node line [ defn d ]

let trees (source : string) : string =
  Language.Loc.reset ();
  Language.Loc.enabled := true;
  Fun.protect ~finally:(fun () -> Language.Loc.enabled := false) @@ fun () ->
  match Language.Parser.parse_program_tokens (Lex.lex (List.of_seq (String.to_seq source))) with
  | exception (Lex.Lex_error (message, line) | Language.Parser.Parse_error (message, line)) ->
      Printf.sprintf "error, line %d: %s\n" line message
  | defns -> String.concat "" (List.map (fun d -> defn_line d ^ "\n") defns)

(* The core tree as [selfhost/core.forge] prints it. *)

module Core = struct
  open Language.Cexpr

  let rec ty = function
    | IntType -> "Int"
    | FloatType -> "Float"
    | BoolType -> "Bool"
    | StringType -> "String"
    | CharType -> "Char"
    | UnitType -> "Unit"
    | TypeVar v -> written v
    | TypeName n | CTypeApp (n, []) -> n
    | CTypeApp (n, ts) -> node n (List.map ty ts)
    | CListType t -> node "List" [ ty t ]
    | TCtorApp (v, ts) -> node (written v) (List.map ty ts)
    | FunctionType (a, b) -> node "->" [ ty a; ty b ]
    | VectorType ts -> node "tuple" (List.map ty ts)
    | RecordType fs -> node "record" (List.map (fun (n, t) -> node n [ ty t ]) fs)
    | FixedPoint _ -> "?"

  (* ["$written(a)"] *)
  and written v =
    if Language.Cexpr.is_internal_metavar_name v then "'_"
    else if String.starts_with ~prefix:"$written(" v then "'" ^ String.sub v 9 (String.length v - 10) else v

  let scheme = function Mono t -> ty t | _ -> "?"

  let rec pat p =
    match Language.Loc.where_pat p with
    | "" -> bare_pat p
    | w -> node ("@" ^ quoted w) [ bare_pat p ]

  and bare_pat = function
    | CIdPat n -> n
    | CWildcardPat -> "_"
    | CUnitPat -> "()"
    | CIntPat n -> number n
    | CCharPat c -> node "char" [ quoted (String.make 1 c) ]
    | CStringPat s -> quoted s
    | CBoolPat b -> node "bool" [ string_of_bool b ]
    | CNilPat -> "nil"
    | CConsPat (p, q) -> node "::" [ pat p; pat q ]
    | CVectorPat ps -> node "tuple" (List.map pat ps)
    | CRecordPat fs -> node "record" (List.map (fun (n, p) -> node n [ pat p ]) fs)
    | CVariantPat (n, p) -> node "constructor" [ n; maybe pat p ]

  let constraints cs = listed (fun (n, t) -> node n [ ty t ]) cs

  let rec expr = function
    | EInt n -> number n
    | EFloat f -> node "float" [ Lex.string_of_forge_float f ]
    | EBool b -> node "bool" [ string_of_bool b ]
    | EChar c -> node "char" [ quoted (String.make 1 c) ]
    | EString s -> quoted s
    | EUnit -> "()"
    | ENil -> "nil"
    | EId (n, _) -> n
    | EApp (f, x) -> node "apply" [ expr f; expr x ]
    | EBop (op, a, b) ->
        let at op w = op ^ "@" ^ quoted w in
        let rec name = function
          | CPlain op -> "plain " ^ name op
          | CCompare -> "compare"
          | CPlus -> "+" | CMinus -> "-" | CMul -> "*" | CDiv w -> at "/" w | CMod w -> at "%" w
          | CEQ -> "==" | CNE -> "!=" | CLT -> "<" | CGT -> ">" | CLE -> "<=" | CGE -> ">="
          | CAnd -> "&&" | COr -> "||" | CCons -> "::" | CConcat -> "^"
        in
        node (name op) [ expr a; expr b ]
    | EVector es -> node "tuple" (List.map expr es)
    | EListEnumeration (a, b) -> node "range" [ expr a; expr b ]
    | EListComprehension (e, gs) -> node "comprehension" [ expr e; arms gs ]
    | ERecordLit fs -> node "record" [ fields fs ]
    | ERecordUpdate (e, fs) -> node "update" [ expr e; fields fs ]
    | EFieldAccess (e, n) -> node "field" [ expr e; n ]
    | EFunction (p, t, e) -> node "fn" [ pat p; maybe scheme t; expr e ]
    | ETernary (a, b, c) -> node "if" [ expr a; expr b; expr c ]
    | ESwitch (e, l, w) -> node "case" [ quoted w; expr e; arms l ]
    | EBind (p, t, e, body, result) -> node "let" [ pat p; maybe scheme t; expr e; expr body; maybe scheme result ]
    | EBindRec (p, t, e, body, result) -> node "letrec" [ listed bind [ (p, t, e, result, 0) ]; expr body ]
    | EBindMutRec (bs, body) -> node "letrec" [ listed bind bs; expr body ]

  and bind (p, t, e, result, _) = node "bind" [ pat p; maybe scheme t; expr e; maybe scheme result ]
  and arms l = listed (fun (p, e) -> node "arm" [ pat p; expr e ]) l
  and fields fs = listed (fun (n, e) -> node n [ expr e ]) fs

  and defn d =
    let binding (p, cs, t, e, result, n) =
      [ pat p; constraints cs; maybe scheme t; expr e; maybe scheme result; number n ]
    in
    let sum (n, ps, cs) = node "sum" [ n; listed Fun.id ps; listed (fun (c, t) -> node c [ maybe scheme t ]) cs ] in
    match d with
    | CDefn (p, cs, t, e, r, n) -> node "def" (binding (p, cs, t, e, r, n))
    | CDefnRec (p, cs, t, e, r, n) -> node "defrec" [ node "bind" (binding (p, cs, t, e, r, n)) ]
    | CDefnMutRec bs -> node "defrec" (List.map (fun b -> node "bind" (binding b)) bs)
    | CClassDecl (n, ps, ms, ds) ->
        node "trait"
          [ n; String.concat "," ps; constraints (List.map (fun (m, t, _) -> (m, t)) ms);
            listed (fun (n, e) -> node n [ expr e ]) ds ]
    | CTypeAlias (n, ps, t) -> node "type" [ n; listed Fun.id ps; ty t ]
    | CSumType (n, ps, cs) -> sum (n, ps, cs)
    | CSumTypeRec (n, ps, cs) -> node "sumrec" [ sum (n, ps, cs) ]
    | CSumTypeRecMutRec ss -> node "sumrec" (List.map sum ss)

  (** What [f] says of the program in [file], or why it has none. *)
  let front_end (file : string) (f : Language.Compile_pipeline.front -> string) : string =
    Language.Condense.annot_counter := 0;
    match Language.Compile_pipeline.front_end file with
    | exception Language.Diag.Located (f, l, message) ->
        Printf.sprintf "error: %s:%d: %s\n" f l (Language.Diag.clean message)
    | exception Failure message -> Printf.sprintf "error: %s\n" (Language.Diag.clean message)
    | front -> f front

  (** Where [d] starts: the file and the line. *)
  let position (front : Language.Compile_pipeline.front) d : string * string =
    match Language.Loc.CDefnTbl.find_opt Language.Loc.c_defns d with
    | None -> ("?", "?")
    | Some l ->
        let f, line = Language.Compile_pipeline.source_line ~file:front.file ~prefix_lines:front.prefix_lines l in
        (f, Printf.sprintf "%s:%d" f line)

  (** The definitions of the program in [file], after those of the prelude. *)
  let program (file : string) : string =
    front_end file (fun front ->
        List.filter_map
          (fun d ->
            let f, place = position front d in
            if String.equal f Language.Loc.prelude_file then None else Some (node (quoted place) [ defn d ] ^ "\n"))
          front.condensed
        |> String.concat "")

  (** A scheme as [selfhost/types_of.forge] prints it, with its variables named
      in the order they appear. *)
  let scheme_text (s : c_type) : string =
    let names = Hashtbl.create 8 in
    let name v =
      match Hashtbl.find_opt names v with
      | Some n -> n
      | None ->
          let i = Hashtbl.length names in
          let n = String.make 1 (Char.chr (97 + (i mod 26))) ^ if i < 26 then "" else string_of_int (i / 26) in
          Hashtbl.add names v n;
          n
    in
    let rec ty = function
      | IntType -> "Int"
      | FloatType -> "Float"
      | BoolType -> "Bool"
      | StringType -> "String"
      | CharType -> "Char"
      | UnitType -> "Unit"
      | TypeVar v -> "'" ^ name v
      | TypeName n | CTypeApp (n, []) -> n
      | CTypeApp (n, ts) -> node n (all ts)
      | CListType t -> node "List" [ ty t ]
      | TCtorApp (v, ts) ->
          let v = "'" ^ name v in
          node v (all ts)
      | FunctionType (a, b) -> node "->" (all [ a; b ])
      | VectorType ts -> node "tuple" (all ts)
      | RecordType fs ->
          let fs = List.filter (fun (n, _) -> not (String.equal n row_field)) fs in
          let fs = List.sort (fun (a, _) (b, _) -> compare a b) fs in
          node "record" (List.rev (List.fold_left (fun acc (n, t) -> node n [ ty t ] :: acc) [] fs))
      | FixedPoint (_, t) -> ty t
    and all ts = List.rev (List.fold_left (fun acc t -> ty t :: acc) [] ts) in
    let rec parts needs = function
      | PolyType (_, s) -> parts needs s
      | Constrained (ps, s) -> parts (needs @ ps) s
      | Mono t -> (t, needs)
    in
    let t, needs = parts [] s in
    let body = ty t in
    let needs = List.fold_left (fun acc (c, t) -> node c [ ty t ] :: acc) [] needs in
    node "type" (body :: List.sort compare needs)

  (** The types of the definitions of the program in [file], with the warnings
      about them, up to the first error. *)
  let types (file : string) : string =
    front_end file (fun front ->
        let out = Buffer.create 256 in
        let line fmt = Printf.bprintf out (fmt ^^ "\n") in
        let rec go env types ctors = function
          | [] -> ()
          | d :: rest -> (
              let f, place = position front d in
              match
                Language.Exhaustiveness.generate_defn_checked ~warn:(line "warning: %s") env types ctors d
              with
              | Ok (names, new_types, new_ctors) ->
                  if not (String.equal f Language.Loc.prelude_file) then
                    List.map (fun (n, s) -> Printf.sprintf "%s %s %s" place n (scheme_text s)) names
                    |> List.sort compare |> List.iter (line "%s");
                  go (names @ env) (new_types @ types) (new_ctors @ ctors) rest
              | Error e ->
                  let said = Language.Compile_pipeline.defn_type_error front d e in
                  let said = List.hd (String.split_on_char '\n' said) in
                  let from = "type error" in
                  let rec find i = if String.sub said i (String.length from) = from then i else find (i + 1) in
                  let i = find 0 in
                  line "error: %s: %s" place (String.sub said i (String.length said - i)))
        in
        go (Language.Build_env.build_full_static_env ()) [] [] front.condensed;
        Buffer.contents out)
end

let root = repo ()
let selfhost file = Filename.concat (Filename.concat root "selfhost") file

(** Runs a part of the compiler on the files, all at once, and compares. *)
let compare_on ?(stage = tokens) ?of_file ?(same = String.equal) (prog : string) (args : string list) (files : string list) : unit =
  let output = match of_file with Some f -> f | None -> fun f -> stage (read_file f) in
  let r = run_process ~timeout:60.0 prog (args @ files) in
  let expected = String.concat "" (List.map (fun f -> "== " ^ f ^ "\n" ^ output f) files) in
  assert_equal ~printer:string_of_status (Exited 0) r.status;
  if not (String.equal expected r.out) then
    (* The first line that differs, with the file it is in *)
    let rec go file a b =
      match (a, b) with
      | x :: a, y :: b when same x y -> go (if String.starts_with ~prefix:"== " x then x else file) a b
      | [], [] -> ()
      | x :: _, y :: _ -> assert_failure (Printf.sprintf "%s\nOCaml: %s\nForge: %s" file x y)
      | _ -> assert_failure (file ^ ": one has more tokens")
    in
    go "" (String.split_on_char '\n' expected) (String.split_on_char '\n' r.out)

let build (main : string) : string Lazy.t = lazy (
  let exe = Filename.temp_file "forge-selfhost" ".exe" in
  let r = run_process ~timeout:60.0 (bin_exe "forge") [ "build"; selfhost main; "-o"; exe ] in
  assert_equal ~msg:(describe r) ~printer:string_of_status (Exited 0) r.status;
  at_exit (fun () -> try Sys.remove exe with Sys_error _ -> ());
  exe)

let lex_exe = build "lex.forge"
let parse_exe = build "parse.forge"
let simple_exe = build "simple.forge"
let types_exe = build "types_of.forge"
let compile_exe = build "compile.forge"
let prelude = Filename.concat root "prelude/prelude.forge"

let rec forge_files (dir : string) : string list =
  Sys.readdir dir |> Array.to_list |> List.sort compare
  |> List.concat_map (fun name ->
         let path = Filename.concat dir name in
         if name.[0] = '.' || name.[0] = '_' && Sys.is_directory path then []
         else if Sys.is_directory path then forge_files path
         else if Filename.check_suffix name ".forge" then [ path ]
         else [])

let sources =
  lazy
    (List.concat_map
       (fun d -> forge_files (Filename.concat root d))
       [ "selfhost"; "prelude"; "examples"; "projects"; "documentation/examples"; "test" ]
    |> List.filter (fun f -> not (String.equal (Filename.basename (Filename.dirname f)) "compiler_cases")))

(** The programs of [test/compiler_cases], whose files also have the expected
    output. *)
let cases =
  lazy
    (List.filter_map
       (fun f ->
         let text = read_file f and mark = "\nSource:\n" in
         let n = String.length mark in
         let rec find i =
           if i + n > String.length text then None
           else if String.sub text i n = mark then Some (String.sub text (i + n) (String.length text - i - n))
           else find (i + 1)
         in
         find 0)
       (forge_files (Filename.concat root "test/compiler_cases")))

let with_files (sources : string list) (f : string list -> unit) : unit =
  with_tmpdir (fun dir ->
      f
        (List.mapi
           (fun i s ->
             let file = Filename.concat dir (Printf.sprintf "t%d.forge" i) in
             write_file file s;
             file)
           sources))

(** Compiles the programs with the compiler written in Forge, and runs them:
    they must do what they do in the interpreter, or else when the compiler in
    OCaml has compiled them. *)
let compiled_on (files : string list) : unit =
  let run dir prog args = run_process ~timeout:60.0 ~cwd:dir prog args in
  let one file =
    let build prog args =
      with_tmpdir (fun dir ->
          let exe = Filename.concat dir "program" in
          let r = run_process ~timeout:60.0 prog (args exe) in
          match r.status with Exited 0 -> Ok (run dir exe []) | _ -> Error r)
    in
    let same a b = a.status = b.status && String.equal a.out b.out && String.equal a.err b.err in
    let native () = build (bin_exe "forge") (fun exe -> [ "build"; file; "-o"; exe ]) in
    let differ what got = assert_failure (Printf.sprintf "%s: %s\nForge: %s\n%s" file what (describe got) (read_file file)) in
    match build (Lazy.force compile_exe) (fun exe -> [ root; file; exe ]) with
    | Error r when contains r.err "no macros yet" -> ()
    | Error r -> (
        match native () with
        | Error _ when r.status = Exited 1 && String.starts_with ~prefix:"error: " r.err -> ()
        | Error _ -> differ "not a clean error" r
        | Ok _ -> differ "OCaml compiles it" r)
    | Ok r ->
        let interpreted = with_tmpdir (fun dir -> run dir (bin_exe "forge") [ "run"; file ]) in
        if not (same r interpreted) then
          match native () with
          | Ok o when same r o -> ()
          | Ok o -> differ ("OCaml: " ^ describe o) r
          | Error o -> differ ("OCaml refuses it: " ^ describe o) r
  in
  List.iter one files

(** The compiler compiled by itself makes the same text for itself. *)
let compiles_itself () : unit =
  with_tmpdir (fun dir ->
      let make prog name =
        let exe = Filename.concat dir name in
        let r = run_process ~timeout:120.0 prog [ root; selfhost "compile.forge"; exe ] in
        assert_equal ~msg:(describe r) ~printer:string_of_status (Exited 0) r.status;
        exe
      in
      let second = make (Lazy.force compile_exe) "second" in
      let third = make second "third" in
      assert_bool "the compilers made by itself differ" (String.equal (read_file (second ^ ".ll")) (read_file (third ^ ".ll"))))

(** Programs about what the back end decides. *)
let back_end_programs =
  [
    (* from the hunt for bugs; see both_backends_tests.ml *)
    {x|let _ = println (1 + if true then 2 else 3 + 4)
let _ = println ("a" ^ case 1 do | 1 -> "x" | _ -> "y" ^ "z")
let _ = println (1 :: if true then 2 :: [3] else [])
let _ = println (false || if true then true else false)
let _ = println (Some 3 >>= fn x -> Some (x + 1) >>= fn y -> Some (x * y))
let _ = println ([1, 2] |> fn l -> 0 :: l |> reverse)
let _ = println (2 * -if true then 2 else 3)
let _ = println (1 == if true then 1 else 2)
let _ = println ([x + if x > 1 then 10 else 0 | x <- [1, 2, 3], true && case x do | 3 -> false | _ -> true])
let f x = 1 - case x do | y -> y
let _ = println (f 3, 1 - 2 - if false then 0 else 1)
|x};
    {x|let r = ref 0
let p = {x: 1}
let _ = println (true && { r := 5; !r == 5 } || { r := 6; false })
let _ = println ("a" ^ { let s = "b"; s ^ s } ^ "c", 1 + { r := !r + 1; !r } * 2, p == {x: 1}, p == {p with x = 2})
let _ = println ([1, 2] |> { r := 0; map (fn x -> x + 1) })
let _ = println (1 + -{ 2 })
let _ = println (0 :: { r := 9; [!r] })
|x};
    {x|trait T<a> where
  val name : a -> String
  val twice : a -> a
  val start : Unit -> a
  val (<+>) : a -> a -> a
end
let id_ x = x
impl T for Int where
  name _ = "int"
  twice n =
    let m = n in
    id_ m
      + id_ m
  start () = 5
  (<+>) a b =
    let rec go a =
      if a == 0 then b
      else 1 + go (a - 1) in
    go
      a
end
impl T for String where
  name _ =
    id_
    "string"
  twice s =
    s ^ s
  start () =
    "s"
  (<+>) a b = a ^ b
end
let _ = { println (name 1, twice 4, 1 + start (), 3 <+> 4); println (name "", twice "ab", start () ^ "", "x" <+> "y") }
|x};
    {x|type rec Schema = | Any_ | Shape of List<{name : String, schema : Schema}> | Pair of ({a : Int}, Option<{b : Bool}>) deriving Show
type S = | R of {w : Float, h : Float} | O of Option<{x : Int}> deriving Show
type N = {inner : {deep : Int, l : List<{q : Char}>}} deriving Show
type G<a> = | G of {v : a} deriving Show
type rec X = | X of {y : Option<Y>} and Y = | Y of List<{x : X}> deriving Show
let _ = {
  println (Shape [{name: "a", schema: Any_}, {name: "b", schema: Pair ({a: 1}, Some {b: true})}]);
  println [R {w: 1.0, h: 2.5}, O (Some {x: 3}), O None];
  let (n : N) = {inner: {deep: 3, l: [{q: 'c'}]}};
  println n;
  println (G {v: Some 3});
  println (X {y: Some (Y [{x: X {y: None}}])})
}
|x};
    {x|type Problem =
  | Not_a_number of String
  | Negative of Int
deriving Show, Eq, Ord

let number s = Result.from_option (Not_a_number s) (str_to_int s)
let positive n = if n < 0 then Err (Negative n) else Ok n
let read s = number s >>= positive

let add a b = read a >>= fn x -> read b >>= fn y -> Ok (x + y)

let () = println [read "12", read "x y", read "-3"]
let () = println (add "1" "2", add "1" "b", add "a" "-1")
let () = println (Result.all (map read ["1", "2", "3"]), Result.all (map read ["1", "-2", "z"]))
let () = println (fmap (fn n -> n * 2) (read "21"), Result.map (fn n -> n * 2) (read "q"))
let () = println (Result.map_error show (read "-1"), Result.with_default 0 (read "-1"), Result.with_default 0 (read "7"))
let () = println (Result.to_option (read "5"), Result.to_option (read "-5"))
let () = println [read "1" == Ok 1, read "x" == Err (Not_a_number "x"), read "x" == Ok 1, read "1" < read "2", read "9" < read "x", read "-1" < read "x"]
let ok : Result<String, Int> = Ok 1
let () = println (compare ok (Err "e"), compare (Err "e") ok, (==) ok ok, ap (Ok (fn x -> x + 1)) ok)
let (e : Result<String, Int>) = Err "a file is missing"
let () = println (e, Some e, [Ok (Some 1), Err "no"])
let rec sum_to n (acc : Result<String, Int>) = if n == 0 then acc else sum_to (n - 1) (acc >>= fn a -> Ok (a + n))
let () = println (sum_to 100000 (Ok 0))
let () = println (Result.all (map (fn n -> if n > 0 then Ok n else Err "zero") (replicate 100000 1)) == Ok (replicate 100000 1))
type K = | K of Int
impl Eq for K where (==) (K a) (K b) = a % 10 == b % 10 end
let r1 : Result<String, K> = Ok (K 3)
let () = println (r1 == Ok (K 13), r1 == Ok (K 4))
|x};
    {x|type Tree =
  | Leaf of Result<String, Int>
  | Two of (Result<String, Tree>, Option<Tree>)
deriving Show, Eq, Ord
let a = Two (Ok (Leaf (Ok 1)), None)
let () = println (a, a == a, a < Leaf (Err "x"))
let rec eval l = case l do | [] -> Err "empty" | [x] -> Ok x | x :: rest -> eval rest >>= fn y -> if y == 0 then Err ("division of " ^ show x ^ " by zero") else Ok (x / y)
let () = for_each (fn l -> println (eval l)) [[], [8], [8, 2], [8, 0]]
let load path = Result.from_option ("cannot read " ^ path) (read_file path)
let () = println (load "/nope/x")
let () = println (case load "/nope/x" >>= fn t -> Ok (str_length t) do | Ok n -> "read " ^ show n | Err e -> "problem: " ^ e)
let () = println (Set.from_list [Ok 1, Err "a", Ok 1, Err "b"])
let () = println (Map.from_list [(Ok 1, "one"), (Err 'c', "c")])
|x};
    {x|type Result<a, e> = | Ok of a | Err of e deriving Show, Eq, Ord
let f x : Result<Int, String> = if x > 0 then Ok x else Err "neg"
impl Functor for Result<Int> where
  fmap g r = case r do | Ok x -> Ok x | Err e -> Err (g e)
end
let () = println (f 1, f 0, f 1 == Ok 1, f 1 < f 0)
let () = println (fmap str_length (f 0))
let () = println (with_default 1 None)
|x};
    {x|type Result<e, a> = | Ok of a | Err of e

impl Functor for Result<e> where
  fmap f r = case r do | Ok v -> Ok (f v) | Err e -> Err e
end

let () = case fmap (fn x -> x + 1) (Ok 4) do | Ok v -> println ("Ok " ^ show v) | Err e -> println e
impl Applicative for Result<e> where
  pure x = Ok x
  ap f r = case f do | Ok g -> fmap g r | Err e -> Err e
end
impl Monad for Result<e> where
  bind r f = case r do | Ok x -> f x | Err e -> Err e
end
impl Show for Result<e, a> requires Show<e>, Show<a> where
  show r = case r do | Ok x -> "good " ^ show x | Err e -> "bad " ^ show e
end
impl Eq for Result<e, a> requires Eq<e>, Eq<a> where
  (==) a b = case (a, b) do | (Ok x, Ok y) -> x == y | (Err _, Err _) -> true | _ -> false
end
let all l = reduce_right (fn r -> fn acc -> r >>= fn x -> acc >>= fn xs -> Ok (x :: xs)) l (Ok [])
let () = println (all [Ok 1, Ok 2], all [Ok 1, Err "a", Err "b"])
let () = println (Err "a" == all [Err "b", Ok 1], [Ok 1] == [Ok 2])
|x};
    {x|mod R where
  type Result<e, a> = | Ok of a | Err of e deriving Show
  impl Functor for Result<e> where
    fmap f r = case r do | Ok v -> Ok (f v) | Err e -> Err e
  end
  let good x = Ok x
end
let () = println (fmap (fn x -> x + 1) (R.Ok 1))
let () = println (Ok 3, Result.map (fn x -> x + 1) (Ok 1))
|x};
    {x|type I = {own : Bool}
let g o =
  case o do
  | Some ((i : I), _) when i.own -> "first"
  | Some (_, (n : Int)) when n > 5 -> "second"
  | Some _ -> "third"
  | None -> "none"
let () = println (g (Some ({own: true}, 1)), g (Some ({own: false}, 9)), g (Some ({own: false}, 1)), g None)
|x};
    {x|type K = | K of Int
impl Eq for K where (==) (K a) (K b) = 1 / (a - b) == 0 end
let () = println ([K 1] == [K 3], [K 1] == [K 1])
|x};
    {x|let empty = []
type H = | H of List<Int>
impl Eq for H where (==) (H a) (H b) = a == empty || b == empty end
let eqs = {a: fn x -> fn y -> x == y}
let () = println (H [1] == H [], H [1] == H [1], eqs.a (H [1]) (H []))
type F = | F of (Int -> Int)
impl Eq for F where (==) (F f) (F g) = f 1 == g 1 end
let () = println (F (fn x -> x) == F (fn x -> x * 1), {r: ref (F (fn x -> x))} == {r: ref (F (fn x -> x))})
let () = println (F (fn x -> x) < F (fn x -> x))
|x};
    {x|type Card = {rank : Int, suit : String} deriving Show
impl Eq for Card where (==) a b = a == b end
impl Ord for Card where
  compare a b = compare a.rank b.rank
  (<) a b = case compare a.rank b.rank do | LT -> true | _ -> false
end
let _ = println (compare {rank: 1, suit: "a"} {rank: 2, suit: "b"})
|x};
    {x|trait N<a> where
  val zero : a
  val add : a -> a -> a
  val neg : a -> a
end
impl N for Int where zero = 0, add x y = x + y, neg x = 0 - x end
type C = {re : Int, im : Int} deriving Show
impl N for C where
  zero = {re: zero, im: zero}
  add x y = {re: add x.re y.re, im: add x.im y.im}
  neg x = {re: neg (add x.re zero), im: neg x.im}
end
let _ = println (neg (add {re: 1, im: 2} zero))
|x};
    {x|trait B<a> where
  val lo : a
  val hi : a
  val span : a -> Int
end
impl B for Int where hi = lo + 10, lo = 5, span x = hi - lo end
type P<a> = | P of (a, a) deriving Show
impl B for P<a> requires B<a> where
  hi = P (hi, hi)
  lo = P (lo, lo)
  span (P (a, b)) = { let (P (c, d)) = lo; let l = [a, c, lo, hi]; span a + span b + list_length l }
end
let (x : P<Int>) = hi
let _ = println (x, span x)
|x};
    {x|trait Num<a> where
  val zero : a
  val one : a
  val add : a -> a -> a
  val mul : a -> a -> a
  val neg : a -> a
  let neg x = x
end

impl Num for Int where zero = 0, one = 1, add x y = x + y, mul x y = x * y, neg x = 0 - x end
impl Num for Float where zero = 0.0, one = 1.0, add x y = x +. y, mul x y = x *. y, neg x = 0.0 -. x end
impl Num for Bool where zero = false, one = true, add x y = x != y, mul x y = x && y end

type Complex = {re : Float, im : Float} deriving Show
impl Num for Complex where
  zero = {re: 0.0, im: 0.0}
  one = {re: 1.0, im: 0.0}
  add x y = {re: x.re +. y.re, im: x.im +. y.im}
  mul x y = {re: x.re *. y.re -. x.im *. y.im, im: x.re *. y.im +. x.im *. y.re}
  neg x = {re: 0.0 -. x.re, im: 0.0 -. x.im}
end

type Matrix<a> = | Matrix of List<List<a>> deriving Show

let rec transpose rows = case rows do
  | [] | [] :: _ -> []
  | _ -> map list_head rows :: transpose (map list_tail rows)

let dot xs ys = reduce_left add zero (zip_with mul xs ys)
let mat_mul (Matrix a) (Matrix b) = let columns = transpose b in Matrix (map (fn row -> map (dot row) columns) a)
let identity_ n = Matrix [[if i == j then one else zero | j <- [1 ... n]] | i <- [1 ... n]]
let rec power n m = case m do
  | Matrix rows ->
    if n == 0 then identity_ (list_length rows)
    else let half = power (n / 2) m in
      let square = mat_mul half half in
      if n % 2 == 1 then mat_mul square m else square

// a polynomial is a Num when its coefficients are
type Poly<a> = | Poly of List<a> deriving Show
let rec add_lists xs ys = case (xs, ys) do
  | ([], l) | (l, []) -> l
  | (x :: xs, y :: ys) -> add x y :: add_lists xs ys
impl Num for Poly<a> requires Num<a> where
  zero = Poly []
  one = Poly [one]
  add (Poly xs) (Poly ys) = Poly (add_lists xs ys)
  mul (Poly xs) (Poly ys) =
    let rec go xs = case xs do
      | [] -> []
      | x :: rest -> add_lists (map (mul x) ys) (zero :: go rest) in
    Poly (go xs)
  neg (Poly xs) = Poly (map neg xs)
end

let at (Poly cs) x = reduce_right (fn c -> fn acc -> add c (mul x acc)) cs zero

// ---------------------------------------------- monoids and a writer monad
let p = Poly [1, 1]
let _ = { println (add p p, mul p p, at p 2); println (neg p, add p zero, mul one p) }
|x};
    {x|type rec Tree<a> = | Leaf | Node of (Tree<a>, a, Tree<a>)
impl Foldable for Tree where
  fold_left f z t = case t do | Leaf -> z | Node (l, x, r) -> fold_left f (f (fold_left f z l) x) r
  fold_right f z t = z
end
let mconcat xs = fold_left (++) empty xs
let _ = println (mconcat (Node (Leaf, "a", Leaf)))
|x};
    {x|type rec T<a> = | L | N of (T<a>, a, T<a>) deriving Show
impl Eq for T<a> requires Eq<a> where
  (==) x y = case (x, y) do | (L, L) -> true | (N (a, b, c), N (d, e, f)) -> (==) b e && (==) a d && (==) c f | _ -> false
end
impl Ord for T<a> requires Ord<a> where
  compare x y = case (x, y) do
    | (L, L) -> EQ | (L, _) -> LT | (_, L) -> GT
    | (N (a, b, c), N (d, e, f)) -> if (==) b e then (case compare a d do | EQ -> compare c f | r -> r) else compare b e
end
let _ = println (compare (N (L, 1, L)) (N (L, 1, N (L, 2, L))), sort [N (L, "b", L), L, N (L, "a", L)])
type rec Free<f, a> = | Pure of a | Wrap of a
let _ = println ((>=) (N (L, [1], L)) (N (L, [0], L)), (!=) (N (L, 'a', L)) L)
|x};
    {x|type Color = | Red | Green | Blue deriving Show, Ord, Eq
type P = {x : Int, name : String} deriving Eq, Ord, Show
type rec T<a> = | L | N of (T<a>, a, T<a>) deriving Show, Eq, Ord
type rec A = | A of List<B> | Z and B = | B of (Int, A) deriving Show, Eq, Ord
type U<a, b> = | U of {l : a, r : b} deriving Show, Eq, Ord
let _ = {
  println (sort [Blue, Red, Green], maximum [Red, Blue], Set.from_list [Blue, Red, Blue]);
  println (Map.from_list [(Green, 1), (Red, 2), (Green, 3)]);
  println (sort [{x: 2, name: "a"}, {x: 1, name: "b"}, {x: 1, name: "a"}]);
  println (sort [N (L, 2, L), L, N (L, 1, L)], compare (N (L, "a", L)) (N (L, "a", L)));
  println (sort [A [B (2, Z)], Z, A [B (1, A [])], A []]);
  println (Set.from_list [U {l: 1, r: "b"}, U {l: 1, r: "a"}], (==) (U {l: 1, r: 'a'}) (U {l: 1, r: 'a'}));
  println (compare (Some Red) (Some Blue), compare [Red] [Red, Red], compare (Red, 1) (Red, 0))
}
|x};
    {x|type A = | A of List<B> | N and B = {name : String, a : A} deriving Show, Eq, Ord
type Tree<a> = | Tree of (a, Forest<a>) and Forest<a> = | Forest of List<Tree<a>> deriving Show
mod M where
  type X = | X of Y | E and Y = | Y of X deriving Show
end
let _ = {
  println (A [{name: "x", a: N}], A [] < N);
  println (Tree (1, Forest [Tree (2, Forest [])]));
  println (M.X (M.Y M.E))
}
|x};
    {x|type V = | Int of Int | String of String | Bool of Bool | Float of Float | Char of Char | Unit | List of List<V> | Option of Option<V> deriving Show, Eq, Ord
mod M where
  type W = | Int of (Int, Int) | Unit deriving Show
  let f w = case w do | Int (a, _) -> a | Unit -> 0
end
let f v = case v do | Int n when n > 3 -> "big" | Int (1 | 2) -> "small" | String s -> s | Bool true -> "yes" | Unit -> "unit" | _ -> "?"
let _ = {
  println (map f [Int 5, Int 1, String "s", Bool true, Unit, Char 'c', List [Int 1]]);
  println (List [Int 5, String "s", Bool false, Float 1.5, Char 'c', Unit, Option (Some (Int 2))]);
  println (map (fn n -> Int n) [1, 2], map Int [3], sort [String "a", Int 3, Unit, Int 2]);
  println (M.f (M.Int (4, 5)), M.Unit, case M.Int (1, 2) do | M.Int (_, b) -> b | M.Unit -> 0)
}
|x};
    (* sets, maps, random numbers, the system and where an index is wrong *)
    {|let s = Set.from_list [3, 1, 2, 3, 1]
let t = Set.from_list [2, 3, 5]
let () = println (s, Set.size s, Set.has 2 s, Set.has 7 s, Set.to_list (Set.remove 2 s))
let () = println (Set.union s t, Set.intersection s t, Set.difference s t, Set.is_subset (Set.from_list [1]) s, Set.is_subset t s)
let () = println (s == Set.from_list [1, 2, 3], s == t, s < t, Set.empty == Set.remove 1 (Set.from_list [1]), Set.fold (+) 0 t)
let a = Map.from_list [(1, "a"), (2, "b"), (3, "c"), (4, "d")]
let b = Map.from_list [(4, "d"), (3, "c"), (2, "b"), (1, "a")]
let () = println (a == b, a < b, b < a, a == Map.insert 1 "z" b)
let () = println (a < Map.insert 1 "z" b, a != b)
let () = println ([a] == [b], (1, Some a) == (1, Some b), contains a [b], compare a b)
let () = println (Map.from_list [((1, true), 1.5)] == Map.from_list [((1, true), 1.5)], Map.empty < a, Set.from_list [Set.from_list ["q", "p"], Set.empty])
let xs = Array.from_list [3, 1, 2]
let () = { Array.sort xs; println xs; Array.sort_by (fn a -> fn b -> compare b a) xs; println xs }
let ps = Array.from_list [(2, "a"), (1, "b"), (2, "c"), (1, "d")]
let () = { Array.sort_by (fn (a, _) -> fn (b, _) -> compare a b) ps; println ps }
let () = Random.seed 42
let () = println (map (fn _ -> Random.int 100) [1 ... 10], Random.float (), Random.shuffle [1 ... 10], Random.choice ["a", "b", "c"], Random.choice (filter (fn x -> x > 1) [1]))
let () = { Random.seed (0 - 5); println (Random.int 4000000000000000000, Random.int 1, Random.shuffle ["x"]) }
|};
    {|let xs = Array.from_list [3, 2, 1]
let t0 = now ()
let () = println (t0 > 1700000000.0, now () >= t0)
let g = Array.get
let put = Array.set
let () = { let u = Array.make 2 "s"; put u 0 "t"; put xs 1 9; println (g xs 1, g u 0, map (Array.get xs) [0, 1]) }
|};
    {|let xs = Array.make 2 0

let f i =
  let a = 1 in
  a +
    Array.get xs i
let () = println (f 1)
let () = println (f 7)
|};
    {|let xs = Array.make 2 0
let () = {
  println 1;
  Array.set xs
    9 5
}
|};
    {|mod Array where
  let get a b = a + b
end
let () = println (Array.get 1 2)
|};
    {|use Array
let xs = Array.make 2 0
let () = println (get xs 5)
|};
    {|let () = println "x"
let () = println (Random.int 0)
|};
    (* arrays *)
    {|let a = Array.make 5 0
let () = { Array.set a 1 10; Array.set a 4 7; println a; println (Array.length a, Array.get a 1) }
let b = Array.from_list ["x", "yy", ""]
let () = println (Array.map str_length b, Array.fold (fn acc -> fn s -> acc ^ s) ">" b, Array.to_list b)
let t = Array.init 5 (fn i -> (i, i % 2 == 0, int_to_float i, "s" ^ show i))
let () = { Array.set t 2 (9, false, 1.5, "new"); println t }
let c = Array.from_list [(1, true), (2, false), (3, true)]
let () = { Array.set c 1 (5, true); println c }
let bs = Array.make 6 false
let () = { Array.set bs 3 true; println bs; println (Array.get bs 2, Array.get bs 3, Array.get bs 4) }
let us = Array.make 3 ()
let () = { Array.set us 1 (); println us; println (Array.length us) }
let fs = Array.from_list [fn x -> x + 1, fn x -> x * 2]
let () = println ((Array.get fs 0) 10, (Array.get fs 1) 10)
let grid = Array.init 3 (fn _ -> Array.make 2 0)
let () = { Array.set (Array.get grid 1) 1 5; println grid }
let e = Array.empty
let () = println (Array.length e, Array.length (Array.from_list [1.5]), [Array.empty, Array.make 1 "q"], Some (Array.make 1 (Some 2)))
let d = Array.copy a
let () = { Array.set d 0 1; println (a == d, a < d, a == Array.copy a, Array.from_list [1, 2] < Array.from_list [1, 2, 3], Array.from_list [2] > Array.from_list [1, 2, 3]) }
type Box = | Box of Array<Int> | Two of (Array<String>, Int) deriving Show
let () = println [Box (Array.make 2 1), Two (Array.empty, 3), Two (Array.make 1 "a", 3)]
type R = { xs : Array<Int>, n : Int }
let r = { xs: Array.make 2 0, n: 1 }
let () = { Array.set r.xs 0 4; println (r.xs); Array.for_each println (Array.from_list [1, 2]) }
let make2 x = Array.make 2 x
let g = Array.get (make2 'z')
let () = println (g 0, map (Array.get a) [0, 1, 4], sort [Array.make 1 2, Array.empty, Array.make 1 1], Array.init 0 (fn i -> i))
let () = println (Array.make 2 1.5 == Array.make 2 1.5, contains (Array.make 1 1) [Array.make 1 1])
|};
    {|let (r : Array<Option<Int>>) = Array.make 2 None
let () = { Array.set r 0 (Some 3); println (r, Array.get r 0); println (Array.map (fn o -> with_default 0 o) r) }
let lengths xs = map (fn x -> Array.length (Array.make 2 x)) xs
let () = println (lengths [1], lengths ["s"], Array.from_list ["a"] == Array.from_list ["b"])
let f xs = case xs do | Array__ -> "empty"
let () = println (f Array.empty)
let () = println (f (Array.make 1 1))
|};
    {|type Array<a> = | Arr of a | Many of [a] deriving Show
let () = println (Arr 1, Many [2] == Many [2], Arr 1 < Arr 2)
|};
    {|let () = println (Array.get (Array.make 3 (1, true)) 3)
|};
    {|let () = println (Array.make (0 - 2) 1)
|};
    (* which impl is used *)
    "trait T<a> where val m : a -> String end\nimpl T for [a] where m x = \"any\" end\nlet f x = m [x]\nlet g [T [a]] (x : a) = m [x]\nlet h x = m x\n\
     impl T for [Int] where m x = \"ints\" end\nlet () = println (f 1 ^ g 1 ^ h [1] ^ m [\"s\"])";
    "trait D<a> where val def : a end\nimpl D for Int where def = { print \"[int]\"; 3 } end\nimpl D for [a] requires D<a> where def = { print \"[list]\"; [def] } end\n\
     let () = println \"start\"\nlet (x : [Int]) = def\nlet (y : [Int]) = def\nlet () = println (x ++ y)";
    "let () = println (show [])\nlet () = println ([] == [])\nlet f () = show []\nlet () = println (f ())";
    (* values used at several types *)
    "let g = { print \"hi \"; fn x -> x }\nlet () = println \"one\"\nlet () = println (g 1)";
    "let g = { print \"hi \"; fn x -> x }\nlet () = println (g 1)\nlet () = println (g \"a\")";
    "let (a, b) = ([], None)\nlet () = println (1 :: a, \"s\" :: a, b == Some 2)\nlet () = let (f, n) = (fn x -> [x], 2) in println (f 1, f \"a\", n)";
    "let comp f g = fn x -> f (g x)\nlet i = comp (fn x -> x) (fn x -> x)\nlet () = println (i 1, i \"a\")\nlet f u = let (h, (k, m)) = (i, (comp i i, 2)) in (h 1, k \"a\", k 2, m)\nlet () = println (f ())";
    "let c = ref 0\nlet pairs = map (fn x -> (x, !c))\nlet () = println (pairs [1], pairs [\"s\"])";
    "let h (_ : Int) = 1\nlet () = println (h 3)"; "let Some z = None\nlet () = println 1"; "let pair = (fn x -> x, fn x -> (x, x))\nlet () = let (f, g) = pair in println (f 1, f \"a\", g 1.5)";
    "let () = let twice f x = f (f x) in let rec go n x = if n == 0 then x else go (n - 1) (twice (fn y -> y) x) in println (go 3 1, go 2 \"a\")";
    (* what functions use from around them *)
    "let make a b =\n let rec even n = if n == 0 then a else odd (n - 1) and odd n = if n == 0 then b else even (n - 1) in\n (even, fn n -> odd (n + 1))\n\
     let () = let (e, o) = make \"even\" \"odd\" in println (e 4, e 5, o 4, map e [1, 2])";
    "let f a b c = a + b * c\nlet () = { let g = f 1; let h = g 2; println (h 3, (g 4) 5, map (f 1 2) [1, 2], zip_with (f 1) [1] [2]) }";
    "let () = { let t s x = { print s; x }; println ((t \"f\" (fn x -> fn y -> x + y)) (t \"1\" 1) (t \"2\" 2)) }";
    "let rec count n = if n == 0 then \"done\" else count (n - 1)\nlet rec a n = if n == 0 then \"done\" else b (n - 1) and b n = a n\nlet () = println (count 1000000, a 1000000)";
    "let f (Some x) y = x + y\nlet g = f None\nlet () = println \"before\"\nlet () = println (g 1)";
    "let () = println (map Some [1], map (int_to_str) [1], zip_with (+) [1] [2], (reduce_left (^) \"\") [\"a\", \"b\"], (Some |> fn f -> f 1))";
    (* comparisons *)
    "let n = 0.0 /. 0.0\nlet p x = println (show x)\nlet () = { p (n == n); p (n < 1.0); p (n > 1.0); p (n != n); p ([n] == [n]); p ((n, 1) < (1.0, 1)); p (n <= n); p ((n, 1) == (n, 1)); p (0.0 == -0.0); p (compare n 1.0) }";
    "type rec T = | Leaf | Node of (T, Int, T)\nlet () = println (Node (Leaf, 1, Leaf) < Node (Leaf, 2, Leaf), Leaf < Node (Leaf, 0, Leaf), [[1], [2]] > [[1], [1, 5]], {b: 1, a: \"x\"} < {a: \"y\", b: 0}, true > false, () == (), 'a' < 'b')";
    "let () = println ((fn x -> x) == (fn x -> x))"; "let () = println (Some (fn x -> x) == None)";
    (* types and constructors with the same names *)
    "type A = | Named of (String, Int) | Other\nlet f x = case x do | Named (n, _) -> n | Other -> \"other\"\nlet a = Named (\"a\", 1)\ntype B = | Zero | Other | Named of String\n\
     let g x = case x do | Named n -> n | Zero -> \"zero\" | Other -> \"OTHER\"\nlet () = println (f a ^ g (Named \"b\") ^ g Other)";
    "type Option<a> = | Some of a | None\nlet () = println (Some 3, find (fn x -> x > 1) [1, 2], Some 1 < None)";
    (* numbers and texts *)
    "let () = println [0.1, 1.5, 1e300, 1e-300, 5e-324, 2.2250738585072014e-308, 1e999, -0.0, 123456789.123, 4503599627370497.5]";
    "let () = { println (7 / -2, -7 % 3, 4611686018427387903 + 1); println (\"a\\0b\\t\\\"\\\\ \xc3\xa9\" ^ \"%\"); println (str_length \"a\\0b\"); println (1 / 0) }";
    "let f x = case x do | \"a\" -> 1 | \"\" -> 2 | _ -> 3\nlet g x = case x do | (1, _) | (_, 1) -> \"one\" | (a, b) when a == b -> \"same\" | _ -> \"no\"\nlet () = println (map f [\"a\", \"\", \"b\"], map g [(1, 2), (2, 1), (3, 3), (3, 4)])";
    "let () = println ([(x, y) | x <- [1 ... 3], y <- [x ... 3], true <- [x != y]], [3 ... 1], [x | Some x <- [Some 1, None, Some 2]])";
    "let r = {a: 1, b: \"x\", c: {d: 2.5}}\nlet f r = {r with a = r.a + 1}\nlet () = println (f r, r.c.d, (f {a: 1, z: 0}).z)";
    "let r = ref 0\nlet u = ref ()\nlet () = { r := !r + 1; u := (); for_each (fn x -> r := !r + x) [1, 2, 3]; println (!r, !u) }";
  ]

let odd =
  [
    ""; " \t\r\n"; "x"; "_"; "_x __y x' a1_B2"; "()"; "( )"; "true truex Int Integer";
    (* numbers *)
    "0 007 1.5 1. 1.e5 1e5 1E+5 1e-5 1.5e10 1e 1e+ 1ex 2..3 2...3 [1...5] [1.5...2]"; "1.2.3"; "1.x"; "x.1"; "1e999";
    "4611686018427387903"; "4611686018427387904"; "99999999999999999999"; "0.1 100.0 1e22 1e-7 123456789.125";
    (* operators *)
    "a+b a+.b a+..b a*.b a/.b a-.b a^.b"; "->-><-=>===!==<=>=<>>=>>>>>= >>>= >> >"; "Pair<Pair<Int>>= x"; "a>>,b>>;c>>:d>>&e";
    "|>|||&&&&|> || |"; "&"; "a & b"; "+++ --- *** ^^^ %%% <|> <*> |&| =<<"; "~- ~"; "~-1"; ":::=:= : ::"; ", ; $x $(";
    "!x !!x !=x f!(x) f !(x) f!x (!) !! !> !, x!=y x!!y macro_rules! m macro_rules !m 1!x)!x"; "!"; "x!"; "!:"; "f!=";
    "...  .. . x.y.z"; "+,-;*:";
    (* comments *)
    "a // b\nc"; "a //"; "a ///b"; "a //+ b"; "a /* b\n\n */ c"; "/* /* */ */"; "/*"; "\n\n/* \n"; "/**/x"; "/*/"; "a /+ b /";
    (* strings and characters *)
    {|"" "a" "a\nb\t\r\0\\\"\'" 'a' '\n' '\'' '"' ''' '\\'|}; "\"a\nb\" c"; "\"abc"; "\n\"a\n\nbc"; {|"a\qb"|}; "\"\n\n\\q\"";
    "\"\\"; {|'\q'|}; {|'\n|}; "'"; "'ab'"; "''"; "'\n' x"; "\"\xc3\xa9\xff\""; "'\xff'"; "\xc3\xa9"; "a\x01"; "@"; "#"; "`x`"; "?"; "a\\b";
    "x = \"a\\\n\"";
    (* impls *)
    "impl A for B where\n f x = x\n g (x, y) = y\n (++) a b = a\n h = 1, k = 2\nend\nlet a = b\nc = d";
    "impl A for B where\n f x =\n let y = 2 in\n y\n g x = { a: 1,\n b = 2 }\n h [x] = (\n a = b)\nend";
    "impl A for B where f x = case x do | A -> 1\n | B -> x == y\n g _ 1 'a' \"s\" 1.5 true = 2 end"; "impl"; "impl A where"; "impl A where )\n f = 1";
    "impl A where let x\n = 2\n y = 3 and\n z = 4\n w = 5 end"; "impl A where\n f = !x\n g = 1 end";
    (* deriving *)
    "type T = | A | B of Int | C of (Int, T) deriving Show\nlet x = 1"; "type T<a, b> = | A of a | B of (a, b) | C of List<b> | D of T<a, b> deriving Show";
    "type R = {a: Int, b : (Int -> Int), c: [R]} deriving Show"; "type R<a> = {a: Int} deriving Show"; "type T = Int deriving Show";
    "type rec A = | A of B | N of [B] | O of Option<(A, Int)> | R of {x: A, y: Int} and B = | B of A | E of (A, [A]) deriving Show";
    "type rec A<a> = | A of Map<Int, A<a>> and B = | B deriving Show"; "\n type A = {x: [Int], y: M.T<Int>, z: ()} deriving Show"; "type A = {x: M.N.T} deriving Show";
    "type T = | X deriving Eq"; "type T = | X deriving Show, Eq"; "type T = | X deriving"; "deriving"; "let deriving = 1"; "type T deriving Show"; "type T = | X of deriving Show";
    "type T = | X of (Int) | Y of ((Int, Int), Bool) | Z of [[Int]] | S of String deriving Show type U = | U deriving Show"; "type"; "type rec"; "type T = |"; "type T<a = | X deriving Show";
    "type rec A = | A and B = Int deriving Show"; "type T = | F of (Int -> Bool) deriving Show"; "type T = | F of Int -> Bool deriving Show"; "type rec A = {f: B -> A} and B = | B deriving Show";
  ]

(** Pieces put together at random, more often close to a program than not. *)
let random_text (state : Random.State.t) : string =
  let pieces =
    [| "x"; "f1"; "_"; "T"; "let"; "in"; "rec"; "and"; "type"; "impl"; "where"; "end"; "for"; "of"; "deriving"; "Show"; "deriving Show"; "List"; "Option"; "Int"; "true"; "macro_rules";
       "0"; "12"; "1.5"; "."; "e"; "e5"; "1e"; "\n"; "\n"; "\n"; " "; " "; " "; " "; "\t"; "("; ")"; "["; "]"; "{"; "}"; "<"; ">"; "="; "="; "!"; "+"; "-"; "*"; "/"; "%"; "^"; "|"; "&"; "~"; ":"; ";"; ","; "$";
       "\""; "\\"; "'"; "n"; "//"; "/*"; "*/"; "'a'"; "\"s\""; "->"; "type T = | A of "; "impl S for T where\n f x = x\n"; "\xe9"; "@" |]
  in
  String.concat ""
    (List.init (1 + Random.State.int state 40) (fun _ -> pieces.(Random.State.int state (Array.length pieces))))

(** Programs for the parser: every form, in good and bad shape. *)
let odd_programs =
  [
    ""; "let"; "let x"; "let x ="; "let x = 1 2"; "1"; "x"; "let x = 1 y"; ")"; "let x = 1 )"; "let x = 1\ncase"; "let f x =\n g x\n let y = 1 in y";
    "let () = print 1\n if a then b else c"; "let x = { a\n if b then c else d }"; "let x = {1; 2;}\nlet y = {}\nlet z = f {}\nlet w = f {a}"; "let x = {a: 1, b: 2,}.a.b";
    "let x = {r with a = 1}\nlet y = {{r with a = 1} with b = 2, }"; "let x = {f r with a = 1}.a + 1"; "let x = {a} + 1"; "let x = {r with}"; "let x = {r with a: 1}"; "let x = {a: 1; b}"; "let x = {y : Int = 1}";
    "let x = (1)\nlet y = (1,)\nlet z = (1, 2)\nlet w = ( )\nlet v = (1, (2, (3, 4)))\nlet u = (,)"; "let x = [1]\nlet y = [1,]\nlet z = []\nlet w = [ ]\nlet v = [1 ... 2]\nlet u = [1, ... 2]"; "let x = [1 ... ]"; "let x = [1 ... 2, 3]";
    "let x = [a | a <- b, a > 1, Some (y, _) <- c]"; "let x = [a | ]"; "let x = [a, | b]"; "let x = [a | b"; "let x = [a | p <- ]"; "let x = [y | [y, 1] <- z, (a, b), true]";
    "let x = 1 + 2 * 3 - 4 / 5 % 6\nlet y = -a * b\nlet z = -f x\nlet w = f -1\nlet v = - - 1\nlet u = -f x.y\nlet t = 1 - -1"; "let x = a /\n b / (\nc)\n %\n -d"; "let x = 1 +"; "let x = 1 *"; "let x = a == -1"; "let x = a == b != c <> d <= e"; "let x = a =";
    "let x = a :: b :: c\nlet y = a || b || c && d && e\nlet z = a |> b :: c |> d"; "let x = a ::"; "let x = a &&"; "let x = a |>"; "let x = a ||"; "let x = a <$> b <*> c ^^ d **% e";
    "let x = !r\nlet y = !r.x\nlet z = !(r.x)\nlet w = f !r !!s\nlet v = !"; "let x = r := !r + 1\nlet y = a := b := c\nlet z = a :="; "let x = ~-1 ~-x.y"; "let x = a.b.c d.e\nlet y = a.\nlet z = 1"; "let x = a.B.c.(d)";
    "let x = (+) 1\nlet y = (&&) (||) (::) (:=) (!)\nlet z = (+ 1)\nlet w = (- 1)\nlet v = (-)\nlet u = (|>)"; "let x = m!(a, (b) [c {d}])\nlet y = m!()\nlet z = m![1]\nlet w = m!{}\nlet v = m!(a"; "let x = m! 1"; "let x = m!(]) + 1"; "let x = m!($a:expr $(,)* => ->)"; "let x = Int Bool.x Char String Float Unit";
    "let f = fn x -> x\nlet g = fn (x : Int) : Int -> x\nlet h = fn (x, y) : (Int -> Int) -> y\nlet i = fn x : Int -> Int -> x\nlet j = fn -> 1"; "let f = fn x y -> x"; "let f = fn (x : Int, y) -> x"; "let f = fn x : -> 1";
    "let x = if a then b else c + 1"; "let x = if a then b"; "let x = if a b else c"; "let x = 1 + if a then b else c"; "let x = case a do | 1 | 2 -> b | _ when c -> d | [] -> case e do | f -> g | h -> i"; "let x = case a do"; "let x = case a do b"; "let x = case a do | b"; "let x = case a do | b when -> c"; "let x = case a do | b -> c | d"; "let x =\n case\n a do | b -> c"; "let x = case a of | b -> c";
    "let x = let y = 1 in y\nlet z = let f x (y : Int) : Int = x in f\nlet w = let rec f x = g x and g x = f x in f 1\nlet v = let rec f x : Int = f x in f"; "let x = let y = 1"; "let x = let rec y = 1"; "let x = let y = 1 in"; "let x = let f [Show a] y = 1 in y"; "let x = let f [Show a b] y = 1 in y"; "let x = let in 1"; "let x = let rec f x = 1 and in f";
    "let x = { let y = 1; let y = 2 in y; let f [Show a] x = x; let rec g a = 1 and h b = 2; y }"; "let x = { let y = 1 in ; y }"; "let x = { let f [Show a] = 1 in f; 1 }"; "let x = { let rec f [Show a] x = 1 and g [] = 2 in f; 1 }"; "let x = { let f <Show a, Eq b> x = 1; f }"; "let x = { let f < > x = 1; f }"; "let x = { let (y : Int) = 1; let z : Int = 2; let f a : Int = 3; let (w : Int) : Int = 4; y }"; "let x = { let y = 1; y";
    "let x = { type A = | B; type rec C = | D of C; mod M where let x = 1 end; use M; import \"a\"; trait T<a> where val x : a end; impl T for Int where x = 1 end; macro_rules! m where (a) => b end; 1 }"; "let x = { type rec A = | B and C = {x: Int}; 1 }"; "let x = { type rec A = {x: Int}; 1 }"; "let x = { and }";
    "let f [] = 1\nlet g [x] = x\nlet h [x, y] = x\nlet i [Show a] x = x\nlet j [Show a, Eq (List<b>)] x = x\nlet k [M.Show a] = 1\nlet l x [] = x\nlet m [Some x] = x"; "let f [x y z] = 1"; "let f [Show] = 1"; "let f <Show a> (x : a) : Int = 1"; "let f <Show a x = 1"; "let f < > = 1"; "let rec f [Show a] x = 1 and g <Eq b> y = 2\nlet rec h = 1"; "let (x : Int) : Int = 1\nlet y : Int = 1\nlet (y : Int) z = 1"; "let (+++) a b = a\nlet a +++ b = a\nlet (&&) a b = a\nlet (!) x = x"; "let (x : Int) :: y = z"; "let ((x : Int)) = z"; "let (x | y : Int) = z"; "let ((1 | 2) : Int, x) = z"; "let x :: y = z\nlet x | y = z"; "let rec rec x = 1"; "let x y z"; "let 1 = 1\nlet -1 = x\nlet ~-1 = x\nlet - 1 = x\nlet \"a\" = 'b'\nlet 'b' = true\nlet true = 1.5\nlet 1.5 = 1";
    "let x = case a do | Some x -> 1 | M.Some x -> 1 | M.N.C (a, b) -> 1 | M.x -> 1"; "let x = case a do | C [a, b] -> 1 | C {a, b: Some 1, c: 1 | 2} -> 2 | (a : Int) -> 3 | (1 | 2, _) -> 4 | {} -> 5 | () -> 6 | ( ) -> 7 | (a) -> 8 | (a,) -> 9 | [a,] -> 10 | [1 | 2 :: x] -> 11"; "let x = case a do | {a: } -> 1"; "let x = case a do | {1} -> 1"; "let x = case a do | [a -> 1"; "let x = case a do | (a : ) -> 1"; "let x = case a do | C C D -> 1 | C :: D :: e -> 2 | a :: -> 3"; "let x = case a do | + -> 1 | C + -> 2 | (+) -> 3 | (+ -> 4"; "let x = case a do\n | a\n | 1\n | (2,\n 3) -> 1"; "let x = case a do | -x -> 1"; "let x = case a do | f x -> 1"; "let x = case a do | _x _ -> 1";
    "type A = Int\ntype B<a> = List<a>\ntype C<a, b> = {x: a, y: (b, Int) -> [a]}\ntype D = | X | Y of Int | Z of (Int, D)\ntype E<a> = | V of a\ntype F<> = Int\ntype G<a,> = a"; "type a = Int"; "type A = "; "type A = |"; "type A = | b"; "type A = | X of"; "type A = | X | y"; "type A<B> = Int"; "type A<a = Int"; "type A = | [] | (::) of (a, A)"; "type A = | [ | (:: | ()"; "type A = | _x"; "type"; "type A Int"; "type A = | X of Int -> Int | Y"; "type A = X | Y";
    "type rec A = | X of A and B<a> = | Y of (A, a)"; "type rec A = | X of B and B = {x: A, y: [A]}"; "type rec A<a> = | X of B<a> | Y of M.B and B<b> = {x: A<b>, y: C} and C = {z: Int}"; "type rec A = {x: A}"; "type rec a1 = {x: b1} and b1 = {y: [a1]}"; "type rec A = {x: B} and B = {y: Int} and C = {z: B}"; "type rec A = {x: Int}"; "type rec A = Int"; "type rec A = | X and B = Int"; "type rec A = | X and"; "type rec A = | X of B<Int> and B<a, b> = {x: a}"; "type rec A = | X of (B, B -> B, {x: B}, (B), [B], b) and B = {x: Int -> Int}"; "type rec A = | x and B = {x: B}"; "type rec A<a> = | X of P<a> and P<a> = {f: a -> P2<a>, g: M<a>} and P2<b> = {h: (b)}";
    "let (x : A<B<C>>) = 1\nlet (x : A<Int, (b)>) = 1\nlet (x : M.T<a>) = 1\nlet (x : M.t) = 1\nlet (x : a.b) = 1\nlet (x : a<Int>) = 1\nlet (x : ()) = 1"; "let (x : ()) = 1"; "let (x : ( )) = 1\nlet (x : (Int,)) = 1\nlet (x : {}) = 1\nlet (x : {a: Int,}) = 1\nlet (x : A<>) = 1\nlet (x : A< >) = 1"; "let (x : A<Int) = 1"; "let (x : [Int, Bool]) = 1"; "let (x : Int -> ) = 1"; "let (x : ab -> aB -> _a) = 1"; "let (x : a.b) = 1";
    "trait T<a> where val x : a val (+) : a -> a, let y = 1 let rec z a = z a let (++) a b = a end"; "trait T where end"; "trait T val x : a end"; "trait T<m<_>, n<_, _>, o<>, p< >> requires A<m>, B n, C where val x : m end"; "trait T requires A<a, b> where val x : a end"; "trait T requires A< > where val x : a end"; "trait T<A> where val x : a end"; "trait T where let x : Int = 1 end"; "trait T where let rec f x : Int = 1 end"; "trait T where let (x, y) = 1 end"; "trait T where let [x] = 1 end"; "trait T where let f [Show a] = 1 end"; "trait T where let rec (x, y) = 1 end"; "trait T where val x Int end"; "trait T where val (x) : Int end"; "trait M.T where val x : a end\ntrait T<a> requires where val x : a end";
    "impl T for Int where end\nimpl T for List<a> requires Show<a>, Eq a where x = 1, y a (b : Int) = 2 (+) a b = a end\nimpl M.T for a -> b where (&&) a b = a end"; "impl T Int where x = 1 end"; "impl T for Int where let x = 1 end"; "impl T for Int where x = 1\n let y = 2 end"; "impl T for Int where x : Int = 1 end"; "impl T for Int where x = end"; "impl T for Int where x a = 1"; "impl T for Int x = 1 end"; "impl T for Int where x = 1; y = 2 end"; "impl T for Int requires A<a, b> where x = 1 end"; "impl T for where end";
    "mod M where let x = 1 mod N where let y = 2 end\n type rec A = | X of B\n and B = {x: Int} end\nuse M.N\nuse M\nimport \"x.forge\""; "mod M where"; "mod M let x = 1 end"; "mod where end"; "mod M where end"; "mod M where 1 end"; "use"; "use M.\nlet x = 1"; "import x"; "import"; "use 1";
    "macro_rules! m where ($a:expr) => $a + 1; ($a:expr, $b:expr) => { $a; $b }, () => (1, 2) end"; "macro_rules! m where end"; "macro_rules m where () => 1 end"; "macro_rules! m where () 1 end"; "macro_rules! m where () => ) end"; "macro_rules! m where () => 1"; "macro_rules! m where a => 1 end"; "macro_rules! m where [a] => {b} (c) => d end"; "macro_rules! 1 where () => 1 end"; "macro_rules! m where () => a end end";
    "let x = 1.5 1.0"; "let x = 'a' '\\'' '\\n' \"a\\\"b\\n\\0\" 1e100"; "let x = 1\n\n\n\n"; "let x =\n\n\n"; "\n\n let x = 1 'a'"; "let x = 1 1.0e10 'b'"; "let x = 1 , 'a'"; "let x = (1.5"; "let x = f ' '"; "'\\''"; "1.0"; "\"a\\n\\\"\""; "let x = [1 'a']\nlet y = \"\\t\" in"; "let y = (1 ; \"a\\\\\")"; "let y = 1 in 2"; "let x = a deriving Show"; "$"; "let x = $a";
    (* nested deep *)
    "let x = " ^ String.concat "" (List.init 40 (fun _ -> "(1, ")) ^ "1" ^ String.make 40 ')';
    "let x = " ^ String.concat "" (List.init 10 (fun i -> Printf.sprintf "{ let y%d = " i)) ^ "1" ^ String.concat "" (List.init 10 (fun i -> Printf.sprintf "; y%d }" (9 - i)));
    "let x = " ^ String.concat "" (List.init 40 (fun _ -> "[(")) ^ "1";
  ]

(** For the type checker. *)
let type_programs =
  [
    (* let and generalisation *)
    "let id x = x let a = (id 1, id \"s\")"; "let f x = let g y = (x, y) in (g 1, g \"s\")"; "let f x = let y = x in (y 1, y \"s\")"; "let f = fn g -> (g 1, g \"s\")";
    "let f x = let g = fn y -> x in g"; "let f x = let (a, b) = (fn y -> y, x) in (a 1, a \"s\", b)"; "let k x y = x let s f g x = f x (g x) let i = s k k"; "let f x = x x";
    "let rec f x = f x"; "let rec f x = f (f x)"; "let rec f x = if x == 0 then 1 else f (x - 1)"; "let rec f x = f"; "let rec f x = (f, x)"; "let y f = f (y f)";
    "let rec f x = x and g y = f y let z = (f 1, f \"a\", g true)"; "let rec f x : Int = g x and g y = f y"; "let rec even n = if n == 0 then true else odd (n - 1) and odd n = if n == 0 then false else even (n - 1)";
    "let rec (a, b) = (1, \"s\") and f x = a + x"; "let f () = let rec g x = h x and h y = y in (g 1, h \"s\")"; "let f () = let rec g x = h x and h y = g y in (g 1, h \"s\")"; "let f z = let rec g x = (z, x) in (g 1, g true)"; "let rec (a, b) = (1, \"s\") let c = (a + 1, b)"; "let rec Some x = Some 3 let y = x + 1"; "let rec 0 = 1"; "let rec Some x = Some \"s\" and f y = x + 1"; "let rec Some x = Some \"s\" let f y = x + 1"; "let rec _ = 1"; "let rec (f, g) = (fn x -> g x, fn y -> y) let y = (f 1, g true)"; "let rec 0 n = n";
    "let (a, b) = (fn x -> x, []) let c = (a 1, a true, 1 :: b, \"s\" :: b)"; "let [a, b] = [1, 2]"; "let {x: a} = {x: 1, y: 2}"; "let Some f = Some (fn x -> x) let y = (f 1, f true)"; "let (a, a) = (1, 2)"; "let _ = 1 let _ = true";
    (* written types *)
    "let (f : a -> a) = fn x -> x let y = (f 1, f true)"; "let (f : a -> a) = fn x -> x + 1"; "let (f : a -> b) = fn x -> x"; "let f (x : a) (y : a) = x let z = f 1 true"; "let f (x : a) = let g (y : a) = y in g 1"; "let f ((x, y) : (a, b)) = let g (z : a) = z in g 1"; "let f (x : a) = let g (y : a) = y in (g 1, g true)"; "let f (x : a) = let g (y : b) = y in (g 1, g true)";
    "let f x = let (g : a -> a) = fn y -> y in let (h : a -> Int) = fn z -> z + 1 in (g true, h 1)"; "let f (x : a) = let (g : a -> a) = fn y -> y in (g x, g x)"; "let f () = let (g : a -> a) = fn y -> y in fn (x : a) -> let y = x in (y, g 1, g true)";
    "let f () = let g (y : a) = y in fn (z : a) -> let h = z in (h + 1, h ^ \"s\")"; "let f () = let g (y : a) = y in fn (z : a) -> let h = fn w -> z in (g 1, h 1, h true)"; "let f x : Int -> Int = fn y -> x + y"; "let f () = let g x : Int -> Int = fn y -> x + y in g 1 2"; "let f () = { let g x y : [Int] = [x, y]; g 1 2 }"; "let f x : Int = \"s\""; "let f x y : Int = x"; "let (f : Int -> Int) x : Int = x"; "let f () = let rec g (x : Int) y : Int = g y x in g";
    "let x : Nope = 1"; "let x : Nope<Int> = 1"; "let x : Option = None"; "let x : Option<Int, Int> = None"; "let x : List<Int> = [1] let y : [Int] = x"; "let x : List = []"; "let f (x : f<Int>) = x let y = (f (Some 1), f [1])"; "let f (x : f<a>) (y : f<b>) = x let z = f [1] (Some 1)";
    (* declared types *)
    "type P<a> = (a, a) let x : P<Int> = (1, 2) let y : P<Int> = (1, true)"; "type F<a, b> = a -> b let f : F<Int, Int> = fn x -> x"; "type A = B type B = Int"; "type A = [A]"; "type A<a> = b"; "type A<a, a> = a"; "type A = | A of b"; "type A = | A of A";
    "type A = | A of Nope"; "type A<a> = | A of B<a> type B<a> = | B of a"; "type rec A<a> = | A of B<a> and B<b> = | B of A<b> | E of b"; "type rec T<a> = | L | N of (T<a>, a, T<a>) let rec size t = case t do | L -> 0 | N (l, _, r) -> size l + 1 + size r let x = size (N (L, 1, L))";
    "type rec N<a> = | N of N<[a]> | E let x = N (N E)"; "type T = | A of (Int -> a)"; "type W<f> = | W of f<Int> let x = case W [1] do | W l -> l let y = W (Some 1) let g (W o) = case o do | Some n -> n | None -> 0"; "type R = {x: Int, y: Bool} let f (r : R) = r.x let z = f {x: 1, y: true} let w = f {x: 1}";
    "type P<a> = {a: a} let f (r : P<Int>) = r.a + 1"; "type A<a> = | A of a type B = A<Int> let x : B = A true"; "type T = | A let f x = case x do | A y -> y"; "type T = | A of Int let f x = case x do | A -> 1"; "let f x = case x do | Nope -> 1";
    (* records *)
    "let f r = r.x + 1 let a = (f {x: 1}, f {x: 2, y: true})"; "let f r = {r with x = 1} let a = f {x: 2, y: 3} let b = f {y: 3}"; "let f r s = if true then r else {s with x = r.y}"; "let f r = (r.x, r.y.z)"; "let f {x: x, y: (a, b)} = x + a"; "let r = {x: 1, x: 2}"; "let f {x: a, x: b} = a";
    "let f r = let g s = s.x + r.y in g r"; "let f a b = [a, b, {x: 1, y: 2}]"; "let f a = [{a with x = 1}, {x: 1}]"; "let f a b = (a.x, b.y, [a, b])"; "let f a = (a.x, [a, {y: 1}])"; "let l = [{x: 1, y: 2}, {y: 1, x: 2}]"; "let f r = {x: r}.x.y"; "let f r = {r with x = r}"; "let f g = g {x: 1} + g {x: 1, y: 2}";
    (* operators, lists, blocks *)
    "let x = 1 + 1.5"; "let x = 1.5 +. 2.5"; "let x = \"a\" ^ 1"; "let x = 1 :: [true]"; "let x = [1, true]"; "let x = [1 ... true]"; "let x = [a + b | a <- [1, 2], b <- [a, 3]]"; "let f x = [x | x <- x]"; "let x = [y | y <- [y]]"; "let x = [a | Some a <- [Some 1, None]]"; "let x = [a | a <- Some 1]";
    "let x = 1 == true"; "let x = (fn y -> y) == (fn y -> y)"; "let x = 1 < 2 && 3"; "let x = if 1 then 2 else 3"; "let x = if true then 2 else \"s\""; "let x = { 1; true; \"s\" }"; "let x = { let a = 1; a := 2 }"; "let x = 1 2"; "let x = nope"; "let x = (+) 1 let y = (::) 1 [] let z = (==) 1 true"; "let x = map (fn y -> y + 1) [\"s\"]"; "let x = -\"s\"";
    (* traits *)
    "let f x = show x"; "let f x y = (show x, x == y, compare x y)"; "let x = show (fn y -> y)"; "let x = show [fn y -> y + 1]"; "let f x = show [x]"; "let f x = show (x, fn y -> y)"; "let x = show []"; "let x = show (Some None)"; "let f x = let g y = show y ^ show x in g 1 ^ g true"; "let f x = let y = show x in x";
    "let f [Show a] (x : a) = show x ^ show 1 let y = f \"s\""; "let f [Nope a] (x : a) = x"; "let f [Show Int] x = x"; "let f [Eq a] (x : a) = x let y = f (fn z -> z)"; "let f [Show b] x = x"; "let f [Functor f] (x : f<Int>) = x let y = f (Some 1) let z = f (fn w -> w)"; "let f x = fmap (fn y -> y + 1) x let a = f (Some 1)"; "let x = fmap (fn y -> y) 1";
    "trait T<a> where val x : a end let y = x"; "trait T<a> where val x : a end impl T for Int where x = 1 end let y = x + 1 let z = x ^ \"s\""; "trait T<a> where val m : a -> b -> b end impl T for Int where m x y = y end let z = (m 1 2, m 1 true)"; "trait T<a> where val m : a -> b -> b end impl T for Int where m x y = x end";
    "trait T<a> where val m : a -> Nope end"; "trait T<a> where val m : a -> Option end"; "trait T<a> where val m : a -> Int end impl T for Nope where m x = 1 end"; "trait T<a> where val m : a -> Int end impl T for [Int] where m x = 1 end let f x = m [x] let y = f 1 let z = f true"; "trait T<a> where val m : a -> Int end impl T for (Int, b) requires Show<b> where m (x, y) = str_length (show y) end let a = m (1, 2) let b = m (1, fn x -> x)";
    "trait T<a> where val m : a -> Int end impl T for [a] requires T<a> where m l = case l do | [] -> 0 | x :: r -> m x + m r end impl T for Int where m x = x end let a = m [[1]] let b = m [[true]]"; "trait T<a> where val m : a -> Int end impl T for {x: Int} where m r = r.x end let a = m {x: 1} let b = m {y: 1}"; "trait T<a> where val m : a -> Int end impl T for {x: a} where m r = 1 end let f r = r.x + m r";
    "trait C<f<_>> where val m : f<Int> -> Int end impl C for Option where m o = case o do | [] -> 0 end"; "trait C<f> where val m : f<a> -> a end impl C for List where m l = list_head l end let x = m [1] + 1 let y = m (Some 1)"; "type E<a, b> = | L of a | R of b trait C<f> where val m : f<a> -> f<a> end impl C for E<e> where m x = x end let a = m (L 1) let f x = case m x do | R y -> y | L z -> 0";
    "let f gen = let p = fmap (fn x -> x) (gen 1) in (case p do | Some n -> n | None -> 0) + (case p do | n :: _ -> n | [] -> 0)"; "let f o = case o do | Some x -> Some (show x) | None -> None let y = f (Some 1)"; "let f m k = bind m (fn x -> pure (k x))"; "let f x = Map.insert x 1 Map.empty let y = f (fn z -> z)";
    (* references *)
    "let r = ref []"; "let (r : Ref<[Int]>) = ref []"; "let r = ref 1 let f () = r := 2"; "let f () = ref []"; "let f () = let r = ref [] in { r := [1]; r := [true] }"; "let f () = let mk = fn x -> ref x in (mk 1, mk true)"; "let f () = let (a, r) = (fn x -> x, ref []) in (a 1, a true)"; "let g = let r = ref [] in fn x -> r";
    "let r = Some (ref [])"; "let r = list_nth [ref 1] 0"; "let mk x = ref x let r = mk []"; "trait T<a> where val m : a -> Ref<[b]> end impl T for Int where m x = ref [] end let r = m 1"; "trait T<a> where val m : a -> a end impl T for Int where m x = x end let f = m 1"; "let c = let n = ref 0 in fn () -> { n := !n + 1; !n }"; "let f = map ref let r = f []"; "let g = fn () -> ref [] let r = g ()";
    (* cases that miss values, or have arms for nothing *)
    "let f x = case x do | true -> 1"; "let f x = case x do | true -> 1 | false -> 2 | _ -> 3"; "let f x = case x do | 1 -> 1 | 2 -> 2"; "let f x = case x do | 1 -> 1 | 1 -> 2 | _ -> 3"; "let f x = case x do | \"a\\n\\\"b\\\\\" -> 1 | \"a\\n\\\"b\\\\\" -> 2 | _ -> 3"; "let f x = case x do | 'a' -> 1 | 'a' -> 2 | '\\'' -> 3 | '\\'' -> 4 | '\"' -> 1 | '\"' -> 2 | _ -> 3";
    "let f x = case x do | [] -> 1"; "let f x = case x do | [a] -> 1 | [] -> 2"; "let f x = case x do | [] -> 1 | _ :: [] -> 2 | _ :: _ :: [] -> 3"; "let f x = case x do | (true, _) -> 1 | (_, false) -> 2"; "let f x = case x do | (Some a, []) -> 1 | (None, _ :: _) -> 2"; "let f x = case x do | Some (Some 1) -> 1 | None -> 2"; "let f x = case x do | {a: true} -> 1"; "let f x = case x do | {a: true, b: Some _} -> 1 | {b: None} -> 2";
    "let f (r : {a: Bool, b: Int}) = case r do | {a: true} -> 1"; "let f x = case x do | a when a > 1 -> 1"; "let f x = case x do | a when a > 1 -> 1 | a -> 2 | b -> 3"; "let f x = case x do | Some a when a -> 1 | Some _ -> 2 | None -> 3"; "let f x = case [] do | [] -> 1"; "let f x = case () do | () -> 1"; "let f x = case x do | () -> 1 | () -> 2"; "let f x = case x do | (a, b) -> 1 | _ -> 2";
    "type T = | A | B of T | C of (Int, T) let f x = case x do | A -> 1 | B (B _) -> 2 | C (1, _) -> 3"; "type T<a> = | A of a | B let f x = case x do | A (Some 1) -> 1 | B -> 2 let g x = case x do | A true -> 1 | B -> 2 | A false -> 3"; "let f x = case x do | Some y -> case y do | true -> 1"; "let f x = case (case x do | 1 -> true) do | true -> 1"; "let f x = (case x do | 1 | 2 | 1 -> 1 | _ -> 2)"; "let f x y = case (x, y) do | (LT, LT) -> 1 | (EQ, _) -> 2";
  ]

(** [source] with some names in the place of others, so that most programs
    still parse, and few are right. *)
let rewired (state : Random.State.t) (source : string) : string =
  let is_name c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_' || c = '.' in
  let keywords =
    [ "let"; "rec"; "in"; "fn"; "if"; "then"; "else"; "case"; "do"; "when"; "end"; "where"; "type"; "of"; "and"; "with";
      "trait"; "impl"; "for"; "val"; "requires"; "mod"; "use"; "import" ]
  in
  let rec split i acc =
    if i >= String.length source then List.rev acc
    else
      let kind = is_name source.[i] in
      let j = ref i in
      while !j < String.length source && is_name source.[!j] = kind do incr j done;
      split !j (String.sub source i (!j - i) :: acc)
  in
  let parts = Array.of_list (split 0 []) in
  let names =
    List.filter (fun i -> is_name parts.(i).[0] && not (List.mem parts.(i) keywords)) (List.init (Array.length parts) Fun.id)
    |> Array.of_list
  in
  let pick () = names.(Random.State.int state (Array.length names)) in
  if Array.length names > 1 then
    for _ = 0 to Random.State.int state 2 do
      parts.(pick ()) <- parts.(pick ())
    done;
  String.concat "" (Array.to_list parts)

(** Whether two lines say the same. The compilers find the errors of one
    definition in another order, so which types do not match can differ; and
    when [first] is false, which error comes first. *)
let same_types ~(first : bool) (x : string) (y : string) : bool =
  let cut text s =
    let n = String.length text in
    let rec find i =
      if i + n > String.length s then None else if String.sub s i n = text then Some (String.sub s 0 (i + n)) else find (i + 1)
    in
    find 0
  in
  let rest s = if first then cut "cannot match" s else cut ": type error" s in
  String.equal x y || (String.starts_with ~prefix:"error: " x && rest x <> None && rest x = rest y)

(** Files that import each other, with their names. *)
let import_files =
  [
    ("self.forge", "import \"self.forge\"\nlet x = 1"); ("a.forge", "let a = 1\nimport \"b\"\nlet a2 = b"); ("b.forge", "let b = 2");
    ("ring1.forge", "import \"ring2.forge\""); ("ring2.forge", "import \"ring1.forge\"");
    ("twice.forge", "import \"a\"\nimport \"./b.forge\"\nimport \"sub/../b\"\nlet c = a + b");
    ("sub/up.forge", "import \"../b.forge\"\nlet f x = case x do | 1 -> b / 2"); ("deep.forge", "import \"sub/up.forge\"\nlet y = f b");
    ("in_mod.forge", "mod M where\n  import \"b\"\n  let c = b\nend\nlet z = M.b + M.c"); ("sub.forge", "import \"sub\"");
    ("bad.forge", "let x = 1\n\nlet y = = 2"); ("uses_bad.forge", "\nimport \"bad\""); ("bad2.forge", "let s = \"abc"); ("uses_bad2.forge", "import \"bad2\"");
    ("bad3.forge", "\nlet f x =\n  case x do | A y | B -> y"); ("uses_bad3.forge", "import \"bad3\""); ("missing.forge", "\n\nimport \"sub/nope\"");
    ("types.forge", "type T = | X"); ("types2.forge", "import \"types\"\ntype T = | Y");
  ]

(** For what comes after the parser: modules, traits, patterns, blocks. *)
let core_programs =
  [
    "let h (_ : Int) = 1\nlet k o = case o do | Some (_ : Int) -> 1 | (_ : Option<Int>) -> 0\nlet f = fn ((_ : Int), (b : String)) -> b\nlet x = [1 | (_ : Int) <- [1]]";
    (* modules *)
    "mod M where let x = 1 let y = x end let z = M.x"; "mod A where mod B where let x = 1 end let y = B.x end let z = A.B.x + A.y";
    "mod A where let x = 1 end mod B where let x = 2 end use A use B let y = x";
    "mod A where let x = 1 end use A let x = 2 let y = x"; "use Nope"; "mod A where use B end mod B where let x = 1 end";
    "mod A where let x = 1 mod B where let y = x end end use A.B let z = y"; "mod A where mod B where let y = 1 end end use A let z = B.y";
    "mod M where type T = | X | Y of Int let f t = case t do | X -> 0 | Y n -> n end let a = M.f (M.Y 3)";
    "mod M where type T = | X of Int end use M let f (X n) = n let b : M.T = X 1 let c : T = X 1";
    "mod M where let (+++) a b = a + b let x = 1 +++ 2 end use M let y = 3 +++ 4 let f (+++) = 1 +++ 2";
    "mod M where let r = {a: {b: 1}} end let x = M.r.a.b let y = let M = {r: 2} in M.r"; "let M = {x: 1} let y = M.x";
    "mod M where let rec f n = g n and g n = f n end let x = M.f"; "mod M where let (a, b) = (1, 2) end let x = M.a + M.b";
    "mod Map where let get = 1 end let x = Map.get"; "let get = 1 let x = Map.get"; "use Map let x = insert 1 2 empty";
    "mod M where trait T<a> where val m : a -> Int end impl T for Int where m x = x end end let a = M.m 1 use M let b = m 2";
    "mod M where trait T<a> where val m : a -> Int end end impl M.T for Int where m x = x end let f <M.T a> x = M.m x";
    "let f x = { mod M where let y = 1 end; x }"; "let f x = { use Map; x }"; "let f x = { let y = x; type T = | A; let z = y; z }";
    "mod M where let x = 1 end mod M where let y = 2 end let z = M.x + M.y"; "mod M where let f x = [x | x <- [x], y <- [x]] end";
    (* types *)
    "type Option<a> = | None | Some of a let x = Some 1"; "type Option<a> = | Nothing | Some of a let x = Some 1"; "type Option = Int let x : Option = 1";
    "type T = | A | A"; "type T = | A type T = | B"; "type T = Int type T = Int"; "type rec A = | X of B and B = | Y of A and A = | Z";
    "type P<a, b> = (a, b) let f : P<Int, [a]> -> f<a> = f"; "type T<a> = {x : a, y : [a]} let f (r : T<Int>) = r.x"; "let x : List<Int> = [] let y : list<Int> = []";
    "type rec List<a> = | [] | (::) of (a, List<a>)"; "mod M where type U = Int type V = [U] end let x : M.V = [1]";
    (* patterns *)
    "let f o = case o do | Some (x : Int) -> x | None -> 0"; "let f (a, (b : Int)) = b"; "let g = fn (Some (x : Int)) -> x"; "let (a, (b : Int)) = (1, 2)";
    "let f l = case l do | 1 | 2 -> 0 | (1 | 3, x) -> x"; "let f l = case l do | (A x | B x) :: ([] | [_]) -> x | _ -> 0"; "let f l = case l do | Some x | None -> 1";
    "let f l = case l do | {a: 1 | 2, b: (3 | 4)} -> 1 | _ -> 2"; "let f (1 | 2) = 3"; "let f o = case o do | Some ([x] : [Int]) -> x"; "let f o = case o do | (x : Int) | x -> x";
    "let l = [x | (x : Int) <- [1], (Some (y : Int), z) <- []]"; "let f x = { let (a, (b : Int)) = x; let rec (g : Int -> Int) = fn y -> y; g b }";
    "let f x = let rec (a, (b : Int)) = x in b"; "let f x = case x do | y when y > 1 -> 2 | Some z when z | None -> 3"; "let f [a, b] = a let g (x :: xs) = x let h \"s\" = 1 let i 'c' = 2 let j true = 1";
    (* expressions *)
    "let x = -1 let y = -1.5 let z = -0.0 let w = - -1 let v = -(1 + 2) let u = 3 - -4"; "let x = [1, 2] ++ [] let y = 1 |> f |> g let z = \"a\" ^ \"b\" let q = 7 / 2 % 3";
    "let x = { 1; 2; () } let y = { let a = 1; let b = 2 } let z = {}"; "let rec x = 1 let rec y = y let rec (a, b) = (b, a)"; "let rec f = g f and g = fn x -> f"; "let f = let rec x = x + 1 in x"; "let rec x = [x | x <- [1]]"; "let rec x = [y | y <- [x]]"; "let rec x = { let x = 1; x }"; "let rec x = case 1 do | x -> x";
    "let f = let rec x = 1 in x let g = let rec x = fn y -> x y in x let h = let rec a = 1 and b = fn x -> a in b"; "let f x : Int = x let g (x : Int) y : [Int] = [x, y]";
    "let f r = {r with a = 1, b = r.b} let g = {a: 1, b: {c: 2}}.b.c"; "let x = [1 ... 5] let y = [a + b | a <- [1 ... 2], b <- [a ... 3]]"; "let f = fn _ -> fn () -> 1 let _ = f";
    "let x = if true then 1 else if false then 2 else 3 let y = !z + 1 let w = z := 2"; "let (f : a -> String) <Show a, Eq a> = fn x -> show x"; "let f [Show a, Eq a] x = show x"; "let (f : a -> a) <Nope a> = fn x -> x";
    (* traits *)
    "trait T<a> where val x : a end trait T<a> where val y : a end"; "trait T<a, b> where val x : a end"; "trait T<a> where val x : a val x : a end"; "trait T<a> where val x : a let y = 1 end";
    "trait T<a> requires Nope<a> where val x : a end"; "trait T<a> requires Show<b> where val x : a end"; "trait T<f> where val x : f<a> -> f<a, b> end"; "trait T<f<_, _>> where val x : f<a> end";
    "trait T<a> where val x : a -> a let x = fn y -> y end impl T for Int where end impl T for Bool where x b = not b end"; "trait T<a> where val x : a end impl T for Int where end";
    "trait T<a> where val x : a end impl T for Int where x = 1\n y = 2 end"; "trait T<a> where val x : a end impl T for Int where x = 1\n x = 2 end"; "impl Nope for Int where end";
    "trait T<a> where val x : a end impl T for Int where x = 1 end impl T for Int where x = 2 end"; "type I = Int trait T<a> where val x : a end impl T for Int where x = 1 end impl T for I where x = 2 end";
    "trait T<a> where val x : a -> Int end impl T for [a] requires T<a> where x l = case l do | [] -> 0 | y :: _ -> x y end"; "trait T<a> where val x : a -> Int end impl T for (Int, a -> b) where x _ = 1 end impl T for {b : Int, a : Bool} where x _ = 1 end";
    "trait T<a> where val f : a -> Int val g : a -> Int end impl T for Int where f x = g x\n g x = 1 end impl T for Bool where f x = g x\n g x = f x end";
    "trait T<a> where val f : a val g : a val h : a -> a end impl T for Int where f = g\n g = 1\n h x = f + (let f = 2 in f) end"; "trait T<a> where val f : a -> a end impl T for Int where f x = x end impl T for [b] where f x = x end";
    "trait C<f> where val m : f<a> -> Int end impl C for Option where m _ = 1 end impl C for List where m _ = 2 end impl C for [u] where m _ = 3 end"; "trait C<f> where val m : f<a> -> Int end impl C for Int where m _ = 1 end";
    "type E<a, b> = | L of a | R of b trait C<f> where val m : f<a> -> Int end impl C for E where m _ = 1 end"; "type E<a, b> = | L of a | R of b trait C<f> where val m : f<a> -> Int end impl C for E<Int> where m _ = 1 end";
    "trait D<f<_, _>> where val m : f<a, b> -> Int end impl D for [u] where m _ = 1 end impl D for Map where m _ = 1 end"; "trait A<a> where val x : a end trait B<a> requires A<a> where val y : a end impl B for Int where x = 1\n y = 2 end";
    "trait A<a> where val x : a end trait B<a> requires A<a> where val y : a end impl B for Int where y = 2 end"; "impl Show for Nope where show x = \"\" end impl Eq for (Int -> Int) where eq a b = true end";
    "type B<a> = | B of a\nimpl Eq for B<a> requires Show<a> where (==) (B a) (B b) = show a == show b end";
    "impl Show for (a, b, c) requires Show<a>, Nope<b> where show x = \"\" end"; "trait T<a> where val (+++) : a -> a -> a end impl T for Int where (+++) a b = a + b end let x = 1 +++ 2";
    "let x = { trait T<a> where val x : a end; 1 }"; "let x = { impl Show for Int where show x = \"\" end; 1 }";
    (* imports *)
    "import \"nope\""; "import \"./a/../nope.forge\""; "import \"t0.forge\""; "import \"t0\" import \"t0.forge\" let x = 1"; "mod M where import \"t1.forge\" end let y = M.x";
  ]

(** Tokens put together at random. *)
let random_program (state : Random.State.t) : string =
  let pieces =
    [| "let"; "let"; "let x ="; "let f x ="; "let rec"; "and"; "in"; "="; "="; "x"; "y"; "f"; "A"; "Some"; "1"; "2"; "1.5"; "'c'"; "\"s\""; "()"; "("; ")"; "["; "]"; "{"; "}"; ","; ";"; ":"; "."; "::"; ":="; "|>"; "||"; "&&"; "|"; "->"; "<-"; "=>"; "..."; "+"; "-"; "*"; "/"; "%"; "=="; "<"; ">"; "++"; "<>"; "~-"; "!"; "f!("; "if"; "then"; "else"; "case x do"; "case"; "do"; "| x ->"; "| Some y ->"; "when"; "fn x ->"; "fn"; "with"; "{x: 1}"; "{r with x = 1}"; "[x | x <- y]"; "type T ="; "type rec"; "type T = | A of"; "Int"; "Int"; "List<a>"; "of"; "trait T<a> where"; "val x :"; "end"; "impl T for Int where"; "requires"; "mod M where"; "use M"; "import \"a\""; "macro_rules! m where"; "[Show a]"; "true"; "\n"; "\n"; "\n" |]
  in
  "let a = "
  ^ String.concat " " (List.init (1 + Random.State.int state 25) (fun _ -> pieces.(Random.State.int state (Array.length pieces))))

(** A program with some tokens lost, repeated, swapped or taken from elsewhere. *)
let damaged (state : Random.State.t) (source : string) : string =
  match Lex.lex (List.of_seq (String.to_seq source)) with
  | exception Lex.Lex_error _ -> source
  | [] -> source
  | tokens ->
      let tokens = Array.of_list (List.filter (fun (t : Lex.token) -> t.byte_end > t.byte_start) tokens) in
      let n = Array.length tokens in
      let text (t : Lex.token) = String.sub source t.byte_start (t.byte_end - t.byte_start) in
      let any () = tokens.(Random.State.int state n) in
      let edits = List.init (1 + Random.State.int state 2) (fun _ ->
        let t = any () in
        (t, match Random.State.int state 4 with
            | 0 -> ""
            | 1 -> text t ^ " " ^ text t
            | 2 -> text (any ())
            | _ -> text (any ()) ^ " " ^ text t)) in
      let b = Buffer.create (String.length source + 32) in
      let last =
        Array.fold_left (fun at (t : Lex.token) ->
          match List.find_opt (fun (u, _) -> u == t) edits with
          | None -> at
          | Some (_, by) ->
              Buffer.add_string b (String.sub source at (t.byte_start - at));
              Buffer.add_string b by;
              t.byte_end) 0 tokens
      in
      Buffer.add_string b (String.sub source last (String.length source - last));
      Buffer.contents b

let random_seed = match Sys.getenv_opt "FORGE_FUZZ_SEED" with Some s -> int_of_string s | None -> 1

let () =
  let native_on files = compare_on (Lazy.force lex_exe) [] files in
  let parse_on files = compare_on ~stage:trees (Lazy.force parse_exe) [] files in
  let simplify_on files = compare_on ~of_file:Core.program (Lazy.force simple_exe) [ prelude ] files in
  let types_on ?(first = true) files = compare_on ~same:(same_types ~first) ~of_file:Core.types (Lazy.force types_exe) [ prelude ] files in
  let plain source = not (contains source "macro_rules" || contains source "!") in
  (* The self-hosted compiler has no macros yet. *)
  let rec without_macros file =
    let source = read_file file in
    let import line =
      match String.split_on_char '"' (String.trim line) with
      | "import " :: path :: _ ->
          let path = Filename.concat (Filename.dirname file) path in
          List.for_all (fun f -> (not (Sys.file_exists f)) || without_macros f) [ path; path ^ ".forge" ]
      | _ -> true
    in
    (not (contains source "macro_rules")) && List.for_all import (String.split_on_char '\n' source)
  in
  (* Several tests, which can run at the same time *)
  let in_parts f l =
    List.init 8 (fun k -> string_of_int k >:: fun _ -> f (List.filteri (fun i _ -> i mod 8 = k) l))
  in
  run_test_tt_main
    ("self-hosted compiler"
    >::: [
           ("lexer: cases" >:: fun _ -> with_files (List.filter plain (Lazy.force cases)) native_on);
           ("lexer: every program" >:: fun _ -> native_on (Lazy.force sources));
           ("lexer: odd texts" >:: fun _ -> with_files odd native_on);
           ( "lexer: random texts" >:: fun _ ->
             let state = Random.State.make [| random_seed |] in
             with_files (List.init 3000 (fun _ -> random_text state)) native_on );
           ( "lexer: interpreted" >:: fun _ ->
             with_files odd (compare_on (bin_exe "interpreter") [ selfhost "lex.forge" ]) );
           ("compiled: itself" >:: fun _ -> compiles_itself ());
           ("compiled: back end programs" >:: fun _ -> with_files back_end_programs compiled_on);
           "compiled: every program" >::: in_parts compiled_on (List.filter without_macros (Lazy.force sources));
           "compiled: cases" >::: in_parts (fun l -> with_files l compiled_on) (Lazy.force cases);
           ("types: cases" >:: fun _ -> with_files (List.filter plain (Lazy.force cases)) types_on);
           ("types: every program" >:: fun _ -> types_on (List.filter without_macros (Lazy.force sources)));
           ( "types: odd programs" >:: fun _ -> with_files (List.filter plain (odd_programs @ core_programs)) types_on );
           ("types: type programs" >:: fun _ -> with_files type_programs types_on);
           ( "types: rewired programs" >:: fun _ ->
             let state = Random.State.make [| random_seed |] in
             let small = List.filter (fun s -> String.length s < 3000 && plain s) (Lazy.force cases @ List.map read_file (Lazy.force sources)) in
             with_files (List.map (rewired state) small) (types_on ~first:false) );
           ("core: cases" >:: fun _ -> with_files (List.filter plain (Lazy.force cases)) simplify_on);
           ("core: every program" >:: fun _ -> simplify_on (List.filter without_macros (Lazy.force sources)));
           ( "core: odd programs" >:: fun _ -> with_files (List.filter plain (odd_programs @ core_programs)) simplify_on );
           ( "core: damaged programs" >:: fun _ ->
             let state = Random.State.make [| random_seed |] in
             let small = List.filter (fun s -> String.length s < 3000 && plain s) (List.map read_file (Lazy.force sources)) in
             with_files (List.map (damaged state) small) simplify_on );
           ( "core: imports" >:: fun _ ->
             with_tmpdir (fun dir ->
                 let write (name, text) =
                   let file = Filename.concat dir name in
                   if not (Sys.file_exists (Filename.dirname file)) then Sys.mkdir (Filename.dirname file) 0o755;
                   write_file file text;
                   file
                 in
                 simplify_on (List.map write import_files)) );
           ("parser: cases" >:: fun _ -> with_files (List.filter plain (Lazy.force cases)) parse_on);
           ("parser: every program" >:: fun _ -> parse_on (Lazy.force sources));
           ("parser: odd programs" >:: fun _ -> with_files odd_programs parse_on);
           ( "parser: random programs" >:: fun _ ->
             let state = Random.State.make [| random_seed |] in
             with_files (List.init 3000 (fun _ -> random_program state)) parse_on );
           ( "parser: damaged programs" >:: fun _ ->
             let state = Random.State.make [| random_seed |] in
             let small = List.filter (fun s -> String.length s < 3000) (List.map read_file (Lazy.force sources)) in
             with_files (List.map (damaged state) small) parse_on );
           ( "parser: interpreted" >:: fun _ ->
             with_files odd_programs (compare_on ~stage:trees (bin_exe "interpreter") [ selfhost "parse.forge" ]) );
         ])
