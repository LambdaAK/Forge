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
  | FieldAccess (e, n) -> node "field" [ factor e; n ]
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

let root = repo ()
let selfhost file = Filename.concat (Filename.concat root "selfhost") file

(** Runs a part of the compiler on the files, all at once, and compares. *)
let compare_on ?(stage = tokens) (prog : string) (args : string list) (files : string list) : unit =
  let r = run_process ~timeout:60.0 prog (args @ files) in
  let expected = String.concat "" (List.map (fun f -> "== " ^ f ^ "\n" ^ stage (read_file f)) files) in
  assert_equal ~printer:string_of_status (Exited 0) r.status;
  if not (String.equal expected r.out) then
    (* The first line that differs, with the file it is in *)
    let rec go file a b =
      match (a, b) with
      | x :: a, y :: b when String.equal x y -> go (if String.starts_with ~prefix:"== " x then x else file) a b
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
       [ "selfhost"; "prelude"; "programs"; "examples"; "projects"; "documentation/examples"; "test" ])

let with_files (sources : string list) (f : string list -> unit) : unit =
  with_tmpdir (fun dir ->
      f
        (List.mapi
           (fun i s ->
             let file = Filename.concat dir (Printf.sprintf "t%d.forge" i) in
             write_file file s;
             file)
           sources))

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
  run_test_tt_main
    ("self-hosted compiler"
    >::: [
           ("lexer: every program" >:: fun _ -> native_on (Lazy.force sources));
           ("lexer: odd texts" >:: fun _ -> with_files odd native_on);
           ( "lexer: random texts" >:: fun _ ->
             let state = Random.State.make [| random_seed |] in
             with_files (List.init 3000 (fun _ -> random_text state)) native_on );
           ( "lexer: interpreted" >:: fun _ ->
             with_files odd (compare_on (bin_exe "interpreter") [ selfhost "lex.forge" ]) );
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
