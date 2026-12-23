(** The compiler written in Forge ([selfhost/]) against the one in OCaml: they
    must do the same on every Forge program here, on odd texts, and on random
    ones. *)

open OUnit2
open Forge_test_util
module Lex = Language.Lex

(* The tokens as [selfhost/token.forge] prints them. *)

let quoted (s : string) : string =
  let char c =
    let n = Char.code c in
    if n < 32 || n > 126 || c = '\\' then Printf.sprintf "\\%d;" n else String.make 1 c
  in
  "\"" ^ String.concat "" (List.map char (List.of_seq (String.to_seq s))) ^ "\""

let kind_text : Lex.token_type -> string = function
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

let root = repo ()
let selfhost file = Filename.concat (Filename.concat root "selfhost") file

(** Runs the lexer on the files, all at once, and compares. *)
let compare_on (prog : string) (args : string list) (files : string list) : unit =
  let r = run_process ~timeout:60.0 prog (args @ files) in
  let expected = String.concat "" (List.map (fun f -> "== " ^ f ^ "\n" ^ tokens (read_file f)) files) in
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

let native = lazy (
  let exe = Filename.temp_file "forge-lex" ".exe" in
  let r = run_process ~timeout:60.0 (bin_exe "compile_forge") [ selfhost "lex.forge"; exe ] in
  assert_equal ~msg:(describe r) ~printer:string_of_status (Exited 0) r.status;
  at_exit (fun () -> try Sys.remove exe with Sys_error _ -> ());
  exe)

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

let random_seed = match Sys.getenv_opt "FORGE_FUZZ_SEED" with Some s -> int_of_string s | None -> 1

let () =
  let native_on files = compare_on (Lazy.force native) [] files in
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
         ])
