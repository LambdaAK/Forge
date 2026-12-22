(** Programs that once gave a wrong answer, crashed a back end, or were
    reported badly. Each runs through the interpreter and the native compiler,
    which must agree with each other and with the expected result. *)

open OUnit2
open Forge_test_util

type expected =
  | Prints of string
  | Stops of string * string  (** standard output, then the error *)
  | Rejected of string  (** the message, both back ends; [DIR] is the program's directory *)

let replace ~sub ~by s =
  let n = String.length sub in
  let b = Buffer.create (String.length s) in
  let rec go i =
    if i >= String.length s then Buffer.contents b
    else if i + n <= String.length s && String.sub s i n = sub then (
      Buffer.add_string b by;
      go (i + n))
    else (
      Buffer.add_char b s.[i];
      go (i + 1))
  in
  go 0

(** [main.forge] holding [src], next to the files [others]. *)
let case ?(others = []) name (src : string) (expected : expected) =
  name >:: fun _ ->
  with_tmpdir @@ fun dir ->
  let dir = Unix.realpath dir in
  let file f = Filename.concat dir f in
  List.iter (fun (f, s) -> write_file (file f) s) (("main.forge", src) :: others);
  let env = Array.append [| "FORGE_ROOT=" ^ repo () |] (Unix.environment ()) in
  let run prog args = run_process ~timeout:60.0 ~cwd:dir ~env prog args in
  let str = Printf.sprintf "%S" in
  let check what status out err (r : result) =
    let msg = what ^ ": " ^ describe r in
    assert_equal ~msg ~printer:string_of_status (Exited status) r.status;
    assert_equal ~msg ~printer:str out r.out;
    assert_equal ~msg ~printer:str err (replace ~sub:dir ~by:"DIR" r.err)
  in
  let interpreted = run (bin_exe "interpreter") [ "main.forge" ] in
  let compiled = run (bin_exe "compile_forge") [ "main.forge"; file "main.exe" ] in
  let native status out err =
    assert_equal ~msg:(describe compiled) ~printer:string_of_status (Exited 0) compiled.status;
    check "native" status out err (run (file "main.exe") [])
  in
  match expected with
  | Prints out ->
      check "interpreter" 0 out "" interpreted;
      native 0 out ""
  | Stops (out, msg) ->
      let err = "error: " ^ msg ^ "\n" in
      (* Warnings are tested elsewhere. *)
      let errors s =
        String.split_on_char '\n' s
        |> List.filter (fun l -> not (String.starts_with ~prefix:"warning: " l))
        |> String.concat "\n"
      in
      check "interpreter" 1 out err { interpreted with err = errors interpreted.err };
      native 1 out err
  | Rejected msg ->
      check "interpreter" 1 "" ("error: " ^ msg ^ "\n") interpreted;
      check "compile_forge" 1 "" ("error: " ^ msg ^ "\n") compiled

let lines l = String.concat "\n" l ^ "\n"

let numbers =
  [
    case "integers have 64 bits"
      (lines
         [
           "let m = 4611686018427387903 * 2 + 1";
           "let () = println [4611686018427387903 + 1, m, m + 1, (m + 1) / -1, (m + 1) % -1]";
           "let () = println (case 3 do | 3 -> \"three\" | _ -> \"other\")";
         ])
      (Prints
         "[4611686018427387904, 9223372036854775807, -9223372036854775808, -9223372036854775808, 0]\nthree\n");
    case "a hash that overflows"
      (lines
         [
           "let rec h cs acc = case cs do | [] -> acc | c :: t -> h t ((acc + char_to_int c) * 1099511628211)";
           "let () = println (h (string_to_list \"hello world\") 1469598103934665603)";
         ])
      (Prints "-2239782475694821331\n");
    case "every operator but != is false on a NaN"
      (lines
         [
           "let n = 0.0 /. 0.0";
           "let () = println [n == 1.0, n == n, n < 1.0, n <= 1.0, n > 1.0, n >= 1.0, 1.0 < n, 1.0 <= n, 1.0 > n, 1.0 >= n]";
           "let () = println [n != 1.0, n != n, [n] != [n]]";
           "let () = println [[n] == [n], (n, 1) < (1.0, 2), (n, 1) > (1.0, 2), Some n == Some n]";
         ])
      (Prints
         "[false, false, false, false, false, false, false, false, false, false]\n\
          [true, true, true]\n\
          [false, false, false, false]\n");
    case "compare puts a NaN first"
      (lines
         [
           "let n = 0.0 /. 0.0";
           "let () = println (map (fn (a, b) -> compare a b) [(n, 1.0), (1.0, n), (n, n), (1.0, 2.0), (2.0, 1.0), (1.0, 1.0)])";
         ])
      (Prints "[LT, GT, EQ, LT, GT, EQ]\n");
    case "comparisons of other types"
      "let () = println [2.0 > 1.0, 2.0 >= 2.0, 1.0 >= 2.0, \"b\" > \"a\", \"a\" >= \"a\", [1, 2] > [1], (1, 2) >= (1, 3)]"
      (Prints "[true, true, false, true, true, true, false]\n");
    case "float_to_int saturates"
      "let () = println (map float_to_int [1e30, 0.0 -. 1e30, 0.0 /. 0.0, 2.9, 0.0 -. 2.9])"
      (Prints "[9223372036854775807, -9223372036854775808, 0, 2, -2]\n");
    case "str_to_int rejects what does not fit"
      "let () = println (map str_to_int [\"99999999999999999999\", \"9223372036854775807\", \"9223372036854775808\", \
       \"-9223372036854775808\", \"-9223372036854775809\", \"-0\", \"0012\", \"\", \"-\", \"1a\"])"
      (Prints
         "[None, Some 9223372036854775807, None, Some -9223372036854775808, None, Some 0, Some 12, None, None, None]\n");
    case "floats with an exponent"
      "let e3 = 4\nlet f x = x\nlet () = println [1.5e3, 1e20, 1.0e10, 2E-3, 1e+23]\nlet () = println ([1...3], f e3)"
      (Prints "[1500.0, 1e+20, 10000000000.0, 0.002, 1e+23]\n([1, 2, 3], 4)\n");
  ]

let values =
  [
    case "record fields are evaluated in source order"
      (lines
         [
           "let t s n = { print s; n }";
           "let r = {b: t \"B\" 1, a: t \"A\" \"x\", c: t \"C\" 2.5}";
           "let q = {r with c = t \"1\" 1.0, b = t \"2\" 9}";
           "let () = println (r.a, r.b, r.c)";
           "let () = println (q.a, q.b, q.c)";
         ])
      (Prints "BAC12(x, 1, 2.5)\n(x, 9, 1.0)\n");
    case "strings can hold a zero character"
      (lines
         [
           "let z = char_to_str (int_to_char 0)";
           "let s = \"a\" ^ z ^ \"b\"";
           "let () = println [str_length s, str_length \"x\\0y\", str_length \"\"]";
           "let () = println [s == \"a\\0b\", s == \"a\", s < \"a\", \"\" < z]";
           "let () = println (map char_to_int (string_to_list (s ^ str_slice s 1 5)))";
           "let () = println (case s do | \"a\" -> 1 | \"a\\0b\" -> 2 | _ -> 3)";
           "let () = print s";
         ])
      (Prints "[3, 3, 0]\n[true, false, false, true]\n[97, 0, 98, 0, 98]\n2\na\000b");
    case "a top-level let that cannot match" "let Some z = None\nlet () = println (z + 1)"
      (Stops ("", "main.forge:1: runtime error: no pattern matched"));
    case "a local let that cannot match"
      "let () = print \"go\\n\"\nlet f u = { let Some (x, y) = None in if x then y ^ \"a\" else \"b\" }\nlet () = println (f ())"
      (Stops ("go\n", "main.forge:2: runtime error: no pattern matched"));
    case "a polymorphic function bound by a pattern"
      (lines
         [
           "let (g, k) = (fn x -> x, 1)";
           "let () = println (g 3, g \"s\", g 2.5, k)";
           "let f u = { let (h, j) = (fn x -> x, []) in (h 1, h \"a\", 2 :: j, \"b\" :: j) }";
           "let () = println (f ())";
         ])
      (Prints "(3, s, 2.5, 1)\n(1, a, [2], [b])\n");
    case "a polymorphic function inside a constructor"
      (lines
         [
           "type W<a> = | W of (a -> a, Int)";
           "let mk n = W (fn x -> x, n)";
           "let W (h, n) = mk 4";
           "let () = println (h 3, h \"s\", n)";
         ])
      (Prints "(3, s, 4)\n");
    case "a polymorphic value is evaluated once"
      (lines
         [
           "let x = { print \"x\\n\"; [] }";
           "let () = println (1 :: x, \"a\" :: x)";
           "let unused = { print \"unused\\n\"; [] }";
           "let f u = { let y = { print \"y\\n\"; [] } in (1 :: y, \"a\" :: y) }";
           "let () = println (f ())";
           "let g b = if b then \"x\" :: x else x";
           "let () = println (g true, g false)";
         ])
      (Prints "x\n([1], [a])\nunused\ny\n([1], [a])\n([x], [])\n");
  ]

let recursion =
  let must_be_function x =
    Printf.sprintf
      "`let rec %s` uses its own value but is not a function (as in `let rec %s n = ...`)" x x
  in
  [
    case "let rec of a number" "let a = 1\nlet rec x = x + 1\nlet () = println x"
      (Rejected ("main.forge:2: " ^ must_be_function "x"));
    case "let rec of a list" "let rec xs = 1 :: xs" (Rejected ("main.forge:1: " ^ must_be_function "xs"));
    case "a local let rec of a number" "let a = 1\n\nlet f x = { let rec y = y + x in y }"
      (Rejected ("main.forge:3: " ^ must_be_function "y"));
    case "let rec of a value that does not use its name"
      "let rec x = map (fn x -> x + 1) [1, 2]\nlet f u = { let rec y = 5 in y + u }\nlet () = println (x, f 1)"
      (Prints "([2, 3], 6)\n");
    case "mutual recursion through a value" "let rec a = b 1 and b n = n"
      (Rejected ("main.forge:1: " ^ must_be_function "a"));
    case "let rec of functions, however written"
      (lines
         [
           "let rec f : Int -> Int = fn n -> if n == 0 then 0 else f (n - 1)";
           "let rec ev n = if n == 0 then true else od (n - 1) and od n = if n == 0 then false else ev (n - 1)";
           "let g u = { let rec h n = if n == 0 then \"done\" else h (n - 1) in h 5 }";
           "let () = println (f 3, ev 4, g ())";
         ])
      (Prints "(0, true, done)\n");
    case "endless recursion is reported" "let rec f n = n :: f (n + 1)\nlet () = println (f 0)"
      (Stops ("", "runtime error: stack overflow (too deep a recursion; FORGE_STACK_MB sets the stack size)"));
  ]

let trait_q = "trait Q<a> where\n  val q : a -> Int\n  val w : a -> Int\nend\n"

let declarations =
  [
    case "a type declared twice" "let a = 1\ntype T = | A\ntype T = | B"
      (Rejected "main.forge:3: type T is already defined");
    case "a constructor declared twice" "type T = | A | B | A"
      (Rejected "main.forge:1: constructor A appears twice in type T");
    case "types may share a constructor, and replace a type of the prelude"
      "type A = | X\ntype B = | X | Y\ntype Option<a> = | None | Some of a\nlet () = println (case Y do | X -> 1 | Y -> 2)"
      (Prints "2\n");
    case "a missing method" (trait_q ^ "impl Q for Int where\n  q x = x\nend")
      (Rejected "main.forge:5: impl of Q is missing method: w");
    case "an unknown method" (trait_q ^ "impl Q for Int where\n  zz x = x\nend")
      (Rejected "main.forge:5: impl of Q has unknown method: zz");
    case "an unknown trait" "let a = 1\nimpl Zed for Int where\n  q x = x\nend"
      (Rejected "main.forge:2: impl for unknown trait 'Zed' - declare the trait above this impl");
    case "a duplicate impl"
      "trait R<a> where\n  val r : a -> Int\nend\nimpl R for Int where\n  r x = x\nend\nimpl R for Int where\n  r x = x\nend"
      (Rejected "main.forge:7: duplicate impl of R for Int");
    case "a macro parameter whose kind is a keyword" "let a = 1\nmacro_rules! m where\n  ($x:type) => 1\nend"
      (Rejected
         "main.forge:2: `type` is not a kind of macro parameter in macro_rules! m: write $x:expr, :pat, :ty, :ident, \
          :literal or :tt");
    case "a macro parameter without a kind" "macro_rules! m where\n  ($x) => 1\nend"
      (Rejected
         "main.forge:1: macro parameter $x has no kind in macro_rules! m: write $x:expr, :pat, :ty, :ident, :literal \
          or :tt");
  ]

let modules =
  let import = "let a = 1\nimport \"lib\"\nlet () = println a" in
  [
    case "a trait method qualified by its module"
      (lines
         [
           "mod A where";
           "  trait N<a> where";
           "    val nm : a -> Int";
           "  end";
           "  impl N for Int where";
           "    nm x = x + 1";
           "  end";
           "  mod B where";
           "    let two = nm 1";
           "  end";
           "end";
           "let () = println (A.nm 1, map A.nm [1, 2], A.B.two, nm 5)";
         ])
      (Prints "(2, [2, 3], 2, 6)\n");
    case "a type error in an imported file"
      ~others:[ ("lib.forge", "let ok = 1\n\nlet lib_bad x = x + \"a\"\n") ]
      import
      (Rejected "DIR/lib.forge:3: type error in `lib_bad`: cannot match String with Int");
    case "a bad impl in an imported file"
      ~others:[ ("lib.forge", "let ok = 1\n" ^ trait_q ^ "impl Q for Int where\n  q x = x\nend\n") ]
      import
      (Rejected "DIR/lib.forge:6: impl of Q is missing method: w");
    case "a type error after an import"
      ~others:[ ("lib.forge", "let ok = 1\nlet ok2 = 2\nlet ok3 = 3\n") ]
      "import \"lib\"\nlet b = 1 + \"a\""
      (Rejected "main.forge:2: type error in `b`: cannot match String with Int");
    case "a type error inside a module" "let a = 1\nmod M where\n  let g = 1\n  let bad = 1 + \"x\"\nend"
      (Rejected "main.forge:4: type error in `M.bad`: cannot match String with Int");
  ]

let impls =
  let q = "trait Q<a> where\n  val q : a -> Int\n  val w : a -> a -> Int\nend\n" in
  [
    case "methods on lines of their own"
      (q ^ "impl Q for Int where\n  q x = x\n  w x y = x + y\nend\nlet () = println (q 1 + w 1 2)")
      (Prints "4\n");
    case "methods separated by commas"
      (q ^ "impl Q for Int where q x = x, w x y = x + y end\nlet () = println (q 1 + w 1 2)")
      (Prints "4\n");
    case "bodies over several lines, operators, patterns"
      (lines
         [
           "type T = | A | B of Int";
           q ^ "impl Q for T where";
           "  q x = case x do | A -> 0 | B n -> n";
           "  // between";
           "  w (B n) _ =";
           "    let k = 1 in";
           "    let f";
           "      x = x + k in";
           "    f n";
           "end";
           "trait Op<a> where";
           "  val (<+>) : a -> a -> a";
           "  val neg : a -> a";
           "end";
           "impl Op for Int where";
           "  neg x = {";
           "    let g y = 0 - y in";
           "    g x";
           "  }";
           "  (<+>) a b = a + b";
           "end";
           "let () = println (q (B 3) + w (B 1) A, 1 <+> neg 5)";
         ])
      (Prints "(5, -4)\n");
    case "an empty impl"
      "trait D<a> where\n  val d : a -> Int\n  let d x = 1\nend\nimpl D for Int where\nend\nlet () = println (d 5)"
      (Prints "1\n");
    case "an empty impl without defaults" (q ^ "impl Q for Int where end")
      (Rejected "main.forge:5: impl of Q is missing method: q");
  ]

let no_match = "runtime error: no pattern matched"
let by_zero = "runtime error: division by zero"

let error_lines =
  [
    case "a case" "let f x =\n  1 + (\n  case x do\n  | [] -> 1)\nlet () = println (f [])\nlet () = println (f [1])"
      (Stops
         ("2\n", "main.forge:3: " ^ no_match));
    case "two places in one function"
      "let f a b =\n  let Some x = a in\n  let Some y = b in\n  x + y\nlet () = println (f (Some 1) (Some 2))\nlet () = println (f (Some 1) None)"
      (Stops ("3\n", "main.forge:3: " ^ no_match));
    case "a parameter" "let one = 1\nlet f (Some x) = x\nlet () = println (f (Some one))\nlet () =\n  println (f None)"
      (Stops ("1\n", "main.forge:2: " ^ no_match));
    case "a top-level pattern" "let () = println 1\n\nlet (1, x) = (2, 3)" (Stops ("1\n", "main.forge:3: " ^ no_match));
    case "a division" "let f a b =\n  a\n  / b\nlet () = println (f 6 3)\nlet () = println (f 1 0)"
      (Stops ("2\n", "main.forge:3: " ^ by_zero));
    case "a remainder" "let f a =\n  1 + a % 0\nlet () = println (f 6)" (Stops ("", "main.forge:2: " ^ by_zero));
    case "a trait method"
      "trait Q<a> where\n  val q : a -> Int\nend\nimpl Q for Int where\n  q x =\n    1 / x\nend\nlet () = println (q 0)"
      (Stops ("", "main.forge:6: " ^ by_zero));
    case "a module" "mod M where\n  let f x =\n    1 / x\nend\nlet () = println (M.f 0)"
      (Stops ("", "main.forge:3: " ^ by_zero));
    case "a macro: the definition that uses it"
      "macro_rules! dv where\n  ($a:expr) => $a / 0\nend\nlet () = println 1\nlet () = println (dv!(3))"
      (Stops ("1\n", "main.forge:5: " ^ by_zero));
    case "an imported file"
      ~others:[ ("lib.forge", "let ok = 1\nlet inv x =\n  1 / x\n") ]
      "import \"lib\"\nlet () = println (inv 0)"
      (Stops ("", "DIR/lib.forge:3: " ^ by_zero));
    case "a function of the prelude" "let () = println (list_nth [1] 5)" (Stops ("", no_match ^ " in `list_nth`"));
    case "an operator as a function" "let () = println ((/) 1 0)" (Stops ("", by_zero ^ " in `/`"));
    case "an unknown escape in a string" "let a = 1\nlet s = \"a\\qb\""
      (Rejected "main.forge:2: unknown escape \\q (write \\\\ for a backslash)");
    case "an unknown escape in a character" "let c = '\\q'"
      (Rejected "main.forge:1: unknown escape \\q (write \\\\ for a backslash)");
  ]

let () =
  run_test_tt_main
    ("both back ends"
    >::: [
           "numbers" >::: numbers;
           "values" >::: values;
           "recursion" >::: recursion;
           "declarations" >::: declarations;
           "modules" >::: modules;
           "impls" >::: impls;
           "error lines" >::: error_lines;
         ])
