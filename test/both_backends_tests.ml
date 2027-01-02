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
  let run prog args = run_process ~timeout:60.0 ~cwd:dir prog args in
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
           "let () = println (A.nm 1, map A.nm [1, 2], A.B.two)";
           "use A";
           "let () = println (nm 5)";
         ])
      (Prints "(2, [2, 3], 2)\n6\n");
    case "a trait method of a module without its name"
      "mod A where\n  trait N<a> where\n    val nm : a -> Int\n  end\n  impl N for Int where nm x = x end\nend\nlet () = \
       println (nm 5)\n"
      (Rejected "main.forge:7: type error: Unbound variable: nm");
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

let groups =
  [
    case "a group of functions that needs an instance"
{|let rec f n x = if n == 0 then show x else g (n - 1) x and g n x = "g" ^ f n x
let () = println (f 2 1)
let () = println (f 2 "s")
|}
      (Prints {|gg1
ggs
|});
    case "annotations in a group"
{|let rec f (n : Int) : String = if n == 0 then "f" else show (g (n - 1)) and g (n : Int) : Int = if n == 0 then 7 else g (n - 1)
let () = println (f 3)
|}
      (Prints {|7
|});
    case "local groups that need an instance"
{|type rec Ex = | Num of Int | Add of (Ex, Ex) | Call of (String, List<Ex>)
impl Show for Ex where
  show e =
    let rec go e = case e do | Num n -> show n | Add (a, b) -> go a ^ " + " ^ go b | Call (f, xs) -> f ^ "(" ^ args xs ^ ")"
    and args xs = case xs do | [] -> "" | [x] -> go x | x :: r -> go x ^ ", " ^ args r in
    go e
end
let max_by f xs =
  let rec best m xs = case xs do | [] -> m | x :: r -> pick m x r
  and pick m x r = if compare (f x) (f m) == GT then best x r else best m r in
  best (list_head xs) xs
let () = println (Call ("f", [Num 1, Add (Num 2, Num 3)]), max_by str_length ["a", "ccc", "bb"], max_by (fn x -> 0 - x) [3, 1, 2])
|}
      (Prints {|(f(1, 2 + 3), ccc, 1)
|});
    case "a local group used at two types"
{|let f x =
  let rec g (n : Int) : String = if n == 0 then show x else h (n - 1)
  and h (n : Int) : String = g n in
  g 3
let () = println (f 1, f "a")
|}
      (Prints {|(1, a)
|});
    case "annotations in a local group"
{|let f x =
  let rec g (n : Int) : Int = "a"
  and h (n : Int) : String = "b" in
  h 3
let () = println (f 1)
|}
      (Rejected {|main.forge:1: type error in `f`: cannot match String with Int|});
  ]

let patterns =
  [
    case "lists, alternatives and guards"
{|type T = | A of Int | B of Int | C of (Int, T)
let f xs = case xs do
  | [] -> "none"
  | [x] when x > 9 -> "one big"
  | [x] -> "one " ^ show x
  | [1, y] | [y, 1] -> "with 1: " ^ show y
  | [_, _] | [_, _, _] -> "2-3"
  | _ -> "many"
let () = println (map f [[], [10], [3], [1, 5], [6, 1], [2, 2], [1, 2, 3], [1, 2, 3, 4]])
let g t = case t do
  | A n | B n when n < 0 -> { println "neg"; 0 - n }
  | A (1 | 2) -> 12
  | C ((3 | 4), (A z | B z)) -> z
  | A n | B n -> n
  | C (n, t) when (case t do | C _ -> true | _ -> false) -> n
  | C _ -> -1
let () = println (map g [A (-5), B (-6), A 1, A 2, A 7, C (3, B 8), C (5, A 1), C (9, C (1, A 2))])
let h (x, y) = case (x, y) do | (true, _) | (_, true) -> "or" | _ -> "nor"
let () = println (h (true, false), h (false, true), h (false, false))
let poly o = case o do | Some x when true -> [x] | _ -> []
let () = println (poly (Some 1), poly (Some "a"))
let rec count n acc = case n do | 0 -> acc | n when n % 2 == 0 -> count (n - 1) (acc + 1) | _ -> count (n - 1) acc
let () = println (count 1000000 0)
let k r = case r do | { a: 1 | 2, b } -> b | { a, b } when a > b -> a | { a, b } -> a + b
let () = println (k { a: 1, b: 5 }, k { a: 9, b: 5 }, k { a: 3, b: 5 })
let [p, q] = [1, 2]
let () = println (p + q)
|}
      (Prints {|[none, one big, one 3, with 1: 5, with 1: 6, 2-3, 2-3, many]
neg
neg
[5, 6, 12, 12, 7, 8, -1, 9]
(or, or, nor)
([1], [a])
500000
(5, 9, 8)
3
|});
    case "a guard in a module, and in a macro"
{|mod M where
  type T = | P of Int | Q of Int
  let lim = 3
  let f t = case t do | P n | Q n when n > lim -> n | P _ | Q _ -> 0
end
let () = println (M.f (M.P 4), M.f (M.Q 1), (case M.P 1 do | M.P n | M.Q n -> n))
macro_rules! m where ($x:expr) => case $x do | [a, b] when a == b -> 1 | _ -> 0 end
let () = println (m!([1, 1]), m!([1, 2]))
|}
      (Prints {|(4, 0, 1)
(1, 0)
|});
    case "no arm left after a guard"
      "let f x = case x do | n when n > 0 -> n\nlet () = println (f 1)\nlet () = println (f 0)"
      (Stops ("1\n", "main.forge:1: runtime error: no pattern matched"));
    case "alternatives bind the same variables" "let f x = case x do | (Some n | None) -> 0"
      (Rejected "main.forge:1: the alternatives of a pattern must bind the same variables");
    case "alternatives outside case" "let f (1 | 2) = 0"
      (Rejected "main.forge:1: `|` in a pattern is only allowed in the arms of a `case`");
    case "a guard is a boolean" "let f x = case x do | n when 3 -> n"
      (Rejected "main.forge:1: type error in `f`: cannot match Int with Bool");
  ]

let deriving =
  [
    case "sum types and records"
{|type Shape = | Circle of Int | Rect of (Int, Int) | Empty deriving Show
type rec Tree<a> =
  | Leaf
  | Node of (Tree<a>, a, Tree<a>)
  deriving Show
type P = { name: String, age: Int } deriving Show
type Q<a> = { v: a, w: List<Int> } deriving Show
type W = | W of Shape | O of Option<Shape> | S of String | F of Float | N of Int | T of Tree<Int> | R of P | L of List<Shape> deriving Show
let () = println [Circle 1, Rect (1, -2), Empty]
let () = println (Node (Leaf, "x", Node (Leaf, "y", Leaf)))
let () = println { name: "ann", age: 3 }
let () = println { v: Some 1, w: [1] }
let () = println [W (Circle 1), W Empty, W (Rect (1, 2)), O (Some (Circle 2)), O None, S "a b", F 1.5]
let () = println [N (-1), T Leaf, T (Node (Leaf, 1, Leaf)), R { name: "b", age: 1 }, L [Empty, Circle 3]]
|}
      (Prints {|[Circle 1, Rect (1, -2), Empty]
Node (Leaf, x, Node (Leaf, y, Leaf))
{ name: ann, age: 3 }
{ v: Some 1, w: [1] }
[W (Circle 1), W Empty, W (Rect (1, 2)), O (Some (Circle 2)), O None, S a b, F 1.5]
[N -1, T Leaf, T (Node (Leaf, 1, Leaf)), R { name: b, age: 1 }, L [Empty, Circle 3]]
|});
    case "types that need each other"
{|type rec Expr = | Num of Int | Bin of (Expr, String, Expr) | Block of List<Stmt> | Call of (String, Option<Expr>)
and Stmt = | Let of (String, Expr) | Ret of Expr | If of { cond: Expr, thens: List<Stmt> } | Pair of ((Int, Expr), Bool) | Skip
deriving Show
let () = println (Block [Let ("x", Num 1), Ret (Bin (Num 1, "+", Num 2)), If { cond: Num 1, thens: [Skip] }, Pair ((1, Num 2), true)])
let () = println [Call ("f", Some (Num 1)), Call ("g", None), Block []]
let () = println (Ret (Num 3))
|}
      (Prints {|Block [Let (x, Num 1), Ret (Bin (Num 1, +, Num 2)), If { cond: Num 1, thens: [Skip] }, Pair ((1, Num 2), true)]
[Call (f, Some (Num 1)), Call (g, None), Block []]
Ret (Num 3)
|});
    case "a group with a record"
{|type rec Value = | Int_ of Int | Clo of Lam and Lam = { env: List<Value>, name: String } deriving Show
let () = println (Clo { env: [Int_ 1, Clo { env: [], name: "g" }], name: "f" })
|}
      (Prints {|Clo { env: [Int_ 1, Clo { env: [], name: g }], name: f }
|});
    case "a generic group"
{|type rec A<x> = | A0 | A1 of (x, B<x>) and B<x> = | B0 of x | B1 of A<x> deriving Show
let () = println (A1 (1, B1 (A1 (2, B0 3))))
|}
      (Prints {|A1 (1, B1 (A1 (2, B0 3)))
|});
    case "in a module"
{|mod M where
  type T = | X of Int | Y deriving Show
  let show_all ts = map show ts
end
let () = println (M.show_all [M.X 1, M.Y], M.X 2)
type U = | U of M.T deriving Show
let () = println (U (M.X 1))
|}
      (Prints {|([X 1, Y], X 2)
U (X 1)
|});
    case "only some traits" "type T = | X deriving Num" (Rejected "main.forge:1: only `Show`, `Eq` and `Ord` can be derived");
    case "a function inside" "type T = | X of (Int -> Int)\n  deriving Show"
      (Rejected "main.forge:2: type error in an impl of Show: No instance `Show` for type Int -> Int");
    case "an alias" "type T = Int deriving Show"
      (Rejected "main.forge:1: `deriving Show` is for types with constructors and for records");
    case "the word is not reserved"
{|let deriving = 1
let () = println (deriving + 1)
|}
      (Prints {|2
|});
  ]

let library =
  [
    case "trait methods named like functions of the prelude"
{|trait T<a> where
  val sort_by : a -> Int
  val fold_left : a -> Int
end
impl T for Int where
  sort_by x = x
  fold_left x = x + 1
end
let () = println (sort_by 5, fold_left 1, sort [3, 1, 2])
|}
      (Prints "(5, 2, [1, 2, 3])\n");
    case "trait methods named like built-in functions"
{|trait T<a> where
  val print : a -> Int
  val list_length : a -> Int
end
impl T for Int where
  print x = x
  list_length x = x
end
let () = println (print 5, list_length 6, "x", join "," ["a", "b", "c"])
|}
      (Prints "(5, 6, x, a,b,c)\n");
    case "lists, strings and maps"
{|let () = println (map str_to_float ["1", "-2.5e3", "1.", ".5", "1e", "abc", "", "-", "1.5 "])
let () = println (reverse [1,2,3], sum [1,2,3], concat [[1],[2,3]], take 2 [1,2,3], drop 2 [1,2,3])
let () = println (zip [1,2] ["a","b","c"], enumerate ['x','y'], sort [3,1,2,1])
let () = println (sort_by (fn a -> fn b -> compare b a) [3,1,2])
let () = println (split "," "a,b,,c", join "-" ["a","b","c"], words "  the cat\n sat ")
let () = println (trim "  x y ", to_upper "abC")
let () = println (replace "a" "bb" "banana", lines "x\ny\n")
let () = println (find (fn x -> x > 1) [1,2,3], contains 2 [1,2])
let () = println (any (fn x -> x > 5) [1], all (fn x -> x > 0) [1], maximum [1,4,2])
let () = println (abs (-3), min 2 1)
let m = Map.from_list [(3, "c"), (1, "a"), (2, "b")]
let () = println m
let () = println (Map.get 2 m, Map.get 9 m, Map.size m, Map.keys m)
let () = println (Map.remove 2 m, Map.has 1 m)
let big = reduce_left (fn m -> fn i -> Map.insert (i * 7919 % 10007) i m) Map.empty [1...5000]
let () = println (Map.size big, Map.height big, sum (Map.values big))
let small = reduce_left (fn m -> fn i -> Map.remove (i * 7919 % 10007) m) big [1...4990]
let () = println (Map.size small, Map.height small, Map.keys small)
let () = println (list_length (sort [i * 7919 % 100003 | i <- [1...20000]]))
|}
      (Prints {|[Some 1.0, Some -2500.0, Some 1.0, None, None, None, None, None, None]
([3, 2, 1], 6, [1, 2, 3], [1, 2], [3])
([(1, a), (2, b)], [(0, x), (1, y)], [1, 1, 2, 3])
[3, 2, 1]
([a, b, , c], a-b-c, [the, cat, sat])
(x y, ABC)
(bbbnbbnbb, [x, y])
(Some 2, true)
(false, true, Some 4)
(3, 1)
{1: a, 2: b, 3: c}
(Some b, None, 3, [1, 2, 3])
({1: a, 3: c}, true)
(5000, 16, 12502500)
(10, 4, [1477, 1910, 3565, 3998, 5653, 6086, 7308, 7741, 9396, 9829])
20000
|});
    case "a program's own Map type"
{|type rec Map<k, v> = | Leaf | Node of (Map<k, v>, k, v, Map<k, v>)
let rec size m = case m do | Leaf -> 0 | Node (l, _, _, r) -> size l + 1 + size r
let () = println (size (Node (Leaf, 1, "a", Leaf)))
impl Show for Map<k, v> requires Show<k> where
  show m = case m do | Leaf -> "L" | Node (_, k, _, _) -> show k
end
let () = println (Node (Leaf, 1, "a", Leaf))
|}
      (Prints {|1
1
|});
    case "a program's own module Map"
{|mod Map where
  let max a b = 7
  let insert k m = k :: m
end
let () = println (Map.insert 1 [2], Map.max 1 2, max 1 2)
|}
      (Prints {|([1, 2], 7, 2)
|});
    case "use Map"
{|use Map
let () = println (get 1 (insert 1 "a" empty))
let () = println (map (fn x -> x + 1) [1])
|}
      (Prints {|Some a
[2]
|});
    case "opened names go before the prelude's"
{|mod A where
  let take a = a + 1
  let reverse = "r"
end
use A
let () = println (take 3, reverse)
let sort x = x * 2
let () = println (sort 4)
let sum = 5
let () = println (sum + 1)
|}
      (Prints {|(4, r)
8
6
|});
    case "names and record fields of the prelude"
{|let abs x = if x < 0 then "neg" else "pos"
let () = println (abs (-1), Map.to_list (Map.insert (-1) 2 Map.empty))
let max = 3
let max_ m = max + m
let () = println (max_ 1, Map.size (Map.from_list [(1,1),(2,2),(3,3)]))
let l = { map: 1, size: 2 }
let () = println (l.size)
|}
      (Prints {|(neg, [(-1, 2)])
(4, 3)
2
|});
    case "files" "let () = println (write_file \"t.txt\" \"a\\nb\\n\", append_file \"t.txt\" \"c\", read_file \"t.txt\")\nlet () = println (read_file \"no/file\" == None, write_file \"no/file\" \"x\")"
      (Prints "(true, true, Some a\nb\nc)\n(true, false)\n");
    case "Show puts brackets around arguments"
{|type P<a> = | Box of a | Pair of (Option<a>, String) deriving Show
let () = println (Some (Some 1), Some (Box (Some 2)), Some [Some 1], Some (-1), Some "a b")
let () = println (Pair (Some (Box 1), "a b"))
let () = println (Some (Some (Some (1, 2))))
|}
      (Prints {|(Some (Some 1), Some (Box (Some 2)), Some [Some 1], Some -1, Some a b)
Pair (Some (Box 1), a b)
Some (Some (Some (1, 2)))
|});
    case "commands"
{|let () = {
  print "before ";
  println (run_command "echo" ["a b", "$HOME", "", "*"]);
  println (run_command "sh" ["-c", "exit 3"], run_command "no-such-program" [], run_command "" []);
  println (run_command "sh" ["-c", "kill -9 $$"], run_command "/tmp" []);
  println (map (run_command "true") [[], ["x"]], run_command "a\0b" [])
}
|}
      (Prints {|before a b $HOME  *
0
(3, 127, 127)
(137, 127)
([0, 0], 127)
|});
  ]

(* Arrays: flat in memory, with elements of any size. *)
let arrays =
  [
    case "every kind of element"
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
|}
      (Prints {|Array [0, 10, 0, 0, 7]
(5, 10)
(Array [1, 2, 0], >xyy, [x, yy, ])
Array [(0, true, 0.0, s0), (1, false, 1.0, s1), (9, false, 1.5, new), (3, false, 3.0, s3), (4, true, 4.0, s4)]
Array [(1, true), (5, true), (3, true)]
Array [false, false, false, true, false, false]
(false, true, false)
Array [(), (), ()]
3
(11, 20)
Array [Array [0, 0], Array [0, 5], Array [0, 0]]
(0, 1, [Array [], Array [q]], Some (Array [Some 2]))
(false, true, true, true, true)
[Box (Array [1, 1]), Two (Array [], 3), Two (Array [a], 3)]
Array [4, 0]
1
2
(z, [0, 10, 7], [Array [], Array [1], Array [2]], Array [])
(true, true)
|});
    case "a type of the program with this name"
{|type Array<a> = | Arr of a | Many of [a] deriving Show
let () = println (Arr 1, Many [2] == Many [2], Arr 1 < Arr 2)
|}
      (Prints "(Arr 1, true, true)\n");
    case "one type: made without its type"
{|let a = Array.make 3 None
let () = { Array.set a 0 (Some 1); Array.set a 1 (Some "x") }
|}
      (Rejected {|main.forge:1: type error in `a`: the type Array<Option<a>> is not fully known, and a definition that makes a reference or an array needs one type: annotate it, as in `let (r : Ref<[Int]>) = ref []`, or give it a parameter|});
    case "one type: in a block"
{|let () = { let a = Array.make 1 []; Array.set a 0 [1]; println (map (fn s -> s ^ "x") (Array.get a 0)) }
|}
      (Rejected {|main.forge:1: type error: cannot match Int with String|});
    case "past the end"
{|let () = println "before"
let () = println (Array.get (Array.make 3 0) 3)
|}
      (Stops ("before\n", "main.forge:2: runtime error: no index 3 in an array of length 3"));
    case "before the start"
{|let () = println "before"
let () = println (Array.get (Array.make 3 0) (0 - 1))
|}
      (Stops ("before\n", "main.forge:2: runtime error: no index -1 in an array of length 3"));
    case "of an empty array"
{|let () = println "before"
let () = println (1 + Array.get Array.empty 0)
|}
      (Stops ("before\n", "main.forge:2: runtime error: no index 0 in an array of length 0"));
    case "set past the end"
{|let () = println "before"
let () = println (Array.set (Array.make 2 ()) 5 ())
|}
      (Stops ("before\n", "main.forge:2: runtime error: no index 5 in an array of length 2"));
    case "a negative length"
{|let () = println "before"
let () = println (Array.make (0 - 2) 1)
|}
      (Stops ("before\n", "runtime error: an array cannot have the length -2"));
    case "a negative length, computed"
{|let () = println "before"
let () = println (Array.init (0 - 2) (fn i -> i))
|}
      (Stops ("before\n", "runtime error: an array cannot have the length -2"));
    case "used at several types, and matched"
{|let (r : Array<Option<Int>>) = Array.make 2 None
let () = { Array.set r 0 (Some 3); println (r, Array.get r 0); println (Array.map (fn o -> with_default 0 o) r) }
let lengths xs = map (fn x -> Array.length (Array.make 2 x)) xs
let () = println (lengths [1], lengths ["s"], Array.from_list ["a"] == Array.from_list ["b"])
let f xs = case xs do | Array__ -> "empty"
let () = println (f Array.empty)
let () = println (f (Array.make 1 1))
|}
      (Stops ("(Array [Some 3, None], Some 3)\nArray [3, 0]\n([2], [2], false)\nempty\n", "main.forge:5: runtime error: no pattern matched"));
  ]

(* Sets, random numbers and the system; and maps, compared by their entries. *)
let more_library =
  [
    case "sets, maps, sorting and random numbers"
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
|}
      (Prints {|(Set [1, 2, 3], 3, true, false, [1, 3])
(Set [1, 2, 3, 5], Set [2, 3], Set [1], true, false)
(true, false, true, true, 10)
(true, false, false, false)
(true, false)
(true, true, true, EQ)
(true, true, Set [Set [], Set [p, q]])
Array [1, 2, 3]
Array [3, 2, 1]
Array [(1, b), (1, d), (2, a), (2, c)]
([6, 45, 29, 82, 25, 31, 62, 54, 2, 87], 0.20490183179877552, [9, 7, 6, 3, 5, 2, 1, 10, 8, 4], Some a, None)
(817656034014462257, 0, [x])
|});
    case "folders, variables and the clock"
{|let () = println (run_command "mkdir" ["-p", "d/empty"], map (fn n -> write_file ("d/" ^ n) "") ["b", "a", ".h", "Z"])
let () = println (list_dir "d", list_dir "d/empty", list_dir "nope", list_dir "main.forge", list_dir "")
let () = println (get_env "HOME" != None, get_env "FORGE_HAS_NO_SUCH_NAME", get_env "A=B", get_env "")
let xs = Array.from_list [3, 2, 1]
let t0 = now ()
let () = println (t0 > 1700000000.0, now () >= t0)
let g = Array.get
let put = Array.set
let () = { let u = Array.make 2 "s"; put u 0 "t"; put xs 1 9; println (g xs 1, g u 0, map (Array.get xs) [0, 1]) }
|}
      (Prints {|(0, [true, true, true, true])
(Some [.h, Z, a, b, empty], Some [], None, None, None)
(true, None, None, None)
(true, true)
(9, t, [3, 9])
|});
    case "another module Array"
{|mod Array where
  let get a b = a + b
end
let () = println (Array.get 1 2)
|}
      (Prints "3\n");
    case "an index, with its line"
{|let xs = Array.make 2 0

let f i =
  let a = 1 in
  a +
    Array.get xs i
let () = println (f 1)
let () = println (f 7)
|}
      (Stops ({|1
|}, "main.forge:6: runtime error: no index 7 in an array of length 2"));
    case "an index, in a longer block"
{|let xs = Array.make 2 0
let () = {
  println 1;
  Array.set xs
    9 5
}
|}
      (Stops ({|1
|}, "main.forge:4: runtime error: no index 9 in an array of length 2"));
    case "an index, in a macro"
{|macro_rules! at where
  ($a:expr, $i:expr) => Array.get $a $i
end
let () = println 1
let () = println (at!(Array.make 1 1, 3))
|}
      (Stops ({|1
|}, "main.forge:5: runtime error: no index 3 in an array of length 1"));
    case "an index, after use"
{|use Array
let xs = Array.make 2 0
let () = println (get xs 5)
|}
      (Stops ({||}, "runtime error: no index 5 in an array of length 2"));
    case "a random number below nothing"
{|let () = println "x"
let () = println (Random.int 0)
|}
      (Stops ({|x
|}, "runtime error: Random.int needs a number above 0, not 0"));
  ]

let references =
  [
    case "counters, closures and every kind of contents"
{|let counter = ref 0
let next () = { counter := !counter + 1; !counter }
let () = println (next (), next (), next ())
let () = println (!counter, counter, ref (Some "x"), ref counter)
let make n = { let c = ref n; fn k -> { c := !c + k; !c } }
let f = make 10
let g = make 100
let () = { let _ = f 1; let _ = g 1; println (f 1, g 1) }
let sum xs = { let t = ref 0; let rec go l = case l do | [] -> () | x :: r -> { t := !t + x; go r }; go xs; !t }
let () = println (sum [1 ... 1000])
let () = { let r = ref []; r := 1 :: !r; r := 2 :: !r; println !r }
let bools = ref true
let () = { bools := false; println (!bools, not !bools); let u = ref (); u := (); println (!u, u) }
let t = ref (1, "a", true)
let () = { t := (2, "b", false); println !t; let fl = ref 1.5; fl := !fl *. 2.0; println !fl }
let fr = ref (fn x -> x + 1)
let () = { println ((!fr) 1); let old = !fr; fr := (fn x -> old x * 2); println (!fr 5) }
let (r : Ref<[String]>) = ref []
let push x = r := x :: !r
let () = { push "a"; push "b"; println !r; if list_length !r == 2 then r := [] else (); println !r }
|}
      (Prints {|(1, 2, 3)
(3, ref 3, ref (Some x), ref (ref 3))
(12, 102)
500500
[2, 1]
(false, true)
((), ref ())
(2, b, false)
3.0
2
12
[b, a]
[]
|});
    case "in records and in each other, shared, compared"
{|type State = {count : Ref<Int>, names : Ref<List<String>>}
type rec Node = | Leaf | Node of (Ref<Node>, Int)
let (s : State) = {count : ref 0, names : ref []}
let add n = { s.names := n :: !(s.names); s.count := !(s.count) + 1 }
let () = { add "x"; add "y"; println (!(s.names), !(s.count)) }
let link = ref Leaf
let n = Node (link, 1)
let () = { link := Node (ref Leaf, 2); println (case n do | Node (l, _) -> (case !l do | Node (_, k) -> k | Leaf -> 0) | Leaf -> -1) }
let () = println (ref 1 == ref 1, ref 1 == ref 2, ref 1 < ref 2, link == link)
let bump r = r := !r + 1
let () = { let a = ref 1; let b = a; bump b; bump a; println (a, b, !a) }
let () = { let xs = map ref [1, 2, 3]; let _ = map (fn r -> r := !r * 10) xs; println (map (!) xs); println xs }
let () = { let nested = ref (ref 1); !nested := 5; println !(!nested); println !!nested }
let x = ref 0
let rec loop n = if n == 0 then () else { x := !x + n; loop (n - 1) }
let () = { loop 1000000; println !x }
let swap (a : Ref<a>) (b : Ref<a>) : Unit = { let t = !a; a := !b; b := t }
let () = { let a = ref "p" ; let b = ref "q"; swap a b; println (!a, !b); println (1 != 2) }
let () = case !x do | 0 -> println "zero" | n when n > 5 -> x := 5 | _ -> x := 7
let () = println !x
|}
      (Prints {|([y, x], 2)
2
(true, false, true, true)
(ref 3, ref 3, 3)
[10, 20, 30]
[ref 10, ref 20, ref 30]
5
5
500000500000
(q, p)
true
5
|});
    case "macros, patterns, deriving Show and generic functions"
{|macro_rules! twice where
  ($e:expr) => ($e) + ($e)
end
let r = ref 4
let () = println (twice!(!r), twice!(1))
let () = println (!r + !r, [!r, !r], (fn x -> !x) r)
let id x = x
let () = { let make = fn u -> ref []; let a = make (); a := [1]; let b = make (); b := ["s"]; println (!a, !b) }
let pair x = (ref x, ref x)
let () = { let (a, b) = pair 1; a := 2; println (a, b) }
type T = | A of Ref<Int> | B of (Ref<String>, Int) deriving Show
let () = println [A r, B (ref "z z", 2)]
let ident = (fn x -> x)
let comp = fn f -> fn g -> fn x -> f (g x)
let both = comp ident ident
let () = println (id 1, id "s", comp ident ident 2, comp ident ident "q")
|}
      (Prints {|(8, 2)
(8, [4, 4], 4)
([1], [s])
(ref 2, ref 1)
[A (ref 4), B (ref z z, 2)]
(1, s, 2, q)
|});
    case "traits, strings and evaluation order"
{|let show_ref r = "<" ^ show !r ^ ">"
let () = println (show_ref (ref 1) ^ show_ref (ref [Some "a"]))
let log = ref ""
let note s v = { log := !log ^ s; v }
let () = { println (note "a" 1 + note "b" 2, [note "c" 3, note "d" 4]); println !log }
let fresh = { let c = ref 0; fn () -> { c := !c + 1; "t" ^ show !c } }
let () = println (fresh (), fresh ())
trait Reset<a> where val reset : a -> Unit end
impl Reset for Ref<Int> where reset r = r := 0 end
let () = { let a = ref 5; reset a; println a }
let (m : Ref<Map<String, Int>>) = ref Map.empty
let () = { m := Map.insert "k" 1 !m; println (Map.get "k" !m) }
|}
      (Prints {|<1><[Some a]>
(3, [3, 4])
abcd
(t1, t2)
ref 0
Some 1
|});
    case "a map, and a program's own type Ref"
{|let m = ref (Map.insert "z" 0 Map.empty)
let () = { m := Map.insert "k" 1 !m; println !m }
type Ref<a> = | Mine of a
let () = { let r = ref 3; r := 4; println !r; println (case Mine 2 do | Mine x -> x) }
|}
      (Prints {|{k: 1, z: 0}
4
2
|});
    case "ref is not reserved"
{|type C<a> = | Cell of a
let ref = 3
let () = println (ref + 1)
let f x = !x
let () = println (map (fn r -> !r) [])
|}
      (Prints {|4
[]
|});
    case "one type: at the top level"
{|let r = ref []
let () = { r := [1]; println (map (fn s -> s ^ "a") !r) }
|}
      (Rejected {|main.forge:1: type error in `r`: the type Ref<List<a>> is not fully known, and a definition that makes a reference or an array needs one type: annotate it, as in `let (r : Ref<[Int]>) = ref []`, or give it a parameter|});
    case "one type: in a function"
{|let () = { let r = ref []; r := [1]; println (map (fn s -> s ^ "a") !r) }
|}
      (Rejected {|main.forge:1: type error: cannot match Int with String|});
    case "one type: made by a function"
{|let mk u = ref []
let r = mk ()
let () = r := [1]
|}
      (Rejected {|main.forge:2: type error in `r`: the type Ref<List<a>> is not fully known, and a definition that makes a reference or an array needs one type: annotate it, as in `let (r : Ref<[Int]>) = ref []`, or give it a parameter|});
    case "one type: hidden in closures"
{|let cell u = { let r = ref None; (fn x -> r := Some x, fn v -> !r) }
let () = { let (set, get) = cell (); set 1; println (case get () do | Some s -> s ^ "x" | None -> "") }
|}
      (Rejected {|main.forge:2: type error: cannot match Int with String|});
    case "one type: made by an instance"
{|trait Make<a> where val make : Unit -> a end
type Cell<a> = | Cell of (a -> Unit, Unit -> Option<a>)
let mk u = make u
impl Make for Cell<b> where make u = { let r = ref None; Cell (fn x -> r := Some x, fn v -> !r) } end
let () = { let c : Cell<List<a>> = mk (); case c do | Cell (set, get) -> { set [1]; println (case get () do | Some [s] -> s ^ "x" | _ -> "") } }
|}
      (Rejected {|main.forge:5: type error: cannot match Int with String|});
    case "one type: assigning another type"
{|let r = ref 1
let () = r := "a"
|}
      (Rejected {|main.forge:2: type error: cannot match Int with String|});
    case "one type: made by a partial application"
{|let make_any = (fn f -> f) ref
let a = make_any []
|}
      (Rejected {|main.forge:1: type error in `make_any`: the type a -> Ref<a> is not fully known, and a definition that makes a reference or an array needs one type: annotate it, as in `let (r : Ref<[Int]>) = ref []`, or give it a parameter|});
    case "one type: made by a function from a list"
{|let () = { let mk = { let h = [ref]; list_head h }; let r = mk []; r := [1]; println (!r == ["a"]) }
|}
      (Rejected {|main.forge:1: type error: cannot match String with Int|});
    case "one type: not a reference"
{|let () = { let x = 1; x := 2 }
|}
      (Rejected {|main.forge:1: type error: cannot match Ref<a> with Int|});
    case "one type: made by a function from a pattern"
{|let () = { let r = case Some ref do | Some f -> f [] | None -> ref []; r := [1]; r := ["a"] }
|}
      (Rejected {|main.forge:1: type error: cannot match String with Int|});
    case "one type: made by a module's function"
{|mod Cells where
  let make x = ref x
end
let () = { let r = Cells.make []; r := [1]; println (map (fn s -> s ^ "a") !r) }
|}
      (Rejected {|main.forge:4: type error: cannot match Int with String|});
    case "one type: made by a record's function"
{|type H = { v : Int }
let box = { make: fn x -> ref x }
let () = { let r = (box.make) []; r := [1]; println (map (fn s -> s ^ "a") !r) }
|}
      (Rejected {|main.forge:3: type error: cannot match Int with String|});
    case "one type: made by a macro"
{|macro_rules! cell where
  ($e:expr) => ref $e
end
let () = { let r = cell!([]); r := [1]; println (map (fn s -> s ^ "a") !r) }
|}
      (Rejected {|main.forge:4: type error: cannot match Int with String|});
    case "one type: only what makes references is restricted"
{|let compose f g = fn x -> f (g x)
let twice = compose (fn x -> x) (fn x -> x)
let deref_all = map (!)
let () = println (twice 1, twice "a", deref_all [ref 1], deref_all [ref "b"])
let show_all = map show
let c = ref 0
let pairs = map (fn x -> (x, !c))
let () = println (pairs [1], pairs ["s"])
let mk = fn x -> ref x
let () = { let a = mk 1; let b = mk "s"; println (a, b, show_all [1]) }
|}
      (Prints {|(1, a, [1], [b])
([(1, 0)], [(s, 0)])
(ref 1, ref s, [1])
|});
  ]

let missing_semicolons =
  [
    case "in a function" "let f () =\n  println \"a\"\n  println \"b\""
      (Rejected
         "main.forge:1: type error in `f`: cannot match Unit with (a -> Unit) -> String -> b\n\
         \  hint: line 3 is read as more arguments for line 2: put `;` between them, inside `{ }`");
    case "at the top level" "let main () = println \"a\"\nmain ()"
      (Rejected
         "main.forge:1: type error in `main`: Unbound variable: main\n\
         \  hint: line 2 is read as part of this definition: at the top level, write `let () = ...` to run something");
    case "before an if" "let f x =\n  println x\n  if x > 1 then println \"b\" else ()"
      (Rejected
         "main.forge:3: syntax error near `if` (to do one thing and then another, put `;` between them, inside `{ }`)");
    case "other type errors have no hint" "let f x = x + \"a\"\nlet g =\n  println 1\n  println 2"
      (Rejected "main.forge:1: type error in `f`: cannot match String with Int");
  ]

let names =
  [
    case "operators of a module"
      (lines
         [ "mod M where"; "  let (+++) a b = a + b"; "  let (<+>) a b = a * b"; "  let (***) a b = a - b";
           "  let x = 1 +++ 5 *** 3 <+> 2"; "end"; "use M"; "let f (+++) = 1 +++ 2";
           "let () = println (show (M.x, 1 +++ 2, f (fn x -> fn y -> x * 10)))" ])
      (Prints "(6, 3, 10)\n");
    case "a local name in a method"
      (lines
         [ "trait T<a> where"; "  val one : a -> [Int]"; "  val two : a -> Int"; "  val three : a -> Int"; "end";
           "impl T for Int where"; "  one x = [two + 1 | two <- [x, 10], two > 5]"; "  two x = x";
           "  three x = { let two = 3; two + x }"; "end"; "let () = println (show (one 5, three 5))" ])
      (Prints "([11], 8)\n");
    case "underscores with types"
      (lines [ "let h ((_ : Int), (_ : String)) = 1"; "let () = println (h (1, \"a\"))" ])
      (Prints "1\n");
    case "a constructor of two types"
      (lines
         [ "type A = | Named of (String, Int) | Other"; "let f x = case x do | Named (n, _) -> n | Other -> \"other\"";
           "let a = Named (\"a\", 1)"; "type B = | Zero | Other | Named of String";
           "let g x = case x do | Named n -> n | Zero -> \"zero\" | Other -> \"OTHER\"";
           "let () = println (f a ^ g (Named \"b\") ^ g Other)" ])
      (Prints "abOTHER\n");
    case "a type with the name of one of the prelude's"
      (lines
         [ "type Option<a> = | Some of a | None"; "let () = println (Some 3, find (fn x -> x > 1) [1, 2], Some 1 < None)" ])
      (Prints "(Some 3, Some 2, true)\n");
  ]

(* What the checker once let through, or refused, wrongly. *)
let types =
  let show e = "let () = println (show " ^ e ^ ")" in
  let ok name program out = case name (lines program) (Prints (out ^ "\n")) in
  let bad name program error = case name (lines program) (Rejected ("main.forge:" ^ error)) in
  let box = [ "trait Box<f> where"; "  val open_it : f<Int> -> Int"; "end" ] in
  [
    ok "a constraint is for its own variable" [ "let f [Show a] (x : a) = show x ^ show 1"; "let () = println (f \"s\")" ] "s1";
    bad "a constraint names a trait" [ "let f [Nope a] (x : a) = x" ] "1: type error in `f`: unknown trait: Nope";
    ok "the result type of a local function" [ "let g () = let f x : Int -> Int = fn y -> x + y in f 1 2"; show "(g ())" ] "3";
    ok "a generator with the name of its list" [ "let f x = [x | x <- x]"; show "(f [1, 2])" ] "[1, 2]";
    bad "a generator does not see its own names" [ "let f () = [y | y <- [y]]" ] "1: type error in `f`: Unbound variable: y";
    bad "the type of a generator's pattern" [ "let l = [x | (x : String) <- [1, 2]]" ] "1: type error in `l`: cannot match Int with String";
    ok "a polymorphic group" [ "let rec f x = x and g y = f y"; show "(f 1, f \"a\")" ] "(1, a)";
    bad "a result type in a group" [ "let rec f x : String = g x and g y = y + 1" ] "1: type error in `f`: cannot match Int with String";
    ok "a recursive definition of a pattern" [ "let rec Some x = Some 3"; show "x" ] "3";
    bad "the type of a name in such a pattern" [ "let rec Some x = Some \"s\""; "let y = x + 1" ] "2: type error in `y`: cannot match String with Int";
    bad "an instance for a part" [ show "(Some (fn x -> x + 1))" ] "1: type error: No instance `Show` for type Option<Int -> Int>";
    bad "an unknown type in a constructor" [ "type T = | A of Strng" ] "1: type error: Unknown type: Strng";
    bad "an unknown type in an alias" [ "type T = Nope" ] "1: type error: Unknown type: Nope";
    bad "an unknown type in a trait" [ "trait C<a> where"; "  val m : a -> Strng"; "end" ] "1: type error: Unknown type: Strng";
    bad "an unknown type in requires"
      [ "type P<a> = | P of a"; "trait C<a> where"; "  val m : a -> Int"; "end"; "impl C for P<a> requires C<Nope> where"; "  m x = 1"; "end" ]
      "5: type error in an impl of C: Unknown type: Nope";
    bad "a variable that is no parameter" [ "type T = | A of a" ] "1: type error: `a` is not a parameter of the type T";
    bad "a parameter twice" [ "type T<a, a> = | A of a" ] "1: type error: the parameter `a` appears twice in the type T";
    bad "a type without its arguments" [ "type P<a> = | P of a"; "let f (x : P) = 1" ] "2: type error in `f`: Type P expects 1 arguments, got 0";
    bad "an impl's pattern of another type"
      (box @ [ "impl Box for Option where"; "  open_it o = case o do | [] -> 0 | x :: _ -> x"; "end" ])
      "4: type error in an impl of Box: cannot match List<a> with Option<Int>";
    bad "an impl for a type that takes nothing" (box @ [ "impl Box for Int where"; "  open_it o = 3"; "end" ])
      "4: impl for Box requires a bare type constructor (type name or [u])";
    ok "an impl for List" (box @ [ "impl Box for List where"; "  open_it l = list_length l"; "end"; show "(open_it [1, 2])" ]) "2";
    ok "a written polymorphic type" [ "let (f : a -> a) = fn x -> x"; show "(f 1, f true)" ] "(1, true)";
    bad "a written variable of a parameter is one type" [ "let f (x : a) = let g (y : a) = y in g 1"; "let z = f \"s\"" ]
      "2: type error in `z`: cannot match Int with String";
    bad "one container is not another"
      [ "let f gen = let p = fmap (fn x -> x) (gen 1) in"; "  (case p do | Some n -> n | None -> 0) + (case p do | n :: _ -> n | [] -> 0)" ]
      "1: type error in `f`: cannot match List<a> with Option<Int>";
    bad "a type in a block" [ "let f x = { type T = | A; 1 }" ] "1: a type cannot be declared inside a block";
  ]

(* The parser once took twice as long, or more, with each level. *)
let nesting =
  let repeat n f = String.concat "" (List.init n f) in
  [
    case "a list that is not closed" ("let x = " ^ repeat 40 (fun _ -> "[(") ^ "1\n")
      (Rejected "main.forge:1: unexpected end of input");
    case "blocks"
      ("let x = " ^ repeat 40 (fun i -> Printf.sprintf "{ let y%d = " i) ^ "1"
      ^ repeat 40 (fun i -> Printf.sprintf "; y%d }" (39 - i))
      ^ "\nlet () = print (int_to_str x)\n")
      (Prints "1");
    case "a parameter that is the empty list"
      "let f [] = 1\nlet g [] [] = 2\nlet () = print (int_to_str (f [] + g [] []))\n" (Prints "3");
  ]

(* What several long programs, written to look for bugs, turned up. *)
(* [==] and [<] use a type's own [Eq] and [Ord]: see also large/comparisons.forge. *)
let comparisons =
  let k = "type K = | K of Int\nimpl Eq for K where (==) (K a) (K b) = " in
  [
    case "an own impl that fails" (k ^ "1 / (a - b) == 0 end\nlet () = println ([K 1] == [K 1])")
      (Stops ("", "main.forge:2: runtime error: division by zero"));
    case "an own impl for a function"
      "type F = | F of (Int -> Int)\nimpl Eq for F where (==) (F f) (F g) = f 1 == g 1 end\n\
       let () = println (F (fn x -> x) == F (fn x -> x * 1), [F (fn x -> x + 1)] != [F (fn x -> x)])\n\
       let () = println (F (fn x -> x) < F (fn x -> x))"
      (Stops ("(true, true)\n", "runtime error: cannot compare functions"));
    case "an own impl that uses a polymorphic value"
      "let empty = []\ntype H = | H of List<Int>\nimpl Eq for H where (==) (H a) (H b) = a == empty || b == empty end\n\
       let eqs = {a: fn x -> fn y -> x == y}\nlet () = println (H [1] == H [], H [1] == H [1], eqs.a (H [1]) (H []))"
      (Prints "(true, false, true)\n");
    case "an own impl that requires another trait"
      "type B<a> = | B of a\nimpl Eq for B<a> requires Show<a> where (==) (B a) (B b) = show a == show b end"
      (Rejected "main.forge:2: impl of Eq can only require Eq and Ord, not Show: `==` and `<` use it for every type");
    case "constructors of the same name are ordered by their own type"
      "type A = | X | Y\nlet f () = X < Y\ntype B = | Y | X\nlet () = println (f (), X < Y)"
      (Prints "(true, false)\n");
    case "an annotation and a guard"
      "type I = {own : Bool}\nlet g o =\n  case o do\n  | Some ((i : I), _) when i.own -> \"first\"\n\
      \  | Some (_, (n : Int)) when n > 5 -> \"second\"\n  | Some _ -> \"third\"\n  | None -> \"none\"\n\
       let () = println (g (Some ({own: true}, 1)), g (Some ({own: false}, 9)), g (Some ({own: false}, 1)), g None)"
      (Prints "(first, second, third, none)\n");
  ]

(* The type [Result] of the prelude. *)
let results =
  [
    case "results"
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
|x}
      (Prints {x|[Ok 12, Err (Not_a_number x y), Err (Negative -3)]
(Ok 3, Err (Not_a_number b), Err (Not_a_number a))
(Ok [1, 2, 3], Err (Negative -2))
(Ok 42, Err (Not_a_number q))
(Err Negative -1, 0, 7)
(Some 5, None)
[true, true, false, true, true, false]
(LT, GT, true, Ok 2)
(Err a file is missing, Some (Err a file is missing), [Ok (Some 1), Err no])
Ok 5000050000
true
(true, false)
|x});
    case "results in types, sets and files"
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
|x}
      (Prints {x|(Two (Ok (Leaf (Ok 1)), None), true, false)
Err empty
Ok 8
Ok 4
Err division of 8 by zero
Err cannot read /nope/x
problem: cannot read /nope/x
Set [Ok 1, Err a, Err b]
{Ok 1: one, Err c: c}
|x});
    case "a Result of the program's own"
{x|type Result<a, e> = | Ok of a | Err of e deriving Show, Eq, Ord
let f x : Result<Int, String> = if x > 0 then Ok x else Err "neg"
impl Functor for Result<Int> where
  fmap g r = case r do | Ok x -> Ok x | Err e -> Err (g e)
end
let () = println (f 1, f 0, f 1 == Ok 1, f 1 < f 0)
let () = println (fmap str_length (f 0))
let () = println (with_default 1 None)
|x}
      (Prints {x|(Ok 1, Err neg, true, true)
Err 3
1
|x});
    case "another type named Result, and a module"
{x|type Result = | Ok | Err of Int
let good = Ok
let () = println (case Err 3 do | Ok -> 0 | Err n -> n)
let () = println (good == Ok)
mod Result where
  let all x = x + 1
end
let () = println (Result.all 1)
|x}
      (Prints {x|3
true
2
|x});
    case "a Result like that of the prelude, with its own impls"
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
|x}
      (Prints {x|Ok 5
(good [1, 2], bad a)
(true, false)
|x});
    case "a Result in a module, beside that of the prelude"
{x|mod R where
  type Result<e, a> = | Ok of a | Err of e deriving Show
  impl Functor for Result<e> where
    fmap f r = case r do | Ok v -> Ok (f v) | Err e -> Err e
  end
  let good x = Ok x
end
let () = println (fmap (fn x -> x + 1) (R.Ok 1))
let () = println (Ok 3, Result.map (fn x -> x + 1) (Ok 1))
|x}
      (Prints {x|Ok 2
(Ok 3, Ok 2)
|x});
    case "constructors of one's own named Ok and Err" "type A = | Ok | Bad deriving Show\nlet () = println (Ok, Bad)"
      (Prints "(Ok, Bad)\n");
    case "no instance of the prelude for a type of the program" "type Result = | Ok | Err of Int\nlet () = println Ok"
      (Rejected "main.forge:2: type error: No instance `Show` for type Result");
    case "a type error is at its own line"
{x|type Problem =
  | Not_a_number of String
  | Negative of Int
deriving Show, Eq, Ord
let number s = Result.from_option (Not_a_number s) (str_to_int s)
let positive n = if n < 0 then Err (Negative n) else Ok n
let read s = number s >>= positive
let add a b = read a >>= fn x -> read b >>= fn y -> Ok (x + y)
let () = println (read "1" == Ok 1, read "x" == Err (Not_a_number "x"), read "x" == Ok 1, read "1" < read "2", read "9" < read "x", read "-1" < read "x")
let () = println (r1 == Ok (K 13), r1 == Ok (K 4))
|x}
      (Rejected "main.forge:9: type error: No instance `Show` for type (Bool, Bool, Bool, Bool, Bool, Bool)");
  ]

let hunt =
  [
    case "fn, if and case after an operator"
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
|x}
      (Prints {x|3
ax
[1, 2, 3]
true
Some 12
[2, 1, 0]
-4
true
[1, 12]
(-2, -2)
|x});
    case "a block after an operator"
{x|let r = ref 0
let p = {x: 1}
let _ = println (true && { r := 5; !r == 5 } || { r := 6; false })
let _ = println ("a" ^ { let s = "b"; s ^ s } ^ "c", 1 + { r := !r + 1; !r } * 2, p == {x: 1}, p == {p with x = 2})
let _ = println ([1, 2] |> { r := 0; map (fn x -> x + 1) })
let _ = println (1 + -{ 2 })
let _ = println (0 :: { r := 9; [!r] })
|x}
      (Prints {x|true
(abbc, 13, true, false)
[2, 3]
-1
[0, 9]
|x});
    case "methods over several lines"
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
|x}
      (Prints {x|(int, 8, 6, 7)
(string, abab, s, xy)
|x});
    case "deriving Show with records inside"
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
|x}
      (Prints {x|Shape [{ name: a, schema: Any_ }, { name: b, schema: Pair ({ a: 1 }, Some { b: true }) }]
[R { w: 1.0, h: 2.5 }, O (Some { x: 3 }), O None]
{ inner: { deep: 3, l: [{ q: c }] } }
G { v: Some 3 }
X { y: Some (Y [{ x: X { y: None } }]) }
|x});
    case "a method that uses the same method of another type"
{x|type Card = {rank : Int, suit : String} deriving Show
impl Eq for Card where (==) a b = a == b end
impl Ord for Card where
  compare a b = compare a.rank b.rank
  (<) a b = case compare a.rank b.rank do | LT -> true | _ -> false
end
let _ = println (compare {rank: 1, suit: "a"} {rank: 2, suit: "b"})
|x}
      (Prints {x|LT
|x});
    case "constants of the trait inside an impl"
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
|x}
      (Prints {x|{ re: -1, im: -2 }
|x});
    case "methods that use each other at other types"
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
|x}
      (Prints {x|(P (15, 15), 24)
|x});
    case "an impl for polynomials over any number type"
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
|x}
      (Prints {x|(Poly [2, 2], Poly [1, 2, 1], 3)
(Poly [-1, -1], Poly [1, 1], Poly [1, 1])
|x});
    case "requires gives the methods of the parents"
{x|type rec Tree<a> = | Leaf | Node of (Tree<a>, a, Tree<a>)
impl Foldable for Tree where
  fold_left f z t = case t do | Leaf -> z | Node (l, x, r) -> fold_left f (f (fold_left f z l) x) r
  fold_right f z t = z
end
let mconcat xs = fold_left (++) empty xs
let _ = println (mconcat (Node (Leaf, "a", Leaf)))
|x}
      (Prints {x|a
|x});
    case "Eq and Ord of a type with parameters"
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
|x}
      (Prints {x|(LT, [L, N (L, a, L), N (L, b, L)])
(true, true)
|x});
    case "deriving Eq and Ord"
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
|x}
      (Prints {x|([Red, Green, Blue], Some Blue, Set [Red, Blue])
{Red: 2, Green: 3}
[{ x: 1, name: a }, { x: 2, name: a }, { x: 1, name: b }]
([L, N (L, 1, L), N (L, 2, L)], EQ)
[A [], A [B (1, A [])], A [B (2, Z)], Z]
(Set [U { l: 1, r: a }, U { l: 1, r: b }], true)
(LT, LT, GT)
|x});
    case "type ... and ... without rec"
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
|x}
      (Prints {x|(A [{ name: x, a: N }], true)
Tree (1, Forest [Tree (2, Forest [])])
X (Y E)
|x});
    case "constructors named like basic types"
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
|x}
      (Prints {x|[big, small, s, yes, unit, ?, ?]
List [Int 5, String s, Bool false, Float 1.5, Char c, Unit, Option (Some (Int 2))]
([Int 1, Int 2], [Int 3], [Int 2, Int 3, String a, Unit])
(4, Unit, 2)
|x});
    case "a type with a small letter" "let a = 1\ntype color = | Red\n"
      (Rejected "main.forge:2: a type's name must start with an upper-case letter: write `Color`, not `color`");
    case "deriving twice" "type T = | A deriving Eq, Eq"
      (Rejected "main.forge:1: `Eq` is derived twice");
    case "deriving Ord for an alias" "type T = Int deriving Ord"
      (Rejected "main.forge:1: `deriving Ord` is for types with constructors and for records");
    ( "warnings have the file and the line" >:: fun _ ->
      let r = interp {|let f x = case x do | Some y -> y
let g x =
  case x do
  | _ -> 1
  | Some 2 -> 2
let _ = println (f (Some 1) + g None)
|} in
      assert_bool (describe r)
        (contains r.err ":1: in `f`: this case is not exhaustive: `None` is not matched"
        && contains r.err ":3: in `g`: redundant case arm: `Some 2` can never match") );
  ]

(** The programs of [test/large], each with what it prints and perhaps what it
    reads. *)
let large =
  let dir = Filename.concat (repo ()) "test/large" in
  Sys.readdir dir |> Array.to_list |> List.sort compare
  |> List.filter (fun f -> Filename.check_suffix f ".forge")
  |> List.map (fun f ->
         f >:: fun _ ->
         let file e = Filename.concat dir (Filename.remove_extension f ^ e) in
         let stdin = if Sys.file_exists (file ".in") then read_file (file ".in") else "" in
         let check what (r : result) =
           let msg = what ^ ": " ^ describe r in
           assert_equal ~msg ~printer:string_of_status (Exited 0) r.status;
           assert_equal ~msg ~printer:(Printf.sprintf "%S") (read_file (file ".out")) r.out
         in
         check "interpreter" (run_process ~timeout:120.0 ~stdin ~cwd:dir (bin_exe "interpreter") [ f ]);
         with_tmpdir @@ fun tmp ->
         let exe = Filename.concat tmp "main.exe" in
         let r = run_process ~timeout:120.0 ~cwd:dir (bin_exe "compile_forge") [ f; exe ] in
         assert_equal ~msg:(describe r) ~printer:string_of_status (Exited 0) r.status;
         check "native" (run_process ~timeout:60.0 ~stdin ~cwd:dir exe []))

(* The messages name imported files by their whole path. *)
let files =
  List.map
    (fun (p : File_programs.t) ->
      let main, others = (List.hd p.files, List.tl p.files) in
      p.name >:: fun _ ->
      with_tmpdir @@ fun dir ->
      let dir = Unix.realpath dir in
      List.iter (fun (f, s) -> 
        let file = Filename.concat dir f in
        if not (Sys.file_exists (Filename.dirname file)) then Sys.mkdir (Filename.dirname file) 0o755;
        write_file file s) (main :: others);
      let run prog args =
        let r = run_process ~timeout:60.0 ~cwd:dir prog args in
        { r with err = replace ~sub:(dir ^ "/") ~by:"" r.err }
      in
      let check what (r : result) =
        let out, err, status =
          match p.expected with Prints out -> (out, "", 0) | Fails msg -> ("", "error: " ^ msg ^ "\n", 1)
        in
        let msg = what ^ ": " ^ describe r in
        assert_equal ~msg ~printer:string_of_status (Exited status) r.status;
        assert_equal ~msg ~printer:Fun.id out r.out;
        assert_equal ~msg ~printer:Fun.id err r.err
      in
      check "interpreter" (run (bin_exe "forge") [ "run"; "main.forge" ]);
      let compiled = run (bin_exe "forge") [ "build"; "main.forge"; "-o"; "main.exe" ] in
      check "native" (if compiled.status = Exited 0 then run (Filename.concat dir "main.exe") [] else compiled))
    File_programs.all

let random = List.map (fun (name, program, output) -> case name program (Prints output)) Found_programs.all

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
           "groups" >::: groups;
           "patterns" >::: patterns;
           "nesting" >::: nesting;
           "names" >::: names;
           "types" >::: types;
           "deriving" >::: deriving;
           "library" >::: library;
           "references" >::: references;
           "arrays" >::: arrays;
           "more library" >::: more_library;
           "missing semicolons" >::: missing_semicolons;
           "comparisons" >::: comparisons;
           "results" >::: results;
           "hunt" >::: hunt;
           "random" >::: random;
           "files" >::: files;
           "large programs" >::: large;
         ])
