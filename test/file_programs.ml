(** Programs of several files: [import ... as], [private], and what goes wrong
    with them. All ways to run a program must do the same with each. *)

type expected =
  | Prints of string
  | Fails of string  (** the message; files are named as if all were in this folder *)

type t = { name : string; files : (string * string) list;  (** the main one first *) expected : expected }

let shapes =
  ( "shapes.forge",
    {|import "util.forge" as U
import "common.forge"
type Shape = | Circle of Int | Square of Int deriving Show
private let pi = 3
private type Secret = | Hidden of Int deriving Show
private mod Inner where
  let twice x = x * 2
end
mod Open where
  let thrice x = x * pi
  private let deep = 7
end
trait Sized<a> where
  val size : a -> Int
end
impl Sized for Shape where
  size s = case s do | Circle r -> pi * r * r | Square a -> a * a
end
let secret n = Hidden n
let area s = Inner.twice (size s) + U.one + common
|} )

let icons =
  ( "icons.forge",
    {|import "common.forge"
import "util.forge" as Whatever
type Shape = | Circle of String deriving Show
let map = 5
let limit = Whatever.one + common
let () = println "icons runs once"
|} )

let util = ("util.forge", "let one = 1\nlet map f = f\n")
let common = ("common.forge", "let common = 100\ntype Kind = | K1 | K2 deriving Show, Eq\n")

let program name ?(files = []) main expected =
  { name; files = ("main.forge", main) :: files; expected }

(* The main file imports shapes.forge as S *)
let with_shapes name ?(files = []) rest expected =
  program name ~files:([ shapes; util; common ] @ files) ("import \"shapes.forge\" as S\n" ^ rest) expected

let all =
  [
    program "files as modules"
      ~files:
        [
          shapes; icons; util; common;
          ( "old.forge",
            "private let hide = 5\nprivate let map = 6\nmod OldM where\n  let v = hide\nend\nlet olds = (hide, map, OldM.v)\n" );
        ]
      {|import "common.forge"
let map = 3
type Option = | None2 | Some of Int deriving Show
import "shapes.forge" as Shapes
import "icons.forge" as Icons
import "icons.forge" as Again
import "old.forge"
use Shapes
let pi = 99
let (s : Shapes.Shape) = Circle 2
let () = println (area s, Icons.Circle "red", size s, Shapes.size (Square 3))
let () = println (pi, Again.limit, (Icons.map, map))
let () = println (secret 3, Shapes.Open.thrice 2, common, K1 == Shapes.K1, olds)
let () = println Shapes.common
|}
      (Prints
         "icons runs once\n(125, Circle red, 12, 9)\n(99, 101, (5, 3))\n(Hidden 3, 6, 100, true, (5, 6, 5))\n100\n");
    with_shapes "a private value" "let () = println S.pi" (Fails "main.forge:2: `pi` is private in shapes.forge");
    with_shapes "a private type" "let f (x : S.Secret) = x" (Fails "main.forge:2: `Secret` is private in shapes.forge");
    with_shapes "a private constructor" "let x = S.Hidden 3" (Fails "main.forge:2: `Hidden` is private in shapes.forge");
    with_shapes "a private constructor in a pattern" "let f x = case x do | S.Hidden _ -> 1"
      (Fails "main.forge:2: `Hidden` is private in shapes.forge");
    with_shapes "a private module" "let x = S.Inner.twice 3" (Fails "main.forge:2: `Inner` is private in shapes.forge");
    with_shapes "using a private module" "use S.Inner" (Fails "main.forge:2: `Inner` is private in shapes.forge");
    with_shapes "private in a module of a file" "let x = S.Open.deep"
      (Fails "main.forge:2: `deep` is private in the module S.Open");
    with_shapes "use does not bring what is private" "use S\nlet () = println pi"
      (Fails "main.forge:3: type error: Unbound variable: pi");
    program "private in a module" "mod A where\n  private let x = 1\n  let y = x + 1\nend\nuse A\nlet () = println A.y\nlet () = println A.x"
      (Fails "main.forge:7: `x` is private in the module A");
    program "a private name does not hide another" "mod A where\n  private let x = 1\n  let y = x + 1\nend\nlet x = 5\nuse A\nlet () = println (x, y)"
      (Prints "(5, 2)\n");
    program "a private group"
      "mod A where\n  private type rec E = | N of Int | P of T\n  and T = { l : E, r : E }\n  private let rec even n = n == 0 || odd (n - 1)\n  and odd n = n != 0 && even (n - 1)\n  let f n = (even n, case P {l: N n, r: N 2} do | P {l: N a} -> a | _ -> 0)\nend\nlet () = println (A.f 4)"
      (Prints "(true, 4)\n");
    with_shapes "a file's imports are its own" "let () = println (S.U.one)" (Fails "main.forge:2: the module S has no `U`");
    with_shapes "a file that is not imported here" "let () = println U.one" (Fails "main.forge:2: type error: Unbound variable: U");
    with_shapes "the type of a file that is not imported here" "let f (x : U.Shape) = x"
      (Fails "main.forge:2: Unknown type: U.Shape");
    with_shapes "a missing name" "let () = println S.nothing" (Fails "main.forge:2: the module S has no `nothing`");
    with_shapes "a missing type" "let f (x : S.Nothing) = x" (Fails "main.forge:2: Unknown type: S.Nothing");
    with_shapes "the types of two files" ~files:[ icons ] "import \"icons.forge\" as I\nlet () = println (S.area (I.Circle \"x\"))"
      (Fails "main.forge:3: type error: No instance `S.Sized` for type I.Shape");
    program "a file does not see who imports it" ~files:[ ("x.forge", "let x = hidden") ] "let hidden = 3\nimport \"x.forge\" as X"
      (Fails "x.forge:1: type error in `X.x`: Unbound variable: hidden");
    program "two files define one name" ~files:[ common ] "import \"common.forge\"\nlet common = 3"
      (Fails "main.forge:2: `common` is defined in both common.forge:1 and main.forge:2: import one of the files with `as`");
    program "two files define one name, in a file" ~files:[ common; ("x.forge", "import \"common.forge\"\ntype Kind = | A") ]
      "import \"x.forge\" as X"
      (Fails "x.forge:2: `Kind` is defined in both common.forge:2 and x.forge:2: import one of the files with `as`");
    program "one file defines a name twice" ~files:[ ("x.forge", "let a = 1\nlet a = a + 1") ] "import \"x.forge\"\nimport \"x.forge\" as X\nlet () = println (a, X.a)"
      (Prints "(2, 2)\n");
    program "a module in two files" ~files:[ ("x.forge", "mod M where let a = 1 end"); ("y.forge", "mod M where let b = a + 1 end") ]
      "import \"x.forge\"\nimport \"y.forge\"\nlet () = println (M.a, M.b)"
      (Prints "(1, 2)\n");
    program "two files with one name after as" ~files:[ util; common ] "import \"common.forge\" as A\nimport \"util.forge\" as A"
      (Fails "main.forge:2: two files are imported as `A`");
    program "an import and a module of one name" ~files:[ common ] "import \"common.forge\" as A\nmod A where let x = 1 end"
      (Fails "main.forge:1: `A` is the name of both an import and a module");
    program "two impls in two files"
      ~files:[ shapes; util; common; ("x.forge", "import \"shapes.forge\" as Q\nimpl Q.Sized for Q.Shape where size _ = 3 end") ]
      "import \"shapes.forge\" as S\nimport \"x.forge\" as X"
      (Fails "x.forge:2: duplicate impl of S.Sized for S.Shape (the other one is at shapes.forge:16)");
    program "a file called as a module of the library"
      ~files:[ ("map.forge", "let get x = x + 1"); ("q.forge", "let v = Map.size (Map.insert 1 2 Map.empty)") ]
      "import \"map.forge\" as Map\nimport \"q.forge\" as Q\nlet () = println (Map.get 3, Q.v)" (Prints "(4, 1)\n");
    program "the library in files when the program replaces it"
      ~files:
        [
          ( "q.forge",
            "let v = Map.size (Map.insert 1 2 Map.empty)\nlet (w : Option<Int>) = Map.get 1 (Map.insert 1 2 Map.empty)\nlet z = case w do | Some n -> n | None -> 0" );
        ]
      "mod Map where let get x = x + 1 end\ntype Option<a> = | None | Some of a | More deriving Show\nimport \"q.forge\" as Q\nlet () = println (Map.get 3, Q.v, Q.w, Q.z, More)"
      (Prints "(4, 1, Some 2, 2, More)\n");
    program "files with one name in two folders" ~files:[ ("a/u.forge", "let n = 1"); ("b/u.forge", "import \"../a/u\" as U\nlet n = U.n + 1") ]
      "import \"b/u.forge\" as B\nimport \"a/u.forge\" as U\nmod U_2 where let n = 3 end\nlet () = println (B.n, U.n, U_2.n)"
      (Prints "(2, 1, 3)\n");
    program "the main file's names go first" ~files:[ ("x.forge", "let one = 1"); ("y.forge", "import \"x.forge\" as U\ntype T = | A of Int\nlet a = A U.one") ]
      "import \"y.forge\" as U\nlet () = println U.a" (Fails "main.forge:2: type error: No instance `Show` for type U.T");
    program "an import in a module" ~files:[ common ]
      "mod A where\n  import \"common.forge\" as C\n  let x = C.common\nend\nlet () = println A.x\nlet () = println C.common"
      (Fails "main.forge:6: type error: Unbound variable: C");
    program "a run-time error in a private function" ~files:[ ("x.forge", "private let g n = 5 / n\nlet f n = g n") ]
      "import \"x.forge\" as X\nlet () = println (X.f 0)" (Fails "x.forge:1: runtime error: division by zero");
    program "private and as are names elsewhere"
      "let private = 3\nlet as = private\nlet b = 2\nprivate let c = 4\nprivate let rec g n = if n == 0 then c else g (n - 1)\nlet f private = private + as\nlet () = println (f b, c, g 3)"
      (Prints "(5, 4, 4)\n");
    program "private before something else" "private use A" (Fails "main.forge:1: `private` goes before `let`, `type`, `trait` or `mod`");
    program "private in a block" "let f x = { private let y = 2; y }" (Fails "main.forge:1: syntax error near `private`");
    program "a method in two traits of a module"
      "trait A<a> where\n  val size : a -> Int\nend\ntrait B<a> where\n  val size : a -> Int\nend"
      (Fails "main.forge:4: the traits A and B both have a method `size`: rename one, or put the traits in different modules");
      (* What is not known of a type is as in the only instance that fits. *)
    program "an empty list in a record with an instance"
      "type R = {c : Int, name : List<Int>} deriving Show, Eq, Ord\nlet a = 1\nlet () = println (show {name: [], c: 1})\n"
      (Prints "{ c: 1, name: [] }\n");
    program "comparing records with empty lists"
      "type R = {c : Int, name : List<Int>} deriving Show, Eq, Ord\nlet () = println (compare {name: [], c: 1} {name: [], c: 2})\n"
      (Prints "LT\n");
    program "the only instance that fits"
      "trait Size<a> where val size : a -> Int end\nimpl Size for [Int] where size p = 3 end\nlet f x = size [x]\nlet g x = (show x, size [x])\nlet xs = []\nlet () = println (f 1, g 2, size [], size xs)\nlet () = println (show xs, let ys = [] in (show ys, size ys))\n"
      (Prints "(3, (2, 3), 3, 3)\n([], ([], 3))\n");
    program "the only instance, for a record with a function"
      "type F = {f : Int -> Float, l : Option<Float>}\ntrait Size<a> where val size : a -> Float end\nimpl Size for F where size p = p.f 3 +. (case p.l do | Some x -> x | None -> 0.5) end\nlet () = println (size {f: fn _ -> 1.5, l: None})\nlet () = println (let r = {f: fn x -> 2.0, l: None} in size r)\n"
      (Prints "2.0\n2.5\n");
    program "the only instance, with a requirement"
      "type Box<a, b> = | Box of a | Other of b\nimpl Show for Box<a, Int> requires Show<a> where show b = case b do | Box x -> \"box \" ^ show x | Other n -> int_to_str (n + 1) end\nlet () = println (Box [1.5])\nlet () = println (Box [])\n"
      (Prints "box [1.5]\nbox []\n");
      program "a module in a used one, with the name of the library's"
      "mod U where\n  mod Map where\n    let insert x = x + 1\n    let own = 3\n  end\n  let map x = x\nend\nuse U\nlet () = println (map 1)\nlet () = println Map.own\nlet () = println (Map.insert 1)\n"
      (Prints "1\n3\n2\n");
    program "the library's module has what the used one has not"
      "mod U where\n  mod Map where\n    let own = 3\n  end\nend\nuse U\nlet () = println (Map.own, Map.size Map.empty)\nuse Map\nlet () = println own\n"
      (Prints "(3, 0)\n3\n");
    program "use a module of a used one"
      "mod U where\n  mod Map where\n    let own = 3\n  end\n  mod Fmt where\n    let f = 4\n  end\nend\nmod V where\n  mod Fmt where\n    let g = 5\n  end\nend\nuse U\nuse Fmt\nuse Map\nlet () = println (f, own, Map.size Map.empty)\nuse V\nlet () = println (Fmt.g, Fmt.f)\nmod Fmt where\n  let f = 9\nend\nlet () = println (Fmt.f, Fmt.g)\n"
      (Prints "(4, 3, 0)\n(5, 4)\n(9, 5)\n");
    program "use a module that two used ones have"
      "mod U where\n  mod Fmt where\n    let f = 4\n  end\nend\nmod V where\n  mod Fmt where\n    let g = 5\n  end\nend\nuse U\nuse V\nuse Fmt\n"
      (Fails "main.forge:13: ambiguous module 'Fmt' from use: U.Fmt, V.Fmt");
    program "the modules in a file" ~files:[ ("util.forge", "mod Map where let own = 1 end\nmod Fmt where let f = 2 end") ]
      "import \"util.forge\" as Util\nuse Util\nuse Fmt\nlet () = println (Map.own, f, Map.size Map.empty)" (Prints "(1, 2, 0)\n");
  ]
