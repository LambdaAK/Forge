(** Programs with bugs that random programs found (see [fuzz.ml]), and what
    they print. *)
let all =
  [
    ( "a string in a value of any type is shown as it is",
{x|type T<a> = | A of a | B of (a, Int) deriving Show
let () = println (Some "Hello world")
let () = println (A "x y", B ("x y", 1), A (A "x y"), A (Some 1))
let () = println (A 'c', Some (-1))
let () = println (Ok "a b" |> fn (r : Result<Int, String>) -> r)
let () = println (ref "a b", Some (Some 1))
|x},
      {x|Some Hello world
(A x y, B (x y, 1), A (A x y), A (Some 1))
(A c, Some -1)
Ok a b
(ref a b, Some (Some 1))
|x} );
    ( "alternatives next to an annotated wildcard",
{x|let f t = case t do | (a, (5 | 0), (_ : Int)) -> a | (_, _, b) -> b
let () = println (f (1, 0, 2), f (1, 5, 2), f (1, 1, 2))
|x},
      "(1, 1, 2)\n" );
    ( "a default method that uses another one at a type with parameters",
{x|type T<a> = | A of a | N
trait S<a> where
  val sh : a -> String
  val sn : a -> String
  let sn x = "<" ^ sh x ^ ">"
end
impl S for Unit where
  sh () = "u"
end
impl S for Int where
  sh x = "i"
end
impl S for T<a> requires S<a> where
  sh x = case x do | A y -> "A" ^ sn y | N -> "N"
end
impl S for Option<a> requires S<a> where
  sh x = case x do | Some y -> sh y ^ sn y | None -> "-"
  sn x = "?" ^ sh x
end
let () = println (sh (A (A 1)), sh (Some 1), sn (A (Some 2)))
|x},
      "(A<A<i>>, i<i>, <A?i<i>>)\n" );
    ( "the text of a recursive type inside another",
{x|type rec T<a> = | A of a | D of T<a> deriving Show
let () = println (D (A "x y"), Some (D (A 1)))
let v : Option<T<String>> = None
let () = println v
|x},
      "(D (A x y), Some (D (A 1)))\nNone\n" );
    ( "a case on a recursive type whose parameter is not known",
{x|type rec T<a> = | B of Option<T<a>> | D of Bool
let g = case [] do | [(B (Some _))] -> Some true | o -> Some false
let v : T<Char> = D true
let h = case (v, -11) do | (B (Some _), (24 | 3)) -> false | _ -> true
let () = println (g, h)
|x},
      "(Some false, true)\n" );
    ( "several wildcards in a top-level pattern",
{x|let ((p, _, _), q) = ((true, 1.0, "a"), [true])
mod M where
let (_, (r, _, _)) = ('a', (1, 2, 1.0))
end
let () = println (p, q, M.r)
|x},
      "(true, [true], 1)\n" );
    ( "a name hides others only after its definition",
{x|let x = "outer"
mod M where
let y = x
let x = "inner"
let abs = [abs (-3)]
let max a b = max a b + 1
mod N where
let w = (x, y)
let x = 'n'
end
let v = N.x
let mine = 5
let words = Some 1
end
let () = println ((M.y, M.x, M.abs), M.max 2 3, (M.N.w, M.v, x))
use M
let () = println (mine, words, x)
let words = 3
let mine = "later"
let () = println (mine, words, M.mine)
|x},
      {x|((outer, inner, [3]), 4, ((inner, outer), n, outer))
(5, Some 1, outer)
(later, 3, 5)
|x} );
    ( "- and ! before a name of a module",
{x|mod M where
let g = ref 1
let r = ref {x: 5}
let n = 7
mod N where
let k = ref 2
end
end
let id x = x
let q = {y: ref 3}
let () = println ((!M.g, !M.N.k, !M.r.x), (id (-M.n), 3 - -M.n), id !M.g + 1, !(q.y))
|x},
      "((1, 2, 5), (-7, 10), 2, 3)\n" );
      ( "constructors with the names of types",
{x|type V = | Int of Int | String of String | Unit deriving Show, Eq
let () = println (Int 3, String "a b", Unit, Int 3 == Int 4)
let f v = case v do | Int n -> n | String s -> str_length s | Unit -> 0
let () = println (map f [Int 3, String "ab", Unit])
|x},
      "(Int 3, String a b, Unit, false)\n[3, 2, 0]\n" );
    ( "methods with the same name in several modules",
{x|mod A where
trait Area<a> where
val size : a -> Int
val twice : a -> Int
let twice x = size x * 2
end
impl Area for Int where size x = x + 1 end
impl Area for List<b> requires Area<b> where size xs = sum (map size xs) end
let of_one x = size x
mod Inner where
trait Deep<a> requires Area<a> where
val deep : a -> (Int, Int)
let deep x = (size x, twice x)
end
impl Deep for Int where deep x = (size x, 100) end
end
end
mod B where
trait Weight<a> where
val size : a -> String
val (<+>) : a -> a -> a
end
type Box = | Box of Int deriving Show, Eq
impl Weight for Int where
size x = "heavy"
(<+>) x y = x * y
end
impl Weight for Box where
size b = case b do | Box n -> size n ^ show n
(<+>) a b = a
end
impl A.Area for Box where
size b = case b do | Box n -> if n > 9 then size (Box 9) else n
end
let show_size x = size x
end
let size = "mine"
let twice x = x
let total <A.Area a> x = A.size x + A.twice x
let () = println (A.size 1, B.size 1, size, twice 5, A.twice 5)
let () = println (A.of_one [1, 2], B.show_size (B.Box 3), A.size (B.Box 30), A.twice [B.Box 3])
let () = println (map A.size [1, 2], total 4, A.Inner.deep 3)
let () = println (let size = 7 in size, case 8 do | size -> size)
use B
let () = println (2 <+> 5, Box 1 <+> Box 2, size, A.size 3)
|x},
      {x|(2, heavy, mine, 5, 12)
(5, heavy3, 9, 6)
([2, 3], 15, (4, 100))
(7, 8)
(10, Box 1, mine, 4)
|x} );
  ]
