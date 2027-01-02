# A beginner's guide to Forge

This guide takes about half an hour. You need the `forge` command ([how to install it](../README.md#install)). Put each
program in a file, such as `first.forge`, and run it with `forge run first.forge`. What it prints is shown below it.

1. [First program](#first-program)
2. [Values and types](#values-and-types)
3. [Functions](#functions)
4. [Lists](#lists)
5. [Your own types, and `case`](#your-own-types-and-case)
6. [Records](#records)
7. [When there may be no value](#when-there-may-be-no-value)
8. [Doing things in order](#doing-things-in-order)
9. [Values that change](#values-that-change)
10. [Maps and sets](#maps-and-sets)
11. [Traits](#traits)
12. [Input and files](#input-and-files)
13. [Several files](#several-files)
14. [When something is wrong](#when-something-is-wrong)
15. [Where to go next](#where-to-go-next)

## First program

```ocaml
// Lines that start with two slashes are comments.
let name = "Ada"

let () = println ("Hello, " ^ name ^ "!")
```
```text
Hello, Ada!
```

A program is a list of definitions. `let name = ...` gives a name to a value. `let () = ...` is for something that is
done, not kept: here, printing. `^` joins two strings.

`forge run` starts at once. `forge build first.forge` makes an executable, `first`, which runs much faster. To try
things out line by line, use `forge repl`.

## Values and types

```ocaml
let age = 36
let height = 1.7
let is_tall = height > 1.8
let first_letter = 'A'

let () = {
  println (age + 1, height *. 2.0);
  println (7 / 2, 7 % 2, 7.0 /. 2.0);
  println (is_tall, first_letter, not is_tall && age == 36)
}
```
```text
(37, 3.4)
(3, 1, 3.5)
(false, A, true)
```

Each value has a type: `Int`, `Float`, `Bool`, `Char`, `String`. You rarely write them, because Forge works them out.
It does not mix them for you: whole numbers use `+ - * /`, and numbers with a point use `+. -. *. /.`. To go from one to
the other, use `int_to_float` and `float_to_int`.

You can write a type where you like, and Forge checks it: `let age : Int = 36`.

## Functions

```ocaml
let square x = x * x
let add x y = x + y
let add_ten = add 10

let rec factorial n =
  if n == 0 then 1 else n * factorial (n - 1)

let () = {
  println (square 5);
  println (add 2 3);
  println (add_ten 5);
  println (factorial 10);
  println ((fn x -> x + 1) 41)
}
```
```text
25
5
15
3628800
42
```

- To call a function, write its arguments after it, with no parentheses or commas: `add 2 3`. Parentheses are for grouping:
  `square (2 + 3)`.
- With fewer arguments, you get a function that takes the rest: `add 10`.
- A function that calls itself needs `let rec`.
- `fn x -> x + 1` is a function without a name.
- `if` always has an `else`, because it gives a value.

## Lists

```ocaml
let numbers = [3, 1, 4, 1, 5]

let () = {
  println (sort numbers);
  println (map (fn x -> x * 10) numbers);
  println (filter (fn x -> x > 2) numbers);
  println (sum numbers, list_length numbers);
  println (0 :: numbers);
  println [x * x | x <- [1 ... 5], x != 3]
}
```
```text
[1, 1, 3, 4, 5]
[30, 10, 40, 10, 50]
[3, 4, 5]
(14, 5)
[0, 3, 1, 4, 1, 5]
[1, 4, 16, 25]
```

All elements of a list have the same type. A list never changes: `sort` gives a new one. The last line reads: "`x * x` for
each `x` from 1 to 5, except 3".

`|>` passes a value on to a function, so that steps read in order:

```ocaml
let () =
  "the quick brown fox"
  |> words
  |> map str_length
  |> println
```
```text
[3, 5, 5, 3]
```

## Your own types, and `case`

A type lists what its values can be. `case` looks at which one it has:

```ocaml
type Shape =
  | Circle of Float
  | Rectangle of (Float, Float)
deriving Show

let area shape =
  case shape do
  | Circle r -> 3.14 *. r *. r
  | Rectangle (w, h) -> w *. h

let () = {
  println (area (Circle 2.0));
  println (map area [Circle 1.0, Rectangle (2.0, 3.0)]);
  println (Rectangle (2.0, 3.0))
}
```
```text
12.56
[3.14, 6.0]
Rectangle (2.0, 3.0)
```

`deriving Show` is what makes `println` work for the type. Write `deriving Show, Eq, Ord` to sort its values as well, or use
them in a map.

If you leave out `Rectangle`, Forge warns you that it is missing. `case` works on every type, and can look inside:

```ocaml
let describe xs =
  case xs do
  | [] -> "empty"
  | [x] -> "only " ^ show x
  | x :: _ when x < 0 -> "starts below zero"
  | x :: rest -> show x ^ " and " ^ show (list_length rest) ^ " more"

let () = println (map describe [[], [7], [-1, 2], [1, 2, 3]])
```
```text
[empty, only 7, starts below zero, 1 and 2 more]
```

A `case` inside an arm of another one needs parentheses around it. Otherwise it takes the arms that follow.

## Records

```ocaml
type Person = {name : String, age : Int} deriving Show

let ada : Person = {name: "Ada", age: 36}
let older = {ada with age = ada.age + 1}

let () = {
  println older;
  println (ada.name ^ " is " ^ show ada.age)
}
```
```text
{ name: Ada, age: 37 }
Ada is 36
```

`{ada with ...}` is a new record. `ada` stays as it was.

## When there may be no value

There is no null. A function that may have no result gives an `Option`: `None`, or `Some` value.

```ocaml
let double text =
  case str_to_int text do
  | Some n -> show (n * 2)
  | None -> text ^ " is not a number"

let () = {
  println (double "21");
  println (double "abc");
  println (with_default 0 (str_to_int "abc"));
  println (find (fn x -> x > 3) [1, 5, 9])
}
```
```text
42
abc is not a number
0
Some 5
```

## When something can fail

`None` does not say why. A `Result` does: it is `Ok` with a value, or `Err` with what went wrong.

```ocaml
let number text = Result.from_option (text ^ " is not a number") (str_to_int text)
let divide a b = if b == 0 then Err "cannot divide by zero" else Ok (a / b)

let ratio a b =
  number a >>= fn x ->
  number b >>= fn y ->
  divide x y

let () = {
  println (ratio "10" "2");
  println (ratio "10" "two");
  println (case ratio "10" "0" do | Ok n -> show n | Err why -> "Sorry: " ^ why)
}
```
```text
Ok 5
Err two is not a number
Sorry: cannot divide by zero
```

`>>=` passes the value on to the next step, and stops at the first `Err`.

## Doing things in order

Between braces, steps are separated by `;`, and the last one is the result:

```ocaml
let average xs = {
  let total = sum xs;
  let count = list_length xs;
  int_to_float total /. int_to_float count
}

let () = {
  println (average [1, 2, 6]);
  for_each (fn i -> print (show i ^ " ")) [1 ... 5];
  print "\n"
}
```
```text
3.0
1 2 3 4 5 
```

There are no loops. Use `for_each`, `map` and the like, or a function that calls itself. A call that is the last thing a
function does uses no extra memory, so it can go on as long as you like.

## Values that change

Most programs need few of these, or none. `ref` makes a box whose content can be replaced:

```ocaml
let counter = ref 0

let next () = {
  counter := !counter + 1;
  !counter
}

let () = {
  next ();
  next ();
  println !counter
}
```
```text
2
```

`!` reads the box and `:=` replaces what is in it. For many values, there are arrays:

```ocaml
let squares = Array.init 5 (fn i -> i * i)

let () = {
  Array.set squares 0 100;
  println (Array.get squares 0, Array.length squares);
  println (Array.to_list squares)
}
```
```text
(100, 5)
[100, 1, 4, 9, 16]
```

## Maps and sets

```ocaml
let ages = Map.from_list [("Ada", 36), ("Alan", 41)]
let more = Map.insert "Grace" 85 ages

let () = {
  println (Map.get "Alan" more);
  println (Map.get "Bob" more);
  println (Map.keys more);
  println (Set.to_list (Set.from_list [3, 1, 3, 2, 1]))
}
```
```text
Some 41
None
[Ada, Alan, Grace]
[1, 2, 3]
```

## Traits

A trait is something that several types can do, each in its own way:

```ocaml
trait Animal<a> where
  val sound : a -> String
end

type Dog = | Dog
type Cat = | Cat

impl Animal for Dog where
  sound _ = "Woof"
end

impl Animal for Cat where
  sound _ = "Meow"
end

let twice animal = sound animal ^ " " ^ sound animal

let () = {
  println (twice Dog);
  println (twice Cat)
}
```
```text
Woof Woof
Meow Meow
```

`twice` works for every type with an `impl Animal`. `println` works in the same way, for every type with an `impl Show`.

## Input and files

This program greets whoever types a name, and stops at an empty line or at the end of the input:

```ocaml
let rec greet () = {
  print "Name? ";
  case read_line () do
  | None | Some "" -> println "Bye!"
  | Some name -> { println ("Hello, " ^ name); greet () }
}

let () = greet ()
```
```text
Name? Bye!
```

`read_file "notes.txt"` gives `Some` text, or `None` if it cannot be read. `write_file "notes.txt" text` gives whether it
worked. `args ()` is the list of arguments: with `forge run count.forge a b`, it is `["a", "b"]`. The example
[`word_count.forge`](../examples/word_count.forge) uses them.

## Several files

Put what belongs together in a file of its own, say `shapes.forge`:

```text
private let square x = x * x

let square_area side = square side
let circle_area radius = 3 * square radius
```

and use it from another file in the same folder:

```text
import "shapes.forge" as Shapes

let () = println (Shapes.square_area 4)
```

After `use Shapes`, you can also write just `square_area 4`. What is `private` can be used only in its own file.

## When something is wrong

Forge checks the whole program before it runs. For `let x = 1 + "two"` on line 3 of `first.forge`, it says:

```text
error: first.forge:3: type error in `x`: cannot match String with Int
```

The message starts with the file and the line. "Cannot match String with Int" means that the two had to be the same
type here, and were not. `forge check first.forge` looks for errors without running the program. The
[editor extension](../vscode-forge) shows them while you type.

## Where to go next

- [Examples](../examples), from small ones to a machine-learning library.
- The [standard library](library.md): what is there without importing anything.
- The [reference manual](Forge.tex), with every detail and what each error message means. `make docs` makes a PDF of it.
