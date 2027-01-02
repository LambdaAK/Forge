# Changes

Before version 1.0 the language can still change between versions. What changes, and how to update a program, is
written here.

## 0.5.0

For programs of several files: each file can be a module, with names that it keeps to itself.

- **New:** `import "shapes.forge" as Shapes` makes a file a module: its names are `Shapes.area`, or `area` after
  `use Shapes`, and two files can define the same name. The file does not see the names of the program that imports
  it. `import "shapes.forge"`, which puts all its names in your program, still works, until version 1.0.
- **New:** `private` before `let`, `type`, `trait` or `mod` hides a definition from other files and modules.
- **Changed:** a name that two files define, with an `import` without `as`, is an error. The last definition used to
  win, without a word. Use `as` for one of the files, or make one of the names `private`.
- **Changed:** two traits of one module that have a method of the same name are an error. The method of the first one
  could not be used.
- **Changed:** the methods of a trait belong to its module, like all other names. Two modules can have traits with
  methods of the same name; `A.size 1` used to run the method of the last one, with no warning. Your own `size` no
  longer breaks `A.size`.
  - To update a program: outside the module `A`, write `A.size` for the method `size` of a trait in `A`, or `use A`
    first. Without that, `size` is now an unbound variable. An `impl` still defines `size`.
- **Improved:** `Shapes.nothing` is now "the module Shapes has no `nothing`", and a cycle of imports names all its files.
- **Fixed:** after `use Util`, `use Fmt` did not find the module `Util.Fmt`, and a module `Util.Map` was mixed up with
  the library's `Map`, which it now goes before.
- **Fixed:** `show {name: [], count: 1}`, where only one instance can fit, needed a type annotation, and `forge build`
  stopped with an internal error. That instance is now used. If several fit, `forge build` says that the type is
  ambiguous.
- **Fixed:** in an editor, types and "go to definition" were missing for the names after a type with `deriving Eq`, or
  after an `impl` that leaves out a method or has them in another order than the trait.

**Known gaps**, besides those of 0.4.0

- `import ... as` does not bring in macros. For a file with macros that other files use, write `import "file.forge"`.
- When several instances fit a type that is not fully known, `forge build` asks for a type annotation, but `forge run`
  can pick one.
- Showing `{pa: "s", pb: []}`, when both fields use the same parameter of the record's type, still needs a type
  annotation. Without it `forge build` ends with an internal error.
- A value whose type is another name for `String` is still shown with parentheses inside a type with `deriving Show`.

## 0.4.1

Bug fixes. The interpreter and both compilers are now tested with random programs, thousands of them, which found
these.

- **Changed:** a string inside another value is shown without parentheses: `println (Some "Hello world")` prints
  `Some Hello world`, and no longer `Some (Hello world)`. Output that a program compares or reads again can differ.
- **Fixed:** `!M.r` and `-M.n`, for names of a module, were read as `(!M).r` and `(-M).n`.
- **Fixed:** a name defined later in the file, or in the same module, already hid the same name of a used module, of a
  module around it, or of the library. A module could not define `let max a b = max a b + 1`.
- **Fixed:** a pattern with several `_` in a definition of a module was an error.
- **Fixed:** `_`, `Int` and the names of other types could be used as values. They are now type errors.
- **Fixed:** `(5 | 0)` next to `(_ : Int)` in a pattern was an error.
- **Fixed:** some `case`s on a recursive type with a parameter stopped the compiler with a stack overflow.
- **Fixed:** in a large program, a function that needs several traits could use the wrong ones, depending on the number
  of types before it.
- **Fixed:** `forge build` rejected some correct uses of a trait's default methods.

**Known gaps**, besides those of 0.4.0

- A value whose type is another name for `String`, as in `type Name = String`, is still shown with parentheses inside
  a type with `deriving Show`.
- Showing `{pa: "s", pb: []}`, when both fields use the same parameter of the record's type, ends with an error about
  an ambiguous type, or an internal error of `forge build`. A type annotation solves it.

## 0.4.0

`==` and `<` now follow your own `impl`s, and functions that can fail can say why.

- **New:** the type `Result<e, a>`, with `Ok` and `Err`, for what can fail and should say why. It works with `>>=`, and
  the module `Result` has `map`, `map_error`, `with_default`, `from_option`, `to_option` and `all`. A program that
  declares its own `Result`, `Ok` or `Err` uses its own, as before.
- **Changed:** `==`, `!=`, `<`, `>`, `<=` and `>=` use a type's own `impl` of `Eq` or `Ord`, also for values inside
  lists, tuples, records and other types. They used to compare the structure of values always. Types without such an
  `impl`, and those with `deriving Eq, Ord`, are compared as before.
  - To update a program: where `==` must compare everything in a value whose type has its own `impl` of `Eq`, compare
    the parts, or derive `Eq` and give the other comparison a name of its own.
  - An `impl` of `Eq` or `Ord` can now only require `Eq` and `Ord`.
- **Fixed:** a `case` arm with both a type annotation and a guard, as in `| Some (x : Int) when x > 0 -> ...`. It gave
  a false warning, and did not run.
- **Fixed:** `forge run` could order the constructors of a type wrongly when another type has one with the same name.
- **Fixed:** some type errors were reported at the line of a later definition.

**Known gaps**

- In `forge repl`, an `impl` for a `Result` type of your own is rejected as a duplicate. In a file it works.
- There are no `as` patterns.
- The compiler written in Forge has no macros.
- `forge build` needs Clang and the Boehm garbage collector. `forge run` and `forge repl` need nothing else.
- There are no downloads for Windows or for Macs with an Intel processor.

## 0.3.0

The first release with downloads, for Macs with Apple Silicon and for 64-bit Linux on Intel or AMD.

**The language**

- Static types that are inferred, with generic functions and records.
- Your own types, pattern matching with a warning for each missing case, traits, and `deriving`.
- Macros, modules and imports.
- A standard library with lists, strings, maps, sets, arrays, random numbers and files.

**The tools**

- `forge run` runs a program at once; `forge build` compiles it to a native executable; `forge check` reports errors
  and warnings; `forge repl` is interactive.
- An extension for VS Code and Cursor, in [`vscode-forge/`](https://github.com/LambdaAK/Forge/tree/HEAD/vscode-forge).
- A compiler for Forge written in Forge, in [`selfhost/`](https://github.com/LambdaAK/Forge/tree/HEAD/selfhost). It
  compiles itself.

**Known gaps**

- `==` and `<` compare the structure of values: they do not use your own `impl` of `Eq` or `Ord`. (Fixed in 0.4.0.)
- There is no `Result` type (added in 0.4.0), and there are no `as` patterns.
- The compiler written in Forge has no macros.
- `forge build` needs Clang and the Boehm garbage collector. `forge run` and `forge repl` need nothing else.
- There are no downloads for Windows or for Macs with an Intel processor.
