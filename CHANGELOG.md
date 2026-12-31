# Changes

Before version 1.0 the language can still change between versions. What changes, and how to update a program, is
written here.

## Not released yet

Random programs, thousands of them, now test the interpreter and both compilers. They found these, all **fixed**:

- `println (Some "Hello world")` printed `Some (Hello world)`. A text in a value of any type is now shown as it is.
- `!M.r` and `-M.n`, for names of a module, were read as `(!M).r` and `(-M).n`.
- A name defined later in the file, or in the same module, already hid the same name of a used module, of a module
  around it, or of the library. A module could not define `let max a b = max a b + 1`.
- A pattern with several `_`, at the top level or in a module, was an error or did not compile.
- `_`, `Int` and the names of other types could be used as values.
- `(5 | 0)` next to `(_ : Int)` in a pattern was an error.
- Some `case`s on a recursive type with a parameter stopped the compiler with a stack overflow.
- In a large program, a function that needs several traits could use the wrong ones, depending on the number of types
  before it.
- `forge build` rejected some correct uses of a trait's default methods.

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
