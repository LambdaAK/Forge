# Changes

Before version 1.0 the language can still change between versions. What changes, and how to update a program, is
written here.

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

- `==` and `<` compare the structure of values: they do not use your own `impl` of `Eq` or `Ord`.
- There is no `Result` type, and there are no `as` patterns.
- The compiler written in Forge has no macros.
- `forge build` needs Clang and the Boehm garbage collector. `forge run` and `forge repl` need nothing else.
- There are no downloads for Windows or for Macs with an Intel processor.
