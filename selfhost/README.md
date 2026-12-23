# The Forge compiler, in Forge

A compiler for Forge written in Forge. It compiles itself, and the compiler this makes compiles it to exactly the
same output. It has no macros yet.

| Part | Files | State |
| --- | --- | --- |
| Lexer | `token.forge`, `lexer.forge`, `deriving.forge` | done |
| Parser | `ast.forge`, `parser.forge` | done |
| Imports, modules, simplified tree | `source.forge`, `modules.forge`, `core.forge`, `simplify.forge`, `traits.forge` | done, without macros |
| Type checker | `types.forge`, `typed.forge`, `builtins.forge`, `infer.forge`, `check.forge`, `exhaustive.forge` | done |
| A copy of each function per type | `copies.forge` | done |
| LLVM output | `llvm.forge` | done |

To compile the compiler, use it, and compile it with itself:

```bash
forge build selfhost/compile.forge -o forgec
./forgec . FILE.forge program && ./program
./forgec . selfhost/compile.forge forgec2
```

The first argument is the folder with `prelude/` and `runtime/`. The text for LLVM is left in `program.ll`.

Each part does the same as the one in OCaml (`src/`), and compiled programs do the same too. `test/selfhost_tests.ml` compares the two on every Forge
program in this repository, on odd texts, and on random ones:

```bash
dune build && dune exec test/selfhost_tests.exe
```

The type checker finds the types, the errors, and the warnings about `case`. It also makes the typed tree
(`typed.forge`), in which each use of a name has the types it is used at. With these, `copies.forge` makes a copy of
each function for each type, starting from what the program computes, and finds the `impl` that each method of a trait
comes from. So a compiled program has no type variables and no records of methods.

To see the tokens of a file, or its syntax tree with `parse.forge`:

```bash
forge build selfhost/lex.forge -o lex && ./lex FILE.forge
```

To see the simplified tree (with `simple.forge`), or the types and warnings:

```bash
forge build selfhost/types_of.forge -o types && ./types prelude/prelude.forge FILE.forge
```
