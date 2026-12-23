# The Forge compiler, in Forge

A compiler for Forge written in Forge. When it is complete, it will compile itself.

| Part | Files | State |
| --- | --- | --- |
| Lexer | `token.forge`, `lexer.forge`, `deriving.forge` | done |
| Parser | `ast.forge`, `parser.forge` | done |
| Imports, modules, simplified tree | `source.forge`, `modules.forge`, `core.forge`, `simplify.forge`, `traits.forge` | done, without macros |
| Type checker | `types.forge`, `builtins.forge`, `infer.forge`, `check.forge`, `exhaustive.forge` | done |
| LLVM output | | next |

Each part does the same as the one in OCaml (`src/`). `test/selfhost_tests.ml` compares the two on every Forge
program in this repository, on odd texts, and on random ones:

```bash
dune build && dune exec test/selfhost_tests.exe
```

The type checker finds the types, the errors, and the warnings about `case`. It does not yet turn the traits a
function needs into arguments: that comes with the LLVM output.

To see the tokens of a file, or its syntax tree with `parse.forge`:

```bash
forge build selfhost/lex.forge -o lex && ./lex FILE.forge
```

To see the simplified tree (with `simple.forge`), or the types and warnings:

```bash
forge build selfhost/types_of.forge -o types && ./types prelude/prelude.forge FILE.forge
```
