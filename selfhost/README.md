# The Forge compiler, in Forge

A compiler for Forge written in Forge. When it is complete, it will compile itself.

| Part | Files | State |
| --- | --- | --- |
| Lexer | `token.forge`, `lexer.forge`, `deriving.forge` | done |
| Parser | `ast.forge`, `parser.forge` | done |
| Type checker | | next |
| LLVM output | | |

Each part does the same as the one in OCaml (`src/`). `test/selfhost_tests.ml` compares the two on every Forge
program in this repository, on odd texts, and on random ones:

```bash
dune build && dune exec test/selfhost_tests.exe
```

To see the tokens of a file, or its syntax tree with `parse.forge`:

```bash
forge build selfhost/lex.forge -o lex && ./lex FILE.forge
```
