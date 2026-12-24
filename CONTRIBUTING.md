# Working on Forge

[Install the tools](README.md#install) first. Then:

```bash
dune build          # everything
dune test           # every test; takes some minutes
make run FILE=examples/hello.forge
make repl
```

## How it works

Both ways to run a program share the first steps: text → tokens → syntax tree → simpler tree → types. The interpreter then
evaluates the tree. The compiler makes a copy of each function for each type it is used at, turns the result into a small
intermediate language (Min IR) and then into LLVM's, and gives that to Clang.

The prelude, `prelude/prelude.forge`, holds the standard library. It is built into `forge` and put before each program. A
name that a program defines replaces the prelude's.

| Folder | What is in it |
| --- | --- |
| `src/` | the implementation, in OCaml |
| `bin/` | the commands: `forge`, `forge_ide` (for editors) and small tools |
| `prelude/`, `runtime/` | the standard library, and the C code linked into compiled programs |
| `selfhost/` | the compiler written in Forge ([README](selfhost/README.md)) |
| `test/` | the tests |
| `examples/`, `projects/` | programs to read, which are also tests |
| `documentation/` | the guide and the reference manual |
| `vscode-forge/` | the editor extension ([README](vscode-forge/README.md)) |
| `website/` | the website ([README](website/README.md)) |

In `src/`:

| Files | Step |
| --- | --- |
| `lex.ml`, `parser.ml` | text to syntax tree |
| `macro_expand.ml`, `module_expand.ml`, `import_resolve.ml` | macros, modules, imports |
| `condense.ml` | the simpler tree, and the instances of traits |
| `typecheck.ml`, `exhaustiveness.ml` | types, and warnings about `case` |
| `ceval.ml` | the interpreter |
| `specialize.ml`, `mono.ml`, `lower_typed.ml`, `llvm_emit.ml`, `compile_pipeline.ml` | the compiler |
| `ide.ml` | what editors ask for |

`forge build FILE --emit` keeps `FILE.mir`, `.ll` and `.s`, to see what the compiler made. `make dump-ir FILE=...` prints
Min IR alone.

## Tests

Most programs in the tests run in the interpreter and compiled, and must print the same. A change to the language must also
be made in `selfhost/`, since `selfhost_tests` compares the two compilers on every program in the repository.

- For a bug, add the program to `test/both_backends_tests.ml` with what it should print.
- Every program in the manual is a file in `documentation/examples/`, and every sample in the README and the guide that is
  followed by its output is checked: `test/manual_tests.ml` runs them all.
- `FORGE_FUZZ_SEED` and `FORGE_FUZZ_COUNT` make `fuzz_tests` try other random programs.
- On a slow machine, `FORGE_TEST_TIME_SCALE=6 dune test -j 2` gives each program more time.
- To run one suite: `dune build && _build/default/test/both_backends_tests.exe`.
