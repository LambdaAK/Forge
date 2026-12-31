# Working on Forge

## Building from source

This takes about ten minutes, most of it for OCaml. You need OCaml 5.1 or later (with `opam` and `dune`), Clang, and the
Boehm garbage collector.

macOS (Clang comes with `xcode-select --install`):

```bash
brew install opam bdw-gc pkgconf
```

Ubuntu or Debian:

```bash
sudo apt install -y git make opam m4 pkg-config clang libgc-dev
```

Then, on both:

```bash
opam init -a
opam switch create 5.2.1
eval "$(opam env)"
opam install dune ounit2
git clone https://github.com/LambdaAK/Forge
cd Forge
make install
```

This puts `forge` in `~/.local/bin`, which must be on your `PATH`. For another place, use `make install PREFIX=/usr/local`.

## Everyday commands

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
- `dune exec test/fuzz.exe -- -count 10000` writes random programs that use the whole language, runs them in the
  interpreter and compiled, and compares what they print with what an evaluator in `test/program_gen.ml` says they must.
  With `-selfhost COMPILER`, also with the compiler written in Forge. A program that fails is made small and saved in
  `fuzz-failures`. Fix the cause, and add the program to `test/found_programs.ml`. A new part of the language must also
  be added to the evaluator and the generator.
- On a slow machine, `FORGE_TEST_TIME_SCALE=6 dune test -j 2` gives each program more time.
- To run one suite: `dune build && _build/default/test/both_backends_tests.exe`.

## Making a release

1. Change `version` in `bin/forge.ml`, and describe the changes in [CHANGELOG.md](CHANGELOG.md).
2. Push a branch named `release-VERSION`. GitHub makes the downloads and tries them on Macs and on four Linux systems,
   without OCaml.
3. When that passes, merge the branch and push a tag such as `v0.3.0`. GitHub makes the downloads again and puts them in a
   draft on the releases page.
4. Publish the draft, then copy its `forge.rb` to `Formula/forge.rb` in the repository `LambdaAK/homebrew-forge`.

The scripts are in `scripts/release/`.
