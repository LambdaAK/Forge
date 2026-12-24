# Forge

[![tests](https://github.com/LambdaAK/Forge/actions/workflows/test.yml/badge.svg)](https://github.com/LambdaAK/Forge/actions/workflows/test.yml)

Forge is a small functional language with static types that you rarely have to write. Run a program at once with the
interpreter, or compile it to a fast native executable through LLVM.

```ocaml
type Shape =
  | Circle of Float
  | Rectangle of (Float, Float)
deriving Show

let area shape =
  case shape do
  | Circle r -> 3.14 *. r *. r
  | Rectangle (w, h) -> w *. h

let () =
  [Circle 2.0, Rectangle (2.0, 3.0)]
  |> map (fn s -> (s, area s))
  |> for_each println
```
```text
(Circle 2.0, 12.56)
(Rectangle (2.0, 3.0), 6.0)
```

- **Type inference**, with generic functions, and records that work with any function that uses their fields.
- **Your own types and pattern matching**, with a warning for each case you forgot.
- **Traits**, like Haskell's type classes, and `deriving` for the usual ones.
- **Macros, modules and imports.**
- **A standard library**: lists, strings, maps, sets, arrays, random numbers, files.
- **An editor extension** for VS Code and Cursor: errors as you type, types on hover, go to definition, completion.
- **It compiles itself**: [`selfhost/`](selfhost) is the compiler written in Forge.

**[Beginner's guide](documentation/guide.md)** · [Examples](examples) · [Website](https://forgepl.netlify.app/) ·
[Reference manual](#documentation)

## Install

There are downloads for Macs with Apple Silicon (macOS 13 or later) and for 64-bit Linux on Intel or AMD.

macOS, with [Homebrew](https://brew.sh):

```bash
brew install LambdaAK/forge/forge
```

Linux, or a Mac without Homebrew:

```bash
curl -fsSL https://raw.githubusercontent.com/LambdaAK/Forge/HEAD/install.sh | sh
```

The script puts `forge` in `~/.local/bin`, which must be on your `PATH`. The files are also on the
[releases page](https://github.com/LambdaAK/Forge/releases).

Then try it:

```bash
echo 'let () = println "Hello!"' > hi.forge
forge run hi.forge
```

`forge run` and `forge repl` need nothing else. `forge build`, which makes an executable, needs Clang and the Boehm garbage
collector:

| | |
| --- | --- |
| macOS | `xcode-select --install`, and `brew install bdw-gc` if you did not use Homebrew above |
| Debian, Ubuntu | `sudo apt install clang libgc-dev` |
| Fedora | `sudo dnf install clang gc-devel` |

On another system, [build Forge from source](CONTRIBUTING.md#building-from-source).

<details>
<summary>With Docker instead</summary>

```bash
docker build -t forge:local .
docker run --rm forge:local run /opt/forge/examples/hello.forge
docker run --rm -it forge:local repl
docker run --rm -v "$PWD":/work forge:local run hi.forge
```

The last one runs a file from the current folder. `forge build` in the container makes a Linux executable.
</details>

## Use

```text
forge run FILE [ARG ...]            run a program with the interpreter
forge build FILE [-o OUT] [--emit]  compile it to an executable
forge check FILE                    report errors and warnings without running it
forge repl [FILE]                   start a REPL, after loading FILE if given
```

For the editor extension, see [`vscode-forge/`](vscode-forge/README.md).

## Documentation

- The [beginner's guide](documentation/guide.md) starts from nothing.
- The [standard library](documentation/library.md): each function with its type.
- The [examples](examples), and larger programs in [`projects/`](projects).
- The [website](https://forgepl.netlify.app/docs/) has the language, page by page.
- The reference manual has every detail: the grammar, the typing rules, each library function, each error message. `make docs`
  makes `documentation/Forge.pdf` (this needs LaTeX).
- [CONTRIBUTING.md](CONTRIBUTING.md) is about working on Forge itself.

## Status

Forge is young. It has over 6,000 tests, but the language can still change between versions; the [changelog](CHANGELOG.md) says how.

## License

[MIT](LICENSE)
