# How to build this book

This guide shows how to build the book from the directory `book/`, with all
diagrams and all checked examples.

## Install the tools

You need these programs on your `PATH`:

| Program | Source | Does |
|---|---|---|
| `mdbook` | [mdBook](https://github.com/rust-lang/mdBook), version 0.5 | builds the book |
| `mdbook-drawio` | [QBayLogic/mdbook-drawio](https://github.com/QBayLogic/mdbook-drawio) | exports the diagrams in `diagrams/` to SVG |
| `drawio` | [draw.io desktop](https://www.drawio.com/) | the exporter that `mdbook-drawio` runs |
| `mdbook-clash` | [clash-lang/mdbook-clash](https://github.com/clash-lang/mdbook-clash) | checks the Clash examples |
| `mdbook-clash-doctest` | `book/cabal.project` | runs the `>>>` lines of the examples |
| `cabal`, `ghc-9.10.3` | [GHCup](https://www.haskell.org/ghcup/) | builds the `clash` that checks the examples |

The workflow `.github/workflows/book.yml` builds the book with fixed
revisions of these tools. Use the same revisions to get the same book.

With Nix, get `mdbook` and `drawio`:

```bash
nix build nixpkgs#mdbook -o result-mdbook
nix build nixpkgs#drawio -o result-drawio
```

The binaries are then in `result-*/bin`. On a computer without a display,
take `nixpkgs#drawio-headless` instead of `nixpkgs#drawio`. It runs draw.io
in a virtual display. Then also set `MDBOOK_PREPROCESSOR__DRAWIO__JOBS=1`
when you build the book: exports that `drawio-headless` starts at the same
time fail with "No such file or directory".

Build the two preprocessors with Cargo. Each takes about a minute:

```bash
cargo install --locked --git https://github.com/QBayLogic/mdbook-drawio mdbook-drawio
cargo install --locked --git https://github.com/clash-lang/mdbook-clash mdbook-clash
```

Do not use the Nix package of mdbook-clash. It also builds a Clash of its
own from source, which takes a long time, and this book does not use it.

## Build the Clash of the book

The examples use clash-circuit-context and its plugin, so the `clash` that
checks them must be built with this package. `book/cabal.project` does that:
it builds clash-circuit-context from `..`, and `clash-ghc` from the
clash-prelude commit that the package uses. It also builds
`mdbook-clash-doctest`, which runs the examples in that `clash`.

```bash
cd book
project=(--project-dir="$PWD" --project-file="$PWD/cabal.project")
cabal "${project[@]}" build clash-ghc:exe:clash clash-circuit-context mdbook-clash-doctest:exe:mdbook-clash-doctest
export PATH="$(dirname "$(cabal "${project[@]}" list-bin mdbook-clash-doctest:exe:mdbook-clash-doctest)"):$PATH"
```

The first build takes a long time. `scripts/clash` then runs this `clash`
from each directory, with the flags that the examples need.

## Build the book

```bash
cd book
mdbook build
```

The book is in `_build/book/` at the root of the repository. An example
that does not compile, or that gives other output, stops the build with the
name of the page and the line.

CI builds the book for each pull request, so a pull request that breaks an
example fails its checks. From `main`, CI also publishes the book at
<https://lmbollen.github.io/clash-circuit-context/>.

## Write a checked example

A fenced block with the language `haskell,clash` is checked:

- The blocks with the same `group=<name>` form one module. Start the group
  with a `hidden` block that holds the module header and the imports.
- A line with `>>>` runs in a Clash session, and the lines after it are the
  expected output. `...` matches each text.
- `topEntity=<name>` also generates Verilog for that entity.

The module `examples/BookSupport.hs` is on the search path of each example.
It has `printWaveform`, which simulates a design and prints the scopes and
signals of its VCD. Use it to show a waveform in a page.

Examples that write files give relative paths, for example
`"waveforms/counters"`. Their files go in the working directory of the
check, `book/`, for example in `book/waveforms/`. These files are not part
of the repository.
