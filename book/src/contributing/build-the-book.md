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
| `mdbook-clash` | [clash-lang/mdbook-clash#1](https://github.com/clash-lang/mdbook-clash/pull/1) | checks the Clash examples, and makes the waveform pictures |
| `mdbook-clash-doctest` | `book/cabal.project` | runs the `>>>` lines of the examples |
| `cabal`, `ghc-9.10.3` | [GHCup](https://www.haskell.org/ghcup/) | builds the `clash` that checks the examples |
| `surfer` | [a Surfer with a command mode](https://gitlab.com/jaschutte1/surfer/-/tree/command-mode) | saves the waveform pictures |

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
cargo install --locked --git https://github.com/clash-lang/mdbook-clash --branch clash-shockwave-integration mdbook-clash
```

The book uses the `<surfer>` blocks of the branch of
[mdbook-clash#1](https://github.com/clash-lang/mdbook-clash/pull/1). When
that pull request is merged, install mdbook-clash from its main branch.

Do not use the Nix package of mdbook-clash. It also builds a Clash of its
own from source, which takes a long time, and this book does not use it.

Get Surfer and the Surfer plugin of clash-shockwaves with Nix. Surfer is
built from source, which takes about 15 minutes. Put the plugin in
`book/.surfer/translators/`, because mdbook-clash looks for it there:

```bash
nix build gitlab:jaschutte1/surfer/command-mode -o result-surfer
nix build github:clash-lang/clash-shockwaves#surfer-shockwaves -o result-shockwaves
mkdir -p book/.surfer/translators
cp result-shockwaves/lib/surfer_shockwaves.wasm book/.surfer/translators/
```

Surfer does not need a display to save a picture.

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

## Show a waveform as a picture

A `<surfer>` block shows a waveform as Surfer draws it. Give it a group, and
the name of an `IO ()` in that group that writes `waveform.vcd` and its
sidecar `waveform.json`. Define that name in a `hidden` block:

````markdown
```haskell,clash group=tutorial hidden
tutorialPicture :: IO ()
tutorialPicture =
  () <$ writeWaveform defaultOptions{format = VCD} "waveform" (0, 8) (top (fromList (P.cycle [True, False, True])))
```

<surfer>
    group = tutorial
    cycle_start = 0
    cycle_end = 8
    width = 800
    height = 210
    generator_main = tutorialPicture
    override_default_style = true
    surfer_batch = scope_add_as_group_recursive top, variable_force_name_type Local, set_time_unit none, variable_list_width 200, set_visible_variable_values false, zoom_to 0 8
</surfer>
````

- Use the style of `surfer_batch` above, with the name of your top entity
  in `scope_add_as_group_recursive`. It shows each scope as a group with
  short signal names. The default style of mdbook-clash shows only the
  scope `logic`.
- End `surfer_batch` with `zoom_to 0 <cycles>`. The default zoom starts at
  -1 and does not show the last cycle.
- Set `height` to show all the signals: about 20 pixels for each row, and
  30 for the time axis.
- Ignore the warning "No signals specified to monitor". It does not apply
  to a block with `generator_main`.
