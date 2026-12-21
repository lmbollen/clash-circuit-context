# clash-circuit-context

[![CI](https://github.com/lmbollen/clash-circuit-context/actions/workflows/ci.yml/badge.svg)](https://github.com/lmbollen/clash-circuit-context/actions/workflows/ci.yml)
[![Book](https://img.shields.io/badge/book-online-blue)](https://lmbollen.github.io/clash-circuit-context/)

**See inside your [Clash](https://clash-lang.org/) design while it
simulates.** clash-circuit-context records every named signal of a design
and writes them as a waveform whose hierarchy matches your source: one scope
per component, one signal per binding, each under the name you gave it.

You do not call a trace function per signal, and you do not change how you
simulate. You mark the functions you want to see, and a GHC plugin does the
rest.

## A quick look

Two annotations make a function a *component*: a `HasCircuitContext`
constraint and an `OPAQUE` pragma. Nothing else in the code is about
waveforms.

```haskell
import Clash.Explicit.Prelude
import Clash.CircuitContext

-- Counts the cycles in which 'enable' is high.
counter :: HasCircuitContext => Signal System Bool -> Signal System (Unsigned 8)
counter enable = count
 where
  count = register clockGen resetGen enableGen 0 next
  next  = mux enable (count + 1) count
{-# OPAQUE counter #-}

-- Two counters: one for the high cycles, one for the low cycles.
top :: HasCircuitContext => Signal System Bool -> Signal System (Unsigned 8)
top enable = out
 where
  out = counter enable + counter (not <$> enable)
{-# OPAQUE top #-}
```

Simulate it with `writeWaveform`, which runs the design and writes the file:

```haskell
import Clash.CircuitContext.Waveform

main :: IO ()
main = do
  -- Simulate 8 cycles, write waveforms/counters.fst, return the samples.
  out <- writeWaveform defaultOptions "waveforms/counters" (0, 8) (top (fromList (cycle [True, False, True])))
  print out
```

(Both snippets assume the language extensions that Clash projects use; the
[tutorial][tutorial] gives a complete project.)

Open `waveforms/counters.fst` in [Surfer](https://surfer-project.org/) or
GTKWave, and the waveform has the shape of your code:

```text
top
├── out
├── counter#0
│   ├── count
│   └── next
└── counter#1
    ├── count
    └── next
```

The two calls of `counter` are two instances, numbered by where they are
called in `top`.

## What you get

- **A waveform with the hierarchy of your source.** Each component is a
  scope, and each named local binding is a signal with the binding's name.
  Tuples and vectors of signals are traced element by element, and so are
  records of signals, after one line: an empty `Traceable` instance.
- **The state of mealy machines.** Use `mealyProbed`, give the step function
  a `HasProbe` constraint, and the named values inside the step function are
  recorded once per cycle.
- **Typed waveforms.** Beside each waveform comes a JSON file in the format
  of [clash-shockwaves](https://github.com/clash-lang/clash-shockwaves).
  With its Surfer plugin, a 72-bit wire shows as the `WishboneM2S` it is,
  with constructors and field names, not as hex. Derive `Waveform` for your
  types to get this.
- **Waveforms of failing tests only.** `withWaveform` writes a waveform only
  when a check fails. For Hedgehog properties, `simulateWaveform` writes the
  waveform of the *shrunk* counterexample. On a 24-core test suite, this cut
  peak memory from 25.2 GB to 8.2 GB.
- **A build that never breaks because of tracing.** A binding that cannot be
  recorded is left out, and GHC warns about it in a category of its own.
  Silence the warning with `-Wno-…`, or make it fatal in CI with
  `-Werror=…`.
- **No hardware cost.** When Clash generates HDL, all recording is removed.
  The HDL does the same as the HDL of the design without instrumentation.
- **Long runs.** FST (compressed) or VCD output. With `spill = OnDisk`, a
  recording keeps its values on disk while it runs, so memory stays flat,
  and a run that was cancelled or killed still gives its waveform.

## How it works

Before type checking, the plugin rewrites each function that has the two
annotations. For `counter` above, the result is approximately:

```haskell
counter enable =
  component "counter"
    ( let count = autoTrace "count" (register clockGen resetGen enableGen 0 next)
          next  = autoTrace "next"  (mux enable (count + 1) count)
       in count
    )
```

`component` opens a scope for each call. `autoTrace` records a signal in
that scope, or does nothing when the binding cannot be recorded (a function,
a list, a type without `BitPack`). `HasCircuitContext` carries the current
scope from each caller to its callees, and `writeWaveform` supplies the top
of the hierarchy.

There is no global state: each simulation has its own recorder, so tests can
run in parallel. All of this works on an unmodified `clash-prelude`, and you
can also use `component`, `traceSignalC` and `probe` by hand, without the
plugin's rewrite.

## Before you start

A few things to know, so you can decide quickly whether this package fits
your project:

- **It is young.** The version is 0.1, the package is not on Hackage yet,
  and the API can still change.
- **The constraint spreads to callers.** A function that calls a component
  needs `HasCircuitContext` too, or it must supply the context itself. Do
  that once, at a boundary: `writeWaveform` does it in a test, and
  `withoutCircuitContext` does it at the `topEntity` that you synthesize.
- **Only what you annotate is traced.** A component from a library is a
  black box in the waveform until that library is instrumented as well.
- **The HDL is equivalent, not identical.** The plugin moves `where`
  bindings, so Clash can name wires differently. Compare HDL with an
  equivalence checker, not with `diff`.

## Installation

Requirements: GHC 9.6, 9.8, 9.10 or 9.12, and clash-prelude 1.9, 1.10 or
1.11. See [Requirements][requirements] for the details.

**With Cabal**, add the package to your `cabal.project` from Git. Use a full
commit hash of 40 characters as the tag:

```cabal
source-repository-package
  type: git
  location: https://github.com/lmbollen/clash-circuit-context.git
  tag: <commit>
```

CI tests the package with a `clash-prelude` from Hackage, and with a commit
of the unreleased `clash-prelude` 1.11, which this repository's
[`cabal.project`](cabal.project) pins. If your project does not pin a
`clash-prelude` yet, copy that pin and its `index-state`.

**With Nix**, the flake has an overlay for each supported GHC, built on the
Clash package set of the
[clash-compiler](https://github.com/clash-lang/clash-compiler) flake:

```nix
inputs.clash-circuit-context.url = "github:lmbollen/clash-circuit-context";

# For one GHC, e.g. ghc9124:
hs-pkgs = pkgs."clashPackages-ghc9124".extend
  clash-circuit-context.overlays.${system}.ghc9124;
```

**Then**, in the `.cabal` file of the package that holds your designs, add
the dependency and turn on the plugin for the whole package:

```cabal
build-depends: clash-circuit-context
ghc-options:   -fplugin=Clash.CircuitContext.Plugin
```

This is safe: the plugin changes only functions whose signature has
`HasCircuitContext` or `HasProbe`, and every other module compiles to the
same code as before. [How to add clash-circuit-context to a
project][add-to-project] covers the remaining cases, such as turning on the
plugin per module.

## Documentation

Everything else is in [the book][book]. Each example in it is compiled and
run whenever the book is built, so the examples work with the current
version. The book follows [Diátaxis](https://diataxis.fr/), so each page has
one job:

- **New to the package?** Follow the tutorial, [Your first
  waveform][tutorial]. It sets up a project from nothing and ends with the
  waveform shown above.
- **Have a task to do?** The how-to guides cover one task each, for example
  [keeping waveforms from a test suite][test-suite], [probing a mealy
  machine][probe-mealy], [showing payload types in a
  viewer][typed-waveforms-howto] and [generating HDL][hdl].
- **Need a fact?** The reference lists [what the plugin
  instruments][instrumentation], [which types can be
  recorded][recordable-types] and [every warning category][warnings].
- **Want to know why?** The explanations cover [the design
  hierarchy][hierarchy], [how the plugin decides what it can
  record][oracle], [the cost of recording][cost] and [typed
  waveforms][typed-waveforms].

The [test suite's examples](tests/Example/) show the same features in
running code.

## Contributing

`check.sh` builds the package and runs all test suites. It also compares the
VCD files that the tests write with the golden files in
[`goldens/`](goldens/), and checks that each warning category fires.

```sh
./check.sh                       # default GHC
./check.sh -w ghc-9.10.3         # or another supported GHC
```

With Nix, the flake has a development shell for each supported GHC, with
`cabal`, `fourmolu` and `qlog`. The `-full` shells add the Haskell language
server. Inside a shell, use `cabal.project.nix`, so that cabal takes
`clash-prelude` from the shell instead of building it again:

```sh
nix develop                      # GHC 9.12.4, without HLS
nix develop .#ghc9103-full       # GHC 9.10.3, with HLS
nix develop --command ./check.sh --project-file=cabal.project.nix --builddir=dist-nix
```

The book's source is in [`book/`](book/). [How to build this
book][build-the-book] lists the tools, and CI builds the book for each pull
request.

Each change that users can notice needs a changelog entry: see
[`changelog/README.md`](changelog/README.md). Releases follow
[`RELEASING.md`](RELEASING.md).

## Background: tracing a real design

The package was developed by applying it to
[bittide-hardware](https://github.com/bittide/bittide-hardware). Three
branches keep that proof of concept, with the instrumented checkouts
committed so that you can make the waveforms again:

| Branch | What it adds |
| --- | --- |
| `dogfood/bittide` | bittide instrumented, with every dependency at its upstream version |
| `dogfood/deps` | instrumented `clash-protocols`, `clash-protocols-memmap`, `clash-cores` and `circuit-notation` as well |
| `dogfood/shockwaves` | typed waveforms from `clash-shockwaves` as well |

Each branch has a `deps/README.md` that tells how to make its waveforms.
What we learned, including the findings that argue against parts of the
current design, is in
[`docs/dogfooding-bittide.md`](docs/dogfooding-bittide.md) and
[`docs/dep-instrumentation-assessment.md`](docs/dep-instrumentation-assessment.md).

## License

BSD-2-Clause. See [LICENSE](LICENSE). Copyright © 2026 QBayLogic B.V.

[tutorial]: https://lmbollen.github.io/clash-circuit-context/tutorials/first-waveform.html
[requirements]: https://lmbollen.github.io/clash-circuit-context/reference/requirements.html
[add-to-project]: https://lmbollen.github.io/clash-circuit-context/how-to/add-to-project.html
[book]: https://lmbollen.github.io/clash-circuit-context/
[test-suite]: https://lmbollen.github.io/clash-circuit-context/how-to/test-suite.html
[probe-mealy]: https://lmbollen.github.io/clash-circuit-context/how-to/probe-mealy.html
[typed-waveforms-howto]: https://lmbollen.github.io/clash-circuit-context/how-to/typed-waveforms.html
[hdl]: https://lmbollen.github.io/clash-circuit-context/how-to/hdl.html
[instrumentation]: https://lmbollen.github.io/clash-circuit-context/reference/instrumentation.html
[recordable-types]: https://lmbollen.github.io/clash-circuit-context/reference/recordable-types.html
[warnings]: https://lmbollen.github.io/clash-circuit-context/reference/warnings.html
[hierarchy]: https://lmbollen.github.io/clash-circuit-context/explanation/hierarchy.html
[oracle]: https://lmbollen.github.io/clash-circuit-context/explanation/oracle.html
[cost]: https://lmbollen.github.io/clash-circuit-context/explanation/cost.html
[typed-waveforms]: https://lmbollen.github.io/clash-circuit-context/explanation/typed-waveforms.html
[build-the-book]: https://lmbollen.github.io/clash-circuit-context/contributing/build-the-book.html
