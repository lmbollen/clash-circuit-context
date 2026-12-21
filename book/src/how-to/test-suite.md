# How to keep waveforms from a test suite

This guide shows how to write the waveform of a test, and how to write it
only when the test fails. The functions are in
`Clash.CircuitContext.Waveform`.

A test with a waveform looks like this, in a
[tasty](https://hackage.haskell.org/package/tasty) suite with HUnit:

```haskell
case_accumulate :: Assertion
case_accumulate =
  withWaveform defaultOptions "waveforms/accumulate" (0, 4) (accumulate (pure 1)) $ \out ->
    out @?= [0, 0, 1, 2]
```

`withWaveform` simulates 4 cycles of the design and gives the samples to
the check. When the check passes, nothing is written. When it fails, the
test also leaves `waveforms/accumulate.fst`.

## Set up the test suite

Add a test suite that depends on the library with the instrumented design,
here `counters`:

```cabal
test-suite tests
  type:             exitcode-stdio-1.0
  hs-source-dirs:   tests
  main-is:          Main.hs
  default-language: Haskell2010
  build-depends:
    base,
    clash-prelude,
    clash-circuit-context,
    counters,
    tasty,
    tasty-hunit,
```

The test suite needs the plugin only if it defines functions with
`HasCircuitContext` itself. Give it the `default-extensions` and type-checker
plugins that your test code uses.

Each function of this guide takes one `Signal`:

- If the design has more outputs in one domain, combine them with `bundle`.
- If the design is a `clash-protocols` circuit, make a signal of it with
  `toSignals`.
- If the outputs are in more than one domain, see [How to record a design
  with more than one domain](multi-domain.md).

## Always write the waveform

Use `writeWaveform`. It simulates the design, writes the waveform, and
returns the samples:

```haskell
case_accumulate :: Assertion
case_accumulate = do
  out <- writeWaveform defaultOptions "waveforms/accumulate" (0, 4) (accumulate (pure 1))
  out @?= [0, 0, 1, 2]
```

The arguments are the same for each function of this guide:

1. The options: see [Choose the file and where the values
   wait](#choose-the-file-and-where-the-values-wait). `defaultOptions`
   writes an FST file.
2. The path of the waveform, without an extension: see [Choose the path of
   the waveform](#choose-the-path-of-the-waveform).
3. The window `(start, stop)`: the simulation runs `stop` cycles, and the
   waveform shows the cycles from `start` to `stop - 1`. Use `(0, n)` to see
   all `n` cycles.
4. The design.

If the simulation throws an exception, `writeWaveform` writes the waveform
up to the cycle that threw, and the exception comes out as usual. In that
cycle, the value that threw is `x`.

If the waveform cannot be written, for example because the disk is full,
`writeWaveform` throws an error, so the test fails.

## Write the waveform only when the test fails

Recording costs time and memory (see [About the cost of
recording](../explanation/cost.md)), and the waveform of a passing test is
rarely useful. So for most tests, use `withWaveform`, and give it the check
of the test. It runs the simulation without recording. Only if the check
throws an exception does it run the simulation again, with recording, and
write that waveform.

A failed HUnit assertion, such as `@?=`, is an exception, so the check can
be an ordinary assertion, as in the example at the top of this page.

The examples below use a check that calls `error`, so that the book can
show what happens:

```haskell,clash group=suite hidden
{-# OPTIONS_GHC -fplugin=Clash.CircuitContext.Plugin #-}
module Suite where

import Clash.Explicit.Prelude
import Clash.CircuitContext
import Clash.CircuitContext.Waveform
import Control.Exception (ErrorCall, try)
import Control.Monad (unless)
import System.Directory (doesFileExist, removePathForcibly)
import qualified Prelude as P

accumulate :: (HasCircuitContext) => Signal System (Unsigned 8) -> Signal System (Unsigned 8)
accumulate inp = total
 where
  total = register clockGen resetGen enableGen 0 (total + inp)
{-# OPAQUE accumulate #-}
```

```haskell,clash group=suite
-- | Throw if the samples are not the ones we expect.
check :: [Unsigned 8] -> [Unsigned 8] -> IO ()
check expected out = unless (out == expected) (P.error ("got " <> show out))

testWith :: [Unsigned 8] -> IO (Either ErrorCall ())
testWith expected = try $
  withWaveform defaultOptions "waveforms/accumulate" (0, 4) (accumulate (pure 1)) (check expected)
```

When the check passes, no waveform is written:

```haskell,clash group=suite
>>> removePathForcibly "waveforms/accumulate.fst"
>>> testWith [0, 0, 1, 2]
Right ()
>>> doesFileExist "waveforms/accumulate.fst"
False
```

When the check fails, the exception of the check comes out as usual. The
waveform of the failed run is written, and a message on stderr gives its
absolute path:

```haskell,clash group=suite
>>> testWith [0, 1, 2, 3]
clash-circuit-context: wrote .../waveforms/accumulate.fst
Left got [0,0,1,2]
CallStack (from HasCallStack):
...
>>> doesFileExist "waveforms/accumulate.fst"
True
```

When the test passes again, `withWaveform` deletes the waveform of the
failed run. It deletes only a waveform that its sidecar marks as the
waveform of a failed run, so a waveform that `writeWaveform` wrote stays:

```haskell,clash group=suite
>>> testWith [0, 0, 1, 2]
Right ()
>>> doesFileExist "waveforms/accumulate.fst"
False
```

Before you use `withWaveform`, read [Things to know about
`withWaveform`](#things-to-know-about-withwaveform).

## Choose the path of the waveform

Give the path without an extension. The function adds the extension of the
format, and writes the sidecar with the extension `.json` beside the
waveform: `"waveforms/accumulate"` gives `waveforms/accumulate.fst` and
`waveforms/accumulate.json`. If a directory of the path does not exist, the
function makes it.

- A relative path is relative to the working directory of the process.
  `cabal test` runs the test suite in the directory of the package.
  `cabal run`, and the executable of the test suite, run in the directory
  from which you start them.
- Give each call its own path, also two calls in one test. Two calls with
  the same path write the same files, so the waveform of one call replaces
  the other, and a passing test can delete the waveform of a failed test.

For all the rules, for example which paths are refused and which messages
give the path, see [Place and names](../reference/waveform-files.md#place-and-names).

## Choose the file and where the values wait

The first argument of each function is a `WaveformOptions` record with two
fields. Change the fields of `defaultOptions`:

```haskell
vcdOnDisk :: WaveformOptions
vcdOnDisk = defaultOptions{format = VCD, spill = OnDisk}
```

| Field | Value | Effect |
|---|---|---|
| `format` | `FST` (default) | writes `<path>.fst`: compressed, often tens of times smaller than a VCD file |
| | `VCD` | writes `<path>.vcd`: text |
| `spill` | `InMemory` (default) | keeps the recorded values in memory until the waveform is written. A run that is stopped leaves nothing |
| | `OnDisk` | writes the recorded values to `<path>.spill` while the simulation runs, so they do not stay in memory. A run that is stopped leaves the spill file, and you can write its waveform (see [How to keep the waveform of a stopped run](recover.md)) |

Surfer and GTKWave open both formats. Use one value for the whole suite: for
example, define it once and give it to each function.

`spill = OnDisk` saves memory only when the spill file is on a disk. A file
system in RAM (tmpfs), such as `/tmp` on many systems and the working
directory of some CI containers, keeps the spill file in RAM. The spill file
is always beside the waveform, so give such a test a path on a disk.

The samples that `writeWaveform` returns stay in memory with either option.
For a run that is too long for that, see [How to record a long
run](long-run.md).

## Show only some cycles

Give a window that starts later than cycle 0. The cycles before `start` are
simulated, but not recorded:

```haskell
case_late :: Assertion
case_late = do
  out <- writeWaveform defaultOptions "waveforms/late" (100_000, 100_100) (accumulate (pure 1))
  P.length out @?= 100_100
```

The function still returns all `stop` samples. Only the waveform starts at
`start`. The window cannot start before cycle 0.

## Let the test decide how long to simulate

Some tests read output until a value appears, for example the text that a
CPU writes to a UART. With `withWaveform`, give `maxBound` as `stop`. The
check then decides how many cycles to evaluate, and the waveform ends at the
last cycle that it evaluated:

```haskell
case_firmware :: Assertion
case_firmware =
  withWaveform defaultOptions "waveforms/firmware" (0, maxBound) (uartBytes design) $ \bytes ->
    takeWhile (/= '\n') (decode bytes) @?= "RESULT: OK"
```

Do not give `maxBound` to `writeWaveform` or `simulateWaveform`: they
evaluate each sample up to `stop`, so they do not end.

## Write no waveforms at all

Use `withWaveform` for each test: it writes a waveform only when a test
fails. To simulate an instrumented design without recording at all, call it
under `withoutCircuitContext` and sample it as usual (see [How to leave a
binding or a function out](opt-out.md#one-call-and-everything-under-it)).

Do not build the project without the plugin for this: an instrumented
design does not compile without it.

## Things to know about `withWaveform`

- **The check runs twice when it fails**: once without recording, and once
  with. Give `withWaveform` a check that only tests values. Do not give it
  work that must happen once, for example a write to a file.
- **The second run must fail in the same way.** If it passes, no waveform is
  written, and a message on stderr says so. A design that resolves undefined
  values at random can do this. For such a design, use `writeWaveform`, and
  check the samples that it returns.
- **The waveform ends where the check stopped looking.** The check gets the
  samples lazily, and the waveform has only the cycles that the check
  evaluated. `@?=` and `==` on two lists stop at the first element that is
  different, so the waveform ends at that element, although the message of
  the failure can show more samples. To record all cycles of the window,
  evaluate all samples before the comparison, for example
  ``out `deepseqX` (out @?= expected)``.
- **The path of the waveform is on stderr**, not in the message of the
  failed test. A test runner that redraws its progress line, such as tasty
  in a terminal, can print that line in the middle of its own output. Look
  for `clash-circuit-context: wrote`, or open `<path>.fst`.

## If the design is bound with `let`

Give the design to the function directly, as its argument. If you bind it
with `let` first, give the binding a signature with `CircuitContextOnly`,
the context that these functions supply. `Clash.CircuitContext.Waveform`
exports it:

```haskell
let design :: (CircuitContextOnly) => Signal System (Unsigned 8)
    design = top (pure True)
```

Without the signature, GHC stops with an error that names
`CircuitContextOnly`:

```text
error: [GHC-91416]
    • Unbound implicit parameter CircuitContextOnly
        arising from a use of ‘top’
```

For property tests, see [How to keep the waveform of a failing
property](hedgehog.md). For the names and the life of the files, see
[Waveform files](../reference/waveform-files.md).
