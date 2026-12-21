# Your first waveform

In this tutorial, we build a small design with two counters, simulate it,
and write its waveform. By the end, you will have a waveform in which each
counter has a scope of its own, holding its own signals, and you will not
have written a single trace call.

You need GHC and Cabal, in one of the versions listed in
[Requirements](../reference/requirements.md).

## Make the project

Make a directory `counters` with two files in it. The first is
`cabal.project`. The package is not on Hackage yet, so it comes from Git,
together with the commit of clash-prelude that it is tested with:

```cabal
packages: .

source-repository-package
  type: git
  location: https://github.com/lmbollen/clash-circuit-context.git
  tag: ba54175d4a2923dc9292a15bb3c7cb4c5efa1c5e

source-repository-package
  type: git
  location: https://github.com/clash-lang/clash-compiler.git
  tag: e16599387a68d6361134b4fe7e63bf4ad3ae8408
  subdir: clash-prelude

index-state: 2026-09-23T00:00:00Z
```

The second is `counters.cabal`. It describes one library, with the plugin
switched on for the whole package, and the language extensions and
type-checker plugins that Clash code usually needs:

```cabal
cabal-version: 2.4
name:          counters
version:       0.1.0.0

library
  hs-source-dirs:     src
  exposed-modules:    Counters
  default-language:   Haskell2010
  default-extensions:
    BinaryLiterals
    DataKinds
    DeriveAnyClass
    DeriveGeneric
    FlexibleContexts
    NoImplicitPrelude
    NoStarIsType
    ScopedTypeVariables
    TypeApplications
    TypeFamilies
    TypeOperators
  ghc-options:
    -fplugin=GHC.TypeLits.Normalise
    -fplugin=GHC.TypeLits.Extra.Solver
    -fplugin=GHC.TypeLits.KnownNat.Solver
    -fplugin=Clash.CircuitContext.Plugin
  build-depends:
    base,
    clash-prelude,
    clash-circuit-context,
    ghc-typelits-extra,
    ghc-typelits-knownnat,
    ghc-typelits-natnormalise,
```

The three `GHC.TypeLits` plugins handle the type-level arithmetic of Clash
types, such as `Unsigned (n + 1)`. The fourth is the plugin of this package.

## Write the design

Create `src/Counters.hs` with this content:

```haskell,clash group=tutorial
module Counters where

import Clash.Explicit.Prelude
import Clash.CircuitContext
import Clash.CircuitContext.Waveform
import Data.List (isPrefixOf)
import qualified Prelude as P

-- | Counts the cycles in which 'enable' is high.
counter :: (HasCircuitContext) => Signal System Bool -> Signal System (Unsigned 8)
counter enable = count
 where
  count = register clockGen resetGen enableGen 0 next
  next = mux enable (count + 1) count
{-# OPAQUE counter #-}

-- | Two counters: one for the high cycles, one for the low cycles.
top :: (HasCircuitContext) => Signal System Bool -> Signal System (Unsigned 8)
top enable = out
 where
  out = counter enable + counter (not <$> enable)
{-# OPAQUE top #-}
```

Look at the two annotations on each function: the `HasCircuitContext`
constraint and the `OPAQUE` pragma. Together they tell the plugin that the
function is a component. Nothing else in this code is about waveforms.

## Simulate the design and write the waveform

Add two more functions to the same file. The first runs the simulation; the
second is a small helper that prints the part of a VCD file that lists its
scopes and signals, so that we can look inside the file from the REPL:

```haskell,clash group=tutorial
-- | Simulate 'top' for eight cycles, and write waveforms/counters.vcd.
runCounters :: IO [Unsigned 8]
runCounters =
  writeWaveform
    defaultOptions{format = VCD}
    "waveforms/counters"
    (0, 8)
    (top (fromList (P.cycle [True, False, True])))

-- | Print the part of a VCD file that declares its scopes and signals.
declarations :: FilePath -> IO ()
declarations path = do
  vcd <- readFile path
  let fromScopes = P.dropWhile (not . ("$scope" `isPrefixOf`)) (P.lines vcd)
  mapM_ putStrLn (P.takeWhile (not . ("$enddefinitions" `isPrefixOf`)) fromScopes)
```

`writeWaveform` simulates the design for 8 cycles, writes the waveform of
cycles 0 to 7, and returns the 8 output values. Its arguments are:

- the options: `defaultOptions` would write a compressed FST file, but here
  we ask for VCD, because VCD is text and we want to read it below;
- the path of the waveform, without an extension: `writeWaveform` adds
  `.vcd`, and creates the directory `waveforms` if it does not exist yet;
- the window of cycles to keep, `(0, 8)`;
- the design.

Note that `runCounters` has no `HasCircuitContext` constraint, even though
`top` needs one. `writeWaveform` supplies it: this is where the hierarchy
starts.

Now start a session with `cabal repl`, and run the simulation:

```haskell,clash group=tutorial
>>> runCounters
[0,0,1,2,3,4,5,6]
```

The output is the sum of the two counters. It stays 0 for two cycles while
the registers come out of reset, and from then on exactly one of the
counters counts in every cycle, so the sum goes up by one each cycle.

The simulation also wrote `waveforms/counters.vcd`, with
`waveforms/counters.json` beside it, in the directory where you started
`cabal repl`. Let's see what the VCD file contains:

```haskell,clash group=tutorial
>>> declarations "waveforms/counters.vcd"
$scope module top $end
  $var wire 8 ! out $end
  $scope module counter#0 $end
    $var wire 8 % count $end
    $var wire 8 $ next $end
  $upscope $end
  $scope module counter#1 $end
    $var wire 8 # count $end
    $var wire 8 " next $end
  $upscope $end
$upscope $end
```

There are three things to notice:

- `top` and each `counter` are scopes, nested just like the functions in the
  source.
- Each named local binding (`out`, `count`, `next`) is a signal with the
  name of that binding.
- The two calls of `counter` became two scopes, `counter#0` and
  `counter#1`, numbered in the order of the calls in the source. (Why `#`?
  See [About the design
  hierarchy](../explanation/hierarchy.md#how-instances-are-named).)

## Look at the waveform

Open `waveforms/counters.vcd` in a waveform viewer, such as
[Surfer](https://surfer-project.org/) or GTKWave, and expand `top`,
`counter#0` and `counter#1`. You should see something like this:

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

The `count` of `counter#0` goes up in the cycles where the input is high,
and the `count` of `counter#1` in the cycles where it is low. Their sum is
`out`.

## What you made

You built a design with two components and recorded every named signal in
it, without writing a single trace call. The plugin did that work: it
wrapped the body of each function in a `component`, and each named binding
in a trace ([What the plugin does to your
code](../introduction.md#what-the-plugin-does-to-your-code) shows the
rewrite). `writeWaveform` supplied the context, ran the simulation and wrote
the files.

Where to go from here:

- To get waveforms out of your tests, and only for the tests that fail, see
  [How to keep waveforms from a test suite](../how-to/test-suite.md).
- To see the values of your own types instead of bits, see [How to show
  payload types in a waveform viewer](../how-to/typed-waveforms.md).
- To understand how the scopes are made and named, read [About the design
  hierarchy](../explanation/hierarchy.md).
