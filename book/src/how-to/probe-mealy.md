# How to probe the state of a mealy machine

The state of a mealy machine is not a signal: it is a value inside the step
function. This guide shows how to record it, one value for each cycle.

1. Use `mealyProbed` instead of `mealy`. It takes a clock, a reset and an
   enable, as `Clash.Explicit.Prelude.mealy` does.
2. Give the step function a signature with `HasProbe`. Without it, the
   step function probes nothing, and the plugin warns (see [Warning
   categories](../reference/warnings.md#-wx-circuit-context-uninstrumented)).
3. Give each value that you want to see a name in a `where` or `let`
   binding.

```haskell,clash group=probe hidden
{-# OPTIONS_GHC -fplugin=Clash.CircuitContext.Plugin #-}
module Probe where

import Clash.Explicit.Prelude
import Clash.CircuitContext
import BookSupport
```

The type of the state derives `Waveform`, so that a viewer can show its
constructors (see [How to show payload types in a waveform
viewer](typed-waveforms.md)). `Waveform` is from the package
clash-shockwaves: add it to `build-depends`.

```haskell,clash group=probe
import Clash.Shockwaves.Waveform (Waveform)

data Phase = Idle | Busy | Done
  deriving (Generic, NFDataX, BitPack, Waveform, Show, Eq)

control :: (HasCircuitContext) => Signal System Bool -> Signal System Bool
control start = done
 where
  done = mealyProbed clockGen resetGen enableGen step Idle start

  step :: (HasProbe) => Phase -> Bool -> (Phase, Bool)
  step phase go = (phase', phase' == Done)
   where
    phase' = case phase of
      Idle | go -> Busy
      Busy -> Done
      _ -> Idle
{-# OPAQUE control #-}
```

The named value `phase'` of the step function is a probe. It is in the scope
of the component that calls `mealyProbed`, beside the signals of that
component. (`printWaveform` is a helper of this book: see [the
introduction](../introduction.md#the-examples-are-checked).)

```haskell,clash group=probe
>>> printWaveform 4 (control (fromList [True, False, False, False]))
control
  done
  phase'
```

The arguments of the step function (`phase`, `go`) are not probed. `phase'`
is the new state, so it shows each state one cycle before the machine holds
it.

A probe shows `z` in a cycle in which the simulation does not compute its
value: for example, the new state in the first and the last cycle. For
the reason, see [About probes and laziness](../explanation/probes.md).

## A Moore machine

Use `mooreProbed`. It takes two functions: the transition function and the
output function. Only the transition function has `HasProbe` and is probed.
The output function is an ordinary function of the state.

```haskell,clash group=probe
blink :: (HasCircuitContext) => Signal System Bool -> Signal System Bool
blink run = led
 where
  led = mooreProbed clockGen resetGen enableGen next (== 3) (0 :: Index 4) run

  next :: (HasProbe) => Index 4 -> Bool -> Index 4
  next n go = n'
   where
    n' = if go then satSucc SatWrap n else n
{-# OPAQUE blink #-}

>>> printWaveform 4 (blink (pure True))
blink
  led
  n'
```

The output function reads the state that the register of the machine
holds. `n'` is the new state, so the value of `n'` in cycle *n* is the
state that the output function reads in cycle *n + 1*: a probe of the
transition function is one cycle before the output that it causes.

For a machine with a bundled input and output, use `mealyBProbed` or
`mooreBProbed`. For the types, see [Modules](../reference/modules.md#probes).

## Probe a combinational function

A function that you apply to a signal with `fmap` or `<$>` has no cycle of
its own, so its bindings are not probed. Use `probeFmap` instead of `fmap`.
It takes a clock, to count the cycles, and a function with `HasProbe`:

```haskell,clash group=probe
decode :: (HasCircuitContext) => Signal System (Unsigned 8) -> Signal System Bool
decode byte = valid
 where
  valid = probeFmap clockGen check byte

  check :: (HasProbe) => Unsigned 8 -> Bool
  check b = large && small
   where
    large = b > 100
    small = b < 250
{-# OPAQUE decode #-}

>>> printWaveform 4 (decode (fromList [1, 200, 201, 202]))
decode
  valid
  large
  small
```

- The named values of the function (`large`, `small`) are probes, in the
  scope of the component that calls `probeFmap`.
- A probe is `z` in each cycle in which nothing uses its value. Here `&&`
  does not read `small` when `large` is `False` (see [About probes and
  laziness](../explanation/probes.md)).
- For a function of more than one signal, bundle the signals:
  `probeFmap clk (\(x, y) -> f x y) (bundle (a, b))`, with `HasProbe` in
  the signature of `f`.
- A function without `HasProbe` in its type probes nothing. The plugin
  warns about it, in `x-circuit-context-uninstrumented`, and says to use
  `fmap` if there is nothing to probe. The same is true for the step
  function of `mealyProbed`, `mooreProbed`, `mealyBProbed` and
  `mooreBProbed`.
- In HDL, `probeFmap clk f` is `fmap f`. The clock is not used.

## Probe a value by hand

To probe a value that has no name, or an argument of the step function,
apply `probe "<name>"` to it inside the step function:

```haskell,clash group=probe
toggle :: (HasCircuitContext) => Signal System Bool -> Signal System Bool
toggle press = on
 where
  on = mealyProbed clockGen resetGen enableGen step False press

  step :: (HasProbe) => Bool -> Bool -> (Bool, Bool)
  step s p = (if probe "pressed" p then not s else s, s)
{-# OPAQUE toggle #-}

>>> printWaveform 4 (toggle (fromList [False, True, False, True]))
toggle
  on
  pressed
```

- `probe` needs `BitPack` and `NFDataX` of the value. It records the value
  as bits only: the sidecar does not describe it, also when its type has a
  `Waveform` instance.
- To have the sidecar describe the value, use `probeSW`. It also needs
  `Waveform` of the value.

A probe that the plugin adds is described when the type has a `Waveform`
instance, and is recorded as bits when it has not.

## What a probe can record

A probe records a value that Clash can represent, and that is not itself
sequential. A `Signal`, a clock, a list or a function in a step function is
not probed, and the plugin does not warn about it. For the full rules, see
[Types that can be recorded](../reference/recordable-types.md).

A probe has no cost in hardware. When Clash generates HDL, `mealyProbed` is
an ordinary `mealy`, without the cycle counter that it uses in simulation.
