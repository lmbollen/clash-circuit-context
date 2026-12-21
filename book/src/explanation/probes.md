# About probes and laziness

A probe often shows `z` in the first and the last cycle of a waveform, and
sometimes in cycles in between. This is not a bug in the design or in the
recording. It follows from how a Clash simulation runs, and this page
explains why.

## A probe records what the simulation computes

A Clash simulation is lazy: it computes a value only when something needs
it. A probe does not change that. It records a value at the moment the
simulation computes it, and a value that is never computed has nothing to
record. The waveform shows such a cycle as `z`.

For a trace this rarely matters, because the outputs of a design need
almost every signal in it. A probe is different. It records a value inside
the step function of a machine, and in some cycles nothing needs that
value.

## The first and the last cycle

Two cycles are special for the new state of a Mealy or Moore machine:

- In cycle 0, the reset is active, so the register of the machine takes its
  reset value and ignores the new state.
- In the last cycle, there is no next cycle to take the new state.

So in both cycles nothing needs the new state, and the simulation never
computes it. Every probe that only the new state depends on is `z` there. A
probe of a value that the output also needs, for example a value that both
the new state and the output read, does have a value in these cycles.

## Cycles in between

The same happens in any cycle in which nothing needs a value. A value that
only the branch of an `if` that was not taken reads is not computed in that
cycle. In the example of `probeFmap`, `large && small` does not look at
`small` when `large` is `False`, so `small` is `z` in those cycles.

## Recording changes what is computed

To record a value, the recorder packs all of its bits, so it has to compute
all of its parts. A probe of a composite value, such as a state record or a
`Vec`, therefore forces every field of that value. A probe of one of those
fields then has a value in cycles where the design alone would not have
computed it.

This means the `z` cycles of one probe can change when you add a probe of
another value, or remove one. The values that do appear are always the
values of the design: recording never changes a value, only whether it is
computed.

## Values that are computed late

Laziness can also delay a computation. A machine that keeps a value in its
state and puts it out a few cycles later computes that value only when the
output needs it. The probe still records it at the cycle it belongs to, so
the waveform shows the value where it belongs, not where it was computed.

For when a recorder evaluates a value, see [When a value is
recorded](cost.md#when-a-value-is-recorded).
