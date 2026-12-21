# About typed waveforms

A waveform file knows where a signal is and how wide it is: `top.bus`, 72
bits. It does not know that those bits are a record with an address field
and a strobe. This page explains how clash-circuit-context and
[clash-shockwaves](https://github.com/clash-lang/clash-shockwaves) work
together to fill that gap, and why describing a signal is kept separate
from recording it.

## Two packages, two questions

The two packages answer different questions:

| | clash-circuit-context | clash-shockwaves |
|---|---|---|
| Knows | where a signal is | what a signal is |
| Output | one waveform scope for each component instance | the structure of a type, as a JSON sidecar |
| Source of the information | the hierarchy of the source | the `Waveform` instance of the payload type |

When the plugin records a signal, it also takes the description of its type
from the `Waveform` instance, at that moment, while the type is still
known. The dump then writes both files from the same recording, and keys
the sidecar by the paths that the waveform declares. Nothing has to be
matched up by name afterwards.

## Why recording and describing are separate

An earlier version recorded a signal only if its type had a `Waveform`
instance. On a real design, that lost 10 % of the signals, because the two
need different things:

- Recording needs `BitPack` and `NFDataX`.
- Describing needs `Waveform`, and its superclass `Typeable`.

Types that have the first but not the second are common. For example,
`Waveform (Index n)` needs `1 <= n`, while `BitPack (Index n)` only needs
`KnownNat n`. The state of a Mealy machine, which only a probe can see, is
often such a type.

So the plugin answers the two questions separately: a signal is recorded
when it can be, and described when it can be. A signal that is recorded but
not described gets a warning in a category of its own,
`x-circuit-context-undescribed`. It is deliberately not `untraced`, because
nothing is lost: a project that makes lost signals an error should not fail
over a missing description.

## Where instances belong

A `Waveform` instance belongs in the package that defines the type, next to
its `BitPack` instance. An orphan instance in another package is only
visible where that package is imported, so the same type could be described
in one design and not in another.
