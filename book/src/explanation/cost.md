# About the cost of recording

An instrumented design costs something in three places: in hardware, in a
simulation that does not record, and in a simulation that does. This page
explains each of them, and why the package records as little as it can.

## In hardware: nothing

Each recording function has two branches, chosen by `clashSimulation` from
`Clash.Magic`. In a simulation, it records. When Clash generates HDL,
`clashSimulation` is `False`, and the function is just the identity:
`component`, `traceSignalC` and `probe` disappear, and `mealyProbed` becomes
an ordinary `mealy`. Clash's dead-code elimination then removes the rest of
the machinery. The HDL has no registers and no logic for recording, so you
can keep the instrumentation in a design that you synthesise. The text of
the HDL does differ from that of the design without instrumentation: see
[How to generate HDL from an instrumented
design](../how-to/hdl.md#compare-with-the-hdl-of-the-design-without-instrumentation).

## In a simulation that does not record: almost nothing

`withoutCircuitContext` supplies a context that records nothing, and every
recording function checks for it first. When it finds it, it touches no
reference, adds no level to the hierarchy, and `mealyProbed` does not count
cycles. A design that carries instrumentation therefore costs almost
nothing until a simulation actually records it.

## In a simulation that records: time and memory

Recording is not free. In every cycle, the recorder packs the value of every
signal into bits and keeps the changes, in memory or in a spill file. In a
4×4 systolic array with 474 recorded signals, a run with recording took
about 26 times as long as a run without (measured with GHC 9.10.3 in
November 2026). And when a test suite runs tests in parallel, the peak
memory is the sum over all tests that run at the same time, so the cost
adds up quickly.

That is why the functions of `Clash.CircuitContext.Waveform` decide before
a run whether it records, and a run whose waveform nobody will keep runs
without recording. Nobody reads the waveform of a passing test, so
`withWaveform` does not record while the test passes. Only when the test
fails does it run the simulation a second time, with recording. On the test
suite of [bittide-hardware](https://github.com/bittide/bittide-hardware)
(24 cores), recording only on failure took the peak memory from 25.2 GB to
8.2 GB, and the time from 6 min 22 s to 1 min 6 s.

The second run is the price, and it assumes that the failure repeats. For a
design where it does not, `writeWaveform` records the only run, and pays
for recording every time. A Hedgehog property makes the same trade:
`simulateWaveform` records only the case that Hedgehog reports, after
shrinking.

There is deliberately no switch that turns recording on for all tests. Such
a switch would record every test of a suite at the same time, and then the
memory of the whole suite becomes the problem. To record nothing, simulate
the design under `withoutCircuitContext`.

## Where a recording keeps its history

A recorder keeps only the changes of a signal, as a VCD file does, but as
compact records in blocks of 16 KiB. The option `spill` decides where those
blocks go:

- With `InMemory` (the default), they stay in memory. The memory of a
  recording grows with its history, but the records are small: a few times
  smaller than a VCD file of the same run. Nothing but the waveform is
  written to the disk.
- With `OnDisk`, they go to the spill file. The memory of the recording then
  no longer grows with its length, and a run that is stopped leaves the
  file behind. The price is that the values are written to the disk twice:
  to the spill file, and later to the waveform. On Linux, the spill file is
  mapped into memory, with at most one region of 16 KiB per signal mapped at
  a time, and the kernel writes it to the disk. The spill file sits beside
  the waveform, so if that place is a file system in RAM (tmpfs), the spill
  file lives in RAM too, and memory grows with the run again.

The samples of the simulation are not part of the recording.
`writeWaveform` and `simulateWaveform` return all samples, so they hold them
in memory until they return, and their memory grows with the length of the
run even with `OnDisk`. For a long run, evaluate the samples one at a time
and keep none of them (see [How to record a long
run](../how-to/long-run.md)).

At the end, the waveform is written by merging the changes of all signals
by time, straight into the file, so the text of a VCD file is never held in
memory.

An FST file needs some memory outside the Haskell heap as well. The FST
library collects value changes in a buffer of up to 128 MiB before it
compresses them into a block of the file. While it writes an FST file, the
process can therefore use up to about 200 MB more than its heap, also with
a spill file, and each FST file that is written at the same time has its
own buffer. The statistics of the GHC runtime (`+RTS -s`) show only the
heap, so they do not show this buffer. A VCD file needs no such buffer. For
example, a run of 8 million cycles of one 16-bit counter, with a spill
file, had a maximum residency of 0.2 MB. The peak memory of the process was
193 MB when it wrote an FST file, and 18 MB when it wrote a VCD file
(measured with GHC 9.10.3 in November 2026).

On the AXI firmware test of bittide-hardware (237,000 cycles, 162 signals),
the maximum residency was 167 MB in memory and 58 MB with a spill file. The
waveform was 14 MB as FST and 377 MB as VCD, and both took the same time to
write.

The same wire often has a name at each level of the hierarchy that it
passes through, and each of those names is a recorded signal. Signals with
the same history therefore share one set of values in the waveform: one
identifier in a VCD file, aliases in an FST file. The recorder finds them by
a hash of their changes, and then compares the changes themselves, so two
signals that only share a hash never share their values.

## When a value is recorded

The recorder packs the value of cycle *i* when the simulation evaluates
cycle *i + 1*, not while it computes cycle *i*. Packing a value can need the
value itself, through a combinational loop in the design, and packing it
straight away could then stop the simulation from ever finishing. The value
of a cycle never depends on a later cycle, so a delay of one cycle is safe.

When the simulation stops, the recorder evaluates each trace up to the last
cycle that any signal reached. This catches, for example, the input of a
register, which the simulation itself evaluated one cycle less far. It does
not do this when the run is cancelled. A cycle that the simulation never
evaluated is `z` in the waveform; for probes, see [About probes and
laziness](probes.md).
