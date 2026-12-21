# How to record a long run

`writeWaveform` and `simulateWaveform` return all samples of the run, and
keep them in memory until they return. So their memory grows with the
length of the run, also with `spill = OnDisk`. `withWaveform` gives the
samples to the check, and the check decides which samples stay in memory.

This guide shows how to record a run of many cycles whose samples you do
not need, in a memory that does not grow with the length of the run.

1. Record with `withRecording` from `Clash.CircuitContext`, and give it the
   path of a spill file. The recorded values then go to the disk while the
   simulation runs.
2. As the action, evaluate the samples one at a time, and keep none of them.
3. Write the waveform with `writeFST` or `writeVCD` from
   `Clash.CircuitContext.Recording`, and then delete the spill file with
   `discardRecording`.

```haskell,clash group=longrun hidden
{-# OPTIONS_GHC -fplugin=Clash.CircuitContext.Plugin #-}
module LongRun where

import Clash.Explicit.Prelude
import Clash.CircuitContext
import Clash.CircuitContext.Recording (discardRecording, recordingEnd, writeFST)
import Control.Exception (evaluate, throwIO)

accumulate :: (HasCircuitContext) => Signal System (Unsigned 8) -> Signal System (Unsigned 8)
accumulate inp = total
 where
  total = register clockGen resetGen enableGen 0 (total + inp)
{-# OPAQUE accumulate #-}
```

```haskell,clash group=longrun
-- | Record n cycles into a spill file, and keep no sample.
recordLong :: Int -> IO ()
recordLong n = do
  (result, rec) <- withRecording (Just "waveforms/long.spill") $
    mapM_ (evaluate . rnfX) (sampleN n (accumulate (pure 1)))
  written <- writeFST (0, recordingEnd rec) rec "waveforms/long.fst"
  discardRecording rec
  either throwIO pure result
  either fail pure written

>>> recordLong 1000
```

- `withRecording` takes the path of the spill file with its extension, and
  `writeFST` takes the path of the waveform with its extension.
- `withRecording` returns what the action returned or threw, and the
  recording. Check both results, as `recordLong` does, so that a failed
  simulation or a failed write is not lost.
- The window of `writeFST` is in units of the timescale. For a design in one
  domain, one unit is one cycle, so `(0, recordingEnd rec)` is the whole
  run.
- Put the spill file on a disk. On a file system in RAM (tmpfs), such as
  `/tmp` on many systems, the spill file uses RAM, and the memory grows
  with the run again.

If the run stops before it writes the waveform, the spill file stays, and
you can write its waveform afterwards: see [How to keep the waveform of a
stopped run](recover.md).

For a design with outputs in more than one domain, see [How to record a
design with more than one
domain](multi-domain.md#record-a-long-run). For where the memory of a
recording goes, see [About the cost of
recording](../explanation/cost.md#where-a-recording-keeps-its-history).
