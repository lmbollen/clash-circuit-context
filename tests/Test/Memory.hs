{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE RankNTypes #-}

{- | What a recording keeps alive: a recorder keeps a signal's name, not the
signal. A million cycles recorded are a few MB of records, while the
history of the signal is tens of MB. And what handling a sidecar takes: not
a decoded tree of its lookup-table entries, which is about ten times the size
of the sidecar.

The first test measures how much the live heap grows over the run, in the
whole process, so "Main" runs it alone, after every other test. The other two
ask for the largest live heap, which the RTS keeps for the whole process, so
each runs in a process of its own ("Test.Child").
-}
module Test.Memory (memoryTest, children) where

import qualified Prelude as P

import Control.Exception (SomeException, evaluate, try)
import GHC.Stats (gc, gcdetails_live_bytes, getRTSStats, max_live_bytes)
import System.Directory (
  createDirectoryIfMissing,
  doesFileExist,
  getFileSize,
  removePathForcibly,
 )
import System.Mem (performMajorGC)

import Test.Tasty (DependencyType (AllFinish), TestTree, dependentTestGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import Test.Child (Child, assertChild)

import Clash.Explicit.Prelude

import Clash.CircuitContext
import Clash.CircuitContext.Recording (discardRecording, recordingEnd, writeFST)
import Clash.CircuitContext.Waveform (
  Format (VCD),
  WaveformOptions (format),
  defaultOptions,
  withWaveform,
 )

{- | A name that keeps the signal it names alive for as long as the name is
not evaluated, as a generic field name did: @selName@ takes the field's
value. It must use its argument, or GHC drops it.
-}
lazyName :: Int -> Signal System (Unsigned 8) -> String
lazyName n s = if n P.> 1000 then P.show (P.take 1 (sample s)) else "lazy"
{-# NOINLINE lazyName #-}

-- | A trace named by 'lazyName', of a signal that starts at a run-time value.
lazilyNamed :: (CircuitContextOnly) => Int -> Signal System (Unsigned 8)
lazilyNamed n = traceSignalC (lazyName n s) s
 where
  s = fromList (P.map P.fromIntegral [n ..])
{-# OPAQUE lazilyNamed #-}

{- | A trace of 'Fixed' numbers from a run-time start, each one new: an odd
multiplier modulo 2^20. A 'Fixed' number has a lookup-table entry for each
value it takes. Made here, so that nothing but the trace holds the signal.
-}
fixedValues :: (CircuitContextOnly) => Int -> Signal System (SFixed 4 16)
fixedValues start =
  traceSignalSW
    "value"
    (fromList [unpack (pack (P.fromIntegral i P.* 40503 :: Unsigned 20)) | i <- [start ..]])
{-# OPAQUE fixedValues #-}

memoryTest :: TestTree
memoryTest =
  dependentTestGroup
    "memory"
    AllFinish
    [ recordsTest
    , testCase
        "writing a sidecar does not decode its lookup-table entries"
        (assertChild "memory-write" [])
    , testCase
        "a passing test does not decode the sidecar of an earlier failure"
        (assertChild "memory-delete" [])
    ]

children :: [Child]
children = [("memory-write", writeChild), ("memory-delete", deleteChild)]

recordsTest :: TestTree
recordsTest =
  testCase "a recording holds the records, not the signal they came from" $ do
    n <- P.length <$> P.pure "run-time"
    before <- liveBytes
    (r, rec) <-
      withRecording
        Nothing
        (evaluate (P.sum (P.map P.toInteger (sampleN 1000000 (lazilyNamed n)))))
    assertBool "the run finished" (P.either (P.const False) (P.const True) r)
    after <- liveBytes
    assertBool
      ("the live heap grew by " <> P.show (after P.- before) <> " bytes")
      (after P.- before P.< 32000000)
    -- The recording is alive until here.
    recordingEnd rec @?= 1000000
    discardRecording rec

writeChild :: IO ()
writeChild = do
  start <- P.length <$> P.pure "run-time"
  let dir = "waveforms/memory-write"
  createDirectoryIfMissing True dir
  (_, rec) <-
    withRecording Nothing (evaluate (P.length (sampleN values (fixedValues start))))
  withoutDecoding $ do
    written <- writeFST (0, P.fromIntegral values) rec (dir P.<> "/values.fst")
    written @?= P.Right ()
    getFileSize (dir P.<> "/values.json")
  discardRecording rec
  removePathForcibly dir

deleteChild :: IO ()
deleteChild = do
  start <- P.length <$> P.pure "run-time"
  let dir = "waveforms/memory-delete"
      path = dir P.<> "/values"
      run cycles = withWaveform defaultOptions{format = VCD} path (0, cycles) (fixedValues start)
  createDirectoryIfMissing True dir
  failed <-
    try (run values (\xs -> evaluate (P.length xs) P.>> P.fail "an earlier failure"))
  P.either (\e -> P.const (P.pure ()) (e :: SomeException)) P.pure failed
  withoutDecoding $ do
    size <- getFileSize (path P.<> ".json")
    _ <- run 8 (evaluate . P.length)
    kept <- doesFileExist (path P.<> ".json")
    assertBool "the passing test deleted the earlier sidecar" (P.not kept)
    P.pure size
  removePathForcibly dir

-- | The cycles of a run whose sidecar is about 46 MB.
values :: Int
values = 800000

{- | Run an action that writes or reads a sidecar, and gives its size: the
largest live heap of the process may rise by that size, not by the decoded
entries. The first assertions make sure that decoding would show.
-}
withoutDecoding :: IO Integer -> IO ()
withoutDecoding act = do
  before <- liveBytes
  peakBefore <- maxLiveBytes
  size <- act
  peakAfter <- maxLiveBytes
  let numbers =
        P.show
          [ ("live before", before)
          , ("peak before", peakBefore)
          , ("peak after", peakAfter)
          , ("sidecar", size)
          ]
  assertBool ("the sidecar is too small: " <> numbers) (size P.> 30000000)
  assertBool
    ("the peak before is too high: " <> numbers)
    (peakBefore P.< before P.+ 4 P.* size)
  assertBool
    ("the peak rose: " <> numbers)
    (peakAfter P.<= P.max peakBefore (before P.+ size))

liveBytes :: IO Integer
liveBytes = performMajorGC >> (P.toInteger . gcdetails_live_bytes . gc <$> getRTSStats)

maxLiveBytes :: IO Integer
maxLiveBytes = P.toInteger . max_live_bytes <$> getRTSStats
