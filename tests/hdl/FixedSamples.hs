{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE NoStarIsType #-}

{- | Recorded 'Fixed' numbers, and a tuple with a field as wide as a given,
in OPAQUE components: the plugin gives each its 'Waveform' instance, which
it did not before. A design of this shape once
stopped Clash with an internal error (reduceBindersCleanup) when a 'Waveform'
constraint on the samples was in the signature of an OPAQUE component.
-}
module FixedSamples where

import Clash.Explicit.Prelude

import Clash.CircuitContext

-- | A product of two samples, with a width from the signature.
scale ::
  (HasCircuitContext, KnownNat d) =>
  Clock System ->
  Reset System ->
  Signal System (SFixed 2 d) ->
  Signal System (SFixed 2 d) ->
  Signal System (SFixed 2 d)
scale clk rst a b = prod
 where
  prod = register clk rst enableGen 0 (liftA2 (*) a b)
{-# OPAQUE scale #-}

-- | A beat: an index and a sample, twice, in a tuple of four fields.
beat ::
  (HasCircuitContext, KnownNat n, KnownNat d) =>
  Clock System ->
  Reset System ->
  Signal System (Unsigned n, SFixed 2 d) ->
  Signal System (Unsigned n, SFixed 2 d, Unsigned n, SFixed 2 d)
beat clk rst inp = bt
 where
  bt = register clk rst enableGen (0, 0, 0, 0) (fmap (\(i, s) -> (i, s, i + 1, negate s)) inp)
{-# OPAQUE beat #-}

-- | A sample of a type without variables.
ground ::
  (HasCircuitContext) =>
  Clock System ->
  Reset System ->
  Signal System (SFixed 1 15) ->
  Signal System (SFixed 1 15)
ground clk rst x = g
 where
  g = register clk rst enableGen 0 x
{-# OPAQUE ground #-}

topEntity ::
  Clock System ->
  Reset System ->
  Signal System (Unsigned 4, SFixed 2 14) ->
  Signal System (SFixed 1 15) ->
  ( Signal System (SFixed 2 14)
  , Signal System (Unsigned 4, SFixed 2 14, Unsigned 4, SFixed 2 14)
  , Signal System (SFixed 1 15)
  )
topEntity clk rst inp x =
  withoutCircuitContext
    ( scale clk rst (fmap snd inp) (fmap snd inp)
    , beat clk rst inp
    , ground clk rst x
    )
