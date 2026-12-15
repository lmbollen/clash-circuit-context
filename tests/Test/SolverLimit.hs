{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE NoStarIsType #-}
-- One pragma: the plugins run in the order given, and a formatter sorts
-- separate pragmas.
{-# OPTIONS_GHC -fplugin=GHC.TypeLits.Extra.Solver
  -fplugin=GHC.TypeLits.Normalise
  -fplugin=GHC.TypeLits.KnownNat.Solver
  -fplugin=Clash.CircuitContext.Plugin
  -fconstraint-solver-iterations=2 #-}

{- |
Copyright  :  (C) 2026, QBayLogic B.V.
License    :  BSD2 (see the file LICENSE)
Maintainer :  Lucas Bollen <lucas@qbaylogic.com>

A signal that GHC can record, but not in the rounds that this module allows
(@-fconstraint-solver-iterations@). The module compiles, @bt@ is not recorded,
and the warning says to raise that limit. A yes found with more rounds than
the module has would break the build with @solveWanteds: too many iterations@.
"Main" checks that it is not recorded, and check.sh reads the warning.
-}
module Test.SolverLimit (beat) where

import Clash.Prelude

import Clash.CircuitContext (HasCircuitContext)

-- | Without recording, GHC need not know any width here.
beat ::
  (HasCircuitContext, KnownNat n, KnownNat d) =>
  Signal System (Unsigned n, SFixed 2 d, Unsigned n, SFixed 2 d) ->
  Signal System (Unsigned n, SFixed 2 d, Unsigned n, SFixed 2 d)
beat x = bt
 where
  bt = id <$> x
{-# OPAQUE beat #-}
