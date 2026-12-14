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
  -Werror=x-circuit-context-untraced
  -Werror=x-circuit-context-undescribed
  -Werror=x-circuit-context-undecided
  -Wno-unrecognised-warning-flags
  -fconstraint-solver-iterations=4 #-}

{- |
Copyright  :  (C) 2026, QBayLogic B.V.
License    :  BSD2 (see the file LICENSE)
Maintainer :  Lucas Bollen <lucas@qbaylogic.com>

Payloads that GHC, with the typelits plugins, gives a 'Waveform' instance
and a width, and that the oracle declined: a module that compiles has no
warning about them (the categories are errors here), and "Main" checks
that each is recorded and described. GHC 9.6 has no warning categories (it
does not know the flags, and gives the warnings without one), so there only
"Main" checks.

* A 'Fixed' number. The 'Show' instance that its 'Waveform' instance needs
  has a variable that its head does not fix (@size ~ (int + frac)@ in its
  context), so the oracle could not instantiate it. It recorded raw bits,
  and said it could not decide @Show (Fixed Signed 1 15)@.

* A tuple of three fields with an @Unsigned n@ field, under a given
  @KnownNat n@. The oracle reduced @KnownNat (BitSize (Unsigned n))@ to
  @KnownNat n@ and then did not compare that with the givens, so it said that
  there is no instance, and did not record the tuple.

The module is held to four rounds of plugin progress, GHC's default. Without
this plugin it compiles in three (@fixedPoly@ and @beat@ take three), and so
do the first three bindings with it. @beat@ takes four with it: to record
its tuple, GHC must also know the width of the tuple, the sum @(2 + d) + n +
(2 + d)@ of its fields' widths, which the program does not otherwise need.
The oracle asks GHC under the same limit, so under three it does not record
@bt@ and says that it could not decide that width.
-}
module Test.GivenWidths (
  fixedGround,
  fixedPoly,
  triple,
  beat,
) where

import Clash.Prelude

import Clash.CircuitContext (HasCircuitContext)

-- | A 'Fixed' number of a ground type.
fixedGround ::
  (HasCircuitContext, HiddenClockResetEnable dom) =>
  Signal dom (SFixed 1 15) ->
  Signal dom (SFixed 1 15)
fixedGround x = fg
 where
  fg = register 0 x
{-# OPAQUE fixedGround #-}

-- | A 'Fixed' number with a width from the signature.
fixedPoly ::
  (HasCircuitContext, KnownNat d, HiddenClockResetEnable dom) =>
  Signal dom (SFixed 2 d) ->
  Signal dom (SFixed 2 d)
fixedPoly x = fp
 where
  fp = register 0 x
{-# OPAQUE fixedPoly #-}

-- | A tuple of three fields, one as wide as a given.
triple ::
  (HasCircuitContext, KnownNat n, HiddenClockResetEnable dom) =>
  Signal dom (Unsigned n, Bool, Unsigned 4) ->
  Signal dom (Unsigned n, Bool, Unsigned 4)
triple x = tr
 where
  tr = register (0, False, 0) x
{-# OPAQUE triple #-}

-- | Both: given widths and 'Fixed' numbers in a tuple of four fields.
beat ::
  (HasCircuitContext, KnownNat n, KnownNat d, HiddenClockResetEnable dom) =>
  Signal dom (Unsigned n, SFixed 2 d, Unsigned n, SFixed 2 d) ->
  Signal dom (Unsigned n, SFixed 2 d, Unsigned n, SFixed 2 d)
beat x = bt
 where
  bt = register (0, 0, 0, 0) x
{-# OPAQUE beat #-}
