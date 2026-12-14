{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Copyright  :  (C) 2026, QBayLogic B.V.
License    :  BSD2 (see the file LICENSE)
Maintainer :  Lucas Bollen <lucas@qbaylogic.com>

The typechecker-plugin half: decides the 'Clash.CircuitContext.Auto.CanTrace'
and @CanProbe@ oracles by approximating the solvability of @Traceable t@
(resp. @Probeable t@) at the occurrence. The plugin builds NO instance
dictionaries — it only reduces the Bool-kinded families (plus a cast for
stuck cases); ordinary instance resolution does the rest.

Two cooperating stages — spike findings:

* 'API.tcPluginRewrite' decides a GROUND type. A type with free variables
  it decides for a wanted that no given holds, from the givens GHC passes
  (see 'rewriteFlag'). Deciding here costs no round of GHC's plugin loop;
  everything else defers.
* 'API.tcPluginSolve' catches the resulting stuck wanteds
  @AutoTrace (CanTrace t) t@ / @AutoProbe (CanProbe t) t@ — the solver
  stage DOES receive givens — decides from them, and solves by emitting the
  flag-substituted wanted plus a univ-cast of its evidence.
* GHC also presents these wanteds during @simplifyInfer@ of local bindings,
  BEFORE wrapping them into the enclosing implication (empty inert set):
  skolem-involving decisions are never made NEGATIVELY in a givens-free
  round — deferred instead; the real round always carries at least the
  enclosing @?circuitContext@\/@?probe@ given.

Solvability approximation (constraints-emerge style; GHC's solver runs again
only in 'ghcUnsolved'):
direct given hit → yes; built-in classes (KnownNat\/KnownSymbol literals,
ground Typeable) decided directly; @KnownNat@ of type-level arithmetic and
side conditions such as @1 <= n@ decided by GHC itself, with the plugins
loaded for the module ('ghcUnsolved'); otherwise unique instance-environment
match → recurse on the instantiated context; conservative no (or defer, per
the rule above) when nothing applies.

A conservative no is the mechanism that lets an untraceable payload degrade
to identity instead of failing the build — and also the reason a wire can go
missing with nothing said about it. Two things separate those:

* 'Decision' distinguishes a PROOF ('NoInstance': the instance environment
  has no match) from the oracle GIVING UP ('GaveUp': fuel exhausted, a
  constraint that is not a class, an ambiguous instance match). Both fall
  back to identity — they must — but only the first is an answer. The second
  is this approximation admitting it may be wrong, which is a different thing
  to tell a reader, and a different thing to promote to an error.
* both carry the requirement they stopped at, so the message names what would
  have to hold.

They report in separate warning categories; see
"Clash.CircuitContext.Plugin.Diagnostics".
-}
module Clash.CircuitContext.Plugin.Oracle (oracle, recordableShape) where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Maybe (isJust)

import qualified GHC.Builtin.Names as GHC
import qualified GHC.Builtin.Types as GHC
import qualified GHC.Core.DataCon as GHC
import qualified GHC.Core.FamInstEnv as GHC (normaliseType, reduceTyFamApp_maybe)
import qualified GHC.Core.InstEnv as GHC
import qualified GHC.Core.Predicate as GHC
import qualified GHC.Core.Reduction as GHC (reductionReducedType)
import qualified GHC.Core.TyCo.FVs as GHC
import qualified GHC.Core.TyCo.Rep as GHC (scaledThing)
import qualified GHC.Core.TyCon as GHC
import qualified GHC.Core.Type as GHC
import qualified GHC.Data.Strict as Strict
import qualified GHC.Iface.Load as GHC (loadSysInterface)
import qualified GHC.Plugins as GHC (
  getOccString,
  idType,
  moduleName,
  moduleNameString,
  nameModule,
  nameModule_maybe,
  text,
 )
import qualified GHC.Tc.Instance.Family as GHC (tcGetFamInstEnvs)
{- FOURMOLU_DISABLE -}
#if __GLASGOW_HASKELL__ >= 912
import qualified GHC.Tc.Types.CtLoc as GHC (ctLocSpan)
#else
import qualified GHC.Tc.Types.Constraint as GHC (ctLocSpan)
#endif
{- FOURMOLU_ENABLE -}
import qualified GHC.Data.Bag as GHC (bagToList, listToBag)
import qualified GHC.Tc.Solver as GHC (solveWanteds, tcCheckGivens)
import qualified GHC.Tc.Solver.InertSet as GHC (emptyInert)
import qualified GHC.Tc.Solver.Monad as GHC (runTcSInerts)
import qualified GHC.Tc.Types as GHC (TcM, re_flavour)
import qualified GHC.Tc.Types.Constraint as GHC (
  CtFlavour (Wanted),
  ctEvId,
  ctPred,
  isSolvedWC,
  mkSimpleWC,
  wc_simple,
 )
import qualified GHC.Tc.Types.Origin as GHC (CtOrigin (PatCheckOrigin))
import qualified GHC.Tc.Utils.Monad as GHC (
  discardErrs,
  initIfaceTcRn,
  liftIO,
  tryM,
 )
import qualified GHC.Tc.Utils.TcMType as GHC (newWanteds)
import qualified GHC.Tc.Utils.TcType as GHC
import qualified GHC.TcPlugin.API as API
import qualified GHC.TcPlugin.API.Internal as APIInternal (unsafeLiftTcM)
import qualified GHC.Types.Name as GHC (getName)
import qualified GHC.Types.SrcLoc as GHC (SrcSpan (RealSrcSpan))
import qualified GHC.Types.Unique.FM as GHC

import qualified Clash.CircuitContext.Plugin.Diagnostics as Diag

data OracleEnv = OracleEnv
  { canTraceTyCon :: API.TyCon
  , canProbeTyCon :: API.TyCon
  , autoTraceClass :: API.Class
  , autoProbeClass :: API.Class
  , traceableClass :: API.Class
  , probeableClass :: API.Class
  , canDescribeTyCon :: API.TyCon
  , autoDescribeClass :: API.Class
  , describableClass :: API.Class
  , nonTranslatableTyCon :: API.TyCon
  , turnOnThePluginClass :: API.Class
  , turnOnTheCircuitContextPluginClass :: API.Class
  , speculating :: IORef Bool
  {- ^ Set while GHC solves a side condition for the oracle ('ghcUnsolved'):
  GHC runs every plugin then, this one too, and this one must then stay out
  of the way.
  -}
  }

{- FOURMOLU_DISABLE -}
oracle :: API.TcPlugin
oracle =
  API.TcPlugin
    { API.tcPluginInit = initEnv
    , API.tcPluginSolve = solveStuck
    , API.tcPluginRewrite = rewriters
#if MIN_VERSION_ghc_tcplugin_api(0,19,0)
    , API.tcPluginPostTc = \_ -> pure ()
    , API.tcPluginShutdown = \_ -> pure ()
#else
    , API.tcPluginStop = \_ -> pure ()
#endif
    }
{- FOURMOLU_ENABLE -}

initEnv :: API.TcPluginM 'API.Init OracleEnv
initEnv = do
  let modName = API.mkModuleName "Clash.CircuitContext.Auto"
  pkgQual <- API.resolveImport modName Nothing
  found <- API.findImportedModule modName pkgQual
  case found of
    API.Found _ md -> do
      -- Force the FULL interface (including its instances) into the EPS:
      -- instrumented modules never import Clash.CircuitContext.Auto, so without
      -- this the first oracle query can run before the Traceable/Probeable
      -- instances are visible and wrongly decide 'False (observed).
      forceInterface md
      let
        tc nm = API.tcLookupTyCon =<< API.lookupOrig md (API.mkTcOcc nm)
        cl nm = API.tcLookupClass =<< API.lookupOrig md (API.mkTcOcc nm)
        -- 'HasCircuitContext' asks for it too, so it lives in Core.
        coreName = API.mkModuleName "Clash.CircuitContext.Core"
        coreClass :: String -> API.TcPluginM 'API.Init API.Class
        coreClass nm = do
          coreFound <- API.findImportedModule coreName =<< API.resolveImport coreName Nothing
          case coreFound of
            API.Found _ cm -> API.tcLookupClass =<< API.lookupOrig cm (API.mkTcOcc nm)
            _ -> error "Clash.CircuitContext.Plugin: cannot find Clash.CircuitContext.Core"
      env <-
        OracleEnv
          <$> tc "CanTrace"
          <*> tc "CanProbe"
          <*> cl "AutoTrace"
          <*> cl "AutoProbe"
          <*> cl "Traceable"
          <*> cl "Probeable"
          <*> tc "CanDescribe"
          <*> cl "AutoDescribe"
          <*> cl "Describable"
          <*> tc "NonTranslatable"
          <*> coreClass "TurnOnThePlugin"
          <*> coreClass "TurnOnTheCircuitContextPlugin"
          <*> APIInternal.unsafeLiftTcM (GHC.liftIO $ newIORef False)
      -- Same hazard one package over: CanDescribe asks for clash-shockwaves'
      -- Waveform per payload, and a module that never mentions
      -- clash-shockwaves never loads its instances, so every stock payload
      -- (BitVector, Index, …) would silently go undescribed there (observed
      -- on bittide's Prbs). The module cannot be resolved by name from an
      -- arbitrary unit (only DIRECT dependencies are), so read the class off
      -- the context of Describable's instance, which the load above made
      -- visible, and force the class's home interface.
      instEnvs <- API.getInstEnvs
      case [ cls
           | inst <- GHC.classInstances instEnvs (describableClass env)
           , let (_, theta, _) = GHC.tcSplitSigmaTy (GHC.idType (GHC.instanceDFunId inst))
           , pred0 <- theta
           , GHC.ClassPred cls _ <- [GHC.classifyPredType pred0]
           ] of
        (cls : _) -> forceInterface (GHC.nameModule (GHC.getName cls))
        [] ->
          error
            "Clash.CircuitContext.Plugin: no Describable instance with a class context"
      pure env
    _ ->
      error
        "Clash.CircuitContext.Plugin: Clash.CircuitContext.Auto not found (missing clash-circuit-context dependency?)"
 where
  forceInterface md =
    ()
      <$ APIInternal.unsafeLiftTcM
        ( GHC.initIfaceTcRn
            (GHC.loadSysInterface (GHC.text "clash-circuit-context") md)
        )

--------------------------------------------------------------------------------
-- Rewriter stage: decide while GHC rewrites the wanted, when it can
--------------------------------------------------------------------------------

rewriters :: OracleEnv -> GHC.UniqFM API.TyCon API.TcPluginRewriter
rewriters env =
  GHC.listToUFM
    [ (canTraceTyCon env, rewriteFlag env (canTraceTyCon env) (traceableClass env))
    , (canProbeTyCon env, rewriteFlag env (canProbeTyCon env) (probeableClass env))
    ,
      ( canDescribeTyCon env
      , rewriteFlag env (canDescribeTyCon env) (describableClass env)
      )
    ]

{- | Reduce a flag where GHC meets it.

* A ground type: decided here, either way, as it always was. Nothing about
  the occurrence can change the answer.

* A type with free variables: decided from the givens GHC passes here, for
  a wanted, when there are givens and no given holds the same flag. A type
  that is never recordable reduces to ''False' (see below), and anything
  else waits for the solver stage ('solveStuck').

The rule makes the rewriter decide only wanteds that the solver stage would
otherwise decide, and decide them the same way.

* A wanted @AutoTrace (CanTrace t) t@ whose flag a given also holds is
  solved by GHC from that given, and never reaches the solver stage. There
  is such a given in the residual implication of a local binding that GHC
  generalises (the constraints it quantified over), and in GHC's check of an
  inferred type, which solves the type's constraints from a copy of them. A
  rewriter rewrites the wanted but not the given (it decides no given with
  free variables), so a rewritten @AutoTrace 'True t@ no longer matches the
  given: GHC must then solve @Traceable t@ from the instances, which the
  given made unnecessary. That fails where the given has evidence that the
  instances do not, and it turns any yes the oracle gives too readily into a
  compile error. So the rewriter leaves the flag to the given: that is what
  GHC does without this rule.
* Every other such wanted reaches the solver stage: GHC solves an
  @AutoTrace@ wanted whose flag is stuck only from a given. There the oracle
  asks the same question with the same givens, so it gives the same
  answer, a no included.

A no decided here also keeps the wanted from waiting for the solver stage,
where the plugins listed before this one see it first.
@ghc-typelits-natnormalise@ normalises the arithmetic in a wanted it cannot
solve, and asks for what that needs: @30 - ((1 + w) - y)@ became @29 + (y -
w)@, with @y <= 1 + w@ and @w <= y@ asked for, and a binding the oracle
declined broke the build.

Deciding here, and not in the solver stage, costs no round of the solver's
plugin loop. That matters: GHC stops after four rounds in which a plugin
made progress (@-fconstraint-solver-iterations@), and the typelits plugins
need rounds of their own. A component of type @Signal dom (Unsigned (n +
1))@ under @ghc-typelits-natnormalise@ and @ghc-typelits-knownnat@ took one
round for the normalisation, one for its @CanTrace@, one for the
@CanDescribe@ that its @Traceable@ instance asks for, and one for the
@KnownNat (1 + n)@ that @Waveform@ asks for: then GHC gave up, with
@solveWanteds: too many iterations@.
-}
rewriteFlag ::
  OracleEnv ->
  API.TyCon ->
  API.Class ->
  [API.Ct] ->
  [API.Type] ->
  API.TcPluginM 'API.Rewrite API.TcPluginRewriteResult
rewriteFlag env fam cls givens tys = do
  nested <- APIInternal.unsafeLiftTcM (GHC.liftIO $ readIORef (speculating env))
  if nested then pure API.TcPluginNoRewrite else rewriteFlag' env fam cls givens tys

rewriteFlag' ::
  OracleEnv ->
  API.TyCon ->
  API.Class ->
  [API.Ct] ->
  [API.Type] ->
  API.TcPluginM 'API.Rewrite API.TcPluginRewriteResult
rewriteFlag' env fam cls givens [t]
  | GHC.noFreeVarsOfType t = do
      decision <- decide []
      case decision of
        Defer -> pure API.TcPluginNoRewrite
        _ -> do
          loc <- API.rewriteEnvCtLoc <$> API.askRewriteEnv
          reportDeclined env loc cls t decision
          pure (rewriteTo (isYes decision))
  -- Not ground, but never recordable whatever its unknowns are:
  -- @NonTranslatable@ reduces to ''True' for the type as it stands (a list,
  -- a function, …). Say so NOW, while GHC is still inferring the type of the
  -- binding. Deferring would leave a @CanTrace@ constraint over the unknowns,
  -- which GHC will not quantify over, so a closed binding such as @xs =
  -- Nothing : xs@ would lose its generalisation, and a second use at another
  -- type would not compile (#24). Never recordable is never reported
  -- ('neverRecordable').
  | otherwise = do
      never <-
        if cls /= describableClass env
          then nonTranslatable env t
          else pure False
      if never
        then pure (rewriteTo False)
        else do
          flavour <- GHC.re_flavour <$> API.askRewriteEnv
          decision <- case flavour of
            GHC.Wanted
              | not (null givens)
              , not (any (holdsFlag . API.ctPred) givens) ->
                  decide (map API.ctPred givens)
            _ -> pure Defer
          case decision of
            Defer -> pure API.TcPluginNoRewrite
            _ -> do
              loc <- API.rewriteEnvCtLoc <$> API.askRewriteEnv
              reportDeclined env loc cls t decision
              pure (rewriteTo (isYes decision))
 where
  decide givenPreds =
    solvablePred
      API.getInstEnvs
      reduceFamily
      (totalClassesOf env)
      (APIInternal.unsafeLiftTcM . ghcUnsolved env givens)
      givenPreds
      fuel0
      (GHC.mkClassPred cls [t])
  -- A given that holds this flag: GHC solves the wanted from it.
  holdsFlag given = case GHC.classifyPredType given of
    GHC.ClassPred _ args -> any (GHC.eqType (GHC.mkTyConApp fam [t])) args
    _ -> False
  rewriteTo b =
    API.TcPluginRewriteTo
      ( API.mkTyFamAppReduction
          "clash-circuit-context"
          GHC.Nominal
          []
          fam
          [t]
          (boolTy b)
      )
      []
rewriteFlag' _ _ _ _ _ = pure API.TcPluginNoRewrite

--------------------------------------------------------------------------------
-- Solver stage: stuck Auto{Trace,Probe} wanteds (givens available)
--------------------------------------------------------------------------------

solveStuck :: OracleEnv -> API.TcPluginSolver
solveStuck env givens wanteds = do
  nested <- APIInternal.unsafeLiftTcM (GHC.liftIO $ readIORef (speculating env))
  if nested then pure (API.TcPluginOk [] []) else solveStuck' env givens wanteds

solveStuck' :: OracleEnv -> API.TcPluginSolver
solveStuck' env givens wanteds = do
  let givenPreds = map API.ctPred givens
  stucks <- traverse (stuck givenPreds) wanteds
  results <- traverse solve1 [x | Just x <- stucks]
  pure
    ( API.TcPluginOk
        (map fst results <> [(pluginOn ct, ct) | ct <- wanteds, isPluginRequired ct])
        (map snd results)
    )
 where
  -- 'TurnOnThePlugin' has no instances: the plugin is on, so this is the
  -- proof. A class without methods or superclasses has a dictionary without
  -- fields.
  isPluginRequired ct = case GHC.classifyPredType (API.ctPred ct) of
    GHC.ClassPred cls _ ->
      cls == turnOnThePluginClass env || cls == turnOnTheCircuitContextPluginClass env
    _ -> False
  pluginOn ct = case GHC.classifyPredType (API.ctPred ct) of
    GHC.ClassPred cls tys -> API.EvExpr (API.evDataConApp (GHC.classDataCon cls) tys [])
    _ -> error "Clash.CircuitContext.Plugin: pluginOn: not a class constraint"

  solve1 (ct, cls, t, b) = do
    let
      predOld = API.ctPred ct
      predNew = GHC.mkClassPred cls [boolTy b, t]
    nw <- API.newWanted (API.ctLoc ct) predNew
    let
      co = API.mkPluginUnivCo "clash-circuit-context" GHC.Representational [] predNew predOld
      ev = API.EvExpr (API.evCast (API.ctEvExpr nw) co)
    pure ((ev, ct), API.mkNonCanonical nw)

  -- Wanteds of shape @Auto{Trace,Probe} (Can{Trace,Probe} t) t@ whose flag
  -- is still stuck, paired with a decision for them.
  stuck givenPreds ct =
    case GHC.classifyPredType (API.ctPred ct) of
      GHC.ClassPred cls [flagTy, t]
        | Just (famTc, [t']) <- GHC.splitTyConApp_maybe flagTy
        , t' `GHC.eqType` t
        , Just target <- dispatch cls famTc -> do
            decision <-
              solvablePred
                API.getInstEnvs
                reduceFamily
                (totalClassesOf env)
                (APIInternal.unsafeLiftTcM . ghcUnsolved env givens)
                givenPreds
                fuel0
                (GHC.mkClassPred target [t])
            case decision of
              Defer -> pure Nothing
              _ -> do
                reportDeclined env (API.ctLoc ct) target t decision
                pure (Just (ct, cls, t, isYes decision))
      _ -> pure Nothing

  dispatch cls famTc
    | cls == autoTraceClass env
    , famTc == canTraceTyCon env =
        Just (traceableClass env)
    | cls == autoProbeClass env
    , famTc == canProbeTyCon env =
        Just (probeableClass env)
    | cls == autoDescribeClass env
    , famTc == canDescribeTyCon env =
        Just (describableClass env)
    | otherwise = Nothing

--------------------------------------------------------------------------------
-- Diagnostics
--------------------------------------------------------------------------------

{- | Report a binding that will NOT be traced (resp. probed), and the
requirement that stopped it.

Two categories, because the reader needs to know which of these happened:

* @x-circuit-context-untraced@ — the instance environment has no match. A
  real answer, and the message ends with the fix.
* @x-circuit-context-undecided@ — the oracle could not decide and fell back
  to not tracing. This one may be a limitation of the approximation rather
  than a fact about the type, so it is the one worth promoting to an error
  (@-Werror=x-circuit-context-undecided@) on a design whose waveform is load
  bearing.

Both fall back to identity either way. @traceNamed@ is the escape hatch
that takes @Traceable@ as a real constraint, so a binding whose type has no
@Traceable@ instance is a compile error rather than a hole. A record with the
generic instance, or a tuple, is traced field by field, though: a field that
could have been recorded but cannot be only gets one of these warnings, and
is a hole. A field no recorder could ever take gets none (see below).

'Defer' is not reported at all: it is a round the solver will come back
from, not an answer. Neither is a binding no recorder could ever take (see
'neverRecordable'): a warning about it would have no fix.
-}
reportDeclined ::
  forall m.
  (API.MonadTcPlugin m) =>
  OracleEnv ->
  API.CtLoc ->
  -- | @Traceable@, @Probeable@ or @Describable@ — what was asked for
  API.Class ->
  -- | the payload type
  API.Type ->
  Decision ->
  m ()
reportDeclined env loc cls t = \case
  -- A declined description is not a lost signal: the binding is still
  -- recorded, as raw bits. So it gets its own category rather than
  -- untraced/undecided, which mean "lost" and which
  -- -Werror=x-circuit-context-untraced promotes.
  NoInstance blame
    | describing ->
        say
          Diag.Undescribed
          [ "recorded as raw bits, not described: " <> Diag.renderPlain t
          , "no instance for: " <> Diag.renderPlain blame
          , if GHC.noFreeVarsOfType blame
              then
                "Derive or write a clash-shockwaves Waveform instance so a typed"
                  <> " viewer shows its constructors and fields."
              else
                "Add the Waveform constraint to the enclosing signature (or"
                  <> " derive the instance it needs) so a typed viewer shows its"
                  <> " constructors and fields."
          ]
  GaveUp blame
    | describing ->
        say
          Diag.Undescribed
          [ "recorded as raw bits, not described: " <> Diag.renderPlain t
          , "the oracle could not decide: " <> Diag.renderPlain blame
          , "This may be a limit of the approximation rather than a fact about"
              <> " the type."
          , "Name the binding with traceSignalSW or probeSW, which take Waveform"
              <> " as a real constraint, to find out which."
          ]
  NoInstance blame ->
    unlessNeverRecordable blame $
      say
        Diag.Untraced
        [ headline <> Diag.renderPlain t
        , "no instance for: " <> Diag.renderPlain blame
        , remedy blame
        ]
  GaveUp blame ->
    unlessNeverRecordable blame $
      say
        Diag.Undecided
        [ headline <> Diag.renderPlain t
        , "the oracle could not decide: " <> Diag.renderPlain blame
        , "This may be a limit of the approximation rather than a fact about"
            <> " the type."
        , "Name the binding with traceNamed, which takes Traceable as a real"
            <> " constraint, to find out which."
        ]
  _ -> pure ()
 where
  -- A binding that could never be recorded in this mode, whatever instances
  -- were in scope, is not reported: the warning would have no fix (see
  -- 'neverRecordable').
  unlessNeverRecordable blame act = do
    never <- neverRecordable env (not probing) t blame
    if never then pure () else act

  probing = GHC.getOccString (GHC.getName cls) == "Probeable"

  say :: Diag.Category -> [String] -> m ()
  say cat body =
    APIInternal.unsafeLiftTcM (Diag.report spn cat body)

  -- 'ctLocSpan' is the REAL span; the diagnostic machinery takes the sum.
  spn = GHC.RealSrcSpan (GHC.ctLocSpan loc) Strict.Nothing

  describing = GHC.getOccString (GHC.getName cls) == "Describable"

  headline
    | probing = "not probed: "
    | otherwise = "not traced: "

{- | The next step for a binding that could have been recorded and was not,
read off the requirement that stopped it. A requirement on a data type
(@BitPack PacketStreamS2M@, @Traceable (Bus dom)@) wants an instance, or,
for a type Clash cannot translate, a @NonTranslatable@ declaration; one on a
type variable or a type family that did not reduce (@BitPack a@,
@Traceable (Fwd p)@) wants a constraint.

'Integer' and 'Natural' are the exception: Clash translates both, so a
@NonTranslatable@ declaration would be wrong, and would silence every later
decline that has a real fix. A payload of either is recorded on its own;
inside a composite (@Maybe Integer@) there is no 'BitPack' for it, so the
fix is the 64-bit type Clash would have used.
-}
remedy :: API.PredType -> String
remedy blame = case GHC.classifyPredType blame of
  GHC.ClassPred _ [arg]
    | Just wide <- sixtyFourBits arg ->
        "Clash translates "
          <> Diag.renderPlain arg
          <> " as 64 bits, but there is no BitPack for it inside another"
          <> " type: use "
          <> wide
          <> " in its place to record this binding."
  GHC.ClassPred cls args
    | not (null args)
    , all onDataType args ->
        if GHC.getOccString (GHC.getName cls) == "Traceable"
          then
            "Give it a Traceable instance: for a record of signals, derive"
              <> " Generic and write an empty instance."
          else
            "Derive or write that instance to record this binding."
              <> case args of
                -- NonTranslatable takes exactly one type.
                [arg] ->
                  " If Clash cannot translate the type, say so instead: type"
                    <> " instance NonTranslatable "
                    <> parens (Diag.renderPlain arg)
                    <> " = 'True."
                _ -> ""
  _ -> "Add that constraint to the enclosing signature to record this binding."
 where
  onDataType arg = case GHC.tcSplitTyConApp_maybe arg of
    Just (tc, _) -> not (GHC.isTypeFamilyTyCon tc)
    Nothing -> False
  sixtyFourBits arg = case GHC.tcSplitTyConApp_maybe arg of
    Just (tc, [])
      | GHC.getName tc == GHC.integerTyConName -> Just "Signed 64"
      | GHC.getName tc == GHC.naturalTyConName -> Just "Unsigned 64"
    _ -> Nothing
  parens ty
    | ' ' `elem` ty = "(" <> ty <> ")"
    | otherwise = ty

--------------------------------------------------------------------------------
-- Nothing to record
--------------------------------------------------------------------------------

{- | Whether a declined binding could never have been recorded in this mode,
whatever instances were in scope. Such a binding is not reported: a warning
about it has no fix, and these are a large share of what the renamer wraps
(it wraps every local, because it cannot see types).

What each mode records:

* A trace records WIRES: a 'Signal' (or @DSignal@), or a tuple, 'Vec' or
  record holding them. A type with no 'Signal' anywhere in its fields (a
  @Bool@ or @Vec 4 Bool@ computed inside a lambda, a @MemoryMap@, a function)
  is not a trace target at all.
* A probe records a VALUE at each step of a mealy machine, so a type holding
  a 'Signal' or a clock (it has no single value) is not a probe target.

Whether a type holds a signal is read off its constructors: that is a fact
about every type, and asking anyone to declare it would bring the warnings
back for every type nobody declared. Whether Clash can translate it is NOT
read off: @NonTranslatable@ declares it, for the declined type or for the
type its requirement is about (@Signal dom [a]@ stops at @BitPack [a]@). A
type nobody declared is taken to be translatable, so a binding of it that
cannot be recorded still warns.
-}
neverRecordable ::
  (API.MonadTcPlugin m) =>
  OracleEnv ->
  -- | 'True' for a trace, 'False' for a probe
  Bool ->
  -- | the declined type
  API.Type ->
  -- | the requirement that stopped it
  API.PredType ->
  m Bool
neverRecordable env tracing t blame = do
  notTarget <-
    if tracing
      then not <$> reaches True isWire t
      else reaches False isSequential t
  if notTarget
    then pure True
    else or <$> traverse (nonTranslatable env) (t : blamed)
 where
  isWire = \case Wire -> True; _ -> False
  isSequential = \case Wire -> True; ClockLine -> True; _ -> False
  blamed = case GHC.classifyPredType blame of
    GHC.ClassPred _ args -> filter (GHC.isLiftedTypeKind . GHC.typeKind) args
    _ -> []

-- | @NonTranslatable ty@ reduces to ''True'.
nonTranslatable :: (API.MonadTcPlugin m) => OracleEnv -> API.Type -> m Bool
nonTranslatable env ty = do
  famEnvs <- API.getFamInstEnvs
  let
    reduced =
      GHC.reductionReducedType . GHC.normaliseType famEnvs GHC.Nominal $
        GHC.mkTyConApp (nonTranslatableTyCon env) [ty]
  pure (reduced `GHC.eqType` boolTy True)

{- | Whether a binding of this type is one the recorder of this mode takes,
as far as the type's shape and @NonTranslatable@ tell: 'neverRecordable'
without a requirement to blame. For a binding the type checker has finished
with, outside the solver (see "Clash.CircuitContext.Plugin.Closed").
-}
recordableShape ::
  -- | the @NonTranslatable@ family
  API.TyCon ->
  -- | 'True' for a trace, 'False' for a probe
  Bool ->
  API.Type ->
  GHC.TcM Bool
recordableShape nonTranslatableTc tracing t = do
  famEnvs <- GHC.tcGetFamInstEnvs
  let
    reduce tc args =
      pure (GHC.reductionReducedType <$> GHC.reduceTyFamApp_maybe famEnvs GHC.Nominal tc args)
    reach = reachesWith (layerWith reduce)
    declined =
      GHC.reductionReducedType
        (GHC.normaliseType famEnvs GHC.Nominal (GHC.mkTyConApp nonTranslatableTc [t]))
        `GHC.eqType` boolTy True
  target <-
    if tracing
      then reach True (\case Wire -> True; _ -> False) t
      else not <$> reach False (\case Wire -> True; ClockLine -> True; _ -> False) t
  pure (target && not declined)

-- | What a type is made of, one constructor layer down.
data Layer
  = -- | A function or a polymorphic value: a computation, not data.
    Computation
  | -- | Clash's 'Signal'.
    Wire
  | {- | Clash's 'Clock'. It does hold a 'Signal' (a dynamic clock's periods),
    but a clock is not a data wire: Clash's own @traceSignal@ cannot record one
    either.
    -}
    ClockLine
  | -- | A primitive type (@Int#@, @ByteArray#@, …): no fields.
    Primitive
  | {- | An algebraic data type or newtype, with the fields of every
    constructor (existentials left as type variables).
    -}
    Algebraic [API.Type]
  | {- | Nothing to see: a type variable, a type family that does not reduce,
    an abstract type.
    -}
    Opaque

layer :: (API.MonadTcPlugin m) => API.Type -> m Layer
layer = layerWith reduceFamily

-- | 'layer', reducing type families with the given function.
layerWith ::
  (Monad m) => (API.TyCon -> [API.Type] -> m (Maybe API.Type)) -> API.Type -> m Layer
layerWith reduce = go (10 :: Int)
 where
  go fuel ty
    | GHC.isFunTy ty || GHC.isForAllTy ty = pure Computation
    | Just (tc, args) <- GHC.splitTyConApp_maybe ty = tyCon fuel tc args
    | otherwise = pure Opaque

  tyCon fuel tc args
    | GHC.isTypeFamilyTyCon tc =
        if fuel <= 0
          then pure Opaque
          else maybe (pure Opaque) (go (fuel - 1)) =<< reduce tc args
    | clashSignal "Signal" = pure Wire
    | clashSignal "Clock" = pure ClockLine
    | GHC.isPrimTyCon tc = pure Primitive
    | Just dcs <- GHC.tyConDataCons_maybe tc =
        pure . Algebraic $
          [ GHC.scaledThing f
          | dc <- dcs
          , let exs = GHC.mkTyCoVarTys (GHC.dataConExTyCoVars dc)
          , f <- GHC.dataConInstOrigArgTys dc (args <> exs)
          ]
    | otherwise = pure Opaque
   where
    clashSignal nm =
      GHC.getOccString tc == nm
        && fmap (GHC.moduleNameString . GHC.moduleName) (GHC.nameModule_maybe (GHC.getName tc))
          == Just "Clash.Signal.Internal"

-- | Steps the walk below may take before it stops and calls the type opaque.
walkFuel :: Int
walkFuel = 400

{- | Whether a layer @hit@ picks out is reachable through the type's fields.
Where the walk cannot see (a type variable, an abstract type, the budget run
out) the answer is @blind@: whichever answer keeps the binding reported.

Every visited type is remembered so a recursive type is seen once. A @Nat@ or
@Symbol@ argument (a length, a domain) is left out of what is remembered, or
@Vec n Bool@ would unfold into @Vec n1 Bool@, @Vec n2 Bool@, … until the
budget ran out. Any other argument is kept, a promoted one included: a type
family can choose a field's type by it (@X 'True@ holding a signal where
@X 'False@ does not), so the two are different types to the walk.
-}
reaches :: (API.MonadTcPlugin m) => Bool -> (Layer -> Bool) -> API.Type -> m Bool
reaches = reachesWith layer

-- | 'reaches', reading each layer with the given function.
reachesWith ::
  (Monad m) => (API.Type -> m Layer) -> Bool -> (Layer -> Bool) -> API.Type -> m Bool
reachesWith layerOf blind hit t0 = go walkFuel [] [t0]
 where
  go _ _ [] = pure False
  go fuel seen (t : rest)
    | fuel <= 0 = pure blind
    | Just k <- key t, any (sameKey k) seen = go (fuel - 1) seen rest
    | otherwise = do
        l <- layerOf t
        let seen' = maybe seen (: seen) (key t)
        case l of
          _ | hit l -> pure True
          Opaque | blind -> pure True
          Algebraic fs -> go (fuel - 1) seen' (fs <> rest)
          _ -> go (fuel - 1) seen' rest

  key t = case GHC.splitTyConApp_maybe t of
    Just (tc, args) -> Just (tc, filter mayHoldData args)
    Nothing -> Nothing

  sameKey (a, as) (b, bs) =
    a == b && length as == length bs && and (zipWith GHC.eqType as bs)

  -- Unbounded, and never deciding a field's type in practice: a length or a
  -- domain.
  mayHoldData arg =
    let k = GHC.typeKind arg
     in not (k `GHC.eqType` GHC.naturalTy || k `GHC.eqType` GHC.typeSymbolKind)

--------------------------------------------------------------------------------
-- Solvability approximation
--------------------------------------------------------------------------------

{- | One type-family reduction step, as 'solvablePred' wants it: the reduced
type, or 'Nothing' where no equation matches.
-}
reduceFamily ::
  (API.MonadTcPlugin m) => API.TyCon -> [API.Type] -> m (Maybe API.Type)
reduceFamily tc args =
  fmap GHC.reductionReducedType <$> API.matchFam tc args

{- | The flag-dispatch classes, whose constraints are total (see the guard in
'solvablePred').
-}
totalClassesOf :: OracleEnv -> [API.Class]
totalClassesOf env =
  [autoTraceClass env, autoProbeClass env, autoDescribeClass env, turnOnThePluginClass env]

fuel0 :: Int
fuel0 = 20

boolTy :: Bool -> API.Type
boolTy True = GHC.mkTyConTy GHC.promotedTrueDataCon
boolTy False = GHC.mkTyConTy GHC.promotedFalseDataCon

{- | The oracle's answer about one requirement.

Both negative answers carry the requirement they stopped at, which is the
difference between "this will not be traced" and a message a reader can act
on: for @Signal dom (Maybe (Packet dimX dimY))@ the blame is @BitPack
(Packet dimX dimY)@ (write the instance), for a size-polymorphic payload it
is the @KnownNat@ or @1 <= n@ the oracle cannot discharge (name it with an
explicit 'Clash.CircuitContext.Core.traceSignalC' instead).

They are kept APART because they mean different things. 'NoInstance' is a
proof; 'GaveUp' is this approximation reaching its limit, and a wire lost to
it is a bug in the oracle as often as it is a fact about the design.
-}
data Decision
  = Yes
  | {- | PROVED unsolvable — the instance environment has no match for this
    requirement. An answer.
    -}
    NoInstance API.PredType
  | {- | The oracle GAVE UP on this requirement: fuel exhausted, a predicate
    that is not a class (a type family such as the @Assert@ behind
    @1 <= n@), an ambiguous instance match, a literal-only class at a
    non-literal. Falls back the same way a 'NoInstance' does, but it is not
    an answer, and saying so is the difference between a limitation the
    reader can work around and one that hides.
    -}
    GaveUp API.PredType
  | {- | Not an answer at all: metavariables present, or a skolem-involving
    negative in a givens-free round (see the module header). The solver
    will ask again.
    -}
    Defer

isYes :: Decision -> Bool
isYes Yes = True
isYes _ = False

{- | Approximate whether @pred@ is solvable given the in-scope given
predicates.

Monadic over the instance-environment fetch, re-read at EVERY lookup:
classifying a matched instance's context forces lazy interface loading as a
side effect (e.g. @instance BitPack Int@'s home module), so a single
snapshot taken up front can miss instances that are visible by the time the
recursion needs them — observed as a wrong ''False' on the module's very
first oracle query.
-}
solvablePred ::
  (Monad m) =>
  m GHC.InstEnvs ->
  {- | One-step type-family reduction, for a constraint that is not a class
  constraint: the @Assert@ behind @1 <= 4096@ reduces to the empty
  constraint, which holds. Without it such a constraint looks like one
  nothing can be known about, and only GHC is asked ('ghcUnsolved').
  -}
  (API.TyCon -> [API.Type] -> m (Maybe API.Type)) ->
  {- | The flag-dispatch classes (@AutoTrace@\/@AutoProbe@), which are TOTAL:
  see the note at the guard that uses this.
  -}
  [API.Class] ->
  {- | What GHC leaves unsolved of a constraint under the givens, without
  committing anything (none: it holds): see 'ghcUnsolved'. Asked about
  @KnownNat@ of anything but a literal or a variable, about side conditions
  such as @1 <= n@, which the typelits plugins prove, or do not, and about a
  class constraint whose instance the oracle cannot pick.
  -}
  (API.PredType -> m [API.PredType]) ->
  [API.PredType] ->
  Int ->
  API.PredType ->
  m Decision
solvablePred getEnvs reduceFam totalClasses unsolved givenPreds = go
 where
  go fuel pred0
    | fuel <= 0 = pure (gaveUp pred0)
    | hasMetas pred0 = pure Defer
    | any (GHC.eqType pred0) givenPreds = pure Yes
    | otherwise = case GHC.classifyPredType pred0 of
        GHC.ClassPred cls args
          -- @AutoTrace (CanTrace c) c@ is solvable for EVERY c: the
          -- 'AutoTrace' ''False' instance matches any type with no context,
          -- and the ''True' one applies exactly when this oracle answers
          -- yes. So answer yes directly.
          --
          -- Recursing instead would answer a conservative NO, because the
          -- flag is a stuck family application and both 'AutoTrace'
          -- instances then look like candidates — not the unique match
          -- 'byInstance' requires. That matters because composite
          -- @Traceable@ instances carry their fields' requirements in this
          -- form, precisely so an untraceable field degrades on its own:
          -- a conservative NO here would make every tuple and record
          -- untraceable.
          | cls `elem` totalClasses -> pure Yes
          | GHC.getName cls == GHC.knownNatClassName
          , [n] <- args ->
              knownNat fuel cls n
          | GHC.getName cls == GHC.knownSymbolClassName ->
              pure (litOr (all (isJust . GHC.isStrLitTy) args) pred0)
          | GHC.getName cls == GHC.typeableClassName ->
              pure (litOr (GHC.noFreeVarsOfType pred0) pred0)
          | otherwise -> byInstance fuel cls args pred0
        -- Not a class constraint: an equality, or a type family such as the
        -- @Assert@ behind @1 <= n@. Reduce it and look again — @1 <= 4096@
        -- normalises to the empty constraint, which is a real Yes — and only
        -- give up when it will not budge. Nothing on this path is ever a
        -- proof of failure: not understanding a constraint says nothing about
        -- whether it holds.
        _ -> do
          reduced <- normalise fuel pred0
          if GHC.eqType reduced pred0
            then byGhc fuel pred0
            else
              if emptyConstraint reduced
                then pure Yes
                else reblame pred0 <$> go (fuel - 1) reduced

  litOr True _ = Yes
  litOr False pred0 = gaveUp pred0

  -- @KnownNat n@: a literal is known, and a given is known (caught by the
  -- eqType check above). Anything else is asked of GHC, with the plugins
  -- loaded for the module: a type family (@BitSize (Unsigned n)@, which is
  -- @n@ under a given @KnownNat n@), or arithmetic (@n + 1@, @CLog 2 n@) that
  -- only a solver plugin (ghc-typelits-knownnat) knows, under side conditions
  -- (@1 <= n@ for @CLog 2 n@). A yes is a promise that GHC will find the
  -- evidence, so the oracle does not predict what GHC or a plugin proves: it
  -- asks. Do not reduce the family here and ask about the result directly:
  -- that skips the comparison with the givens, and a given @KnownNat n@
  -- becomes a claimed proof that there is none.
  knownNat fuel cls n0
    | Just _ <- GHC.isNumLitTy n = pure Yes
    -- A bare type variable with no matching given: there is genuinely no
    -- evidence for it, and no solver plugin can conjure one. THIS is the
    -- proof.
    | isJust (GHC.getTyVar_maybe n) = pure (noInstance (GHC.mkClassPred cls [n]))
    | otherwise = byGhc fuel (GHC.mkClassPred cls [n])
   where
    n = GHC.expandTypeSynonyms n0

  -- Yes when GHC solves it. Otherwise the class constraints GHC left
  -- unsolved are asked about in turn, which blames the one that failed, and
  -- keeps a proof a proof: @KnownNat (n + m)@ without @KnownNat m@ leaves
  -- @KnownNat m@, of which there is no instance. Without such a class
  -- constraint, or when the oracle would say yes to all of them (GHC did
  -- not), the oracle gives up on the constraint it asked about: not knowing
  -- whether it holds is not a proof that it does not. A residual side
  -- condition is not blamed: GHC returns @1 <= n@ as the @Assert@ it reduced
  -- it to, which the reader never typed.
  byGhc fuel pred0 = do
    rest <- unsolved pred0
    case rest of
      [] -> pure Yes
      _ -> do
        ds <-
          traverse
            (go (fuel - 1))
            [r | r <- rest, isClassPred r, not (GHC.eqType r pred0)]
        pure $ case conj ds of
          d@(NoInstance _) -> d
          d@(GaveUp _) -> d
          _ -> gaveUp pred0
  isClassPred r = case GHC.classifyPredType r of
    GHC.ClassPred _ _ -> True
    _ -> False

  {- Bottom-up type-family normalisation, fuel-bounded. 'API.matchFam' takes
  ONE step and matches only against already-reduced arguments, so
  @Assert (1 <=? 4096) msg@ needs its argument reduced before the @Assert@
  equation applies at all — which is why this recurses into the arguments
  first rather than just calling matchFam at the root. -}
  normalise fuel ty
    | fuel <= 0 = pure ty
    | Just (tc, args) <- GHC.splitTyConApp_maybe ty = do
        args' <- traverse (normalise (fuel - 1)) args
        if GHC.isTypeFamilyTyCon tc
          then do
            step <- reduceFam tc args'
            case step of
              Just ty' -> normalise (fuel - 1) ty'
              Nothing -> pure (GHC.mkTyConApp tc args')
          else pure (GHC.mkTyConApp tc args')
    | otherwise = pure ty

  {- Report the requirement the DESIGNER wrote, not the normal form this
  oracle reduced it to. Normalising is an internal step; blaming
  @Assert (OrdCond (CmpNat 1 n) 'True 'True 'False) (TypeError …)@ when the
  signature says @1 <= n@ hands the reader a type they never typed. -}
  reblame orig = \case
    GaveUp _ -> gaveUp orig
    NoInstance _ -> noInstance orig
    other -> other

  -- @() :: Constraint@, what a discharged @Assert@ reduces to.
  emptyConstraint ty = case GHC.splitTyConApp_maybe ty of
    Just (tc, []) -> GHC.isCTupleTyConName (GHC.getName tc)
    _ -> False

  byInstance fuel cls args pred0 = do
    found <- lookupInstance cls args
    case found of
      Picked theta -> conj <$> traverse (go (fuel - 1)) theta
      NoMatch -> pure (noInstance pred0)
      -- Instances exist; the oracle could not pick one, so it asks GHC.
      -- Reporting this as "no instance" would be a lie the reader cannot
      -- check, and giving up declines what GHC solves: the 'Show' instance
      -- of 'Fixed', which every 'Fixed' 'Waveform' needs, has a variable
      -- that its head does not fix (@size ~ (int + frac)@ in its context).
      NoPick -> byGhc fuel pred0

  -- GHC picks an instance only when it is the one match AND no other
  -- instance could match once the type's variables are known (a potential
  -- unifier: @BitPack (T Int)@ beside @BitPack (T a)@, for @T b@). With one,
  -- GHC reports overlapping instances, so the oracle picks none either.
  lookupInstance cls args = do
    ienvs <- getEnvs
    pure $ case GHC.lookupInstEnv False ienvs cls args of
      ([(inst, dfunTys)], unifiers, _)
        | GHC.nullUnifiers unifiers
        , Just tys <- sequence dfunTys ->
            let
              (tvs, theta, _, _) = GHC.instanceSig inst
             in
              Picked (GHC.substTheta (GHC.zipTvSubst tvs tys) theta)
      ([], _, _) -> NoMatch
      _ -> NoPick

  -- All must hold. A proof of failure outranks a give-up (the conjunction
  -- definitely fails, and the proof is the better blame), and both outrank a
  -- defer. The FIRST of a kind is the one reported: it is the requirement
  -- written leftmost in the instance context, which is where a reader looks
  -- first.
  conj ds
    | (blame : _) <- [p | NoInstance p <- ds] = NoInstance blame
    | (blame : _) <- [p | GaveUp p <- ds] = GaveUp blame
    | all isYes ds = Yes
    | otherwise = Defer

  -- A negative involving skolems is only trustworthy when givens were
  -- actually present (simplifyInfer rounds have none).
  noInstance = negativeOr NoInstance
  gaveUp = negativeOr GaveUp

  negativeOr mk pred0
    | hasSkolems pred0, null givenPreds = Defer
    | otherwise = mk pred0

-- | What instance resolution makes of a class constraint.
data Lookup
  = -- | One instance applies: its context, instantiated.
    Picked [API.PredType]
  | -- | No instance matches.
    NoMatch
  | {- | Instances match, but the oracle cannot pick one: more than one
    matches, another might once the type's variables are known, or the one
    match has a variable that the constraint does not fix.
    -}
    NoPick

{- | What GHC leaves unsolved of @pred@ under @givens@: none when it holds.
The constraint solver runs on them as it would on the program, with every
plugin loaded for the module (the typelits ones prove the requirements this
is for), and its result is thrown away. Nothing is committed: the solve has
an inert set and evidence bindings of its own, and a constraint with a
metavariable (which it could unify) is never asked about.

This plugin is loaded too, so it would be asked again while GHC solves the
givens; 'speculating' keeps it out of that solve. This is
'GHC.Tc.Solver.tcCheckWanteds' (the same from GHC 9.6 to 9.12), returning
what is left over rather than whether anything is.
-}
ghcUnsolved :: OracleEnv -> [API.Ct] -> API.PredType -> GHC.TcM [API.PredType]
ghcUnsolved env givens pred0
  | any hasMetas (pred0 : map API.ctPred givens) = pure [pred0]
  | otherwise = do
      GHC.liftIO (writeIORef (speculating env) True)
      -- A solve that does not finish (GHC's limit on its rounds) reports an
      -- error: it belongs to this question, not to the program.
      result <- GHC.tryM . GHC.discardErrs $ do
        inerts <- GHC.tcCheckGivens GHC.emptyInert (GHC.listToBag (map GHC.ctEvId givens))
        case inerts of
          Just is -> do
            cts <- GHC.newWanteds GHC.PatCheckOrigin [pred0]
            (wc, _) <- GHC.runTcSInerts is (GHC.solveWanteds (GHC.mkSimpleWC cts))
            pure $
              if GHC.isSolvedWC wc
                then []
                else [GHC.ctPred ct | ct <- GHC.bagToList (GHC.wc_simple wc)] <> [pred0]
          -- The givens contradict each other: nothing here is reachable.
          Nothing -> pure [pred0]
      GHC.liftIO (writeIORef (speculating env) False)
      pure (either (const [pred0]) id result)

hasMetas :: API.PredType -> Bool
hasMetas = GHC.anyFreeVarsOfType (\v -> GHC.isTyVar v && GHC.isMetaTyVar v)

hasSkolems :: API.PredType -> Bool
hasSkolems = GHC.anyFreeVarsOfType (\v -> GHC.isTyVar v && not (GHC.isMetaTyVar v))
