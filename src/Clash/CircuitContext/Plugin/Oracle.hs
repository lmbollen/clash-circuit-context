{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

{- |
Copyright  :  (C) 2026, QBayLogic B.V.
License    :  BSD2 (see the file LICENSE)
Maintainer :  Lucas Bollen <lucas@qbaylogic.com>

The typechecker-plugin half: decides the 'Clash.CircuitContext.Auto.CanTrace'
and @CanProbe@ oracles by asking GHC whether @Traceable t@ (resp.
@Probeable t@) holds at the occurrence. The plugin builds NO instance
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

GHC decides ('ghcUnsolved'): its constraint solver runs on @Traceable t@
under the givens of the occurrence, with every plugin loaded for the module,
and the result is thrown away. So a yes is what GHC itself proves, and the
oracle needs no rules of its own for instances, type families or type-level
arithmetic. One thing it does not see: GHC does not pass quantified
constraints among the givens (@forall m. KnownNat m => BitPack (f m)@), so a
binding that needs one is declined.

A no lets a payload that cannot be recorded degrade to identity instead of
failing the build — and is also the reason a wire can go missing with nothing
said about it. So each no carries the constraint that GHC left unsolved, and
'Reason' tells a missing instance ('NoInstance') from any other reason
('Unsolved', 'Unfinished'), because the fix differs.

They report in separate warning categories; see
"Clash.CircuitContext.Plugin.Diagnostics".
-}
module Clash.CircuitContext.Plugin.Oracle (oracle, recordableShape) where

import Control.Monad (unless)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (partition, stripPrefix)
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, mapMaybe)

import qualified GHC.Builtin.Names as GHC
import qualified GHC.Builtin.Types as GHC
import qualified GHC.Core.DataCon as GHC
import qualified GHC.Core.FamInstEnv as GHC (FamInstEnvs, normaliseType)
import qualified GHC.Core.InstEnv as GHC
import qualified GHC.Core.Predicate as GHC
import qualified GHC.Core.Reduction as GHC (reductionReducedType)
import qualified GHC.Core.TyCo.FVs as GHC
import qualified GHC.Core.TyCo.Rep as GHC (scaledThing)
import qualified GHC.Core.TyCon as GHC
import qualified GHC.Core.Type as GHC
import qualified GHC.Data.Strict as Strict
import qualified GHC.Plugins as GHC (
  DynFlags (solverIterations),
  getOccString,
  moduleName,
  moduleNameString,
  nameModule_maybe,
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
  Implication (ic_wanted),
  WantedConstraints (wc_impl, wc_simple),
  ctEvId,
  ctPred,
  mkSimpleWC,
 )
import qualified GHC.Tc.Types.Origin as GHC (CtOrigin (PatCheckOrigin))
import qualified GHC.Tc.Utils.Env as GHC (tcGetInstEnvs)
import qualified GHC.Tc.Utils.Monad as GHC (
  liftIO,
  tryTc,
  updTopFlags,
 )
import qualified GHC.Tc.Utils.TcMType as GHC (newWanteds)
import qualified GHC.Tc.Utils.TcType as GHC
import qualified GHC.TcPlugin.API as API
import qualified GHC.TcPlugin.API.Internal as APIInternal (unsafeLiftTcM)
import qualified GHC.Types.Error as GHC (errorsOrFatalWarningsFound)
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
  auto <- ownModule "Clash.CircuitContext.Auto"
  -- 'HasCircuitContext' asks for the plugin classes too, so they live in Core.
  core <- ownModule "Clash.CircuitContext.Core"
  let
    tc nm = API.tcLookupTyCon =<< API.lookupOrig auto (API.mkTcOcc nm)
    cl md nm = API.tcLookupClass =<< API.lookupOrig md (API.mkTcOcc nm)
  OracleEnv
    <$> tc "CanTrace"
    <*> tc "CanProbe"
    <*> cl auto "AutoTrace"
    <*> cl auto "AutoProbe"
    <*> cl auto "Traceable"
    <*> cl auto "Probeable"
    <*> tc "CanDescribe"
    <*> cl auto "AutoDescribe"
    <*> cl auto "Describable"
    <*> tc "NonTranslatable"
    <*> cl core "TurnOnThePlugin"
    <*> cl core "TurnOnTheCircuitContextPlugin"
    <*> APIInternal.unsafeLiftTcM (GHC.liftIO $ newIORef False)
 where
  ownModule nm = do
    let modName = API.mkModuleName nm
    found <- API.findImportedModule modName =<< API.resolveImport modName Nothing
    case found of
      API.Found _ md -> pure md
      _ ->
        error $
          "Clash.CircuitContext.Plugin: "
            <> nm
            <> " not found (missing clash-circuit-context dependency?)"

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
rewriteFlag env fam cls givens [t] = do
  rewriteEnv <- API.askRewriteEnv
  let
    loc = API.rewriteEnvCtLoc rewriteEnv
    wanted = case GHC.re_flavour rewriteEnv of
      GHC.Wanted -> True
      _ -> False
    flag
      | GHC.noFreeVarsOfType t = answer env loc givens cls t
      -- Not ground, but never recordable whatever its unknowns are:
      -- @NonTranslatable@ reduces to ''True' for the type as it stands (a
      -- list, a function, …). Say so NOW, while GHC is still inferring the
      -- type of the binding. Deferring would leave a @CanTrace@ constraint
      -- over the unknowns, which GHC will not quantify over, so a closed
      -- binding such as @xs = Nothing : xs@ would lose its generalisation,
      -- and a second use at another type would not compile (#24). Never
      -- recordable is never reported ('neverRecordable').
      | otherwise = do
          famEnvs <- GHC.tcGetFamInstEnvs
          if cls /= describableClass env && nonTranslatable famEnvs (nonTranslatableTyCon env) t
            then pure (Just False)
            else
              if wanted && not (null givens) && not (any (holdsFlag . API.ctPred) givens)
                then answer env loc givens cls t
                else pure Nothing
  maybe API.TcPluginNoRewrite rewriteTo
    <$> APIInternal.unsafeLiftTcM (unlessAsking env flag)
 where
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
rewriteFlag _ _ _ _ _ = pure API.TcPluginNoRewrite

--------------------------------------------------------------------------------
-- Solver stage: stuck Auto{Trace,Probe} wanteds (givens available)
--------------------------------------------------------------------------------

solveStuck :: OracleEnv -> API.TcPluginSolver
solveStuck env givens wanteds = do
  decided <- catMaybes <$> traverse stuck wanteds
  results <- traverse solve1 decided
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
  stuck ct =
    case GHC.classifyPredType (API.ctPred ct) of
      GHC.ClassPred cls [flagTy, t]
        | Just (famTc, [t']) <- GHC.splitTyConApp_maybe flagTy
        , t' `GHC.eqType` t
        , Just target <- dispatch cls famTc ->
            fmap (ct,cls,t,)
              <$> APIInternal.unsafeLiftTcM
                (unlessAsking env (answer env (API.ctLoc ct) givens target t))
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

{- | Report a binding that will NOT be traced (resp. probed), why, and what
would change that.

Two categories, because the fix differs: @x-circuit-context-untraced@ for a
missing instance, and @x-circuit-context-undecided@ for anything else GHC
could not solve, or had to stop on. A declined description is not a lost
signal: the binding is still recorded, as raw bits. So it has a category of
its own, which @-Werror=x-circuit-context-untraced@ does not promote.

The binding falls back to identity in each case. @traceNamed@ is the escape
hatch that takes @Traceable@ as a real constraint, so a binding whose type has
no @Traceable@ instance is a compile error rather than a hole. A record with
the generic instance, or a tuple, is traced field by field, though: a field
that could have been recorded but cannot be only gets one of these warnings,
and is a hole. A binding or field no recorder could ever take gets none (see
'neverRecordable'): the warning would have no fix.
-}
reportDeclined ::
  OracleEnv ->
  API.CtLoc ->
  -- | @Traceable@, @Probeable@ or @Describable@ — what was asked for
  API.Class ->
  -- | the payload type
  API.Type ->
  Reason ->
  GHC.TcM ()
reportDeclined env loc cls t reason
  | cls == describableClass env =
      say Diag.Undescribed "recorded as raw bits, not described: "
  | otherwise = do
      famEnvs <- GHC.tcGetFamInstEnvs
      unless (neverRecordable famEnvs env (not probing) t blamed) $
        say category (if probing then "not probed: " else "not traced: ")
 where
  probing = cls == probeableClass env

  say cat headline = Diag.report spn cat ((headline <> Diag.renderPlain t) : why)

  -- 'ctLocSpan' is the REAL span; the diagnostic machinery takes the sum.
  spn = GHC.RealSrcSpan (GHC.ctLocSpan loc) Strict.Nothing

  (category, blamed, why) = case reason of
    NoInstance p ->
      ( Diag.Untraced
      , Just p
      ,
        [ "no instance for: " <> Diag.renderPlain p
        , if cls == describableClass env then describeRemedy p else remedy p
        ]
      )
    Unsolved p ->
      ( Diag.Undecided
      , Just p
      , case typeErrorText p of
          Just text
            | Nothing <- stripPrefix unsatisfied text ->
                ["GHC reports a custom type error: " <> text]
          text ->
            [ "GHC could not solve: "
                <> fromMaybe (Diag.renderPlain p) (stripPrefix unsatisfied =<< text)
            , "Add that constraint to the enclosing signature, or turn on a"
                <> " solver plugin that proves it."
            ]
      )
    Unfinished ->
      ( Diag.Undecided
      , Nothing
      ,
        [ "GHC's constraint solver reached a limit before it had an answer."
        , "Raise -fconstraint-solver-iterations for this module."
        ]
      )
  -- What GHC says of a comparison such as @1 <= n@ ('typeErrorText').
  unsatisfied = "Cannot satisfy: "

{- | The text of a constraint that is a type error, or an @Assert@ with one:
GHC leaves @1 <= n@ as an @Assert@ with the text @Cannot satisfy: 1 <= n@.
-}
typeErrorText :: API.PredType -> Maybe String
typeErrorText p =
  Diag.renderPlain . GHC.pprUserTypeErrorTy
    <$> listToMaybe (mapMaybe GHC.userTypeError_maybe (p : args))
 where
  args = maybe [] snd (GHC.splitTyConApp_maybe p)

-- | The next step for a payload that is recorded but has no description.
describeRemedy :: API.PredType -> String
describeRemedy blame
  | GHC.noFreeVarsOfType blame =
      "Derive or write a clash-shockwaves Waveform instance so a typed"
        <> " viewer shows its constructors and fields."
  | otherwise =
      "Add the Waveform constraint to the enclosing signature (or"
        <> " derive the instance it needs) so a typed viewer shows its"
        <> " constructors and fields."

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
  GHC.FamInstEnvs ->
  OracleEnv ->
  -- | 'True' for a trace, 'False' for a probe
  Bool ->
  -- | the declined type
  API.Type ->
  -- | the requirement that stopped it, if there is one
  Maybe API.PredType ->
  Bool
neverRecordable famEnvs env tracing t blame =
  not (hasTargetShape famEnvs tracing t)
    || any (nonTranslatable famEnvs (nonTranslatableTyCon env)) (t : blamed)
 where
  blamed = case GHC.classifyPredType <$> blame of
    Just (GHC.ClassPred _ args) -> filter (GHC.isLiftedTypeKind . GHC.typeKind) args
    _ -> []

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
  pure $
    hasTargetShape famEnvs tracing t && not (nonTranslatable famEnvs nonTranslatableTc t)

-- | @NonTranslatable ty@ reduces to ''True'.
nonTranslatable :: GHC.FamInstEnvs -> API.TyCon -> API.Type -> Bool
nonTranslatable famEnvs nonTranslatableTc ty =
  reduced famEnvs (GHC.mkTyConApp nonTranslatableTc [ty]) `GHC.eqType` boolTy True

-- | A type with its type families reduced.
reduced :: GHC.FamInstEnvs -> API.Type -> API.Type
reduced famEnvs = GHC.reductionReducedType . GHC.normaliseType famEnvs GHC.Nominal

{- | Whether a type holds what this mode records: a signal for a trace
('True'), and neither a signal nor a clock for a probe. Where the fields
cannot be seen, it does: that keeps the binding reported.
-}
hasTargetShape :: GHC.FamInstEnvs -> Bool -> API.Type -> Bool
hasTargetShape famEnvs tracing t
  | tracing = reaches famEnvs True (\case Wire -> True; _ -> False) t
  | otherwise =
      not (reaches famEnvs False (\case Wire -> True; ClockLine -> True; _ -> False) t)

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

layer :: GHC.FamInstEnvs -> API.Type -> Layer
layer famEnvs ty0
  | GHC.isFunTy ty || GHC.isForAllTy ty = Computation
  | Just (tc, args) <- GHC.splitTyConApp_maybe ty = tyCon tc args
  | otherwise = Opaque
 where
  ty = reduced famEnvs ty0

  tyCon tc args
    | GHC.isTypeFamilyTyCon tc = Opaque
    | clashSignal "Signal" = Wire
    | clashSignal "Clock" = ClockLine
    | GHC.isPrimTyCon tc = Primitive
    | Just dcs <- GHC.tyConDataCons_maybe tc =
        Algebraic
          [ GHC.scaledThing f
          | dc <- dcs
          , let exs = GHC.mkTyCoVarTys (GHC.dataConExTyCoVars dc)
          , f <- GHC.dataConInstOrigArgTys dc (args <> exs)
          ]
    | otherwise = Opaque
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
reaches :: GHC.FamInstEnvs -> Bool -> (Layer -> Bool) -> API.Type -> Bool
reaches famEnvs blind hit t0 = go walkFuel [] [t0]
 where
  go _ _ [] = False
  go fuel seen (t : rest)
    | fuel <= 0 = blind
    | Just k <- key t, any (sameKey k) seen = go (fuel - 1) seen rest
    | otherwise =
        let seen' = maybe seen (: seen) (key t)
         in case layer famEnvs t of
              l | hit l -> True
              Opaque | blind -> True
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
-- The decision
--------------------------------------------------------------------------------

{- | The flag for @cls t@, or 'Nothing' to be asked again later. A 'False' is
reported at the location.
-}
answer ::
  OracleEnv ->
  API.CtLoc ->
  [API.Ct] ->
  API.Class ->
  API.Type ->
  GHC.TcM (Maybe Bool)
answer env loc givens cls t = do
  decision <- decide env givens cls t
  case decision of
    Defer -> pure Nothing
    Yes -> pure (Just True)
    No reason -> Just False <$ reportDeclined env loc cls t reason

-- | 'Nothing' while GHC works on a question of this plugin ('speculating').
unlessAsking :: OracleEnv -> GHC.TcM (Maybe a) -> GHC.TcM (Maybe a)
unlessAsking env act = do
  asking <- GHC.liftIO (readIORef (speculating env))
  if asking then pure Nothing else act

{- | The classes whose constraints always hold in the program, and that GHC
leaves unsolved when the oracle asks it ('ghcUnsolved'), because this plugin
stays out of that solve.

@AutoTrace (CanTrace c) c@ holds for EVERY @c@: the ''False' instance matches
any type, and the plugin picks the ''True' one only when that holds.
Composite 'Clash.CircuitContext.Auto.Traceable' instances carry the
requirements of their fields in this form, so that a field that cannot be
recorded is left out on its own. To count such a leftover as a failure would
decline every tuple and every record.
-}
alwaysHolds :: OracleEnv -> API.PredType -> Bool
alwaysHolds env pred0 = case GHC.classifyPredType pred0 of
  GHC.ClassPred cls _ ->
    cls
      `elem` [ autoTraceClass env
             , autoProbeClass env
             , autoDescribeClass env
             , turnOnThePluginClass env
             ]
  _ -> False

boolTy :: Bool -> API.Type
boolTy True = GHC.mkTyConTy GHC.promotedTrueDataCon
boolTy False = GHC.mkTyConTy GHC.promotedFalseDataCon

-- | The oracle's answer about one type.
data Decision
  = Yes
  | No Reason
  | {- | Not an answer at all: metavariables present, or a negative about a
    type variable in a round without givens (see the module header). The
    solver will ask again.
    -}
    Defer

{- | Why GHC does not solve @Traceable t@. The constraint is the one GHC was
left with, which is what makes the message one a reader can act on: for
@Signal dom (Maybe (Packet dimX dimY))@ it is @BitPack (Packet dimX dimY)@
(write the instance), for a size-polymorphic payload the @KnownNat@ or @1 <=
n@ that the signature does not give.
-}
data Reason
  = -- | No instance matches this constraint.
    NoInstance API.PredType
  | {- | GHC could not solve this constraint, and a missing instance is not
    the reason: a side condition (@1 <= n@), a width from arithmetic
    (@KnownNat (n + 1)@), or instances that overlap.
    -}
    Unsolved API.PredType
  | {- | GHC stopped at its limit on rounds (@-fconstraint-solver-iterations@),
    and nothing else is known to be in the way.
    -}
    Unfinished

{- | Whether @cls t@ holds under the givens: GHC decides ('ghcUnsolved').

A negative that blames a type variable counts only when there are givens
(the rounds of @simplifyInfer@ have none). Of the constraints GHC left
unsolved, one without an instance is blamed before any other.
-}
decide :: OracleEnv -> [API.Ct] -> API.Class -> API.Type -> GHC.TcM Decision
decide env givens cls t
  | hasMetas t = pure Defer
  | otherwise =
      ask >>= \case
        Just [] -> pure Yes
        Just rest -> blame rest
        Nothing
          | tooEarly t -> pure Defer
          -- Ask again with more rounds, for the reason only: the program has
          -- to be solved under the module's own limit, so a yes is no yes.
          | otherwise ->
              GHC.updTopFlags (\flags -> flags{GHC.solverIterations = 20}) ask >>= \case
                Just rest@(_ : _) -> blame rest
                _ -> pure (No Unfinished)
 where
  ask =
    fmap (filter (not . alwaysHolds env)) <$> ghcUnsolved env givens (GHC.mkClassPred cls [t])
  tooEarly ty = null givens && hasSkolems ty
  blame rest = do
    instEnvs <- GHC.tcGetInstEnvs
    pure $ case partition (hasNoInstance instEnvs) (filter (not . tooEarly) rest) of
      (p : _, _) -> No (NoInstance p)
      (_, p : _) -> No (Unsolved p)
      _ -> Defer

{- | Whether no instance matches. GHC solves 'GHC.TypeLits.KnownNat' without
instances: there is none for a variable, and arithmetic is not a question of
instances.
-}
hasNoInstance :: GHC.InstEnvs -> API.PredType -> Bool
hasNoInstance instEnvs pred0 = case GHC.classifyPredType pred0 of
  GHC.ClassPred cls [n]
    | GHC.getName cls == GHC.knownNatClassName -> isJust (GHC.getTyVar_maybe n)
  GHC.ClassPred cls args
    | ([], _, _) <- GHC.lookupInstEnv False instEnvs cls args -> True
  _ -> False

{- | What GHC leaves unsolved of @pred@ under @givens@: none when it holds.
The constraint solver runs on them as it would on the program, with every
plugin loaded for the module and under the module's limit on rounds, and its
result is thrown away. So a yes is what GHC proves, not a prediction of it.
'Nothing' when GHC stopped at a limit, so there is no answer. (A larger limit
here would answer yes to what the program then cannot solve.)

Nothing is committed: the solve has an inert set and evidence bindings of its
own, and no constraint or given with a metavariable (which it could unify)
takes part.

This plugin is loaded too, so it would be asked again while GHC solves the
givens; 'speculating' keeps it out of that solve. This is
'GHC.Tc.Solver.tcCheckWanteds' (the same from GHC 9.6 to 9.12), returning
what is left over rather than whether anything is.
-}
ghcUnsolved :: OracleEnv -> [API.Ct] -> API.PredType -> GHC.TcM (Maybe [API.PredType])
ghcUnsolved env givens pred0 = do
  GHC.liftIO (writeIORef (speculating env) True)
  -- An error is GHC stopping at a limit. It belongs to this question, not to
  -- the program, so 'GHC.tryTc' keeps it out of the module's errors.
  (result, msgs) <- GHC.tryTc $ do
    -- No inert set: the givens contradict each other, so this code is
    -- unreachable. Ask without them.
    inerts <-
      GHC.tcCheckGivens GHC.emptyInert . GHC.listToBag $
        [GHC.ctEvId ct | ct <- givens, not (hasMetas (API.ctPred ct))]
    wanteds <- GHC.newWanteds GHC.PatCheckOrigin [pred0]
    unsolvedIn . fst
      <$> GHC.runTcSInerts
        (fromMaybe GHC.emptyInert inerts)
        (GHC.solveWanteds (GHC.mkSimpleWC wanteds))
  GHC.liftIO (writeIORef (speculating env) False)
  pure (if GHC.errorsOrFatalWarningsFound msgs then Nothing else result)
 where
  unsolvedIn wc =
    map GHC.ctPred (GHC.bagToList (GHC.wc_simple wc))
      <> concatMap (unsolvedIn . GHC.ic_wanted) (GHC.bagToList (GHC.wc_impl wc))

hasMetas :: API.PredType -> Bool
hasMetas = GHC.anyFreeVarsOfType (\v -> GHC.isTyVar v && GHC.isMetaTyVar v)

hasSkolems :: API.PredType -> Bool
hasSkolems = GHC.anyFreeVarsOfType (\v -> GHC.isTyVar v && not (GHC.isMetaTyVar v))
