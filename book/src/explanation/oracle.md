# About the oracle

The plugin wraps every named local binding in `autoTrace`. It does so in the
renamer pass, before GHC knows the type of the binding. Yet many bindings
cannot be recorded at all: a function, a list, a type without `BitPack`.
This page explains how the plugin copes with that, and why it reports what
it reports.

## Why there is an oracle

The simple design would be to require `Traceable` of every wrapped binding.
But then every binding whose type cannot be recorded would be a type error,
an instrumented design would hardly ever compile, and turning on the plugin
for a whole package would be out of the question.

So `autoTrace` asks a question at the type level instead: `CanTrace t`. A
type checker plugin, the oracle, answers it with `'True` or `'False` for the
type of the binding. For `'False`, `autoTrace` is the identity. As a
result, code never fails to compile because something cannot be recorded.

## How the oracle decides

To answer `CanTrace t`, the oracle has to know whether GHC can solve
`Traceable t`. So it simply asks GHC. It hands the constraint to GHC's
constraint solver, together with the constraints of your signature and the
solver plugins of your module, and then throws the result away. A failed
attempt is therefore not an error in your module, and a `'True` is always
something GHC can prove. (A wrong `'True` would show up as a type error in
your code.)

If GHC cannot solve the constraint, the answer is `'False`, and the plugin
reports the constraint that GHC could not solve, as
`x-circuit-context-untraced`. The message also says what to do about it:

- If an instance is missing, write the instance, or add the constraint to
  the signature.
- If the constraint is not about an instance, for example `1 <= n`, add it
  to the signature, or turn on a solver plugin that proves it.
- If GHC hit a limit before it reached an answer, increase
  `-fconstraint-solver-iterations`.

One gap remains: GHC does not show a plugin the quantified constraints of a
signature, such as `forall m. KnownNat m => BitPack (f m)`. If a signal
depends on one, also add the plain constraint that the signal needs, for
example `BitPack (f n)`.

## Why a lost signal is a warning

Falling back to the identity has a downside: a signal that could not be
recorded looks exactly like a signal that nobody asked for. That is why the
plugin reports every decision that costs a signal, as a GHC warning that
includes the fix. Because these are ordinary GHC warnings, a project that
wants no lost signals at all can make them errors with `-Werror=`.

## Why some bindings are not reported

A warning that comes without a fix is noise, and noise teaches users to
turn the whole category off. So the plugin stays quiet about bindings that
no recorder could ever take:

- Most named bindings in a component are not signals at all: a `Bool` in a
  lambda, a configuration value, a helper function. A trace records only
  signals, so nothing is lost here.
- Some types can never become hardware: lists, functions, references. The
  type family `NonTranslatable` declares them. A declaration is better than
  a guess here, because a wrong guess that one of your types is not
  translatable would hide a signal that was really lost. With a
  declaration, a type that nobody declared still warns, and the warning
  offers the declaration as one of the fixes.
- A binding with a higher-rank type is always a function, so it is never a
  signal.

Whether a type contains a signal, on the other hand, is not declared. It is
a fact about each type, and the oracle reads it from the constructors.
