# About the design hierarchy

The waveform of a large design is hard to read when all its signals sit in
one long list. clash-circuit-context gives the waveform the hierarchy of the
source instead: one scope for each instance of a component, nested the way
the components call each other. This page explains how the package learns
that hierarchy, and why it names instances the way it does.

{{#drawio path="diagrams/hierarchy.drawio" alt="The design top calls counter twice. In the waveform, top has the signal out and two scopes, counter#0 and counter#1, each with count and next"}}

## The context is an implicit parameter

Clash code is ordinary Haskell, and a simulation is the evaluation of lazy
lists. There is no elaboration step that walks the design and could tell
which instance sits inside which. So the package carries the position in
the hierarchy along as a value: the implicit parameter `?circuitContext`,
which is what `HasCircuitContext` asks for.

`component "f" e` evaluates `e` with a context that is one level deeper,
`f`. Every trace and probe inside `e` takes its path from that context when
it is created. This is also why a function without `OPAQUE` records into the
scope of its caller: it has no `component` of its own, so it simply uses the
context that its caller passes on.

The constraint has a cost: it spreads. A function that calls an
instrumented function needs `HasCircuitContext` too, unless it calls it
under a function that supplies the context, such as `writeWaveform` or
`withoutCircuitContext`. In return, the type checker makes you say where
the hierarchy starts and where recording stops, and it will not let you
forget.

## Why `OPAQUE`

The plugin needs some mark that says "this function is a component". The
constraint alone is not enough, because a small helper with
`HasCircuitContext` often belongs in the scope of its caller. `OPAQUE` is
that mark.

It is also the right mark, because of what it does to GHC. `OPAQUE` stops
GHC from inlining or specialising the function, so each call stays a
separate application. The package tells instances apart by their identity
on the heap (see below), which only works if each call stays separate: a
call that GHC inlines, or shares with another call, loses its identity.
Clash reads `OPAQUE` too, and makes each `OPAQUE` function a module of its
own in the HDL. So a component in the waveform is also a module in the
hardware.

## How instances are named

When a parent calls the same component twice, the two instances need
different names. The package identifies an instance by the identity of its
data on the heap, not by its name, and then numbers the siblings:
`name#0`, `name#1`, and so on.

### Why `#` and not `_`

In a waveform, `_` followed by a number already means a position in a
structure: an element of a `Vec`, a field of a tuple, or an index of
`imapComponents`. A second instance must not look like such an element.
Suppose a scope has a vector `y`, with the elements `y_0`, `y_1`, and so on,
and also calls a helper twice that records a signal `y` in this scope. The
two calls give `y#0` and `y#1`, which cannot be mistaken for elements of
the vector, whichever elements a test happens to evaluate.

### Why the numbers follow the source

The numbers come from the calls, in the order of the source, not from the
order in which the simulation reaches them. A lazy simulation can easily
evaluate the second instance first, and if the numbers followed evaluation,
a small change to a test could swap the names of two instances.

To know where each call is, the plugin uses the same mechanism as
`HasCallStack`. `HasCircuitContext` asks for a `CallStack`, and GHC adds the
site of each call to it. This works however the function is called: a
plain call, through `$`, as an operator, partially applied, as a
higher-rank argument, and from another module. In HDL the call sites have
no effect: a component is one module, however often it is called.

### What the numbers do not promise

The numbers rank the instances that the run actually evaluated. If a test
evaluates only some instances, those are numbered in the same order, but
from 0. For example, if a test reads only one output of a sorting network,
the comparators that this output needs are `cas#0`, `cas#1`, and so on, and
`cas#4` can be a different comparator than in a test that reads all
outputs. An instance that is the only one evaluated gets no number at all:
`syncFF`, not `syncFF#0`.

So within one waveform, the numbers follow the source. Between two
waveforms, compare the names only when the two tests evaluate the same
parts of the design.

### When the source cannot give an order

Some instances do not have a call site of their own, and are numbered in
the order in which the simulation first reaches them:

- Instances that come from one call, such as `map` over a vector. The source
  cannot order them, and the simulation may well evaluate them in reverse.
  Use `imapComponents` to name element `i` as `name_i` instead.
- Instances made through a local function without a type signature. GHC
  adds a call site only to a function whose type asks for it. Give the
  helper a signature with `HasCircuitContext`.
- Instances made through a shared partial application, such as
  `where a = acc` followed by `a 1` and `a 100`: `acc` is called in only one
  place.

Class methods, and functions with an annotation other than
`NoCircuitScope`, are not split into a wrapper and a worker by the plugin.
Their instances are still numbered by call site, because the next function
that is split receives their call sites too. In HDL, however, these
functions keep the call sites as an argument, and Clash makes a variant of a
function for each constant argument. Such a function with `OPAQUE` therefore
becomes one module per call site (see [How to generate
HDL](../how-to/hdl.md)). This is why the plugin warns about `OPAQUE` on a
method of a class with `HasCircuitContext`. A method that only calls a
top-level component avoids the problem.

### Names that are already taken

A number never produces a name that the scope already has. The name of a
binding or a field cannot contain `#` (a `MagicHash` name has one, but only
at its end), so only a name that you pass as a string, for example to
`component`, can clash. If such a name is `name#0`, the instances of `name`
get two signs instead: `name##0`, `name##1`, and so on (see [Names that are
taken](../reference/waveform-files.md#names-that-are-taken)).

For how signals and scopes are ordered and named in a waveform, see
[Waveform files](../reference/waveform-files.md#the-waveform).

## Scopes are components, and nothing else

A record or a vector is data, not a level of the design. So the package
records the fields of a record as siblings (`bus_addr`), not as a scope
`bus` with a signal `addr` in it. Before this rule, most scopes in the
waveforms of a real test suite were data structures, and the hierarchy of
the design was hard to find among them.
