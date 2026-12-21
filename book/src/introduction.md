# Introduction

When a [Clash](https://clash-lang.org/) simulation gives the wrong answer,
the outputs alone rarely tell you why. You want to see the signals inside
the design. Clash can write them to a waveform: wrap each signal in
`traceSignal1`, give it a name, and call `dumpVCD`. That works for a few
signals, but it does not scale to a real design. You edit the design for
every signal you want to see, every name must be unique across the whole
simulation, and the result is one flat list in which nothing says which
component a signal belongs to.

clash-circuit-context records the signals for you, and keeps the structure
of the design. Each component becomes a scope in the waveform, nested the
way the components call each other, and each signal inside it has the name
you gave it in the source. Two instances of the same component are two
scopes, so their signals never clash.

You do not call a trace function for each signal. Instead, you add two
annotations to a function:

- a `HasCircuitContext` constraint in its signature
- an `{-# OPAQUE #-}` pragma

A GHC plugin then turns the function into a component, and records each of
its named local bindings. Run the simulation as usual, and you get a
waveform file (FST or VCD) with a JSON file beside it. The JSON file tells a
waveform viewer the type of each signal, so the viewer can show `Busy 2`
rather than a row of bits.

{{#drawio path="diagrams/pipeline.drawio" steps="layers" alt="The plugin rewrites the design. A simulation records it. The dump writes a waveform file and a JSON file for a viewer."}}

## What the plugin does to your code

You write a function with the two annotations:

```haskell
counter :: (HasCircuitContext) => Signal System Bool -> Signal System (Unsigned 8)
counter enable = count
 where
  count = register clockGen resetGen enableGen 0 next
  next = mux enable (count + 1) count
{-# OPAQUE counter #-}
```

Before type checking, the plugin rewrites it to approximately this:

```haskell
counter enable =
  component "counter"
    ( let count = autoTrace "count" (register clockGen resetGen enableGen 0 next)
          next = autoTrace "next" (mux enable (count + 1) count)
       in count
    )
```

- `component "counter"` opens a scope for each instance of `counter`.
- `autoTrace "count"` records the signal `count` in that scope. Not every
  binding can be recorded: a function, a list or a type without `BitPack`
  cannot. For those, `autoTrace` does nothing, and the plugin can warn you
  that a signal was lost.
- `HasCircuitContext` passes the current scope from each caller to the
  function it calls. The function that runs the simulation, such as
  `writeWaveform`, supplies the top of the hierarchy.

A few words come back throughout the book. A *component* is a function with
a scope of its own. A *trace* records a signal, and a *probe* records a value
inside the step function of a Mealy or Moore machine. The *sidecar* is the
JSON file beside the waveform. For the precise rules, see [What the plugin
instruments](reference/instrumentation.md).

None of this ends up in hardware. When Clash generates HDL, every recording
function is the identity, so the HDL behaves exactly like that of the design
without instrumentation, although its text differs. See [How to generate HDL
from an instrumented design](how-to/hdl.md).

## How this book is organised

The book follows [Diátaxis](https://diataxis.fr/). Each page has one purpose:

| Part | Read it when you want to |
|---|---|
| [Tutorials](tutorials/first-waveform.md) | learn the package, step by step |
| How-to guides | do a specific task, for example [keep waveforms from a test suite](how-to/test-suite.md) |
| Reference | look up a fact, for example the [warning categories](reference/warnings.md) |
| Explanation | understand why the package works as it does, for example [the oracle](explanation/oracle.md) |

If you are new to the package, start with
[Your first waveform](tutorials/first-waveform.md), which also sets up a
project. To add the package to a project you already have, see [How to add
clash-circuit-context to a project](how-to/add-to-project.md).

## The examples are checked

Every Clash example in this book is compiled with the plugin when the book
is built, and every `>>>` line is run. An example that stops compiling, or
whose output changes, stops the build, so the examples always match the
package. See [How to build this book](contributing/build-the-book.md).

Many examples print the scopes and signals of a waveform with
`printWaveform n design`. **This function belongs to the book, not to the
package.** It simulates `n` cycles of the design and prints the hierarchy of
the waveform as an indented tree. In your own project, write the waveform
with `writeWaveform` and open it in a viewer.
