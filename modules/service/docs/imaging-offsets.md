# Imaging Offsets

## Overview

An imaging observation takes its exposures at a series of telescope positions: on the object, and sometimes on blank sky. Where those positions are, and in which order they are visited, is described by a **pattern**. The **expansion** turns a pattern, plus the exposures each filter needs, into the ordered list of stops of the science sequence.

The code lives in `lucuma.odb.sequence.imaging.pattern` (module `sequence`). It depends only on lucuma-core and cats, so it can move to lucuma-core if a client needs to expand a pattern itself.

## Vocabulary

Offset Generator, Offset Segment, All Segment, Offset Pattern, Offset Cycle and Round-Up are defined in `CONTEXT.md` under Imaging Offsets. One term is local to the code: a **stop** is consecutive exposures in one filter at one position.

## Structure

```mermaid
flowchart TD
  P["Offset Pattern"]
  S["Offset Segment<br/>object or sky<br/>count, or all<br/>guiding"]
  G["Offset Generator<br/>no offsets<br/>explicit list<br/>computed from a shape"]
  P -->|"one or more, in order"| S
  P -->|"one or more, by index"| G
  S -->|"draws from one"| G
```

Several segments may draw from the same generator, and each continues where the last one stopped. A generator knows nothing about object or sky: the segment decides.

The sky bracket of a random object pattern, as an example:

```mermaid
flowchart LR
  subgraph Segments
    direction TB
    S1["1. sky, 2 positions"] --> S2["2. object, all"] --> S3["3. sky, 2 positions"]
  end
  subgraph Generators
    direction TB
    G0["0: random"]
    G1["1: explicit list"]
  end
  S1 -.-> G1
  S2 -.-> G0
  S3 -.-> G1
```

The expansion combines the pattern with the settings of the observing mode:

```mermaid
flowchart TD
  P["Offset Pattern"] --> E["Expansion"]
  F["Filters, each with its required exposures"] --> E
  M["Filter order, exposures per offset, round-up"] --> E
  E --> C["Cycles<br/>one pass over the segments, repeated"]
  C --> T["Stops<br/>filter, position, guiding, object or sky, exposures"]
```

This is `Expansion.expand`. Nothing in the ODB calls the expansion yet. The sequence generators for GMOS, Flamingos 2 and GNIRS imaging will build an `Expansion.Input` from the observing mode and turn the stops into atoms and steps.

## Classes

### `PatternGenerator`

Where positions are.

- `NoOffsets`: the base position for an object segment, no positions for a sky segment.
- `Enumerated`: an explicit list. Each entry has its own guide state.
- `Computed`: a lucuma-core `OffsetGenerator` with a seed. With `fixedCount` it generates exactly that many positions; without, as many as the whole sequence draws from it.

Every generator wraps: when a list runs out it starts again from its first position.

### `Segment`

`generatorIdx` is an index into the pattern's generators. `purpose` is object or sky. `count` is how many positions to take; no count means "all", as many as the filter's exposures need. `guiding` overrides the default guide state, which is guided on the object and unguided on the sky.

### `Pattern`

Generators and segments, in one of two shapes:

- `Pattern.Repeating`: every segment takes a number of positions. The cycle repeats until each filter has its object exposures.
- `Pattern.SinglePass`: one object segment takes all the positions (`all`), with sky segments `before` and `after` it. It runs once.

Both give `generators` and the flat, ordered `segments`.

A pattern can only be built with `Pattern.from`, which takes the flat lists and picks the shape. It rejects a pattern when:

- it has no generator, no segment, or no object segment
- a segment names a generator that does not exist
- more than one segment takes all the positions, or a sky segment does
- a segment takes all the positions and another object segment exists
- a segment on an explicit list sets `guiding` (each entry of the list has its own)

`Pattern.Default` is object exposures at the base position.

### `Expansion`

`Expansion.Input[A]` is the pattern, the filters in visiting order with the object exposures each one requires, the `FilterOrder`, `exposuresPerOffset` and `roundUp`. `A` is the filter type and is only carried through to the stops.

`Expansion.expand` returns the stops in sequence order. It is a pure function: random positions come from the seed of their generator. The rules:

- **Only object exposures count** towards a filter's required exposures. Sky exposures are extra.
- **A pattern without an "all" segment repeats.** Its cycles run until the filter has its exposures. A generator continues from where the previous cycle left it.
- **A pattern with an "all" segment is a single pass.** That segment supplies every object position; the sky segments around it happen once.
- **`exposuresPerOffset`** is how many object exposures are taken at one position before moving on. A sky position always gets one.
- **`roundUp`** finishes every cycle and every position, even past the required exposures. Without it the object exposures stop as soon as the filter has what it requires; the sky segments of the cycle in progress are still taken.
- **`FilterOrder.Grouped`** finishes one filter before the next. **`Interleaved`** changes filter after each cycle. A single-pass pattern, when interleaved, is split into groups that each visit every filter, with the sky before and after each group.
- **Computed positions are generated once per generator**, for the total number of draws, from the generator's seed. The same input always gives the same positions.

### `Expansion.Stop`

A filter, a `TelescopeConfig` (offset, guide state, purpose), a number of exposures and an `atom`. Stops with the same `atom` must stay together in the sequence: they are one cycle, or one group of a single pass. When the sequence has no sky stop, `atom` is empty and every exposure stands alone.

## Tests

`ExpansionSuite` covers the cases of the imaging offset specification, the rules above, and the validation in `Pattern.from`.
