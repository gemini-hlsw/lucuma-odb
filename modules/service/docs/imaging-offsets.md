# Imaging Offsets

## Overview

An imaging observation takes its exposures at a series of telescope positions: on the object, and sometimes on blank sky. Where those positions are, and in which order they are visited, is described by a **pattern**. The **expansion** turns a pattern, plus the exposures each filter needs, into the ordered list of stops of the science sequence.

The code lives in lucuma-core, package `lucuma.core.model.sequence.imaging`, so that clients can expand a pattern themselves.

## Vocabulary

Offset Generator, Offset Segment, All Segment, Offset Pattern, Offset Cycle and Round-Up are defined in `CONTEXT.md` under Imaging Offsets. One term is local to the code: a **stop** is consecutive exposures in one filter at one position.

## Structure

```mermaid
flowchart TD
  P["Offset Pattern"]
  S["Offset Segment<br/>object or sky<br/>count, or all<br/>guiding<br/>exposures per offset"]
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

This is `Expansion.expand`. The science sequence generators for GMOS, Flamingos 2, GNIRS and Scorpio imaging call it through `ImagingSequence.exposures`: `Variant.expansionInput` builds the `Expansion.Input` from the observing mode, and the stops are grouped into atoms and steps.

## Classes

### `PatternGenerator`

Where positions are.

- `NoOffsets`: the base position for an object segment, no positions for a sky segment.
- `Enumerated`: an explicit list. Each entry has its own guide state.
- `Computed`: a lucuma-core `OffsetGenerator` with a seed. With `fixedCount` it generates exactly that many positions; without, as many as the whole sequence draws from it.

Every generator wraps: when a list runs out it starts again from its first position.

### `Segment`

`generatorIdx` is an index into the pattern's generators. `purpose` is object or sky. `count` is how many positions to take; no count means "all", as many as the filter's exposures need. `guiding` overrides the default guide state, which is guided on the object and unguided on the sky. `exposuresPerOffset` overrides how many exposures are taken at each of the segment's positions.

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
- **`exposuresPerOffset`** is how many object exposures are taken at one position before moving on. A sky position gets one. A segment that sets its own `exposuresPerOffset` uses that instead, object or sky.
- **`roundUp`** finishes every cycle and every position, even past the required exposures. Without it the object exposures stop as soon as the filter has what it requires; the sky segments of the cycle in progress are still taken.
- **`FilterOrder.Grouped`** finishes one filter before the next. **`Interleaved`** changes filter after each cycle. A single-pass pattern, when interleaved, is split into groups that each visit every filter, with the sky before and after each group. The sky after is taken in mirrored order.
- **Computed positions are generated once per generator**, for the total number of draws, from the generator's seed. The same input always gives the same positions.
  - **In a repeating pattern each cycle takes the next positions of that one batch.** A spiral runs from the center outwards and a uniform generator fills its area row by row, so a single cycle covers only part of the area and only the whole sequence covers all of it. Random positions are shuffled and a fixed grid repeats, so those are spread the same way in every cycle.
  - **Every filter starts again at the first position**, in either filter order, so all the filters visit the same positions. The batch is sized for the filter that draws the most. A filter that requires fewer exposures uses only the first part of the batch, and its positions move when another filter's required exposures change.

### `Expansion.Stop`

A filter, a `TelescopeConfig` (offset, guide state, purpose), a number of exposures and an `atom`. Stops with the same `atom` must stay together in the sequence: they are one cycle, or one group of a single pass. When the sequence has no sky stop, `atom` is empty and every exposure stands alone.

## Examples

These are cases of the imaging offset specification, expanded by `Expansion.expand`. Unless stated, there is one exposure per offset and round-up is on.

How to read them:

- **Generators** are numbered from 0. Sizes and steps are in arcseconds.
- **Segments** are written as purpose, generator, count. `all` means the segment has no count.
- **Sequence** lists the exposures in order. `J:o3` is an object exposure in filter J at position 3 of the object plot. `J:s2` is a sky exposure at position 2 of the sky plot. `x3` means three exposures at that position.
- **Plots** are drawn as on the sky, with p growing to the left and q up, all at the same scale. The axes give the distance in arcseconds from the center named in the title. Each position is marked with the number of its first visit, object in blue and sky in orange. Arrows join the positions in visiting order.

### On-source grid

A 3x3 grid on the object, 20 exposures required.

| | |
|---|---|
| Generators | 0: fixed grid 3x3, step 20 |
| Segments | object, 0, 9 |
| Cycles | 3 |
| Exposures | 27 object, 0 sky |
```
J:o1 J:o2 J:o3 J:o4 J:o5 J:o6 J:o7 J:o8 J:o9
J:o1 J:o2 J:o3 J:o4 J:o5 J:o6 J:o7 J:o8 J:o9
J:o1 J:o2 J:o3 J:o4 J:o5 J:o6 J:o7 J:o8 J:o9
```

![Nine object positions of a 3x3 grid, in visiting order](imaging-offsets/grid.svg)

Round-up finishes the third cycle, so 27 exposures are taken for the 20 required. With no sky in the sequence, every exposure stands alone.

### Object then sky

Five positions on the object, then the same five on blank sky 300" away. 12 exposures required.

| | |
|---|---|
| Generators | 0: fixed grid 2x2 with center, step 20<br/>1: the same, centered on p = 300 |
| Segments | object, 0, 5<br/>sky, 1, 5 |
| Cycles | 3 |
| Exposures | 15 object, 15 sky |
```
cycle 1: J:o1 J:o2 J:o3 J:o4 J:o5 J:s1 J:s2 J:s3 J:s4 J:s5
cycle 2: J:o1 J:o2 J:o3 J:o4 J:o5 J:s1 J:s2 J:s3 J:s4 J:s5
cycle 3: J:o1 J:o2 J:o3 J:o4 J:o5 J:s1 J:s2 J:s3 J:s4 J:s5
```

![Five object positions and five sky positions, in visiting order](imaging-offsets/object-then-sky.svg)

With round-up off the object exposures stop at 12, and the sky of the third cycle is still taken: 12 object, 15 sky.
```
cycle 1: J:o1 J:o2 J:o3 J:o4 J:o5 J:s1 J:s2 J:s3 J:s4 J:s5
cycle 2: J:o1 J:o2 J:o3 J:o4 J:o5 J:s1 J:s2 J:s3 J:s4 J:s5
cycle 3: J:o1 J:o2 J:s1 J:s2 J:s3 J:s4 J:s5
```

### Alternating object and sky

The same generators, taking one position at a time. 6 exposures required.

| | |
|---|---|
| Generators | as in "Object then sky" |
| Segments | object, 0, 1<br/>sky, 1, 1 |
| Cycles | 6 |
| Exposures | 6 object, 6 sky |
```
cycle 1: J:o1 J:s1
cycle 2: J:o2 J:s2
cycle 3: J:o3 J:s3
cycle 4: J:o4 J:s4
cycle 5: J:o5 J:s5
cycle 6: J:o1 J:s1
```

![Object and sky positions joined by the moves between them](imaging-offsets/alternating.svg)

Solid arrows are the moves from an object position to its sky position. Dashed arrows are the moves back to the next object position.

Each cycle carries on from where the last one stopped. The grid has five positions, so the sixth cycle wraps to the first.

### Sky bracket

Sky before and after all the object exposures. This is the shape that the old sky count produced. 12 exposures required.

| | |
|---|---|
| Generators | 0: spiral, size 30<br/>1: spiral, size 30, centered on p = 300<br/>2: a copy of 1, with the same seed |
| Segments | sky, 1, 2<br/>object, 0, all<br/>sky, 2, 2 |
| Cycles | 1 |
| Exposures | 12 object, 4 sky |
```
r:s1 r:s2 r:o1 r:o2 r:o3 r:o4 r:o5 r:o6 r:o7 r:o8 r:o9 r:o10 r:o11 r:o12 r:s1 r:s2
```

![Twelve object positions of a spiral and two sky positions, in visiting order](imaging-offsets/sky-bracket.svg)

The segment with no count makes this a single pass. The second sky generator is a copy of the first with the same seed, so the sky after repeats the positions of the sky before. This holds when both sky segments have the same count, since a spiral or random generator lays out its positions for the number requested, and when the filters are grouped. Interleaved takes the sky after in mirrored order.

### Random offsets with a sky bracket

One sky generator for both sky segments. 8 exposures required.

| | |
|---|---|
| Generators | 0: random, size 30<br/>1: fixed grid 2x2 with center, step 20, centered on p = 300 |
| Segments | sky, 1, 3<br/>object, 0, all<br/>sky, 1, 3 |
| Cycles | 1 |
| Exposures | 8 object, 6 sky |
```
J:s1 J:s2 J:s3 J:o1 J:o2 J:o3 J:o4 J:o5 J:o6 J:o7 J:o8 J:s4 J:s5 J:s1
```

![Eight random object positions and five sky positions, in visiting order](imaging-offsets/random-sky-bracket.svg)

Both sky segments draw from generator 1, so the sky after carries on at positions 4 and 5 and wraps to 1. Compare with the sky bracket above, where a second generator repeats the positions.

### Random with a fixed count

A random generator that makes four positions once and reuses them. 12 exposures required.

| | |
|---|---|
| Generators | 0: random, size 30, fixed count 4 |
| Segments | object, 0, 4 |
| Cycles | 3 |
| Exposures | 12 object, 0 sky |
```
J:o1 J:o2 J:o3 J:o4
J:o1 J:o2 J:o3 J:o4
J:o1 J:o2 J:o3 J:o4
```

![Four random object positions, in visiting order](imaging-offsets/random-fixed-count.svg)

Without the fixed count the generator would make 12 different positions, one for each draw.

### Two filters

"Object then sky" with J requiring 12 exposures and K requiring 7. J needs three cycles and K two: 25 object and 25 sky exposures in all. Each filter starts again at the first position, so both visit the same ones.

![Five object and five sky positions, in visiting order](imaging-offsets/object-then-sky.svg)

Every cycle visits the positions above. The two variants differ in which filter each cycle uses:

![The filter of each cycle, grouped and interleaved](imaging-offsets/two-filters.svg)

Grouped finishes J before K:
```
cycle 1: J:o1 J:o2 J:o3 J:o4 J:o5 J:s1 J:s2 J:s3 J:s4 J:s5
cycle 2: J:o1 J:o2 J:o3 J:o4 J:o5 J:s1 J:s2 J:s3 J:s4 J:s5
cycle 3: J:o1 J:o2 J:o3 J:o4 J:o5 J:s1 J:s2 J:s3 J:s4 J:s5
cycle 4: K:o1 K:o2 K:o3 K:o4 K:o5 K:s1 K:s2 K:s3 K:s4 K:s5
cycle 5: K:o1 K:o2 K:o3 K:o4 K:o5 K:s1 K:s2 K:s3 K:s4 K:s5
```

Interleaved changes filter after each cycle, until a filter has no cycle left:
```
cycle 1: J:o1 J:o2 J:o3 J:o4 J:o5 J:s1 J:s2 J:s3 J:s4 J:s5
cycle 2: K:o1 K:o2 K:o3 K:o4 K:o5 K:s1 K:s2 K:s3 K:s4 K:s5
cycle 3: J:o1 J:o2 J:o3 J:o4 J:o5 J:s1 J:s2 J:s3 J:s4 J:s5
cycle 4: K:o1 K:o2 K:o3 K:o4 K:o5 K:s1 K:s2 K:s3 K:s4 K:s5
cycle 5: J:o1 J:o2 J:o3 J:o4 J:o5 J:s1 J:s2 J:s3 J:s4 J:s5
```

### Exposures per offset

Three exposures at each position of a five-position grid.

| | |
|---|---|
| Generators | 0: fixed grid 2x2 with center, step 20 |
| Segments | object, 0, 5 |
| Exposures per offset | 3 |

![Five object positions, in visiting order](imaging-offsets/exposures-per-offset.svg)

With 12 exposures required and round-up on, the cycle is finished: 15 exposures.
```
J:o1x3 J:o2x3 J:o3x3 J:o4x3 J:o5x3
```

With 7 exposures required and round-up off, the last position gets what is left: 7 exposures.
```
J:o1x3 J:o2x3 J:o3
```

## Tests

`ExpansionSuite` covers the cases of the imaging offset specification, the rules above, and the validation in `Pattern.from`.
