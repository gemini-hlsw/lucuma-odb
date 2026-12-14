# Copying observations between programs

`copyObservations` copies observations to another program. A **clone** stays
in its program (`cloneObservation`); a **copy** goes to another one.

The logic is in `ObservationCopyService`. Targets go through
`TargetService.findOrCopyTargetInto` and attachments through
`AttachmentFileService.copyAttachmentInto`. The input fields are described in
the schema.

## Steps for each observation

```mermaid
flowchart TD
  A[Open a slot in the destination group] --> B[Insert the observation row]
  B --> C[Copy or reuse each science target]
  C --> D[Clone the observing mode and<br/>point it at the destination]
  D --> E[Copy or drop the MOS mask]
  E --> F[Clone the timing windows]
  F --> G[Copy the finder charts, if asked]
  G --> H[Copy the blind offset target]
  H --> I[Set workflow choice, guide star override,<br/>duration and science band]
  I --> J[Copy the stored sequences, if asked,<br/>with their steps on the destination's mask]
```

## Rules

**Access**

- Read access to the source program and edit access to the destination.
- A missing, deleted or unreadable id gives one error, so the answer never
  shows whether an id exists.

**Which observations**

- At most 100, all in one program, which cannot be the destination.
- Science observations: yes.
- Daytime Calibrations: staff only. They keep their role and sets.
- Every other calibration: refused.

**All or nothing**

- One failure copies nothing. Database changes roll back together.
- Stored files are outside the transaction. The service removes the ones it
  made, as a best effort.

**Placement**

- The copies form one block, in the source program's order. The order of
  `observationIds` does not matter.
- Default: the end of the top level. Or the end of `groupId`, or directly
  after `afterObservationId`. Only one of the two may be given.
- A system group cannot receive copies. After an observation in a system
  group, the block goes after that group.

**What a copy keeps**

- Settings, observing mode and timing windows, as a clone does.
- The user's workflow choice and the duration. Ready is kept only where the
  destination permits it: its proposal is accepted, or its program type has no
  proposal. Otherwise the copy shows its validation state.
- The science band, if the destination has time in that band. Otherwise the
  only band the destination has time in, as a new observation gets, or none.
- No execution history, and no state that comes from execution or review.

**Targets**

- A science target is reused when the destination has an identical present
  one (name, coordinates, catalog data, source profile). Otherwise it is new.
- A deleted target is not copied. A blind offset target is always new.
- A Guide Star Override on one of the observation's own targets points at the
  matching destination target.

**Attachments**

- A copy gets its own stored file and records the original's stored path as
  its origin. A later copy from the same original reuses it.
- A custom SED comes with its target. If its attachment no longer exists, the
  copied target has no SED.
- A custom SED or finder chart whose file name is taken gets a new name
  (`sed (2).dat`).
- Finder charts are copied only with `copyFinderCharts`. One whose stored file is
  missing is left out.
- MOS masks are copied only with `copyMosMasks`. Otherwise the copy has no
  mask selected, even if the destination has one of the same name.
- A mask is never renamed. A mask of the same name in the destination is
  used. If only the file name is taken, the copy fails.
- A Daytime Calibration takes a mask only from its own program, and is not
  valid without it. Its masks are copied with `copyMosMasks`. Without the
  flag, a Daytime Calibration that uses a mask is refused.

**Sequences**

- `sequence` works as it does for clone: `NONE` (default, the copy generates
  its own), `ALL_STEPS` (every step, as pending) or `PENDING_STEPS` (only
  steps that have not started). A copied sequence keeps its customized mark.
- Copied steps that use a MOS mask point at the destination's mask, never at
  the source program's. This holds for a Daytime Calibration too.
- If the source's stored steps use a mask and `copyMosMasks` is not set, the
  whole operation is refused.

## When changing this code

- **Mode tables keep their own program id.** Some mode clones take it from the
  source row, so the service sets it afterwards. It finds the table through
  `t_observing_mode_registry`.
- **A MOS mode cloned into another program has no mask**, because the database
  refuses a mask from another program. A clone in the same program keeps it.
- **Notifications come from database triggers**: `observationEdit` and
  `targetEdit` for the destination program, delivered at commit.
- **Steps store their mask by attachment id** on the GMOS North, GMOS South
  and Flamingos 2 step tables. The service copies the masks first and passes
  `cloneSequence` a map from each source mask to its copy.
