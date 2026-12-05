# lucuma-odb Contributor Guide (CLAUDE)

This file covers the ODB subsystem. The ITC subsystem has its own guide at `itc/CLAUDE.md`.

## Repository Layout

| sbt project id | Path | Role |
|---|---|---|
| `schema` | `modules/schema` | Cross (JVM+JS) — GraphQL schema, JSON codecs, domain types |
| `otel` | `modules/otel` | OpenTelemetry wiring |
| `binding` | `modules/binding` | Grackle input binding helpers (JVM) |
| `sequence` | `modules/sequence` | Sequence model — observing mode logic, step generation |
| `smartgcal` | `modules/smartgcal` | SmartGCal calibration lookup |
| `phase0` | `modules/phase0` | Phase 0 / proposal types |
| `service` | `modules/service` | Main ODB service: DB, Grackle mappings, GraphQL resolvers |
| `obscalc` | `modules/obscalc` | Observation calculator service (depends on service) |
| `calibrations` | `modules/calibrations` | Calibrations service (depends on service) |
| `pdfSummary` | `modules/pdf-summary` | Proposal-summary PDF dyno (depends on service); see `pdf-summary-flow.md` |

The `sso_*` projects are a separate auth subsystem in this repo; treat them as an independent concern.

## Common Commands

Run from repository root.

### Compile

```bash
sbt service/compile
sbt schemaJVM/compile
sbt sequence/compile
sbt service/Test/compile
```

### Test

```bash
sbt "service/testOnly lucuma.odb.graphql.mutation.createObservation_GnirsLongSlit"
```

Never run the full `service/test` suite locally: it is far too heavy (hundreds of
Testcontainers-backed suites) and CI runs it on every PR. Run only the suites you
touched plus the one or two that exercise the same path, one `testOnly` per sbt
invocation. Running several long suites in one command tends to exceed the shell timeout.

### Run service (hot-reload, port 8082)

```bash
sbt service/reStart
# or start all four services together:
sbt allStart
sbt allStop
```

`reStart / envVars` sets `PORT=8082`; the ODB endpoint is `http://localhost:8082/odb`.

### Static checks

```bash
sbt scalafixAll headerCreate
```

## Dependency Versions

A single `lucumaCoreVersion` variable covers **all** `edu.gemini` artifacts:
`lucuma-core`, `lucuma-core-testkit`, `lucuma-catalog`, `lucuma-catalog-testkit`,
`lucuma-horizons`, `lucuma-ags`. Do **not** introduce a separate version variable for these.

When testing against an unreleased lucuma-core change:
1. In the sibling `../lucuma-core` repo, run `sbt publishLocal` — this produces a SNAPSHOT like `0.198.0-1-<hash>-SNAPSHOT`.
2. Update `lucumaCoreVersion` in `build.sbt` to that SNAPSHOT string.

## DB Migrations (Flyway)

Migration files live in `modules/service/src/main/resources/db/migration/` and follow the naming convention `V{number}__{description}.sql`.

When adding a new observing mode, the migration must:

1. Create any lookup tables the mode needs (enums, etc.).
2. Create the main mode table `t_{mode}` with:
   - `c_observation_id` as `NOT NULL PRIMARY KEY`
   - `c_observing_mode_type e_observing_mode_type NOT NULL DEFAULT '{mode_tag}'`
   - a `CHECK` constraint asserting the type equals the literal tag
   - a `FOREIGN KEY (c_observation_id, c_observing_mode_type) REFERENCES t_observation(...) ON DELETE CASCADE DEFERRABLE INITIALLY DEFERRED`
3. Create a view `v_{mode}` that selects from the table and adds computed `_default` columns.
4. Create the `observing_mode_edit_trigger` on the mode table (`AFTER INSERT OR UPDATE OR DELETE ... EXECUTE FUNCTION ch_observation_edit_for_observing_mode()`), so an edit of the mode notifies `observationEdit` subscribers.
5. Call `SELECT register_observing_mode('{mode_tag}', 't_{mode}');`.
6. Update the `check_etm_consistent` PL/pgSQL function to handle the new mode tag.
7. If the new mode needs a `c_configuration_request` column (for configuration grouping), `ALTER TABLE t_configuration_request ADD COLUMN ...`, then `DROP VIEW v_configuration_request` and recreate it adding a new `CASE WHEN` column for the mode. **Then rebuild the `t_configuration_request_unique` index to include the new columns** — see the invariant below; forgetting this makes every request for the new mode fail with a 500.

**PostgreSQL domain types to use for offsets:** `d_angle_µas` (not `d_offset_component`, which doesn't exist).

### Cross-table invariants belong in a trigger, never in a `CHECK`

A `CHECK` may only look at the row it is checking. One that calls a function
reading another table is unenforceable from the other side and, worse, silently
breaks dump/restore: `CHECK` constraints are created in a dump's **pre-data**
section, while `pg_dump` writes table data in **alphabetical order by table
name**. A table sorting before `t_observation` is `COPY`ed while `t_observation`
is still empty, so every row fails the check and — because a `COPY` is a single
statement — **the whole table is rolled back**. `psql` prints the error and
carries on, so the table just arrives empty.

That is how `populate-db-from-heroku.sh dev` produced `t_flamingos_2_long_slit`
with 0 rows against 576 in Heroku, while all 576 `flamingos_2_long_slit`
discriminator rows in `t_observation` were present. The culprit was
`CHECK (c_telluric_science_mode IS NULL OR is_telluric_calibration(c_observation_id))`
from `V1293`, where `is_telluric_calibration` reads `t_observation`. Only dev was
affected: production predated the column and staging had no row setting it, so
the check was vacuously true there. `t_telluric_resolution` carried the same
constraint and was spared purely because `t_t` sorts after `t_o`.

Express such an invariant as a `CONSTRAINT TRIGGER ... DEFERRABLE INITIALLY
DEFERRED` instead — the way `register_observing_mode` does for
`check_observing_mode_consistency`, and `V1308__telluric_check_constraint_triggers.sql`
does for both telluric checks. Triggers are restored **post-data**, so they never
fire during a data load, and deferring to commit means the check itself is
insensitive to statement ordering within a transaction (subject to other constraints such as FKs).

`populate-db-from-heroku.sh` no longer discards `psql` output, and it now tallies
what every `COPY` block and `setval` in the dump carries and compares that with
the restored database, so a silent partial restore of this kind gets reported
whatever table it hits. The comparison runs before the program-reference fixup,
which mutates data through triggers and would otherwise show up as drift.

## Adding a New Observing Mode — Checklist

When adding an instrument mode (e.g., `gnirs_long_slit`), changes are needed in these locations:

### `modules/schema`
- `OdbSchema.graphql` — Add output type `FooLongSlit`, input types `FooLongSlitInput`, `FooLongSlitAcquisitionInput`, etc. Add the mode to `ObservingModeType` enum, `ObservingModeInput`, and `ObservingMode` union/type. **See GraphQL Schema Pitfalls below.**
- `src/main/scala/lucuma/odb/json/configurationrequest.scala` — Add a decoder and encoder case for the new `Configuration.ObservingMode` variant.

### `modules/binding`
- Add `Foo*Binding.scala` files for each new enum that needs a Grackle input binding.

### `modules/sequence`
- `ObservingMode.scala` — Add the new mode to the `ObservingMode` sealed trait and its companion.
- `gnirs/` (or `foo/`) — Sequence generation logic for the new mode.

### `modules/service`

**DB:**
- `src/main/resources/db/migration/V{N}__foo_long_slit.sql` — See DB Migrations section above.

**GraphQL input:**
- `graphql/input/FooLongSlitInput.scala` — `Create` and `Edit` case classes. `Edit` must implement `def toCreate: Result[Create]`.

**Service:**
- `service/FooLongSlitService.scala` — CRUD logic using Skunk. The INSERT codec contramap must emit values for **every** column in the table, including `c_initial_*` columns (each initial value is a separate column that must be duplicated in the contramap output).
- `service/ObservingModeServices.scala` — Add the new mode to the mode dispatcher.
- `service/Services.scala` — Wire the new service into the DI trait + implementation.
- `service/ConfigurationService.scala` — Add a `case` in `selectMany` for the new `ObservingModeType` / `Configuration.ObservingMode` variant.
- `service/CalibrationConfigSubset.scala` — All call sites for `ObservingModeInput.Create(...)` must be updated when a new field is added to the constructor (add `none` for the new parameter). These call sites are **positional** (a single `.some` padded with `none`s): the compiler catches the arity change, but not a `none` inserted on the wrong side of the `.some` — check where each `Some` sits relative to the new field's position before padding.

**Grackle mappings:**
- `graphql/mapping/FooLongSlitMapping.scala` — `ObjectMapping` for the output type + `SqlField` / `CursorField` bindings.
- `graphql/mapping/ObservingModeMapping.scala` — Add the new mode type to the mapping.
- `graphql/BaseMapping.scala` — Register the new mapping.
- `graphql/OdbMapping.scala` — Add the new mapping to the type map.
- `graphql/table/FooLongSlitView.scala` — Table/view column definitions.

**Tests:**
- `src/test/scala/lucuma/odb/graphql/mutation/createObservation_FooLongSlit.scala`
- `src/test/scala/lucuma/odb/graphql/DatabaseOperations.scala` — Add `createFooLongSlitObservationAs` helper; implement any `???` stubs in `observingModeObject` / `observingModeWithSpatialOffsets` for the new mode.

**StartupDiagnostics:**
- `StartupDiagnostics.scala` — Add a diagnostic check for the new mode table if applicable.

**Additional mapping registrations (easy to miss):**
- `graphql/mapping/ExposureTimeModeMapping.scala` — Add `etmMappings(FooLongSlitType, ExposureTimeModeView)` for the science type, and `etmMappings(FooLongSlitAcquisitionType, ExposureTimeModeView)` if the mode has an acquisition ETM row. GNIRS has both. IGRINS-2 (no acquisition) has only the science entry.
- `graphql/mapping/TimeSpanMapping.scala` — Add `timeSpanMappingAtPath(FooLongSlitAcquisitionType / "exposureTime", ...)` for any inline acquisition `TimeSpan` field. Also extend the trait with the mode's view trait.
- `graphql/mapping/WavelengthMapping.scala` — Add `wavelengthMappingAtPath(...)` for every `Wavelength` output field (both non-null and nullable). Extend the trait with the mode's view trait. For **nullable** `Wavelength` fields (e.g. `explicitGratingWavelength`): use the **nullable column** (`wavelength_pm.opt`) as the key (so null DB value → null GraphQL object) and a **non-nullable alias** of the same column (`wavelength_pm`) as the value column.
- `graphql/mapping/LeafMappings.scala` — Add `LeafMapping[FooEnum](FooEnumType)` for every new enum exposed in the schema. Also add the corresponding `lazy val FooEnumType = schema.ref("FooEnum")` in `graphql/BaseMapping.scala`.
- `graphql/mapping/ObservingModeMapping.scala` and `graphql/OdbMapping.scala` — Register the new mode's `ObjectMapping` instances. **If the mode's mapping trait exposes an aggregate `Foo...Mappings: List[TypeMapping]` (the imaging modes do), register only that list** (in the `List(...).flatten` block) — registering an individual mapping that is *also* in the list produces a runtime `grackle.ValidationException` ("Ambiguous type mappings", both source positions pointing at the same line) and every request 500s. The singular registrations in the flat list (e.g. `GnirsSpectroscopyMapping`) are for traits that have no aggregate list.
- `service/GeneratorParamsService.scala` — Add a `case foo: foo.longslit.Config =>` branch to `toObsGeneratorParams` that constructs the appropriate `InstrumentMode` and `ItcInput`.

## GraphQL Schema Pitfalls (Grackle)

**The schema is compiled in, not read at runtime.** `SchemaStitcher.load` (`OdbMapping.scala`) is an **inline macro**: `SchemaStitcherMacros.fromResources` reads `OdbSchema.graphql` at *compile time* and bakes the parsed schema into `OdbMapping`'s bytecode. Editing `OdbSchema.graphql` alone therefore changes nothing at runtime — the service module must recompile. Zinc hashes file content rather than timestamps, so `touch OdbMapping.scala` does **not** force it either. Deleting the compiler's products for that one file is the cheapest fix — zinc recompiles a source whose class files are missing:

```bash
rm -f modules/service/target/scala-3.9.0/classes/lucuma/odb/graphql/OdbMapping*.class
```

Otherwise make a real edit to `OdbMapping.scala`, or `sbt service/clean` and pay for a full module rebuild. To check whether you are affected, compare timestamps: if `OdbMapping.class` is older than `OdbSchema.graphql`, the running schema is stale.

The failure mode is silent and confusing: the server keeps serving the *old* schema, so a newly optional input field is still reported `NON_NULL` by introspection and mutations are rejected against the previous shape, while the `.graphql` on disk (and on the classpath — `getResource` will point at the updated file) plainly shows the change. Schema-only edits are the dangerous case; edits accompanied by Scala changes usually recompile `OdbMapping` as a side effect and appear to work.

To confirm what the server actually has, introspect it rather than reading the file:

```graphql
query { __type(name: "OpportunityInput") { inputFields { name type { kind name ofType { kind name } } } } }
```

**GraphQL cannot express "optional but not nullable".** An input field is either `T!` (required) or `T` (optional *and* nullable). When a field may be omitted but must never be null — typically because absence means "leave it alone" and the value is constitutive, so there is no state for null to denote — declare it `T` in the schema and enforce it in the binding with `Matcher.NonNullable`, which rejects `NullValue` and maps `AbsentValue` to `None`. `OpportunityInput.region` works this way (contrast its `resolution`, which is genuinely `Nullable` because "unresolved" is a real state). When one input type serves both Create and Edit, the create binding must then enforce presence itself, since the schema no longer does.

Grackle validates all type references at startup during schema introspection. A type referenced in the schema but not defined causes a `scala.MatchError` with the type name. The service will start but schema fetch will fail.

**How to debug MatchErrors:**

1. The error prints the unknown type name, e.g. `scala.MatchError: StepGuideState`.
2. Search the schema for where it's referenced: `grep -n "StepGuideState" OdbSchema.graphql`.
3. Search for the actual existing type: `grep -n "GuideState\|StepGuide" OdbSchema.graphql`.
4. Fix the wrong name in the GNIRS/new mode section.

**Known type name mistakes made during GNIRS implementation (do not repeat):**

| Wrong name used | Correct name |
|---|---|
| `ExposureTimeModeTimeAndCountInput` | `TimeAndCountExposureTimeModeInput` |
| `ComponentInput` | `OffsetComponentInput` |
| `StepGuideState` | `GuideState` |

**General rule:** Input types follow `{Concept}Input` naming but not always; always verify against existing definitions before writing new schema references.

**`ObjectFieldsBinding.rmap { case List(...) }` is positional.** Field names in the pattern are just labels; Grackle matches by position in the list against the schema's field declaration order. If a new input field is added to a union input (like `ObservingModeInput`) and placed in a different position than the existing binding, the `case List(...)` will silently fail to match (runtime "unhandled case" error). Always make the `case List(...)` order match the schema field order exactly. Note this means the pattern is verified against the **schema**, not against the corresponding case class — the two orders can legally differ because the binding repacks the tuple explicitly, but keeping schema, binding, and case class in the same order avoids the trap entirely.

In an `rmap` body or an `Edit.toCreate` validator, combine independent `Result`s with `parMapN`/`parTupled`. Use `parFlatMapN` when a check needs the values of more than one field. Do not use `mapN`, `tupled`, `flatMap`, or `for` for this, because they stop at the first error.

A check inside `parFlatMapN` runs only when all fields are valid. Thus, put a check that uses only one field on the `Result` of that field, before the `par` combinator (see `ExposureTimeModeInput.TimeAndCount`):

```scala
val rTimeʹ = rTime.flatMap(t => if t.toNonNegMicroseconds.value > 0 then t.success else Result.failure("..."))
(rTimeʹ, rCount, rAt).parMapN(TimeAndCountMode.apply)
```

In an input binding, use `Result.failure("...")` for a validation error. `Matcher.validate(Binding)` changes each problem into an `InvalidArgument` problem, so `Matcher.validationFailure` is not necessary there.

Validation that runs outside of `validate(Binding)` gets no tag. An example is `Edit.toCreate` on the `ObservingModeServices.createViaUpdate` path. Call `.asValidation` (from `Matcher`) on that `Result` at the boundary where it leaves the input layer. `createViaUpdate` already does this.

**Runtime `ValidationException` vs `MatchError`:** a duplicate/ambiguous mapping registration (see the mapping-registration note in the checklist above) also surfaces only at runtime, as a 500 on every request. The real complaint is a `🛑 Ambiguous type mappings` block buried in the server log among many long-standing (tolerated) `Field mapping is unused` notices — look for the block whose two source positions are the same line.

## JSON Codecs (`modules/schema/src/main/scala/lucuma/odb/json/`)

Each domain type gets its own file (e.g., `offset.scala`, `wavelength.scala`) with three layers:

| Layer | Purpose | Encoder output |
|---|---|---|
| `DecoderFoo` trait | Shared decoder only | — |
| `QueryCodec` trait | Decoder + rich encoder | All unit representations (µas, mas, arcsec, …) |
| `TransportCodec` trait | Decoder + compact encoder | Microarcseconds only |

`object query extends QueryCodec` and `object transport extends TransportCodec` are the import targets.

**When to use which:**
- `query` — GraphQL API responses (users can request any unit).
- `transport` — DB JSON blobs, inter-service payloads (compact, lossless integer µas).

**Existing codecs and their locations:**

| Type | File | Notes |
|---|---|---|
| `Offset.Component[A]`, `Offset` | `offset.scala` | `offset.µas` is `SplitMono[Offset.Component[A], Long]` |
| `TelescopeConfig` | `stepconfig.scala` | `Encoder[TelescopeConfig]` requires `Encoder[Offset]` as context param |
| `TelescopeConfigAlongSlit` | `telescopeconfigalongslit.scala` | Same query/transport split as offset |
| `Wavelength` | `wavelength.scala` | |

**Import example in a Grackle mapping (GraphQL output):**
```scala
import lucuma.odb.json.offset.query.given
```

**Import example in DB storage (`TelescopeConfigsFormat`):**
```scala
import lucuma.odb.json.offset.transport.given
import lucuma.odb.json.stepconfig.given
import lucuma.odb.json.telescopeConfigAlongSlit.transport.given
```

## Slit Telescope Configs DB Storage

`SlitTelescopeConfigs` is stored in two columns: a discriminant tag (`c_slit_offset_mode`) and a JSON blob (`c_spatial_offsets`).

- `TelescopeConfigsFormat` / `object telescopeConfigs` in `modules/schema/src/main/scala/lucuma/odb/format/TelescopeConfigsFormat.scala` handles the round-trip.
- The JSON blob uses the **transport** codec (integer microarcseconds, no extra unit fields).
- `AlongSlitFormat` — `String ↔ NonEmptyList[TelescopeConfigAlongSlit]`
- `ToSkyFormat` — `String ↔ NonEmptyList[TelescopeConfigSpec]` (also used for the plain IFU/MOS pattern lists)
- `SlitTelescopeConfigsFormat` — `(SlitOffsetMode, String) ↔ SlitTelescopeConfigs` (dispatches based on mode tag)

Pattern entries are *specs*: `TelescopeConfigSpec` / `TelescopeConfigAlongSlit` carry an optional `explicitPurpose`, which the transport encoders omit when unset (so patterns stored before purposes existed are unchanged). Never store resolved `TelescopeConfig`s here: the purpose of a position the user left unspecified is derived from the mode's geometry each time the sequence is generated (`OffsetPurposeDefaults`), and storing it would freeze it as explicit.

## Mode Table Conventions

All mode tables (`t_gmos_north_long_slit`, `t_flamingos_2_long_slit`, `t_igrins_2_long_slit`, `t_gnirs_long_slit`, …) share these conventions:

- **`c_program_id NOT NULL`** — denormalized from `t_observation`. Always populated on INSERT via `SELECT c_program_id FROM t_observation WHERE c_observation_id = $id`. Never passed as input.
- **`c_initial_*` columns** — snapshot of values at creation time; never updated. Used for revert-to-initial semantics.
- **View computed columns** — suffixed `_default` for pure computed defaults (no COALESCE with explicit); suffixed `_effective` for `COALESCE(explicit, default)`.

**View column type pitfall:** `CREATE OR REPLACE VIEW` cannot change a column's PostgreSQL type. If you need to change a computed column's type (e.g., from `character varying` via COALESCE-with-domain to `text` via bare CASE WHEN), you must `DROP VIEW` first. In migrations, always cast bare string literals to `::varchar` when replacing COALESCE expressions to keep the type stable.

## Grackle Mapping Patterns

- SQL view columns are mapped with `SqlField("fieldName", TableName.ColumnName, key = true/false)`.
- Computed/derived fields (from Scala logic) use `CursorField`.
- JSON-typed columns (wavelengths, angles stored as pm/µas) require an implicit `Encoder`/`Decoder` in scope. Import the right given instance, e.g.: `import lucuma.odb.json.wavelength.query.given`.
- Every type used in the schema (including input types) must either have a registered mapping or be a scalar/enum already known to Grackle.

### Column budget

Grackle compiles a whole GraphQL selection into a single SQL statement whose target list is capped
at 1664 entries by Postgres, and it hoists every column once per usage path and per object level
with no deduplication, so wide selections can hit the cap. Two rules keep mappings cheap:

- **Never `Join` a view to itself** to map a sub-object whose fields live on the same row (nullable
  variants discriminated by a `c_type`-style column). Use a plain `SqlObject("foo")` with the child
  mapping keyed on a synthetic `CASE WHEN ... THEN id END` view column — null key ⇒ null object.
  Each `Join` makes grackle emit a fresh aliased copy of the view per path.
- **Give nested singleton objects exactly one `key = true` column.** Every key column is re-selected
  at every object level of every path that reaches it; composite keys on wrapper objects (offsets,
  angles, wavelengths) multiply fast. Grackle validation requires at least one key, so one it is.
  Composite keys are only for list-element mappings, where they group rows.

## Skunk Codec Patterns

When writing a `Fragment` / `encoder` for an INSERT that maps to a table with `c_initial_*` columns, the contramap output must include **both** the regular value and the initial value as separate elements, even when they start identical:

```scala
// Wrong — will fail at compile time with arity mismatch
(oid, grating, prism, camera, fpu, wavelength, filter)

// Right — camera and fpu each appear twice (once for c_camera, once for c_initial_camera)
(oid, grating, prism, camera, camera, fpu, fpu, wavelength, wavelength, filter, filter)
```

## Configuration Requests & `ConfigurationService`

`Configuration.ObservingMode` (from `lucuma-core`) has a variant per mode. Request rows are decoded once, by `request_row` in `ConfigurationService.Statements`, over the shared `RequestColumns` list that both `SelectRequest` and `InsertRequest`'s `RETURNING` use. It matches on the observing mode type and then reads that mode's columns by name. Observations and requests read through GraphQL are decoded from the shared `ConfigurationSelection`. When adding a new mode or mode parameter:

- Add the column to `RequestColumns`, a slot to `request_row`'s codec and pattern, and a case to its mode match.
- Add the mode's sub-object to `ConfigurationSelection`.
- The JSON codec in `configurationrequest.scala` must encode and decode the new variant; the discriminant field is the mode-specific key (e.g., `"gnirsLongSlit"`).
- Add the new discriminant columns to `SelectRequest`'s `WHERE`, to its `contramap`, and to `InsertRequest`'s `VALUES` and `contramap`.
- **Rebuild the `t_configuration_request_unique` index to include them** (see below).

Since V1385 the key is a unique *index*, not a constraint. A key with one column per parameter would exceed Postgres's limit of 32 index columns. So the mode-specific parameters are packed into one value of the composite type `configuration_request_mode_key`, and btree compares its fields with NULLs equal, as `NULLS NOT DISTINCT` does. To add a mode parameter, drop the index first, because the index's column depends on the type. Then add the attribute with `ALTER TYPE configuration_request_mode_key ADD ATTRIBUTE ...`, and recreate the index with the new column at the same position in its `ROW(...)` expression.

### The uniqueness invariant — easy to miss, fails loudly

**`SelectRequest`'s matched columns must be exactly the columns of `t_configuration_request_unique`.** A discriminant belongs in both or in neither.

`canonicalizeRequest` inserts with `ON CONFLICT DO NOTHING` and, when that yields no row, falls back to `SelectRequest` to find the row it collided with. So:

- **Matched but not in the key** → two genuinely distinct requests collide on the narrower key, the fallback then looks for a row with the *new* configuration and finds the *old* one, and the caller gets `Result.internalError`: *"Failed to insert a configuration request … likely due to an incorrect unique index."* That message is a deliberate assertion; if you see it, the key is missing a column.
- **In the key but not matched** → the insert never conflicts where it should, so identical requests stop collapsing onto one row.

This was broken for every mode added after V1086 (GNIRS, the region columns, the visitor radius) and fixed in `V1297__config_request_unique_key.sql`. `configurationRequests_UniquenessKey` covers it; **add a case there for each new mode** — two requests differing only in the new discriminant must get distinct ids.

**Imaging filter arrays are part of the key** (GMOS North/South, Flamingos-2 and GNIRS imaging, since sc-9766). `Configuration.subsumes` lets an approved imaging request cover any subset of its filters, so adding a filter needs approval and dropping one does not. A filter array identifies a request only if each set has a single spelling, so `ConfigurationService` sorts the filters by tag and removes repeats before it inserts or matches them. V1385 stores the existing arrays in the same form (`ORDER BY ... COLLATE "C"`, to match Scala's byte-order string sort). A `CHECK (tags_are_canonical(...))` on each array rejects any other spelling, whoever writes it. Any new array discriminant must be normalized the same way and get the same CHECK.

Modes whose parameters are already covered by another column need nothing: `Flamingos2Mos` reuses `c_flamingos_2_longslit_disperser` and `Gmos{North,South}Mos` reuse the long slit grating columns, which is safe only because `c_observing_mode_type` is itself in the key. The one parameterless variant, `Igrins2LongSlit`, is discriminated by the mode type alone.

## ETM (ExposureTimeMode) Convention

"Acquisition config" means the non-ETM acquisition fields (filter, read mode, coadds, sky offset). "Acquisition ETM" is the exposure time + count row in `t_exposure_time_mode`. The two are independent: a mode can store acquisition config inline in its own table and still keep the acquisition ETM in `t_exposure_time_mode`.

| Mode | Acquisition config | Acquisition ETM | Science ETM |
|---|---|---|---|
| GMOS North/South LongSlit, Flamingos-2 LongSlit | (none inline; comes from observation/defaults) | `t_exposure_time_mode` (role=acquisition) | `t_exposure_time_mode` (role=science) |
| GNIRS Spectroscopy (long slit + IFU) | Inline columns in `t_gnirs_spectroscopy`: `c_acq_type`, `c_acq_coadds`, `c_acq_filter`, `c_acq_sky_offset_p`, `c_acq_sky_offset_q` (the two components together form a single `Option[Offset]` sky offset, enforced by a both-or-neither CHECK) | `t_exposure_time_mode` (role=acquisition) | `t_exposure_time_mode` (role=science) |
| GNIRS Imaging | Same five inline columns in `t_gnirs_imaging`. Unlike the other imaging modes its acquisition ETM is user-editable, so `GnirsImagingService.update` uses `ImagingStatements.deleteCurrentScienceFiltersAndEtms` (not `deleteCurrentFiltersAndEtms`) to keep the acquisition ETM alive across a filter edit. | `t_exposure_time_mode` (role=acquisition) | `t_exposure_time_mode` (role=science), one per filter |
| IGRINS-2 LongSlit | Inline SVC (Slit-Viewing Camera) columns in `t_igrins_2_long_slit`: `c_save_svc_images`, `c_svc_exposure`, `c_svc_telescope_configs`. No acquisition sequence when SVC images aren't saved. | — | `t_exposure_time_mode` (role=science) |
| GHOST IFU | — | — | Two rows (red + blue) in `t_exposure_time_mode` |

The `check_etm_consistent` trigger function must be updated for each new mode.

## Docker Test Image

Tests use Testcontainers (not docker-compose) to build a custom PostgreSQL image from `modules/service/src/Dockerfile`. The Dockerfile runs all Flyway migrations at image-build time. If a migration fails, the build fails with exit code 3 and Docker caches the failure.

**If tests fail with `ContainerFetchException` / exit code 3:**
1. Run `docker builder prune -f` to clear the stale build cache.
2. Then rerun; Testcontainers will rebuild the image fresh.

**Migration type stability:** `CREATE OR REPLACE VIEW` cannot change a column's PostgreSQL type — the Docker build will fail even if the dev server accepted the migration (because the dev server had an older view already in place). Always use `DROP VIEW; CREATE VIEW` when changing column types, and cast bare string literals to `::varchar` to match domain-derived column types.

## Code Conventions
Don't put comments directly on method or class parameters, those belong to the method or class documentation or scaladoc.
