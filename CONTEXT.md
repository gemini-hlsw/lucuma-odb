# lucuma-odb

The project glossary. One repo-wide set of terms, grouped by the area they belong to.

## Language

### Archive Duplication Search

**Gemini Observatory Archive (GOA)**:
The external Gemini science archive at `archive.gemini.edu`, queried to warn a PI/TAC that a proposed observation may already have been taken. The ODB reaches it through the `GoaClient` from lucuma-core.
_Avoid_: "the archive" (ambiguous), Gemini Science Archive.

**Archive Duplication Search**:
The per-observation check that queries GOA around the observation's pointing for existing observations of the same field and instrument. Advisory only — it never blocks creation or submission.
_Avoid_: duplicate detection, dedup, conflict check.

**GOA Match**:
One record returned by an Archive Duplication Search — a single archived file, decoded as a `GoaSummaryRecord`. A match is file-level, not observation-level.
_Avoid_: hit, result, duplicate.

**Match Count**:
The number of GOA Matches for an observation, counted at file level to stay consistent with the PIT. This is the number persisted and shown to the TAC / carried to the proposal PDF.
_Avoid_: number of duplicates, observation count.

**Saturated**:
The state of a Match Count that hit GOA's hard 500-record-per-query cap. A saturated count is rendered as "500+"; the true count is unknown and deliberately not pursued.

**Duplication-Equivalence Group**:
An ODB-owned grouping of instruments treated as interchangeable for duplication purposes, so a proposed observation is searched against every archive instrument in its group. GMOS-N/GMOS-S map to the single `GMOS` archive umbrella; Alopeke/Zorro and F2/GNIRS are each searched as a pair. Distinct from lucuma-core's 1:1 `goaName`.
_Avoid_: instrument alias, overlapping instruments.

**Mode Class**:
The coarse imaging-vs-spectroscopy classification of an observing mode, where spectroscopy is the umbrella over longslit, MOS, and IFS and speckle (Alopeke/Zorro) classifies as imaging. Carried by `lucuma.core.enums.ScienceMode`, whose tags are the GOA query tokens (`imaging`, `spectroscopy`). The Archive Duplication Search restricts matches to the proposed observation's own Mode Class by sending that token alongside the instrument family; a generic visitor instrument has no Mode Class and sends no token.
_Avoid_: observing mode (the ODB's full mode is finer), instrument mode.

**Search Center**:
The single sky position an Archive Duplication Search is run around: the observation's explicit base if set, otherwise the asterism center at the reference time. A wholly non-sidereal asterism is searched by target name instead, via `GoaParams.NonSidereal`. An asterism mixing sidereal and non-sidereal targets has no usable Search Center — a cone around the composite center would miss the moving member's archive history — so without an explicit base the search declines and reports Not Applicable rather than a false all-clear.

**Search Radius**:
Half the observation's field of view, derived per observing mode from lucuma-core's science-area geometry.

**Archive Vocabulary**:
The terms GOA uses in its own records — instrument names, observation classes, QA states — drawn from the OCS era and open-ended. A superset of GPP's vocabulary: the archive holds data from instruments, classes and states GPP has no case for, and it does not normalize casing. Always preserved verbatim as the record of what the archive actually said.
_Avoid_: raw value, GOA enum (the archive's terms are not an enumeration we control).

**Vocabulary Projection**:
The best-effort reading of an Archive Vocabulary term in GPP's own vocabulary, exposed beside it as a typed field. Partial by design: it asserts a GPP term only where that term means the same thing the archive meant, and is absent otherwise — so `partnerCal` has no `ObserveClass` (GPP dropped the partner charge class) and a failing QA state has no `DatasetQaState` (the search asks GOA for non-failing records, so it is out of contract). Derived when read rather than stored, so a frozen snapshot benefits when a projection improves. The Archive Vocabulary term remains the system of record.
_Avoid_: parsing, normalization, conversion (all imply the projection is total).

**Submission Freeze**:
The rule that an observation's Archive Duplication Search snapshot is read-only from submission until acceptance, so the Match Count seen by the TAC and the PDF is exactly what the PI last saw. A proposal that is not accepted stays frozen. Acceptance lifts the freeze, so newly requested targets in an accepted program can be checked; before submission and after acceptance every refresh overwrites the snapshot.

**Completion Freeze**:
The rule that a completed observation's Archive Duplication Search snapshot is read-only, whatever the proposal status. Its own data is now in GOA, so a re-check could only find itself. Completion is either declared by the PI or reached by execution, as the materialized workflow state reports it. Unlike submission, a completion that lands while a search is in flight is not serialised against the snapshot write; the window is short and the search is advisory.

**Stale Snapshot**:
A stored Archive Duplication Search snapshot whose provenance no longer matches the observation: the GOA query URLs the search policy would build today differ from the ones recorded with the snapshot. Materialized as `t_obscalc.c_archive_stale` by the background obscalc calculation and exposed as `stale` in GraphQL. Never true for an observation that was never searched, that has nothing searchable now, or that is under the Submission Freeze or the Completion Freeze. Staleness looks only at the observation side; GOA gaining new files does not stale a snapshot.
_Avoid_: outdated, dirty, invalid (the snapshot remains valid evidence of what was asked).

### Focal Plane Units

**FPU (Focal Plane Unit)**:
Whatever sits at the instrument's focal plane and defines the aperture light passes through. Unqualified, the term is ambiguous — always say Builtin FPU or Custom Mask, because an observing mode carries exactly one of the two and they are different kinds of thing.

**Builtin FPU**:
A fixed aperture permanently available in the instrument, named by an enumerated value (`GmosNorthFpu.LongSlit_1_00`). Long slit and IFU modes carry one. A MOS mode never does. The GMOS `Pinhole` is one too, although it is a plate: the facility mask the instrument calls `focus_array_new`, staff-only.
_Avoid_: FPU (ambiguous), slit, aperture.

**Custom Mask**:
The FPU of a MOS observation: a physically machined plate carrying many slitlets, one per target. Modelled as a required Custom Slit Width plus an optional Mask Attachment. It occupies the slot a Builtin FPU would, and the two are mutually exclusive.
_Avoid_: MDF (that names the file, not the FPU), mask FPU, custom FPU.

**Custom Slit Width**:
The representative width of the slitlets cut into a Custom Mask, from `GmosCustomSlitWidth`. Always known — it is how the mode is chosen at Phase 0 — and so is required even when the mask itself has not been made. In 1:1 correspondence with the builtin long slit FPU widths, which is what lets a MOS observation be estimated as a long slit and take its spectrophotometric standard through the equivalent long slit. A Daytime Calibration Set may leave it out: it is then the allowed width nearest the mean width of its Mask Attachment's science slits.

**Mask Attachment**:
The uploaded file describing a Custom Mask's actual slitlet layout, an attachment of type `mos_mask`. Optional and absent by default: the mask is usually only designed during Phase 2, from pre-imaging. Its absence is the normal early state of a valid MOS observation, not an error. Carries a Mask Name and a Mask Instrument, and may only be used where the instrument matches it. A MOS observation and a Daytime Calibration Set each take one from their own program. It cannot be deleted while any stored step points at it, which in practice means once an observation using it has started executing or had its sequence entered by hand. A MOS observation's mode or a Daytime Calibration Set pointing at it never blocks the owner: they simply lose the mask.
_Avoid_: mask file, MDF, mask id.

**Mask Name**:
The observatory's identifier for the physical plate a Mask Attachment describes, such as `GN2025AQ001-01` — what is written on the plate, what the mask cutting queue calls it, and what eventually reaches the instrument. Names the *plate*, where the Mask Attachment names the *file* and the Custom Mask names the *FPU*. Always present on a Mask Attachment and unique within a program, but never entered: it is derived from the attachment and is read-only everywhere it appears. The ODB is not the system of record for its syntax, so no convention is enforced on it.
_Avoid_: MDF name, mask file name, mask id.

### Mask Designs

**Mask Definition**:
The design parsed out of a Mask Attachment's file at upload and recorded on the attachment: Mask Instrument, pixel scale, pointing, position angle, dispersion direction and the slit list. Names the *design*, where the Mask Attachment names the file, the Mask Name the plate and the Custom Mask the FPU. Derived data — the uploaded file remains the source of truth and the definition can always be rebuilt from it. A file that cannot be parsed, or that records no position angle, rejects the upload, so a definition exists exactly for masks accepted since parsing began.
_Avoid_: mask metadata, mask blob (names the storage, not the concept), ODF (names the file format). Also beware the unrelated `lucuma.core.model.MaskDefinition`, which is the "assigned or not yet assigned" state of a Custom Mask's Mask Attachment, not a design at all.

**Mask Design Angle**:
The position angle recorded in a Mask Definition: the one angle the mask's slitlets land on their targets at. A MOS observation must therefore carry a Fixed position angle constraint (any other mode is a configuration error) and, once a Mask Definition is attached, is expected to be fixed at exactly this angle (a dismissable warning otherwise). A Custom Mask without a Mask Definition imposes no angle, only the Fixed mode.
_Avoid_: mask PA, design PA, required angle.

**Mask Instrument**:
The instrument a Mask Attachment's plate was cut for — one of GMOS North, GMOS South or Flamingos-2, the three that do MOS at Gemini. Read from the mask file, so always part of the Mask Definition and never entered. The two GMOS arms are distinct answers, not one, because a plate is machined for one arm and cannot be mounted in the other. Always present on a Mask Attachment: a design that names anything else is refused on upload.
_Avoid_: mask site (the site does not distinguish GMOS from Flamingos-2), mask type.

**Alignment Box**:
An aperture in a Mask Definition cut for a bright star and used to position the mask on sky during acquisition, not to take a spectrum. Distinguished from science slits by its ACQUISITION placement priority — never by shape or slit type, which do not discriminate.
_Avoid_: acquisition star (names the star, not the aperture), alignment slit.

**Science Slit**:
Any aperture in a Mask Definition that is not an Alignment Box — the slits that place science objects. The population behind the science slit count and the Average Slit Width.

**Average Slit Width**:
The mean width of a Mask Definition's Science Slits. Alignment Boxes are excluded so their wide apertures do not skew it; a design with no Science Slits has no average.

**Dispersion Direction**:
The axis along which the instrument spreads a spectrum, in pre-image detector coordinates — horizontal for GMOS, vertical for Flamingos-2. It decides how a mask file's x and y columns are read: a slit's *width* is always its extent along the dispersion direction, its *length* the extent across it.

**Slit Offsets and Tilt**:
The signed quantities on a slit: displacement along the slit's length, displacement across its width (which drives a point source off the slit), and the tilt, bounded to ±45°. Held in the wrapping `Angle` type but always rendered in the signed representation, the way Declination is — −1.5″ reads as −1.5″, never as a full turn less. Reading them as plain magnitudes is a bug.
_Avoid_: unsigned or wrapped readings of these fields.

### Observing Modes

**MOS (Multi-Object Spectroscopy)**:
A spectroscopy observing mode that observes many targets at once through a Custom Mask. Classifies as spectroscopy for Mode Class purposes. Distinct from long slit only in its focal plane — it shares long slit's grating, filter, central wavelength and readout. On GMOS its spectrophotometric standard is taken as a long slit, but its twilight is a MOS Twilight through the mask itself.
_Avoid_: multislit and multiple slit (both name the *focal plane*, not the mode), MOS mode.

**MOS Twilight**:
A system-generated per-program GMOS calibration observation with the `Twilight` calibration role, taken at dusk through a MOS science observation's own Custom Mask, so the slitlets are flat-fielded through the plate that took the science. One per Mask Attachment, Custom Slit Width and spectroscopic setup (grating, filter, central wavelength, binning, read mode, gain, ROI), shared by every MOS observation with both; never shared with long slit science, which keeps its own long slit twilight. A MOS observation without a Mask Attachment gets none. Offsets and wavelength dithers stay at their defaults, steps are unguided, and the position angle is Fixed at the Mask Design Angle. Otherwise it lives like any other twilight: in the program's Calibrations group, at the best Science Band of its science, and removed when no science needs it unless ongoing or completed. GMOS only.
_Avoid_: mask twilight, MOS flat (the daytime flat is the MOS Mask Flat).

**Pre-Imaging**:
Imaging taken so a Custom Mask can be designed from it. A property of the *imaging* observation that produces the frames, never of the MOS observation that later consumes the mask.
_Avoid_: MOS imaging, mask imaging.

### ITC Results

**Filter Wavelength**:
The single representative wavelength each imaging filter carries. For an imaging ITC calculation it plays the part the science wavelength plays in spectroscopy: it locates the calculation in the spectrum. One per filter, fixed, never user-supplied.
_Avoid_: effective wavelength, filter central wavelength, the exposure time mode's "at" (a user-supplied wavelength that has no say in imaging).

**Selected Brightness**:
The one brightness of a target that an ITC calculation is normalized to, when the target has several: the one whose photometric band lies nearest the calculation's wavelength (the science wavelength for spectroscopy, the Filter Wavelength for imaging). For an emission-line target, the nearest line by the same rule. Chosen per ITC call, so a multi-filter imaging observation and its acquisition may each select a different one. Brightnesses in other bands have no effect on the result.
_Avoid_: normalization band, band (alone, ambiguous with Science Band).

**Peak Pixel Flux**:
The highest electron count in any single pixel of any CCD in an ITC calculation, used to judge how close an exposure comes to saturating the detector. One number per target per configuration, taken as the maximum across the CCDs the ITC reports. Absent whenever no CCD data reached the ODB.
_Avoid_: peak counts, peak e- count, ADU (a gain-scaled view of the same quantity), percent full well (a well-depth-scaled view).

### Tellurics

**Telluric**:
A calibration observation created automatically alongside a science spectroscopic observation, observing a standard star used to correct for atmospheric absorption in the science data. By default it follows its science observation's lifecycle state.
_Avoid_: telluric standard (names the target star, not the observation).

**Declined Telluric**:
A telluric a PI has explicitly declined, held inactive so it will not be observed even when its science observation is active. Reversible — reinstating the telluric resumes its science observation's lifecycle. Distinct from a Telluric Type of NoTelluric, which is declarative and prevents generation up front: the type governs whether tellurics exist, the decline governs whether an existing one is observed. The two are uncoupled — setting NoTelluric deletes tellurics (unless they have visits or execution), taking any decline state with them; restoring a real type never reinstates a declined telluric.
_Avoid_: disabled telluric, skipped telluric, deleted telluric, opted-out telluric.

**Telluric Exposure Time Mode Override**:
A science exposure time mode a user has set on a telluric by hand, replacing the one derived from its science observation (twice the science signal-to-noise). It holds per central wavelength, survives every resync from the science, and ignores later science changes until the user clears it, at which point the derived value returns at once. It goes away with the wavelength it was set on if the science stops observing there, and with the telluric itself when the unobserved set is rebuilt (see Spent Telluric); a retarget keeps it. Distinct from a Declined Telluric, which governs whether the telluric is observed, not how deeply.
_Avoid_: custom telluric S/N, pinned ETM, explicit telluric mode, manual telluric.

**Calibration Set**:
The night-time calibrations one interval of science is expected to consume: a telluric (unless the Telluric Type is `NoTelluric`) and, depending on the instrument, a GCAL Set (flats and arcs) as well. An estimating unit, not a scheduling one — sets do not line up with visits (a visit can hold more or less than a set), so the Calibration Count and the setup count disagree by design.
_Avoid_: calibration epoch (an epoch is a reference instant, as in coordinate epochs), visit (a scheduling unit), telluric interval, daytime calibration set (a row of a Daytime Calibration Mode, a different thing).

**Calibration Set Interval**:
How much science time one Calibration Set covers: 90 minutes when the science is shorter than the Long Wavelength Cutoff, 60 minutes at or beyond it. GNIRS is judged by the longest central wavelength in its configuration; Flamingos-2 and IGRINS-2 cannot reach the cutoff and always take the 90-minute interval. It also bounds a single science cycle, which must be shorter than it; there each GNIRS central wavelength is judged by its own interval. Distinct from the Multi-Telluric Threshold, which happens to share the 90-minute value.
_Avoid_: calibration frequency (the inverse), epoch interval, telluric interval, visit length.

**Long Wavelength Cutoff**:
The wavelength, 2.6 µm, from which infrared calibrations are assumed to decay faster and so are repeated every hour instead of every 90 minutes. Strict: 2.6 µm itself takes the shorter interval. Agreed jointly by the Flamingos-2 and GNIRS teams.
_Avoid_: thermal cutoff (the GNIRS red/blue camera boundary is 2.7 µm and unrelated), K-band limit.

**Multi-Telluric Threshold**:
The visit length (90 minutes today) above which a science observation is given two tellurics, one before and one after the science, instead of one after. The visit length is the observation's planned duration when one is set, otherwise its science time. A scheduling rule applied by the calibrations service when tellurics are materialised; it shares its value with the short-wavelength Calibration Set Interval by coincidence, and the two are separate constants so they may diverge. The requirement is met by the unobserved tellurics plus the Spent Tellurics of the visit in progress (see Spent Telluric).
_Avoid_: telluric threshold, 1.5 h rule, set interval (the estimating constant).

**Spent Telluric**:
A telluric that has a visit. It stays in its group and keeps filling its slot (before or after the science) for the visit in progress; a visit ends when its After telluric completes, so only then do spent tellurics stop counting and the next visit's set is materialised. What a visit still needs is met by the unobserved tellurics, which are replaced as a set whenever the required slots change (even mid-night, so a duration edit can remove an unobserved telluric already queued for the visit), so an observation can accumulate more tellurics than one visit needs. This keeps applying while the science observation is ongoing: between visits the unobserved tellurics still follow the planned duration, but the configuration of existing tellurics is left alone. A spent telluric never has its configuration synced from the science again, so its observing mode, telluric type included, stays as it was observed. A kept telluric whose recorded duration no longer matches searches for its star again, since the star search depends on the duration.
_Avoid_: executed telluric (execution state is broader than having a visit), used telluric.

**Calibration Count**:
The number of tellurics an observation still needs over its remaining science time, carried in its time estimate as the Existing Calibrations plus the Expected Calibrations rather than stored on its own. The prediction behind it is one telluric per Calibration Set, one set per Calibration Set Interval rounded up. It counts tellurics only: the GCAL Sets some instruments repeat with each Calibration Set are neither counted nor charged yet. Zero for calibration observations themselves, for modes that take no telluric, and when the Telluric Type is `NoTelluric`, even though such an observation still has Calibration Sets; a Declined Telluric is left out, since it will not be observed. Distinct from the number of tellurics materialised per visit (one, or two above the multi-telluric threshold), which is a scheduling rule, not an estimate.
_Avoid_: set count (a `NoTelluric` observation has sets but a zero count), number of calibrations, epoch count.

**Existing Calibrations**:
The still unobserved tellurics already in an observation's group that have not been declined, carried in its estimate as a count and a time: each at its own digest total, or at the Telluric Placeholder Time while it has none. Like the rest of the estimate they are work left to do, so Spent Tellurics are excluded. With the Expected Calibrations they add up to the Calibration Count. Not part of the observation's total, since each telluric is an observation of its own with its own estimate; the UI adds it to the total to show what the observation costs with its calibrations. Zero for calibration observations, for modes without tellurics, and when the Telluric Type is `NoTelluric`. Frozen in the original estimate with the rest.
_Avoid_: generated tellurics, materialised tellurics (both describe how they came to be, not that they count).

**Expected Calibrations**:
The tellurics an observation's Calibration Count predicts but that are not in its group yet, carried in its estimate as a count and a time: the count less the unobserved tellurics in the group, declined or not (they cover the next visit), each at the mean total of the group's tellurics that have one, or at the Telluric Placeholder Time while none has. An unobserved telluric counts at its digest total; a Spent Telluric at its original estimate, since its digest only covers what is left of it. Spent tellurics belong to visits already done and are not subtracted, but they do count toward the mean; a Declined Telluric does not. A Declined Telluric still fills its slot, so none is expected in its place, but declining one does not stop later tellurics being expected. Zero for calibration observations, for modes without tellurics, and when the Telluric Type is `NoTelluric`. Included in the observation's total and so in the program's planned time; frozen in the original estimate with the rest.
_Avoid_: possible calibrations (they are expected, not optional), pending tellurics (pending is a calculation state), telluric estimate.

**Telluric Placeholder Time**:
The fixed 15 minutes assumed for a telluric that cannot be estimated. An unresolved Target of Opportunity telluric takes it as its own total, since it has no target and so no sequence. An Existing Calibration without a digest yet takes it too. The Expected Calibrations use it for each predicted telluric while no telluric in the group has a digest to average; once one does, the mean replaces it.
_Avoid_: telluric unit cost, default telluric time, unresolved telluric time (the old name of the constant, narrower than its use).

**Telluric Type**:
*What kind* of standard star a telluric should observe (`Hot`, `A0V`, `Solar`, `Manual`), or `NoTelluric` for no telluric at all. A property of the observing-mode config. Setting `NoTelluric` overwrites the previous choice (a `Manual` star list is not remembered across it), and changing the observing mode resets the type to its default (`Hot`) — a "no tellurics" decision for one mode must not be assumed to carry to another.
_Avoid_: telluric (names the observation, not the classification), requires-telluric flag (superseded design).

**Derived Telluric S/N**:
The signal-to-noise a Telluric's science exposure time mode is defaulted to: twice its science observation's, never below 100 and uncapped above, so the standard is measured at least as deeply as the target. The floor is also the value used until a science S/N is known. Where the science's own S/N comes from depends on how the PI expressed it — a requested signal-to-noise is taken at face value, while a Time & Count science has no requested S/N, so the ITC's achieved total signal-to-noise is used instead. Read from the science's live configurations only. Where a mode carries an exposure time mode per central wavelength, the Telluric has one configuration per *distinct* science wavelength, sized from the deepest science configuration at that wavelength, with the averaged reference wavelength and the largest coadds of the group; a daytime pinhole keeps the science list row for row, at a fixed S/N of 100, since its flat's exposure comes from SmartGcal. Always system-owned: it is written as derived, never as a PI's choice, and is recomputed whenever its science observation's ITC result changes.
_Avoid_: telluric signal-to-noise (ambiguous — the ITC also computes one *for* the telluric), doubled S/N, telluric S/N target.

**Spec-Phot Exposure Time**:
The fixed exposure a GMOS spectrophotometric standard takes: one 120s exposure through a long slit, one 300s exposure through the IFU, matching the OT's static configurations. A time and count rather than a signal-to-noise target, because the sequence is generated for the worst conditions the constraints allow, where a S/N target may be unreachable, and the standard is not user-editable. Set once when the standard is created, at the science observations' average S/N wavelength (else the central wavelength); later science edits change only the standard's band.
_Avoid_: spec-phot S/N, default specphot ETM.

### Time Estimates

**Step Digest**:
For one kind of step within a sequence (bias, dark, arc, flat or science): how many there are and how much time they take, split by charge class. Step time includes the configuration change that precedes the step, so the science-fold move into GCAL is charged to the arc that follows it. A sequence carries its five step digests together as `steps`, which partition it so their times always sum to its time estimate. Steps are bucketed by step type, and the buckets are named after it; GCAL and SmartGCAL steps are the one split, into arc and flat, and one whose lamp is not an arc counts as a flat. In Scala (lucuma-core) the fields are still `biases`, `darks`, `arcs`, `flats` and `observing`. Stored per sequence as count, non-charged time and program time columns in `t_obscalc` and `t_execution_digest`; digests recorded before the breakdown are backfilled with everything as science and then recomputed. No generator emits biases or darks yet, so those buckets are zero.
_Avoid_: GCAL digest (the buckets are not only GCAL steps), calibration digest (calibrations also means telluric observations), flat/arc time (loses the count).

**GCAL Set**:
An atom that contains at least one GCAL step, counted per sequence as `gcalSets`. GMOS puts an arc and a flat in every science atom, so it has one set per atom; Flamingos-2 and GNIRS put theirs in a single calibration atom, which may hold only a flat or only an arc. Not deducible from the arc and flat step counts, since a set need not contain one of each. It is what a Calibration Set brings on instruments that repeat their lamp calibrations, so the cost of one set and the sets left in a sequence both come from it.
_Avoid_: calibration set (calibrations also means telluric observations), flat/arc pair (a set may hold only one).

**Opening Set**:
The single GCAL Set a Flamingos-2 science sequence starts with, before any science, and is its only one, however long the science runs. Any further sets the observation needs are taken by the observer.

**Closing Set**:
The single GCAL Set that ends each central wavelength's science on GNIRS, which runs as one contiguous segment, however long the segment runs. GNIRS has no other sets; any further sets are taken by the observer.
_Avoid_: end cal, trailing flat.

**Science Steps**:
The step digest of the steps whose step type is `Science`: science exposures and offsets, and in an acquisition sequence the acquisition exposures, including the science-fold move back to sky. Exposed as `steps.science`. Excludes setup time.
_Avoid_: science time (the sequence's full time estimate, which includes GCAL steps), observing time (the earlier name for this bucket), on-source time (it also contains offsets).

### Uncharged Time

**Uncharged Time**:
Time at a site between nautical dusk and dawn that no program is charged for, whatever the reason. Each stretch of it falls into one category: Start of Night, Gap, End of Night or Unattributed Time. Once a night is over, its Uncharged Time and the charges of its visits add up to the night. Only visits that can be charged count, so a Daytime Calibration taken at night is part of a Gap. Staff corrections to a visit's charge are not Uncharged Time: they are amounts without a time. A visitor instrument's visit is taken to last until the next visit or dawn, even if a staff correction kept its charge from being extended that far.
_Avoid_: lost time (some of it is expected), dead time, idle time, overhead (charged, and part of a visit).

**Gap**:
The Uncharged Time between the end of one visit's charge and the start of the next visit. The charge ends at the visit's last event, not the end of its last step, or where the next visit starts if that is sooner. A visitor instrument's visit is charged until the next visit starts, so no Gap ever follows one.
_Avoid_: slew (part of a visit if Navigate records it), break, interval.

**Start of Night**, **End of Night**:
The Uncharged Time from nautical dusk to the first visit, and from the end of the last visit's charge to nautical dawn.

**Unattributed Time**:
The Uncharged Time that isn't before, between or after visits: a visit without datasets, the part of a visit whose datasets failed QA, the part of a visit spent on steps that aren't charged because of their observe class (`DAY_CAL`), or a whole night without visits.
_Avoid_: non-charged time (a charge class, for calibrations and the like, and only one of the reasons).

### AEON / Multi-Facility Proposals

**AEON Multi-Facility Proposal**:
A Gemini proposal (Queue, Classical, or Large Program) that is part of the AEON/multi-facility program, meaning the project also requests time at non-Gemini facilities. Membership is carried by the presence of the proposal's `aeonMultiFacility` object rather than by a boolean, so the AEON Required Instruments have nowhere to live unless the proposal is in the program.
_Avoid_: AEON proposal (AEON is the network, not the proposal), MF proposal, multi-facility flag.

**AEON Required Instrument**:
An instrument an AEON Multi-Facility Proposal declares indispensable: the project is infeasible without its requested Gemini time. Scheduling information only. Expressed as a set — an instrument is required by being in the set, and every other instrument is not required, which is the default. Site is never stated; it follows from the instrument.
_Avoid_: required configuration ("configuration" means something else in the ODB), required time flag.

**Backing Observation**:
An observation that makes an instrument eligible to be an AEON Required Instrument: it is present (not deleted), active (not user-deactivated), and its observing mode maps to that instrument. An instrument may only be marked required while it has a Backing Observation, and the mark is removed the moment its last Backing Observation goes away — by deletion, deactivation, or a mode change. Taking the proposal out of the program (nulling `aeonMultiFacility`, or switching proposal type) likewise clears the whole set.

### Program Status

**Program Status**:
The effective status of a program: the Explicit Status when one is declared, otherwise the Default Status. One of Active, Inactive, Complete, Incomplete. Advisory — the ODB reports it (and the scheduler filters on it) but does not gate observation workflow with it.
_Avoid_: program state, activation.

**Default Status**:
The derived layer of Program Status: Active when the current UTC date falls within the Active Period (inclusive of both bounds), Inactive otherwise. Time-varying; never Complete or Incomplete.
_Avoid_: computed status, isActive (removed from the API; query the effective status instead).

**Explicit Status**:
A staff-declared status that masks the Default Status; any status may be declared, including Active (forcing a program active outside its Active Period). Clearing it returns the program to its derived status. Setting and clearing are both staff-only; reading is not.
_Avoid_: status override, manual status.

**Active Period**:
The `[activeStart, activeEnd]` date interval during which a program's observations may be scheduled, defaulted from the Call for Proposals when there is one. Staff-editable. The source of the Default Status.
_Avoid_: observing window (that is an observation-level concept), semester dates.

### Observation Priority

**Observation Priority**:
The PI's declared statement of which of their observations matter more, one of Low, Medium or High, carried by `lucuma.core.enums.ObservationPriority`. Always present — every observation has one, defaulting to Medium, so there is no "unset" to distinguish from a deliberate Medium. Advisory: the scheduler may weigh it when choosing among a program's observations, and nothing in the ODB reads it. A single shared value, not one per role: staff edit the same field the PI does, and a staff edit replaces the PI's statement outright.

### Science Band

**Science Band**:
The ranking band (Band 1 through Band 4) an observation is scheduled under, drawn from the bands its program was allocated time in. Optional on an observation, but the scheduler cannot place an observation without one. A program with no allocations cannot carry a band at all.
_Avoid_: band (alone, ambiguous with photometric bands), ranking, priority (that is Observation Priority).

**Band Requirement**:
The rule that an observation in an allocated program is not Defined, and so cannot be Ready, until it has a Science Band. It applies to calibration observations too, as one of the two validations they are subject to (the other reports a Missing Smart GCAL Calibration), so a calibration that inherits no band from its science observations is Undefined. Programs with no allocations are exempt.
_Avoid_: band check, band gate.

**Inherited Band**:
The Science Band a calibration observation takes from the science observations it serves: the best band among matching observations for a per-program calibration, a copy of the parent's for a per-science one. Best-effort, which is why the Band Requirement still checks the calibration itself.

### Clone and Copy

**Clone**:
A new observation, group or target made from an existing one in the same program.
_Avoid_: copy, duplicate.

**Copy**:
A new observation made in a different program from an existing one, bringing its targets and attachments with it. The copy starts with no execution history.
_Avoid_: clone, move, transfer.

### Sequences

**Materialized Sequence**:
An observation's acquisition or science sequence once it is stored rather than generated on demand. A sequence becomes materialized when its first visit is recorded or when someone replaces it by hand; the two cases are indistinguishable afterwards. It holds both executed and pending steps. Each sequence type is materialized independently.
_Avoid_: edited sequence (not a separate state), manual sequence, stored sequence.

**Sequence Clone Mode**:
What a cloned observation takes from its source's Materialized Sequences: `NONE` (nothing, the clone generates its own), `ALL_STEPS` (every step, executed or not and whatever state it ended in, all as pending) or `PENDING_STEPS` (only steps that have not run). Applied to the acquisition and science sequences independently; a sequence type with nothing to copy is simply generated.
_Avoid_: copy sequence flag, duplicate sequence, regenerate.

### Imaging Offsets

**Offset Generator**:
What says where the telescope positions of an imaging observation are: nowhere but the base position, an explicit list, or positions computed from a shape (random, spiral, uniform, fixed grid). It gives positions only; whether they are used on the object or on sky is the Offset Segment's business. When its positions run out it starts again from the first. An observation may hold several.
_Avoid_: generator (alone: sequence generators and calibration generation use the word too), offsets (alone: the positions, not what produces them), object generator, sky generator (a generator has no purpose of its own).

**Offset Segment**:
A number of positions taken from one Offset Generator, either as object or as sky, guided or not. By default the object is guided and the sky is not. It may set its own exposures per offset; otherwise the object takes the observation's and the sky takes one. Not the GNIRS contiguous segment of science at one central wavelength.
_Avoid_: segment (alone), sky count (the earlier, narrower field), step.

**All Segment**:
An Offset Segment with no count: it takes as many object positions as the filter's exposures need. Only an object segment may be one, a pattern has at most one, and it is then the pattern's only object segment.
_Avoid_: unlimited segment, remainder.

**Offset Pattern**:
The Offset Generators of an imaging observation together with the ordered Offset Segments that draw from them. It is what decides where and in which order the science exposures are taken. Without an All Segment it repeats in Offset Cycles; with one it runs a single time.
_Avoid_: offsets, dither pattern (one generator's shape, not the whole), sky bracket (one particular pattern: sky, object, sky).

**Offset Cycle**:
One pass over every Offset Segment of an Offset Pattern. Cycles repeat until each filter has its object exposures; an Offset Generator carries on from where the previous cycle left it. Sky exposures do not count towards what a filter requires.
_Avoid_: iteration, repeat, science cycle (the calibration term).

**Round-Up**:
Finishing every Offset Cycle and every position once started, even though that takes more object exposures than the filter requires. Off by default: the object exposures then stop as soon as the filter has enough, and the sky of the cycle in progress is still taken.
_Avoid_: complete cycles, padding, overshoot.

### Guide Stars

**Guide Star Override**:
A guide star a user named for an observation, used in place of the one the automatic search would choose. It holds until the user clears or replaces it; no edit to the observation and no deploy discards it. If it stops being usable, that is reported rather than silently replaced.
_Avoid_: manually selected guide star, selected guide star, guide target name, pick, selection.

**Unguided Observation**:
An observation a user has designated to run without a guide star, by choosing Unguided where a guide probe would be chosen. No guide star is searched for or required, no step of its acquisition or science sequence is guided whatever the steps themselves ask for, and it carries a warning saying so. Step guiding the user entered and any Guide Star Override are kept and apply again once a probe is chosen; the probe that was explicitly chosen before is not remembered. Two things do not come back: a step executed while unguided is recorded as not guided, and a sequence edited while unguided keeps the disabled guiding it was shown with. Never combined with Altair. An observation that does not guide by nature (a Daytime Calibration, a Twilight's steps) is not an Unguided Observation: it is not designated and carries no warning.
_Avoid_: no-guide, guiding off, not guided, unguided flag, unguided probe (it is the absence of one).

### Photometric Standards

**Photometric Standard**:
An imaging standard staff write once, as a plain observation with no calibration role, in the Standards Program of its instrument. It is the template: it is never observed itself, and each semester's observations of it are Standard Copies. It counts only while it is present, marked Ready and of its program's instrument. GMOS North and South for now.
_Avoid_: template (alone), standard (alone: spectrophotometric and telluric standards exist too), photometric calibration (names the copy's role).

**Standards Program**:
The system program that holds the Photometric Standards of one instrument (`SYS-PHOT-GMOS-N`, `SYS-PHOT-GMOS-S`). It carries the `Photometric` calibration role; its observations carry none. No calibrations are generated in it.
_Avoid_: calibration program (that is where the copies go), SYS program (there are others).

**Photometric Calibration Program**:
The calibration program made for one instrument and one semester to hold that semester's Standard Copies. Created by the calibrations service: the current semester's when missing, the next semester's from the day before it starts. No PI, and an Active Period equal to its semester. Only the current semester's is kept in step with the standards; a past one is left as it ended.
_Avoid_: standards program (holds the templates), semester program.

**Standard Copy**:
A Copy of a Photometric Standard in the current semester's Photometric Calibration Program, carrying the `Photometric` calibration role and a link to its standard. System-owned and disposable until it starts: every Photometric Standard has exactly one that is not a Started Copy, replaced with a new observation id whenever its standard changes and removed when its standard is deleted or leaves Ready.
_Avoid_: clone (it crosses programs), photometric standard (the template).

**Started Copy**:
A Standard Copy whose execution has begun or ended: its execution state is ongoing, completed or declared complete. It becomes ongoing with its first execution event other than a slew. A Started Copy is never changed or removed, whatever happens to its standard, and no longer counts as its standard's copy, so a fresh Standard Copy is made beside it. Narrower than having a visit: a copy with a visit but no such event is not started, unlike a Spent Telluric.
_Avoid_: executed copy (it may be only part done), spent copy, running copy (it may be finished).

### Daytime Calibrations

**Daytime Calibration**:
A staff-created calibration observation with no target, no ITC, no guide star and no acquisition, taken with the dome closed and not charged to anyone. It is declared by its Daytime Calibration Mode, which the ODB pairs with the `DAYTIME_CALIBRATION` calibration role: the two always go together. Its science sequence may mix any `DAY_CAL` step kinds (biases, darks, flats, arcs) in any configuration; no step may be anything else, and none is guided. Until it has a sequence the observation is Undefined. May live in any program. Its sequence is entered by hand today and generated from Calibration Sets later; cadence is future work. Neither a Twilight (on-sky at dusk, keeps its target) nor a Daytime Pinhole (generated per GNIRS science observation, uses the ITC) is one, despite their `DAY_CAL` steps. Usually taken during the day, hence the name, but biases and darks may also run at night.
_Avoid_: day cal (alone, the step-level class), day baseline (one Smart kind of row, not the concept), pinhole (one kind, not the concept), daytime flag (it is a role plus a mode, not a boolean), charged to the observatory (it is non-charged).

**Daytime Flat**:
A system-generated calibration observation taken for one Flamingos-2 imaging science observation: it carries the science observation's Flamingos-2 imaging mode, kept in step by the ODB, and the `DAYTIME_FLAT` calibration role, and lives in the science observation's per-observation calibration group beside any Tellurics. Its sequence is one Smart GCAL daytime flat per distinct science filter, generated like a Daytime Pinhole; it has no target and uses no ITC. Not a Daytime Calibration (staff hand-made, its own mode).
_Avoid_: imaging flat (the step kind, not the observation), smart flat (a row kind), daytime calibration (the staff-made observation).

**Daytime Arc**:
A system-generated calibration observation taken for one GMOS spectrophotometric standard (long slit or IFU): it carries the standard's GMOS mode, kept in step by the ODB, and the `DAYTIME_ARC` calibration role. It is the standard's only arc; the standard's own sequence takes flats but no night arc. The standard and its arc share a system group nested in the program's Calibrations group, created with the standard, never for a standard that has started executing, and removed with it unless either has a visit. Its sequence is one Smart GCAL arc per wavelength dither of the standard, in the standard's order; it has no target and uses no ITC. Not a Daytime Calibration (staff hand-made, its own mode).
_Avoid_: specphot arc (names the parent, not the kind), smart arc (a row kind), night arc (the arc a science sequence takes beside its flats).

**MOS Mask Flat**:
A system-generated per-program calibration observation that images one Mask Attachment's plate, lit by a Smart GCAL daytime flat, so the slitlet layout can be checked. One per Mask Attachment referenced by at least one MOS science observation, shared by every observation using that plate; an uploaded mask that no observation references gets none. Carries the `MOS_MASK_FLAT` calibration role. Taken in a fixed imaging setup through the mask: GMOS with the mirror, r filter, 1x1 binning, fast read and low gain; Flamingos-2 with no disperser, H filter, MOS decker and bright read mode. Generated in every program except calibration programs, and placed directly in the program's Calibrations group. A reference counts only from an observation that is not Inactive and has not completed. Takes the best Science Band among those observations. Removed once no observation counts as referencing its mask, unless it is ongoing or completed. When a mask file is replaced in place, a flat that already has a visit is kept as history and a new flat is created for the new file; one with no visit simply carries on. Has no target and uses no ITC. Not a Daytime Calibration (staff hand-made, its own mode) nor Pre-imaging (on-sky, taken before the mask exists).
_Avoid_: mask image, MOS imaging, mask flat (alone, ambiguous with a spectroscopic flat through the mask).

**Daytime Calibration Mode**:
A single observing mode holding the Gemini facility instrument of a Daytime Calibration and the ordered list of its Daytime Calibration Sets. Staff-only. For GHOST it also holds the resolution mode, standard unless staff choose high, and for GNIRS the well depth, shallow unless staff choose deep (never derived from the camera, as it is for science): one value for the whole observation, shared by every Daytime Calibration Set, which also selects the rows the Smart GCAL Lookup matches. Like the sets it is frozen once the sequence is materialized. The sequence it generates follows the usual Materialized Sequence rule: generated until the first visit or a hand edit, stored and editable afterwards.
_Avoid_: daytime mode (ambiguous with the time of day), instrument-only mode, one mode per instrument (the instrument is a parameter, not a kind).

**Daytime Calibration Set**:
One ordered row of a Daytime Calibration Mode: a kind, one Instrument Setup and, once Iterators exist, zero or more of them. The kind is either Manual (bias, dark, flat, arc or daytime observe) or Smart (smart flat, smart arc or day baseline). A Manual row also carries an exposure count and, for flats and arcs, an explicit GCAL lamp configuration that must agree with the kind; biases, darks and daytime observes carry none. A Smart row carries neither a count nor a GCAL configuration: both come from the Smart GCAL Lookup, which also sets the exposure time, so the Instrument Setup's exposure time is ignored and stored as zero. Each row becomes exactly one atom of the science sequence: a Manual row holds one identical `DAY_CAL` step per exposure; a Smart row holds every step the lookup returns, in table order, all `DAY_CAL`. Every row also reports the count the sequence will use: a Manual row's own, or the number of steps a Smart row's lookup returns. A Smart row whose lookup finds nothing is a Missing Smart GCAL Calibration: it yields no atom and its count reads as unknown, while one matched only by No-Calibration Rows also yields no atom and its count reads as zero. A sequence left with no steps at all cannot be generated. Rows drive the sequence only until it is materialized; afterwards they are frozen and edits are refused. GMOS-N, GMOS-S, Flamingos-2 and IGRINS-2 accept every Smart kind; Flamingos-2 accepts every Manual kind but bias, since an infrared array has no bias; IGRINS-2 also excludes daytime observe, for which it has no use. Appears in the API as `CalibrationSet` under the daytime mode, where the context makes it unambiguous.
_Avoid_: calibration set (alone, in prose: the night-time estimating unit), configuration (clashes with Configuration Request and the observing configuration), generator (the mechanism, not the thing), template, smart flag (smart is a kind, not a modifier on a manual kind).

**Smart GCAL Lookup**:
Resolving a Smart Daytime Calibration Set, or a science sequence's smart GCAL step, into concrete GCAL steps from the per-instrument Smart GCAL tables, keyed by the Instrument Setup. Each matching table row yields its own lamp configuration, exposure time and exposure count. Smart flat and smart arc match by lamp type regardless of baseline, exactly as for science; Day Baseline matches every row tagged for the day baseline, flats and arcs alike, and is what the OT calls "Day Baseline GCAL". The lookup runs each time the sequence is generated, never when the row is written, so a reloaded table changes the plan; it does not by itself mark existing time estimates stale.
_Avoid_: baseline (alone: there is also a night baseline, used by science), smart gcal (alone: ambiguous between the step kind and the lookup).

**Missing Smart GCAL Calibration**:
A calibration left out of a generated sequence because its Smart GCAL Lookup matched no row at all, or because its Instrument Setup has no place in the table to begin with (a Flamingos-2 custom slit width with no built-in equivalent, say). The rest of the sequence is generated as if the calibration had never been asked for: science steps and every other calibration are unaffected, and a sequence may end up with science alone. Judged independently per calibration type (imaging flat, spectroscopic flat, arc, IFU alignment flat, the type taken from the observing mode) and per Instrument Setup, and reported once for each pair however many atoms repeat the lookup; a Daytime Calibration Set reports its own, named by its position, so a pair missing from several sets is reported once per set. It raises a dismissable warning under its own validation code that names the type and the setup, so the observation, science or calibration, cannot be made Ready until the warning is dismissed for the program; an observation already ongoing or completed keeps its state and its steps. It covers both a setup nobody has defined yet, which the contact scientist should review, and one that has no calibration but has not been marked with a No-Calibration Row. It exists only while the sequence is generated: a Materialized Sequence runs no lookup and so reports none. A smart GCAL step inserted by hand is not one: there a lookup that matches nothing rejects the insert.
_Avoid_: unsupported calibration (a No-Calibration Row is the supported way to say none), GCAL error (generation does not fail), skipped calibration (skipping is what an observer does at night).

**No-Calibration Row**:
A Smart GCAL table row whose `Calibration Observe` is zero, by which an instrument team marks an Instrument Setup as known to have no calibration of that type. It matches like any other row and adds no steps, so a lookup matched only by such rows produces nothing and raises no warning; beside ordinary rows it changes nothing.
_Avoid_: empty row, disabled row, zero row.

**Instrument Setup**:
The single instrument state a Daytime Calibration Set is taken in: exactly what one step's dynamic configuration holds for that instrument, exposure time included. A bias ignores the exposure time and takes zero, and a Smart row stores zero since the Smart GCAL Lookup supplies it. A Flamingos-2 window cover may be left unset for any kind; the set never defaults it, unlike a hand-entered dark step. Once Iterators exist, a field an Iterator covers is still present here but ignored. Its FPU may be a Custom Mask, which here, unlike in a MOS observation, must name its Mask Attachment, taken like there from its own program; the Custom Slit Width is entered, or left out and taken from that attachment. If that attachment is later deleted the Daytime Calibration cannot be made Ready until another is chosen.
_Avoid_: configuration, dynamic config (the storage shape, not the concept), base config.

**Iterator**:
One field of an Instrument Setup paired with an explicit, ordered list of values a Daytime Calibration Set is repeated over, such as every ROI or several exposure times; the set's atom then holds `count` steps per combination of its Iterators, taken in their order. Only fields on the instrument's iterable list may be used, and a field appears in at most one Iterator of a set. Values are always listed, never "all": which values exist is the client's knowledge, not the ODB's. Planned, not yet built.
_Avoid_: sweep, loop, range, wildcard, all (the ODB never expands an enum by itself).
