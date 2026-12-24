# Changelog

## PhysioCompliance 0.4.3

- [`pseudonymize()`](https://x-biosignal.github.io/PhysioCompliance/reference/pseudonymize.md)
  retains the native GCM tag supplied by openssl 3 for
  [`reidentify()`](https://x-biosignal.github.io/PhysioCompliance/reference/reidentify.md).
  Existing maps keep their HMAC check. When reading older maps that lack
  the native tag, openssl 3 still reports its warning.
- [`deidentify()`](https://x-biosignal.github.io/PhysioCompliance/reference/deidentify.md)
  processes cohort metadata and uses positions in report paths to keep
  original subject identifiers out of the merged report. A pseudonymized
  cohort uses its subject-aligned tokens throughout.
- [`auditDeidentification()`](https://x-biosignal.github.io/PhysioCompliance/reference/auditDeidentification.md)
  checks cohort indexes, metadata and timelines. Both transformation and
  auditing inspect nested fields that share names with top-level
  reports, and auditing also follows unnamed list elements.
- Known subject IDs in metadata labels and intrinsic assay dimensions
  are replaced before report paths are built. Ambiguous label collisions
  stop processing. Cohort audits flag inconsistent subject tokens.

## PhysioCompliance 0.4.2

### Documentation

- A vignette carries one task end to end on synthetic or bundled data,
  offline, and is built and run by `R CMD check`.
- Runnable `@examples` added or corrected across 20 help pages. Each
  runs offline in seconds, writes nothing outside
  [`tempdir()`](https://rdrr.io/r/base/tempfile.html), and is executed
  by `R CMD check`; anything needing a device, a download or an optional
  backend is fenced with the reason stated.
- The README’s quick start runs as written: it attaches the package,
  builds its own inputs, and uses only hard dependencies.

## PhysioCompliance 0.4.1

- De-identification and data-subject handling accept the canonical
  `MultiPhysioExperiment`. They previously tested for
  `MultiRatePhysioExperiment` only, which would have rejected a
  container built by the current constructor.

## PhysioCompliance 0.4.0

- [`deidentify()`](https://x-biosignal.github.io/PhysioCompliance/reference/deidentify.md)
  now handles `PhysioCohort` (the multi-subject container): it
  de-identifies each subject timeline and the subject-level `colData`
  (where cohort PII concentrates), and stores the merged report in the
  cohort `metadata` slot. The structural `subject_id` linkage key is
  replaced with a stable positional pseudonym so the container stays
  valid and internally consistent while the real identifier is removed.
  Previously
  [`deidentify()`](https://x-biosignal.github.io/PhysioCompliance/reference/deidentify.md)
  aborted on a `PhysioCohort`.

## PhysioCompliance 0.3.0

- Add deterministic lifecycle and risk-management template rendering
  with bundled source-edition metadata and verified template
  inventories.
- Add project-owned risk matrices and normalized
  requirement-risk-control-test traceability with objective-evidence
  hashing.
- Add read-only ecosystem engineering-readiness checks and deterministic
  JSON, CSV, and Markdown reports.

## PhysioCompliance 0.2.0

- Add conservative Safe Harbor candidate policies and structured
  de-identification auditing.
- Add keyed pseudonymization, authenticated encrypted re-identification
  maps, and deterministic within-subject date shifting.
- Add structured header scrubbing and plan-first data-subject workflow
  helpers.

## PhysioCompliance 0.1.0

- Add deterministic SHA-256 audit chains over complete
  `PhysioExperiment` records.
- Add externally authenticated electronic signatures bound to record
  state and audit-chain heads.
- Add structured verification reports for audit and signature failures.
