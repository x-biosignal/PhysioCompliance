# De-identify PhysioCore records

Applies an explicit field policy while preserving the input S4 class.
Assays are never inspected for identifying signal content; retained
assays are therefore listed for manual review. Reports contain paths and
counts, never removed values, keys, or re-identification material.

## Usage

``` r
deidentify(
  x,
  policy = safeHarborPolicy(),
  subject_id = NULL,
  pseudonymization = NULL,
  date_key = NULL,
  audit_actor = NULL,
  audit_reason = "record de-identified"
)
```

## Arguments

- x:

  A `PhysioExperiment`, `MultiPhysioExperiment`, `PhysioLongitudinal`,
  or `PhysioCohort` (a multi-subject container whose `metadata`,
  subject-level `colData` and every subject timeline are de-identified).
  Cohort reports use positional paths. The subject index uses positional
  labels for a Safe Harbor candidate and one distinct token per subject,
  in cohort order, for a pseudonymized record.

- policy:

  A policy from
  [`safeHarborPolicy()`](https://x-biosignal.github.io/PhysioCompliance/reference/safeHarborPolicy.md)
  or
  [`pseudonymizedPolicy()`](https://x-biosignal.github.io/PhysioCompliance/reference/safeHarborPolicy.md).

- subject_id:

  A scalar or field-aligned subject identifier used for keyed date
  shifting and matching subject labels.

- pseudonymization:

  A protected result from
  [`pseudonymize()`](https://x-biosignal.github.io/PhysioCompliance/reference/pseudonymize.md)
  used to replace direct identifiers.

- date_key:

  A caller-owned raw key of at least 32 bytes.

- audit_actor:

  Responsible actor when an input audit trail is initialized.

- audit_reason:

  Non-empty reason stored in linked audit events.

## Value

A modified object of the same S4 class.

## Details

`MultiPhysioExperiment` and `PhysioLongitudinal` do not provide a
metadata slot. Their aggregate report is stored as a serializable
`deidentification` attribute, while every child `PhysioExperiment` keeps
its report in `metadata()`. Existing audit trails are linked per child.

Exact matches to known subject IDs in metadata keys, row names, vector
names and assay dimensions are relabelled before reports are built.
Ambiguous replacements stop processing. Review unrecognized labels and
identifiers embedded in longer text separately.

## Examples

``` r
x <- PhysioExperiment::PhysioExperiment(
  assays = list(raw = matrix(1:6, nrow = 3)),
  colData = S4Vectors::DataFrame(patient_name = c("A", "B")),
  samplingRate = 100
)
# Changes only the returned in-memory object; stored evidence is not repaired.
clean <- deidentify(x, safeHarborPolicy())
auditDeidentification(clean)$status
#> [1] "manual_review"
```
