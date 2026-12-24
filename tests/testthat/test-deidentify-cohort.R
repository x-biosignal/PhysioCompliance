# De-identification of a PhysioCohort (multi-subject container).

test_that("deidentify handles a PhysioCohort: subjects + subject-level colData", {
  s1 <- make_deidentification_experiment()
  s2 <- make_deidentification_experiment()
  coh <- PhysioCore::PhysioCohort(
    subjects = list(subjA = s1, subjB = s2),
    colData = S4Vectors::DataFrame(
      subject_id = c("subjA", "subjB"),
      patient_name = c("Yamada Taro", "Suzuki Hanako"),   # subject-level PII
      age = c(34, 71)))
  policy <- safeHarborPolicy(free_text = "drop", biometric_data = "drop")

  result <- deidentify(coh, policy)
  expect_s4_class(result, "PhysioCohort")
  methods::validObject(result)                            # invariant preserved

  # the merged report lives in the cohort metadata slot
  report <- result@metadata[["deidentification"]]
  expect_s3_class(report, "deidentification_report")

  # subject-level PII (a name) is scrubbed from the cohort colData
  expect_false("patient_name" %in% names(result@colData))

  # both subjects were de-identified end-to-end (each PE lost its PII)
  expect_length(result@subjects, 2L)
  pe1 <- result@subjects[[1]]@sessions[[1]]
  expect_false("patient_name" %in% names(SummarizedExperiment::colData(pe1)))

  # idempotence guard: re-running a de-identified cohort errors
  expect_error(deidentify(result, policy), "already has")
})

test_that("cohort identifiers disappear from records and report paths", {
  id <- "SYNTHETIC-SUBJECT-01"
  pe <- PhysioCore::PhysioExperiment(
    assays = list(raw = matrix(1:6, 3)), samplingRate = 100,
    metadata = list(records = list(list(
      deidentification = list(phone = id),
      physio_compliance = list(email = id),
      score = 7L
    )))
  )
  cohort <- PhysioCore::PhysioCohort(
    subjects = setNames(list(pe), id),
    metadata = list(study = list(patient_name = id, duration = 20))
  )
  rownames(cohort@colData) <- id
  clean <- deidentify(cohort)
  expect_true(methods::validObject(clean))
  expect_identical(clean@colData$subject_id, "SUBJ-1")
  expect_identical(clean@metadata$study, list(duration = 20))
  expect_identical(S4Vectors::metadata(
    clean@subjects[[1]]@sessions[[1]]
  )$records[[1]]$score, 7L)
  expect_false(raw_contains(serialize(clean, NULL), charToRaw(id)))
  expect_identical(auditDeidentification(clean)$status, "manual_review")
  expect_identical(cohort@metadata$study$patient_name, id)

  # Inject synthetic residuals after transformation. The audit must inspect
  # each layer again without copying values or subject names into its paths.
  clean@metadata$study$email <- id
  clean@colData$phone <- id
  clean@colData$subject_id <- names(clean@subjects) <- id
  child <- clean@subjects[[1]]@sessions[[1]]
  S4Vectors::metadata(child)$records[[1]]$deidentification$phone <- id
  clean@subjects[[1]]@sessions[[1]] <- child
  audit <- auditDeidentification(clean)
  expect_identical(audit$status, "fail")
  expect_true(all(c(
    "x@metadata$study$email", "x@colData$phone", "x@colData$subject_id",
    "x@subjects[[1]]@sessions$session@metadata$records[[1]]$deidentification$phone"
  ) %in% audit$findings$path))
  expect_false(raw_contains(serialize(audit, NULL), charToRaw(id)))
})

test_that("pseudonymized cohorts use one token and one date shift per subject", {
  ids <- c("SYNTHETIC-A", "SYNTHETIC-B")
  day <- as.Date("2024-02-29")
  cohort <- PhysioCore::PhysioCohort(
    subjects = setNames(lapply(ids, function(id) {
      PhysioCore::PhysioExperiment(
        assays = list(raw = matrix(1:6, 3)), samplingRate = 100,
        metadata = list(subject_id = id, measurement_date = day)
      )
    }), ids),
    colData = S4Vectors::DataFrame(age = c(89, 90), city = c("A", "B"))
  )
  key <- as.raw(1:32)
  bundle <- pseudonymize(ids, key, "test")
  policy <- pseudonymizedPolicy()
  clean <- deidentify(cohort, policy, ids, bundle, key)
  expect_identical(clean@colData$subject_id, bundle$values)
  expect_identical(names(clean@subjects), bundle$values)
  expect_identical(clean@colData$city, bundle$values)
  expect_identical(auditDeidentification(clean, policy)$status, "manual_review")
  for (i in seq_along(ids)) {
    subject <- clean@subjects[[i]]
    md <- S4Vectors::metadata(subject@sessions[[1]])
    expect_identical(subject@subject$id, bundle$values[[i]])
    expect_identical(md$subject_id, bundle$values[[i]])
    expect_identical(dateShift(md$measurement_date, ids[[i]], key, inverse = TRUE), day)
    expect_false(raw_contains(serialize(clean, NULL), charToRaw(ids[[i]])))
  }
  expect_error(deidentify(cohort, policy, ids, pseudonymize(ids[1], key, "test"),
                          key), "distinct token")
  wrong <- clean
  wrong@subjects[[1]]@subject$id <- bundle$values[[2]]
  expect_true("PSEUDONYM_LINK" %in% auditDeidentification(wrong, policy)$findings$rule_id)
  wrong <- clean
  session <- wrong@subjects[[1]]@sessions[[1]]
  S4Vectors::metadata(session)$subject_id <- bundle$values[[2]]
  wrong@subjects[[1]]@sessions[[1]] <- session
  expect_true("PSEUDONYM_LINK" %in% auditDeidentification(wrong, policy)$findings$rule_id)
})

test_that("known subject labels are replaced before report paths are built", {
  id <- "SYNTHETIC-LABEL-01"
  pe <- PhysioCore::PhysioExperiment(
    assays = list(raw = matrix(1:6, 3)), samplingRate = 100)
  cohort <- PhysioCore::PhysioCohort(
    subjects = setNames(list(pe), id),
    metadata = list(
      registry = setNames(list(list(patient_name = id, score = 7L), 8L), c(id, "other")),
      visit = data.frame(patient_name = id, score = 7L, row.names = id),
      scores = setNames(c(7, 9), c(id, "other"))
    )
  )
  clean <- deidentify(cohort)
  expect_identical(names(clean@metadata$registry), c("SUBJ-1", "other"))
  expect_identical(clean@metadata$registry[[1]], list(score = 7L))
  expect_identical(rownames(clean@metadata$visit), "SUBJ-1")
  expect_identical(clean@metadata$scores, c("SUBJ-1" = 7, other = 9))
  expect_false(raw_contains(serialize(clean, NULL), charToRaw(id)))
  expect_false(raw_contains(serialize(auditDeidentification(clean), NULL), charToRaw(id)))
  names(cohort@metadata$registry)[2] <- "SUBJ-1"
  err <- tryCatch(deidentify(cohort), error = identity)
  expect_match(conditionMessage(err), "collision")
  expect_false(grepl(id, conditionMessage(err), fixed = TRUE))
})

test_that("intrinsic assay labels cannot retain known subject identifiers", {
  id <- "SYNTHETIC-LABEL-02"
  raw <- matrix(as.double(1:6), 3)
  pe <- PhysioCore::PhysioExperiment(
    assays = list(raw = raw), samplingRate = 100, metadata = list(subject_id = id))
  colnames(raw) <- c(id, "Fz")
  SummarizedExperiment::assays(pe, withDimnames = FALSE) <- S4Vectors::SimpleList(raw = raw)
  for (visible in list(NULL, c(id, "Fz"))) {
    colnames(pe) <- visible
    clean <- deidentify(pe)
    x <- SummarizedExperiment::assay(clean, withDimnames = FALSE)
    expect_identical(unname(x), unname(raw))
    expect_identical(colnames(x), c("SUBJ-1", "Fz"))
    expect_identical(colnames(clean), if (!is.null(visible)) c("SUBJ-1", "Fz"))
    expect_false(raw_contains(serialize(clean, NULL), charToRaw(id)))
  }
})
