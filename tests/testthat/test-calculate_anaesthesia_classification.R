# Tests for calculate_anaesthesia_classification() in
# R/calculate_anaesthesia_classification.R.

test_that("calculate_anaesthesia_classification() fills missing evidence columns for NMB-only input", {
  evidence <- tibble::tibble(
    mrn = "M1",
    admission_csn = 1,
    anaesthesia_csn = 1,
    has_nmb = TRUE
  )

  res <- calculate_anaesthesia_classification(evidence, verbose = FALSE)

  expect_equal(as.character(res$has_general_anaesthesia), "GA")
  expect_equal(as.character(res$general_airway_technique_IMPACT), "Unknown")
  expect_equal(as.character(res$anaesthesia_maintenance_IMPACT), "Maintenance unspecified")
})

test_that("calculate_anaesthesia_classification() classifies volatile + propofol infusion as Mixed", {
  evidence <- tibble::tibble(
    mrn = "M1",
    admission_csn = 1,
    anaesthesia_csn = 1,
    volatile_maintained = TRUE,
    mar_has_propofol_infusion = TRUE
  )

  res <- calculate_anaesthesia_classification(evidence, verbose = FALSE)

  expect_equal(as.character(res$anaesthesia_maintenance_IMPACT), "Mixed")
})

test_that("calculate_anaesthesia_classification() classifies propofol infusion without GA gate as Sedation", {
  evidence <- tibble::tibble(
    mrn = "M1",
    admission_csn = 1,
    anaesthesia_csn = 1,
    mar_has_propofol_infusion = TRUE
  )

  res <- calculate_anaesthesia_classification(evidence, verbose = FALSE)

  expect_equal(as.character(res$anaesthesia_type_IMPACT), "Sedation")
  expect_true(res$has_propofol_sedation)
  expect_false(res$has_tiva)
})

test_that("calculate_anaesthesia_classification() sets anaesthesia_type_IMPACT factor levels in expected order", {
  evidence <- tibble::tibble(
    mrn = "M1",
    admission_csn = 1,
    anaesthesia_csn = 1
  )

  res <- calculate_anaesthesia_classification(evidence, verbose = FALSE)

  expect_equal(
    levels(res$anaesthesia_type_IMPACT),
    c(
      "Combined GA + Neuraxial",
      "Combined GA + Peripheral nerve block",
      "GA",
      "Neuraxial",
      "Peripheral nerve block only",
      "Sedation",
      "Local/Unknown"
    )
  )
})
