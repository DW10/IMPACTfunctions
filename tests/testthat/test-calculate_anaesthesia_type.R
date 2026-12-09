# Tests for calculate_anaesthesia_type() in R/calculate_anaesthesia_type.R.

row_for <- function(df, csn) df[df$anaesthesia_csn == csn, ]

test_that("calculate_anaesthesia_type() classifies anaesthesia_type_IMPACT and factor levels across all 15 cases", {
  res <- calculate_anaesthesia_type(
    anaes_dataset,
    phases = anaes_phases,
    ldas = anaes_ldas,
    MAR = anaes_mar,
    flowsheet = anaes_measurements,
    verbose = FALSE
  )

  expect_equal(nrow(res), 15)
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

  expected_types <- c(
    "1" = "GA",
    "2" = "GA",
    "3" = "Neuraxial",
    "4" = "Sedation",
    "5" = "Combined GA + Neuraxial",
    "6" = "Combined GA + Peripheral nerve block",
    "7" = "Local/Unknown",
    "8" = "Local/Unknown",
    "9" = "Local/Unknown",
    "10" = "Neuraxial",
    "11" = "GA",
    "12" = "Neuraxial",
    "13" = "GA",
    "14" = "Combined GA + Neuraxial",
    "15" = "GA"
  )
  for (csn in names(expected_types)) {
    expect_equal(as.character(row_for(res, as.numeric(csn))$anaesthesia_type_IMPACT), unname(expected_types[csn]))
  }
})

test_that("calculate_anaesthesia_type() classifies maintenance, airway, conversion, sedation and TCI source", {
  res <- calculate_anaesthesia_type(
    anaes_dataset,
    phases = anaes_phases,
    ldas = anaes_ldas,
    MAR = anaes_mar,
    flowsheet = anaes_measurements,
    verbose = FALSE
  )

  expected_maint <- c(
    "1" = "Volatile",
    "2" = "TIVA",
    "4" = "None",
    "5" = "Maintenance unspecified",
    "11" = "Maintenance unspecified",
    "13" = "Mixed",
    "15" = "Maintenance unspecified"
  )
  for (csn in names(expected_maint)) {
    expect_equal(as.character(row_for(res, as.numeric(csn))$anaesthesia_maintenance_IMPACT), unname(expected_maint[csn]))
  }

  expected_airway <- c(
    "1" = "ETT",
    "2" = "LMA",
    "4" = "None",
    "5" = "ETT",
    "6" = "ETT",
    "11" = "Tracheostomy",
    "13" = "Unknown"
  )
  for (csn in names(expected_airway)) {
    expect_equal(as.character(row_for(res, as.numeric(csn))$general_airway_technique_IMPACT), unname(expected_airway[csn]))
  }
  expect_equal(as.character(row_for(res, 6)$airway_conflict_flag), "phases_LDA_conflict")

  expect_equal(sort(res$anaesthesia_csn[res$spinal_GA_conversion]), c(5, 14))
  expect_equal(as.character(row_for(res, 4)$sedation_technique_IMPACT), "Propofol sedation")
  expect_equal(as.character(row_for(res, 12)$sedation_technique_IMPACT), "Propofol sedation")

  expect_equal(as.character(row_for(res, 12)$tci_source), "Flowsheet")
  expect_equal(as.character(row_for(res, 13)$tci_source), "HospitalMar")
  expect_equal(as.character(row_for(res, 1)$tci_source), "None")
})

test_that("calculate_anaesthesia_type() handles NULL MAR and NULL ldas sources", {
  res_no_mar <- calculate_anaesthesia_type(
    anaes_dataset,
    phases = anaes_phases,
    ldas = anaes_ldas,
    MAR = NULL,
    flowsheet = anaes_measurements,
    verbose = FALSE
  )

  expect_equal(nrow(res_no_mar), 15)
  expect_false(any(res_no_mar$has_nmb))
  expect_equal(as.character(row_for(res_no_mar, 3)$anaesthesia_type_IMPACT), "Local/Unknown")

  res_no_ldas <- calculate_anaesthesia_type(
    anaes_dataset,
    phases = anaes_phases,
    ldas = NULL,
    MAR = anaes_mar,
    flowsheet = anaes_measurements,
    verbose = FALSE
  )
  expect_equal(as.character(row_for(res_no_ldas, 11)$general_airway_technique_IMPACT), "Unknown")
})

test_that("calculate_anaesthesia_type() with precomputed windows matches default call", {
  windows <- calculate_anaesthesia_windows(anaes_dataset, phases = anaes_phases, verbose = FALSE)

  res_default <- calculate_anaesthesia_type(
    anaes_dataset,
    phases = anaes_phases,
    ldas = anaes_ldas,
    MAR = anaes_mar,
    flowsheet = anaes_measurements,
    verbose = FALSE
  )
  res_windows <- calculate_anaesthesia_type(
    anaes_dataset,
    ldas = anaes_ldas,
    MAR = anaes_mar,
    flowsheet = anaes_measurements,
    windows = windows,
    verbose = FALSE
  )

  expect_equal(res_windows, res_default)
})

test_that("calculate_anaesthesia_type() matches reference output on parity cases", {
  ref <- readRDS(testthat::test_path("fixtures", "anaesthesia_reference.rds"))
  res <- calculate_anaesthesia_type(
    anaes_dataset,
    phases = anaes_phases,
    ldas = anaes_ldas,
    MAR = anaes_mar,
    flowsheet = anaes_measurements,
    verbose = FALSE
  )

  parity_csns <- c(1, 2, 6, 8, 9, 10, 11, 12)
  ref_sub <- ref[match(as.character(parity_csns), as.character(ref$anaesthesia_csn)), ]
  res_sub <- res[match(parity_csns, res$anaesthesia_csn), ]

  cols <- c(
    "anaesthesia_type_IMPACT",
    "anaesthesia_maintenance_IMPACT",
    "general_airway_technique_IMPACT",
    "neuraxial_technique_IMPACT",
    "pnb_technique_IMPACT",
    "spinal_GA_conversion"
  )
  for (col in cols) {
    expect_equal(as.character(res_sub[[col]]), as.character(ref_sub[[col]]))
  }
})

test_that("calculate_anaesthesia_type() reports a missing table, but passes other errors on", {
  expect_error(
    calculate_anaesthesia_type(anaes_dataset, phases = anaes_phases, ldas = no_such_table,
                               MAR = anaes_mar, flowsheet = anaes_measurements, verbose = FALSE),
    "Could not find"
  )
  err <- expect_error(
    calculate_anaesthesia_type(anaes_dataset, phases = anaes_phases, ldas = anaes_ldas,
                               MAR = stop("bad MAR query"), flowsheet = anaes_measurements,
                               verbose = FALSE),
    "bad MAR query"
  )
  expect_false(grepl("Could not find", conditionMessage(err)))
})
