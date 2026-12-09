# Tests for calculate_anaesthesia_windows() and calculate_anaesthesia_*_evidence()
# in R/calculate_anaesthesia_evidence.R (plus is_mechanical_vent_mode() in
# R/helper_functions.R).

row_for <- function(df, csn) df[df$anaesthesia_csn == csn, ]

test_that("calculate_anaesthesia_windows() builds expected windows for all 15 cases", {
  windows <- calculate_anaesthesia_windows(anaes_dataset, phases = anaes_phases, verbose = FALSE)

  expect_equal(nrow(windows), 15)
  expect_true(all(windows$anaesthesia_window_start == as.POSIXct("2026-01-05 07:50", tz = "UTC")))
  expect_true(all(windows$anaesthesia_window_end == as.POSIXct("2026-01-05 10:15", tz = "UTC")))
  expect_true(all(windows$procedure_window_start == as.POSIXct("2026-01-05 08:30", tz = "UTC")))
  expect_true(all(windows$procedure_window_end == as.POSIXct("2026-01-05 10:00", tz = "UTC")))
})

test_that("calculate_anaesthesia_windows() errors when a required phases column is missing", {
  phases_missing <- dplyr::select(anaes_phases_tbl, -sedation)

  expect_error(
    calculate_anaesthesia_windows(anaes_dataset, phases = phases_missing, verbose = FALSE),
    "sedation"
  )
})

test_that("calculate_anaesthesia_airway_evidence() flags LDA devices and epidural catheters", {
  windows <- calculate_anaesthesia_windows(anaes_dataset, phases = anaes_phases, verbose = FALSE)
  res <- calculate_anaesthesia_airway_evidence(windows, ldas = anaes_ldas, verbose = FALSE)

  expect_true(row_for(res, 1)$lda_has_ETT)
  expect_true(row_for(res, 2)$lda_has_SAD)
  expect_true(row_for(res, 11)$has_tracheostomy)
  expect_true(row_for(res, 12)$lda_has_epidural)

  r3 <- row_for(res, 3)
  expect_false(r3$lda_has_ETT)
  expect_false(r3$lda_has_SAD)
  expect_false(r3$has_tracheostomy)
  expect_false(r3$lda_has_epidural)
})

test_that("MAR and flowsheet evidence functions error when dataset lacks window columns", {
  expect_error(
    calculate_anaesthesia_regional_evidence(anaes_dataset, MAR = anaes_mar, verbose = FALSE),
    "calculate_anaesthesia_windows"
  )
  expect_error(
    calculate_anaesthesia_ventilation_evidence(anaes_dataset, flowsheet = anaes_measurements, verbose = FALSE),
    "calculate_anaesthesia_windows"
  )
})

test_that("calculate_anaesthesia_regional_evidence() detects spinals, PNBs, back-fill and opioid spinals", {
  windows <- calculate_anaesthesia_windows(anaes_dataset, phases = anaes_phases, verbose = FALSE)
  res <- calculate_anaesthesia_regional_evidence(windows, MAR = anaes_mar, verbose = FALSE)

  r3 <- row_for(res, 3)
  expect_true(r3$mar_has_spinal)
  expect_true(r3$first_spinal_admin_ts == as.POSIXct("2026-01-05 07:58", tz = "UTC"))

  expect_true(row_for(res, 6)$mar_has_pnb)
  expect_true(row_for(res, 10)$mar_has_spinal)
  expect_false(row_for(res, 8)$mar_has_spinal)
  expect_false(row_for(res, 9)$mar_has_spinal)

  r14 <- row_for(res, 14)
  expect_true(r14$mar_has_spinal)
  expect_true(is.na(r14$first_spinal_admin_ts))
})

test_that("calculate_anaesthesia_infusion_evidence() detects infusions, Rate Verify, Stopped and TCI", {
  windows <- calculate_anaesthesia_windows(anaes_dataset, phases = anaes_phases, verbose = FALSE)
  res <- calculate_anaesthesia_infusion_evidence(windows, MAR = anaes_mar, verbose = FALSE)

  r2 <- row_for(res, 2)
  expect_true(r2$mar_has_propofol_infusion)
  expect_true(r2$first_propofol_iv_ts == as.POSIXct("2026-01-05 08:05", tz = "UTC"))

  expect_true(row_for(res, 4)$mar_has_propofol_infusion)
  expect_false(row_for(res, 15)$mar_has_propofol_infusion)
  expect_true(row_for(res, 13)$mar_has_tci_propofol)

  res_stopped <- calculate_anaesthesia_infusion_evidence(
    windows, MAR = anaes_mar, infusion_actions = c("Stopped"), verbose = FALSE
  )
  expect_true(row_for(res_stopped, 15)$mar_has_propofol_infusion)
})

test_that("calculate_anaesthesia_nmb_evidence() detects generic and branded NMBs", {
  windows <- calculate_anaesthesia_windows(anaes_dataset, phases = anaes_phases, verbose = FALSE)
  res <- calculate_anaesthesia_nmb_evidence(windows, MAR = anaes_mar, verbose = FALSE)

  for (csn in c(1, 5, 11, 13, 14, 15)) {
    expect_true(row_for(res, csn)$has_nmb)
  }
  for (csn in c(2, 3, 4, 6, 7)) {
    expect_false(row_for(res, csn)$has_nmb)
  }

  expect_true(row_for(res, 5)$first_nmb_ts == as.POSIXct("2026-01-05 09:15", tz = "UTC"))
})

test_that("calculate_anaesthesia_ventilation_evidence() detects mechanical ventilation and tidal volume threshold", {
  windows <- calculate_anaesthesia_windows(anaes_dataset, phases = anaes_phases, verbose = FALSE)
  res <- calculate_anaesthesia_ventilation_evidence(windows, flowsheet = anaes_measurements, verbose = FALSE)

  for (csn in c(1, 2, 5, 6)) {
    expect_true(row_for(res, csn)$has_mechanical_ventilation_support)
  }
  expect_false(row_for(res, 3)$has_mechanical_ventilation_support)
  expect_false(row_for(res, 4)$has_mechanical_ventilation_support)

  res_high_tv <- calculate_anaesthesia_ventilation_evidence(
    windows, flowsheet = anaes_measurements, tidal_volume_ml = 500, verbose = FALSE
  )
  expect_false(row_for(res_high_tv, 2)$has_mechanical_ventilation_support)
})

test_that("calculate_anaesthesia_volatile_evidence() detects sustained volatile agents and gap rules", {
  windows <- calculate_anaesthesia_windows(anaes_dataset, phases = anaes_phases, verbose = FALSE)
  res <- calculate_anaesthesia_volatile_evidence(windows, flowsheet = anaes_measurements, verbose = FALSE)

  r1 <- row_for(res, 1)
  expect_true(r1$volatile_maintained)
  expect_equal(r1$volatile_agent_detected, "sevoflurane")

  expect_false(row_for(res, 7)$volatile_maintained)
  expect_equal(row_for(res, 13)$volatile_agent_detected, "multiple")

  r2 <- row_for(res, 2)
  expect_false(r2$volatile_maintained)
  expect_true(is.na(r2$volatile_agent_detected))
  expect_equal(r2$volatile_max_sustained_mins, 0)

  res_inf <- calculate_anaesthesia_volatile_evidence(
    windows, flowsheet = anaes_measurements, max_gap_min = Inf, verbose = FALSE
  )
  expect_true(row_for(res_inf, 7)$volatile_maintained)
})

test_that("calculate_anaesthesia_tci_evidence() detects TCI combo flowsheet with trailing space", {
  windows <- calculate_anaesthesia_windows(anaes_dataset, phases = anaes_phases, verbose = FALSE)
  res <- calculate_anaesthesia_tci_evidence(windows, flowsheet = anaes_measurements, verbose = FALSE)

  expect_true(row_for(res, 12)$flowsheet_has_tci_combo)
  expect_false(any(res$flowsheet_has_tci_combo[res$anaesthesia_csn != 12]))
})

test_that("is_mechanical_vent_mode() classifies compound and empty vent mode tokens", {
  spontaneous_tokens <- anaesthesia_lookup_values(dictionary_anaesthesia_type, "spontaneous_vent_token")

  expect_equal(
    is_mechanical_vent_mode(c("VCV", "SV;Optiflow", ";", "", "VCV;SV", NA), spontaneous_tokens),
    c(TRUE, FALSE, FALSE, FALSE, TRUE, FALSE)
  )
})

test_that("flowsheet questions are matched ignoring case and surrounding spaces", {
  windows <- calculate_anaesthesia_windows(anaes_dataset, phases = anaes_phases, verbose = FALSE)
  measurements <- anaes_measurements_tbl %>%
    dplyr::mutate(flowsheet_question_name = dplyr::case_when(
      flowsheet_question_name == "Vent Mode" ~ " vent mode",
      flowsheet_question_name == "Expired Sevoflurane" ~ "EXPIRED SEVOFLURANE",
      .default = flowsheet_question_name
    )) %>%
    arrow::arrow_table()

  vent <- calculate_anaesthesia_ventilation_evidence(windows, flowsheet = measurements, verbose = FALSE)
  volatile <- calculate_anaesthesia_volatile_evidence(windows, flowsheet = measurements, verbose = FALSE)

  expect_true(row_for(vent, 1)$has_mechanical_ventilation_support)
  expect_true(row_for(vent, 6)$has_mechanical_ventilation_support)
  expect_true(row_for(volatile, 1)$volatile_maintained)
})

test_that("intravenous route values come from lookup", {
  windows <- calculate_anaesthesia_windows(anaes_dataset, phases = anaes_phases, verbose = FALSE)
  mar <- anaes_mar_tbl %>%
    dplyr::mutate(administration_route = dplyr::if_else(administration_route == "Intravenous", "IV", administration_route)) %>%
    arrow::arrow_table()

  default_lookup <- calculate_anaesthesia_nmb_evidence(windows, MAR = mar, verbose = FALSE)
  expect_false(row_for(default_lookup, 1)$has_nmb)

  lookup <- dplyr::bind_rows(
    dictionary_anaesthesia_type,
    tibble::tibble(category = "iv_route", group = "intravenous", value = "IV", match = "exact")
  )
  nmb <- calculate_anaesthesia_nmb_evidence(windows, MAR = mar, lookup = lookup, verbose = FALSE)
  infusion <- calculate_anaesthesia_infusion_evidence(windows, MAR = mar, lookup = lookup, verbose = FALSE)
  expect_true(row_for(nmb, 1)$has_nmb)
  expect_true(row_for(infusion, 2)$mar_has_propofol_infusion)
})

test_that("succinylated gelatin is not a neuromuscular blocker", {
  windows <- calculate_anaesthesia_windows(anaes_dataset, phases = anaes_phases, verbose = FALSE)
  mar <- dplyr::bind_rows(
    anaes_mar_tbl,
    anaes_mar_row(3, "Intravenous", "succinylated gelatin", "08:20", medication = "Gelofusine 4% infusion"),
    anaes_mar_row(4, "Intravenous", NA_character_, "08:20", medication = "succinylcholine chloride 100mg")
  ) %>% arrow::arrow_table()

  res <- calculate_anaesthesia_nmb_evidence(windows, MAR = mar, verbose = FALSE)
  expect_false(row_for(res, 3)$has_nmb)
  expect_true(row_for(res, 4)$has_nmb)
})

test_that("isolated ventilation readings far apart are not sustained ventilation", {
  windows <- calculate_anaesthesia_windows(anaes_dataset, phases = anaes_phases, verbose = FALSE)
  measurements <- dplyr::bind_rows(
    anaes_measurements_tbl,
    anaes_fs_series(7, "Vent Mode", "08:30", "08:30", 5, "PSV"),
    anaes_fs_series(7, "Vent Mode", "09:50", "09:50", 5, "PSV")
  ) %>% arrow::arrow_table()

  res <- calculate_anaesthesia_ventilation_evidence(windows, flowsheet = measurements, verbose = FALSE)
  expect_true(row_for(res, 7)$has_mechanical_ventilation)
  expect_false(row_for(res, 7)$has_mechanical_ventilation_support)

  res_inf <- calculate_anaesthesia_ventilation_evidence(windows, flowsheet = measurements,
                                                        max_gap_min = Inf, verbose = FALSE)
  expect_true(row_for(res_inf, 7)$has_mechanical_ventilation_support)
})

test_that("calculate_anaesthesia_windows() works without the optional room-entry columns", {
  phases <- dplyr::select(anaes_phases_tbl, -in_anaesthetic_room, -patient_sent_to_theatres)
  windows <- calculate_anaesthesia_windows(anaes_dataset, phases = phases, verbose = FALSE)

  expect_equal(nrow(windows), 15)
  # Without in_anaesthetic_room the window opens at anaesthesia_start
  expect_true(all(windows$anaesthesia_window_start == as.POSIXct("2026-01-05 08:00", tz = "UTC")))
})

test_that("volatile evidence rejects unknown lookup channels and lookup errors name the category", {
  windows <- calculate_anaesthesia_windows(anaes_dataset, phases = anaes_phases, verbose = FALSE)
  lookup <- dplyr::bind_rows(
    dictionary_anaesthesia_type,
    tibble::tibble(category = "volatile_flowsheet", group = "sevo_fi", value = "Inspired Sevoflurane", match = "exact")
  )
  expect_error(
    calculate_anaesthesia_volatile_evidence(windows, flowsheet = anaes_measurements, lookup = lookup, verbose = FALSE),
    "sevo_fi"
  )
  expect_error(anaesthesia_lookup_values(dictionary_anaesthesia_type, "no_such_category"), "no_such_category")
})
