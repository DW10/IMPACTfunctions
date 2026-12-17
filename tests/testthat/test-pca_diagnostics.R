# Tests for the pca_diagnostics() helpers and app on made-up flowsheet rows
# shaped like the output of fetch_pca_data().

diag_rows <- function(csn, epic_id, values, start = as.POSIXct("2024-01-01 08:00:00", tz = "UTC")) {
  lookup <- dictionary_flowsheet_pca %>%
    filter(flowsheet_row_epic_id == epic_id) %>%
    slice(1) %>%
    mutate(multiplier = as.numeric(stringr::str_extract(concentration, "[0-9,.]+")),
           multiplier = if_else(stringr::str_detect(concentration, "mcg"), multiplier / 1000, multiplier))
  times <- start + lubridate::hours(seq_along(values) - 1)
  tibble::tibble(admission_csn = csn,
                 flowsheet_row_epic_id = epic_id,
                 first_documented_date = times,
                 recorded_date = times,
                 value = values) %>%
    left_join(lookup, by = "flowsheet_row_epic_id")
}

# 1001: morphine PCA (1 mg/ml, 2 mg bolus) with a pump reset after 6 hours.
# 1002: fentanyl PCA (20 mcg bolus) plus fentanyl NCA.
# 1003: oxycodone NCA only.
diag_doses <- c(1:6, 1:4)
diag_out <- suppressMessages(proccess_pca_data(bind_rows(
  diag_rows(1001, 3040104590, diag_doses),
  diag_rows(1001, 3040104592, diag_doses * 2),
  diag_rows(1002, 3040104546, 1:10),
  diag_rows(1002, 3040104548, (1:10) * 20),
  diag_rows(1002, 4081220005, rep(20, 10)),
  diag_rows(1003, 4081220009, rep(1, 10))
), diagnostics = TRUE, verbose = FALSE))
diag <- pca_diag_prepare(diag_out)

test_that("diagnostics list is named and keeps its old positions", {
  expect_named(diag_out, c("flowsheet", "result", "nca"))
  expect_true("cumulative_value" %in% names(diag_out[[1]]))
  expect_true("binned_value" %in% names(diag_out[[2]]))
})

test_that("admissions with NCA rows only are listed", {
  expect_equal(diag$csn_list, c("1001", "1002", "1003"))
})

test_that("a two-element list from older versions still works", {
  old <- pca_diag_prepare(unname(diag_out[1:2]))
  expect_equal(old$csn_list, c("1001", "1002", "1003"))
  expect_null(old$nca)
})

test_that("large numeric CSNs are not shown in scientific notation", {
  expect_equal(pca_diag_csn_chr(c(1e15, 123456789012)), c("1000000000000000", "123456789012"))
})

test_that("drug summary gives route, concentration, bolus and totals", {
  morphine <- pca_diag_drug_summary(pca_diag_subset(diag, "1001"))
  expect_equal(morphine$Drug, "morphine sulfate")
  expect_equal(morphine$Concentration, "1mg/ml")
  expect_equal(morphine$`PCA bolus`, "2 mg")
  expect_equal(morphine$Total, "20 mg")

  fentanyl <- pca_diag_drug_summary(pca_diag_subset(diag, "1002"))
  expect_setequal(fentanyl$Delivery, c("PCA", "NCA"))
  pca <- fentanyl[fentanyl$Delivery == "PCA", ]
  expect_equal(pca$`PCA bolus`, "0.02 mg (20 mcg)")
  expect_equal(pca$Concentration, "20mcg/ml")
  nca <- fentanyl[fentanyl$Delivery == "NCA", ]
  expect_true(is.na(nca$`PCA bolus`))
  expect_false(is.na(nca$Concentration))

  oxy <- pca_diag_drug_summary(pca_diag_subset(diag, "1003"))
  expect_equal(oxy$Delivery, "NCA")
  expect_equal(oxy$Total, "10 mg")
})

test_that("flowsheet summary counts readings and resets", {
  fs <- pca_diag_flowsheet_summary(pca_diag_subset(diag, "1001"))
  expect_equal(fs$Flowsheet, c("Doses given (count)", "mg given (mg)"))
  expect_equal(fs$Readings, c(10, 10))
  expect_equal(fs$`Resets flagged`, c(1, 1))
  expect_named(pca_diag_flowsheet_summary(pca_diag_subset(diag, "1003")), "Note")
})

test_that("plots build for PCA, mixed and NCA-only admissions", {
  for (csn in diag$csn_list) {
    p <- pca_diag_plot(pca_diag_subset(diag, csn), csn)
    expect_no_error(suppressMessages(print(p)))
  }
  empty <- pca_diag_plot(pca_diag_subset(diag, "nope"), "nope")
  expect_s3_class(empty, "ggplot")
})

test_that("searching for a CSN snaps to it and Prev/Next stay in range", {
  shiny::testServer(pca_diag_app(diag), {
    expect_equal(i(), 1)
    session$setInputs(csn = "1003")
    expect_equal(i(), 3)
    session$setInputs(inc = 1)
    expect_equal(i(), 3)
    session$setInputs(dec = 1)
    expect_equal(i(), 2)
    session$setInputs(csn = "not a csn")
    expect_equal(i(), 2)
  })
})
