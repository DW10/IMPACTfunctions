`%||%` <- function(a, b) if (is.null(a)) b else a

#' HELPER FUNCTION - safe_floor_step
#'
#' Parent function - `clean_pca_data()`
#'
#' Floors a number to a step size (e.g., 0.5 mg increments).
# The +1e-9 avoids edge rounding issues where x is very close to an exact boundary.
#'
#' @param x Value
#' @param step Step size
#'
safe_floor_step <- function(x, step) {
  ifelse(is.na(x), NA_real_, floor((x + 1e-9) / step) * step)
}

#' HELPER FUNCTION - floor_step_by_med
#'
#' Parent function - `clean_pca_data()`
#'
#' Floors the per-press bolus dose to plausible step sizes:
#'   fentanyl: 10 mcg increments
#'   morphine/oxycodone: 0.5 mg increments
#'
#' @param x value
#' @param med medication
#'
floor_step_by_med <- function(x, med) {
  m <- tolower(med %||% "")
  step <- ifelse(grepl("fentanyl", m), 10, 0.5)
  safe_floor_step(x, step)
}

#' HELPER FUNCTION - upper_bg_rate_by_med
#'
#' Parent function - `clean_pca_data()`
#'
#' Upper bound for background mass rate:
#'    fentanyl: 40 mcg/hr
#'    others:   2 mg/hr
#'
#' @param med medication
#'
upper_bg_rate_by_med <- function(med) {
  if (grepl("fentanyl", tolower(med))) 40 else 2
}

#' HELPER FUNCTION - nearest_half_ml
#'
#' Parent function - `clean_pca_data()`
#'
#' Snaps a rate to nearest 0.5 mL/hr (because most pumps are set in half-ml steps).
#' @param x value
#'
nearest_half_ml <- function(x) {
  ifelse(is.na(x), NA_real_, round(x / 0.5) * 0.5)
}

#' HELPER FUNCTION - bg_pref_penalty
#'
#' Parent function - `clean_pca_data()`
#'
#' Penalizes background rates away from the most common settings (0, 0.5, 1.0 mL/hr), used as a soft tie-breaker in grid search.
#'
#' @param mlhr ratein ml/hr
bg_pref_penalty <- function(mlhr) {
  prefs <- c(0, 0.5, 1.0)
  ifelse(is.na(mlhr), Inf,
         pmin(abs(mlhr - prefs[1]), abs(mlhr - prefs[2]), abs(mlhr - prefs[3])))
}


#' HELPER FUNCTION - has_half_mg_evidence
#'
#' Parent function - `clean_pca_data()`
#'
#' Evidence test for whether 0.5mg bolus is plausible for mg-drugs: If multiple intervals show dose/press ~0.5mg, allow 0.5 in candidate bolus set.
#'
#' @param press_vec vector of presses
#' @param dose_vec vector of doses
has_half_mg_evidence <- function(press_vec, dose_vec) {
  ok <- which(is.finite(press_vec) & press_vec > 0 & is.finite(dose_vec) & dose_vec > 0)
  if (length(ok) < 2) return(FALSE)
  r <- dose_vec[ok] / press_vec[ok]
  sum(r >= 0.45 & r <= 0.55) >= 2 && mean(r >= 0.45 & r <= 0.55) >= 0.5
}

#' HELPER FUNCTION - sum_distinct
#'
#' Parent function - `clean_pca_data()`
#'
#' Helper: sum unique values (rounded) to avoid duplicate charting artifacts. Used for dose_administered and volume_administered where multiple lines may exist.
#'
#' @param x vector of presses
#' @param tol vector of doses
sum_distinct <- function(x, tol = 1e-6) {
  x <- x[is.finite(x)]
  if (!length(x)) return(NA_real_)
  ux <- unique(round(x, 6))
  if (length(ux) == 1) ux[1] else sum(ux)
}


#' HELPER FUNCTION - anaesthesia_case_keys
#'
#' Parent function - `calculate_anaesthesia_type()`
#'
#' The columns that identify a single case across the IMPACT tables.
#'
anaesthesia_case_keys <- function() {
  c("mrn", "admission_csn", "anaesthesia_csn")
}

#' HELPER FUNCTION - anaesthesia_coerce_keys
#'
#' Parent function - `calculate_anaesthesia_type()`
#'
#' Gives the case keys one type across tables (`mrn` character, CSNs double),
#' so joins work when a table stores a CSN as `int32` (see issue #31). Works on
#' arrow queries and data frames.
#'
#' @param df A data frame or arrow query.
anaesthesia_coerce_keys <- function(df) {
  df %>%
    mutate(across(any_of("mrn"), as.character),
           across(any_of(c("admission_csn", "anaesthesia_csn")), as.numeric))
}

#' HELPER FUNCTION - anaesthesia_normalise
#'
#' Parent function - `calculate_anaesthesia_type()`
#'
#' Trims and lower-cases strings (`NA` becomes `""`) for exact matching.
#'
#' @param x Character vector.
anaesthesia_normalise <- function(x) {
  stringr::str_to_lower(stringr::str_trim(dplyr::coalesce(as.character(x), "")))
}

#' HELPER FUNCTION - anaesthesia_lookup_values
#'
#' Parent function - `calculate_anaesthesia_type()`
#'
#' Returns the values for a category (and optionally groups) of
#' `dictionary_anaesthesia_type`.
#'
#' @param lookup The lookup table, normally `dictionary_anaesthesia_type`.
#' @param category The `category` to return.
#' @param group Optional `group` value(s) to restrict to.
anaesthesia_lookup_values <- function(lookup, category, group = NULL) {
  rows <- lookup[lookup$category == category, , drop = FALSE]
  if (!is.null(group)) rows <- rows[rows$group %in% group, , drop = FALSE]
  if (nrow(rows) == 0) {
    group_text <- if (is.null(group)) "" else paste0(", group ", paste(group, collapse = "/"))
    cli::cli_abort("{.arg lookup} has no values for category {.val {category}}{group_text}.")
  }
  rows$value
}

#' HELPER FUNCTION - anaesthesia_lookup_regex
#'
#' Parent function - `calculate_anaesthesia_type()`
#'
#' Combines the lookup values of a category and group into one
#' case-insensitive regular expression.
#'
#' @inheritParams anaesthesia_lookup_values
anaesthesia_lookup_regex <- function(lookup, category, group = NULL) {
  stringr::regex(paste(anaesthesia_lookup_values(lookup, category, group), collapse = "|"),
                 ignore_case = TRUE)
}

#' HELPER FUNCTION - anaesthesia_first_time
#'
#' Parent function - `calculate_anaesthesia_type()`
#'
#' Earliest non-missing time, or `NA` (keeping the class and time zone) when
#' there is none. Avoids the `Inf` and warning from `min()` on an empty vector.
#'
#' @param x A `POSIXct` vector.
anaesthesia_first_time <- function(x) {
  if (all(is.na(x))) return(x[NA_integer_][1])
  min(x, na.rm = TRUE)
}

#' HELPER FUNCTION - anaesthesia_to_london
#'
#' Parent function - `calculate_anaesthesia_type()`
#'
#' Shows every `POSIXct` column in Europe/London time.
#'
#' @param df A data frame.
anaesthesia_to_london <- function(df) {
  df %>% mutate(across(where(~ inherits(.x, "POSIXct")), ~ lubridate::with_tz(.x, "Europe/London")))
}

#' HELPER FUNCTION - anaesthesia_cohort
#'
#' Parent function - `calculate_anaesthesia_type()`
#'
#' Checks `dataset` has the case keys (and any other `columns`), collects it,
#' and returns it with consistent key types.
#'
#' @param dataset The cohort, normally the output of `calculate_anaesthesia_windows()`.
#' @param columns Other columns `dataset` must have.
anaesthesia_cohort <- function(dataset, columns = character(0)) {
  if (missing(dataset) || is.null(dataset)) {
    cli::cli_abort("No {.arg dataset} provided.")
  }
  missing_cols <- setdiff(c(anaesthesia_case_keys(), columns), names(dataset))
  if (length(missing_cols)) {
    cli::cli_abort(c(
      "{.arg dataset} is missing the column{?s} {.val {missing_cols}}.",
      "i" = "Run {.fn calculate_anaesthesia_windows} first and pass its output as {.arg dataset}."
    ))
  }
  dataset %>% collect() %>% anaesthesia_coerce_keys()
}

#' HELPER FUNCTION - anaesthesia_join_flags
#'
#' Parent function - `calculate_anaesthesia_type()`
#'
#' Returns one row per case in `dataset` with the columns of `flags`. Logical
#' flags with no evidence become `FALSE`.
#'
#' @param dataset The cohort.
#' @param flags Per-case flags, keyed by the case keys.
anaesthesia_join_flags <- function(dataset, flags) {
  keys <- anaesthesia_case_keys()
  dataset %>%
    select(all_of(keys)) %>%
    distinct() %>%
    left_join(flags, by = keys) %>%
    mutate(across(where(is.logical), ~ coalesce(.x, FALSE)))
}

#' HELPER FUNCTION - prepare_anaesthesia_mar
#'
#' Parent function - `calculate_anaesthesia_type()`
#'
#' Reads the MAR rows used by the anaesthesia evidence functions: filters to
#' the cohort's admissions before collecting, trims and lower-cases the route
#' (`route_lc`), joins the drug name columns into `name_combined`, fills a
#' missing `anaesthesia_csn` when the admission has a single case, and keeps
#' rows inside the anaesthesia window. Returns its input unchanged if it has
#' already been prepared, so the wrapper only reads the MAR once.
#'
#' @param dataset Output of `calculate_anaesthesia_windows()`.
#' @param MAR The MAR, normally `HospitalMar`.
#' @param verbose Print messages.
prepare_anaesthesia_mar <- function(dataset, MAR, verbose = TRUE) {

  if (inherits(MAR, "anaesthesia_mar")) return(MAR)

  keys <- anaesthesia_case_keys()
  dataset <- anaesthesia_cohort(dataset, c("anaesthesia_window_start", "anaesthesia_window_end"))

  required <- c(keys, "administration_route", "administration_action",
                "pharmaceutical_class", "simple_generic_name", "administration_date_time")
  optional <- c("generic_name", "medication_name", "infusion_rate", "tci_model")
  missing_cols <- setdiff(required, names(MAR))
  if (length(missing_cols)) {
    cli::cli_abort("{.arg MAR} is missing the column{?s} {.val {missing_cols}}.")
  }

  cohort_admissions <- unique(stats::na.omit(dataset$admission_csn))

  mar <- MAR %>%
    select(all_of(required), any_of(optional)) %>%
    anaesthesia_coerce_keys() %>%
    filter(admission_csn %in% !!cohort_admissions) %>%
    collect()

  for (col in setdiff(c("generic_name", "medication_name", "tci_model"), names(mar))) mar[[col]] <- NA_character_
  if (!"infusion_rate" %in% names(mar)) mar$infusion_rate <- NA_real_

  # The MAR sometimes records a block with no anaesthesia_csn (ward rather than
  # theatre context). Fill it from the cohort when the admission has only one
  # case; multi-case admissions still need the MAR's own anaesthesia_csn.
  single_case_admissions <- dataset %>%
    distinct(mrn, admission_csn, anaesthesia_csn) %>%
    group_by(mrn, admission_csn) %>%
    filter(n() == 1L) %>%
    ungroup() %>%
    rename(anaesthesia_csn_fill = anaesthesia_csn)

  windows <- dataset %>% select(all_of(keys), anaesthesia_window_start, anaesthesia_window_end)

  mar <- mar %>%
    left_join(single_case_admissions, by = c("mrn", "admission_csn")) %>%
    mutate(anaesthesia_csn = coalesce(anaesthesia_csn, anaesthesia_csn_fill)) %>%
    select(-anaesthesia_csn_fill) %>%
    mutate(route_lc = anaesthesia_normalise(administration_route),
           name_combined = paste(coalesce(simple_generic_name, ""),
                                 coalesce(generic_name, ""),
                                 coalesce(medication_name, ""),
                                 sep = " | ")) %>%
    inner_join(windows, by = keys) %>%
    filter(administration_date_time >= anaesthesia_window_start,
           administration_date_time <= anaesthesia_window_end)

  n_no_window <- sum(is.na(dataset$anaesthesia_window_start) | is.na(dataset$anaesthesia_window_end))
  if (verbose && n_no_window > 0) {
    cli::cli_alert_warning("{n_no_window} case{?s} {?has/have} no anaesthesia window, so no MAR evidence is used for {?it/them}.")
  }

  class(mar) <- c("anaesthesia_mar", class(mar))
  mar
}

#' HELPER FUNCTION - prepare_anaesthesia_flowsheet
#'
#' Parent function - `calculate_anaesthesia_type()`
#'
#' Reads the flowsheet rows used by the anaesthesia evidence functions:
#' filters to the cohort's cases and the named questions before collecting
#' (matched after trimming and ignoring case), stores the trimmed, lower-cased
#' name as `question`, keeps `value` as character, and keeps
#' rows inside the procedure window. Measurements has no `mrn`, so it is joined
#' on `admission_csn` and `anaesthesia_csn`. Returns its input unchanged if it
#' has already been prepared.
#'
#' @param dataset Output of `calculate_anaesthesia_windows()`.
#' @param flowsheet The flowsheet, normally `Measurements`.
#' @param questions The `flowsheet_question_name` values to keep.
#' @param verbose Print messages.
prepare_anaesthesia_flowsheet <- function(dataset, flowsheet, questions, verbose = TRUE) {

  if (inherits(flowsheet, "anaesthesia_flowsheet")) {
    return(flowsheet %>% filter(question %in% anaesthesia_normalise(questions)))
  }

  keys <- anaesthesia_case_keys()
  dataset <- anaesthesia_cohort(dataset, c("procedure_window_start", "procedure_window_end"))

  required <- c("admission_csn", "anaesthesia_csn", "flowsheet_question_name", "recorded_date", "value")
  missing_cols <- setdiff(required, names(flowsheet))
  if (length(missing_cols)) {
    cli::cli_abort("{.arg flowsheet} is missing the column{?s} {.val {missing_cols}}.")
  }

  questions <- anaesthesia_normalise(questions)
  cohort_anaesthesia <- unique(stats::na.omit(dataset$anaesthesia_csn))

  cohort_flowsheet <- flowsheet %>%
    select(all_of(required)) %>%
    anaesthesia_coerce_keys() %>%
    filter(anaesthesia_csn %in% !!cohort_anaesthesia)

  # Match the charted names ignoring case and surrounding spaces, then filter
  # on the exact charted names so the filter still runs in arrow.
  charted_names <- cohort_flowsheet %>%
    distinct(flowsheet_question_name) %>%
    collect() %>%
    pull(flowsheet_question_name)
  question_names <- charted_names[anaesthesia_normalise(charted_names) %in% questions]

  fs <- cohort_flowsheet %>%
    filter(flowsheet_question_name %in% !!question_names) %>%
    collect() %>%
    mutate(question = anaesthesia_normalise(flowsheet_question_name),
           value = as.character(value))

  windows <- dataset %>% select(all_of(keys), procedure_window_start, procedure_window_end)

  fs <- fs %>%
    inner_join(windows, by = c("admission_csn", "anaesthesia_csn")) %>%
    filter(recorded_date >= procedure_window_start,
           recorded_date <= procedure_window_end)

  n_no_window <- sum(is.na(dataset$procedure_window_start) | is.na(dataset$procedure_window_end))
  if (verbose && n_no_window > 0) {
    cli::cli_alert_warning("{n_no_window} case{?s} {?has/have} no procedure window, so no flowsheet evidence is used for {?it/them}.")
  }

  class(fs) <- c("anaesthesia_flowsheet", class(fs))
  fs
}

#' HELPER FUNCTION - is_mechanical_vent_mode
#'
#' Parent function - `calculate_anaesthesia_ventilation_evidence()`
#'
#' `TRUE` when a "Vent Mode" value shows mechanical ventilation. Values can be
#' compound, separated by ";" (eg "VCV;SV"). A value is mechanical when it has
#' at least one non-empty token and any token is not a spontaneous / manual
#' token. Empty values (including ";") are not mechanical.
#'
#' @param x Character vector of "Vent Mode" values.
#' @param spontaneous_tokens Tokens that mean spontaneous or manual breathing.
is_mechanical_vent_mode <- function(x, spontaneous_tokens) {
  spontaneous_tokens <- toupper(stringr::str_trim(spontaneous_tokens))
  tokens <- strsplit(toupper(coalesce(as.character(x), "")), ";", fixed = TRUE)
  vapply(tokens, function(tk) {
    tk <- stringr::str_trim(tk)
    tk <- tk[tk != ""]
    length(tk) > 0L && !all(tk %in% spontaneous_tokens)
  }, logical(1))
}

#' HELPER FUNCTION - anaesthesia_sustained_minutes
#'
#' Parent function - `calculate_anaesthesia_volatile_evidence()`
#'
#' For each case and channel, the longest run of consecutive readings above
#' the channel's threshold, in minutes from the run's first to last reading. A
#' run ends at a reading at or below threshold, or when the gap between two
#' readings is more than `max_gap_min`. A single reading scores 0.
#'
#' @param readings Rows with the case keys, `channel`, `recorded_date`,
#'   `value_num` and `threshold`.
#' @param max_gap_min Largest gap (minutes) allowed inside a run.
anaesthesia_sustained_minutes <- function(readings, max_gap_min) {
  keys <- anaesthesia_case_keys()
  readings %>%
    # Collapse readings at the same time to their highest value, so the result
    # does not depend on row order
    group_by(across(all_of(c(keys, "channel", "recorded_date")))) %>%
    summarise(value_num = max(value_num), threshold = first(threshold), .groups = "drop") %>%
    arrange(across(all_of(c(keys, "channel"))), recorded_date) %>%
    group_by(across(all_of(c(keys, "channel")))) %>%
    mutate(.above = value_num > threshold,
           .gap = as.numeric(difftime(recorded_date, lag(recorded_date), units = "mins")),
           .new_run = is.na(lag(.above)) | .above != lag(.above) |
             (!is.na(.gap) & .gap > max_gap_min),
           .run_id = cumsum(.new_run)) %>%
    group_by(across(all_of(c(keys, "channel", ".run_id")))) %>%
    summarise(.above = first(.above),
              .run_mins = as.numeric(difftime(max(recorded_date), min(recorded_date), units = "mins")),
              .groups = "drop") %>%
    filter(.above) %>%
    group_by(across(all_of(c(keys, "channel")))) %>%
    summarise(max_sustained_mins = max(.run_mins), .groups = "drop")
}
