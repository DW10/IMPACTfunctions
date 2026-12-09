#' Calculate anaesthesia evidence windows
#'
#' @description
#' Builds the time windows that the other `calculate_anaesthesia_*()` functions
#' search for evidence of the anaesthetic technique, along with the `Phases`
#' timestamps and flags they use. Run this first and pass its output as
#' `dataset` to the evidence functions.
#'
#' Two consensus times come from [calculate_procedure_times()]:
#' * **Anaesthesia start and end** (`start_time_anaesthesia`,
#'   `end_time_anaesthesia`) from `anaesthesia_start_columns` and
#'   `anaesthesia_end_columns`. With the defaults this runs from the patient
#'   being sent for to the end of induction (anaesthesia ready / into theatre).
#' * **Procedure start and end** (`start_time_procedure`, `end_time_procedure`)
#'   from `procedure_start_columns` and `procedure_end_columns`.
#'
#' These give two evidence windows:
#' * **Anaesthesia window**, used for the MAR (regional blocks, infusions, TCI,
#'   neuromuscular blockers). It opens at the earliest of
#'   `start_time_anaesthesia`, `in_anaesthetic_room`, `patient_in_room`,
#'   `block_performed` and `induction`, because a spinal is often charted
#'   before the anaesthesia start button is pressed. It closes at the later of
#'   `end_time_procedure` and `anaesthesia_end`, so infusions running to the
#'   end of the case are included.
#' * **Procedure window**, used for flowsheets (ventilation, volatile, TCI
#'   flowsheets): `start_time_procedure` to `end_time_procedure`.
#'
#' @param dataset The study cohort. Must contain `mrn`, `admission_csn` and
#'   `anaesthesia_csn`.
#' @param phases The surgical phases table. Defaults to `Phases`.
#' @param anaesthesia_start_columns,anaesthesia_end_columns Columns of `phases`
#'   passed to [calculate_procedure_times()] as `start_time_columns` and
#'   `end_time_columns` for the anaesthesia start and end.
#' @param procedure_start_columns,procedure_end_columns Columns of `phases`
#'   passed to [calculate_procedure_times()] for the procedure start and end.
#'   The defaults are that function's defaults.
#' @param start_width_limit,end_width_limit Passed to
#'   [calculate_procedure_times()].
#' @param verbose Print the steps as the function runs.
#'
#' @return A tibble with one row per case: the case keys, the four consensus
#'   times, `anaesthesia_window_start`, `anaesthesia_window_end`,
#'   `procedure_window_start`, `procedure_window_end`, the `Phases` timestamps
#'   `induction`, `intubation`, `sad_inserted`, `block_performed`, `sedation`,
#'   `procedure_start`, `procedure_end`, and the flags `phases_has_ETT`,
#'   `phases_has_SAD`, `phases_has_block_umbrella` and
#'   `phases_has_sedation_signal` (the timestamp is documented).
#'
#' @family anaesthesia type
#' @export
#'
#' @examples
#' \dontrun{
#' windows <- calculate_anaesthesia_windows(dataset, phases = Phases)
#' }
calculate_anaesthesia_windows <- function(dataset,
                                          phases = Phases,
                                          anaesthesia_start_columns = c("patient_sent_to_theatres", "in_anaesthetic_room", "anaesthesia_start"),
                                          anaesthesia_end_columns = c("anaesthesia_ready", "patient_in_room"),
                                          procedure_start_columns = c("anaesthesia_start", "anaesthesia_ready", "patient_in_room", "procedure_start"),
                                          procedure_end_columns = c("procedure_end", "patient_out_of_room", "anaesthesia_end", "in_recovery"),
                                          start_width_limit = 90,
                                          end_width_limit = 60,
                                          verbose = TRUE) {

  keys <- anaesthesia_case_keys()

  if (verbose) cli::cli_progress_step("Building anaesthesia and procedure windows")

  cohort <- anaesthesia_cohort(dataset) %>%
    select(all_of(keys)) %>%
    distinct()

  evidence_columns <- c("induction", "intubation", "sad_inserted", "block_performed",
                        "sedation", "procedure_start", "procedure_end", "anaesthesia_end")
  widen_columns <- c("in_anaesthetic_room", "patient_in_room", "block_performed", "induction")

  # Room-entry columns are not recorded at every site. Drop them from the
  # start / end columns when absent, as long as each set keeps a column.
  optional_columns <- c("patient_sent_to_theatres", "in_anaesthetic_room", "patient_in_room")
  absent_optional <- setdiff(optional_columns, names(phases))
  if (length(absent_optional)) {
    if (verbose) cli::cli_alert_warning("{.arg phases} has no {.val {absent_optional}} column{?s}; building the windows without {?it/them}.")
    drop_absent <- function(cols, arg) {
      kept <- setdiff(cols, absent_optional)
      if (!length(kept)) cli::cli_abort("None of the {.arg {arg}} columns are in {.arg phases}.")
      kept
    }
    anaesthesia_start_columns <- drop_absent(anaesthesia_start_columns, "anaesthesia_start_columns")
    anaesthesia_end_columns <- drop_absent(anaesthesia_end_columns, "anaesthesia_end_columns")
    procedure_start_columns <- drop_absent(procedure_start_columns, "procedure_start_columns")
    procedure_end_columns <- drop_absent(procedure_end_columns, "procedure_end_columns")
  }

  required <- unique(c(keys, anaesthesia_start_columns, anaesthesia_end_columns,
                       procedure_start_columns, procedure_end_columns, evidence_columns))
  missing_cols <- setdiff(required, names(phases))
  if (length(missing_cols)) {
    cli::cli_abort("{.arg phases} is missing the column{?s} {.val {missing_cols}}.")
  }

  phases <- phases %>%
    anaesthesia_coerce_keys() %>%
    filter(anaesthesia_csn %in% !!unique(stats::na.omit(cohort$anaesthesia_csn)))

  # Rows with no timestamps make min()/max() in calculate_procedure_times()
  # warn; those cases are returned with NA times.
  times <- function(start_cols, end_cols, suffix) {
    suppressWarnings(calculate_procedure_times(
      cohort,
      phases = phases,
      start_time_columns = start_cols,
      start_width_limit = start_width_limit,
      end_time_columns = end_cols,
      end_width_limit = end_width_limit,
      time_column_suffix = suffix,
      diagnostics = FALSE,
      verbose = FALSE
    )) %>%
      anaesthesia_coerce_keys() %>%
      distinct(across(all_of(keys)), .keep_all = TRUE)
  }
  anaesthesia_times <- times(anaesthesia_start_columns, anaesthesia_end_columns, "anaesthesia")
  procedure_times <- times(procedure_start_columns, procedure_end_columns, "procedure")

  phase_rows <- phases %>%
    select(all_of(unique(c(keys, evidence_columns, intersect(widen_columns, names(phases)))))) %>%
    collect()

  n_duplicated <- sum(duplicated(phase_rows[keys]))
  if (verbose && n_duplicated > 0) {
    cli::cli_alert_warning("{.arg phases} has {n_duplicated} duplicate case row{?s}. Using the first row for each case.")
  }
  phase_rows <- phase_rows %>% distinct(across(all_of(keys)), .keep_all = TRUE)

  windows <- cohort %>%
    left_join(phase_rows, by = keys) %>%
    left_join(anaesthesia_times, by = keys) %>%
    left_join(procedure_times, by = keys)

  widen <- intersect(widen_columns, names(windows))
  windows$anaesthesia_window_start <- do.call(
    pmin, c(unname(as.list(windows[c("start_time_anaesthesia", widen)])), na.rm = TRUE))
  windows$anaesthesia_window_end <- pmax(windows$end_time_procedure, windows$anaesthesia_end, na.rm = TRUE)

  windows <- windows %>%
    mutate(procedure_window_start = start_time_procedure,
           procedure_window_end = end_time_procedure,
           phases_has_ETT = !is.na(intubation),
           phases_has_SAD = !is.na(sad_inserted),
           phases_has_block_umbrella = !is.na(block_performed),
           phases_has_sedation_signal = !is.na(sedation)) %>%
    select(all_of(keys),
           start_time_anaesthesia, end_time_anaesthesia,
           start_time_procedure, end_time_procedure,
           anaesthesia_window_start, anaesthesia_window_end,
           procedure_window_start, procedure_window_end,
           induction, intubation, sad_inserted, block_performed, sedation,
           procedure_start, procedure_end,
           phases_has_ETT, phases_has_SAD, phases_has_block_umbrella,
           phases_has_sedation_signal)

  if (verbose) {
    n_missing <- sum(is.na(windows$anaesthesia_window_start) | is.na(windows$anaesthesia_window_end))
    if (n_missing > 0) cli::cli_alert_warning("{n_missing} of {nrow(windows)} case{?s} {?has/have} no complete anaesthesia window.")
    cli::cli_progress_done()
  }

  anaesthesia_to_london(windows)
}


#' Calculate airway evidence from LDAs
#'
#' @description
#' Flags, per case, the airway devices and epidural catheters documented in the
#' lines, drains and airways (`LDAs`) table: an endotracheal tube, a
#' supraglottic airway (an `"Airway"` LDA described as supraglottic), a
#' tracheostomy, and an epidural catheter. The patterns are in
#' [dictionary_anaesthesia_type] (`category == "lda"`).
#'
#' Airway documentation alone is not evidence of general anaesthesia; see
#' [calculate_anaesthesia_classification()].
#'
#' @param dataset Output of [calculate_anaesthesia_windows()].
#' @param ldas The LDAs table. Defaults to `LDAs`.
#' @param lookup Lookup values. Defaults to [dictionary_anaesthesia_type].
#' @param verbose Print the steps as the function runs.
#'
#' @return A tibble with one row per case: the case keys, `lda_has_ETT`,
#'   `lda_has_SAD`, `has_tracheostomy` and `lda_has_epidural`.
#'
#' @family anaesthesia type
#' @export
#'
#' @examples
#' \dontrun{
#' windows <- calculate_anaesthesia_windows(dataset)
#' calculate_anaesthesia_airway_evidence(windows, ldas = LDAs)
#' }
calculate_anaesthesia_airway_evidence <- function(dataset,
                                                  ldas = LDAs,
                                                  lookup = dictionary_anaesthesia_type,
                                                  verbose = TRUE) {

  keys <- anaesthesia_case_keys()
  if (verbose) cli::cli_progress_step("Reading airway evidence from {.arg ldas}")

  dataset <- anaesthesia_cohort(dataset)

  missing_cols <- setdiff(c(keys, "lda_type", "lda_description"), names(ldas))
  if (length(missing_cols)) {
    cli::cli_abort("{.arg ldas} is missing the column{?s} {.val {missing_cols}}.")
  }

  ett_pattern <- anaesthesia_lookup_regex(lookup, "lda", "ett")
  sad_pattern <- anaesthesia_lookup_regex(lookup, "lda", "sad")
  tracheostomy_pattern <- anaesthesia_lookup_regex(lookup, "lda", "tracheostomy")
  epidural_pattern <- anaesthesia_lookup_regex(lookup, "lda", "epidural_catheter")

  flags <- ldas %>%
    select(all_of(c(keys, "lda_type", "lda_description"))) %>%
    anaesthesia_coerce_keys() %>%
    filter(anaesthesia_csn %in% !!unique(stats::na.omit(dataset$anaesthesia_csn))) %>%
    collect() %>%
    group_by(across(all_of(keys))) %>%
    summarise(
      lda_has_ETT = any(str_detect(lda_type, ett_pattern), na.rm = TRUE),
      lda_has_SAD = any(anaesthesia_normalise(lda_type) == "airway" &
                          str_detect(lda_description, sad_pattern), na.rm = TRUE),
      has_tracheostomy = any(str_detect(lda_type, tracheostomy_pattern), na.rm = TRUE),
      lda_has_epidural = any(str_detect(lda_type, epidural_pattern), na.rm = TRUE),
      .groups = "drop"
    )

  anaesthesia_join_flags(dataset, flags)
}


#' Calculate regional anaesthesia evidence from the MAR
#'
#' @description
#' Flags, per case, spinal, epidural, caudal and peripheral nerve block
#' administrations in the anaesthesia window (see
#' [calculate_anaesthesia_windows()]). An administration counts when its route
#' is a regional route and the drug is a local anaesthetic or a neuraxial
#' opioid. Routes are matched after trimming and lower-casing; drug names are
#' matched against `simple_generic_name`, `generic_name` and
#' `medication_name` together, so branded products are found. The routes and
#' drugs are in [dictionary_anaesthesia_type] (`category` `"regional_route"`
#' and `"regional_drug"`).
#'
#' @param dataset Output of [calculate_anaesthesia_windows()].
#' @param MAR The MAR. Defaults to `HospitalMar`.
#' @inheritParams calculate_anaesthesia_airway_evidence
#'
#' @return A tibble with one row per case: the case keys, `mar_has_spinal`,
#'   `mar_has_epidural`, `mar_has_caudal`, `mar_has_pnb` and
#'   `first_spinal_admin_ts` (the first intrathecal local anaesthetic, used to
#'   detect conversion from spinal to GA; an intrathecal opioid alone, often
#'   given with a planned GA, is not used).
#'
#' @family anaesthesia type
#' @export
#'
#' @examples
#' \dontrun{
#' windows <- calculate_anaesthesia_windows(dataset)
#' calculate_anaesthesia_regional_evidence(windows, MAR = HospitalMar)
#' }
calculate_anaesthesia_regional_evidence <- function(dataset,
                                                    MAR = HospitalMar,
                                                    lookup = dictionary_anaesthesia_type,
                                                    verbose = TRUE) {

  keys <- anaesthesia_case_keys()
  if (verbose) cli::cli_progress_step("Reading regional anaesthesia evidence from {.arg MAR}")

  mar <- prepare_anaesthesia_mar(dataset, MAR, verbose = verbose)
  dataset <- anaesthesia_cohort(dataset)

  route <- function(group) anaesthesia_normalise(anaesthesia_lookup_values(lookup, "regional_route", group))
  spinal <- route("spinal")
  epidural <- route("epidural")
  caudal <- route("caudal")
  pnb <- route("pnb")
  local_anaesthetic <- anaesthesia_normalise(anaesthesia_lookup_values(lookup, "regional_drug", "local_anaesthetic_class"))
  neuraxial_opioid <- anaesthesia_lookup_regex(lookup, "regional_drug", "neuraxial_opioid")

  flags <- mar %>%
    filter(route_lc %in% c(spinal, epidural, caudal, pnb),
           anaesthesia_normalise(pharmaceutical_class) %in% local_anaesthetic |
             str_detect(name_combined, neuraxial_opioid)) %>%
    group_by(across(all_of(keys))) %>%
    summarise(
      mar_has_spinal = any(route_lc %in% spinal),
      mar_has_epidural = any(route_lc %in% epidural),
      mar_has_caudal = any(route_lc %in% caudal),
      mar_has_pnb = any(route_lc %in% pnb),
      first_spinal_admin_ts = anaesthesia_first_time(administration_date_time[
        route_lc %in% spinal & anaesthesia_normalise(pharmaceutical_class) %in% local_anaesthetic]),
      .groups = "drop"
    )

  anaesthesia_join_flags(dataset, flags) %>% anaesthesia_to_london()
}


#' Calculate infusion and TCI evidence from the MAR
#'
#' @description
#' Flags, per case, intravenous propofol and opioid (remifentanil, alfentanil)
#' infusions and structured TCI in the anaesthesia window (see
#' [calculate_anaesthesia_windows()]).
#'
#' * An IV row counts as an **infusion** when `infusion_rate` is populated or
#'   `administration_action` is one of `infusion_actions`. Opioid rows also
#'   count when `tci_model` is populated.
#' * Any row with a populated `tci_model` counts as **TCI** (TCI moved from
#'   Measurements flowsheets to the MAR during 2024). The drug, not the model,
#'   decides propofol, opioid or a combined mixture.
#'
#' `infusion_rate` and `tci_model` are optional; when absent only
#' `administration_action` is used.
#'
#' @inheritParams calculate_anaesthesia_regional_evidence
#' @param infusion_actions `administration_action` values that show an infusion
#'   is running. Defaults to the `"infusion_action"` values of `lookup`, which
#'   do not include `"Stopped"`.
#'
#' @return A tibble with one row per case: the case keys,
#'   `mar_has_propofol_infusion`, `mar_has_opioid_infusion`,
#'   `mar_has_tci_propofol`, `mar_has_tci_opioid`, `mar_has_tci_combo` and
#'   `first_propofol_iv_ts` (the first IV propofol administration of any kind).
#'
#' @family anaesthesia type
#' @export
#'
#' @examples
#' \dontrun{
#' windows <- calculate_anaesthesia_windows(dataset)
#' calculate_anaesthesia_infusion_evidence(windows, MAR = HospitalMar)
#' }
calculate_anaesthesia_infusion_evidence <- function(dataset,
                                                    MAR = HospitalMar,
                                                    lookup = dictionary_anaesthesia_type,
                                                    infusion_actions = NULL,
                                                    verbose = TRUE) {

  keys <- anaesthesia_case_keys()
  if (verbose) cli::cli_progress_step("Reading infusion and TCI evidence from {.arg MAR}")

  mar <- prepare_anaesthesia_mar(dataset, MAR, verbose = verbose)
  dataset <- anaesthesia_cohort(dataset)

  if (is.null(infusion_actions)) infusion_actions <- anaesthesia_lookup_values(lookup, "infusion_action")
  infusion_actions <- anaesthesia_normalise(infusion_actions)
  propofol <- anaesthesia_lookup_regex(lookup, "drug", "propofol")
  opioid <- anaesthesia_lookup_regex(lookup, "drug", "opioid_infusion")
  iv_routes <- anaesthesia_normalise(anaesthesia_lookup_values(lookup, "iv_route"))

  flags <- mar %>%
    mutate(.is_propofol = str_detect(name_combined, propofol),
           .is_opioid = str_detect(name_combined, opioid),
           .is_iv = route_lc %in% iv_routes,
           .is_infusion = !is.na(infusion_rate) |
             anaesthesia_normalise(administration_action) %in% infusion_actions,
           .has_tci = !is.na(tci_model) & stringr::str_trim(tci_model) != "") %>%
    group_by(across(all_of(keys))) %>%
    summarise(
      mar_has_propofol_infusion = any(.is_propofol & .is_iv & .is_infusion),
      mar_has_opioid_infusion = any(.is_opioid & .is_iv & (.is_infusion | .has_tci)),
      mar_has_tci_propofol = any(.has_tci & .is_propofol & !.is_opioid),
      mar_has_tci_opioid = any(.has_tci & .is_opioid & !.is_propofol),
      mar_has_tci_combo = any(.has_tci & .is_propofol & .is_opioid),
      first_propofol_iv_ts = anaesthesia_first_time(administration_date_time[.is_propofol & .is_iv]),
      .groups = "drop"
    )

  anaesthesia_join_flags(dataset, flags) %>% anaesthesia_to_london()
}


#' Calculate neuromuscular blocker evidence from the MAR
#'
#' @description
#' Flags, per case, any intravenous neuromuscular blocker (NMB) given in the
#' anaesthesia window (see [calculate_anaesthesia_windows()]). Boluses count;
#' no infusion is needed. Drug names are matched against
#' `simple_generic_name`, `generic_name` and `medication_name` together. The
#' pattern is the `"nmb"` group of [dictionary_anaesthesia_type].
#'
#' Any NMB is evidence of general anaesthesia on its own.
#'
#' @inheritParams calculate_anaesthesia_regional_evidence
#'
#' @return A tibble with one row per case: the case keys, `has_nmb` and
#'   `first_nmb_ts`.
#'
#' @family anaesthesia type
#' @export
#'
#' @examples
#' \dontrun{
#' windows <- calculate_anaesthesia_windows(dataset)
#' calculate_anaesthesia_nmb_evidence(windows, MAR = HospitalMar)
#' }
calculate_anaesthesia_nmb_evidence <- function(dataset,
                                               MAR = HospitalMar,
                                               lookup = dictionary_anaesthesia_type,
                                               verbose = TRUE) {

  keys <- anaesthesia_case_keys()
  if (verbose) cli::cli_progress_step("Reading neuromuscular blocker evidence from {.arg MAR}")

  mar <- prepare_anaesthesia_mar(dataset, MAR, verbose = verbose)
  dataset <- anaesthesia_cohort(dataset)

  nmb <- anaesthesia_lookup_regex(lookup, "drug", "nmb")
  iv_routes <- anaesthesia_normalise(anaesthesia_lookup_values(lookup, "iv_route"))

  flags <- mar %>%
    filter(str_detect(name_combined, nmb), route_lc %in% iv_routes) %>%
    group_by(across(all_of(keys))) %>%
    summarise(has_nmb = TRUE,
              first_nmb_ts = anaesthesia_first_time(administration_date_time),
              .groups = "drop")

  anaesthesia_join_flags(dataset, flags) %>% anaesthesia_to_london()
}


#' Calculate ventilation evidence from flowsheets
#'
#' @description
#' Flags, per case, mechanical ventilation charted in the procedure window (see
#' [calculate_anaesthesia_windows()]). A flowsheet row counts when:
#' * "Vent Mode" has a mechanical token. Values can be compound, separated by
#'   ";" (eg "VCV;SV"); the row is spontaneous only when every token is a
#'   spontaneous / manual token (MAN, SV, CPAP, Optiflow, ...). Empty values
#'   do not count.
#' * "Tidal (Observed)" is above `tidal_volume_ml`. An observed tidal volume
#'   needs a breathing circuit, so it shows an airway even when the mode is
#'   spontaneous.
#'
#' ETCO2 and FiO2 are not used, because they are charted during capnomask
#' sedation.
#'
#' @param dataset Output of [calculate_anaesthesia_windows()].
#' @param flowsheet The flowsheet table. Defaults to `Measurements`.
#' @param tidal_volume_ml Observed tidal volume (mL) above which a row counts.
#'   Lower it for paediatric or neonatal cohorts. Default 50.
#' @param min_sustained_min A run of qualifying rows must span at least this
#'   many minutes for `has_mechanical_ventilation_support`. Default 5.
#' @param max_gap_min Largest gap in minutes allowed between two qualifying
#'   rows in a run, so isolated readings far apart are not counted as
#'   sustained. Default 15. Use `Inf` to never break a run on a gap.
#' @inheritParams calculate_anaesthesia_airway_evidence
#'
#' @return A tibble with one row per case: the case keys,
#'   `has_mechanical_ventilation` (any qualifying row),
#'   `has_mechanical_ventilation_support` (a run of qualifying rows spanning
#'   at least `min_sustained_min`; this is the signal used as GA evidence) and
#'   `first_vent_ts`.
#'
#' @family anaesthesia type
#' @export
#'
#' @examples
#' \dontrun{
#' windows <- calculate_anaesthesia_windows(dataset)
#' calculate_anaesthesia_ventilation_evidence(windows, flowsheet = Measurements)
#' }
calculate_anaesthesia_ventilation_evidence <- function(dataset,
                                                       flowsheet = Measurements,
                                                       tidal_volume_ml = 50,
                                                       min_sustained_min = 5,
                                                       max_gap_min = 15,
                                                       lookup = dictionary_anaesthesia_type,
                                                       verbose = TRUE) {

  keys <- anaesthesia_case_keys()
  if (verbose) cli::cli_progress_step("Reading ventilation evidence from {.arg flowsheet}")

  mode_question <- anaesthesia_normalise(anaesthesia_lookup_values(lookup, "ventilation_flowsheet", "mode"))
  tidal_question <- anaesthesia_normalise(anaesthesia_lookup_values(lookup, "ventilation_flowsheet", "tidal"))
  spontaneous_tokens <- anaesthesia_lookup_values(lookup, "spontaneous_vent_token")

  fs <- prepare_anaesthesia_flowsheet(dataset, flowsheet, c(mode_question, tidal_question), verbose = verbose)
  dataset <- anaesthesia_cohort(dataset)

  rows <- fs %>%
    mutate(.value_num = suppressWarnings(as.numeric(value)),
           .is_mechanical_mode = question %in% mode_question &
             is_mechanical_vent_mode(value, spontaneous_tokens),
           .is_tidal = question %in% tidal_question &
             !is.na(.value_num) & .value_num > tidal_volume_ml,
           .is_vent = coalesce(.is_mechanical_mode | .is_tidal, FALSE))

  # Runs of qualifying rows, broken by gaps of more than max_gap_min
  sustained <- rows %>%
    filter(.is_vent, !is.na(recorded_date)) %>%
    transmute(across(all_of(keys)), channel = "ventilation", recorded_date,
              value_num = 1, threshold = 0) %>%
    anaesthesia_sustained_minutes(max_gap_min = max_gap_min) %>%
    select(all_of(keys), max_sustained_mins)

  flags <- rows %>%
    group_by(across(all_of(keys))) %>%
    summarise(
      has_mechanical_ventilation = any(.is_vent),
      first_vent_ts = anaesthesia_first_time(recorded_date[.is_vent]),
      .groups = "drop"
    ) %>%
    left_join(sustained, by = keys) %>%
    mutate(has_mechanical_ventilation_support = coalesce(max_sustained_mins, 0) >= min_sustained_min) %>%
    select(all_of(keys), has_mechanical_ventilation, has_mechanical_ventilation_support, first_vent_ts)

  anaesthesia_join_flags(dataset, flags) %>% anaesthesia_to_london()
}


#' Calculate volatile anaesthetic evidence from flowsheets
#'
#' @description
#' Flags, per case, sustained volatile anaesthetic in the procedure window (see
#' [calculate_anaesthesia_windows()]). For each channel (MAC, expired
#' sevoflurane, isoflurane and desflurane) the readings are split into runs of
#' consecutive values strictly above the channel's threshold. A run ends at a
#' reading at or below threshold, or at a gap of more than `max_gap_min`
#' between readings. Volatile is **maintained** when any channel's longest run
#' spans at least `min_sustained_min`.
#'
#' The default thresholds are roughly 0.6 to 0.75 MAC at age 40.
#'
#' @inheritParams calculate_anaesthesia_ventilation_evidence
#' @param min_sustained_min Minimum run length in minutes. Default 5.
#' @param max_gap_min Largest gap in minutes allowed between two readings in a
#'   run. Default 15. Use `Inf` to never break a run on a gap.
#' @param thresholds Named numeric vector of thresholds, one per channel
#'   (`mac`, `sevoflurane`, `isoflurane`, `desflurane`), matching the groups of
#'   the `"volatile_flowsheet"` category of `lookup`.
#'
#' @return A tibble with one row per case: the case keys,
#'   `volatile_maintained`, `volatile_agent_detected` (`"sevoflurane"`,
#'   `"isoflurane"`, `"desflurane"`, `"multiple"` when more than one agent is
#'   sustained, `"unspecified_MAC_only"` when only MAC is sustained, or `NA`)
#'   and `volatile_max_sustained_mins` (the longest run on any channel).
#'
#' @family anaesthesia type
#' @export
#'
#' @examples
#' \dontrun{
#' windows <- calculate_anaesthesia_windows(dataset)
#' calculate_anaesthesia_volatile_evidence(windows, flowsheet = Measurements)
#' }
calculate_anaesthesia_volatile_evidence <- function(dataset,
                                                    flowsheet = Measurements,
                                                    min_sustained_min = 5,
                                                    max_gap_min = 15,
                                                    thresholds = c(mac = 0.5, sevoflurane = 1.4,
                                                                   isoflurane = 0.7, desflurane = 4.5),
                                                    lookup = dictionary_anaesthesia_type,
                                                    verbose = TRUE) {

  keys <- anaesthesia_case_keys()
  if (verbose) cli::cli_progress_step("Reading volatile evidence from {.arg flowsheet}")

  channels <- c("mac", "sevoflurane", "isoflurane", "desflurane")
  if (is.null(names(thresholds)) || !all(channels %in% names(thresholds))) {
    cli::cli_abort("{.arg thresholds} must be a named numeric vector with {.val {channels}}.")
  }

  channel_lookup <- lookup[lookup$category == "volatile_flowsheet", c("group", "value")]
  unknown_channels <- setdiff(channel_lookup$group, channels)
  if (length(unknown_channels)) {
    cli::cli_abort(c(
      "Unsupported {.val volatile_flowsheet} group in {.arg lookup}: {.val {unknown_channels}}.",
      "i" = "Supported groups: {.val {channels}}."
    ))
  }
  channel_lookup <- tibble(channel = channel_lookup$group,
                           question = anaesthesia_normalise(channel_lookup$value),
                           threshold = unname(thresholds[channel_lookup$group]))

  fs <- prepare_anaesthesia_flowsheet(dataset, flowsheet, channel_lookup$question, verbose = verbose)
  dataset <- anaesthesia_cohort(dataset)

  readings <- fs %>%
    inner_join(channel_lookup, by = "question") %>%
    mutate(value_num = suppressWarnings(as.numeric(value))) %>%
    filter(!is.na(value_num), !is.na(recorded_date)) %>%
    select(all_of(keys), channel, recorded_date, value_num, threshold)

  sustained <- anaesthesia_sustained_minutes(readings, max_gap_min = max_gap_min) %>%
    mutate(channel = factor(channel, levels = channels)) %>%
    tidyr::pivot_wider(names_from = channel, values_from = max_sustained_mins,
                       values_fill = 0, names_expand = TRUE)

  flags <- sustained %>%
    mutate(
      .n_agents = (sevoflurane >= min_sustained_min) + (isoflurane >= min_sustained_min) +
        (desflurane >= min_sustained_min),
      volatile_maintained = .n_agents > 0 | mac >= min_sustained_min,
      volatile_agent_detected = case_when(
        .n_agents > 1 ~ "multiple",
        sevoflurane >= min_sustained_min ~ "sevoflurane",
        isoflurane >= min_sustained_min ~ "isoflurane",
        desflurane >= min_sustained_min ~ "desflurane",
        mac >= min_sustained_min ~ "unspecified_MAC_only",
        .default = NA_character_
      ),
      volatile_max_sustained_mins = pmax(mac, sevoflurane, isoflurane, desflurane)
    ) %>%
    select(all_of(keys), volatile_maintained, volatile_agent_detected, volatile_max_sustained_mins)

  anaesthesia_join_flags(dataset, flags) %>%
    mutate(volatile_max_sustained_mins = coalesce(volatile_max_sustained_mins, 0))
}


#' Calculate TCI evidence from flowsheets
#'
#' @description
#' Flags, per case, TCI pump flowsheets charted in the procedure window (see
#' [calculate_anaesthesia_windows()]). TCI was charted on Measurements
#' flowsheets until 2024 and on the MAR (`tci_model`) after, so use this with
#' [calculate_anaesthesia_infusion_evidence()] for full coverage. Question
#' names are in [dictionary_anaesthesia_type] (`category == "tci_flowsheet"`)
#' and are matched after trimming and ignoring case.
#'
#' @inheritParams calculate_anaesthesia_ventilation_evidence
#'
#' @return A tibble with one row per case: the case keys,
#'   `flowsheet_has_tci_propofol`, `flowsheet_has_tci_opioid` and
#'   `flowsheet_has_tci_combo` (a propofol-remifentanil mixture).
#'
#' @family anaesthesia type
#' @export
#'
#' @examples
#' \dontrun{
#' windows <- calculate_anaesthesia_windows(dataset)
#' calculate_anaesthesia_tci_evidence(windows, flowsheet = Measurements)
#' }
calculate_anaesthesia_tci_evidence <- function(dataset,
                                               flowsheet = Measurements,
                                               lookup = dictionary_anaesthesia_type,
                                               verbose = TRUE) {

  keys <- anaesthesia_case_keys()
  if (verbose) cli::cli_progress_step("Reading TCI evidence from {.arg flowsheet}")

  propofol <- anaesthesia_normalise(anaesthesia_lookup_values(lookup, "tci_flowsheet", "propofol"))
  opioid <- anaesthesia_normalise(anaesthesia_lookup_values(lookup, "tci_flowsheet", "opioid"))
  combo <- anaesthesia_normalise(anaesthesia_lookup_values(lookup, "tci_flowsheet", "combo"))

  fs <- prepare_anaesthesia_flowsheet(dataset, flowsheet, c(propofol, opioid, combo), verbose = verbose)
  dataset <- anaesthesia_cohort(dataset)

  flags <- fs %>%
    group_by(across(all_of(keys))) %>%
    summarise(flowsheet_has_tci_propofol = any(question %in% propofol),
              flowsheet_has_tci_opioid = any(question %in% opioid),
              flowsheet_has_tci_combo = any(question %in% combo),
              .groups = "drop")

  anaesthesia_join_flags(dataset, flags)
}
