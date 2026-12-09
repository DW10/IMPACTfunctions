#' Calculate anaesthesia type
#'
#' @description
#' Classifies each case's anaesthetic technique (general, neuraxial,
#' peripheral nerve block, sedation, or combinations), the airway, and how GA
#' was maintained (volatile, TIVA, mixed), from `Phases` timestamps, `LDAs`,
#' the MAR and intra-operative flowsheets. The classes follow the MPOG
#' phenotype framework with IMPACT's own levels.
#'
#' This runs the whole family in order. Each step can also be run on its own:
#'
#' 1. [calculate_anaesthesia_windows()]: the time windows to search.
#' 2. The evidence functions, one per source:
#'    [calculate_anaesthesia_airway_evidence()] (LDAs),
#'    [calculate_anaesthesia_regional_evidence()],
#'    [calculate_anaesthesia_infusion_evidence()] and
#'    [calculate_anaesthesia_nmb_evidence()] (MAR),
#'    [calculate_anaesthesia_ventilation_evidence()],
#'    [calculate_anaesthesia_volatile_evidence()] and
#'    [calculate_anaesthesia_tci_evidence()] (flowsheets).
#' 3. [calculate_anaesthesia_classification()]: the rules that turn the
#'    evidence into the classes. Its help page describes the rules.
#'
#' The MAR and flowsheet are each read once and shared between the evidence
#' steps.
#'
#' **Optional tables.** Set `ldas`, `MAR` or `flowsheet` to `NULL` to skip that
#' source. Its evidence is then treated as absent, which can change the
#' classes (for example, without the MAR no neuromuscular blocker or block can
#' be found).
#'
#' @param dataset The study cohort. Must contain `mrn`, `admission_csn` and
#'   `anaesthesia_csn`.
#' @param phases The surgical phases table. Defaults to `Phases`. Not used when
#'   `windows` is supplied.
#' @param ldas The LDAs table, or `NULL` to skip. Defaults to `LDAs`.
#' @param MAR The MAR, or `NULL` to skip. Defaults to `HospitalMar`.
#' @param flowsheet The flowsheet table, or `NULL` to skip. Defaults to
#'   `Measurements`.
#' @param windows Optional output of [calculate_anaesthesia_windows()], to use
#'   windows built with non-default settings. When supplied, `dataset` and
#'   `phases` are not used.
#' @param lookup Lookup values. Defaults to [dictionary_anaesthesia_type].
#' @param conversion_gap_min Passed to [calculate_anaesthesia_classification()].
#'   Default 30.
#' @param min_sustained_min Minimum span in minutes for sustained volatile and
#'   sustained ventilation. Default 5.
#' @param max_gap_min Largest gap in minutes inside a sustained run, for both
#'   volatile and ventilation. Default 15.
#' @param tidal_volume_ml Passed to
#'   [calculate_anaesthesia_ventilation_evidence()]. Default 50.
#' @param verbose Print the steps as the function runs.
#'
#' @return A tibble with one row per case; the columns are described in
#'   [calculate_anaesthesia_classification()]. The two summary columns are
#'   `anaesthesia_type_IMPACT` and `anaesthesia_maintenance_IMPACT`. Times are
#'   in Europe/London.
#'
#' @family anaesthesia type
#' @export
#' @template setup-data
#'
#' @examples
#' \dontrun{
#' dataset <- cohort_complete_admissions(Procedures, add_to_eligability_criteria = FALSE)
#' anaesthesia <- calculate_anaesthesia_type(dataset)
#' count(anaesthesia, anaesthesia_type_IMPACT, anaesthesia_maintenance_IMPACT)
#'
#' # Without LDAs
#' calculate_anaesthesia_type(dataset, ldas = NULL)
#' }
calculate_anaesthesia_type <- function(dataset,
                                       phases = Phases,
                                       ldas = LDAs,
                                       MAR = HospitalMar,
                                       flowsheet = Measurements,
                                       windows = NULL,
                                       lookup = dictionary_anaesthesia_type,
                                       conversion_gap_min = 30,
                                       min_sustained_min = 5,
                                       max_gap_min = 15,
                                       tidal_volume_ml = 50,
                                       verbose = TRUE) {

  keys <- anaesthesia_case_keys()

  if (verbose) cli::cli_h1("Calculating anaesthesia type")

  # A table argument left at its default needs the global object; say how to
  # skip it rather than failing with "object not found".
  table_or_abort <- function(value, arg, default) {
    tryCatch(value, error = function(e) {
      # Only a missing object gets the "load it" advice; other errors in the
      # argument (eg a bad filter) are passed on unchanged.
      if (!grepl("not found", conditionMessage(e), fixed = TRUE)) stop(e)
      cli::cli_abort(c(
        "Could not find {.arg {arg}} (default {.val {default}}).",
        "i" = "Load it with {.fn attach_dataset}, pass it explicitly, or set {.code {arg} = NULL} to skip it."
      ), parent = e)
    })
  }
  ldas <- table_or_abort(ldas, "ldas", "LDAs")
  MAR <- table_or_abort(MAR, "MAR", "HospitalMar")
  flowsheet <- table_or_abort(flowsheet, "flowsheet", "Measurements")

  skipped <- c(LDAs = is.null(ldas), MAR = is.null(MAR), flowsheet = is.null(flowsheet))
  if (verbose && any(skipped)) {
    cli::cli_alert_warning("Skipping {.val {names(skipped)[skipped]}}: evidence from {?this source/these sources} is treated as absent.")
  }

  if (is.null(windows)) {
    windows <- calculate_anaesthesia_windows(dataset, phases = table_or_abort(phases, "phases", "Phases"),
                                             verbose = verbose)
  } else {
    windows <- anaesthesia_cohort(windows, c("anaesthesia_window_start", "anaesthesia_window_end",
                                             "procedure_window_start", "procedure_window_end"))
  }

  evidence <- list(windows)

  if (!is.null(ldas)) {
    evidence$airway <- calculate_anaesthesia_airway_evidence(windows, ldas = ldas, lookup = lookup,
                                                             verbose = verbose)
  }

  if (!is.null(MAR)) {
    if (verbose) cli::cli_progress_step("Reading {.arg MAR} for the anaesthesia window")
    mar <- prepare_anaesthesia_mar(windows, MAR, verbose = verbose)
    evidence$regional <- calculate_anaesthesia_regional_evidence(windows, MAR = mar, lookup = lookup, verbose = verbose)
    evidence$infusion <- calculate_anaesthesia_infusion_evidence(windows, MAR = mar, lookup = lookup, verbose = verbose)
    evidence$nmb <- calculate_anaesthesia_nmb_evidence(windows, MAR = mar, lookup = lookup, verbose = verbose)
  }

  if (!is.null(flowsheet)) {
    if (verbose) cli::cli_progress_step("Reading {.arg flowsheet} for the procedure window")
    questions <- lookup$value[lookup$category %in% c("ventilation_flowsheet", "volatile_flowsheet", "tci_flowsheet")]
    fs <- prepare_anaesthesia_flowsheet(windows, flowsheet, questions, verbose = verbose)
    evidence$ventilation <- calculate_anaesthesia_ventilation_evidence(
      windows, flowsheet = fs, tidal_volume_ml = tidal_volume_ml,
      min_sustained_min = min_sustained_min, max_gap_min = max_gap_min,
      lookup = lookup, verbose = verbose)
    evidence$volatile <- calculate_anaesthesia_volatile_evidence(
      windows, flowsheet = fs, min_sustained_min = min_sustained_min,
      max_gap_min = max_gap_min, lookup = lookup, verbose = verbose)
    evidence$tci <- calculate_anaesthesia_tci_evidence(windows, flowsheet = fs, lookup = lookup, verbose = verbose)
  }

  evidence <- Reduce(function(x, y) left_join(x, y, by = keys), evidence)

  result <- calculate_anaesthesia_classification(evidence, conversion_gap_min = conversion_gap_min,
                                                 verbose = verbose)

  if (verbose) {
    cli::cli_progress_done()
    cli::cli_alert_success("Classified {nrow(result)} case{?s}.")
  }

  result
}
