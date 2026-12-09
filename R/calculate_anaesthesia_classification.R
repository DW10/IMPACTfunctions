#' Classify anaesthesia type from evidence
#'
#' @description
#' Turns the per-case evidence from the `calculate_anaesthesia_*_evidence()`
#' functions into the anaesthesia type, maintenance and technique factors.
#' [calculate_anaesthesia_type()] runs every step for you; use this directly
#' when you have built or adjusted the evidence yourself.
#'
#' The rules follow the MPOG phenotype framework, with IMPACT's own levels:
#'
#' * **GA gate.** `has_general_anaesthesia` is `"GA"` when there is sustained
#'   volatile (`volatile_maintained`), an IV neuromuscular blocker (`has_nmb`)
#'   or sustained mechanical ventilation (`has_mechanical_ventilation_support`).
#'   Airway documentation alone, and a propofol infusion alone, are **not** GA
#'   evidence. Airway type, TIVA, sedation and maintenance all depend on the
#'   gate.
#' * **Airway** (`general_airway_technique_IMPACT`). `"None"` when the gate is
#'   closed. Otherwise conflicting documentation is resolved first (LDA ETT +
#'   SAD gives ETT; Phases and LDA disagreeing prefers the LDA; Phases ETT +
#'   SAD gives Unknown), then tracheostomy, LDA ETT / SAD, Phases ETT / SAD,
#'   and `"Unknown"` when no airway is documented.
#' * **TIVA** is a propofol infusion (MAR infusion or TCI from either source)
#'   with the gate open; with the gate closed it is **propofol sedation**.
#' * **Spinal to GA conversion** (`spinal_GA_conversion`): a spinal, then GA
#'   starting more than `conversion_gap_min` after the first intrathecal dose,
#'   or a spinal before `procedure_start` with GA starting after it. GA start
#'   is the earliest of induction, intubation, SAD insertion, first IV
#'   propofol, first NMB and first ventilation.
#'
#' Evidence columns that are `NA` (for example when a source table was not
#' supplied) are treated as no evidence.
#'
#' @param evidence One row per case: the case keys, the output of
#'   [calculate_anaesthesia_windows()] and the columns of the
#'   `calculate_anaesthesia_*_evidence()` functions, joined by the case keys.
#' @param conversion_gap_min Minutes between the first intrathecal dose and
#'   the start of GA beyond which `spinal_GA_conversion` is flagged. Default 30.
#' @param verbose Print the steps as the function runs.
#'
#' @return `evidence` reduced to the case keys and the classification columns:
#'   component flags (`has_tracheostomy`, `has_spinal`, `has_epidural`,
#'   `has_caudal`, `has_pnb`, `has_neuraxial`, `has_block`, `has_sedation`,
#'   `has_nmb`, `has_general_anaesthesia`, `has_mechanical_ventilation`,
#'   `has_mechanical_ventilation_support`, `has_propofol_infusion`,
#'   `has_opioid_infusion`, `has_tci`, `tci_source`, `has_tiva`,
#'   `has_propofol_sedation`, `volatile_maintained`, `volatile_agent_detected`),
#'   anchor timestamps (`first_spinal_admin_ts`, `first_propofol_iv_ts`,
#'   `first_nmb_ts`, `first_vent_ts`), diagnostics (`airway_conflict_flag`,
#'   `spinal_GA_conversion`), the MPOG-aligned factors
#'   (`general_airway_technique_IMPACT`, `neuraxial_technique_IMPACT`,
#'   `pnb_technique_IMPACT`, `sedation_technique_IMPACT`) and the summary
#'   factors `anaesthesia_type_IMPACT` and `anaesthesia_maintenance_IMPACT`.
#'
#' @family anaesthesia type
#' @export
#'
#' @examples
#' \dontrun{
#' windows <- calculate_anaesthesia_windows(dataset)
#' evidence <- windows %>%
#'   left_join(calculate_anaesthesia_nmb_evidence(windows), by = c("mrn", "admission_csn", "anaesthesia_csn")) %>%
#'   left_join(calculate_anaesthesia_volatile_evidence(windows), by = c("mrn", "admission_csn", "anaesthesia_csn"))
#' calculate_anaesthesia_classification(evidence)
#' }
calculate_anaesthesia_classification <- function(evidence,
                                                 conversion_gap_min = 30,
                                                 verbose = TRUE) {

  if (verbose) cli::cli_progress_step("Classifying anaesthesia type")

  evidence <- anaesthesia_cohort(evidence) %>%
    anaesthesia_fill_evidence()

  evidence %>%
    classify_anaesthesia_components() %>%
    classify_anaesthesia_ga_gate() %>%
    classify_anaesthesia_airway() %>%
    classify_anaesthesia_maintenance() %>%
    classify_anaesthesia_conversion(conversion_gap_min = conversion_gap_min) %>%
    classify_anaesthesia_summary() %>%
    select(
      all_of(anaesthesia_case_keys()),
      has_tracheostomy,
      has_spinal, has_epidural, has_caudal, has_pnb, has_neuraxial, has_block,
      has_sedation,
      has_nmb,
      has_general_anaesthesia,
      has_mechanical_ventilation, has_mechanical_ventilation_support,
      has_propofol_infusion, has_opioid_infusion,
      has_tci, tci_source,
      has_tiva, has_propofol_sedation,
      volatile_maintained, volatile_agent_detected,
      first_spinal_admin_ts, first_propofol_iv_ts, first_nmb_ts, first_vent_ts,
      airway_conflict_flag, spinal_GA_conversion,
      general_airway_technique_IMPACT, neuraxial_technique_IMPACT,
      pnb_technique_IMPACT, sedation_technique_IMPACT,
      anaesthesia_type_IMPACT, anaesthesia_maintenance_IMPACT
    ) %>%
    anaesthesia_to_london()
}


#' HELPER FUNCTION - anaesthesia_evidence_columns
#'
#' Parent function - `calculate_anaesthesia_classification()`
#'
#' The evidence columns the classification uses, with an empty value of the
#' right type for each.
#'
anaesthesia_evidence_columns <- function() {
  na_time <- as.POSIXct(NA, tz = "UTC")
  list(
    phases_has_ETT = NA, phases_has_SAD = NA, phases_has_block_umbrella = NA,
    phases_has_sedation_signal = NA,
    induction = na_time, intubation = na_time, sad_inserted = na_time,
    procedure_start = na_time,
    lda_has_ETT = NA, lda_has_SAD = NA, has_tracheostomy = NA, lda_has_epidural = NA,
    mar_has_spinal = NA, mar_has_epidural = NA, mar_has_caudal = NA, mar_has_pnb = NA,
    first_spinal_admin_ts = na_time,
    mar_has_propofol_infusion = NA, mar_has_opioid_infusion = NA,
    mar_has_tci_propofol = NA, mar_has_tci_opioid = NA, mar_has_tci_combo = NA,
    first_propofol_iv_ts = na_time,
    has_nmb = NA, first_nmb_ts = na_time,
    has_mechanical_ventilation = NA, has_mechanical_ventilation_support = NA,
    first_vent_ts = na_time,
    volatile_maintained = NA, volatile_agent_detected = NA_character_,
    flowsheet_has_tci_propofol = NA, flowsheet_has_tci_opioid = NA,
    flowsheet_has_tci_combo = NA
  )
}

#' HELPER FUNCTION - anaesthesia_fill_evidence
#'
#' Parent function - `calculate_anaesthesia_classification()`
#'
#' Adds any missing evidence column as `NA`, then sets missing logical
#' evidence to `FALSE` so the rules treat it as no evidence.
#'
#' @param evidence Evidence table.
anaesthesia_fill_evidence <- function(evidence) {
  columns <- anaesthesia_evidence_columns()
  for (col in setdiff(names(columns), names(evidence))) {
    evidence[[col]] <- rep(columns[[col]], nrow(evidence))
  }
  logical_columns <- names(columns)[vapply(columns, is.logical, logical(1))]
  evidence %>% mutate(across(all_of(logical_columns), ~ coalesce(as.logical(.x), FALSE)))
}

#' HELPER FUNCTION - classify_anaesthesia_components
#'
#' Parent function - `calculate_anaesthesia_classification()`
#'
#' Combines the evidence sources into the regional, infusion and TCI flags.
#'
#' @param evidence Filled evidence table.
classify_anaesthesia_components <- function(evidence) {
  evidence %>%
    mutate(
      .tci_flowsheet = flowsheet_has_tci_propofol | flowsheet_has_tci_opioid | flowsheet_has_tci_combo,
      .tci_mar = mar_has_tci_propofol | mar_has_tci_opioid | mar_has_tci_combo,
      has_tci = .tci_flowsheet | .tci_mar,
      tci_source = factor(
        case_when(.tci_flowsheet & .tci_mar ~ "Both",
                  .tci_flowsheet ~ "Flowsheet",
                  .tci_mar ~ "HospitalMar",
                  .default = "None"),
        levels = c("Flowsheet", "HospitalMar", "Both", "None")
      ),
      has_spinal = mar_has_spinal,
      has_epidural = mar_has_epidural | lda_has_epidural,
      has_caudal = mar_has_caudal,
      has_pnb = mar_has_pnb,
      has_neuraxial = has_spinal | has_epidural | has_caudal,
      has_block = has_neuraxial | has_pnb | phases_has_block_umbrella,
      has_propofol_infusion = flowsheet_has_tci_propofol | flowsheet_has_tci_combo |
        mar_has_tci_propofol | mar_has_tci_combo | mar_has_propofol_infusion,
      has_opioid_infusion = flowsheet_has_tci_opioid | flowsheet_has_tci_combo |
        mar_has_tci_opioid | mar_has_tci_combo | mar_has_opioid_infusion
    )
}

#' HELPER FUNCTION - classify_anaesthesia_ga_gate
#'
#' Parent function - `calculate_anaesthesia_classification()`
#'
#' The GA gate: sustained volatile, an IV NMB, or sustained mechanical
#' ventilation.
#'
#' @param evidence Evidence table with the component flags.
classify_anaesthesia_ga_gate <- function(evidence) {
  evidence %>%
    mutate(
      has_general_anaesthesia = factor(
        if_else(volatile_maintained | has_nmb | has_mechanical_ventilation_support,
                "GA", "no_GA_evidence"),
        levels = c("GA", "no_GA_evidence")
      ),
      .ga = has_general_anaesthesia == "GA"
    )
}

#' HELPER FUNCTION - classify_anaesthesia_airway
#'
#' Parent function - `calculate_anaesthesia_classification()`
#'
#' The airway conflict diagnostic and the airway technique.
#'
#' @param evidence Evidence table with the GA gate.
classify_anaesthesia_airway <- function(evidence) {
  evidence %>%
    mutate(
      airway_conflict_flag = factor(
        case_when(lda_has_ETT & lda_has_SAD ~ "LDA_conflict",
                  phases_has_SAD & lda_has_ETT ~ "phases_LDA_conflict",
                  phases_has_ETT & lda_has_SAD ~ "phases_LDA_conflict",
                  phases_has_ETT & phases_has_SAD ~ "phases_conflict",
                  .default = NA_character_),
        levels = c("LDA_conflict", "phases_LDA_conflict", "phases_conflict")
      ),
      general_airway_technique_IMPACT = factor(
        case_when(
          !.ga ~ "None",
          airway_conflict_flag %in% "LDA_conflict" ~ "ETT",
          airway_conflict_flag %in% "phases_LDA_conflict" & lda_has_ETT ~ "ETT",
          airway_conflict_flag %in% "phases_LDA_conflict" & lda_has_SAD ~ "LMA",
          airway_conflict_flag %in% "phases_conflict" ~ "Unknown",
          has_tracheostomy ~ "Tracheostomy",
          lda_has_ETT ~ "ETT",
          lda_has_SAD ~ "LMA",
          phases_has_ETT ~ "ETT",
          phases_has_SAD ~ "LMA",
          .default = "Unknown"
        ),
        levels = c("ETT", "LMA", "Tracheostomy", "Unknown", "None")
      )
    )
}

#' HELPER FUNCTION - classify_anaesthesia_maintenance
#'
#' Parent function - `calculate_anaesthesia_classification()`
#'
#' TIVA, propofol sedation, the sedation signal and the maintenance factor.
#'
#' @param evidence Evidence table with the GA gate.
classify_anaesthesia_maintenance <- function(evidence) {
  evidence %>%
    mutate(
      has_tiva = has_propofol_infusion & .ga,
      has_propofol_sedation = has_propofol_infusion & !.ga,
      has_sedation = phases_has_sedation_signal & !.ga,
      anaesthesia_maintenance_IMPACT = factor(
        case_when(has_tiva & volatile_maintained ~ "Mixed",
                  volatile_maintained ~ "Volatile",
                  has_tiva ~ "TIVA",
                  .ga ~ "Maintenance unspecified",
                  .default = "None"),
        levels = c("Volatile", "TIVA", "Mixed", "Maintenance unspecified", "None")
      )
    )
}

#' HELPER FUNCTION - classify_anaesthesia_conversion
#'
#' Parent function - `calculate_anaesthesia_classification()`
#'
#' Flags an unplanned conversion from spinal to GA.
#'
#' @param evidence Evidence table with the GA gate.
#' @param conversion_gap_min Minutes from first intrathecal dose to GA start.
classify_anaesthesia_conversion <- function(evidence, conversion_gap_min) {
  evidence %>%
    mutate(
      .ga_started_ts = pmin(induction, intubation, sad_inserted,
                            first_propofol_iv_ts, first_nmb_ts, first_vent_ts,
                            na.rm = TRUE),
      .spinal_gap_min = as.numeric(difftime(.ga_started_ts, first_spinal_admin_ts, units = "mins")),
      .spinal_before_procedure = !is.na(first_spinal_admin_ts) & !is.na(procedure_start) &
        first_spinal_admin_ts < procedure_start,
      .ga_after_procedure = !is.na(.ga_started_ts) & !is.na(procedure_start) &
        .ga_started_ts > procedure_start,
      spinal_GA_conversion = has_spinal & .ga &
        !is.na(first_spinal_admin_ts) & !is.na(.ga_started_ts) &
        ((!is.na(.spinal_gap_min) & .spinal_gap_min > conversion_gap_min) |
           (.spinal_before_procedure & .ga_after_procedure))
    )
}

#' HELPER FUNCTION - classify_anaesthesia_summary
#'
#' Parent function - `calculate_anaesthesia_classification()`
#'
#' The neuraxial, PNB and sedation technique factors and the overall
#' anaesthesia type.
#'
#' @param evidence Evidence table with the airway and maintenance columns.
classify_anaesthesia_summary <- function(evidence) {
  evidence %>%
    mutate(
      neuraxial_technique_IMPACT = factor(
        case_when(has_spinal & has_epidural ~ "CSE",
                  has_spinal ~ "Spinal",
                  has_epidural ~ "Epidural",
                  has_caudal ~ "Caudal",
                  .default = "None"),
        levels = c("Spinal", "Epidural", "CSE", "Caudal", "None")
      ),
      pnb_technique_IMPACT = factor(
        if_else(has_pnb, "Peripheral nerve block", "None"),
        levels = c("Peripheral nerve block", "None")
      ),
      sedation_technique_IMPACT = factor(
        case_when(has_propofol_sedation ~ "Propofol sedation",
                  has_sedation ~ "Sedation - other",
                  .default = "None"),
        levels = c("Propofol sedation", "Sedation - other", "None")
      ),
      # "Sedation", not "Sedation / MAC": in UK practice MAC means minimum
      # alveolar concentration.
      anaesthesia_type_IMPACT = factor(
        case_when(
          .ga & neuraxial_technique_IMPACT != "None" ~ "Combined GA + Neuraxial",
          .ga & pnb_technique_IMPACT != "None" ~ "Combined GA + Peripheral nerve block",
          .ga ~ "GA",
          neuraxial_technique_IMPACT != "None" ~ "Neuraxial",
          pnb_technique_IMPACT != "None" ~ "Peripheral nerve block only",
          sedation_technique_IMPACT != "None" ~ "Sedation",
          .default = "Local/Unknown"
        ),
        levels = c("Combined GA + Neuraxial", "Combined GA + Peripheral nerve block",
                   "GA", "Neuraxial", "Peripheral nerve block only", "Sedation",
                   "Local/Unknown")
      )
    )
}
