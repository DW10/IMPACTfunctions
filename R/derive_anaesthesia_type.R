# derive_anaesthesia_type.R
#
# IMPACT dataset context
# ----------------------
# The IMPACT data model provides per-case peri-operative tables (Phases,
# LDAs, HospitalMar, Measurements) stored as Arrow datasets.
# This function derives anaesthesia technique classifications that align
# with the MPOG phenotypic framework while also exposing IMPACT-specific
# flags, so that every project built on the IMPACT dataset starts from the
# same definitions.
#
# MPOG defines four independent phenotypes (PhenotypeAppendix2021):
#   General   - ETT / LMA / Both / Inhaled-only / NMB-only / None
#   Neuraxial - Spinal / Epidural / CSE / Caudal / Multiple / Unknown
#   PNB       - presence + site
#   Sedation  - MAC / sedation-only
#
# This implementation returns four MPOG-aligned categorical factors
# (`general_airway_technique_IMPACT`, `neuraxial_technique_IMPACT`,
# `pnb_technique_IMPACT`, `sedation_technique_IMPACT`), two IMPACT summary
# factors (`anaesthesia_type_IMPACT`, `anaesthesia_maintenance_IMPACT`) and
# the component flags behind them. The factor levels are IMPACT's own (see
# the roxygen @return) and do not reproduce every MPOG subtype.
#
# Detection logic
# ---------------
#  * GA gate. `has_general_anaesthesia == "GA"` when ANY of: sustained
#    volatile (`volatile_maintained`), an IV neuromuscular blocker
#    (`has_nmb`), or sustained mechanical-ventilation support
#    (`has_mechanical_ventilation_support`). Airway documentation alone
#    (a Phases click or an LDA) is NOT GA evidence, and a propofol
#    infusion alone is NOT GA evidence -- it is sedation unless the gate
#    opens. Airway type, TIVA, sedation and maintenance are all
#    conditioned on this gate.
#  * Two evidence windows. MAR evidence (regional routes, propofol /
#    opioid infusions, structured TCI, NMB, anchor timestamps) is taken
#    from the ANAESTHESIA window
#      [pmin(anaesthesia_start_IMPACT, in_anaesthetic_room, block_performed,
#            induction, patient_in_room), anaesthesia_end_IMPACT].
#    Measurements evidence (TCI flowsheets, ventilation,
#    volatile) is taken from the PROCEDURE window
#      [coalesce(procedure_start, anaesthesia_start_IMPACT),
#       coalesce(procedure_end, anaesthesia_end_IMPACT)].
#  * Infusion evidence (MAR). A propofol / remifentanil / alfentanil IV
#    row counts as an infusion when `infusion_rate` is populated OR
#    `administration_action` is one of INFUSION_ACTIONS (which includes
#    "Rate Verify", "Dose Documentation" and "Continued from Pre").
#    Opioid rows additionally count when `tci_model` is populated.
#  * Volatile maintenance requires a run of consecutive readings above
#    threshold spanning >= `volatile_min_sustained_min` (default 5 min)
#    on any of MAC > 0.5, Expired Sevo > 1.4%, Expired Iso > 0.7%,
#    Expired Des > 4.5% (roughly 0.6-0.75 MAC at age 40).
#  * Ventilation support. A flowsheet row counts when "Vent Mode" carries
#    a mechanical token (every ";"-separated token must be spontaneous /
#    manual -- MAN, SV, CPAP, Optiflow, HIGH FLOW, O2THERAPY, OFF -- for
#    the row to be spontaneous), or when "Tidal (Observed)" exceeds
#    `tidal_volume_ml` (default 50).
#    `has_mechanical_ventilation` = any such row;
#    `has_mechanical_ventilation_support` = such rows span
#    >= `volatile_min_sustained_min` (same parameter as volatile).
#  * TIVA = propofol infusion AND GA gate open. There is no "assumed
#    TIVA" path: a GA case with an airway label but neither volatile nor
#    TIVA evidence is reported as "Maintenance unspecified".
#
# IMPACT-specific extensions
# --------------------------
#   * Tracheostomy detection (LDA-based).
#   * Spinal / Epidural / Caudal / PNB subtypes from MAR routes
#     (plus epidural-catheter LDAs).
#   * `airway_conflict_flag`: three-level diagnostic for contradictory
#     airway documentation (LDA ETT + LDA SAD; Phases vs LDA
#     disagreement; Phases ETT + Phases SAD).
#   * `spinal_GA_conversion` (spinal placed as primary, then unplanned
#     GA mid-case -- GA evidence appears > `conversion_gap_min` after the
#     intrathecal LA, OR spinal before procedure_start with GA evidence
#     after procedure_start).
#   * MAR propofol infusion rows count as TIVA evidence even when no TCI
#     flowsheet or `tci_model` row exists, so propofol run on a model with
#     no flowsheet question (e.g. Eleveld) is still captured.
#   * HospitalMar structured TCI (`tci_model` populated) counts as direct
#     TCI evidence. TCI documentation moved from Measurements "TCI ..."
#     flowsheet rows to HospitalMar tci_* fields during 2024 (aggregate
#     check 2026-10-14: no case has both), so the flowsheet names alone
#     miss 2024-26 TCI. MAR TCI rows are matched on tci_model regardless
#     of administration_action / route. `tci_source` reports which source
#     supplied TCI evidence.

#' Derive anaesthesia type and maintenance per case
#'
#' Classifies each case's anaesthetic technique from Phases timestamps, LDA
#' records, HospitalMar administrations and intra-operative flowsheet
#' measurements. The central gate is `has_general_anaesthesia`, which is
#' "GA" when there is sustained volatile, an IV neuromuscular blocker, or
#' sustained mechanical-ventilation support; airway type, TIVA, sedation
#' and maintenance are all conditioned on it. The file header documents
#' the detection rules.
#'
#' @param phases_ds Lazy arrow Dataset representing the IMPACT `Periop_Phases`
#'   parquet table. Supplies per-case timestamps (induction, intubation,
#'   sad_inserted, block_performed, procedure_start,
#'   procedure_end, sedation) and, where present, the optional
#'   `in_anaesthetic_room` / `patient_in_room` columns used to widen the
#'   anaesthesia window.
#' @param end_of_surgery_tbl Output of `derive_end_of_surgery()`. Provides the
#'   column `anaesthesia_end_IMPACT` which closes both evidence windows.
#' @param start_of_anaesthesia_tbl Output of `derive_anaesthesia_start()`.
#'   Provides `anaesthesia_start_IMPACT`, the pattern-validated start that
#'   opens both evidence windows (the anaesthesia window is further
#'   widened by block / room-entry timestamps).
#' @param ldas_ds Optional lazy arrow Dataset for the IMPACT `Periop_LDAs`
#'   table. Supplies ETT / supraglottic / tracheostomy / epidural-catheter
#'   flags.
#' @param mar_ds Optional lazy arrow Dataset for the IMPACT
#'   `Periop_HospitalMar` table. Supplies regional routes, propofol and
#'   opioid infusions, neuromuscular blockers and anchor timestamps.
#'   `generic_name`, `medication_name` and `tci_model` are used when present;
#'   rows with a populated `tci_model` (available from export 20260616)
#'   within the anaesthesia window are counted as TCI evidence.
#' @param intraop_ds Optional lazy arrow Dataset for the IMPACT
#'   `Periop_Measurements` table (which replaced
#'   `Periop_IntraoperativeMeasurements` in June 2026). Supplies TCI flowsheet
#'   rows, "Vent Mode" / "Tidal (Observed)" rows and the volatile channels
#'   (MAC, Expired Sevoflurane / Isoflurane / Desflurane).
#' @param conversion_gap_min Numeric. Default 30. Minutes between the first
#'   intrathecal LA administration and the first GA signal beyond which
#'   `spinal_GA_conversion` is flagged.
#' @param volatile_min_sustained_min Numeric. Default 5. Minimum span
#'   (minutes) of consecutive above-threshold readings required to flag
#'   `volatile_maintained`, and the minimum span of ventilation-support rows
#'   required to flag `has_mechanical_ventilation_support`.
#' @param tidal_volume_ml Numeric. Default 50. Observed tidal volume (mL)
#'   above which a "Tidal (Observed)" flowsheet row counts as
#'   ventilation support (an airway in a breathing circuit). Lower it for
#'   paediatric or neonatal cohorts.
#' @return Tibble keyed by `mrn`, `admission_csn`, `anaesthesia_csn` with
#'   component flags (`has_tracheostomy`, `has_spinal`, `has_epidural`,
#'   `has_caudal`, `has_pnb`, `has_neuraxial`, `has_block`, `has_sedation`,
#'   `has_nmb`, `has_general_anaesthesia`, `has_mechanical_ventilation`,
#'   `has_mechanical_ventilation_support`, `has_propofol_infusion`,
#'   `has_opioid_infusion`, `has_tci`, `tci_source`, `has_tiva`,
#'   `has_tci_sedation`, `volatile_maintained`, `volatile_agent_detected`),
#'   anchor timestamps (`first_spinal_admin_ts`, `first_propofol_iv_ts`,
#'   `first_nmb_ts`, `first_vent_ts`), diagnostics (`airway_conflict_flag`,
#'   `spinal_GA_conversion`), the four MPOG-aligned factors
#'   (`general_airway_technique_IMPACT`: ETT / LMA / Tracheostomy / Unknown
#'   when GA with no documented airway / None when the GA gate is closed;
#'   `neuraxial_technique_IMPACT`; `pnb_technique_IMPACT`;
#'   `sedation_technique_IMPACT`) and the summary factors
#'   `anaesthesia_type_IMPACT` and `anaesthesia_maintenance_IMPACT`.
#' @export
derive_anaesthesia_type <- function(phases_ds,
                                    end_of_surgery_tbl,
                                    start_of_anaesthesia_tbl,
                                    ldas_ds = NULL,
                                    mar_ds = NULL,
                                    intraop_ds = NULL,
                                    conversion_gap_min = 30,
                                    volatile_min_sustained_min = 5,
                                    tidal_volume_ml = 50) {

  # administration_action values that indicate a running infusion. A MAR
  # row counts as an infusion when its action is in this list OR its
  # infusion_rate is populated, so "Rate Verify" (which also fires on
  # stable, previously-started infusions) is deliberately included.
  INFUSION_ACTIONS <- c("Target Concentration Changed", "Rate Change",
                        "New Bag", "Stopped", "Restarted", "Dose Documentation",
                        "Continued from Pre", "Rate Verify")

  # Volatile thresholds (roughly 0.6-0.75 MAC at age 40). A reading must
  # be strictly above threshold to count.
  MAC_THRESHOLD       <- 0.5
  SEVO_ET_THRESHOLD   <- 1.4
  ISO_ET_THRESHOLD    <- 0.7
  DES_ET_THRESHOLD    <- 4.5

  # -- 1. Phases base flags + case window timestamps --------------------
  # in_anaesthetic_room / patient_in_room are anaesthetic-room-entry
  # timestamps. Together with block_performed and induction they widen
  # the lower bound of the anaesthesia window (anaes_win_start) that all
  # MAR evidence is drawn from, for cases where anaesthesia_start_IMPACT
  # falls after the actual block or induction. They are optional
  # columns (present at UCLH, may be absent elsewhere) -- pulled when
  # available and backfilled with NA otherwise, so the downstream pmin()
  # ignores them gracefully when missing.
  required_phase_cols <- c(impact_case_keys(),
                           "induction",
                           "intubation", "sad_inserted",
                           "block_performed", "procedure_start",
                           "procedure_end",
                           "sedation")
  optional_phase_cols <- c("in_anaesthetic_room", "patient_in_room")
  available_phase_cols <- intersect(c(required_phase_cols, optional_phase_cols),
                                    names(phases_ds))
  phases <- phases_ds |>
    dplyr::select(dplyr::all_of(available_phase_cols)) |>
    impact_coerce_keys() |>
    dplyr::collect() |>
    dplyr::distinct(
      dplyr::across(dplyr::all_of(impact_case_keys())),
      .keep_all = TRUE
    ) |>
    dplyr::mutate(
      phases_has_ETT             = !is.na(.data$intubation),
      phases_has_SAD             = !is.na(.data$sad_inserted),
      phases_has_block_umbrella  = !is.na(.data$block_performed),
      phases_has_sedation_signal = !is.na(.data$sedation)
    )
  na_pct_window <- as.POSIXct(NA, tz = "Europe/London")
  if (!"in_anaesthetic_room" %in% names(phases)) {
    phases$in_anaesthetic_room <- na_pct_window
  }
  if (!"patient_in_room" %in% names(phases)) {
    phases$patient_in_room <- na_pct_window
  }

  required_eos <- c(impact_case_keys(), "anaesthesia_end_IMPACT")
  missing_eos <- setdiff(required_eos, names(end_of_surgery_tbl))
  if (length(missing_eos)) {
    stop(sprintf(
      "end_of_surgery_tbl is missing required columns: %s",
      paste(missing_eos, collapse = ", ")
    ))
  }
  eos_slim <- end_of_surgery_tbl |>
    dplyr::select(dplyr::all_of(required_eos))
  start_slim <- impact_start_slim(start_of_anaesthesia_tbl) |>
    dplyr::select(dplyr::all_of(impact_case_keys()),
                  "anaesthesia_start_IMPACT")

  case_windows <- phases |>
    dplyr::left_join(eos_slim, by = impact_case_keys()) |>
    dplyr::left_join(start_slim, by = impact_case_keys()) |>
    dplyr::mutate(
      proc_win_start = dplyr::coalesce(.data$procedure_start,
                                       .data$anaesthesia_start_IMPACT),
      proc_win_end   = dplyr::coalesce(.data$procedure_end,
                                       .data$anaesthesia_end_IMPACT),
      anaes_win_start = pmin(.data$anaesthesia_start_IMPACT,
                             .data$in_anaesthetic_room,
                             .data$block_performed,
                             .data$induction,
                             .data$patient_in_room,
                             na.rm = TRUE)
    ) |>
    dplyr::select(dplyr::all_of(impact_case_keys()),
                  "anaesthesia_start_IMPACT", "procedure_start", "procedure_end",
                  "anaes_win_start",
                  "anaesthesia_end_IMPACT",
                  "proc_win_start", "proc_win_end",
                  "in_anaesthetic_room", "patient_in_room",
                  "induction", "intubation", "sad_inserted",
                  "block_performed", "sedation",
                  "phases_has_ETT", "phases_has_SAD",
                  "phases_has_block_umbrella", "phases_has_sedation_signal")

  result <- case_windows

  # -- 2. LDA-derived flags ---------------------------------------------
  if (!is.null(ldas_ds)) {
    lda_flags <- ldas_ds |>
      dplyr::select(dplyr::all_of(c(impact_case_keys(),
                                    "lda_type", "lda_description"))) |>
      impact_coerce_keys() |>
      dplyr::collect() |>
      dplyr::group_by(dplyr::across(dplyr::all_of(impact_case_keys()))) |>
      dplyr::summarise(
        lda_has_ETT = any(stringr::str_detect(
          .data$lda_type,
          stringr::regex("endotracheal tube", ignore_case = TRUE)
        ), na.rm = TRUE),
        lda_has_SAD = any(
          .data$lda_type == "Airway" &
            stringr::str_detect(
              .data$lda_description,
              stringr::regex("supraglottic", ignore_case = TRUE)
            ),
          na.rm = TRUE
        ),
        has_tracheostomy = any(stringr::str_detect(
          .data$lda_type,
          stringr::regex("tracheostomy", ignore_case = TRUE)
        ), na.rm = TRUE),
        lda_has_epidural = any(stringr::str_detect(
          .data$lda_type,
          stringr::regex("epidural catheter", ignore_case = TRUE)
        ), na.rm = TRUE),
        .groups = "drop"
      )
    result <- dplyr::left_join(result, lda_flags, by = impact_case_keys())
  } else {
    result <- result |>
      dplyr::mutate(
        lda_has_ETT = NA, lda_has_SAD = NA,
        has_tracheostomy = NA, lda_has_epidural = NA
      )
  }

  # -- 3. MAR-derived flags (regional, propofol / opioid infusion, ------
  #       structured TCI, NMB, anchor timestamps)
  if (!is.null(mar_ds)) {
    # Route matching is done case-insensitively against a normalised
    # (lowercased) administration_route column. Some sites/extracts emit
    # values like "intrathecal" / "Intrathecal " (trailing space) and a
    # case-sensitive %in% silently drops them.
    regional_routes_lc <- c("intrathecal", "epidural",
                            "perineural", "peripheral block",
                            "nerve catheter", "paravertebral",
                            "caudal block")
    pnb_routes_lc <- c("perineural", "peripheral block",
                       "nerve catheter", "paravertebral")
    neuraxial_opioids <- c("fentanyl", "morphine sulfate",
                           "diamorphine hydrochloride",
                           "alfentanil", "sufentanil")
    cohort_admissions <- unique(stats::na.omit(case_windows$admission_csn))

    # simple_generic_name is often NA for branded / specialised products
    # (e.g. Diprivan, Propofol-Lipuro, Ultiva), so simple_generic_name,
    # generic_name and medication_name are concatenated into a single
    # haystack (name_combined) for regex matching. Selecting only on
    # simple_generic_name silently drops those rows and underestimates
    # propofol / remifentanil / alfentanil infusion presence.
    mar_select_cols <- c("mrn", "admission_csn", "anaesthesia_csn",
                         "administration_route", "administration_action",
                         "pharmaceutical_class", "simple_generic_name",
                         "administration_date_time", "infusion_rate")
    mar_optional_cols <- intersect(c("generic_name", "medication_name",
                                     "tci_model"),
                                   names(mar_ds))
    mar_collected <- mar_ds |>
      dplyr::select(dplyr::all_of(c(mar_select_cols, mar_optional_cols))) |>
      impact_coerce_keys() |>
      dplyr::filter(.data$admission_csn %in% cohort_admissions) |>
      dplyr::collect()
    if (!"generic_name" %in% names(mar_collected)) {
      mar_collected$generic_name <- NA_character_
    }
    if (!"medication_name" %in% names(mar_collected)) {
      mar_collected$medication_name <- NA_character_
    }
    if (!"tci_model" %in% names(mar_collected)) {
      mar_collected$tci_model <- NA_character_
    }
    mar_collected <- mar_collected |>
      dplyr::mutate(
        administration_route_lc = stringr::str_to_lower(
          dplyr::coalesce(.data$administration_route, "")
        ),
        name_combined = paste(
          dplyr::coalesce(.data$simple_generic_name, ""),
          dplyr::coalesce(.data$generic_name, ""),
          dplyr::coalesce(.data$medication_name, ""),
          sep = " | "
        )
      )
    PROPOFOL_PAT   <- stringr::regex("propofol", ignore_case = TRUE)
    OPIATE_INF_PAT <- stringr::regex("remifentan|alfentan",
                                     ignore_case = TRUE)

    # Backfill MAR.anaesthesia_csn from the cohort case_windows for
    # admissions that have a single anaesthesia_csn. UCLH HospitalMar
    # sometimes records intrathecal admins with NA anaesthesia_csn
    # (depending on Epic ward vs theatre context); a strict 3-key
    # inner_join silently drops them and the case is misclassified as
    # has_spinal = FALSE. Backfill only when the admission has a single
    # anaesthesia_csn -- multi-case admissions still require MAR's own
    # anaesthesia_csn to disambiguate.
    admission_to_anaes <- case_windows |>
      dplyr::distinct(.data$mrn, .data$admission_csn, .data$anaesthesia_csn) |>
      dplyr::group_by(.data$mrn, .data$admission_csn) |>
      dplyr::filter(dplyr::n() == 1L) |>
      dplyr::ungroup() |>
      dplyr::rename(anaesthesia_csn_fill = "anaesthesia_csn")
    mar_collected <- mar_collected |>
      dplyr::left_join(admission_to_anaes, by = c("mrn", "admission_csn")) |>
      dplyr::mutate(
        anaesthesia_csn = dplyr::coalesce(.data$anaesthesia_csn,
                                          .data$anaesthesia_csn_fill)
      ) |>
      dplyr::select(-"anaesthesia_csn_fill")

    # Anaesthesia window for ALL MAR evidence (regional routes, infusions,
    # TCI, NMB and the anchor timestamps below):
    #   [anaes_win_start, anaesthesia_end_IMPACT]
    # where anaes_win_start = pmin(anaesthesia_start_IMPACT,
    #                             in_anaesthetic_room,
    #                             block_performed, induction,
    #                             patient_in_room).
    #
    # The lower bound is widened below the validated start because at UCLH
    # the MAR intrathecal admin is regularly stamped BEFORE the
    # anaesthesia_start button is clicked, sometimes by 2-30 minutes: the
    # spinal is performed in the anaesthetic room and anaesthesia_start is
    # back-filled once the patient is settled. block_performed is often NA
    # (not consistently clicked at UCLH).
    #
    # Validated (2026-06-02) on edge cases where the intrathecal LA was
    # charted 2-3 min before anaesthesia_start, block_performed was NA,
    # patient_in_room preceded the admin, and every independent channel
    # (airway from Phases or LDA, propofol, volatile, mechanical
    # ventilation, NMB, airway_conflict_flag) agreed there was no GA.
    # The downstream regional-route + LA-class / neuraxial-opioid filter
    # still applies, so widening the window does not admit unrelated MAR
    # rows. in_anaesthetic_room / patient_in_room are optional Phases
    # columns (degrade to NA if absent at a site).
    anaes_windows <- case_windows |>
      dplyr::select(dplyr::all_of(impact_case_keys()),
                    "anaes_win_start",
                    "anaesthesia_end_IMPACT")

    mar_anaes_win <- mar_collected |>
      dplyr::inner_join(anaes_windows, by = impact_case_keys()) |>
      dplyr::filter(.data$administration_date_time >= .data$anaes_win_start,
                    .data$administration_date_time <= .data$anaesthesia_end_IMPACT)

    mar_regional <- mar_anaes_win |>
      dplyr::filter(.data$administration_route_lc %in% regional_routes_lc) |>
      dplyr::filter(
        .data$pharmaceutical_class == "Local anaesthetics" |
          .data$simple_generic_name %in% neuraxial_opioids
      ) |>
      dplyr::group_by(dplyr::across(dplyr::all_of(impact_case_keys()))) |>
      dplyr::summarise(
        mar_has_spinal   = any(.data$administration_route_lc == "intrathecal"),
        mar_has_epidural = any(.data$administration_route_lc == "epidural"),
        mar_has_pnb      = any(.data$administration_route_lc %in% pnb_routes_lc),
        mar_has_caudal   = any(.data$administration_route_lc == "caudal block"),
        .groups = "drop"
      )
    result <- dplyr::left_join(result, mar_regional, by = impact_case_keys())

    # Propofol / opioid infusion within the anaesthesia window.
    # Propofol: name matches PROPOFOL_PAT, IV route, and either a
    # populated infusion_rate or an infusion-type administration_action.
    # Opioid (remifentanil / alfentanil): as above, and additionally any
    # row with a populated tci_model. Propofol TCI rows are handled by the
    # structured-TCI block below rather than here.
    mar_propofol_inf <- mar_anaes_win |>
      dplyr::filter(
        stringr::str_detect(.data$name_combined, PROPOFOL_PAT),
        .data$administration_route_lc == "intravenous") |>
      dplyr::filter(
        !is.na(.data$infusion_rate) |
          .data$administration_action %in% INFUSION_ACTIONS) |>
      dplyr::group_by(
        dplyr::across(dplyr::all_of(impact_case_keys()))) |>
      dplyr::summarise(mar_has_propofol_infusion = TRUE,
                       .groups = "drop")

    result <- dplyr::left_join(result, mar_propofol_inf,
                               by = impact_case_keys())

    mar_opioid_inf <- mar_anaes_win |>
      dplyr::filter(
        stringr::str_detect(.data$name_combined, OPIATE_INF_PAT),
        .data$administration_route_lc == "intravenous") |>
      dplyr::filter(
        !is.na(.data$tci_model) |
          !is.na(.data$infusion_rate) |
          .data$administration_action %in% INFUSION_ACTIONS) |>
      dplyr::group_by(
        dplyr::across(dplyr::all_of(impact_case_keys()))) |>
      dplyr::summarise(mar_has_opioid_infusion = TRUE,
                       .groups = "drop")

    result <- dplyr::left_join(result, mar_opioid_inf,
                               by = impact_case_keys())

    # Structured TCI documentation (HospitalMar tci_model), the successor
    # to the Measurements "TCI ..." flowsheet rows from 2024. Any row with
    # a populated tci_model counts, whatever its administration_action or
    # route, and whatever the model: propofol Eleveld / Marsh / Schnider /
    # Paedfusor and opioid Minto (remifentanil) / Maitre (alfentanil) are
    # all seen at UCLH (20261013). The drug (name_combined), not the model,
    # decides propofol vs opioid, so new models need no code change.
    # Sedation mixtures ("remifentanil in propofol 1% sedation mixture")
    # match both patterns and are classed as combo, mirroring the
    # flowsheet "TCI Prop Remi ..." names.
    mar_tci <- mar_anaes_win |>
      dplyr::filter(!is.na(.data$tci_model), trimws(.data$tci_model) != "") |>
      dplyr::mutate(
        .is_prop   = stringr::str_detect(.data$name_combined, PROPOFOL_PAT),
        .is_opioid = stringr::str_detect(.data$name_combined, OPIATE_INF_PAT)
      ) |>
      dplyr::group_by(dplyr::across(dplyr::all_of(impact_case_keys()))) |>
      dplyr::summarise(
        mar_has_tci_propofol = any(.data$.is_prop & !.data$.is_opioid),
        mar_has_tci_opioid   = any(.data$.is_opioid & !.data$.is_prop),
        mar_has_tci_combo    = any(.data$.is_prop & .data$.is_opioid),
        .groups = "drop"
      )

    result <- dplyr::left_join(result, mar_tci, by = impact_case_keys())

    # Neuromuscular blockers (NMB) -- any administration during the
    # anaesthesia window, IV route. Any NMB opens the GA gate
    # (has_general_anaesthesia == "GA") on its own, consistent with
    # MPOG's NMB-only subtype of "Anesthesia Technique: General".
    # Boluses are routine for NMB so we do NOT require infusion evidence
    # (unlike propofol). Matching is on simple_generic_name only, not
    # name_combined.
    #
    # Regex matches the active substance regardless of salt form
    # (e.g. "rocuronium bromide", "atracurium besilate",
    # "suxamethonium chloride"). The "suxameth" stem is used instead of
    # "sux" to avoid a false-positive match on ethosuximide
    # (an anti-epileptic). "cisatra" is included even though UCLH
    # doesn't currently use it -- future-proofs the filter.
    NMB_PATTERN <- stringr::regex(
      "rocur|atracur|cisatra|vecur|suxameth|succiny|mivacur|pancur",
      ignore_case = TRUE
    )
    mar_nmb_rows <- mar_anaes_win |>
      dplyr::filter(
        stringr::str_detect(
          dplyr::coalesce(.data$simple_generic_name, ""),
          NMB_PATTERN
        ),
        .data$administration_route_lc == "intravenous"
      )
    mar_nmb <- mar_nmb_rows |>
      dplyr::group_by(dplyr::across(dplyr::all_of(impact_case_keys()))) |>
      dplyr::summarise(
        has_nmb = TRUE,
        first_nmb_ts = min(.data$administration_date_time, na.rm = TRUE),
        .groups = "drop"
      )
    result <- dplyr::left_join(result, mar_nmb, by = impact_case_keys())

    # Earliest intrathecal LA admin per case. Anchor for the
    # spinal_GA_conversion rule (spinals only -- epidurals can be
    # topped up, PNBs are typically adjunctive, so they don't fit
    # the "block exhausted -> GA required" pattern).
    mar_spinal_first <- mar_anaes_win |>
      dplyr::filter(.data$administration_route_lc == "intrathecal",
                    .data$pharmaceutical_class == "Local anaesthetics") |>
      dplyr::group_by(dplyr::across(dplyr::all_of(impact_case_keys()))) |>
      dplyr::summarise(
        first_spinal_admin_ts = min(.data$administration_date_time,
                                    na.rm = TRUE),
        .groups = "drop"
      )
    result <- dplyr::left_join(result, mar_spinal_first,
                               by = impact_case_keys())

    # Earliest IV propofol admin per case (any admin including bolus).
    # Auto-captured -- useful when Phases.induction button isn't clicked.
    # Matches on name_combined so branded propofol products with NA
    # simple_generic_name (e.g. Diprivan) are caught.
    mar_propofol_first <- mar_anaes_win |>
      dplyr::filter(stringr::str_detect(.data$name_combined, PROPOFOL_PAT),
                    .data$administration_route_lc == "intravenous") |>
      dplyr::group_by(dplyr::across(dplyr::all_of(impact_case_keys()))) |>
      dplyr::summarise(
        first_propofol_iv_ts = min(.data$administration_date_time,
                                   na.rm = TRUE),
        .groups = "drop"
      )
    result <- dplyr::left_join(result, mar_propofol_first,
                               by = impact_case_keys())
  } else {
    result <- result |>
      dplyr::mutate(
        mar_has_spinal = NA, mar_has_epidural = NA,
        mar_has_pnb = NA, mar_has_caudal = NA,
        mar_has_propofol_infusion = NA,
        mar_has_opioid_infusion = NA,
        mar_has_tci_propofol = NA, mar_has_tci_opioid = NA,
        mar_has_tci_combo = NA,
        has_nmb = NA,
        first_nmb_ts          = as.POSIXct(NA, tz = "Europe/London"),
        first_spinal_admin_ts = as.POSIXct(NA, tz = "Europe/London"),
        first_propofol_iv_ts  = as.POSIXct(NA, tz = "Europe/London")
      )
  }

  # -- 4. IntraopMeas-derived flags (TCI flowsheets, ventilation, -------
  #       volatile)
  if (!is.null(intraop_ds)) {
    tci_propofol_questions <- c("TCI Propofol 1% Schnider Ce",
                                "TCI Propofol 1% Marsh Ce",
                                "TCI Propofol 2% Marsh Ce",
                                "TCI Propofol 2% Schnider Ce",
                                "TCI Propofol 1% Paedfusor Cp")
    tci_opioid_questions <- c("TCI Remifentanil Minto",
                              "TCI Alfentanil Maitre")
    tci_combo_questions <- c(
      "TCI Prop Remi 6mcg/ml Sed Mix Marsh",
      "TCI Prop Remi 4mcg/ml Schnider ",
      "TCI Prop Remi 2mcg/ml Schnider ",
      "TCI Prop Remi 2mcg/ml Sed Mix Marsh",
      "TCI Prop Remi 6mcg/ml Schnider ",
      "TCI Prop Remi 4mcg/ml Sed Mix Marsh",
      "TCI Prop Remi 5mcg/ml Sed Mix Marsh",
      "TCI Prop Remi 5mcg/ml Schnider ",
      "TCI Prop Remi 2mcg/ml Paedfusor ",
      "TCI Prop Remi 6mcg/ml Paedfusor ",
      "TCI Prop Remi 4mcg/ml Paedfusor ",
      "TCI Prop Remi 5mcg/ml Paedfusor "
    )
    # Mechanical-ventilation-specific flowsheet questions. ETCO2 and FiO2
    # are explicitly EXCLUDED because they can be recorded during sedation
    # via capnomask without any ventilation -- including them
    # mis-classifies sedation cases as ventilated, which then makes
    # (propofol infusion + capnomask) look like TIVA via has_tiva.
    # "PEEP/CPAP" is not used: PEEP alone does not distinguish a circuit
    # from a CPAP mask.
    vent_questions <- c("Vent Mode", "Tidal (Observed)")
    # "Vent Mode" tokens that indicate spontaneous or manual ventilation
    # (no mechanical support). Charted values can be compound, separated
    # by ";" (e.g. "SV;Optiflow", "VCV;SV"). A value is spontaneous only
    # when EVERY token (split on ";", trimmed, case-insensitive) is in
    # this list; any token outside it (VCV, PCV, PSV, SIMV, ...) marks the
    # row as mechanical, so mechanical evidence overrides spontaneous /
    # manual evidence charted in the same row.
    SPONTANEOUS_VENT_TOKENS <- c("MAN", "SV", "CPAP", "OPTIFLOW",
                                 "HIGH FLOW", "O2THERAPY", "OFF")
    is_spontaneous_vent_mode <- function(x) {
      tokens <- strsplit(toupper(dplyr::coalesce(x, "")), ";", fixed = TRUE)
      vapply(tokens, function(tk) {
        tk <- trimws(tk)
        tk <- tk[tk != ""]
        length(tk) > 0L && all(tk %in% SPONTANEOUS_VENT_TOKENS)
      }, logical(1))
    }
    # Volatile channels. Thresholds are set at the top of the function.
    volatile_questions <- c("MAC",
                            "Expired Sevoflurane",
                            "Expired Isoflurane",
                            "Expired Desflurane")
    all_intraop_questions <- c(tci_propofol_questions,
                               tci_opioid_questions,
                               tci_combo_questions,
                               vent_questions,
                               volatile_questions)

    cohort_anaes <- unique(stats::na.omit(case_windows$anaesthesia_csn))
    cohort_anaes_num <- suppressWarnings(as.numeric(cohort_anaes))
    cohort_anaes_num <- cohort_anaes_num[!is.na(cohort_anaes_num)]

    intraop_collected <- intraop_ds |>
      dplyr::filter(.data$anaesthesia_csn %in% cohort_anaes_num) |>
      dplyr::filter(.data$flowsheet_question_name %in% all_intraop_questions) |>
      dplyr::select("admission_csn", "anaesthesia_csn",
                    "flowsheet_question_name", "recorded_date", "value") |>
      dplyr::collect() |>
      dplyr::mutate(
        admission_csn   = as.character(.data$admission_csn),
        anaesthesia_csn = as.character(.data$anaesthesia_csn)
      )

    # Restrict to procedure window
    intraop_win <- intraop_collected |>
      dplyr::inner_join(
        case_windows |>
          dplyr::select(dplyr::all_of(impact_case_keys()),
                        "proc_win_start", "proc_win_end"),
        by = c("admission_csn", "anaesthesia_csn")
      ) |>
      dplyr::filter(.data$recorded_date >= .data$proc_win_start,
                    .data$recorded_date <= .data$proc_win_end) |>
      # Per-row ventilation-support signal (.is_vent_support): either a
      # "Vent Mode" value with at least one mechanical token (see
      # is_spontaneous_vent_mode), or a "Tidal (Observed)" reading above
      # tidal_volume_ml. An observed tidal volume needs a breathing
      # circuit with a flow sensor, so it indicates an airway even when the
      # charted mode is spontaneous (e.g. LMA + TIVA breathing
      # spontaneously).
      dplyr::mutate(
        .value_num = suppressWarnings(as.numeric(.data$value)),
        .is_mech_vent_mode =
          .data$flowsheet_question_name == "Vent Mode" &
          !is.na(.data$value) & trimws(.data$value) != "" &
          !is_spontaneous_vent_mode(.data$value),
        .is_tidal_support =
          .data$flowsheet_question_name == "Tidal (Observed)" &
          !is.na(.data$.value_num) & .data$.value_num > tidal_volume_ml,
        .is_vent_support = dplyr::coalesce(
          .data$.is_mech_vent_mode | .data$.is_tidal_support, FALSE)
      )

    presence_flags <- intraop_win |>
      dplyr::group_by(dplyr::across(dplyr::all_of(impact_case_keys()))) |>
      dplyr::summarise(
        intraop_has_tci_propofol = any(.data$flowsheet_question_name %in%
                                          tci_propofol_questions),
        intraop_has_tci_opioid   = any(.data$flowsheet_question_name %in%
                                          tci_opioid_questions),
        intraop_has_tci_combo    = any(.data$flowsheet_question_name %in%
                                          tci_combo_questions),
        # has_mechanical_ventilation: ANY .is_vent_support row (mechanical
        # Vent Mode token or tidal volume > tidal_volume_ml). No duration
        # requirement, so a single transient reading qualifies.
        has_mechanical_ventilation = any(.data$.is_vent_support),
        # has_mechanical_ventilation_support: the .is_vent_support rows
        # must span >= volatile_min_sustained_min (default 5 min, same
        # parameter as volatile). The span is max - min timestamp of the
        # qualifying rows, so a single transient row does not qualify, but
        # a case that ends on SV at emergence still does. This is the
        # ventilation signal that feeds the GA gate.
        has_mechanical_ventilation_support =
          sum(.data$.is_vent_support) > 0L &&
          as.numeric(difftime(
            max(.data$recorded_date[.data$.is_vent_support]),
            min(.data$recorded_date[.data$.is_vent_support]),
            units = "mins")) >= volatile_min_sustained_min,
        .groups = "drop"
      )
    result <- dplyr::left_join(result, presence_flags,
                               by = impact_case_keys())

    # Earliest ventilation timestamp per case (first_vent_ts): the first
    # .is_vent_support row. Auto-captured, so it is a reliable GA anchor
    # for spinal_GA_conversion even when the anaesthetist didn't click
    # induction / intubation / sad_inserted in a rushed conversion.
    vent_first <- intraop_win |>
      dplyr::filter(.data$.is_vent_support) |>
        dplyr::group_by(dplyr::across(dplyr::all_of(impact_case_keys()))) |>
        dplyr::summarise(
          first_vent_ts = min(.data$recorded_date, na.rm = TRUE),
          .groups = "drop"
        )
    result <- dplyr::left_join(result, vent_first,
                               by = impact_case_keys())

    # Sustained volatile detection. For each channel, readings are sorted
    # by time and split into runs of consecutive values strictly above
    # threshold; the run's duration is the span from its first to its last
    # timestamp (so a run needs >= 2 readings to score > 0). The longest
    # such run per channel is compared against volatile_min_sustained_min.
    volatile_rows <- intraop_win |>
      dplyr::filter(.data$flowsheet_question_name %in% volatile_questions) |>
      dplyr::mutate(
        channel   = dplyr::case_when(
          .data$flowsheet_question_name == "MAC"                 ~ "mac",
          .data$flowsheet_question_name == "Expired Sevoflurane" ~ "sevo_et",
          .data$flowsheet_question_name == "Expired Isoflurane"  ~ "iso_et",
          .data$flowsheet_question_name == "Expired Desflurane"  ~ "des_et"
        ),
        value_num = suppressWarnings(as.numeric(.data$value))
      ) |>
      dplyr::filter(!is.na(.data$value_num))

    max_sustained_above <- function(df, threshold) {
      df <- df[order(df$recorded_date), ]
      above <- df$value_num > threshold
      if (length(above) < 2 || !any(above)) return(0)
      runs <- rle(above)
      run_end_idx   <- cumsum(runs$lengths)
      run_start_idx <- run_end_idx - runs$lengths + 1
      durs <- vapply(seq_along(runs$lengths), function(i) {
        if (!runs$values[i]) return(0)
        s <- run_start_idx[i]; e <- run_end_idx[i]
        if (s == e) return(0)
        as.numeric(difftime(df$recorded_date[e], df$recorded_date[s],
                            units = "mins"))
      }, numeric(1))
      max(durs, na.rm = TRUE)
    }

    channel_summary <- function(channel_label, threshold) {
      sub <- volatile_rows |>
        dplyr::filter(.data$channel == channel_label)
      if (nrow(sub) == 0) {
        return(tibble::tibble(
          mrn = character(0),
          admission_csn = character(0),
          anaesthesia_csn = character(0),
          max_sustained_mins = numeric(0),
          max_value = numeric(0)
        ))
      }
      sub |>
        dplyr::group_by(dplyr::across(dplyr::all_of(impact_case_keys()))) |>
        dplyr::group_modify(function(d, key) {
          tibble::tibble(
            max_sustained_mins = max_sustained_above(d, threshold),
            max_value          = max(d$value_num, na.rm = TRUE)
          )
        }) |>
        dplyr::ungroup()
    }

    mac_summary  <- channel_summary("mac",     MAC_THRESHOLD) |>
      dplyr::rename(mac_max_sustained_mins = "max_sustained_mins",
                    mac_max = "max_value")
    sevo_summary <- channel_summary("sevo_et", SEVO_ET_THRESHOLD) |>
      dplyr::rename(sevo_et_max_sustained_mins = "max_sustained_mins",
                    sevo_et_max = "max_value")
    iso_summary  <- channel_summary("iso_et",  ISO_ET_THRESHOLD) |>
      dplyr::rename(iso_et_max_sustained_mins = "max_sustained_mins",
                    iso_et_max = "max_value")
    des_summary  <- channel_summary("des_et",  DES_ET_THRESHOLD) |>
      dplyr::rename(des_et_max_sustained_mins = "max_sustained_mins",
                    des_et_max = "max_value")

    volatile_evidence <- mac_summary |>
      dplyr::full_join(sevo_summary, by = impact_case_keys()) |>
      dplyr::full_join(iso_summary,  by = impact_case_keys()) |>
      dplyr::full_join(des_summary,  by = impact_case_keys()) |>
      dplyr::mutate(
        mac_max_sustained_mins     = dplyr::coalesce(.data$mac_max_sustained_mins,     0),
        sevo_et_max_sustained_mins = dplyr::coalesce(.data$sevo_et_max_sustained_mins, 0),
        iso_et_max_sustained_mins  = dplyr::coalesce(.data$iso_et_max_sustained_mins,  0),
        des_et_max_sustained_mins  = dplyr::coalesce(.data$des_et_max_sustained_mins,  0),
        volatile_maintained =
          (.data$mac_max_sustained_mins     >= volatile_min_sustained_min) |
          (.data$sevo_et_max_sustained_mins >= volatile_min_sustained_min) |
          (.data$iso_et_max_sustained_mins  >= volatile_min_sustained_min) |
          (.data$des_et_max_sustained_mins  >= volatile_min_sustained_min),
        volatile_max_sustained_mins = pmax(
          .data$mac_max_sustained_mins,
          .data$sevo_et_max_sustained_mins,
          .data$iso_et_max_sustained_mins,
          .data$des_et_max_sustained_mins,
          na.rm = TRUE
        ),
        volatile_agent_detected = dplyr::case_when(
          .data$sevo_et_max_sustained_mins >= volatile_min_sustained_min ~ "sevoflurane",
          .data$iso_et_max_sustained_mins  >= volatile_min_sustained_min ~ "isoflurane",
          .data$des_et_max_sustained_mins  >= volatile_min_sustained_min ~ "desflurane",
          .data$mac_max_sustained_mins     >= volatile_min_sustained_min ~ "unspecified_MAC_only",
          TRUE                                                              ~ NA_character_
        )
      )

    result <- dplyr::left_join(result, volatile_evidence,
                               by = impact_case_keys())
  } else {
    result <- result |>
      dplyr::mutate(
        intraop_has_tci_propofol = NA, intraop_has_tci_opioid = NA,
        intraop_has_tci_combo = NA,
        has_mechanical_ventilation = NA,
        has_mechanical_ventilation_support = NA,
        volatile_maintained = NA,
        volatile_agent_detected = NA_character_,
        first_vent_ts = as.POSIXct(NA, tz = "Europe/London")
      )
  }

  # -- 5. Final flags and factors ---------------------------------------
  na_to_false <- function(x) dplyr::coalesce(x, FALSE)

  result <- result |>
    dplyr::mutate(
      # Resolve missing-source NAs to FALSE for boolean logic
      lda_has_ETT                = na_to_false(.data$lda_has_ETT),
      lda_has_SAD                = na_to_false(.data$lda_has_SAD),
      has_tracheostomy           = na_to_false(.data$has_tracheostomy),
      lda_has_epidural           = na_to_false(.data$lda_has_epidural),
      mar_has_spinal             = na_to_false(.data$mar_has_spinal),
      mar_has_epidural           = na_to_false(.data$mar_has_epidural),
      mar_has_pnb                = na_to_false(.data$mar_has_pnb),
      mar_has_caudal             = na_to_false(.data$mar_has_caudal),
      mar_has_propofol_infusion  = na_to_false(.data$mar_has_propofol_infusion),
      mar_has_opioid_infusion    = na_to_false(.data$mar_has_opioid_infusion),
      has_nmb                    = na_to_false(.data$has_nmb),
      has_mechanical_ventilation = na_to_false(.data$has_mechanical_ventilation),
      has_mechanical_ventilation_support =
        na_to_false(.data$has_mechanical_ventilation_support),
      volatile_maintained        = na_to_false(.data$volatile_maintained),
      intraop_has_tci_propofol   = na_to_false(.data$intraop_has_tci_propofol),
      intraop_has_tci_opioid     = na_to_false(.data$intraop_has_tci_opioid),
      intraop_has_tci_combo      = na_to_false(.data$intraop_has_tci_combo),
      mar_has_tci_propofol       = na_to_false(.data$mar_has_tci_propofol),
      mar_has_tci_opioid         = na_to_false(.data$mar_has_tci_opioid),
      mar_has_tci_combo          = na_to_false(.data$mar_has_tci_combo),

      # TCI evidence by source (flowsheet rows up to 2024, HospitalMar
      # tci_* fields from 2024). Diagnostic: shows how many cases each
      # source contributes.
      .tci_flowsheet = .data$intraop_has_tci_propofol |
                       .data$intraop_has_tci_opioid |
                       .data$intraop_has_tci_combo,
      .tci_mar       = .data$mar_has_tci_propofol |
                       .data$mar_has_tci_opioid |
                       .data$mar_has_tci_combo,
      has_tci = .data$.tci_flowsheet | .data$.tci_mar,
      tci_source = factor(
        dplyr::case_when(
          .data$.tci_flowsheet & .data$.tci_mar ~ "Both",
          .data$.tci_flowsheet                  ~ "Flowsheet",
          .data$.tci_mar                        ~ "HospitalMar",
          TRUE                                  ~ "None"
        ),
        levels = c("Flowsheet", "HospitalMar", "Both", "None")
      ),



      # Regional subtypes
      has_spinal    = .data$mar_has_spinal,
      has_epidural  = .data$mar_has_epidural | .data$lda_has_epidural,
      has_caudal    = .data$mar_has_caudal,
      has_pnb       = .data$mar_has_pnb,
      has_neuraxial = .data$has_spinal | .data$has_epidural | .data$has_caudal,
      has_block     = .data$has_neuraxial | .data$has_pnb |
                      .data$phases_has_block_umbrella,

      # Propofol / opioid infusion presence: TCI from either the flowsheet
      # rows or HospitalMar tci_model (combo rows count for both drugs),
      # or a MAR infusion row (infusion_rate / infusion-type action), which
      # covers propofol run without a flowsheet TCI question (e.g. Eleveld).
      has_propofol_infusion = .data$intraop_has_tci_propofol |
                            .data$intraop_has_tci_combo |
                            .data$mar_has_tci_propofol |
                            .data$mar_has_tci_combo |
                            .data$mar_has_propofol_infusion,
      has_opioid_infusion = .data$intraop_has_tci_opioid |
                            .data$intraop_has_tci_combo |
                            .data$mar_has_tci_opioid |
                            .data$mar_has_tci_combo |
                            .data$mar_has_opioid_infusion,

      # GA gate. "GA" when ANY of: sustained volatile, IV NMB, or sustained
      # mechanical-ventilation support. (The propofol + ventilation term is
      # subsumed by the ventilation term and kept for readability.) Airway
      # documentation alone, and a propofol infusion alone, do NOT open the
      # gate. Uses has_mechanical_ventilation_support, NOT the broad
      # has_mechanical_ventilation, so a transient ventilation blip is not
      # treated as GA.
      has_general_anaesthesia = factor(
        dplyr::case_when(
          (.data$volatile_maintained | .data$has_nmb | .data$has_mechanical_ventilation_support |
             (.data$has_propofol_infusion & .data$has_mechanical_ventilation_support)) ~ "GA",
          TRUE ~ "no_GA_evidence"),
        levels = c("GA", "no_GA_evidence")
      ),

      # Diagnostic for contradictory airway documentation (macro misclicks):
      #   LDA_conflict        - LDA records both an ETT and a supraglottic
      #   phases_LDA_conflict - Phases says one device, LDA says the other
      #   phases_conflict     - Phases has both intubation and sad_inserted
      # NA when there is no conflict. Consumed by the airway-type
      # resolution below.
      airway_conflict_flag = factor(
        dplyr::case_when(.data$lda_has_ETT & .data$lda_has_SAD ~ "LDA_conflict",
                  .data$phases_has_SAD & .data$lda_has_ETT ~ "phases_LDA_conflict",
                  .data$phases_has_ETT & .data$lda_has_SAD ~ "phases_LDA_conflict",
                  .data$phases_has_ETT & .data$phases_has_SAD ~ "phases_conflict",
                  TRUE ~ NA),
        levels = c("LDA_conflict", "phases_LDA_conflict", "phases_conflict")),

      # TIVA: a propofol infusion (TCI or MAR infusion row) AND the GA gate
      # open. A spontaneously-breathing regional / sedation case on
      # propofol with no volatile, NMB or sustained ventilation support is
      # therefore not called TIVA.
      has_tiva = .data$has_propofol_infusion &
                        .data$has_general_anaesthesia == "GA",

      # Propofol sedation: a propofol infusion (TCI or MAR infusion row,
      # despite the "tci" in the name) with the GA gate closed.
      has_tci_sedation = .data$has_propofol_infusion &
                          .data$has_general_anaesthesia != "GA",

      # Alias for readability (not included in the output)
      has_volatile = .data$volatile_maintained,

      # Sedation signal (Phases.sedation) -- only counts when the GA gate
      # is closed
      has_sedation = .data$phases_has_sedation_signal &
        .data$has_general_anaesthesia != "GA",

      # Spinal-to-GA conversion: spinal placed, then unplanned GA later.
      # Spinal anchor: first intrathecal LA admin from MAR (drug
      # admin is auto-captured even when Phases buttons are skipped).
      # GA anchor: earliest of any GA-related timestamp -- Phases clicks
      # (induction / intubation / sad_inserted, unreliable in a rushed
      # conversion), MAR first IV propofol (auto), MAR first NMB (auto),
      # IntraopMeas first vent param (auto). The auto-captured signals
      # are the safety net for cases where the anaesthetist didn't
      # click the Phases timestamp buttons during the conversion.
      .ga_started_ts = pmin(
        .data$induction, .data$intubation, .data$sad_inserted,
        .data$first_propofol_iv_ts, .data$first_nmb_ts,
        .data$first_vent_ts,
        na.rm = TRUE
      ),
      .spinal_gap_min = as.numeric(difftime(
        .data$.ga_started_ts,
        .data$first_spinal_admin_ts,
        units = "mins"
      )),
      # Strict chronology: spinal placed BEFORE procedure start
      # AND GA started AFTER procedure start. Rules out planned
      # combined cases where everything happens pre-procedure.
      .spinal_before_proc_start =
        !is.na(.data$first_spinal_admin_ts) &
        !is.na(.data$procedure_start) &
        .data$first_spinal_admin_ts < .data$procedure_start,
      .ga_after_proc_start =
        !is.na(.data$.ga_started_ts) & !is.na(.data$procedure_start) &
        .data$.ga_started_ts > .data$procedure_start,
      spinal_GA_conversion =
        .data$has_spinal & .data$has_general_anaesthesia == "GA" &
        !is.na(.data$first_spinal_admin_ts) &
        !is.na(.data$.ga_started_ts) &
        (
          # Condition 1: GA started > conversion_gap_min (default 30 min)
          # after the spinal admin
          (!is.na(.data$.spinal_gap_min) &
             .data$.spinal_gap_min > conversion_gap_min) |
          # Condition 2: spinal pre-procedure, GA post-procedure-start
          (.data$.spinal_before_proc_start &
             .data$.ga_after_proc_start)
        )
    )

  # MPOG-aligned factors and IMPACT summary factors
  result <- result |>
    dplyr::mutate(
      # Airway type. "None" when the GA gate is closed (mirrors the "None"
      # level of the other technique factors). When the gate is open the
      # resolution order is: documented conflicts first (LDA wins over
      # Phases; Phases-only conflict -> Unknown), then tracheostomy, then
      # LDA ETT / SAD, then Phases ETT / SAD; a GA case with no airway
      # documented at all (e.g. facemask volatile) is "Unknown".
      # airway_conflict_flag is NA when there is no conflict, so it is
      # compared with %in% rather than ==.
      general_airway_technique_IMPACT = factor(
        dplyr::case_when(
          .data$has_general_anaesthesia != "GA" ~ "None",
          # LDA records both devices -> assume ETT
          .data$airway_conflict_flag %in% "LDA_conflict" ~ "ETT",
          # Phases vs LDA disagreement -> prefer LDA
          .data$airway_conflict_flag %in% "phases_LDA_conflict" &
            .data$lda_has_ETT ~ "ETT",
          .data$airway_conflict_flag %in% "phases_LDA_conflict" &
            .data$lda_has_SAD ~ "LMA",
          # Phases records both devices and LDA cannot arbitrate
          .data$airway_conflict_flag %in% "phases_conflict" ~ "Unknown",
          # Tracheostomy from LDA
          .data$has_tracheostomy ~ "Tracheostomy",
          # ETT and LMA allocation from LDAs
          .data$lda_has_ETT ~ "ETT",
          .data$lda_has_SAD ~ "LMA",
          # ETT and LMA allocation from Phases
          .data$phases_has_ETT ~ "ETT",
          .data$phases_has_SAD ~ "LMA",
          # GA gate open but no airway documented
          TRUE ~ "Unknown"
        ),
        levels = c("ETT", "LMA", "Tracheostomy", "Unknown", "None")
      ),
      neuraxial_technique_IMPACT = factor(
        dplyr::case_when(
          .data$has_spinal & .data$has_epidural ~ "CSE",
          .data$has_spinal                       ~ "Spinal",
          .data$has_epidural                     ~ "Epidural",
          .data$has_caudal                       ~ "Caudal",
          TRUE                                    ~ "None"
        ),
        levels = c("Spinal", "Epidural", "CSE", "Caudal", "None")
      ),
      pnb_technique_IMPACT = factor(
        dplyr::case_when(
          .data$has_pnb ~ "Peripheral nerve block",
          TRUE          ~ "None"
        ),
        levels = c("Peripheral nerve block", "None")
      ),
      sedation_technique_IMPACT = factor(
        dplyr::case_when(
          .data$has_tci_sedation ~ "TCI Sedation",
          .data$has_sedation      ~ "Sedation - other",
          TRUE                    ~ "None"
        ),
        levels = c("TCI Sedation", "Sedation - other", "None")
      ),

      # Primary anaesthesia type. general_airway_technique_IMPACT is
      # "None" exactly when the GA gate is closed, so `!= "None"` means
      # "GA evidence present" (including GA with an undocumented airway).
      anaesthesia_type_IMPACT = factor(
        dplyr::case_when(
          # GA + neuraxial (any neuraxial technique present)
          .data$general_airway_technique_IMPACT != "None" &
            .data$neuraxial_technique_IMPACT != "None" ~ "Combined GA + Neuraxial",
          # GA + peripheral nerve block
          .data$general_airway_technique_IMPACT != "None" &
            .data$pnb_technique_IMPACT != "None" ~ "Combined GA + Peripheral nerve block",
          # GA only
          .data$general_airway_technique_IMPACT != "None" ~ "GA",
          # Neuraxial only (no GA)
          .data$neuraxial_technique_IMPACT != "None" ~ "Neuraxial",
          # Peripheral nerve block only (no GA)
          .data$pnb_technique_IMPACT != "None" ~ "Peripheral nerve block only",
          # Sedation (propofol sedation or Phases sedation signal)
          .data$sedation_technique_IMPACT != "None" ~ "Sedation",
          TRUE ~ "Local/Unknown"
        ),
        # NB: "Sedation" (not "Sedation / MAC"). In UK anaesthesia "MAC"
        # is universally Minimum Alveolar Concentration, so the US-style
        # "MAC" abbreviation would be actively misleading. Renamed
        # 2026-06-12.
        levels = c(
          "Combined GA + Neuraxial",
          "Combined GA + Peripheral nerve block",
          "GA",
          "Neuraxial",
          "Peripheral nerve block only",
          "Sedation",
          "Local/Unknown"
        )
      ),

      # Maintenance method.
      #   Mixed    - has_tiva AND volatile_maintained
      #   Volatile - volatile_maintained only
      #   TIVA     - has_tiva only (propofol infusion + GA gate open)
      #   Maintenance unspecified - GA gate open but neither volatile nor
      #              TIVA evidence (e.g. GA by NMB or ventilation support
      #              alone). There is no "assumed TIVA" path: an airway
      #              alone is too weak to call TIVA, so the agent is left
      #              unspecified.
      #   None     - GA gate closed
      maintenance_unknown = .data$has_general_anaesthesia == "GA" &
                      !.data$volatile_maintained & !.data$has_tiva,
      anaesthesia_maintenance_IMPACT = factor(
        dplyr::case_when(
          .data$has_tiva & .data$volatile_maintained ~ "Mixed",
          .data$volatile_maintained                          ~ "Volatile",
          .data$has_tiva                              ~ "TIVA",
          .data$maintenance_unknown                         ~ "Maintenance unspecified",
          TRUE                                                ~ "None"
        ),
        levels = c("Volatile", "TIVA", "Mixed",
                   "Maintenance unspecified",
                   "None")
      )
    )

  result |>
    dplyr::select(
      dplyr::all_of(impact_case_keys()),
      # Airway flags
      "has_tracheostomy",
      # Regional flags
      "has_spinal", "has_epidural", "has_caudal",
      "has_pnb", "has_neuraxial", "has_block",
      # Sedation
      "has_sedation",
      # Neuromuscular blocker
      "has_nmb",
      # Maintenance flags
      "has_general_anaesthesia",
      "has_mechanical_ventilation", "has_mechanical_ventilation_support",
      "has_propofol_infusion", "has_opioid_infusion",
      "has_tci", "tci_source",
      "has_tiva",
      "has_tci_sedation",
      "has_sedation",
      "volatile_maintained", "volatile_agent_detected",
      # Anchor timestamps used by spinal_GA_conversion
      "first_spinal_admin_ts", "first_propofol_iv_ts",
      "first_nmb_ts", "first_vent_ts",
      # Diagnostics
      "airway_conflict_flag", "spinal_GA_conversion",
      # MPOG-aligned factors
      "general_airway_technique_IMPACT", "neuraxial_technique_IMPACT",
      "pnb_technique_IMPACT", "sedation_technique_IMPACT",
      # IMPACT summary factors
      "anaesthesia_type_IMPACT", "anaesthesia_maintenance_IMPACT"
    ) |>
    impact_to_london()
}
