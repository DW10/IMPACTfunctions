# Hand-built fixtures for the calculate_anaesthesia_*() family. The synthetic
# dataset has no Phases or LDAs table (#91), so each case below is built to
# exercise one rule. Tables are arrow Tables, like the real data, so the lazy
# code paths run.
#
# Case | anaesthesia_csn | What it tests
#    1 | 1  | GA: ETT (LDA + Phases), sustained sevoflurane, mechanical vent, NMB -> Volatile
#    2 | 2  | GA: LMA (LDA "Airway" supraglottic), propofol infusion, tidal volume support -> TIVA
#    3 | 3  | Spinal only. Route "Intrathecal " (trailing space), charted before anaesthesia_start; SV only
#    4 | 4  | Propofol infusion ("Rate Verify"), Phases sedation, Vent Mode ";" (not mechanical) -> sedation
#    5 | 5  | Spinal then NMB 75 min later, branded NMB (no simple_generic_name) -> spinal_GA_conversion
#    6 | 6  | GA by PCV ventilation only; LDA ETT vs Phases SAD conflict; perineural block -> GA + PNB
#    7 | 7  | Two isolated sevoflurane readings 20 min apart -> not sustained when max_gap_min = 15
#    8 | 8  | Admission 108 has two cases; MAR intrathecal row with NA anaesthesia_csn is NOT filled
#    9 | 9  | Second case of admission 108
#   10 | 10 | Single-case admission; MAR intrathecal row with NA anaesthesia_csn IS filled -> spinal
#   11 | 11 | NMB only + LDA tracheostomy -> GA, Tracheostomy, Maintenance unspecified
#   12 | 12 | TCI combo flowsheet ("... Schnider " trailing space) + LDA epidural catheter -> epidural + propofol sedation
#   13 | 13 | MAR tci_model propofol + sustained iso and des + NMB -> "multiple" agents, Mixed
#   14 | 14 | Opioid-only spinal (intrathecal diamorphine), then NMB 60 min later -> spinal flagged, but no conversion (opioid is not the anchor)
#   15 | 15 | "Stopped" propofol row only + NMB -> no propofol infusion (Stopped no longer counts)

anaes_t <- function(hhmm) as.POSIXct(paste("2026-01-05", hhmm), tz = "UTC")

anaes_case_ids <- tibble::tibble(
  mrn = paste0("M", c(1:7, 8, 8, 10:15)),
  admission_csn = c(101:107, 108, 108, 110:115),
  anaesthesia_csn = c(1:15)
)

anaes_phases_tbl <- anaes_case_ids %>%
  dplyr::mutate(
    patient_sent_to_theatres = anaes_t("07:30"),
    in_anaesthetic_room = anaes_t("07:50"),
    anaesthesia_start = anaes_t("08:00"),
    anaesthesia_ready = anaes_t("08:20"),
    patient_in_room = anaes_t("08:25"),
    procedure_start = anaes_t("08:30"),
    procedure_end = anaes_t("10:00"),
    patient_out_of_room = anaes_t("10:10"),
    anaesthesia_end = anaes_t("10:15"),
    in_recovery = anaes_t("10:20"),
    induction = dplyr::if_else(anaesthesia_csn %in% c(1, 2, 6, 13), anaes_t("08:05"), as.POSIXct(NA, tz = "UTC")),
    intubation = dplyr::case_when(anaesthesia_csn == 1 ~ anaes_t("08:10"),
                                  anaesthesia_csn == 5 ~ anaes_t("09:16"),
                                  .default = as.POSIXct(NA, tz = "UTC")),
    sad_inserted = dplyr::if_else(anaesthesia_csn %in% c(2, 6), anaes_t("08:10"), as.POSIXct(NA, tz = "UTC")),
    block_performed = as.POSIXct(NA, tz = "UTC"),
    sedation = dplyr::if_else(anaesthesia_csn == 4, anaes_t("08:15"), as.POSIXct(NA, tz = "UTC"))
  )

anaes_ldas_tbl <- tibble::tribble(
  ~anaesthesia_csn, ~lda_type,                 ~lda_description,
  1,                "Endotracheal Tube",       "ETT 8.0",
  2,                "Airway",                  "Supraglottic airway i-gel 4",
  6,                "Endotracheal Tube",       "ETT 7.0",
  11,               "Tracheostomy",            "Shiley 8",
  12,               "Epidural Catheter",       "Lumbar epidural"
) %>%
  dplyr::left_join(anaes_case_ids, by = "anaesthesia_csn") %>%
  dplyr::select(mrn, admission_csn, anaesthesia_csn, lda_type, lda_description)

anaes_mar_row <- function(csn, route, drug, time, class = "Other", action = "Given",
                          generic = NA_character_, medication = NA_character_,
                          rate = NA_real_, tci = NA_character_, admission = NULL, mrn = NULL) {
  ids <- anaes_case_ids[anaes_case_ids$anaesthesia_csn %in% csn, ]
  tibble::tibble(
    mrn = mrn %||% ids$mrn,
    admission_csn = admission %||% ids$admission_csn,
    anaesthesia_csn = csn,
    administration_route = route,
    administration_action = action,
    pharmaceutical_class = class,
    simple_generic_name = drug,
    generic_name = generic,
    medication_name = medication,
    administration_date_time = anaes_t(time),
    infusion_rate = rate,
    tci_model = tci
  )
}

anaes_mar_tbl <- dplyr::bind_rows(
  anaes_mar_row(1, "Intravenous", "rocuronium bromide", "08:05", class = "Neuromuscular blockers"),
  anaes_mar_row(2, "Intravenous", "propofol", "08:05"),
  anaes_mar_row(2, "Intravenous", "propofol", "08:30", action = "Rate Change", rate = 400),
  anaes_mar_row(3, "Intrathecal ", "bupivacaine hydrochloride", "07:58", class = "Local anaesthetics"),
  anaes_mar_row(4, "Intravenous", "propofol", "08:30", action = "Rate Verify"),
  anaes_mar_row(5, "Intrathecal", "bupivacaine hydrochloride", "08:00", class = "Local anaesthetics"),
  anaes_mar_row(5, "Intravenous", NA_character_, "09:15", medication = "Esmeron (rocuronium) 10mg/ml"),
  anaes_mar_row(6, "Perineural", "levobupivacaine", "08:10", class = "Local anaesthetics"),
  # Case 8/9: admission with two cases, row has no anaesthesia_csn
  anaes_mar_row(NA_real_, "Intrathecal", "bupivacaine hydrochloride", "08:00",
                class = "Local anaesthetics", admission = 108, mrn = "M8"),
  # Case 10: single-case admission, row has no anaesthesia_csn
  anaes_mar_row(NA_real_, "Intrathecal", "bupivacaine hydrochloride", "08:00",
                class = "Local anaesthetics", admission = 110, mrn = "M10"),
  anaes_mar_row(11, "Intravenous", "atracurium besilate", "08:10"),
  anaes_mar_row(13, "Intravenous", "propofol", "08:05", action = "Given", tci = "Eleveld"),
  anaes_mar_row(13, "Intravenous", "rocuronium bromide", "08:06"),
  anaes_mar_row(14, "Intrathecal", "diamorphine hydrochloride", "08:00", class = "Opioid analgesics"),
  anaes_mar_row(14, "Intravenous", "rocuronium bromide", "09:00"),
  anaes_mar_row(15, "Intravenous", "propofol", "08:30", action = "Stopped"),
  anaes_mar_row(15, "Intravenous", "suxamethonium chloride", "08:05")
)

anaes_fs_series <- function(csn, question, from, to, by_min, value) {
  times <- seq(anaes_t(from), anaes_t(to), by = by_min * 60)
  ids <- anaes_case_ids[anaes_case_ids$anaesthesia_csn == csn, ]
  tibble::tibble(admission_csn = ids$admission_csn, anaesthesia_csn = csn,
                 flowsheet_question_name = question, recorded_date = times,
                 value = as.character(value))
}

anaes_measurements_tbl <- dplyr::bind_rows(
  anaes_fs_series(1, "Expired Sevoflurane", "08:30", "10:00", 5, 2.0),
  anaes_fs_series(1, "Vent Mode", "08:30", "10:00", 5, "VCV"),
  anaes_fs_series(2, "Tidal (Observed)", "08:30", "09:30", 5, 400),
  anaes_fs_series(2, "Vent Mode", "08:30", "09:30", 5, "SV"),
  anaes_fs_series(3, "Vent Mode", "08:30", "10:00", 10, "SV;Optiflow"),
  anaes_fs_series(4, "Vent Mode", "08:30", "10:00", 10, ";"),
  anaes_fs_series(5, "Vent Mode", "09:20", "10:00", 5, "VCV;SV"),
  anaes_fs_series(6, "Vent Mode", "08:30", "10:00", 5, "PCV"),
  anaes_fs_series(7, "Expired Sevoflurane", "08:30", "08:30", 5, 2.0),
  anaes_fs_series(7, "Expired Sevoflurane", "08:50", "08:50", 5, 2.0),
  anaes_fs_series(12, "TCI Prop Remi 4mcg/ml Schnider ", "08:30", "09:30", 15, 2),
  anaes_fs_series(13, "Expired Isoflurane", "08:30", "09:00", 5, 1.0),
  anaes_fs_series(13, "Expired Desflurane", "09:10", "10:00", 5, 6.0)
)

anaes_phases <- arrow::arrow_table(anaes_phases_tbl)
anaes_ldas <- arrow::arrow_table(anaes_ldas_tbl)
anaes_mar <- arrow::arrow_table(anaes_mar_tbl)
anaes_measurements <- arrow::arrow_table(anaes_measurements_tbl)
anaes_dataset <- anaes_case_ids
