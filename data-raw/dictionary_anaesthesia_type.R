## Lookup values used by the calculate_anaesthesia_*() family.
##
## Built here rather than read from the shared IMPACT dictionary sheet (see
## IMPACT_dicts.R) while the family is new. Move it to the sheet once the
## values are agreed.
##
## Columns:
##   category - which part of the classification uses the value
##   group    - the sub-type within the category (eg the route group)
##   value    - the string matched against the data. `match` says how.
##   match    - "exact" (case-insensitive, trimmed) or "regex" (case-insensitive)

library(tibble)
library(dplyr)

dictionary_anaesthesia_type <- bind_rows(

  # HospitalMar administration_route values for regional techniques
  tibble(category = "regional_route", group = "spinal",   value = "intrathecal",      match = "exact"),
  tibble(category = "regional_route", group = "epidural", value = "epidural",         match = "exact"),
  tibble(category = "regional_route", group = "caudal",   value = "caudal block",     match = "exact"),
  tibble(category = "regional_route", group = "pnb",
         value = c("perineural", "peripheral block", "nerve catheter", "paravertebral"),
         match = "exact"),

  # HospitalMar administration_route values for intravenous drugs (infusions,
  # TCI and neuromuscular blockers)
  tibble(category = "iv_route", group = "intravenous", value = "intravenous", match = "exact"),

  # Drugs that make a regional-route administration count as a block
  tibble(category = "regional_drug", group = "local_anaesthetic_class", value = "Local anaesthetics", match = "exact"),
  tibble(category = "regional_drug", group = "neuraxial_opioid",
         value = "fentanyl|alfentanil|sufentanil|morphine|diamorphine", match = "regex"),

  # Drug name patterns, matched against simple_generic_name, generic_name and
  # medication_name together. "suxameth" rather than "sux" avoids ethosuximide,
  # and "succinylcholine" rather than "succiny" avoids succinylated gelatin
  # (Gelofusine).
  tibble(category = "drug", group = "propofol",        value = "propofol",           match = "regex"),
  tibble(category = "drug", group = "opioid_infusion", value = "remifentan|alfentan", match = "regex"),
  tibble(category = "drug", group = "nmb",
         value = "rocur|atracur|cisatra|vecur|suxameth|succinylcholine|mivacur|pancur", match = "regex"),

  # administration_action values that show an infusion is running.
  # "Stopped" is deliberately not included.
  tibble(category = "infusion_action", group = "infusion",
         value = c("Target Concentration Changed", "Rate Change", "New Bag",
                   "Restarted", "Dose Documentation", "Continued from Pre",
                   "Rate Verify"),
         match = "exact"),

  # Measurements flowsheet_question_name values for TCI (used until 2024,
  # when TCI moved to HospitalMar tci_model)
  tibble(category = "tci_flowsheet", group = "propofol",
         value = c("TCI Propofol 1% Schnider Ce", "TCI Propofol 1% Marsh Ce",
                   "TCI Propofol 2% Marsh Ce", "TCI Propofol 2% Schnider Ce",
                   "TCI Propofol 1% Paedfusor Cp"),
         match = "exact"),
  tibble(category = "tci_flowsheet", group = "opioid",
         value = c("TCI Remifentanil Minto", "TCI Alfentanil Maitre"),
         match = "exact"),
  tibble(category = "tci_flowsheet", group = "combo",
         value = c("TCI Prop Remi 6mcg/ml Sed Mix Marsh", "TCI Prop Remi 4mcg/ml Schnider",
                   "TCI Prop Remi 2mcg/ml Schnider", "TCI Prop Remi 2mcg/ml Sed Mix Marsh",
                   "TCI Prop Remi 6mcg/ml Schnider", "TCI Prop Remi 4mcg/ml Sed Mix Marsh",
                   "TCI Prop Remi 5mcg/ml Sed Mix Marsh", "TCI Prop Remi 5mcg/ml Schnider",
                   "TCI Prop Remi 2mcg/ml Paedfusor", "TCI Prop Remi 6mcg/ml Paedfusor",
                   "TCI Prop Remi 4mcg/ml Paedfusor", "TCI Prop Remi 5mcg/ml Paedfusor"),
         match = "exact"),

  # Ventilation flowsheets. ETCO2 and FiO2 are not used: they are charted
  # during capnomask sedation without any ventilation.
  tibble(category = "ventilation_flowsheet", group = "mode",  value = "Vent Mode",        match = "exact"),
  tibble(category = "ventilation_flowsheet", group = "tidal", value = "Tidal (Observed)", match = "exact"),

  # "Vent Mode" tokens that mean spontaneous or manual breathing
  tibble(category = "spontaneous_vent_token", group = "spontaneous",
         value = c("MAN", "SV", "CPAP", "OPTIFLOW", "HIGH FLOW", "O2THERAPY", "OFF"),
         match = "exact"),

  # Volatile flowsheets. Thresholds are arguments of
  # calculate_anaesthesia_volatile_evidence().
  tibble(category = "volatile_flowsheet", group = "mac",         value = "MAC",                 match = "exact"),
  tibble(category = "volatile_flowsheet", group = "sevoflurane", value = "Expired Sevoflurane", match = "exact"),
  tibble(category = "volatile_flowsheet", group = "isoflurane",  value = "Expired Isoflurane",  match = "exact"),
  tibble(category = "volatile_flowsheet", group = "desflurane",  value = "Expired Desflurane",  match = "exact"),

  # LDAs lda_type / lda_description patterns
  tibble(category = "lda", group = "ett",               value = "endotracheal tube", match = "regex"),
  tibble(category = "lda", group = "sad",               value = "supraglottic",      match = "regex"),
  tibble(category = "lda", group = "tracheostomy",      value = "tracheostomy",      match = "regex"),
  tibble(category = "lda", group = "epidural_catheter", value = "epidural catheter", match = "regex")
)

usethis::use_data(dictionary_anaesthesia_type, overwrite = TRUE)
