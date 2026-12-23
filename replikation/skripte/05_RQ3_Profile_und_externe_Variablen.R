# RQ3 – Demokratieprofile mit externen Variablen verbinden
#
# Eingaben: Operationalisierte CSES-Daten, Zuordnungen aus Baustein 04 und die Messmodelle des gewählten Wegs.
# Ergebnis: Im Archivweg Hauptmodelle, modale Vergleiche, Tabellen und Abbildungen. Die Neuschätzung endet mit dem LPA-Abgleich.
#
# Abschnitte in Ausführungsreihenfolge
#   rq3-01                Regressionsdaten aus Befragung und Profilzuordnungen bilden (beide Wege)
#   rq3-profilverteilung   Soziodemografische Verteilungen innerhalb der modal zugeordneten Profile berechnen (Archiv)
#   rq3-02                Regressionsvariablen und Fallzahlen prüfen (beide Wege)
#   rq3-03-bundles-neu    Neu geschätzte Messmodelle und Zuordnungen zusammenführen (Neuschätzung)
#   lpa-abgleich          Neue LPA-Lösungen mit der Referenz vergleichen (Neuschätzung)
#   rq3-04                Deskriptive Verteilungen der Einstellungen (Archiv)
#   rq3-05                Deskriptive Parteiaffinitäten und Wahlentscheidungen (Archiv)
#   rq3-06                Alluvialdiagramme für den Online-Anhang bündeln (Archiv)
#   rq3-07                Soziodemografie und Einstellungen – Modelle (Archiv)
#   rq3-08                Soziodemografie und Einstellungen – Abbildungen (Archiv)
#   grafik-rq3-druck     Die drei politischen Vollseiten für Kapitel 9 setzen (Archiv)
#   rq3-09                Parteivariablen – vier nominale Modelle je Land (Archiv)
#   rq3-10                Parteivariablen – Abbildungen (Archiv)
#   rq3-11                Affektive Polarisierung – historische Startwerte und HC1 (Archiv)
#   rq3-12                Affektive Polarisierung – Kontrollvarianten (Archiv)
#   rq3-13                Affektive Polarisierung – Hauptspezifikation und Einkommensvergleich (Archiv)
#   rq3-14                Modale Robustheitsprüfung – Soziodemografie und Einstellungen (Archiv)
#   rq3-15                Modale Robustheitsprüfung – Parteivariablen (Archiv)
#   rq3-16                Modale Robustheitsprüfung – affektive Polarisierung (Archiv)
#   rq3-17                Robustheitsanalysen zusammenführen und abbilden (Archiv · Python)
#   rq3-abgleich          Modellergebnisse mit den berichteten Referenzwerten vergleichen (Archiv · Python)
#
# Gesamten Baustein in der Laufkopie starten: Rscript --vanilla skripte/05_RQ3_Profile_und_externe_Variablen.R
# Einzelnen Abschnitt starten, z. B.: python3 replikation.py schritt rq3-01
# Jeder R-Abschnitt läuft in einer eigenen R-Sitzung.

source("ablauf/baustein.R", local = TRUE)

# Beim direkten Aufruf startet der Baustein sofort. Beim Sourcen in RStudio
# bleibt die Sitzung nach der Ausführung geöffnet.
if (!interactive() && sys.nframe() == 0L) {
  baustein_starten("rq3")
  quit(save = "no")
}

baustein_starten("rq3", {

# rq3-01  Regressionsdaten aus Befragung und Profilzuordnungen bilden ----
# @schritt rq3-01
###############################################################################
## DISS_2026 — 04_A_prepare_complete_analysis_data_scaled_midpoint_v5.R
## Erstellt einen gemeinsamen Analysedatensatz fuer alle Regressionsanalysen.
##
## Der Datensatz enthaelt:
##   - die operationalisierten CSES5-Variablen und Skalen
##   - die finalen LPA-Klassen und Posterior-Wahrscheinlichkeiten
##   - vorbereitete soziodemografische und politische Kovariaten
##   - vorbereitete Partei-, Wahl- und Ratingvariablen
##   - demografische und politische Gewichte
##
## Input:
##   data/processed/cses5/derived/
##     CSES5_20262301_operationalised_scaled_midpoint.rds
##   outputs/tables/tidylpa_scaled_midpoint/final/
##     lpa_assignment_*.csv
##
## Output:
##   outputs/models/tidylpa_scaled_midpoint/
##     df_lpa_analysis_scaled_midpoint.rds
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
})

###############################################################################
## 0) PFADE
###############################################################################

DIR_DERIVED      <- here("data", "processed", "cses5", "derived")
PATH_IN          <- file.path(
  DIR_DERIVED,
  "CSES5_20262301_operationalised_scaled_midpoint.rds"
)

DIR_TABLES_FINAL <- here(
  "outputs", "tables", "tidylpa_scaled_midpoint", "final"
)
DIR_MODELS       <- here(
  "outputs", "models", "tidylpa_scaled_midpoint"
)

dir.create(DIR_MODELS, recursive = TRUE, showWarnings = FALSE)

###############################################################################
## 1) KONFIGURATION
###############################################################################

studies <- c("AUT_2017", "DEU_2021", "GRC_2019")

class_labels <- list(

  AUT_2017 = c(
    "1" = "exklusionistisch und anti-elitär geneigte Grauzone",
    "2" = "anti-anti-elitäre Minimalpragmatiker",
    "3" = "anti-exklusionistische Minimalpragmatiker",
    "4" = "anti-elitäre und exklusionistische Minimalpragmatiker"
  ),

  DEU_2021 = c(
    "1" = "anti-populistische Pragmatiker",
    "2" = "exklusionistisch neigende Populisten",
    "3" = "pragmatisch geneigte Grauzone"
  ),

  GRC_2019 = c(
    "1" = "Pragmatisten",
    "2" = "populistisch geneigte Grauzone",
    "3" = "exklusionistisch geneigte und anti-pragmatische Populisten"
  )
)

# Mindestliste zentraler Variablen fuer die Qualitaetskontrolle
covariate_vars <- c(
  # IDs
  "respondent_id",
  "election_study_id",

  # Soziodemographie
  "gender_female",
  "age_clean",
  "left_right_clean",
  "education_recodedHigh",
  "education_recodedLow",
  "education",
  "birth_year",
  "rural_urban",
  "hh_income_code",

  # Generationen
  "gen_greatest",
  "gen_silent",
  "gen_baby_boomers",
  "gen_x",
  "gen_y",
  "gen_z",

  # Employment
  "employment_status",

  # Attitude Blocks
  "pol_interest_rev",
  "pol_media_follow_rev",
  "internal_efficacy_rev",
  "satisfaction_democracy_rev",
  "strong_leader_rules_rev",
  "gov_performance_overall_rev",
  "gov_decrease_income_diff_rev",
  "immig_good_econ_rev",
  "economy_state_rev",
  "immig_increase_crime_rev",
  "grandparents_born",
  "speak_lang_rev",

  # Weights
  "weight_polity_DEMOGRAPHIC",
  "weight_polity_POLITICAL",

  # ============================================================
  # PARTY AFFINITY VARIABLEN
  # ============================================================

  # Raw party identification/choice (für Mapping)
  "best_party_id",
  "close_party_party_id",
  "vote_lh_current_list",
  "vote_prev_lh_list",
  "voted_prev_lh",

  # Already coded short versions (will be REBUILT)
  "fav_party_short_20262301",
  "fav_party_code_20262301",
  "close_party_short_20262301",
  "close_party_code_20262301",

  # Party ratings (likes) — a-i slots
  "party_like_a", "party_like_a_name", "party_like_a_family",
  "party_like_b", "party_like_b_name", "party_like_b_family",
  "party_like_c", "party_like_c_name", "party_like_c_family",
  "party_like_d", "party_like_d_name", "party_like_d_family",
  "party_like_e", "party_like_e_name", "party_like_e_family",
  "party_like_f", "party_like_f_name", "party_like_f_family",
  "party_like_g", "party_like_g_name", "party_like_g_family",
  "party_like_h", "party_like_h_name", "party_like_h_family",
  "party_like_i", "party_like_i_name", "party_like_i_family",

  # Leader ratings (likes) — a-i slots
  "leader_like_a", "leader_like_a_name",
  "leader_like_b", "leader_like_b_name",
  "leader_like_c", "leader_like_c_name",
  "leader_like_d", "leader_like_d_name",
  "leader_like_e", "leader_like_e_name",
  "leader_like_f", "leader_like_f_name",
  "leader_like_g", "leader_like_g_name",
  "leader_like_h", "leader_like_h_name",
  "leader_like_i", "leader_like_i_name",

  # Party LR placements — a-i slots
  "party_place_lr_a", "party_place_lr_a_name", "party_place_lr_a_family",
  "party_place_lr_b", "party_place_lr_b_name", "party_place_lr_b_family",
  "party_place_lr_c", "party_place_lr_c_name", "party_place_lr_c_family",
  "party_place_lr_d", "party_place_lr_d_name", "party_place_lr_d_family",
  "party_place_lr_e", "party_place_lr_e_name", "party_place_lr_e_family",
  "party_place_lr_f", "party_place_lr_f_name", "party_place_lr_f_family",
  "party_place_lr_g", "party_place_lr_g_name", "party_place_lr_g_family",
  "party_place_lr_h", "party_place_lr_h_name", "party_place_lr_h_family",
  "party_place_lr_i", "party_place_lr_i_name", "party_place_lr_i_family",

  # Party codes
  "party_code_a", "party_code_b", "party_code_c",
  "party_code_d", "party_code_e", "party_code_f",
  "party_code_g", "party_code_h", "party_code_i",

  # Party families
  "party_family_a", "party_family_b", "party_family_c",
  "party_family_d", "party_family_e", "party_family_f",
  "party_family_g", "party_family_h", "party_family_i",

  # Aggregate party affect measures
  "best_like_value",
  "second_like_value",
  "distance_best_second",
  "best_liked_party",
  "best_liked_party_family",

  # Affective-polarization measures selected for the analysis
  "ap_weighted_variation",
  "ap_close_weighted_distance",
  "ap_close_unweighted_distance",
  "ap_vote_weighted_distance",

  # AP diagnostics retained in the analysis dataset
  "ap_close_route",
  "ap_close_questionnaire_valid",
  "ap_anchor_close_letter",
  "ap_anchor_vote_letter",
  "ap_close_n_other_weighted",
  "ap_close_n_other_unweighted",
  "ap_close_other_vote_share_coverage",
  "ap_vote_n_other_weighted",
  "ap_vote_other_vote_share_coverage",
  "ap_wv_n_ratings",
  "ap_wv_vote_share_coverage"
)

###############################################################################
## 2) ROHDATEN LADEN
###############################################################################

if (!file.exists(PATH_IN)) {
  stop("Rohdaten nicht gefunden: ", PATH_IN, call. = FALSE)
}

df_raw <- readRDS(PATH_IN)
cat("✓ Rohdaten geladen | N =", nrow(df_raw), "\n")

# Den vollstaendigen operationalisierten Datensatz der drei Faelle behalten.
# Dadurch stehen allen nachfolgenden Analysen dieselbe Variablenbasis und
# insbesondere alle neuen scaled-midpoint-Skalen zur Verfuegung.
df_covariates <- df_raw %>%
  dplyr::filter(election_study_id %in% studies)

# Fehlende Variablen reporten
missing_vars <- setdiff(covariate_vars, names(df_covariates))
if (length(missing_vars) > 0) {
  cat("\n⚠ Folgende Variablen fehlen im Datensatz:\n")
  for (v in missing_vars) {
    cat("  ->", v, "\n")
  }
} else {
  cat("✓ Alle Variablen vorhanden\n")
}

cat("✓ Vollstaendige Variablenbasis der drei Faelle vorbereitet | N =", nrow(df_covariates), "| Spalten =", ncol(df_covariates), "\n\n")

###############################################################################
## 3) VARIABLEN BEREINIGEN
###############################################################################

df_covariates <- df_covariates %>%
  rename(
    speak_language_rev = speak_lang_rev
  ) %>%
  dplyr::mutate(
    # grandparents_born_rev erstellen
    grandparents_born = suppressWarnings(as.numeric(grandparents_born)),
    grandparents_born = ifelse(grandparents_born %in% c(7, 8, 9), NA, grandparents_born),
    grandparents_born_rev = ifelse(is.na(grandparents_born), NA, 5 - grandparents_born),

    # speak_language_rev numerisch
    speak_language_rev = suppressWarnings(as.numeric(speak_language_rev)),
    speak_language_rev = ifelse(speak_language_rev %in% c(7, 8, 9), NA, speak_language_rev),

    # immig_increase_crime_rev numerisch
    immig_increase_crime_rev = suppressWarnings(as.numeric(immig_increase_crime_rev)),
    immig_increase_crime_rev = ifelse(immig_increase_crime_rev %in% c(7, 8, 9), NA, immig_increase_crime_rev)
  )

cat("✓ Attitude-Variablen bereinigt\n")

###############################################################################
## 4) HAUSHALTSEINKOMMEN: LAENDERSPEZIFISCHE KATEGORIEN
###############################################################################

# E2011 / hh_income_code enthält die im jeweiligen Wahlstudium verwendeten
# Originalkategorien. Die Kategorien sind zwischen den Ländern nicht direkt
# vergleichbar. Deshalb werden drei Variablen erzeugt:
#   hh_income_code_clean  bereinigter Originalcode
#   hh_income_label       länderspezifische, lesbare Kategorienbezeichnung
#   hh_income_rank        relative Position innerhalb der länderspezifischen
#                         Kategorien auf einer Skala von 0 bis 1

income_labels <- list(
  AUT_2017 = c(
    "1" = "unter 400 EUR", "2" = "450 bis 600 EUR",
    "3" = "600 bis 750 EUR", "4" = "750 bis 900 EUR",
    "5" = "900 bis 1.050 EUR", "6" = "1.050 bis 1.200 EUR",
    "7" = "1.200 bis 1.350 EUR", "8" = "1.350 bis 1.500 EUR",
    "9" = "1.500 bis 1.650 EUR", "10" = "1.650 bis 1.800 EUR",
    "11" = "1.800 bis 1.950 EUR", "12" = "1.950 bis 2.100 EUR",
    "13" = "2.100 bis 2.250 EUR", "14" = "2.250 bis 2.400 EUR",
    "15" = "2.400 bis 2.700 EUR", "16" = "2.700 bis 3.000 EUR",
    "17" = "3.000 bis 3.300 EUR", "18" = "3.300 bis 3.600 EUR",
    "19" = "3.600 bis 3.900 EUR", "20" = "3.900 EUR oder mehr"
  ),
  DEU_2021 = c(
    "1" = "unter 500 EUR", "2" = "500 bis unter 750 EUR",
    "3" = "750 bis unter 1.000 EUR", "4" = "1.000 bis unter 1.250 EUR",
    "5" = "1.250 bis unter 1.500 EUR", "6" = "1.500 bis unter 2.000 EUR",
    "7" = "2.000 bis unter 2.500 EUR", "8" = "2.500 bis unter 3.000 EUR",
    "9" = "3.000 bis unter 4.000 EUR", "10" = "4.000 bis unter 5.000 EUR",
    "11" = "5.000 bis unter 7.500 EUR", "12" = "7.500 bis unter 10.000 EUR",
    "13" = "10.000 EUR oder mehr"
  ),
  GRC_2019 = c(
    "1" = "bis 10.000 EUR", "2" = "10.001 bis 15.000 EUR",
    "3" = "15.001 bis 25.000 EUR", "4" = "25.001 bis 40.000 EUR",
    "5" = "mehr als 40.000 EUR"
  )
)

income_max_code <- c(AUT_2017 = 20, DEU_2021 = 13, GRC_2019 = 5)

income_label_for_study <- function(code, study) {
  out <- unname(income_labels[[study]][as.character(code)])
  out[is.na(code)] <- NA_character_
  out
}

df_covariates <- df_covariates %>%
  dplyr::mutate(
    hh_income_code_clean = suppressWarnings(as.integer(hh_income_code)),
    hh_income_code_clean = if_else(
      hh_income_code_clean %in% c(99999997L, 99999998L, 99999999L),
      NA_integer_,
      hh_income_code_clean
    )
  ) %>%
  group_by(election_study_id) %>%
  dplyr::mutate(
    hh_income_label = income_label_for_study(
      hh_income_code_clean,
      first(election_study_id)
    ),
    hh_income_rank = if_else(
      is.na(hh_income_code_clean),
      NA_real_,
      (hh_income_code_clean - 1) /
        (unname(income_max_code[first(election_study_id)]) - 1)
    )
  ) %>%
  ungroup() %>%
  dplyr::mutate(
    hh_income_label = factor(
      hh_income_label,
      levels = unique(unlist(income_labels, use.names = FALSE)),
      ordered = TRUE
    )
  )

# Ungültige, aber nicht als CSES-Missing codierte Werte erkennen.
income_invalid <- df_covariates %>%
  dplyr::filter(
    !is.na(hh_income_code_clean),
    is.na(hh_income_label)
  ) %>%
  dplyr::count(election_study_id, hh_income_code_clean)

if (nrow(income_invalid) > 0) {
  warning(
    "Nicht zuordenbare hh_income_code-Werte gefunden:\n",
    paste(capture.output(print(income_invalid)), collapse = "\n"),
    call. = FALSE
  )
}

cat("✓ Haushaltseinkommen länderspezifisch aufbereitet\n")

###############################################################################
## 5) BILDUNG: ORDINALE ISCED-CODIERUNG
###############################################################################

# Die Ausgangsvariable education liegt als CSES-Textlabel vor. Daraus werden
# eine ordinale ISCED-Variable (0 bis 8) und ein normierter Bildungsrang
# (0 bis 1) erzeugt. Fehlende Angaben bleiben NA.

df_covariates <- df_covariates %>%
  dplyr::mutate(
    education_ordinal = case_when(
      education == "Early Childhood Education (ISCED 0)" ~ 0,
      education == "Primary Education (ISCED 1)" ~ 1,
      education == "Lower Secondary (ISCED 2)" ~ 2,
      education == "Upper Secondary (ISCED 3)" ~ 3,
      education == "Post-Secondary Non-Tertiary (ISCED 4)" ~ 4,
      education == "Short-Cycle Tertiary (ISCED 5)" ~ 5,
      education == "Bachelor or Equivalent (ISCED 6)" ~ 6,
      education == "Master or Equivalent (ISCED 7)" ~ 7,
      education == "Doctoral or Equivalent (ISCED 8)" ~ 8,
      TRUE ~ NA_real_
    ),
    education_rank = education_ordinal / 8
  )

education_invalid <- df_covariates %>%
  dplyr::filter(!is.na(education), is.na(education_ordinal)) %>%
  dplyr::count(election_study_id, education, name = "n")

if (nrow(education_invalid) > 0) {
  warning(
    "Nicht zuordenbare Bildungswerte gefunden:\n",
    paste(capture.output(print(education_invalid)), collapse = "\n"),
    call. = FALSE
  )
}

cat("✓ Bildung als ISCED-Ordinalvariable und Rangvariable aufbereitet\n")

###############################################################################
## 6) GENERATIONEN: REKONSTRUKTION AUS DEM GEBURTSJAHR
###############################################################################

# Die CSES-Dummies enthalten bei fehlendem Geburtsjahr den Wert 9. Deshalb
# werden die Generationen vollständig aus birth_year rekonstruiert. Der
# Missing-Code 9999 und unplausible Jahreswerte werden zu NA.

df_covariates <- df_covariates %>%
  dplyr::mutate(
    birth_year_clean = case_when(
      birth_year >= 1900 & birth_year <= 2010 ~ as.integer(birth_year),
      TRUE ~ NA_integer_
    ),
    generation = case_when(
      birth_year_clean <= 1927 ~ "Greatest Generation",
      between(birth_year_clean, 1928, 1945) ~ "Silent Generation",
      between(birth_year_clean, 1946, 1964) ~ "Baby Boomers",
      between(birth_year_clean, 1965, 1980) ~ "Generation X",
      between(birth_year_clean, 1981, 1996) ~ "Generation Y",
      birth_year_clean >= 1997 ~ "Generation Z",
      TRUE ~ NA_character_
    ),
    generation = factor(
      generation,
      levels = c(
        "Greatest Generation",
        "Silent Generation",
        "Baby Boomers",
        "Generation X",
        "Generation Y",
        "Generation Z"
      ),
      ordered = TRUE
    ),
    gen_greatest = case_when(
      is.na(generation) ~ NA_integer_,
      generation == "Greatest Generation" ~ 1L,
      TRUE ~ 0L
    ),
    gen_silent = case_when(
      is.na(generation) ~ NA_integer_,
      generation == "Silent Generation" ~ 1L,
      TRUE ~ 0L
    ),
    gen_baby_boomers = case_when(
      is.na(generation) ~ NA_integer_,
      generation == "Baby Boomers" ~ 1L,
      TRUE ~ 0L
    ),
    gen_x = case_when(
      is.na(generation) ~ NA_integer_,
      generation == "Generation X" ~ 1L,
      TRUE ~ 0L
    ),
    gen_y = case_when(
      is.na(generation) ~ NA_integer_,
      generation == "Generation Y" ~ 1L,
      TRUE ~ 0L
    ),
    gen_z = case_when(
      is.na(generation) ~ NA_integer_,
      generation == "Generation Z" ~ 1L,
      TRUE ~ 0L
    )
  )

# Sofortige Plausibilitätsprüfung der neu erzeugten Variablen.
generation_vars <- c(
  "gen_greatest", "gen_silent", "gen_baby_boomers",
  "gen_x", "gen_y", "gen_z"
)

generation_invalid <- df_covariates %>%
  dplyr::summarise(
    across(
      all_of(generation_vars),
      ~ sum(!is.na(.x) & !.x %in% c(0L, 1L))
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "n_invalid"
  )

if (any(generation_invalid$n_invalid > 0)) {
  stop(
    "Mindestens eine Generationenvariable enthält Werte außerhalb von 0 und 1.",
    call. = FALSE
  )
}

generation_sum_check <- df_covariates %>%
  dplyr::mutate(
    generation_sum = rowSums(
      across(all_of(generation_vars)),
      na.rm = FALSE
    )
  )

n_invalid_generation_sum <- generation_sum_check %>%
  dplyr::filter(!is.na(generation_sum), generation_sum != 1) %>%
  nrow()

if (n_invalid_generation_sum > 0) {
  stop(
    n_invalid_generation_sum,
    " Personen besitzen trotz gültiger Generationsangaben keine eindeutige Zuordnung.",
    call. = FALSE
  )
}

cat("✓ Generationen aus dem bereinigten Geburtsjahr rekonstruiert\n")

###############################################################################
## 7) RURAL-URBAN DUMMIES
###############################################################################

df_covariates <- df_covariates %>%
  dplyr::mutate(
    rural_urban = as.character(rural_urban),
    rural_suburbs = case_when(
      rural_urban == "Suburbs of Large Town or City" ~ 1,
      is.na(rural_urban) ~ NA_real_,
      TRUE ~ 0
    ),
    rural_smallmid = case_when(
      rural_urban == "Small or Middle-Sized Town" ~ 1,
      is.na(rural_urban) ~ NA_real_,
      TRUE ~ 0
    ),
    rural_largecity = case_when(
      rural_urban == "Large Town or City" ~ 1,
      is.na(rural_urban) ~ NA_real_,
      TRUE ~ 0
    )
  )

cat("✓ Rural-Urban Dummies erstellt\n")

###############################################################################
## 8) EMPLOYMENT DUMMIES
###############################################################################

df_covariates <- df_covariates %>%
  dplyr::mutate(
    employment_status = as.character(employment_status),
    empl_status_4cat = case_when(
      employment_status %in% c(
        "Full-Time Employed (32+ hours)",
        "Part-Time Employed (15-32 hours)",
        "Employed - Less than 15 hours"
      ) ~ "Employed",
      employment_status == "Unemployed" ~ "Unemployed",
      employment_status == "Student / Vocational Training" ~ "Student",
      employment_status %in% c(
        "Other (Not in Labor Force)",
        "Retired",
        "Housewife / Home Duties",
        "Helping Family Member",
        "Permanently Disabled",
        "Civil / Military Service",
        "Temporary Job Leave (Maternity, Sick Leave, etc.)"
      ) ~ "Out of labor force",
      TRUE ~ NA_character_
    ),
    empl_unemployed = case_when(
      empl_status_4cat == "Unemployed" ~ 1,
      is.na(empl_status_4cat) ~ NA_real_,
      TRUE ~ 0
    ),
    empl_student = case_when(
      empl_status_4cat == "Student" ~ 1,
      is.na(empl_status_4cat) ~ NA_real_,
      TRUE ~ 0
    ),
    empl_out_lf = case_when(
      empl_status_4cat == "Out of labor force" ~ 1,
      is.na(empl_status_4cat) ~ NA_real_,
      TRUE ~ 0
    )
  )

cat("✓ Employment Dummies erstellt\n")

###############################################################################
## 9) PARTY LEXICON + MAPPING FUNCTIONS
##    FIXED: "did not vote" wird VORHER abgefangen (vor Lexikon-Lookup)
###############################################################################

cat("\n")
cat("============================================================\n")
cat("Party Lexicon + Mapping (FIXED: 'did not vote' support)\n")
cat("============================================================\n")

# Normalisierung
normalize_party_name <- function(x) {
  x %>%
    as.character() %>%
    stringr::str_replace_all("[–—−]", "-") %>%
    stringr::str_replace_all("\\s*-\\s*", " - ") %>%
    stringr::str_replace_all("\\s*/\\s*", " / ") %>%
    stringr::str_replace_all("\\s+", " ") %>%
    stringr::str_trim()
}

# Party Lexicon
party_lexicon <- tribble(
  ~election_study_id, ~party_name_key, ~party_short, ~party_code,

  # AUT_2017
  "AUT_2017", "Die Grünen - Die Grüne Alternative", "GRUENE", "AUT_GRUENE",
  "AUT_2017", "Freie Liste Österreich / FPS Liste Dr. Karl Schnell (FLOE)", "FLOE", "AUT_FLOE",
  "AUT_2017", "Freiheitliche Partei Österreichs (FPÖ)", "FPOE", "AUT_FPOE",
  "AUT_2017", "Kommunistische Partei Österreichs und Plattform PLUS (KPÖ)", "KPOE", "AUT_KPOE",
  "AUT_2017", "Liste Peter Pilz (PILZ)", "PILZ", "AUT_PILZ",
  "AUT_2017", "Liste Sebastian Kurz - Die neue Volkspartei (ÖVP)", "OEVP", "AUT_OEVP",
  "AUT_2017", "NEOS - Das Neue Österreich", "NEOS", "AUT_NEOS",
  "AUT_2017", "Sozialdemokratische Partei Österreichs (SPÖ)", "SPOE", "AUT_SPOE",
  "AUT_2017", "Liste Roland Düringer - Meine Stimme gilt (GILT)", "GILT", "AUT_GILT",
  "AUT_2017", "Bündnis Zukunft Österreich (BZÖ)", "BZOE", "AUT_BZOE",
  "AUT_2017", "Team Stronach für Österreich", "STRONACH", "AUT_STRONACH",
  "AUT_2017", "Christliche Partei Österreichs (CPO)", "CPO", "AUT_CPO",

  # DEU_2021
  "DEU_2021", "Alliance 90 / The Greens (Bündnis 90 / Die Grünen)", "GRUENE", "DEU21_GRUENE",
  "DEU_2021", "Alternative for Germany (AfD)", "AFD", "DEU21_AFD",
  "DEU_2021", "Christian Democratic Union / Christian Social Union (CDU/CSU)", "CDU", "DEU21_CDUCSU",
  "DEU_2021", "Christian Social Union in Bavaria (CSU)", "CSU", "DEU21_CSU",
  "DEU_2021", "Free Democratic Party (FDP)", "FDP", "DEU21_FDP",
  "DEU_2021", "Social Democratic Party of Germany (SPD)", "SPD", "DEU21_SPD",
  "DEU_2021", "The Left (Die Linke)", "LINKE", "DEU21_LINKE",
  "DEU_2021", "Animal Protection Party (Tierschutzpartei)", "TIERSCHUTZ", "DEU21_TIERSCHUTZ",
  "DEU_2021", "The Party (Die PARTEI)", "PARTEI", "DEU21_PARTEI",
  "DEU_2021", "Pirate Party of Germany (Piratenpartei Deutschland)", "PIRATEN", "DEU21_PIRATEN",
  "DEU_2021", "Free Voters (Freie Wähler, FW)", "FW", "DEU21_FW",
  "DEU_2021", "Ecological Democratic Party (ÖDP)", "OEDP", "DEU21_OEDP",
  "DEU_2021", "Team Todenhöfer - The Justice Party", "TODENHOEFER", "DEU21_TODENHOEFER",
  "DEU_2021", "Volt Germany (Volt Deutschland)", "VOLT", "DEU21_VOLT",
  "DEU_2021", "Alliance C - Christians for Germany (Bündnis C)", "BUENDNISC", "DEU21_BUENDNISC",
  "DEU_2021", "Courage (mut)", "MUT", "DEU21_MUT",
  "DEU_2021", "Party of Humanists (Die Humanisten)", "HUMANISTEN", "DEU21_HUMANISTEN",
  "DEU_2021", "The Greys - For all Generations (Die Grauen)", "GRAUE", "DEU21_GRAUE",
  "DEU_2021", "V - Party3 - Party for Change, Vegetarians and Vegans (V-Partei3)", "VPARTEI3", "DEU21_VPARTEI3",
  "DEU_2021", "Party of Progress (PdF)", "PDF", "DEU21_PDF",

  # GRC_2019
  "GRC_2019", "Coalition of the Radical Left (Syriza)", "SYRIZA", "GRC_SYRIZA",
  "GRC_2019", "Communist Party of Greece (KKE)", "KKE", "GRC_KKE",
  "GRC_2019", "Movement for Change (Kinima Allagis, KINAL)", "KINAL", "GRC_KINAL",
  "GRC_2019", "New Democracy (Nea Dimokratia, ND)", "ND", "GRC_ND",
  "GRC_2019", "Popular Association - Golden Dawn (Chrysi Aygi, XA)", "XA", "GRC_XA",
  "GRC_2019", "Greek Solution (Elliniki Lisi)", "ELLINIKI", "GRC_ELLINIKI",
  "GRC_2019", "European Realistic Disobedience Front (MeRA25)", "MERA25", "GRC_MERA25",
  "GRC_2019", "Democratic Coalition (Dimokratiki Symparataxi, DISI)", "DISI", "GRC_DISI",
  "GRC_2019", "The River (To Potami)", "POTAMI", "GRC_POTAMI",
  "GRC_2019", "Union of Centrists (Enosi Kentroon, EK)", "EK", "GRC_EK",
  "GRC_2019", "Independent Greeks - National Patriotic Alliance (ANEL)", "ANEL", "GRC_ANEL",
  "GRC_2019", "Popular Unity (Laiki Enotita, LAE)", "LAE", "GRC_LAE",
  "GRC_2019", "Society - Political Party of the Successors of Kapodistrias (Koinonia)", "KOINONIA", "GRC_KOINONIA"
) %>%
  dplyr::mutate(
    party_name_key = normalize_party_name(party_name_key),
    party_short    = normalize_party_name(party_short),
    party_code     = normalize_party_name(party_code)
  )

cat("✓ Party lexicon loaded | Entries:", nrow(party_lexicon), "\n")

# ============================================================
# FIXED: map_party() behandelt "did not vote" VOR Lexikon-Lookup
# ============================================================

map_party <- function(study_id, party_name) {
  x <- normalize_party_name(party_name)

  # Check 1: NA/empty
  if (is.na(x) || x == "") {
    return(c(NA_character_, NA_character_))
  }

  # Check 2: did not vote / abstained / missing-abstained robust abfangen
  if (
    stringr::str_detect(stringr::str_to_lower(x), "did not vote") ||
    stringr::str_detect(stringr::str_to_lower(x), "abstained")
  ) {
    return(c("DID_NOT_VOTE", "DID_NOT_VOTE"))
  }

  # Check 3: Andere non-party responses → NA
  non_party_responses <- c(
    "Missing",
    "Refused",
    "Don't know",
    "Don't Know",
    "Other candidate/party (nfs)",
    "Invalid / blank ballot",
    "Invalid/blank ballot",
    "Election Study Notes",
    "None of the parties"
  )

  if (x %in% non_party_responses) {
    return(c(NA_character_, NA_character_))
  }

  # Check 4: Lexikon-Lookup
  hit <- party_lexicon %>%
    filter(election_study_id == study_id, party_name_key == x) %>%
    slice(1)

  if (nrow(hit) == 0) {
    return(c(NA_character_, NA_character_))
  }

  c(hit$party_short, hit$party_code)
}

# Vektorisierte Version
party_short_code_vec <- function(study, party) {
  out <- map2(study, party, ~ map_party(.x, .y))
  tibble(
    party_short = map_chr(out, 1),
    party_code  = map_chr(out, 2)
  )
}

cat("✓ map_party() function defined (with DID_NOT_VOTE support)\n")

###############################################################################
## 10) BUILD/REBUILD PARTY SHORT VARIABLES (FORCE REBUILD!)
##    Alte Werte aus 01_prepare werden ÜBERSCHRIEBEN
###############################################################################

cat("\n")
cat("============================================================\n")
cat("Building *_short_20262301 variables (FORCE REBUILD)\n")
cat("============================================================\n")

# ✅ best_party_short_20262301 (FORCE REBUILD)
if ("best_party_id" %in% names(df_covariates)) {
  cat("\n--- best_party_short_20262301 ---\n")
  tmp <- party_short_code_vec(df_covariates$election_study_id, df_covariates$best_party_id)
  df_covariates$best_party_short_20262301 <- tmp$party_short
  df_covariates$best_party_code_20262301  <- tmp$party_code

  n_dnv <- sum(df_covariates$best_party_short_20262301 == "DID_NOT_VOTE", na.rm = TRUE)
  n_nonNA <- sum(!is.na(df_covariates$best_party_short_20262301))
  cat(sprintf("  ✓ %d non-NA, %d 'DID_NOT_VOTE'\n", n_nonNA, n_dnv))
} else {
  cat("\n⚠️  best_party_id not found, skipping best_party_short_20262301\n")
}

# ✅ vote_lh_current_short_20262301 (FORCE REBUILD — WICHTIG!)
if ("vote_lh_current_list" %in% names(df_covariates)) {
  cat("\n--- vote_lh_current_short_20262301 (FORCE REBUILD) ---\n")
  tmp <- party_short_code_vec(df_covariates$election_study_id, df_covariates$vote_lh_current_list)
  df_covariates$vote_lh_current_short_20262301 <- tmp$party_short
  df_covariates$vote_lh_current_code_20262301  <- tmp$party_code

  n_dnv <- sum(df_covariates$vote_lh_current_short_20262301 == "DID_NOT_VOTE", na.rm = TRUE)
  n_nonNA <- sum(!is.na(df_covariates$vote_lh_current_short_20262301))
  cat(sprintf("  ✓ %d non-NA, %d 'DID_NOT_VOTE'\n", n_nonNA, n_dnv))
} else {
  cat("\n⚠️  vote_lh_current_list not found, skipping vote_lh_current_short_20262301\n")
}

# ✅ vote_prev_lh_short_20262301 (FORCE REBUILD — WICHTIG!)
if ("vote_prev_lh_list" %in% names(df_covariates)) {
  cat("\n--- vote_prev_lh_short_20262301 (FORCE REBUILD) ---\n")
  tmp <- party_short_code_vec(df_covariates$election_study_id, df_covariates$vote_prev_lh_list)
  df_covariates$vote_prev_lh_short_20262301 <- tmp$party_short
  df_covariates$vote_prev_lh_code_20262301  <- tmp$party_code

  n_dnv <- sum(df_covariates$vote_prev_lh_short_20262301 == "DID_NOT_VOTE", na.rm = TRUE)
  n_nonNA <- sum(!is.na(df_covariates$vote_prev_lh_short_20262301))
  cat(sprintf("  ✓ %d non-NA, %d 'DID_NOT_VOTE'\n", n_nonNA, n_dnv))
} else {
  cat("\n⚠️  vote_prev_lh_list not found, skipping vote_prev_lh_short_20262301\n")
}

cat("\n✓ Party short variables built (FORCED REBUILD)!\n")

###############################################################################
## 11) DISPLAY VERSIONS FUNCTION
##    FIXED: DID_NOT_VOTE → "did not vote"
###############################################################################

cat("\n--- Defining pretty_short() function ---\n")

pretty_short <- function(x) {
  # Convert to character safely
  x <- as.character(x)

  # Keep NA as NA
  x[is.na(x)] <- NA_character_

  # ✅ FIXED: DID_NOT_VOTE → "did not vote"
  x[!is.na(x) & x == "DID_NOT_VOTE"] <- "did not vote"

  # Apply umlauts (nur für non-NA, non-"did not vote")
  mask <- !is.na(x) & x != "did not vote"
  if (any(mask)) {
    x[mask] <- dplyr::recode(
      x[mask],
      "FPOE"        = "FPÖ",
      "OEVP"        = "ÖVP",
      "SPOE"        = "SPÖ",
      "GRUENE"      = "GRÜNE",
      "OEDP"        = "ÖDP",
      "BUENDNISC"   = "BÜNDNIS C",
      "TODENHOEFER" = "TODENHÖFER",
      "FLOE"        = "FLÖ",
      "BZOE"        = "BZÖ",
      .default = x[mask]
    )
  }

  return(x)
}

cat("✓ pretty_short() function defined\n")

###############################################################################
## 12) LPA ASSIGNMENTS LADEN
###############################################################################

cat("\n")
cat("============================================================\n")
cat("Lade LPA Assignments...\n")
cat("============================================================\n")

df_list <- list()

for (study in studies) {

  assign_path <- file.path(
    DIR_TABLES_FINAL,
    paste0("lpa_assignment_", study, ".csv")
  )

  if (!file.exists(assign_path)) {
    stop(
      "Assignment CSV nicht gefunden: ", assign_path,
      "\nBitte zuerst 03b1 + CPROB-Block ausfuehren.",
      call. = FALSE
    )
  }

  assign_tbl <- readr::read_csv(
    assign_path,
    show_col_types = FALSE
  ) %>%
    dplyr::mutate(
      election_study_id = study
    ) %>%
    dplyr::select(
      respondent_id,
      election_study_id,
      lpa_class,
      lpa_posterior,
      dplyr::any_of("lpa_class_label"),
      dplyr::starts_with("posterior_class_")
    ) %>%
    dplyr::mutate(
      lpa_class = as.integer(lpa_class),
      lpa_class_label = unname(
        class_labels[[study]][as.character(lpa_class)]
      )
    )

  # CPROB pruefen
  cprob_cols <- names(assign_tbl) %>% str_subset("^posterior_class_")

  if (length(cprob_cols) == 0) {
    stop(
      "Keine posterior_class_* Spalten in ", study,
      "\nBitte CPROB-Block in 03b1 ausfuehren.",
      call. = FALSE
    )
  }

  df_list[[study]] <- assign_tbl

  cat(sprintf(
    "✓ %s | N = %d | CPROB: %s\n",
    study,
    nrow(assign_tbl),
    paste(cprob_cols, collapse = ", ")
  ))
}

df_assignments <- bind_rows(df_list)

###############################################################################
## 13) JOIN: ASSIGNMENTS + KOVARIATEN + PARTY VARS
###############################################################################

df_combined <- df_assignments %>%
  left_join(
    df_covariates,
    by = c("respondent_id", "election_study_id")
  )

cat(sprintf(
  "\n✓ Join | N = %d | Spalten = %d\n",
  nrow(df_combined),
  ncol(df_combined)
))

###############################################################################
## 14) CREATE DISPLAY VERSIONS (*_short_disp_20262301) — BEFORE SAVING!
###############################################################################

cat("\n")
cat("============================================================\n")
cat("Creating *_short_disp_20262301 versions (with umlauts)\n")
cat("============================================================\n")

vars_short <- c(
  "best_party_short_20262301",
  "vote_lh_current_short_20262301",
  "vote_prev_lh_short_20262301"
)

# Create display variables
for (v in vars_short) {
  if (v %in% names(df_combined)) {
    v_out <- sub("_short_20262301$", "_short_disp_20262301", v)
    df_combined[[v_out]] <- pretty_short(df_combined[[v]])

    # Debug output
    n_total <- sum(!is.na(df_combined[[v_out]]))
    n_did_not_vote <- sum(df_combined[[v_out]] == "did not vote", na.rm = TRUE)

    cat(sprintf(
      "  ✓ %s → %s\n    %d non-NA, %d 'did not vote'\n",
      v, v_out, n_total, n_did_not_vote
    ))
  } else {
    cat(sprintf("  ⚠️  %s not found, skipping display version\n", v))
  }
}

cat("\n✓ Display variables created!\n")

###############################################################################
## 15) QUALITÄTSKONTROLLE — PARTY VARIABLEN
###############################################################################

cat("\n")
cat("============================================================\n")
cat("Qualitätskontrolle — Party Variablen\n")
cat("============================================================\n")

cat("\nN je Land:\n")
df_combined %>%
  dplyr::count(election_study_id) %>%
  print()

# Check key party variables
key_party_vars <- c(
  "best_party_id",
  "best_party_short_20262301",
  "best_party_short_disp_20262301",
  "close_party_short_20262301",
  "fav_party_short_20262301",
  "vote_lh_current_list",
  "vote_lh_current_short_20262301",
  "vote_lh_current_short_disp_20262301",
  "vote_prev_lh_list",
  "vote_prev_lh_short_20262301",
  "vote_prev_lh_short_disp_20262301"
)

key_party_vars <- intersect(key_party_vars, names(df_combined))

if (length(key_party_vars) > 0) {
  cat("\n--- Key Party Variables: NA Summary ---\n")
  na_summary <- df_combined %>%
    group_by(election_study_id) %>%
    summarise(
      across(
        all_of(key_party_vars),
        ~ round(mean(is.na(.x)) * 100, 1),
        .names = "{.col}"
      ),
      .groups = "drop"
    ) %>%
    pivot_longer(
      -election_study_id,
      names_to = "variable",
      values_to = "pct_na"
    )

  print(na_summary, n = 100)
}

# ✅ NEUE CHECKS: "did not vote" Counts je Variable
cat("\n--- 'did not vote' / 'DID_NOT_VOTE' Counts ---\n")

dnv_check_vars <- c(
  "vote_lh_current_short_20262301",
  "vote_lh_current_short_disp_20262301",
  "vote_prev_lh_short_20262301",
  "vote_prev_lh_short_disp_20262301",
  "best_party_short_20262301",
  "best_party_short_disp_20262301"
)

dnv_check_vars <- intersect(dnv_check_vars, names(df_combined))

for (v in dnv_check_vars) {
  n_dnv_upper <- sum(df_combined[[v]] == "DID_NOT_VOTE", na.rm = TRUE)
  n_dnv_lower <- sum(df_combined[[v]] == "did not vote", na.rm = TRUE)
  n_nonNA <- sum(!is.na(df_combined[[v]]))

  cat(sprintf(
    "  %-45s: %d non-NA, %d 'DID_NOT_VOTE', %d 'did not vote'\n",
    v, n_nonNA, n_dnv_upper, n_dnv_lower
  ))
}

###############################################################################
## 16) AFFEKTIVE POLARISIERUNG NEU BERECHNEN
###############################################################################

# Finale Operationalisierungen:
#
#   ap_weighted_variation
#     Nach Stimmenanteilen gewichtete Standardabweichung aller gültigen
#     Parteibewertungen. Das Maß benötigt keine Ankerpartei.
#
#   ap_close_weighted_distance
#     Bewertung der nächststehenden Partei minus nach Stimmenanteilen
#     gewichteter Mittelwert der übrigen bewerteten Parteien.
#
#   ap_close_unweighted_distance
#     Bewertung der nächststehenden Partei minus ungewichteter Mittelwert
#     der übrigen bewerteten Parteien.
#
#   ap_vote_weighted_distance
#     Bewertung der aktuell gewählten Partei minus nach Stimmenanteilen
#     gewichteter Mittelwert der übrigen bewerteten Parteien.
#
# Für beide Distance-Operationalisierungen werden mindestens zwei gültige
# Bewertungen anderer Parteien verlangt. Für Weighted Variation werden
# mindestens zwei gültige und gewichtbare Parteibewertungen verlangt.
#
# Die Close-Party-Logik folgt dem CSES-Fragebogen:
#   1) close_to_any_party == 1:
#      Befragte fühlen sich einer bestimmten Partei nahe.
#   2) close_to_any_party == 0 & close_to_one_party == 1:
#      Befragte fühlen sich keiner Partei generell nahe, aber einer Partei
#      näher als den übrigen.
#
# Bestehende ältere AP-Variablen werden bewusst entfernt beziehungsweise
# durch die hier berechneten Maße überschrieben.

MIN_AP_OTHER_RATINGS <- 2L
MIN_AP_WV_RATINGS    <- 2L

required_ap_vars <- c(
  "respondent_id",
  "election_study_id",
  "close_to_any_party",
  "close_to_one_party",
  "close_party_code_20262301",
  "vote_lh_current_short_20262301",
  paste0("party_like_", letters[1:9]),
  paste0("party_votes_", letters[1:9])
)

missing_ap_vars <- setdiff(
  required_ap_vars,
  names(df_combined)
)

if (length(missing_ap_vars) > 0) {
  stop(
    paste0(
      "Folgende Variablen fehlen für die AP-Berechnung: ",
      paste(missing_ap_vars, collapse = ", ")
    ),
    call. = FALSE
  )
}

normalize_ap_anchor <- function(x) {
  x %>%
    as.character() %>%
    stringr::str_to_upper() %>%
    stringr::str_replace_all("[^A-Z0-9]", "")
}

ap_anchor_map <- tibble::tribble(
  ~election_study_id, ~anchor_value,    ~slot,

  # Österreich
  "AUT_2017", "AUT_OEVP",                "a",
  "AUT_2017", "OEVP",                    "a",
  "AUT_2017", "AUT_SPOE",                "b",
  "AUT_2017", "SPOE",                    "b",
  "AUT_2017", "AUT_FPOE",                "c",
  "AUT_2017", "FPOE",                    "c",
  "AUT_2017", "AUT_NEOS",                "d",
  "AUT_2017", "NEOS",                    "d",
  "AUT_2017", "AUT_PILZ",                "e",
  "AUT_2017", "PILZ",                    "e",
  "AUT_2017", "AUT_GRUENE",              "f",
  "AUT_2017", "GRUENE",                  "f",

  # Deutschland
  "DEU_2021", "DEU21_SPD",               "a",
  "DEU_2021", "SPD",                     "a",
  "DEU_2021", "DEU21_CDUCSU",            "b",
  "DEU_2021", "CDU",                     "b",
  "DEU_2021", "CDUCSU",                  "b",
  "DEU_2021", "DEU21_GRUENE",            "c",
  "DEU_2021", "GRUENE",                  "c",
  "DEU_2021", "DEU21_FDP",               "d",
  "DEU_2021", "FDP",                     "d",
  "DEU_2021", "DEU21_AFD",               "e",
  "DEU_2021", "AFD",                     "e",
  "DEU_2021", "DEU21_CSU",               "f",
  "DEU_2021", "CSU",                     "f",
  "DEU_2021", "DEU21_LINKE",             "g",
  "DEU_2021", "LINKE",                   "g",

  # Griechenland
  "GRC_2019", "GRC_ND",                  "a",
  "GRC_2019", "ND",                      "a",
  "GRC_2019", "GRC_SYRIZA",              "b",
  "GRC_2019", "SYRIZA",                  "b",
  "GRC_2019", "GRC_KINAL",               "c",
  "GRC_2019", "KINAL",                   "c",
  "GRC_2019", "GRC_KKE",                 "d",
  "GRC_2019", "KKE",                     "d",
  "GRC_2019", "GRC_ELLINIKI",            "e",
  "GRC_2019", "ELLINIKI",                "e",
  "GRC_2019", "GRC_MERA25",              "f",
  "GRC_2019", "MERA25",                  "f"
) %>%
  dplyr::mutate(
    anchor_key = normalize_ap_anchor(anchor_value)
  )

map_ap_anchor_to_slot <- function(study, anchor) {
  key <- normalize_ap_anchor(anchor)

  if (is.na(key) || key == "") {
    return(NA_character_)
  }

  hit <- ap_anchor_map %>%
    dplyr::filter(
      election_study_id == study,
      anchor_key == key
    ) %>%
    dplyr::slice(1)

  if (nrow(hit) == 0) {
    return(NA_character_)
  }

  hit$slot[[1]]
}

map_ap_anchor_vector <- function(study, anchor) {
  purrr::map2_chr(
    study,
    anchor,
    map_ap_anchor_to_slot
  )
}

ap_base <- df_combined %>%
  dplyr::transmute(
    respondent_id = as.character(respondent_id),
    election_study_id = as.character(election_study_id),

    ap_close_route = dplyr::case_when(
      close_to_any_party == 1 ~
        "party_identification",

      close_to_any_party == 0 &
        close_to_one_party == 1 ~
        "party_leaner",

      TRUE ~
        NA_character_
    ),

    ap_close_questionnaire_valid =
      !is.na(ap_close_route) &
      !is.na(close_party_code_20262301) &
      as.character(close_party_code_20262301) != "",

    ap_anchor_close_raw =
      dplyr::if_else(
        ap_close_questionnaire_valid,
        as.character(close_party_code_20262301),
        NA_character_
      ),

    ap_anchor_vote_raw =
      dplyr::if_else(
        !is.na(vote_lh_current_short_20262301) &
          !normalize_ap_anchor(
            vote_lh_current_short_20262301
          ) %in% c(
            "",
            "DIDNOTVOTE"
          ),
        as.character(vote_lh_current_short_20262301),
        NA_character_
      )
  ) %>%
  dplyr::mutate(
    ap_anchor_close_letter =
      map_ap_anchor_vector(
        election_study_id,
        ap_anchor_close_raw
      ),

    ap_anchor_vote_letter =
      map_ap_anchor_vector(
        election_study_id,
        ap_anchor_vote_raw
      )
  )

ap_rating_long <- df_combined %>%
  dplyr::transmute(
    respondent_id = as.character(respondent_id),
    election_study_id = as.character(election_study_id),
    dplyr::across(
      dplyr::all_of(
        paste0("party_like_", letters[1:9])
      )
    )
  ) %>%
  tidyr::pivot_longer(
    cols =
      dplyr::matches("^party_like_[a-i]$"),
    names_to =
      "rating_variable",
    values_to =
      "party_like"
  ) %>%
  dplyr::mutate(
    slot =
      stringr::str_extract(
        rating_variable,
        "[a-i]$"
      )
  ) %>%
  dplyr::select(
    respondent_id,
    election_study_id,
    slot,
    party_like
  )

ap_vote_share_long <- df_combined %>%
  dplyr::transmute(
    respondent_id = as.character(respondent_id),
    election_study_id = as.character(election_study_id),
    dplyr::across(
      dplyr::all_of(
        paste0("party_votes_", letters[1:9])
      )
    )
  ) %>%
  tidyr::pivot_longer(
    cols =
      dplyr::matches("^party_votes_[a-i]$"),
    names_to =
      "vote_variable",
    values_to =
      "party_vote_share"
  ) %>%
  dplyr::mutate(
    slot =
      stringr::str_extract(
        vote_variable,
        "[a-i]$"
      )
  ) %>%
  dplyr::select(
    respondent_id,
    election_study_id,
    slot,
    party_vote_share
  )

ap_ratings_long <- ap_rating_long %>%
  dplyr::left_join(
    ap_vote_share_long,
    by = c(
      "respondent_id",
      "election_study_id",
      "slot"
    )
  ) %>%
  dplyr::transmute(
    respondent_id,
    election_study_id,
    slot,

    party_like =
      suppressWarnings(
        as.numeric(party_like)
      ),

    party_vote_share =
      suppressWarnings(
        as.numeric(party_vote_share)
      )
  ) %>%
  dplyr::mutate(
    party_like =
      dplyr::if_else(
        is.finite(party_like) &
          party_like >= 0 &
          party_like <= 10,
        party_like,
        NA_real_
      ),

    party_vote_share =
      dplyr::if_else(
        is.finite(party_vote_share) &
          party_vote_share > 0 &
          party_vote_share < 999,
        party_vote_share,
        NA_real_
      )
  )

calculate_ap_distance <- function(
    ratings_data,
    anchor_data,
    anchor_slot_variable,
    prefix,
    min_other_ratings = 2L
) {
  anchor_table <- anchor_data %>%
    dplyr::select(
      respondent_id,
      election_study_id,
      anchor_slot =
        dplyr::all_of(
          anchor_slot_variable
        )
    )

  ratings_data %>%
    dplyr::left_join(
      anchor_table,
      by = c(
        "respondent_id",
        "election_study_id"
      )
    ) %>%
    dplyr::group_by(
      respondent_id,
      election_study_id
    ) %>%
    dplyr::summarise(
      anchor_slot =
        dplyr::first(anchor_slot),

      anchor_rating =
        {
          keep_anchor <-
            !is.na(
              dplyr::first(anchor_slot)
            ) &
            slot ==
              dplyr::first(anchor_slot) &
            !is.na(party_like)

          if (!any(keep_anchor)) {
            NA_real_
          } else {
            party_like[
              which(keep_anchor)[[1]]
            ]
          }
        },

      n_other_unweighted =
        {
          keep_other <-
            !is.na(
              dplyr::first(anchor_slot)
            ) &
            slot !=
              dplyr::first(anchor_slot) &
            !is.na(party_like)

          sum(
            keep_other,
            na.rm = TRUE
          )
        },

      mean_other_unweighted =
        {
          keep_other <-
            !is.na(
              dplyr::first(anchor_slot)
            ) &
            slot !=
              dplyr::first(anchor_slot) &
            !is.na(party_like)

          if (
            sum(
              keep_other,
              na.rm = TRUE
            ) <
              min_other_ratings
          ) {
            NA_real_
          } else {
            mean(
              party_like[
                keep_other
              ],
              na.rm = TRUE
            )
          }
        },

      n_other_weighted =
        {
          keep_other <-
            !is.na(
              dplyr::first(anchor_slot)
            ) &
            slot !=
              dplyr::first(anchor_slot) &
            !is.na(party_like) &
            !is.na(party_vote_share)

          sum(
            keep_other,
            na.rm = TRUE
          )
        },

      other_vote_share_coverage =
        {
          keep_other <-
            !is.na(
              dplyr::first(anchor_slot)
            ) &
            slot !=
              dplyr::first(anchor_slot) &
            !is.na(party_like) &
            !is.na(party_vote_share)

          sum(
            party_vote_share[
              keep_other
            ],
            na.rm = TRUE
          )
        },

      mean_other_weighted =
        {
          keep_other <-
            !is.na(
              dplyr::first(anchor_slot)
            ) &
            slot !=
              dplyr::first(anchor_slot) &
            !is.na(party_like) &
            !is.na(party_vote_share)

          if (
            sum(
              keep_other,
              na.rm = TRUE
            ) <
              min_other_ratings ||
              sum(
                party_vote_share[
                  keep_other
                ],
                na.rm = TRUE
              ) <= 0
          ) {
            NA_real_
          } else {
            stats::weighted.mean(
              x =
                party_like[
                  keep_other
                ],
              w =
                party_vote_share[
                  keep_other
                ],
              na.rm = TRUE
            )
          }
        },

      .groups = "drop"
    ) %>%
    dplyr::transmute(
      respondent_id,
      election_study_id,

      "{prefix}_anchor_rating" :=
        anchor_rating,

      "{prefix}_n_other_unweighted" :=
        n_other_unweighted,

      "{prefix}_n_other_weighted" :=
        n_other_weighted,

      "{prefix}_other_vote_share_coverage" :=
        other_vote_share_coverage,

      "{prefix}_unweighted_distance" :=
        dplyr::if_else(
          !is.na(anchor_rating) &
            !is.na(mean_other_unweighted),
          anchor_rating -
            mean_other_unweighted,
          NA_real_
        ),

      "{prefix}_weighted_distance" :=
        dplyr::if_else(
          !is.na(anchor_rating) &
            !is.na(mean_other_weighted),
          anchor_rating -
            mean_other_weighted,
          NA_real_
        )
    )
}

ap_close_measures <- calculate_ap_distance(
  ratings_data =
    ap_ratings_long,
  anchor_data =
    ap_base,
  anchor_slot_variable =
    "ap_anchor_close_letter",
  prefix =
    "ap_close",
  min_other_ratings =
    MIN_AP_OTHER_RATINGS
)

ap_vote_measures <- calculate_ap_distance(
  ratings_data =
    ap_ratings_long,
  anchor_data =
    ap_base,
  anchor_slot_variable =
    "ap_anchor_vote_letter",
  prefix =
    "ap_vote",
  min_other_ratings =
    MIN_AP_OTHER_RATINGS
)

ap_weighted_variation_measures <- ap_ratings_long %>%
  dplyr::group_by(
    respondent_id,
    election_study_id
  ) %>%
  dplyr::summarise(
    ap_wv_n_ratings =
      sum(
        !is.na(party_like) &
          !is.na(party_vote_share)
      ),

    ap_wv_vote_share_coverage =
      sum(
        party_vote_share[
          !is.na(party_like) &
            !is.na(party_vote_share)
        ],
        na.rm = TRUE
      ),

    ap_weighted_mean_rating =
      {
        keep <-
          !is.na(party_like) &
          !is.na(party_vote_share)

        if (
          sum(keep) <
            MIN_AP_WV_RATINGS ||
              sum(
                party_vote_share[
                  keep
                ],
                na.rm = TRUE
              ) <= 0
        ) {
          NA_real_
        } else {
          stats::weighted.mean(
            x =
              party_like[
                keep
              ],
            w =
              party_vote_share[
                keep
              ],
            na.rm = TRUE
          )
        }
      },

    ap_weighted_variation =
      {
        keep <-
          !is.na(party_like) &
          !is.na(party_vote_share)

        if (
          sum(keep) <
            MIN_AP_WV_RATINGS ||
              sum(
                party_vote_share[
                  keep
                ],
                na.rm = TRUE
              ) <= 0
        ) {
          NA_real_
        } else {
          weighted_mean_i <-
            stats::weighted.mean(
              x =
                party_like[
                  keep
                ],
              w =
                party_vote_share[
                  keep
                ],
              na.rm = TRUE
            )

          sqrt(
            sum(
              party_vote_share[
                keep
              ] *
                (
                  party_like[
                    keep
                  ] -
                    weighted_mean_i
                )^2,
              na.rm = TRUE
            ) /
              sum(
                party_vote_share[
                  keep
                ],
                na.rm = TRUE
              )
          )
        }
      },

    .groups = "drop"
  )

old_ap_vars <- c(
  "ap_close_udist",
  "ap_close_uvar",
  "ap_close_udist_strength",
  "ap_close_fav_like",
  "ap_close_mean_others_like",
  "ap_close_n_parties_rated",
  "ap_close_has_fav_rating",
  "ap_close_strength_raw",
  "ap_close_strength_scaled",
  "ap_close_n_other_parties",

  "ap_weighted_variation",
  "ap_close_weighted_distance",
  "ap_close_unweighted_distance",
  "ap_vote_weighted_distance",

  "ap_close_route",
  "ap_close_questionnaire_valid",
  "ap_anchor_close_raw",
  "ap_anchor_vote_raw",
  "ap_anchor_close_letter",
  "ap_anchor_vote_letter",

  "ap_close_anchor_rating",
  "ap_close_n_other_unweighted",
  "ap_close_n_other_weighted",
  "ap_close_other_vote_share_coverage",

  "ap_vote_anchor_rating",
  "ap_vote_n_other_unweighted",
  "ap_vote_n_other_weighted",
  "ap_vote_other_vote_share_coverage",

  "ap_wv_n_ratings",
  "ap_wv_vote_share_coverage",
  "ap_weighted_mean_rating"
)

df_combined <- df_combined %>%
  dplyr::select(
    -dplyr::any_of(
      old_ap_vars
    )
  ) %>%
  dplyr::mutate(
    respondent_id =
      as.character(
        respondent_id
      ),
    election_study_id =
      as.character(
        election_study_id
      )
  ) %>%
  dplyr::left_join(
    ap_base,
    by = c(
      "respondent_id",
      "election_study_id"
    )
  ) %>%
  dplyr::left_join(
    ap_close_measures,
    by = c(
      "respondent_id",
      "election_study_id"
    )
  ) %>%
  dplyr::left_join(
    ap_vote_measures %>%
      dplyr::select(
        respondent_id,
        election_study_id,
        ap_vote_anchor_rating,
        ap_vote_n_other_weighted,
        ap_vote_other_vote_share_coverage,
        ap_vote_weighted_distance
      ),
    by = c(
      "respondent_id",
      "election_study_id"
    )
  ) %>%
  dplyr::left_join(
    ap_weighted_variation_measures,
    by = c(
      "respondent_id",
      "election_study_id"
    )
  )

ap_diagnostics <- df_combined %>%
  dplyr::group_by(
    election_study_id
  ) %>%
  dplyr::summarise(
    n_persons =
      dplyr::n(),

    n_ap_weighted_variation =
      sum(
        is.finite(
          ap_weighted_variation
        )
      ),

    share_ap_weighted_variation =
      mean(
        is.finite(
          ap_weighted_variation
        )
      ),

    n_ap_close_weighted_distance =
      sum(
        is.finite(
          ap_close_weighted_distance
        )
      ),

    share_ap_close_weighted_distance =
      mean(
        is.finite(
          ap_close_weighted_distance
        )
      ),

    n_ap_close_unweighted_distance =
      sum(
        is.finite(
          ap_close_unweighted_distance
        )
      ),

    share_ap_close_unweighted_distance =
      mean(
        is.finite(
          ap_close_unweighted_distance
        )
      ),

    n_ap_vote_weighted_distance =
      sum(
        is.finite(
          ap_vote_weighted_distance
        )
      ),

    share_ap_vote_weighted_distance =
      mean(
        is.finite(
          ap_vote_weighted_distance
        )
      ),

    mean_wv_vote_share_coverage =
      mean(
        ap_wv_vote_share_coverage,
        na.rm = TRUE
      ),

    mean_close_other_vote_share_coverage =
      mean(
        ap_close_other_vote_share_coverage[
          is.finite(
            ap_close_weighted_distance
          )
        ],
        na.rm = TRUE
      ),

    mean_vote_other_vote_share_coverage =
      mean(
        ap_vote_other_vote_share_coverage[
          is.finite(
            ap_vote_weighted_distance
          )
        ],
        na.rm = TRUE
      ),

    .groups = "drop"
  )

cat("
Neu berechnete AP-Maße:
")
print(
  ap_diagnostics,
  n = Inf
)

readr::write_csv(
  ap_diagnostics,
  file.path(
    DIR_MODELS,
    "ap_measure_diagnostics_scaled_midpoint.csv"
  )
)

cat(
  "✓ Finale AP-Maße berechnet und in den Analysedatensatz übernommen
"
)


###############################################################################
## 17) UEBERGREIFENDE QUALITAETSKONTROLLE
###############################################################################

cat("\n")
cat("============================================================\n")
cat("Uebergreifende Qualitaetskontrolle\n")
cat("============================================================\n")

# Eindeutigkeit der Personen-IDs
n_duplicates <- df_combined %>%
  dplyr::count(respondent_id, election_study_id) %>%
  dplyr::filter(n > 1) %>%
  nrow()

if (n_duplicates > 0) {
  stop(
    "Der finale Datensatz enthaelt ", n_duplicates,
    " doppelte Person-Fall-Kombinationen.",
    call. = FALSE
  )
}
cat("✓ Person-Fall-Kombinationen sind eindeutig\n")

# Join-Vollstaendigkeit
n_without_covariates <- sum(is.na(df_combined$age_clean))
cat("  Personen ohne age_clean nach Join:", n_without_covariates, "\n")

# Fall- und Profilgroessen
cat("\nFall- und Profilgroessen:\n")
df_combined %>%
  dplyr::count(election_study_id, lpa_class, lpa_class_label) %>%
  group_by(election_study_id) %>%
  dplyr::mutate(pct = 100 * n / sum(n)) %>%
  ungroup() %>%
  print(n = Inf)

# Posterior-Wahrscheinlichkeiten muessen fallbezogen zu 1 summieren.
posterior_cols_all <- names(df_combined) %>%
  str_subset("^posterior_class_[0-9]+$")

posterior_check <- map_dfr(studies, function(study) {
  k <- length(class_labels[[study]])
  cols <- paste0("posterior_class_", seq_len(k))
  missing <- setdiff(cols, names(df_combined))

  if (length(missing) > 0) {
    stop(
      "Fehlende Posterior-Spalten fuer ", study, ": ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }

  d <- df_combined %>% filter(election_study_id == study)
  sums <- rowSums(d[, cols, drop = FALSE], na.rm = FALSE)

  tibble(
    election_study_id = study,
    n = nrow(d),
    n_missing_sum = sum(is.na(sums)),
    min_sum = min(sums, na.rm = TRUE),
    max_sum = max(sums, na.rm = TRUE),
    max_abs_deviation = max(abs(sums - 1), na.rm = TRUE)
  )
})

cat("\nPosterior-Summen:\n")
print(posterior_check)

if (any(posterior_check$max_abs_deviation > 1e-5, na.rm = TRUE)) {
  warning("Posterior-Wahrscheinlichkeiten summieren sich nicht ueberall auf 1.")
}

# Harte Klasse und maximale Posterior-Wahrscheinlichkeit vergleichen.
class_check <- map_dfr(studies, function(study) {
  k <- length(class_labels[[study]])
  cols <- paste0("posterior_class_", seq_len(k))
  d <- df_combined %>% filter(election_study_id == study)
  max_class <- max.col(as.matrix(d[, cols, drop = FALSE]), ties.method = "first")

  tibble(
    election_study_id = study,
    n = nrow(d),
    n_class_mismatch = sum(max_class != d$lpa_class, na.rm = TRUE),
    mean_max_posterior = mean(d$lpa_posterior, na.rm = TRUE)
  )
})

cat("\nKlassenzuordnung und mittlere maximale Posterior-Wahrscheinlichkeit:\n")
print(class_check)

###############################################################################
## 18) SPEICHERN
###############################################################################

PATH_OUT <- file.path(DIR_MODELS, "df_lpa_analysis_scaled_midpoint.rds")

saveRDS(df_combined, PATH_OUT)

cat("\n")
cat("============================================================\n")
cat("Fertig.\n\n")
cat(sprintf("Output:   %s\n", PATH_OUT))
cat(sprintf("N:        %d\n", nrow(df_combined)))
cat(sprintf("Spalten:  %d\n", ncol(df_combined)))

cat("\n=== Final Variable Check ===\n")

outcome_vars_all <- c(
  "fav_party_short_20262301",
  "close_party_short_20262301",
  "best_party_short_20262301",
  "best_party_short_disp_20262301",
  "vote_lh_current_short_20262301",
  "vote_lh_current_short_disp_20262301",
  "vote_prev_lh_short_20262301",
  "vote_prev_lh_short_disp_20262301"
)

for (v in outcome_vars_all) {
  exists <- v %in% names(df_combined)
  if (exists) {
    n_nonNA <- sum(!is.na(df_combined[[v]]))
    n_dnv_upper <- sum(df_combined[[v]] == "DID_NOT_VOTE", na.rm = TRUE)
    n_dnv_lower <- sum(df_combined[[v]] == "did not vote", na.rm = TRUE)

    status <- if (grepl("disp", v) && n_dnv_lower > 0) {
      "✅"
    } else if (!grepl("disp", v) && n_dnv_upper > 0) {
      "✅"
    } else if (n_nonNA > 0) {
      "⚠️ "
    } else {
      "❌"
    }

    cat(sprintf(
      "  %s %-45s: %d non-NA, %d 'DID_NOT_VOTE', %d 'did not vote'\n",
      status, v, n_nonNA, n_dnv_upper, n_dnv_lower
    ))
  } else {
    cat(sprintf("  ❌ %-45s: MISSING\n", v))
  }
}

cat("\n============================================================\n")
cat("\nDer gemeinsame Datensatz kann nun von allen Regressionsskripten eingelesen werden.\n")
cat("============================================================\n")
# @ende

# rq3-profilverteilung  Soziodemografische Verteilungen innerhalb der modal zugeordneten Profile berechnen ----
# @schritt rq3-profilverteilung
status <- system2(file.path(R.home("bin"), "Rscript"),
                  c("--vanilla", "skripte/ergaenzungen/soziodemografie/tabelle.R"))
if (status != 0L) stop("Soziodemografische Verteilungen innerhalb der modal zugeordneten Profile berechnen fehlgeschlagen (Status ", status, ").", call. = FALSE)
# @ende

# rq3-02  Regressionsvariablen und Fallzahlen prüfen ----
# @schritt rq3-02
###############################################################################
## DISS_2026 — 04_B_diagnose_regression_variables.R
## Umfassende Diagnose der für die Regressionsanalysen vorbereiteten Variablen
##
## Voraussetzung:
##   Entweder liegt df_combined nach dem Lauf von 04 im Environment,
##   oder der gespeicherte gemeinsame Analysedatensatz ist vorhanden.
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
})

###############################################################################
## 0) KONFIGURATION
###############################################################################

PATH_IN <- here(
  "outputs", "models", "tidylpa_scaled_midpoint",
  "df_lpa_analysis_scaled_midpoint.rds"
)

DIR_OUT <- here(
  "outputs", "diagnostics", "regression_variables_scaled_midpoint"
)

dir.create(DIR_OUT, recursive = TRUE, showWarnings = FALSE)

studies <- c("AUT_2017", "DEU_2021", "GRC_2019")

study_labels <- c(
  AUT_2017 = "Österreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

SAVE_PLOTS <- TRUE

###############################################################################
## 1) DATEN LADEN
###############################################################################

if (exists("df_combined", inherits = TRUE)) {
  df <- get("df_combined", inherits = TRUE)
  cat("✓ Verwende df_combined aus dem Environment.\n")
} else {
  if (!file.exists(PATH_IN)) {
    stop("Weder df_combined noch RDS gefunden: ", PATH_IN, call. = FALSE)
  }
  df <- readRDS(PATH_IN)
  cat("✓ Gemeinsamen Analysedatensatz geladen: ", PATH_IN, "\n", sep = "")
}

df <- df %>%
  filter(election_study_id %in% studies) %>%
  mutate(
    study_label = recode(
      election_study_id,
      !!!study_labels,
      .default = election_study_id
    )
  )

###############################################################################
## 2) VARIABLENREGISTER
###############################################################################

continuous_vars <- c(
  "age_clean",
  "left_right_clean",
  "hh_income_rank",
  "education_ordinal",
  "education_rank",
  "pol_interest_rev",
  "pol_media_follow_rev",
  "internal_efficacy_rev",
  "satisfaction_democracy_rev",
  "strong_leader_rules_rev",
  "gov_performance_overall_rev",
  "gov_decrease_income_diff_rev",
  "immig_good_econ_rev",
  "economy_state_rev",
  "immig_increase_crime_rev",
  "grandparents_born_rev",
  "speak_language_rev"
)

binary_vars <- c(
  "gender_female",
  "education_recodedHigh",
  "education_recodedLow",
  "rural_suburbs",
  "rural_smallmid",
  "rural_largecity",
  "empl_unemployed",
  "empl_student",
  "empl_out_lf",
  "gen_greatest",
  "gen_silent",
  "gen_baby_boomers",
  "gen_x",
  "gen_y",
  "gen_z"
)

categorical_vars <- c(
  "lpa_class",
  "lpa_class_label",
  "rural_urban",
  "empl_status_4cat",
  "employment_status",
  "hh_income_label"
)

weight_vars <- c(
  "weight_polity_DEMOGRAPHIC",
  "weight_polity_POLITICAL"
)

party_outcome_vars <- c(
  "fav_party_short_20262301",
  "close_party_short_20262301",
  "best_party_short_20262301",
  "vote_lh_current_short_20262301",
  "vote_prev_lh_short_20262301"
)

posterior_vars <- names(df) %>%
  str_subset("^posterior_class_[0-9]+$")

all_requested <- unique(c(
  continuous_vars, binary_vars, categorical_vars,
  weight_vars, party_outcome_vars, posterior_vars,
  "lpa_posterior"
))

missing_from_data <- setdiff(all_requested, names(df))
if (length(missing_from_data) > 0) {
  cat("\n⚠ Nicht vorhandene Registervariablen:\n")
  walk(missing_from_data, ~ cat("  - ", .x, "\n", sep = ""))
}

continuous_vars <- intersect(continuous_vars, names(df))
binary_vars <- intersect(binary_vars, names(df))
categorical_vars <- intersect(categorical_vars, names(df))
weight_vars <- intersect(weight_vars, names(df))
party_outcome_vars <- intersect(party_outcome_vars, names(df))

###############################################################################
## 3) ALLGEMEINE STRUKTUR UND MISSINGNESS
###############################################################################

cat("\n============================================================\n")
cat("DIAGNOSE DER REGRESSIONSVARIABLEN\n")
cat("============================================================\n")
cat("N =", nrow(df), "| Spalten =", ncol(df), "\n")

variable_missingness <- map_dfr(
  intersect(all_requested, names(df)),
  function(v) {
    df %>%
      group_by(election_study_id, study_label) %>%
      summarise(
        variable = v,
        n = n(),
        n_valid = sum(!is.na(.data[[v]])),
        n_missing = sum(is.na(.data[[v]])),
        missing_pct = 100 * mean(is.na(.data[[v]])),
        n_distinct = n_distinct(.data[[v]], na.rm = TRUE),
        .groups = "drop"
      )
  }
) %>%
  mutate(missing_pct = round(missing_pct, 2)) %>%
  arrange(election_study_id, desc(missing_pct), variable)

print(variable_missingness, n = Inf)
write_csv(variable_missingness, file.path(DIR_OUT, "01_variable_missingness.csv"))

###############################################################################
## 4) NUMERISCHE VARIABLEN: LAGE, STREUUNG, GRENZEN
###############################################################################

numeric_summary <- map_dfr(continuous_vars, function(v) {
  df %>%
    group_by(election_study_id, study_label) %>%
    summarise(
      variable = v,
      n_valid = sum(!is.na(.data[[v]])),
      min = suppressWarnings(min(.data[[v]], na.rm = TRUE)),
      p25 = suppressWarnings(quantile(.data[[v]], .25, na.rm = TRUE)),
      median = suppressWarnings(median(.data[[v]], na.rm = TRUE)),
      mean = suppressWarnings(mean(.data[[v]], na.rm = TRUE)),
      p75 = suppressWarnings(quantile(.data[[v]], .75, na.rm = TRUE)),
      max = suppressWarnings(max(.data[[v]], na.rm = TRUE)),
      sd = suppressWarnings(sd(.data[[v]], na.rm = TRUE)),
      n_distinct = n_distinct(.data[[v]], na.rm = TRUE),
      .groups = "drop"
    )
}) %>%
  mutate(across(c(min, p25, median, mean, p75, max, sd), ~ round(.x, 3)))

cat("\nNumerische Variablen:\n")
print(numeric_summary, n = Inf)
write_csv(numeric_summary, file.path(DIR_OUT, "02_numeric_summary.csv"))

# Erwartete Grenzen für zentral recodierte Variablen
expected_ranges <- tribble(
  ~variable, ~lower, ~upper,
  "gender_female", 0, 1,
  "hh_income_rank", 0, 1,
  "education_ordinal", 0, 9,
  "education_rank", 0, 1,
  "lpa_posterior", 0, 1
) %>%
  bind_rows(tibble(variable = binary_vars, lower = 0, upper = 1)) %>%
  distinct(variable, .keep_all = TRUE) %>%
  filter(variable %in% names(df))

range_check <- map_dfr(seq_len(nrow(expected_ranges)), function(i) {
  v <- expected_ranges$variable[i]
  lo <- expected_ranges$lower[i]
  hi <- expected_ranges$upper[i]
  df %>%
    group_by(election_study_id, study_label) %>%
    summarise(
      variable = v,
      expected_min = lo,
      expected_max = hi,
      n_below = sum(.data[[v]] < lo, na.rm = TRUE),
      n_above = sum(.data[[v]] > hi, na.rm = TRUE),
      valid_range = n_below == 0 & n_above == 0,
      .groups = "drop"
    )
})

cat("\nBereichsprüfung:\n")
print(range_check, n = Inf)
write_csv(range_check, file.path(DIR_OUT, "03_range_check.csv"))

###############################################################################
## 5) BINÄR- UND KATEGORIEVARIABLEN
###############################################################################

binary_check <- map_dfr(binary_vars, function(v) {
  df %>%
    group_by(election_study_id, study_label) %>%
    summarise(
      variable = v,
      n_valid = sum(!is.na(.data[[v]])),
      n_zero = sum(.data[[v]] == 0, na.rm = TRUE),
      n_one = sum(.data[[v]] == 1, na.rm = TRUE),
      pct_one = 100 * mean(.data[[v]] == 1, na.rm = TRUE),
      n_other = sum(!is.na(.data[[v]]) & !.data[[v]] %in% c(0, 1)),
      .groups = "drop"
    )
}) %>%
  mutate(pct_one = round(pct_one, 2))

cat("\nBinärvariablen:\n")
print(binary_check, n = Inf)
write_csv(binary_check, file.path(DIR_OUT, "04_binary_check.csv"))

category_counts <- map_dfr(categorical_vars, function(v) {
  df %>%
    count(election_study_id, study_label, value = as.character(.data[[v]]), name = "n") %>%
    group_by(election_study_id, variable = v) %>%
    mutate(pct = 100 * n / sum(n)) %>%
    ungroup()
}) %>%
  mutate(pct = round(pct, 2))

write_csv(category_counts, file.path(DIR_OUT, "05_categorical_frequencies.csv"))

###############################################################################
## 6) DUMMY-BLÖCKE AUF INNERE KONSISTENZ PRÜFEN
###############################################################################

dummy_blocks <- list(
  education = intersect(c("education_recodedLow", "education_recodedHigh"), names(df)),
  rural = intersect(c("rural_suburbs", "rural_smallmid", "rural_largecity"), names(df)),
  employment = intersect(c("empl_unemployed", "empl_student", "empl_out_lf"), names(df)),
  generation = intersect(c("gen_greatest", "gen_silent", "gen_baby_boomers", "gen_x", "gen_y", "gen_z"), names(df))
)

dummy_block_check <- imap_dfr(dummy_blocks, function(vars, block) {
  if (length(vars) == 0) return(tibble())
  sums <- rowSums(df[, vars, drop = FALSE], na.rm = FALSE)
  tibble(
    election_study_id = df$election_study_id,
    block = block,
    dummy_sum = sums
  ) %>%
    group_by(election_study_id, block) %>%
    summarise(
      n = n(),
      n_missing = sum(is.na(dummy_sum)),
      n_sum_0 = sum(dummy_sum == 0, na.rm = TRUE),
      n_sum_1 = sum(dummy_sum == 1, na.rm = TRUE),
      n_sum_gt1 = sum(dummy_sum > 1, na.rm = TRUE),
      .groups = "drop"
    )
})

cat("\nDummy-Blöcke:\n")
print(dummy_block_check, n = Inf)
write_csv(dummy_block_check, file.path(DIR_OUT, "06_dummy_block_check.csv"))

###############################################################################
## 7) KORRELATIONEN UND MULTIKOLLINEARITÄTS-SCREENING
###############################################################################

corr_vars <- intersect(c(
  "age_clean", "left_right_clean", "education_rank", "hh_income_rank",
  "pol_interest_rev", "internal_efficacy_rev", "satisfaction_democracy_rev"
), names(df))

correlations <- map_dfr(studies, function(study) {
  d <- df %>% filter(election_study_id == study) %>% select(all_of(corr_vars))
  if (ncol(d) < 2) return(tibble())
  m <- cor(d, use = "pairwise.complete.obs", method = "spearman")
  as.data.frame(as.table(m), stringsAsFactors = FALSE) %>%
    as_tibble() %>%
    rename(variable_1 = Var1, variable_2 = Var2, rho = Freq) %>%
    mutate(election_study_id = study, .before = 1)
}) %>%
  filter(variable_1 != variable_2) %>%
  mutate(abs_rho = abs(rho)) %>%
  arrange(election_study_id, desc(abs_rho))

cat("\nStärkste Spearman-Korrelationen:\n")
print(correlations %>% group_by(election_study_id) %>% slice_max(abs_rho, n = 10), n = Inf)
write_csv(correlations, file.path(DIR_OUT, "07_spearman_correlations.csv"))

###############################################################################
## 8) EINKOMMEN UND BILDUNG
###############################################################################

if (all(c("hh_income_rank", "education_ordinal") %in% names(df))) {
  income_education <- df %>%
    group_by(election_study_id, study_label) %>%
    group_modify(~ {
      d <- .x %>% filter(!is.na(hh_income_rank), !is.na(education_ordinal))
      if (nrow(d) < 3 || n_distinct(d$hh_income_rank) < 2 || n_distinct(d$education_ordinal) < 2) {
        return(tibble(n_complete = nrow(d), spearman_rho = NA_real_, p_value = NA_real_))
      }
      z <- cor.test(d$hh_income_rank, d$education_ordinal, method = "spearman", exact = FALSE)
      tibble(n_complete = nrow(d), spearman_rho = unname(z$estimate), p_value = z$p.value)
    }) %>%
    ungroup() %>%
    mutate(spearman_rho = round(spearman_rho, 3), p_value = signif(p_value, 3))

  cat("\nEinkommen–Bildung:\n")
  print(income_education, n = Inf)
  write_csv(income_education, file.path(DIR_OUT, "08_income_education_correlation.csv"))
}

###############################################################################
## 9) GEWICHTE
###############################################################################

weight_summary <- map_dfr(weight_vars, function(v) {
  df %>%
    group_by(election_study_id, study_label) %>%
    summarise(
      variable = v,
      n_valid = sum(!is.na(.data[[v]])),
      min = min(.data[[v]], na.rm = TRUE),
      mean = mean(.data[[v]], na.rm = TRUE),
      max = max(.data[[v]], na.rm = TRUE),
      sd = sd(.data[[v]], na.rm = TRUE),
      n_nonpositive = sum(.data[[v]] <= 0, na.rm = TRUE),
      .groups = "drop"
    )
}) %>%
  mutate(across(c(min, mean, max, sd), ~ round(.x, 3)))

cat("\nGewichte:\n")
print(weight_summary, n = Inf)
write_csv(weight_summary, file.path(DIR_OUT, "09_weight_summary.csv"))

###############################################################################
## 10) POSTERIOR-WAHRSCHEINLICHKEITEN
###############################################################################

posterior_check <- map_dfr(studies, function(study) {
  d <- df %>% filter(election_study_id == study)
  k <- max(d$lpa_class, na.rm = TRUE)
  vars <- paste0("posterior_class_", seq_len(k))
  vars <- intersect(vars, names(d))
  sums <- rowSums(d[, vars, drop = FALSE], na.rm = FALSE)
  tibble(
    election_study_id = study,
    n = nrow(d),
    mean_max_posterior = mean(d$lpa_posterior, na.rm = TRUE),
    min_max_posterior = min(d$lpa_posterior, na.rm = TRUE),
    max_abs_sum_deviation = max(abs(sums - 1), na.rm = TRUE),
    n_sum_deviation_gt_0002 = sum(abs(sums - 1) > 2e-4, na.rm = TRUE)
  )
})

cat("\nPosterior-Diagnose:\n")
print(posterior_check, n = Inf)
write_csv(posterior_check, file.path(DIR_OUT, "10_posterior_check.csv"))

###############################################################################
## 11) COMPLETE-CASE-FALLZAHLEN FÜR VORAUSSICHTLICHE MODELLSPEZIFIKATIONEN
###############################################################################

model_sets <- list(
  core = c(
    "gender_female", "age_clean", "left_right_clean",
    "education_recodedLow", "education_recodedHigh",
    "rural_suburbs", "rural_smallmid", "rural_largecity"
  ),
  core_income = c(
    "gender_female", "age_clean", "left_right_clean",
    "education_recodedLow", "education_recodedHigh", "hh_income_rank",
    "rural_suburbs", "rural_smallmid", "rural_largecity"
  ),
  extended = c(
    "gender_female", "age_clean", "left_right_clean",
    "education_recodedLow", "education_recodedHigh", "hh_income_rank",
    "rural_suburbs", "rural_smallmid", "rural_largecity",
    "empl_unemployed", "empl_student", "empl_out_lf"
  )
)

complete_case_summary <- imap_dfr(model_sets, function(vars, model) {
  vars <- intersect(vars, names(df))
  df %>%
    group_by(election_study_id, study_label) %>%
    summarise(
      model = model,
      n_total = n(),
      n_complete = sum(complete.cases(pick(all_of(vars)))),
      pct_complete = 100 * n_complete / n_total,
      .groups = "drop"
    )
}) %>%
  mutate(pct_complete = round(pct_complete, 2))

cat("\nComplete-Case-Fallzahlen:\n")
print(complete_case_summary, n = Inf)
write_csv(complete_case_summary, file.path(DIR_OUT, "11_complete_case_summary.csv"))

###############################################################################
## 12) PARTY-OUTCOMES: HÄUFIGKEITEN UND SELTENE KATEGORIEN
###############################################################################

party_counts <- map_dfr(party_outcome_vars, function(v) {
  df %>%
    count(election_study_id, study_label, outcome = v, category = as.character(.data[[v]]), name = "n") %>%
    group_by(election_study_id, outcome) %>%
    mutate(pct = 100 * n / sum(n)) %>%
    ungroup()
}) %>%
  mutate(pct = round(pct, 2)) %>%
  arrange(outcome, election_study_id, desc(n))

write_csv(party_counts, file.path(DIR_OUT, "12_party_outcome_counts.csv"))

###############################################################################
## 13) PLOTS
###############################################################################

if (SAVE_PLOTS) {
  # Missingness-Heatmap
  p_missing <- variable_missingness %>%
    filter(variable %in% c(continuous_vars, binary_vars, weight_vars)) %>%
    ggplot(aes(x = study_label, y = fct_reorder(variable, missing_pct), fill = missing_pct)) +
    geom_tile() +
    geom_text(aes(label = sprintf("%.1f", missing_pct)), size = 3) +
    labs(
      title = "Fehlende Werte der Regressionsvariablen",
      x = NULL, y = NULL, fill = "Fehlend (%)"
    ) +
    theme_minimal(base_size = 12) +
    theme(panel.grid = element_blank())

  ggsave(file.path(DIR_OUT, "missingness_heatmap.png"), p_missing,
         width = 10, height = 9, dpi = 320, bg = "white")

  # Einkommen nach Land
  if ("hh_income_rank" %in% names(df)) {
    p_income <- df %>%
      filter(!is.na(hh_income_rank)) %>%
      ggplot(aes(hh_income_rank)) +
      geom_histogram(binwidth = .05, boundary = 0) +
      facet_wrap(~ study_label, ncol = 1, scales = "free_y") +
      scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, .2)) +
      labs(title = "Verteilung des relativen Haushaltseinkommens",
           x = "Relativer Einkommensrang", y = "Anzahl") +
      theme_minimal(base_size = 13)

    ggsave(file.path(DIR_OUT, "income_distribution_country.png"), p_income,
           width = 8, height = 8, dpi = 320, bg = "white")
  }

  # Einkommen nach Profil
  if (all(c("hh_income_rank", "lpa_class_label") %in% names(df))) {
    p_income_profile <- df %>%
      filter(!is.na(hh_income_rank)) %>%
      ggplot(aes(x = str_wrap(lpa_class_label, 24), y = hh_income_rank)) +
      geom_boxplot(outlier.alpha = .25) +
      facet_wrap(~ study_label, scales = "free_x") +
      scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, .2)) +
      labs(title = "Relatives Haushaltseinkommen nach Profil",
           x = NULL, y = "Relativer Einkommensrang") +
      theme_minimal(base_size = 12) +
      theme(axis.text.x = element_text(angle = 25, hjust = 1, size = 8))

    ggsave(file.path(DIR_OUT, "income_by_profile.png"), p_income_profile,
           width = 14, height = 7, dpi = 320, bg = "white")
  }
}

###############################################################################
## 14) ABSCHLUSS
###############################################################################

cat("\n============================================================\n")
cat("DIAGNOSE ABGESCHLOSSEN\n")
cat("Outputs: ", DIR_OUT, "\n", sep = "")
cat("============================================================\n")
# @ende

# rq3-03-bundles-neu  Neu geschätzte Messmodelle und Zuordnungen zusammenführen ----
# @schritt rq3-03-bundles-neu
###############################################################################
## DISS_2026 — 05_00_DIAGNOSE_TWOSTEP_READINESS_v2.R
##
## Zweck
## -----
## Prüft, ob die gespeicherten finalen LPA-Modelle alle Informationen enthalten,
## die für eine Two-Step-Analyse mit externen Kovariaten benötigt werden.
##
## Im Two-Step-Ansatz wird:
##   1. das bereits geschätzte LPA-Messmodell unverändert beibehalten,
##   2. im Strukturmodell nur P(Klasse | Kovariaten) neu geschätzt.
##
## Das Skript prüft insbesondere:
##   - Vorhandensein und Klasse der finalen Fit-Objekte
##   - mclust-/tidyLPA-Struktur der gespeicherten Modelle
##   - Mischungsanteile, Klassenmittelwerte und Kovarianzmatrizen
##   - Übereinstimmung von Indikatorreihenfolge und Analysedaten
##   - positive Definitheit der Kovarianzmatrizen
##   - Rekonstruktion der Posterior-Wahrscheinlichkeiten aus den Messparametern
##   - Übereinstimmung mit den gespeicherten Assignment-Dateien
##   - Verfügbarkeit von IDs, Kovariaten und Gewichten
##   - Vollständigkeit der Voraussetzungen für Two-Step und ML-Three-Step
##
## Input
## -----
## outputs/models/tidylpa_scaled_midpoint/lpa_final_<LAND>.rds
## outputs/tables/tidylpa_scaled_midpoint/final/lpa_assignment_<LAND>.csv
## outputs/models/tidylpa_scaled_midpoint/
##   df_lpa_analysis_scaled_midpoint.rds
##
## Output
## ------
## outputs/diagnostics/twostep_readiness_scaled_midpoint/
##
## Das Skript verändert keine Modelle und schätzt keine LPA neu.
###############################################################################

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(stringr)
  library(tibble)
  library(here)
  library(tidyLPA)
  library(mclust)
})

options(dplyr.summarise.inform = FALSE)

###############################################################################
## 0) EINSTELLUNGEN UND PFADE
###############################################################################

STUDIES <- c("AUT_2017", "DEU_2021", "GRC_2019")

# Standard: alle drei Fälle prüfen.
RUN_STUDIES <- STUDIES

# Für einen schnellen Test ausschließlich Österreich verwenden:
# RUN_STUDIES <- "AUT_2017"

PATH_ANALYSIS <- here(
  "outputs", "models", "tidylpa_scaled_midpoint",
  "df_lpa_analysis_scaled_midpoint.rds"
)

DIR_MODELS <- here(
  "outputs", "models", "tidylpa_scaled_midpoint"
)

DIR_ASSIGNMENTS <- here(
  "outputs", "tables", "tidylpa_scaled_midpoint", "final"
)

DIR_OUT <- here(
  "outputs", "diagnostics",
  "twostep_readiness_scaled_midpoint"
)

DIR_BUNDLES <- file.path(DIR_OUT, "measurement_bundles")

dir.create(DIR_OUT, recursive = TRUE, showWarnings = FALSE)
dir.create(DIR_BUNDLES, recursive = TRUE, showWarnings = FALSE)

# Numerische Toleranzen
TOL_POSTERIOR_SUM <- 2e-4
TOL_RECONSTRUCTION <- 1e-5
TOL_ASSIGNMENT_ROUNDED <- 2e-4
TOL_PROPORTIONS <- 1e-8
TOL_SYMMETRY <- 1e-8
TOL_EIGENVALUE <- 1e-8

###############################################################################
## 1) VERBINDLICHE LPA-SPEZIFIKATIONEN
###############################################################################

study_specs <- list(
  AUT_2017 = list(
    model_number = 3L,
    expected_model_name = "EEE",
    classes = 4L,
    indicator_vars = c(
      "EXCL_score_scaled_midpoint",
      "Anti_Elitist_score_scaled_midpoint",
      "Minimal_PRG_score_scaled_midpoint"
    ),
    indicator_short = c("EXCL", "AE", "MPRG")
  ),
  DEU_2021 = list(
    model_number = 2L,
    expected_model_name = "VVI",
    classes = 3L,
    indicator_vars = c(
      "EXCL_score_scaled_midpoint",
      "POPU_score_scaled_midpoint",
      "PRG_score_scaled_midpoint"
    ),
    indicator_short = c("EXCL", "POP", "PRG")
  ),
  GRC_2019 = list(
    model_number = 2L,
    expected_model_name = "VVI",
    classes = 3L,
    indicator_vars = c(
      "EXCL_score_scaled_midpoint",
      "POPU_score_scaled_midpoint",
      "PRG_score_scaled_midpoint"
    ),
    indicator_short = c("EXCL", "POP", "PRG")
  )
)

class_labels <- list(
  AUT_2017 = c(
    "1" = "exklusionistisch und anti-elitär geneigte Grauzone",
    "2" = "anti-anti-elitäre Minimalpragmatiker",
    "3" = "anti-exklusionistische Minimalpragmatiker",
    "4" = "anti-elitäre und exklusionistische Minimalpragmatiker"
  ),
  DEU_2021 = c(
    "1" = "anti-populistische Pragmatiker",
    "2" = "exklusionistisch neigende Populisten",
    "3" = "pragmatisch geneigte Grauzone"
  ),
  GRC_2019 = c(
    "1" = "Pragmatisten",
    "2" = "populistisch geneigte Grauzone",
    "3" = "exklusionistisch geneigte und anti-pragmatische Populisten"
  )
)

# Vorgesehene externe Variablen der späteren Strukturmodelle
covariate_modules <- list(
  M0_generations = c(
    "gen_greatest", "gen_silent", "gen_baby_boomers",
    "gen_x", "gen_y"
  ),
  M1_sociodem = c(
    "gender_female",
    "age_clean",
    "education_recodedHigh",
    "education_recodedLow",
    "hh_income_rank",
    "rural_suburbs",
    "rural_smallmid",
    "rural_largecity",
    "empl_unemployed",
    "empl_student",
    "empl_out_lf"
  ),
  M2_involvement = c(
    "pol_interest_rev",
    "pol_media_follow_rev",
    "internal_efficacy_rev"
  ),
  M3_system = c(
    "satisfaction_democracy_rev",
    "strong_leader_rules_rev",
    "gov_performance_overall_rev"
  ),
  M4_policy = c(
    "left_right_clean",
    "gov_decrease_income_diff_rev",
    "immig_good_econ_rev",
    "economy_state_rev"
  ),
  M5_nativism = c(
    "immig_increase_crime_rev",
    "grandparents_born_rev",
    "speak_language_rev"
  )
)

control_vars <- c(
  "gender_female",
  "age_clean",
  "education_recodedHigh",
  "education_recodedLow",
  "hh_income_rank",
  "empl_unemployed"
)

weight_vars <- c(
  "weight_polity_DEMOGRAPHIC",
  "weight_polity_POLITICAL"
)

###############################################################################
## 2) HILFSFUNKTIONEN
###############################################################################

safe_try <- function(expr) {
  tryCatch(
    expr,
    error = function(e) structure(
      list(message = conditionMessage(e)),
      class = "diagnostic_error"
    )
  )
}

is_diag_error <- function(x) inherits(x, "diagnostic_error")

find_objects_by_class <- function(x, target_class, path = "root", depth = 0L,
                                  max_depth = 8L) {
  found <- list()

  if (inherits(x, target_class)) {
    found[[path]] <- x
  }

  if (depth >= max_depth) return(found)

  if (is.list(x) || is.environment(x)) {
    nms <- names(x)
    if (is.null(nms)) nms <- as.character(seq_along(x))

    for (i in seq_along(x)) {
      child <- safe_try(x[[i]])
      if (is_diag_error(child)) next

      child_path <- paste0(path, "$", nms[[i]])
      child_found <- find_objects_by_class(
        child,
        target_class = target_class,
        path = child_path,
        depth = depth + 1L,
        max_depth = max_depth
      )
      found <- c(found, child_found)
    }
  }

  found
}

normalise_mean_matrix <- function(mu, d, g) {
  mu <- as.matrix(mu)

  if (identical(dim(mu), c(d, g))) return(mu)
  if (identical(dim(mu), c(g, d))) return(t(mu))

  stop(
    "Unerwartete Dimension der Mittelwertmatrix: ",
    paste(dim(mu), collapse = " × "),
    "; erwartet ", d, " × ", g, " oder ", g, " × ", d,
    call. = FALSE
  )
}

normalise_sigma_array <- function(sigma, d, g) {
  dims <- dim(sigma)

  if (is.null(dims)) {
    stop("Kovarianzparameter besitzen keine Dimension.", call. = FALSE)
  }

  if (length(dims) == 2L && identical(dims, c(d, d))) {
    out <- array(NA_real_, dim = c(d, d, g))
    for (k in seq_len(g)) out[, , k] <- sigma
    return(out)
  }

  if (length(dims) == 3L && identical(dims, c(d, d, g))) {
    return(sigma)
  }

  if (length(dims) == 3L && identical(dims, c(g, d, d))) {
    return(aperm(sigma, c(2, 3, 1)))
  }

  stop(
    "Unerwartete Dimension der Kovarianzparameter: ",
    paste(dims, collapse = " × "),
    call. = FALSE
  )
}

extract_mclust_core <- function(fit, study, spec) {
  candidates <- find_objects_by_class(fit, "Mclust")

  if (length(candidates) == 0) {
    stop(
      "Im gespeicherten tidyLPA-Objekt wurde kein Objekt der Klasse 'Mclust' gefunden.",
      call. = FALSE
    )
  }

  # Das umfangreichste Mclust-Objekt ist in tidyLPA üblicherweise der finale Fit.
  candidate_sizes <- purrr::map_dbl(candidates, ~ as.numeric(object.size(.x)))
  selected_path <- names(candidates)[which.max(candidate_sizes)]
  mc <- candidates[[selected_path]]

  if (is.null(mc$parameters$mean) ||
      is.null(mc$parameters$variance$sigma) ||
      is.null(mc$parameters$pro)) {
    stop(
      "Das gefundene Mclust-Objekt enthält nicht alle Messparameter.",
      call. = FALSE
    )
  }

  data_matrix <- as.matrix(mc$data)
  storage.mode(data_matrix) <- "double"

  d <- ncol(data_matrix)
  g <- spec$classes

  means <- normalise_mean_matrix(
    mc$parameters$mean,
    d = d,
    g = g
  )

  sigma <- normalise_sigma_array(
    mc$parameters$variance$sigma,
    d = d,
    g = g
  )

  proportions <- as.numeric(mc$parameters$pro)

  list(
    mclust_object = mc,
    mclust_path = selected_path,
    model_name = as.character(mc$modelName),
    classes = as.integer(mc$G),
    data = data_matrix,
    indicator_names_fit = colnames(data_matrix),
    means = means,
    sigma = sigma,
    proportions = proportions,
    posterior = as.matrix(mc$z),
    classification = as.integer(mc$classification),
    loglik = as.numeric(mc$loglik),
    bic = as.numeric(mc$bic),
    n = nrow(data_matrix),
    d = d
  )
}

reconstruct_posterior <- function(core) {
  # Die Messparameter liefern je Person eine Dichte pro Profil. Die
  # Mischungsanteile werden genau einmal berücksichtigt.
  log_joint <- vapply(seq_len(core$classes), function(k) {
    mclust::dmvnorm(data = core$data, mean = core$means[, k],
                    sigma = core$sigma[, , k], log = TRUE) +
      log(core$proportions[k])
  }, numeric(core$n))
  weights <- exp(log_joint - apply(log_joint, 1L, max))
  z <- weights / rowSums(weights)
  stopifnot(all(is.finite(z)), all(z >= 0), all(z <= 1),
            max(abs(rowSums(z) - 1)) < TOL_POSTERIOR_SUM)

  # Ein frischer E-Schritt ist eine unabhängige Kontrolle dieser Rechnung.
  # Der gesonderte Vergleich mit dem im Originalfit gespeicherten z bleibt
  # in der Diagnosetabelle sichtbar.
  checked <- mclust::estep(data = core$data, modelName = core$model_name,
                           parameters = core$mclust_object$parameters)$z
  stopifnot(identical(dim(z), dim(checked)), all(is.finite(checked)),
            max(abs(z - checked)) < TOL_RECONSTRUCTION)
  z
}

covariance_diagnostics <- function(sigma, study) {
  purrr::map_dfr(
    seq_len(dim(sigma)[3]),
    function(k) {
      s <- sigma[, , k, drop = TRUE]
      eig <- eigen(s, symmetric = TRUE, only.values = TRUE)$values

      tibble(
        study = study,
        class = k,
        symmetric_max_deviation = max(abs(s - t(s))),
        minimum_eigenvalue = min(eig),
        maximum_eigenvalue = max(eig),
        condition_number = max(eig) / min(eig),
        positive_definite = all(eig > TOL_EIGENVALUE)
      )
    }
  )
}

posterior_comparison <- function(a, b, source_a, source_b, study) {
  if (!identical(dim(a), dim(b))) {
    return(
      tibble(
        study = study,
        source_a = source_a,
        source_b = source_b,
        comparable = FALSE,
        n = nrow(a),
        classes = ncol(a),
        max_abs_difference = NA_real_,
        mean_abs_difference = NA_real_,
        modal_class_changes = NA_integer_,
        classification_agreement = NA_real_
      )
    )
  }

  tibble(
    study = study,
    source_a = source_a,
    source_b = source_b,
    comparable = TRUE,
    n = nrow(a),
    classes = ncol(a),
    max_abs_difference = max(abs(a - b), na.rm = TRUE),
    mean_abs_difference = mean(abs(a - b), na.rm = TRUE),
    modal_class_changes = sum(max.col(a, ties.method = "first") !=
                              max.col(b, ties.method = "first")),
    classification_agreement = mean(
      max.col(a, ties.method = "first") ==
        max.col(b, ties.method = "first")
    )
  )
}

complete_case_report <- function(df_study, study, spec) {
  purrr::map_dfr(
    names(covariate_modules),
    function(module_name) {
      module_vars <- covariate_modules[[module_name]]
      vars_used <- if (module_name %in%
                       c("M2_involvement", "M3_system",
                         "M4_policy", "M5_nativism")) {
        unique(c(spec$indicator_vars, module_vars, control_vars))
      } else {
        unique(c(spec$indicator_vars, module_vars))
      }

      missing_vars <- setdiff(vars_used, names(df_study))

      if (length(missing_vars) > 0) {
        return(
          tibble(
            study = study,
            module = module_name,
            n_total_country = nrow(df_study),
            n_measurement_complete = sum(
              complete.cases(df_study[, spec$indicator_vars, drop = FALSE])
            ),
            n_structural_complete = NA_integer_,
            pct_structural_complete = NA_real_,
            missing_variables = paste(missing_vars, collapse = " | ")
          )
        )
      }

      cc <- complete.cases(df_study[, vars_used, drop = FALSE])

      tibble(
        study = study,
        module = module_name,
        n_total_country = nrow(df_study),
        n_measurement_complete = sum(
          complete.cases(df_study[, spec$indicator_vars, drop = FALSE])
        ),
        n_structural_complete = sum(cc),
        pct_structural_complete = 100 * mean(cc),
        missing_variables = ""
      )
    }
  )
}

###############################################################################
## 3) DATEN LADEN
###############################################################################

cat("\n============================================================\n")
cat("TWO-STEP-READINESS-DIAGNOSE\n")
cat("============================================================\n")
cat("Geprüfte Fälle: ", paste(RUN_STUDIES, collapse = ", "), "\n", sep = "")
cat("Hinweis: Es werden keine LPA- oder Regressionsmodelle neu geschätzt.\n\n")

if (!file.exists(PATH_ANALYSIS)) {
  stop(
    "Gemeinsamer Analysedatensatz nicht gefunden:\n",
    PATH_ANALYSIS,
    call. = FALSE
  )
}

df_analysis <- readRDS(PATH_ANALYSIS)

required_analysis_vars <- unique(c(
  "respondent_id",
  "election_study_id",
  unlist(purrr::map(study_specs[RUN_STUDIES], "indicator_vars")),
  unlist(covariate_modules),
  control_vars,
  weight_vars
))

analysis_availability <- tibble(
  variable = required_analysis_vars,
  available = required_analysis_vars %in% names(df_analysis)
)

write_csv(
  analysis_availability,
  file.path(DIR_OUT, "00_analysis_variable_availability.csv")
)

missing_required <- analysis_availability %>%
  filter(!available)

if (nrow(missing_required) > 0) {
  warning(
    "Im Analysedatensatz fehlen Variablen: ",
    paste(missing_required$variable, collapse = ", "),
    call. = FALSE
  )
}

###############################################################################
## 4) HAUPTDIAGNOSE JE LAND
###############################################################################

fit_inventory <- list()
parameter_inventory <- list()
covariance_inventory <- list()
posterior_inventory <- list()
assignment_inventory <- list()
complete_case_inventory <- list()
weight_inventory <- list()
bundle_inventory <- list()

for (study in RUN_STUDIES) {
  cat("\n------------------------------------------------------------\n")
  cat("Fall: ", study, "\n", sep = "")
  cat("------------------------------------------------------------\n")

  spec <- study_specs[[study]]

  path_fit <- file.path(
    DIR_MODELS,
    paste0("lpa_final_", study, ".rds")
  )

  path_assignment <- file.path(
    DIR_ASSIGNMENTS,
    paste0("lpa_assignment_", study, ".csv")
  )

  fit_exists <- file.exists(path_fit)
  assignment_exists <- file.exists(path_assignment)

  fit_inventory[[study]] <- tibble(
    study = study,
    fit_path = path_fit,
    fit_exists = fit_exists,
    assignment_path = path_assignment,
    assignment_exists = assignment_exists
  )

  if (!fit_exists) {
    cat("  ✗ Finales Fit-Objekt fehlt\n")
    next
  }

  fit <- readRDS(path_fit)

  cat("  ✓ Fit geladen | Klasse: ",
      paste(class(fit), collapse = ", "), "\n", sep = "")

  tidy_data <- safe_try(tidyLPA::get_data(fit) %>% as_tibble())
  tidy_estimates <- safe_try(tidyLPA::get_estimates(fit) %>% as_tibble())
  tidy_fit <- safe_try(tidyLPA::get_fit(fit) %>% as_tibble())

  core <- safe_try(extract_mclust_core(fit, study, spec))

  if (is_diag_error(core)) {
    fit_inventory[[study]] <- fit_inventory[[study]] %>%
      mutate(
        fit_class = paste(class(fit), collapse = " | "),
        mclust_found = FALSE,
        extraction_error = core$message
      )
    cat("  ✗ Messparameter konnten nicht extrahiert werden: ",
        core$message, "\n", sep = "")
    next
  }

  cat("  ✓ Mclust-Kern gefunden: ", core$mclust_path, "\n", sep = "")
  cat("  ✓ Modellname: ", core$model_name,
      " | Klassen: ", core$classes,
      " | N: ", core$n, "\n", sep = "")

  indicator_names_expected <- spec$indicator_short
  indicator_names_fit <- core$indicator_names_fit

  indicator_order_matches <- identical(
    as.character(indicator_names_fit),
    as.character(indicator_names_expected)
  )

  fit_inventory[[study]] <- fit_inventory[[study]] %>%
    mutate(
      fit_class = paste(class(fit), collapse = " | "),
      mclust_found = TRUE,
      extraction_error = "",
      mclust_path = core$mclust_path,
      model_name_observed = core$model_name,
      model_name_expected = spec$expected_model_name,
      model_name_matches = core$model_name == spec$expected_model_name,
      classes_observed = core$classes,
      classes_expected = spec$classes,
      classes_match = core$classes == spec$classes,
      n_fit = core$n,
      dimensions = core$d,
      indicator_names_fit = paste(indicator_names_fit, collapse = " | "),
      indicator_names_expected = paste(indicator_names_expected, collapse = " | "),
      indicator_order_matches = indicator_order_matches,
      proportions_sum = sum(core$proportions),
      proportions_valid = all(core$proportions > 0) &&
        abs(sum(core$proportions) - 1) < TOL_PROPORTIONS,
      posterior_available = !is.null(core$posterior),
      classification_available = !is.null(core$classification),
      tidy_data_available = !is_diag_error(tidy_data),
      tidy_estimates_available = !is_diag_error(tidy_estimates),
      tidy_fit_available = !is_diag_error(tidy_fit),
      loglik = core$loglik,
      bic = core$bic
    )

  # Parameterinventar
  parameter_inventory[[study]] <- bind_rows(
    tibble(
      study = study,
      parameter_type = "mixing_proportion",
      class = seq_len(core$classes),
      indicator_1 = NA_character_,
      indicator_2 = NA_character_,
      value = core$proportions
    ),
    purrr::map_dfr(
      seq_len(core$classes),
      function(k) {
        tibble(
          study = study,
          parameter_type = "mean",
          class = k,
          indicator_1 = indicator_names_expected,
          indicator_2 = NA_character_,
          value = core$means[, k]
        )
      }
    ),
    purrr::map_dfr(
      seq_len(core$classes),
      function(k) {
        as.data.frame(as.table(core$sigma[, , k])) %>%
          transmute(
            study = study,
            parameter_type = "covariance",
            class = k,
            indicator_1 = indicator_names_expected[Var1],
            indicator_2 = indicator_names_expected[Var2],
            value = Freq
          )
      }
    )
  )

  covariance_inventory[[study]] <- covariance_diagnostics(
    core$sigma,
    study
  )

  # Posterioren aus fixierten Messparametern rekonstruieren
  reconstructed <- safe_try(reconstruct_posterior(core))

  if (is_diag_error(reconstructed)) {
    posterior_inventory[[paste0(study, "_reconstruction")]] <- tibble(
      study = study,
      source_a = "mclust_z",
      source_b = "reconstructed_from_fixed_measurement",
      comparable = FALSE,
      n = core$n,
      classes = core$classes,
      max_abs_difference = NA_real_,
      mean_abs_difference = NA_real_,
      modal_class_changes = NA_integer_,
      classification_agreement = NA_real_,
      error = reconstructed$message
    )
    cat("  ✗ Posterior-Rekonstruktion fehlgeschlagen: ",
        reconstructed$message, "\n", sep = "")
  } else {
    comp_reconstructed <- posterior_comparison(
      core$posterior,
      reconstructed,
      "mclust_z",
      "reconstructed_from_fixed_measurement",
      study
    ) %>%
      mutate(error = "")

    posterior_inventory[[paste0(study, "_reconstruction")]] <-
      comp_reconstructed

    cat(
      "  ✓ Posterior-Rekonstruktion | max. Abweichung: ",
      format(comp_reconstructed$max_abs_difference, scientific = TRUE),
      "\n",
      sep = ""
    )
  }

  # Vergleich mit tidyLPA get_data()
  if (!is_diag_error(tidy_data)) {
    cprob_names <- names(tidy_data)[
      str_detect(names(tidy_data), "^CPROB[0-9]+$")
    ]

    if (length(cprob_names) == core$classes) {
      tidy_post <- as.matrix(tidy_data[, cprob_names, drop = FALSE])

      posterior_inventory[[paste0(study, "_tidy")]] <-
        posterior_comparison(
          core$posterior,
          tidy_post,
          "mclust_z",
          "tidyLPA_get_data_CPROB",
          study
        ) %>%
        mutate(error = "")
    }
  }

  # Vergleich mit Assignment-Datei und IDs
  if (assignment_exists) {
    assignment <- read_csv(path_assignment, show_col_types = FALSE)

    post_names <- paste0(
      "posterior_class_",
      seq_len(core$classes)
    )

    assignment_check <- tibble(
      study = study,
      n_assignment = nrow(assignment),
      n_fit = core$n,
      n_match = nrow(assignment) == core$n,
      respondent_id_available = "respondent_id" %in% names(assignment),
      lpa_class_available = "lpa_class" %in% names(assignment),
      posterior_columns_complete = all(post_names %in% names(assignment)),
      duplicate_respondent_ids = if ("respondent_id" %in% names(assignment)) {
        sum(duplicated(assignment$respondent_id))
      } else {
        NA_integer_
      }
    )

    if (all(post_names %in% names(assignment)) &&
        nrow(assignment) == core$n) {
      assignment_post <- as.matrix(
        assignment[, post_names, drop = FALSE]
      )

      comp_assignment <- posterior_comparison(
        core$posterior,
        assignment_post,
        "mclust_z",
        "rounded_assignment_csv",
        study
      ) %>%
        mutate(error = "")

      posterior_inventory[[paste0(study, "_assignment")]] <-
        comp_assignment

      assignment_check <- assignment_check %>%
        mutate(
          max_abs_posterior_difference =
            comp_assignment$max_abs_difference,
          classification_agreement =
            comp_assignment$classification_agreement
        )
    }

    assignment_inventory[[study]] <- assignment_check

    # Prüfen, ob IDs und Indikatoren im gemeinsamen Datensatz wiedergefunden
    # werden und in derselben Reihenfolge vorliegen.
    df_study_cc <- df_analysis %>%
      filter(.data$election_study_id == study) %>%
      filter(if_all(all_of(spec$indicator_vars), ~ !is.na(.x)))

    if ("respondent_id" %in% names(assignment) &&
        "respondent_id" %in% names(df_study_cc)) {
      ids_same_order <- identical(
        as.character(assignment$respondent_id),
        as.character(df_study_cc$respondent_id)
      )

      ids_same_set <- setequal(
        as.character(assignment$respondent_id),
        as.character(df_study_cc$respondent_id)
      )

      assignment_inventory[[study]] <- assignment_inventory[[study]] %>%
        mutate(
          analysis_complete_n = nrow(df_study_cc),
          ids_same_set_as_analysis_complete = ids_same_set,
          ids_same_order_as_analysis_complete = ids_same_order
        )
    }
  } else {
    assignment_inventory[[study]] <- tibble(
      study = study,
      n_assignment = NA_integer_,
      n_fit = core$n,
      n_match = FALSE,
      respondent_id_available = FALSE,
      lpa_class_available = FALSE,
      posterior_columns_complete = FALSE,
      duplicate_respondent_ids = NA_integer_
    )
  }

  # Complete-Case-Fallzahlen künftiger Strukturmodelle
  df_study <- df_analysis %>%
    filter(.data$election_study_id == study)

  complete_case_inventory[[study]] <- complete_case_report(
    df_study,
    study,
    spec
  )

  # Gewichtsdiagnose
  weight_inventory[[study]] <- purrr::map_dfr(
    weight_vars,
    function(w) {
      if (!w %in% names(df_study)) {
        return(
          tibble(
            study = study,
            weight = w,
            available = FALSE,
            n_valid = NA_integer_,
            minimum = NA_real_,
            maximum = NA_real_,
            mean = NA_real_,
            sd = NA_real_,
            n_distinct = NA_integer_,
            all_positive = NA
          )
        )
      }

      z <- suppressWarnings(as.numeric(df_study[[w]]))

      tibble(
        study = study,
        weight = w,
        available = TRUE,
        n_valid = sum(is.finite(z)),
        minimum = min(z, na.rm = TRUE),
        maximum = max(z, na.rm = TRUE),
        mean = mean(z, na.rm = TRUE),
        sd = sd(z, na.rm = TRUE),
        n_distinct = n_distinct(z[is.finite(z)]),
        all_positive = all(z[is.finite(z)] > 0)
      )
    }
  )

  # Two-Step-Messmodell-Bundle speichern
  bundle <- list(
    study = study,
    class_labels = class_labels[[study]],
    model_number_tidyLPA = spec$model_number,
    model_name_mclust = core$model_name,
    classes = core$classes,
    indicator_vars_analysis = spec$indicator_vars,
    indicator_names_fit = core$indicator_names_fit,
    indicator_short = spec$indicator_short,
    means = core$means,
    covariance = core$sigma,
    mixing_proportions_step1 = core$proportions,
    measurement_data_step1 = core$data,
    posterior_step1 = core$posterior,
    classification_step1 = core$classification,
    respondent_ids_step1 = if (assignment_exists) {
      assignment$respondent_id
    } else {
      NULL
    },
    fit_path = path_fit,
    assignment_path = if (assignment_exists) path_assignment else NA_character_,
    measurement_model_weighted = FALSE,
    note = paste0(
      "Die finale LPA in 03_B wurde ohne Surveygewicht geschätzt. ",
      "Surveygewichte können im späteren Strukturmodell als Fallgewichte ",
      "eingesetzt werden; dies ändert das fixierte Messmodell nicht."
    )
  )

  bundle_path <- file.path(
    DIR_BUNDLES,
    paste0("twostep_measurement_bundle_", study, ".rds")
  )

  saveRDS(bundle, bundle_path)

  bundle_inventory[[study]] <- tibble(
    study = study,
    bundle_path = bundle_path,
    bundle_saved = file.exists(bundle_path),
    required_parameters_complete =
      all(is.finite(core$means)) &&
      all(is.finite(core$sigma)) &&
      all(is.finite(core$proportions)),
    measurement_model_weighted = FALSE
  )

  cat("  ✓ Messmodell-Bundle gespeichert\n")
}

###############################################################################
## 5) ERGEBNISSE ZUSAMMENFÜHREN UND SPEICHERN
###############################################################################

fit_inventory_df <- bind_rows(fit_inventory)
parameter_inventory_df <- bind_rows(parameter_inventory)
covariance_inventory_df <- bind_rows(covariance_inventory)
posterior_inventory_df <- bind_rows(posterior_inventory)
assignment_inventory_df <- bind_rows(assignment_inventory)
complete_case_inventory_df <- bind_rows(complete_case_inventory)
weight_inventory_df <- bind_rows(weight_inventory)
bundle_inventory_df <- bind_rows(bundle_inventory)

write_csv(
  fit_inventory_df,
  file.path(DIR_OUT, "01_fit_object_inventory.csv")
)

write_csv(
  parameter_inventory_df,
  file.path(DIR_OUT, "02_measurement_parameters_long.csv")
)

write_csv(
  covariance_inventory_df,
  file.path(DIR_OUT, "03_covariance_diagnostics.csv")
)

write_csv(
  posterior_inventory_df,
  file.path(DIR_OUT, "04_posterior_reconstruction_checks.csv")
)

write_csv(
  assignment_inventory_df,
  file.path(DIR_OUT, "05_assignment_and_id_checks.csv")
)

write_csv(
  complete_case_inventory_df,
  file.path(DIR_OUT, "06_structural_model_complete_cases.csv")
)

write_csv(
  weight_inventory_df,
  file.path(DIR_OUT, "07_weight_availability.csv")
)

write_csv(
  bundle_inventory_df,
  file.path(DIR_OUT, "08_measurement_bundle_inventory.csv")
)

###############################################################################
## 6) ABSCHLIESSENDE READINESS-BEWERTUNG
###############################################################################

readiness <- fit_inventory_df %>%
  select(
    study,
    fit_exists,
    assignment_exists,
    mclust_found,
    model_name_matches,
    classes_match,
    indicator_order_matches,
    proportions_valid,
    posterior_available
  ) %>%
  left_join(
    covariance_inventory_df %>%
      group_by(study) %>%
      summarise(
        covariance_positive_definite =
          all(positive_definite, na.rm = TRUE),
        .groups = "drop"
      ),
    by = "study"
  ) %>%
  left_join(
    posterior_inventory_df %>%
      filter(
        source_b == "reconstructed_from_fixed_measurement"
      ) %>%
      transmute(
        study,
        posterior_reconstruction_comparable = comparable,
        posterior_reconstruction_max_abs_difference =
          max_abs_difference,
        modal_changes_from_saved_fit = modal_class_changes,
        posterior_saved_within_original_tolerance =
          comparable &
          max_abs_difference < TOL_RECONSTRUCTION
      ),
    by = "study"
  ) %>%
  left_join(
    assignment_inventory_df %>%
      transmute(
        study,
        assignment_n_matches = n_match,
        assignment_ids_same_set =
          dplyr::coalesce(ids_same_set_as_analysis_complete, FALSE),
        assignment_ids_same_order =
          dplyr::coalesce(ids_same_order_as_analysis_complete, FALSE),
        assignment_posterior_pass =
          is.na(max_abs_posterior_difference) |
          max_abs_posterior_difference < TOL_ASSIGNMENT_ROUNDED
      ),
    by = "study"
  ) %>%
  left_join(
    bundle_inventory_df %>%
      select(
        study,
        bundle_saved,
        required_parameters_complete
      ),
    by = "study"
  ) %>%
  mutate(
    twostep_core_ready =
      fit_exists &
      mclust_found &
      model_name_matches &
      classes_match &
      indicator_order_matches &
      proportions_valid &
      covariance_positive_definite &
      posterior_reconstruction_comparable &
      bundle_saved &
      required_parameters_complete,

    ml_three_step_ready =
      twostep_core_ready &
      assignment_exists &
      assignment_n_matches,

    status = case_when(
      twostep_core_ready & ml_three_step_ready ~
        "bereit für Two-Step und korrigiertes ML-Three-Step",
      twostep_core_ready ~
        "bereit für Two-Step; Three-Step-Assignment prüfen",
      TRUE ~
        "noch nicht bereit; Diagnoseoutputs prüfen"
    )
  )

write_csv(
  readiness,
  file.path(DIR_OUT, "09_twostep_readiness_summary.csv")
)

###############################################################################
## 7) KONSOLENAUSGABE
###############################################################################

cat("\n============================================================\n")
cat("ZUSAMMENFASSUNG\n")
cat("============================================================\n\n")

print(
  readiness %>%
    select(
      study,
      model_name_matches,
      classes_match,
      indicator_order_matches,
      covariance_positive_definite,
      posterior_reconstruction_max_abs_difference,
      modal_changes_from_saved_fit,
      posterior_saved_within_original_tolerance,
      assignment_n_matches,
      bundle_saved,
      twostep_core_ready,
      ml_three_step_ready,
      status
    ),
  n = Inf,
  width = Inf
)

cat("\nComplete-Case-Fallzahlen der geplanten Strukturmodelle:\n")
print(
  complete_case_inventory_df %>%
    select(
      study,
      module,
      n_measurement_complete,
      n_structural_complete,
      pct_structural_complete,
      missing_variables
    ),
  n = Inf,
  width = Inf
)

cat("\nWichtiger methodischer Hinweis:\n")
cat(
  paste0(
    "Die finale LPA wurde in 03_B ohne Surveygewichte geschätzt. ",
    "Die Diagnose behandelt das Messmodell daher als ungewichtet und fixiert. ",
    "Im späteren Two-Step-Strukturmodell können demographische oder politische ",
    "Fallgewichte verwendet werden. Die Unsicherheit der Messparameter aus Schritt 1 ",
    "ist in einer einfachen Two-Step-Schätzung noch nicht enthalten und sollte später ",
    "durch einen vollständigen Bootstrap über beide Schritte geprüft werden.\n"
  )
)

cat("\nOutputs gespeichert unter:\n", DIR_OUT, "\n", sep = "")
cat("\nDiagnose abgeschlossen.\n")
# @ende

# lpa-abgleich  Neue LPA-Lösungen mit der Referenz vergleichen ----
# @schritt lpa-abgleich
# Nach 03_B, 04_A und 05_00 aus der Wurzel der Neuschätzungs-Arbeitskopie
# starten. Liest originale und neu geschätzte Lösungen. Kein Modell wird angepasst.
# Die Differenzen sind jeweils Neuschätzung minus Referenz.
studies <- c("AUT_2017", "DEU_2021", "GRC_2019")
reference_dir <- file.path("referenz", "lpa")
fit_dir <- file.path("outputs", "models", "tidylpa_scaled_midpoint")
bundle_dir <- file.path("outputs", "diagnostics", "twostep_readiness_scaled_midpoint",
                        "measurement_bundles")
output_dir <- file.path("outputs", "diagnostics", "lpa_referenzvergleich")

read_solution <- function(study, bundle_directory, fit_directory) {
  bundle_path <- file.path(bundle_directory, paste0("twostep_measurement_bundle_", study, ".rds"))
  fit_path <- file.path(fit_directory, paste0("lpa_final_", study, ".rds"))
  if (!all(file.exists(bundle_path, fit_path))) {
    stop("Für ", study, " fehlen Eingaben: ",
         paste(c(bundle_path, fit_path)[!file.exists(c(bundle_path, fit_path))], collapse = ", "))
  }
  b <- readRDS(bundle_path)
  fit <- readRDS(fit_path)[[1L]]
  m <- fit$model
  ids <- as.character(b$respondent_ids_step1)
  k <- b$classes
  d <- length(b$indicator_vars_analysis)
  n <- length(ids)
  same_values <- function(x, y) {
    isTRUE(all.equal(unname(x), unname(y), tolerance = 1e-12, check.attributes = FALSE))
  }
  # Ein verwechselter Fit (z. B. der alte Fit neben einem neuen Bundle)
  # würde sonst plausible, aber für das neue Bundle falsche Gütemaße liefern.
  stopifnot(identical(b$study, study), n > 0L, !anyNA(ids), all(nzchar(ids)), !anyDuplicated(ids),
            k %in% c(3L, 4L), !anyDuplicated(b$indicator_vars_analysis),
            all(dim(b$means) == c(d, k)), all(dim(b$covariance) == c(d, d, k)),
            all(dim(b$measurement_data_step1) == c(n, d)), all(dim(b$posterior_step1) == c(n, k)),
            length(b$classification_step1) == n, all(b$classification_step1 %in% seq_len(k)),
            !anyNA(b$posterior_step1), all(abs(rowSums(b$posterior_step1) - 1) < 1e-8),
            identical(rownames(b$means), b$indicator_names_fit),
            identical(colnames(b$measurement_data_step1), b$indicator_names_fit),
            nrow(fit$fit) == 1L, fit$fit$n == n, fit$fit$Classes == k, m$modelName == b$model_name_mclust,
            is.finite(fit$fit$LogLik), is.finite(fit$fit$BIC),
            same_values(m$parameters$mean, b$means), same_values(m$parameters$variance$sigma, b$covariance),
            same_values(m$parameters$pro, b$mixing_proportions_step1), same_values(m$data, b$measurement_data_step1),
            same_values(m$z, b$posterior_step1), same_values(m$classification, b$classification_step1))
  b$ids <- ids
  b$loglik <- fit$fit$LogLik
  # tidyLPA-BIC wie in den Auswahltabellen der Arbeit (kleinere Werte günstiger).
  b$bic <- fit$fit$BIC
  b
}

# Dieselbe Zuordnungsregel wie in 03_B1. Bei drei oder vier Profilen lassen sich
# alle 6 bzw. 24 Permutationen exakt vergleichen.
all_permutations <- function(x) {
  if (length(x) == 1L) return(matrix(x, nrow = 1L))
  do.call(rbind, lapply(seq_along(x), function(i) {
    cbind(x[i], all_permutations(x[-i]))
  }))
}

compare_study <- function(study) {
  ref <- read_solution(study, reference_dir, reference_dir)
  new <- read_solution(study, bundle_dir, fit_dir)
  if (ref$classes != new$classes || !setequal(ref$indicator_vars_analysis, new$indicator_vars_analysis)) {
    stop("Profilzahl oder Indikatoren weichen in ", study, " ab. Eine Eins-zu-eins-Zuordnung ist hier ungeeignet.")
  }
  k <- ref$classes
  vars <- ref$indicator_vars_analysis
  v <- match(vars, new$indicator_vars_analysis)
  perm <- all_permutations(seq_len(k))
  loss <- apply(perm, 1L, function(p) sum((ref$means - new$means[v, p, drop = FALSE])^2))
  p <- perm[which.min(loss), ]  # neuer Index für jedes Referenzprofil
  order_loss <- sort(loss)
  map_distance <- sqrt(colSums((new$means[v, p, drop = FALSE] - ref$means)^2))

  common_ids <- intersect(ref$ids, new$ids)
  ir <- match(common_ids, ref$ids)
  inew <- match(common_ids, new$ids)
  nr <- length(ir)
  old_class <- ref$classification_step1[ir]
  new_class <- match(new$classification_step1[inew], p)
  pdiff <- new$posterior_step1[inew, p, drop = FALSE] - ref$posterior_step1[ir, , drop = FALSE]
  data_diff <- new$measurement_data_step1[inew, v, drop = FALSE] - ref$measurement_data_step1[ir, , drop = FALSE]
  same_cases <- nr == length(ref$ids) && nr == length(new$ids)
  max_data_dif <- if (nr) max(abs(data_diff)) else NA_real_
  same_data <- same_cases && max_data_dif == 0
  share <- function(x) 100 * tabulate(x, nbins = k) / length(x)
  modal_ref <- share(ref$classification_step1)
  modal_new <- share(match(new$classification_step1, p))
  mixing_ref <- 100 * ref$mixing_proportions_step1
  mixing_new <- 100 * new$mixing_proportions_step1[p]

  summary <- data.frame(
    studie = study, modell_ref = ref$model_name_mclust, modell_neu = new$model_name_mclust,
    n_ref = length(ref$ids), n_neu = length(new$ids), n_gemeinsam = nr,
    nur_referenz = length(ref$ids) - nr, nur_neuschaetzung = length(new$ids) - nr,
    max_abs_indikator_differenz_gemeinsame_faelle = max_data_dif,
    gleiche_faelle_und_messdaten = same_data,
    loglik_ref = ref$loglik, loglik_neu = new$loglik,
    loglik_differenz = if (same_data) new$loglik - ref$loglik else NA_real_,
    bic_ref = ref$bic, bic_neu = new$bic,
    bic_differenz = if (same_data) new$bic - ref$bic else NA_real_,
    zuordnung_quadratsumme = min(loss), abstand_zur_zweitbesten_quadratsumme = diff(order_loss[1:2]),
    modale_wechsel_gemeinsame_faelle = sum(old_class != new_class),
    modale_uebereinstimmung_pct = if (nr) 100 * mean(old_class == new_class) else NA_real_,
    mittlere_abs_posterior_differenz = if (nr) mean(abs(pdiff)) else NA_real_,
    max_abs_posterior_differenz = if (nr) max(abs(pdiff)) else NA_real_
  )
  profiles <- data.frame(
    studie = study, profil_ref = seq_len(k), profil_neu = p, label_ref = unname(ref$class_labels),
    euklidischer_abstand_profilmittel = map_distance,
    mischungsanteil_ref_pct = mixing_ref, mischungsanteil_neu_pct = mixing_new,
    mischungsanteil_differenz_pp = mixing_new - mixing_ref,
    modaler_anteil_ref_pct = modal_ref, modaler_anteil_neu_pct = modal_new,
    modaler_anteil_differenz_pp = modal_new - modal_ref,
    mittlere_abs_posterior_differenz = if (nr) colMeans(abs(pdiff)) else rep(NA_real_, k),
    max_abs_posterior_differenz = if (nr) apply(abs(pdiff), 2L, max) else rep(NA_real_, k)
  )
  # Varianzen und die eindeutigen Elemente der Kovarianzmatrix je Profil.
  pairs <- which(lower.tri(ref$covariance[, , 1L], diag = TRUE), arr.ind = TRUE)
  rr <- pairs[, 1L]
  cc <- pairs[, 2L]
  parameters <- do.call(rbind, lapply(seq_len(k), function(j) {
    old_vals <- c(ref$means[, j], ref$covariance[, , j][cbind(rr, cc)])
    new_vals <- c(new$means[v, p[j]], new$covariance[, , p[j]][cbind(v[rr], v[cc])])
    data.frame(studie = study, profil_ref = j, profil_neu = p[j],
               typ = c(rep("Mittelwert", length(vars)), ifelse(rr == cc, "Varianz", "Kovarianz")),
               indikator_1 = c(vars, vars[rr]), indikator_2 = c(rep(NA_character_, length(vars)), vars[cc]),
               referenz = unname(old_vals), neuschaetzung = unname(new_vals),
               differenz = unname(new_vals - old_vals))
  }))
  list(gesamt = summary, profile = profiles, messparameter = parameters)
}

comparison <- lapply(studies, compare_study)
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
for (part in names(comparison[[1L]])) {
  tab <- do.call(rbind, lapply(comparison, "[[", part))
  utils::write.csv(tab, file.path(output_dir, paste0(part, ".csv")), row.names = FALSE, na = "")
}
message("LPA-Vergleich geschrieben: ", output_dir,
        ". Fälle und Messwerte vor der Interpretation von Log-Likelihood- und BIC-Differenzen prüfen.")
# @ende

# rq3-04  Deskriptive Verteilungen der Einstellungen ----
# @schritt rq3-04
###############################################################################
## DISS_2026 — 05_A_descriptive_barplots_DE_v7_scaled_midpoint_final.R
## Deskriptive gestapelte Balkendiagramme: Antwortverteilungen je Profil und Einzelitem-Plots
##
## Input:  outputs/models/tidylpa_scaled_midpoint/df_lpa_analysis_scaled_midpoint.rds
## Output: outputs/plots/descriptives/DESCRIPTIVES_BLOCKS_ITEMS_DE_v7_scaled_midpoint_final/{study}/{weight}/
##         outputs/tables/descriptives/DESCRIPTIVES_BLOCKS_ITEMS_DE_v7_scaled_midpoint_final/
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(scales)
  library(here)
})

###############################################################################
## 0) PFADE
###############################################################################

PATH_IN <- here(
  "outputs", "models",
  "tidylpa_scaled_midpoint",
  "df_lpa_analysis_scaled_midpoint.rds"
)

PLOT_ROOT <- here("outputs", "plots",
                  "descriptives",
                  "DESCRIPTIVES_BLOCKS_ITEMS_DE_v7_scaled_midpoint_final")
TAB_ROOT  <- here("outputs", "tables",
                  "descriptives",
                  "DESCRIPTIVES_BLOCKS_ITEMS_DE_v7_scaled_midpoint_final")

###############################################################################
## 1) DATEN LADEN
###############################################################################

if (!file.exists(PATH_IN)) {
  stop("Input nicht gefunden: ",
       PATH_IN, call. = FALSE)
}

df <- readRDS(PATH_IN)
cat("✓ Daten geladen | N =",
    nrow(df), "\n")

# Nativismus-Items für die Profildarstellung übernehmen:
# Die drei _rev-Variablen sind bereits einheitlich gepolt; hohe Werte stehen
# für stärker nativistische Einstellungen. Eine erneute Invertierung würde
# deshalb Antworttexte und inhaltliche Richtung gegeneinander vertauschen.
df <- df %>%
  mutate(
    immig_increase_crime_plot =
      as.integer(immig_increase_crime_rev),
    grandparents_born_plot =
      as.integer(grandparents_born_rev),
    speak_language_plot =
      as.integer(speak_language_rev)
  )
cat("✓ Nativismus-Items in einheitlicher Richtung übernommen\n")

###############################################################################
## 2) KONFIGURATION
###############################################################################

studies <- c("AUT_2017",
             "DEU_2021",
             "GRC_2019")

study_labels <- c(
  AUT_2017 = "Österreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

id_var      <- "election_study_id"
profile_var <- "lpa_class_label"

weight_config <- list(
  AUT_2017 = list(
    list(
      key   = "political_weighted",
      var   = "weight_polity_POLITICAL",
      label = "politisch gewichtet"
    ),
    list(
      key   = "demographic_weighted",
      var   = "weight_polity_DEMOGRAPHIC",
      label = "demographisch gewichtet"
    ),
    list(
      key   = "unweighted",
      var   = NULL,
      label = "ungewichtet"
    )
  ),
  DEU_2021 = list(
    list(
      key   = "demographic_weighted",
      var   = "weight_polity_DEMOGRAPHIC",
      label = "demographisch gewichtet"
    ),
    list(
      key   = "unweighted",
      var   = NULL,
      label = "ungewichtet"
    )
  ),
  GRC_2019 = list(
    list(
      key   = "demographic_weighted",
      var   = "weight_polity_DEMOGRAPHIC",
      label = "demographisch gewichtet"
    ),
    list(
      key   = "unweighted",
      var   = NULL,
      label = "ungewichtet"
    )
  )
)

type_order <- list(
  AUT_2017 = c(
    "anti-exklusionistische Minimalpragmatiker",
    "anti-anti-elitäre Minimalpragmatiker",
    "anti-elitäre und exklusionistische Minimalpragmatiker",
    "exklusionistisch und anti-elitär geneigte Grauzone"
  ),
  DEU_2021 = c(
    "anti-populistische Pragmatiker",
    "exklusionistisch neigende Populisten",
    "pragmatisch geneigte Grauzone"
  ),
  GRC_2019 = c(
    "Pragmatisten",
    "exklusionistisch geneigte und anti-pragmatische Populisten",
    "populistisch geneigte Grauzone"
  )
)

profile_label_display <- function(x) {
  stringr::str_squish(as.character(x))
}

# Achsenlabels für Profile: Lange Profilnamen werden links im Plot umbrochen.
# Das betrifft vor allem Österreich; kurze Labels wie Grauzone, Pragmatiker
# und Anti-Pragmatiker bleiben unverändert.
wrap_profile_axis_label <- function(x, max_words = 3) {
  purrr::map_chr(as.character(x), function(label) {
    label_clean <- stringr::str_squish(label)
    words <- stringr::str_split(label_clean, "\\s+")[[1]]

    if (length(words) <= max_words) {
      return(label_clean)
    }

    idx <- seq(1, length(words), by = max_words)
    lines <- purrr::map_chr(idx, function(i) {
      paste(words[i:min(i + max_words - 1, length(words))], collapse = " ")
    })

    paste(lines, collapse = "\n")
  })
}
###############################################################################
## 3) ITEM-BLÖCKE
###############################################################################

block1_items <- c(
  pol_interest_rev      =
    "Politisches Interesse",
  pol_media_follow_rev  =
    "Politische Mediennutzung",
  internal_efficacy_rev =
    "Interne politische Wirksamkeit"
)

block2_items <- c(
  satisfaction_democracy_rev  =
    "Zufriedenheit mit der Demokratie",
  strong_leader_rules_rev     =
    "Starker Führer auch bei Regelbruch",
  gov_performance_overall_rev =
    "Bewertung der Regierungsleistung"
)

block3_items <- c(
  gov_decrease_income_diff_rev =
    "Staatliche Verringerung von Einkommensunterschieden",
  immig_good_econ_rev          =
    "Einwanderung als gut für die Wirtschaft",
  economy_state_rev            =
    "Einschätzung der wirtschaftlichen Lage"
)

# Nativism: _plot Variablen verwenden
# (umkodiert: hoher Wert = weniger nativistisch)
block4_items <- c(
  immig_increase_crime_plot =
    "Einwanderung erhöht Kriminalität",
  grandparents_born_plot    =
    "Großeltern im Land geboren",
  speak_language_plot       =
    "Landessprache sprechen, um wirklich dazuzugehören"
)

###############################################################################
## 4) ANTWORT-LABELS
###############################################################################

resp4_interest <- c(
  "Überhaupt nicht interessiert",
  "Wenig interessiert",
  "Etwas interessiert",
  "Sehr interessiert"
)
resp4_media <- c(
  "Überhaupt nicht",
  "Nicht sehr aufmerksam",
  "Ziemlich aufmerksam",
  "Sehr aufmerksam"
)
resp5_agree <- c(
  "Stimme überhaupt nicht zu",
  "Stimme eher nicht zu",
  "Weder noch",
  "Stimme eher zu",
  "Stimme voll und ganz zu"
)
# satisfaction: 0,1,3,4
# (Wert 2 existiert nicht)
resp4_dem <- c(
  "Überhaupt nicht zufrieden",
  "Wenig zufrieden",
  "Ziemlich zufrieden",
  "Sehr zufrieden"
)
resp4_perf <- c(
  "Sehr schlechte Arbeit",
  "Schlechte Arbeit",
  "Gute Arbeit",
  "Sehr gute Arbeit"
)
resp4_importance <- c(
  "Überhaupt nicht wichtig",
  "Eher nicht wichtig",
  "Eher wichtig",
  "Sehr wichtig"
)
resp5_econ <- c(
  "Viel schlechter geworden",
  "Etwas schlechter geworden",
  "Etwa gleich geblieben",
  "Etwas besser geworden",
  "Viel besser geworden"
)

###############################################################################
## 4b) PALETTEN
###############################################################################

# Semantische Farbfolge von negativer/ablehnender zu positiver/zustimmender
# Antwort. Die Farben werden anhand der Textlabels zugeordnet.
pal5_semantic <- c(
  "#a40e4c",
  "#f3b6c6",
  "#d9d9d9",
  "#7ccba2",
  "#0b6e4f"
)

pal4_semantic <- pal5_semantic[c(1, 2, 4, 5)]

pal_map <- c(
  setNames(pal5_semantic, resp5_agree),
  setNames(pal5_semantic, resp5_econ),
  setNames(pal4_semantic, resp4_interest),
  setNames(pal4_semantic, resp4_media),
  setNames(pal4_semantic, resp4_dem),
  setNames(pal4_semantic, resp4_perf),
  setNames(pal4_semantic, resp4_importance)
)

###############################################################################
## 4c) SEMANTISCHE ANTWORTREIHENFOLGE JE ITEM
###############################################################################

# Reihenfolge, in der die Kategorien im Plot von links nach rechts erscheinen.
response_display_order <- list(
  pol_interest_rev             = resp4_interest,
  pol_media_follow_rev         = resp4_media,
  internal_efficacy_rev        = resp5_agree,
  satisfaction_democracy_rev   = resp4_dem,
  strong_leader_rules_rev      = resp5_agree,
  gov_performance_overall_rev  = resp4_perf,
  gov_decrease_income_diff_rev = resp5_agree,
  immig_good_econ_rev          = resp5_agree,
  economy_state_rev            = resp5_econ,
  immig_increase_crime_plot    = resp5_agree,
  grandparents_born_plot       = resp4_importance,
  speak_language_plot          = resp4_importance
)

# Die Faktorstufen bleiben in der semantischen Reihenfolge.
# Die Umkehrung der ggplot-Stapelrichtung erfolgt später ausdrücklich
# über position_fill(reverse = TRUE). Dadurch wird eine doppelte
# Umkehrung von Antwortlabels und Balkenposition verhindert.
response_stack_levels <- response_display_order

###############################################################################
## 4d) FACET-LABEL DER ANTWORTSKALA
###############################################################################

wrap_response_scale <- function(labels) {
  split_at <- ceiling(length(labels) / 2)
  paste(
    paste(labels[seq_len(split_at)], collapse = " | "),
    paste(labels[seq.int(split_at + 1L, length(labels))], collapse = " | "),
    sep = "\n"
  )
}

resp_line <- purrr::map(
  response_display_order,
  wrap_response_scale
)

###############################################################################
## 4e) RESPONSE MAP
###############################################################################

# Die rekodierten _rev-Variablen sind bereits so gepolt, dass niedrige Werte
# die jeweils negative beziehungsweise ablehnende und hohe Werte die positive
# beziehungsweise zustimmende Antwortkategorie abbilden.
#
# Deshalb werden die Antworttexte in ihrer natürlichen Reihenfolge an die
# numerischen Werte gebunden. Die sichtbare Reihenfolge im horizontalen
# gestapelten Balken wird später genau einmal über
# position_fill(reverse = TRUE) gesteuert.

response_map <- bind_rows(
  tibble(
    item     = "pol_interest_rev",
    value    = 1:4,
    response = resp4_interest
  ),
  tibble(
    item     = "pol_media_follow_rev",
    value    = 1:4,
    response = resp4_media
  ),
  tibble(
    item     = "internal_efficacy_rev",
    value    = 1:5,
    response = resp5_agree
  ),
  tibble(
    item     = "satisfaction_democracy_rev",
    value    = c(0L, 1L, 3L, 4L),
    response = resp4_dem
  ),
  tibble(
    item     = "strong_leader_rules_rev",
    value    = 1:5,
    response = resp5_agree
  ),
  tibble(
    item     = "gov_performance_overall_rev",
    value    = 1:4,
    response = resp4_perf
  ),
  tibble(
    item     = "gov_decrease_income_diff_rev",
    value    = 1:5,
    response = resp5_agree
  ),
  tibble(
    item     = "immig_good_econ_rev",
    value    = 1:5,
    response = resp5_agree
  ),
  tibble(
    item     = "economy_state_rev",
    value    = 1:5,
    response = resp5_econ
  ),
  # Die drei Nativismus-Plotvariablen sind so gepolt, dass hohe Werte
  # stärkere Zustimmung beziehungsweise höhere Wichtigkeit ausdrücken.
  tibble(
    item     = "immig_increase_crime_plot",
    value    = 1:5,
    response = resp5_agree
  ),
  tibble(
    item     = "grandparents_born_plot",
    value    = 1:4,
    response = resp4_importance
  ),
  tibble(
    item     = "speak_language_plot",
    value    = 1:4,
    response = resp4_importance
  )
) %>%
  mutate(value = as.integer(value))

###############################################################################
## 4f) AUTOMATISCHE RICHTUNGSPRÜFUNG
###############################################################################

expected_item_values <- list(
  pol_interest_rev             = 1:4,
  pol_media_follow_rev         = 1:4,
  internal_efficacy_rev        = 1:5,
  satisfaction_democracy_rev   = c(0L, 1L, 3L, 4L),
  strong_leader_rules_rev      = 1:5,
  gov_performance_overall_rev  = 1:4,
  gov_decrease_income_diff_rev = 1:5,
  immig_good_econ_rev          = 1:5,
  economy_state_rev            = 1:5,
  immig_increase_crime_plot    = 1:5,
  grandparents_born_plot       = 1:4,
  speak_language_plot          = 1:4
)

response_map_check <- purrr::imap_dfr(
  expected_item_values,
  function(valid_values, item_name) {
    mapped <- response_map %>%
      filter(item == item_name)

    tibble(
      item = item_name,
      expected_values = length(valid_values),
      mapped_values = n_distinct(mapped$value),
      mapping_complete = setequal(mapped$value, valid_values),
      labels_unique = n_distinct(mapped$response) == length(valid_values)
    )
  }
)

if (any(
  !response_map_check$mapping_complete |
    !response_map_check$labels_unique
)) {
  print(response_map_check, n = Inf)
  stop(
    "Die Antwortzuordnung ist für mindestens ein Item unvollständig.",
    call. = FALSE
  )
}

cat("✓ Antwortkategorien und Itemrichtungen geprüft\n")

###############################################################################
## 5) ORDNER
###############################################################################

for (study in studies) {
  w_keys <- sapply(
    weight_config[[study]], `[[`, "key"
  )
  for (wk in w_keys) {
    dir.create(
      file.path(PLOT_ROOT, study, wk),
      recursive    = TRUE,
      showWarnings = FALSE
    )
    dir.create(
      file.path(PLOT_ROOT, study, wk, "single_items"),
      recursive    = TRUE,
      showWarnings = FALSE
    )
  }
  dir.create(
    file.path(TAB_ROOT, study),
    recursive    = TRUE,
    showWarnings = FALSE
  )
}

cat("✓ Ordnerstruktur erstellt\n")

###############################################################################
## 6) HILFSFUNKTIONEN
###############################################################################

as_int <- function(x) {
  suppressWarnings(as.integer(x))
}

prep_block_long <- function(df,
                            items_named,
                            block_id) {

  item_names <- intersect(
    names(items_named),
    names(df)
  )

  if (length(item_names) == 0) {
    warning(sprintf(
      "Keine Items gefunden: %s",
      block_id
    ))
    return(tibble())
  }

  cat(sprintf(
    "  Block '%s': %d/%d Items\n",
    str_trunc(block_id, 35),
    length(item_names),
    length(items_named)
  ))

  df %>%
    select(
      election_study_id = all_of(id_var),
      lpa_class_label   = all_of(profile_var),
      weight_polity_POLITICAL = any_of(
        "weight_polity_POLITICAL"
      ),
      weight_polity_DEMOGRAPHIC = any_of(
        "weight_polity_DEMOGRAPHIC"
      ),
      all_of(item_names)
    ) %>%
    filter(!is.na(lpa_class_label)) %>%
    mutate(
      across(
        all_of(item_names),
        ~ as_int(.x)
      )
    ) %>%
    pivot_longer(
      cols      = all_of(item_names),
      names_to  = "item",
      values_to = "value"
    ) %>%
    filter(!is.na(value)) %>%
    mutate(
      value         = as.integer(value),
      block         = block_id,
      item_question = recode(
        item, !!!items_named
      ),
      item_facet = paste0(
        item_question,
        "\n",
        map_chr(item, ~ resp_line[[.x]])
      )
    ) %>%
    left_join(
      response_map,
      by = c("item", "value")
    ) %>%
    filter(!is.na(response))
}

compute_pct <- function(df_long,
                        weight_var = NULL) {

  if (nrow(df_long) == 0) return(tibble())

  grp_vars <- c(
    "election_study_id",
    "lpa_class_label",
    "block", "item",
    "item_question",
    "item_facet",
    "response"
  )

  if (!is.null(weight_var) &&
      weight_var %in% names(df_long)) {
    counts <- df_long %>%
      filter(
        is.finite(.data[[weight_var]]),
        .data[[weight_var]] > 0
      ) %>%
      group_by(across(all_of(grp_vars))) %>%
      summarise(
        n = sum(
          .data[[weight_var]],
          na.rm = TRUE
        ),
        .groups = "drop"
      )
  } else {
    counts <- df_long %>%
      group_by(across(all_of(grp_vars))) %>%
      summarise(
        n = n(),
        .groups = "drop"
      )
  }

  counts %>%
    group_by(
      election_study_id,
      lpa_class_label,
      block, item
    ) %>%
    mutate(
      n_total = sum(n, na.rm = TRUE),
      pct     = 100 * n / n_total,
      share   = n / n_total
    ) %>%
    ungroup()
}

###############################################################################
## 7) PLOT FUNKTION
###############################################################################

plot_block_study <- function(pct_tbl,
                             study_id,
                             block_id,
                             weight_label,
                             label_threshold = 15) {

  d0 <- pct_tbl %>%
    filter(
      election_study_id == study_id,
      block             == block_id
    )

  if (nrow(d0) == 0) return(NULL)

  type_ord <- type_order[[study_id]]
  type_ord <- type_ord[
    type_ord %in% unique(d0$lpa_class_label)
  ]

  n_per_type <- df %>%
    filter(
      election_study_id == study_id,
      !is.na(lpa_class_label)
    ) %>%
    count(lpa_class_label) %>%
    deframe()

  type_lab_map <- setNames(
    paste0(
      wrap_profile_axis_label(profile_label_display(type_ord)),
      "\n(n=",
      format(
        n_per_type[type_ord],
        big.mark = ".",
        decimal.mark = ","
      ),
      ")"
    ),
    type_ord
  )

  d <- d0 %>%
    mutate(
      lpa_class_label = factor(
        lpa_class_label,
        levels = type_ord
      ),
      type_lab = type_lab_map[
        as.character(lpa_class_label)
      ],
      type_lab = factor(
        type_lab,
        levels = type_lab_map[type_ord]
      ),
      label_txt = ifelse(
        pct >= label_threshold,
        paste0(round(pct), "%"),
        NA_character_
      )
    ) %>%
    group_by(item) %>%
    mutate(
      response = factor(
        response,
        levels = response_stack_levels[[first(item)]]
      )
    ) %>%
    ungroup()

  ggplot(
    d,
    aes(
      x    = share,
      y    = type_lab,
      fill = response
    )
  ) +
    geom_col(
      position  = position_fill(reverse = TRUE),
      width     = 0.78,
      colour    = "white",
      linewidth = 0.2
    ) +
    geom_text(
      aes(label = label_txt),
      position = position_fill(
        vjust = 0.5,
        reverse = TRUE
      ),
      # Die Blockplots werden im Anhang auf eine A4-Seite skaliert. Eine
      # groessere plotinterne Schrift erhoeht deshalb die Lesbarkeit, ohne
      # die Abmessungen der gespeicherten PNG-Datei zu veraendern.
      size  = 6.0,
      na.rm = TRUE
    ) +
    facet_wrap(
      ~ item_facet,
      ncol = 1
    ) +
    scale_x_continuous(
      limits = c(0, 1),
      labels = percent_format(
        accuracy = 1
      )
    ) +
    scale_fill_manual(
      values = pal_map,
      drop   = FALSE
    ) +
    guides(fill = "none") +
    labs(
      title = paste0(
        "Deskriptive Profilverteilungen — ",
        study_labels[[study_id]], "\n",
        block_id,
        " (", weight_label, ")"
      ),
      subtitle = "Antwortverteilungen innerhalb der Profile (100% gestapelt).",
      x = NULL,
      y = NULL
    ) +
    theme_minimal(base_size = 18) +
    theme(
      strip.text = element_text(
        face       = "bold",
        size       = 16.5,
        lineheight = 1.05
      ),
      plot.title = element_text(
        face       = "bold",
        size       = 21,
        lineheight = 1.05
      ),
      plot.subtitle = element_text(
        size  = 17,
        color = "grey40"
      ),
      panel.border = element_rect(
        colour    = "black",
        fill      = NA,
        linewidth = 0.4
      ),
      axis.text.y = element_text(
        size = 17
      ),
      axis.text.x = element_text(
        size = 17
      )
    )
}



plot_single_item_study <- function(pct_tbl,
                                   study_id,
                                   block_id,
                                   item_id,
                                   weight_label,
                                   label_threshold = 15) {

  d0 <- pct_tbl %>%
    filter(
      election_study_id == study_id,
      block             == block_id,
      item              == item_id
    )

  if (nrow(d0) == 0) return(NULL)

  type_ord <- type_order[[study_id]]
  type_ord <- type_ord[
    type_ord %in% unique(d0$lpa_class_label)
  ]

  n_per_type <- df %>%
    filter(
      election_study_id == study_id,
      !is.na(lpa_class_label)
    ) %>%
    count(lpa_class_label) %>%
    deframe()

  type_lab_map <- setNames(
    paste0(
      wrap_profile_axis_label(profile_label_display(type_ord)),
      "\n(n=",
      format(
        n_per_type[type_ord],
        big.mark = ".",
        decimal.mark = ","
      ),
      ")"
    ),
    type_ord
  )

  item_question_now <- unique(d0$item_question)[1]
  response_line_now <- resp_line[[item_id]]

  d <- d0 %>%
    mutate(
      lpa_class_label = factor(
        lpa_class_label,
        levels = type_ord
      ),
      type_lab = type_lab_map[
        as.character(lpa_class_label)
      ],
      type_lab = factor(
        type_lab,
        levels = type_lab_map[type_ord]
      ),
      response = factor(
        response,
        levels = response_stack_levels[[item_id]]
      ),
      label_txt = ifelse(
        pct >= label_threshold,
        paste0(round(pct), "%"),
        NA_character_
      )
    )

  ggplot(
    d,
    aes(
      x    = share,
      y    = type_lab,
      fill = response
    )
  ) +
    geom_col(
      position  = position_fill(reverse = TRUE),
      width     = 0.78,
      colour    = "white",
      linewidth = 0.2
    ) +
    geom_text(
      aes(label = label_txt),
      position = position_fill(
        vjust = 0.5,
        reverse = TRUE
      ),
      size  = 6.0,
      na.rm = TRUE
    ) +
    scale_x_continuous(
      limits = c(0, 1),
      labels = percent_format(
        accuracy = 1
      )
    ) +
    scale_fill_manual(
      values = pal_map,
      drop   = FALSE
    ) +
    guides(fill = "none") +
    labs(
      title = paste0(
        "Deskriptive Profilverteilungen — ",
        study_labels[[study_id]], "\n",
        item_question_now,
        " (", weight_label, ")"
      ),
      subtitle = paste0(
        "Antwortverteilungen innerhalb der Profile (100% gestapelt).\n",
        "Antwortskala: ", response_line_now
      ),
      x = NULL,
      y = NULL
    ) +
    theme_minimal(base_size = 18) +
    theme(
      plot.title = element_text(
        face       = "bold",
        size       = 21,
        lineheight = 1.05
      ),
      plot.subtitle = element_text(
        size       = 16,
        color      = "grey40",
        lineheight = 1.05
      ),
      panel.border = element_rect(
        colour    = "black",
        fill      = NA,
        linewidth = 0.4
      ),
      axis.text.y = element_text(
        size = 17
      ),
      axis.text.x = element_text(
        size = 17
      )
    )
}

###############################################################################
## 8) LONG DATA BAUEN
###############################################################################

cat("\nBaue Long-Format Daten...\n")

df_b1 <- prep_block_long(
  df, block1_items,
  "Block 1: Politische Involviertheit und Aufmerksamkeit"
)
df_b2 <- prep_block_long(
  df, block2_items,
  "Block 2: Systembezogene Einstellungen"
)
df_b3 <- prep_block_long(
  df, block3_items,
  "Block 3: Policy-Einstellungen"
)
df_b4 <- prep_block_long(
  df, block4_items,
  "Block 4: Nativismus"
)

df_long_all <- bind_rows(
  df_b1, df_b2, df_b3, df_b4
)

cat(sprintf(
  "✓ Long-Format | N Rows = %d\n",
  nrow(df_long_all)
))

if (nrow(df_long_all) == 0) {
  stop(
    "df_long_all ist leer! ",
    "Keine Items gefunden.",
    call. = FALSE
  )
}

blocks <- unique(df_long_all$block)

###############################################################################
## 9) PLOTS + TABELLEN JE LAND
###############################################################################

cat("\n============================================================\n")
cat("Erstelle Plots\n")
cat("============================================================\n\n")

for (study in studies) {

  cat(sprintf("--- %s ---\n", study))

  # Die Gesamtgröße dient nur der Kontrolle von n je Frage. So ist für eine
  # einzelne Grafikprobe kein erneuter Vergleich aller LPA-Kandidaten nötig.
  profile_n <- df %>%
    filter(election_study_id == study, !is.na(lpa_class_label)) %>%
    count(class_label = lpa_class_label, name = "n")
  write_csv(profile_n, file.path(TAB_ROOT, study, paste0("DESCRIPTIVES_", study, "_profil_n.csv")))

  for (wcfg in weight_config[[study]]) {

    w_key   <- wcfg$key
    w_var   <- wcfg$var
    w_label <- wcfg$label

    cat(sprintf("  [%s]\n", w_key))

    pct_tbl <- compute_pct(
      df_long_all %>%
        filter(
          election_study_id == study
        ),
      weight_var = w_var
    )

    if (nrow(pct_tbl) == 0) {
      cat("    ⚠ Keine Daten\n")
      next
    }

    path_csv <- file.path(
      TAB_ROOT, study,
      sprintf(
        "DESCRIPTIVES_%s_%s_pct.csv",
        study, w_key
      )
    )
    write_csv(pct_tbl, path_csv)
    # Für die Swissplots genügen die Anteils- und Fallzahlentabellen.
    if ("nur-tabellen" %in% commandArgs(trailingOnly = TRUE)) next
    cat(sprintf(
      "    ✓ CSV: %s\n",
      basename(path_csv)
    ))

    for (blk in blocks) {

      cat(sprintf(
        "    %s\n",
        str_trunc(blk, 45)
      ))

      p <- plot_block_study(
        pct_tbl      = pct_tbl,
        study_id     = study,
        block_id     = blk,
        weight_label = w_label
      )

      if (is.null(p)) {
        cat("      ⚠ Kein Plot\n")
        next
      }

      n_types <- length(type_order[[study]])
      n_items <- length(
        switch(
          blk,
          "Block 1: Politische Involviertheit und Aufmerksamkeit" = block1_items,
          "Block 2: Systembezogene Einstellungen"                  = block2_items,
          "Block 3: Policy-Einstellungen"                  = block3_items,
          "Block 4: Nativismus"                          = block4_items
        )
      )
      height <- n_types * 2.0 +
        n_items * 4.0 + 3.5

      blk_safe <- str_replace_all(
        blk, "[^A-Za-z0-9]+", "_"
      )

      path_png <- file.path(
        PLOT_ROOT, study, w_key,
        sprintf(
          "DESCR_%s_%s_%s.png",
          blk_safe, study, w_key
        )
      )

      ggsave(
        path_png,
        plot   = p,
        width  = 16,
        height = height,
        dpi    = 300,
        bg     = "white"
      )

      cat(sprintf(
        "      ✓ %s\n",
        basename(path_png)
      ))

      # Einzelplots für jedes Item im Block
      item_ids <- pct_tbl %>%
        dplyr::filter(
          election_study_id == study,
          block == blk
        ) %>%
        dplyr::distinct(item) %>%
        dplyr::pull(item)

      for (item_id in item_ids) {

        p_item <- plot_single_item_study(
          pct_tbl      = pct_tbl,
          study_id     = study,
          block_id     = blk,
          item_id      = item_id,
          weight_label = w_label
        )

        if (is.null(p_item)) {
          cat(sprintf(
            "      ⚠ Kein Einzelplot: %s\n",
            item_id
          ))
          next
        }

        item_safe <- str_replace_all(
          item_id, "[^A-Za-z0-9]+", "_"
        )

        path_item_png <- file.path(
          PLOT_ROOT, study, w_key, "single_items",
          sprintf(
            "DESCR_ITEM_%s_%s_%s.png",
            item_safe, study, w_key
          )
        )

        n_types_item <- length(type_order[[study]])
        height_item <- n_types_item * 1.55 + 3.8

        ggsave(
          path_item_png,
          plot   = p_item,
          width  = 16,
          height = height_item,
          dpi    = 300,
          bg     = "white"
        )

        cat(sprintf(
          "      ✓ Einzelitem: %s\n",
          basename(path_item_png)
        ))
      }
    }
  }
  cat("\n")
}

###############################################################################
## 10) FERTIG
###############################################################################

cat("============================================================\n")
cat("Fertig.\n\n")
cat(sprintf("Plots:    %s\n", PLOT_ROOT))
cat(sprintf("Tabellen: %s\n", TAB_ROOT))
cat("\nOrdnerstruktur:\n")
for (study in studies) {
  cat(sprintf("  %s/\n", study))
  for (wcfg in weight_config[[study]]) {
    cat(sprintf("    %s/\n", wcfg$key))
  }
}
cat("============================================================\n")
# @ende

# rq3-05  Deskriptive Parteiaffinitäten und Wahlentscheidungen ----
# @schritt rq3-05
source(if (file.exists("analysis/_activate_manuscript_exports.R")) "analysis/_activate_manuscript_exports.R" else "_activate_manuscript_exports.R")

###############################################################################
## DISS_2026 — 06_00_DESCRIPTIVE_PARTY_PROFILES_ALL_CASES_v1.R
##
## Deskriptive Analyse der Parteibewertungen und parteipolitischen Merkmale
## nach Demokratieprofilen
##
## Zwei Arten der Profilzuordnung:
##
##   1. Harte Klassenzuordnung
##      Jede Person wird dem Profil mit der höchsten posterioren
##      Wahrscheinlichkeit zugeordnet.
##
##   2. Posterior gewichtete Zuordnung
##      Jede Person trägt entsprechend ihrer posterioren Wahrscheinlichkeiten
##      anteilig zu allen Profilen bei.
##
## Das Skript:
##   - erzeugt keine Ausgangsvariablen neu;
##   - verwendet den in Skript 04 vorbereiteten Analysedatensatz;
##   - verwendet die posterioren Wahrscheinlichkeiten und modalen Klassen aus
##     den vorhandenen Two-Step-Messmodell-Bundles;
##   - berechnet deskriptive Parteibewertungen;
##   - erzeugt vergleichbare Plots im Layout des Two-Step-Modells;
##   - speichert tabellenfertige CSV-Dateien;
##   - berechnet deskriptive Verteilungen zu Wahlbeteiligung, Wechselwahl und
##     Parteinähe;
##   - erzeugt Alluvial-Plots zu Wahlbeteiligung und Parteiwechsel.
###############################################################################

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(tibble)
  library(stringr)
  library(ggplot2)
  library(scales)
  library(here)
})

options(dplyr.summarise.inform = FALSE)

###############################################################################
## 0) EINSTELLUNGEN
###############################################################################

VERSION <- "06_00_DESCRIPTIVE_PARTY_PROFILES_ALL_CASES_v16"

STUDIES <- c(
  "AUT_2017",
  "DEU_2021",
  "GRC_2019"
)

WEIGHT_MODES <- list(
  AUT_2017 = c(
    "unweighted",
    "demographic_weighted",
    "political_weighted"
  ),
  DEU_2021 = c(
    "unweighted",
    "demographic_weighted"
  ),
  GRC_2019 = c(
    "unweighted",
    "demographic_weighted"
  )
)

TEST_MODE <- FALSE
TEST_STUDY <- "AUT_2017"
TEST_WEIGHT_MODE <- "demographic_weighted"

TOP_K_PARTIES <- 10L
MIN_PARTY_RATINGS <- 50L
MIN_PARTY_RESPONDENTS <- 40L

CONFIDENCE_LEVEL <- 0.95
Z_CRITICAL <- qnorm(
  1 - (1 - CONFIDENCE_LEVEL) / 2
)

CREATE_ALLUVIAL_PLOTS <- TRUE
EXCLUDE_MISSING_FROM_PERCENTAGES <- TRUE

###############################################################################
## 1) PFADE
###############################################################################

PATH_DF <- here(
  "outputs", "models",
  "tidylpa_scaled_midpoint",
  "df_lpa_analysis_scaled_midpoint.rds"
)

DIR_BUNDLES <- here(
  "outputs", "diagnostics",
  "twostep_readiness_scaled_midpoint",
  "measurement_bundles"
)

DIR_OUT <- here(
  "outputs", "descriptives",
  VERSION
)

DIR_GLOBAL <- file.path(
  DIR_OUT,
  "global_outputs"
)

dir.create(
  DIR_GLOBAL,
  recursive = TRUE,
  showWarnings = FALSE
)

###############################################################################
## 2) LABELS
###############################################################################

country_labels <- c(
  AUT_2017 = "Österreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

weight_map <- c(
  unweighted = NA_character_,
  demographic_weighted = "weight_polity_DEMOGRAPHIC",
  political_weighted = "weight_polity_POLITICAL"
)

weight_labels <- c(
  unweighted = "ungewichtet",
  demographic_weighted = "demographisch gewichtet",
  political_weighted = "politisch gewichtet"
)

assignment_labels <- c(
  hard = "Harte Klassenzuordnung",
  posterior = "Posterior gewichtete Zuordnung"
)

class_labels <- list(
  AUT_2017 = c(
    "1" = "exklusionistisch und anti-elitär geneigte Grauzone",
    "2" = "anti-anti-elitäre Minimalpragmatiker",
    "3" = "anti-exklusionistische Minimalpragmatiker",
    "4" = "anti-elitäre und exklusionistische Minimalpragmatiker"
  ),
  DEU_2021 = c(
    "1" = "anti-populistische Pragmatiker",
    "2" = "exklusionistisch neigende Populisten",
    "3" = "pragmatisch geneigte Grauzone"
  ),
  GRC_2019 = c(
    "1" = "Pragmatisten",
    "2" = "populistisch geneigte Grauzone",
    "3" = "exklusionistisch geneigte und anti-pragmatische Populisten"
  )
)

profile_colors <- c(
  "exklusionistisch und anti-elitär geneigte Grauzone" = "#999999",
  "anti-anti-elitäre Minimalpragmatiker" = "#56B4E9",
  "anti-exklusionistische Minimalpragmatiker" = "#0072B2",
  "anti-elitäre und exklusionistische Minimalpragmatiker" = "#E69F00",
  "anti-populistische Pragmatiker" = "#009E73",
  "exklusionistisch neigende Populisten" = "#D55E00",
  "pragmatisch geneigte Grauzone" = "#999999",
  "Pragmatisten" = "#009E73",
  "populistisch geneigte Grauzone" = "#999999",
  "exklusionistisch geneigte und anti-pragmatische Populisten" = "#E69F00"
)

###############################################################################
## 3) DESKRIPTIVE VARIABLEN
###############################################################################

DESCRIPTIVE_VARIABLES <- tibble::tribble(
  ~variable,               ~label_variable,              ~variable_label,
  "turnout_main",          "turnout_main_label",         "Wahlbeteiligung",
  "turnout_switcher",      "turnout_switcher_label",     "Wahlbeteiligungsmuster zwischen zwei Wahlen",
  "vote_same_party",       "vote_same_party_label",      "Parteikontinuität beziehungsweise Parteiwechsel",
  "close_to_any_party",    NA_character_,                "Nähe zu mindestens einer Partei",
  "close_party_strength",  NA_character_,                "Stärke der Parteinähe"
)

# Parteikategorien, für die zusätzlich die Zusammensetzung nach
# Demokratieprofil als CSV ausgegeben wird.
#
# source_variable enthält die vom Nutzer benannten Ausgangsvariablen.
# display_variable entspricht der harmonisierten Parteienvariable aus
# 06_twostep_nominal_party_analysis_all_cases und wird bevorzugt für die
# lesbare Parteibezeichnung verwendet.
PARTY_PROFILE_VARIABLES <- tibble::tribble(
  ~source_variable,          ~display_variable,                         ~variable_label,
  "best_party_id",           "best_party_short_20262301",               "Am besten repräsentierende Partei",
  "close_party_party_id",    "close_party_short_20262301",              "Nahe stehende Partei",
  "vote_lh_current_list",    "vote_lh_current_short_20262301",          "Aktuelle Wahlentscheidung",
  "vote_prev_lh_list",       "vote_prev_lh_short_20262301",             "Vorherige Wahlentscheidung"
)

manual_category_labels <- list(
  close_to_any_party = c(
    "0" = "Keiner Partei nahe",
    "1" = "Mindestens einer Partei nahe"
  ),
  close_party_strength = c(
    "1" = "Nicht sehr nahe",
    "2" = "Ziemlich nahe",
    "3" = "Sehr nahe"
  )
)

category_translations <- c(
  "7" = "Antwort verweigert",
  "8" = "Weiß nicht",
  "9" = "Fehlende Angabe",
  "MISSING" = "Fehlende Angabe",
  "Voted" = "Gewählt",
  "Abstained" = "Nicht gewählt",
  "VOTED" = "Gewählt",
  "ABSTAINED" = "Nicht gewählt",
  "Did Vote" = "Gewählt",
  "Did Not Vote" = "Nicht gewählt",
  "DID VOTE" = "Gewählt",
  "DID NOT VOTE" = "Nicht gewählt",
  "Abstained Both Elections" =
    "Bei beiden Wahlen nicht gewählt",
  "Abstained Current / Voted Previous" =
    "Aktuell nicht gewählt, zuvor gewählt",
  "Voted Current / Abstained Previous" =
    "Aktuell gewählt, zuvor nicht gewählt",
  "Voted Current Only" =
    "Nur aktuell gewählt",
  "Voted Previous Only" =
    "Nur zuvor gewählt",
  "Abstained Current Only" =
    "Nur aktuell nicht gewählt",
  "Abstained Previous Only" =
    "Nur zuvor nicht gewählt",
  "Voted Both Elections" =
    "Bei beiden Wahlen gewählt",
  "Abstained Current / Ineligible Previous" =
    "Aktuell nicht gewählt, zuvor nicht wahlberechtigt",
  "Voted Current / Ineligible Previous" =
    "Aktuell gewählt, zuvor nicht wahlberechtigt",
  "Same Party (No Switch)" =
    "Gleiche Partei gewählt",
  "Switched Party" =
    "Partei gewechselt",
  "SAME PARTY (NO SWITCH)" =
    "Gleiche Partei gewählt",
  "SWITCHED PARTY" =
    "Partei gewechselt"
)

###############################################################################
## 4) PARTEILEXIKON
###############################################################################

normalize_party_name <- function(x) {
  x %>%
    as.character() %>%
    stringr::str_replace_all(
      "[\u2013\u2014\u2212]",
      "-"
    ) %>%
    stringr::str_replace_all(
      "\\s*-\\s*",
      " - "
    ) %>%
    stringr::str_replace_all(
      "\\s*/\\s*",
      " / "
    ) %>%
    stringr::str_replace_all(
      "\\s+",
      " "
    ) %>%
    stringr::str_trim()
}

party_lexicon <- tibble::tribble(
  ~election_study_id, ~party_name_key, ~party_short,

  "AUT_2017", "Die Grünen - Die Grüne Alternative", "GRUENE",
  "AUT_2017", "Freie Liste Österreich / FPS Liste Dr. Karl Schnell (FLOE)", "FLOE",
  "AUT_2017", "Freiheitliche Partei Österreichs (FPÖ)", "FPOE",
  "AUT_2017", "Kommunistische Partei Österreichs und Plattform PLUS (KPÖ)", "KPOE",
  "AUT_2017", "Liste Peter Pilz (PILZ)", "PILZ",
  "AUT_2017", "Liste Sebastian Kurz - Die neue Volkspartei (ÖVP)", "OEVP",
  "AUT_2017", "NEOS - Das Neue Österreich", "NEOS",
  "AUT_2017", "Sozialdemokratische Partei Österreichs (SPÖ)", "SPOE",
  "AUT_2017", "Liste Roland Düringer - Meine Stimme gilt (GILT)", "GILT",
  "AUT_2017", "Bündnis Zukunft Österreich (BZÖ)", "BZOE",
  "AUT_2017", "Team Stronach für Österreich", "STRONACH",
  "AUT_2017", "Christliche Partei Österreichs (CPO)", "CPO",

  "DEU_2021", "Alliance 90 / The Greens (Bündnis 90 / Die Grünen)", "GRUENE",
  "DEU_2021", "Alternative for Germany (AfD)", "AFD",
  "DEU_2021", "Christian Democratic Union / Christian Social Union (CDU/CSU)", "CDU",
  "DEU_2021", "Christian Social Union in Bavaria (CSU)", "CSU",
  "DEU_2021", "Free Democratic Party (FDP)", "FDP",
  "DEU_2021", "Social Democratic Party of Germany (SPD)", "SPD",
  "DEU_2021", "The Left (Die Linke)", "LINKE",
  "DEU_2021", "Animal Protection Party (Tierschutzpartei)", "TIERSCHUTZ",
  "DEU_2021", "The Party (Die PARTEI)", "PARTEI",
  "DEU_2021", "Pirate Party of Germany (Piratenpartei Deutschland)", "PIRATEN",
  "DEU_2021", "Free Voters (Freie Wähler, FW)", "FW",
  "DEU_2021", "Ecological Democratic Party (ÖDP)", "OEDP",
  "DEU_2021", "Team Todenhöfer - The Justice Party", "TODENHOEFER",
  "DEU_2021", "Volt Germany (Volt Deutschland)", "VOLT",

  "GRC_2019", "Coalition of the Radical Left (Syriza)", "SYRIZA",
  "GRC_2019", "Communist Party of Greece (KKE)", "KKE",
  "GRC_2019", "Movement for Change (Kinima Allagis, KINAL)", "KINAL",
  "GRC_2019", "New Democracy (Nea Dimokratia, ND)", "ND",
  "GRC_2019", "Popular Association - Golden Dawn (Chrysi Aygi, XA)", "XA",
  "GRC_2019", "Greek Solution (Elliniki Lisi)", "ELLINIKI",
  "GRC_2019", "European Realistic Disobedience Front (MeRA25)", "MERA25",
  "GRC_2019", "Course of Freedom (Plefsi Eleftherias)", "PLEFSI",
  "GRC_2019", "Democratic Coalition (Dimokratiki Symparataxi, DISI)", "DISI",
  "GRC_2019", "The River (To Potami)", "POTAMI",
  "GRC_2019", "Union of Centrists (Enosi Kentroon, EK)", "EK"
) %>%
  dplyr::mutate(
    election_study_id =
      as.character(election_study_id),
    party_name_key =
      normalize_party_name(party_name_key),
    party_short =
      normalize_party_name(party_short)
  )

pretty_party_label <- function(
    party_short,
    study
) {
  x <- as.character(party_short)

  if (study == "AUT_2017") {
    x <- dplyr::recode(
      x,
      FPOE = "FPÖ",
      OEVP = "ÖVP",
      SPOE = "SPÖ",
      GRUENE = "GRÜNE",
      KPOE = "KPÖ",
      BZOE = "BZÖ",
      .default = x
    )
  }

  if (study == "DEU_2021") {
    x <- dplyr::recode(
      x,
      GRUENE = "GRÜNE",
      .default = x
    )
  }

  x
}

###############################################################################
## 5) HILFSFUNKTIONEN
###############################################################################

effective_n <- function(w) {
  if (
    length(w) == 0 ||
    sum(w^2, na.rm = TRUE) == 0
  ) {
    return(NA_real_)
  }

  sum(w, na.rm = TRUE)^2 /
    sum(w^2, na.rm = TRUE)
}

weighted_variance <- function(
    x,
    w
) {
  valid <- is.finite(x) &
    is.finite(w) &
    w > 0

  x <- x[valid]
  w <- w[valid]

  if (length(x) < 2) {
    return(NA_real_)
  }

  mu <- weighted.mean(
    x,
    w
  )

  denominator <- sum(w) -
    sum(w^2) / sum(w)

  if (denominator <= 0) {
    return(NA_real_)
  }

  sum(
    w * (x - mu)^2
  ) / denominator
}

weighted_mean_summary <- function(
    x,
    w
) {
  valid <- is.finite(x) &
    is.finite(w) &
    w > 0

  x <- x[valid]
  w <- w[valid]

  if (length(x) == 0) {
    return(
      tibble(
        n_unweighted = 0L,
        weight_sum = 0,
        effective_n = NA_real_,
        mean = NA_real_,
        sd = NA_real_,
        se = NA_real_,
        conf_low_95 = NA_real_,
        conf_high_95 = NA_real_
      )
    )
  }

  mu <- weighted.mean(
    x,
    w
  )

  var_w <- weighted_variance(
    x,
    w
  )

  n_eff <- effective_n(w)

  se_w <- if (
    is.finite(var_w) &&
    is.finite(n_eff) &&
    n_eff > 1
  ) {
    sqrt(var_w / n_eff)
  } else {
    NA_real_
  }

  tibble(
    n_unweighted = length(x),
    weight_sum = sum(w),
    effective_n = n_eff,
    mean = mu,
    sd = sqrt(var_w),
    se = se_w,
    conf_low_95 =
      mu - Z_CRITICAL * se_w,
    conf_high_95 =
      mu + Z_CRITICAL * se_w
  )
}

make_category_label <- function(
    data,
    variable,
    label_variable
) {
  if (
    !is.na(label_variable) &&
    label_variable %in% names(data)
  ) {
    label <- as.character(
      data[[label_variable]]
    )

    value <- as.character(
      data[[variable]]
    )

    label[
      is.na(label) |
      label == ""
    ] <- value[
      is.na(label) |
      label == ""
    ]

    translated <- unname(
      category_translations[label]
    )

    label[
      !is.na(translated)
    ] <- translated[
      !is.na(translated)
    ]

    return(label)
  }

  value <- as.character(
    data[[variable]]
  )

  if (
    variable %in%
      names(manual_category_labels)
  ) {
    mapping <-
      manual_category_labels[[variable]]

    labelled <- unname(
      mapping[value]
    )

    labelled[
      is.na(labelled)
    ] <- value[
      is.na(labelled)
    ]

    translated <- unname(
      category_translations[labelled]
    )

    labelled[
      !is.na(translated)
    ] <- translated[
      !is.na(translated)
    ]

    return(labelled)
  }

  translated <- unname(
    category_translations[value]
  )

  value[
    !is.na(translated)
  ] <- translated[
    !is.na(translated)
  ]

  value
}

save_plot_png <- function(
    plot,
    path_stub,
    width,
    height
) {
  png_path <- paste0(path_stub, ".png")

  if (requireNamespace("ragg", quietly = TRUE)) {
    ggsave_with_manuscript_copy(
      filename = png_path,
      plot = plot,
      device = ragg::agg_png,
      width = width,
      height = height,
      units = "in",
      res = 320
    )
  } else {
    ggsave_with_manuscript_copy(
      filename = png_path,
      plot = plot,
      width = width,
      height = height,
      dpi = 320
    )
  }
}

###############################################################################
## 6) PARTEIBEWERTUNGEN INS LONG-FORMAT
###############################################################################

build_likes_long <- function(df) {
  rating_cols <- names(df) %>%
    stringr::str_subset(
      "^party_like_[a-i]$"
    )

  name_cols <- names(df) %>%
    stringr::str_subset(
      "^party_like_[a-i]_name$"
    )

  family_cols <- names(df) %>%
    stringr::str_subset(
      "^party_like_[a-i]_family$"
    )

  if (length(rating_cols) == 0) {
    stop(
      "Keine party_like_[a-i]-Variablen gefunden.",
      call. = FALSE
    )
  }

  id_cols <- setdiff(
    names(df),
    c(
      rating_cols,
      name_cols,
      family_cols
    )
  )

  ratings <- df %>%
    dplyr::select(
      dplyr::all_of(id_cols),
      dplyr::all_of(rating_cols)
    ) %>%
    tidyr::pivot_longer(
      cols =
        dplyr::all_of(rating_cols),
      names_to = "party_slot",
      values_to = "party_like"
    ) %>%
    dplyr::mutate(
      slot = stringr::str_match(
        party_slot,
        "^party_like_([a-i])$"
      )[, 2]
    ) %>%
    dplyr::select(
      -party_slot
    )

  names_long <- df %>%
    dplyr::select(
      respondent_id,
      election_study_id,
      dplyr::all_of(name_cols)
    ) %>%
    tidyr::pivot_longer(
      cols =
        dplyr::all_of(name_cols),
      names_to = "party_slot_name",
      values_to = "party_name"
    ) %>%
    dplyr::mutate(
      slot = stringr::str_match(
        party_slot_name,
        "^party_like_([a-i])_name$"
      )[, 2]
    ) %>%
    dplyr::select(
      respondent_id,
      election_study_id,
      slot,
      party_name
    )

  result <- ratings %>%
    dplyr::left_join(
      names_long,
      by = c(
        "respondent_id",
        "election_study_id",
        "slot"
      )
    )

  if (length(family_cols) > 0) {
    families_long <- df %>%
      dplyr::select(
        respondent_id,
        election_study_id,
        dplyr::all_of(family_cols)
      ) %>%
      tidyr::pivot_longer(
        cols =
          dplyr::all_of(family_cols),
        names_to =
          "party_slot_family",
        values_to =
          "party_family"
      ) %>%
      dplyr::mutate(
        slot = stringr::str_match(
          party_slot_family,
          "^party_like_([a-i])_family$"
        )[, 2]
      ) %>%
      dplyr::select(
        respondent_id,
        election_study_id,
        slot,
        party_family
      )

    result <- result %>%
      dplyr::left_join(
        families_long,
        by = c(
          "respondent_id",
          "election_study_id",
          "slot"
        )
      )
  }

  result %>%
    dplyr::mutate(
      respondent_id =
        as.character(
          respondent_id
        ),
      election_study_id =
        as.character(
          election_study_id
        ),
      party_name_key =
        normalize_party_name(
          party_name
        )
    ) %>%
    dplyr::left_join(
      party_lexicon,
      by = c(
        "election_study_id",
        "party_name_key"
      )
    ) %>%
    dplyr::mutate(
      party_short =
        dplyr::if_else(
          is.na(party_short) |
            party_short == "",
          party_name_key,
          party_short
        ),
      party_like =
        suppressWarnings(
          as.numeric(
            party_like
          )
        )
    ) %>%
    dplyr::filter(
      is.finite(
        party_like
      ),
      !is.na(
        party_short
      ),
      party_short != ""
    )
}

###############################################################################
## 7) PROFILZUORDNUNGEN AUS DEN BUNDLES
###############################################################################

build_profile_assignment <- function(
    study,
    bundle
) {
  posterior <- as.matrix(
    bundle$posterior_step1
  )

  if (
    nrow(posterior) !=
      length(
        bundle$respondent_ids_step1
      )
  ) {
    stop(
      "Posterior-Matrix und Respondenten-IDs haben unterschiedliche Längen.",
      call. = FALSE
    )
  }

  K <- ncol(
    posterior
  )

  modal_class <- as.integer(
    bundle$classification_step1
  )

  if (
    length(modal_class) !=
      nrow(posterior)
  ) {
    modal_class <- max.col(
      posterior,
      ties.method = "first"
    )
  }

  study_value <- as.character(study)

  labels_study <-
    class_labels[[study_value]]

  wide <- tibble(
    respondent_id =
      as.character(
        bundle$respondent_ids_step1
      ),
    modal_class =
      modal_class,
    modal_profile =
      unname(
        labels_study[
          as.character(
            modal_class
          )
        ]
      )
  )

  post_names <- paste0(
    "posterior_class_",
    seq_len(K)
  )

  posterior_df <- as_tibble(
    posterior,
    .name_repair = "minimal"
  )

  names(
    posterior_df
  ) <- post_names

  wide <- dplyr::bind_cols(
    wide,
    posterior_df
  )

  long <- wide %>%
    tidyr::pivot_longer(
      cols =
        dplyr::all_of(
          post_names
        ),
      names_to =
        "posterior_variable",
      values_to =
        "posterior_probability"
    ) %>%
    dplyr::mutate(
      class = as.integer(
        stringr::str_remove(
          posterior_variable,
          "posterior_class_"
        )
      ),
      profile =
        unname(
          labels_study[
            as.character(
              class
            )
          ]
        )
    ) %>%
    dplyr::select(
      respondent_id,
      class,
      profile,
      posterior_probability
    )

  list(
    wide = wide,
    long = long
  )
}

###############################################################################
## 8) PARTEIBEWERTUNGEN: HARTE ZUORDNUNG
###############################################################################

summarise_likes_hard <- function(
    likes,
    profile_wide,
    survey_weights,
    study,
    weight_mode
) {
  study_value <- as.character(study)
  weight_mode_value <- as.character(weight_mode)
  country_label_value <- unname(
    country_labels[[study_value]]
  )
  weight_label_value <- unname(
    weight_labels[[weight_mode_value]]
  )

  likes %>%
    dplyr::left_join(
      profile_wide %>%
        dplyr::select(
          respondent_id,
          class = modal_class,
          profile = modal_profile
        ),
      by = "respondent_id"
    ) %>%
    dplyr::left_join(
      survey_weights,
      by = "respondent_id"
    ) %>%
    dplyr::filter(
      !is.na(class),
      is.finite(survey_weight),
      survey_weight > 0
    ) %>%
    dplyr::group_by(
      class,
      profile,
      party_short
    ) %>%
    dplyr::group_modify(
      ~ weighted_mean_summary(
        x = .x$party_like,
        w = .x$survey_weight
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      study = study_value,
      country_label =
        country_label_value,
      weight_mode =
        weight_mode_value,
      weight_label =
        weight_label_value,
      assignment_method =
        "hard",
      assignment_label =
        assignment_labels[["hard"]],
      party_label =
        pretty_party_label(
          party_short,
          study_value
        )
    )
}

###############################################################################
## 9) PARTEIBEWERTUNGEN: POSTERIOR GEWICHTET
###############################################################################

summarise_likes_posterior <- function(
    likes,
    profile_long,
    survey_weights,
    study,
    weight_mode
) {
  study_value <- as.character(study)
  weight_mode_value <- as.character(weight_mode)
  country_label_value <- unname(
    country_labels[[study_value]]
  )
  weight_label_value <- unname(
    weight_labels[[weight_mode_value]]
  )

  likes %>%
    dplyr::left_join(
      profile_long,
      by = "respondent_id",
      relationship = "many-to-many"
    ) %>%
    dplyr::left_join(
      survey_weights,
      by = "respondent_id"
    ) %>%
    dplyr::mutate(
      combined_weight =
        survey_weight *
        posterior_probability
    ) %>%
    dplyr::filter(
      is.finite(
        combined_weight
      ),
      combined_weight > 0
    ) %>%
    dplyr::group_by(
      class,
      profile,
      party_short
    ) %>%
    dplyr::group_modify(
      ~ weighted_mean_summary(
        x = .x$party_like,
        w = .x$combined_weight
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      study = study_value,
      country_label =
        country_label_value,
      weight_mode =
        weight_mode_value,
      weight_label =
        weight_label_value,
      assignment_method =
        "posterior",
      assignment_label =
        assignment_labels[["posterior"]],
      party_label =
        pretty_party_label(
          party_short,
          study_value
        )
    )
}

###############################################################################
## 10) PARTEIBEWERTUNGSPLOTS
###############################################################################

make_party_like_plot <- function(
    summary_data,
    study,
    weight_mode,
    assignment_method
) {
  study_value <- as.character(study)
  weight_mode_value <- as.character(weight_mode)
  country_label_value <- unname(
    country_labels[[study_value]]
  )
  weight_label_value <- unname(
    weight_labels[[weight_mode_value]]
  )

  labels_study <-
    class_labels[[study_value]]

  party_order <- summary_data %>%
    dplyr::group_by(
      party_label
    ) %>%
    dplyr::summarise(
      mean_across_profiles =
        mean(
          mean,
          na.rm = TRUE
        ),
      .groups = "drop"
    ) %>%
    dplyr::arrange(
      mean_across_profiles
    ) %>%
    dplyr::pull(
      party_label
    )

  plot_data <- summary_data %>%
    dplyr::mutate(
      party_label =
        factor(
          party_label,
          levels =
            party_order
        ),
      profile_display =
        stringr::str_wrap(
          profile,
          width = 28
        ),
      profile_display =
        factor(
          profile_display,
          levels =
            stringr::str_wrap(
              unname(
                labels_study
              ),
              width = 28
            )
        )
    )

  p <- ggplot(
    plot_data,
    aes(
      x = mean,
      y = party_label,
      color = profile
    )
  ) +
    geom_segment(
      aes(
        x = conf_low_95,
        xend =
          conf_high_95,
        yend =
          party_label
      ),
      linewidth = 0.7,
      na.rm = TRUE
    ) +
    geom_point(
      size = 3.2,
      na.rm = TRUE
    ) +
    facet_wrap(
      ~ profile_display,
      nrow = 1
    ) +
    scale_color_manual(
      values =
        profile_colors,
      guide = "none"
    ) +
    labs(
      title = paste0(
        country_label_value,
        " - Deskriptive Parteibewertungen nach Demokratieprofil"
      ),
      subtitle = paste0(
        assignment_labels[[
          assignment_method
        ]],
        ", ",
        weight_label_value
      ),
      x =
        "Mittlere beobachtete Parteibewertung",
      y = NULL,
      caption = paste(
        "Die Punkte zeigen die deskriptiven gewichteten Mittelwerte der beobachteten Parteibewertungen.",
        "Die Linien zeigen approximative 95%-Konfidenzintervalle auf Grundlage der effektiven gewichteten Fallzahl.",
        if (
          assignment_method == "hard"
        ) {
          paste0(
            "Jede Person wird vollständig dem Profil mit ihrer höchsten ",
            "posterioren Wahrscheinlichkeit zugeordnet."
          )
        } else {
          paste0(
            "Jede Person trägt entsprechend ihren posterioren ",
            "Profilwahrscheinlichkeiten anteilig zu allen Profilen bei."
          )
        },
        sep = "\n"
      )
    ) +
    theme_minimal(
      base_size = 14
    ) +
    theme(
      plot.title =
        element_text(
          face = "bold",
          size = 18
        ),
      plot.subtitle =
        element_text(
          size = 12
        ),
      plot.caption.position =
        "plot",
      plot.caption =
        element_text(
          hjust = 0,
          size = 9.5,
          lineheight = 1.15,
          margin =
            margin(t = 14)
        ),
      strip.text =
        element_text(
          face = "bold",
          color = "white",
          size = 10
        ),
      strip.background =
        element_rect(
          fill = "#2C4056",
          color = "#2C4056"
        ),
      panel.grid.minor =
        element_blank(),
      plot.margin =
        margin(
          12,
          20,
          58,
          14
        )
    )

  p
}

###############################################################################
## 11) KATEGORIALE VERTEILUNGEN NACH PROFIL
###############################################################################

summarise_distribution_hard <- function(
    person_data,
    profile_wide,
    survey_weights,
    variable,
    label_variable,
    variable_label,
    study,
    weight_mode
) {
  study_value <- as.character(study)
  weight_mode_value <- as.character(weight_mode)
  country_label_value <- unname(
    country_labels[[study_value]]
  )
  weight_label_value <- unname(
    weight_labels[[weight_mode_value]]
  )
  variable_value <- as.character(variable)
  variable_label_value <- as.character(variable_label)

  dat <- person_data %>%
    dplyr::mutate(
      category =
        make_category_label(
          data = person_data,
          variable = variable,
          label_variable =
            label_variable
        )
    ) %>%
    dplyr::select(
      respondent_id,
      category
    ) %>%
    dplyr::left_join(
      profile_wide %>%
        dplyr::select(
          respondent_id,
          class = modal_class,
          profile = modal_profile
        ),
      by = "respondent_id"
    ) %>%
    dplyr::left_join(
      survey_weights,
      by = "respondent_id"
    ) %>%
    dplyr::filter(
      !is.na(class),
      !is.na(category),
      category != "",
      is.finite(survey_weight),
      survey_weight > 0
    )

  dat %>%
    dplyr::group_by(
      class,
      profile,
      category
    ) %>%
    dplyr::summarise(
      n_unweighted =
        dplyr::n(),
      weighted_count =
        sum(
          survey_weight
        ),
      effective_n_category =
        effective_n(
          survey_weight
        ),
      .groups = "drop"
    ) %>%
    dplyr::group_by(
      class,
      profile
    ) %>%
    dplyr::mutate(
      weighted_total_profile =
        sum(
          weighted_count
        ),
      proportion =
        weighted_count /
        weighted_total_profile,
      percent =
        proportion * 100
    ) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      study = study_value,
      country_label =
        country_label_value,
      weight_mode =
        weight_mode_value,
      weight_label =
        weight_label_value,
      assignment_method =
        "hard",
      assignment_label =
        assignment_labels[["hard"]],
      variable =
        variable_value,
      variable_label =
        variable_label_value
    )
}

summarise_distribution_posterior <- function(
    person_data,
    profile_long,
    survey_weights,
    variable,
    label_variable,
    variable_label,
    study,
    weight_mode
) {
  study_value <- as.character(study)
  weight_mode_value <- as.character(weight_mode)
  country_label_value <- unname(
    country_labels[[study_value]]
  )
  weight_label_value <- unname(
    weight_labels[[weight_mode_value]]
  )
  variable_value <- as.character(variable)
  variable_label_value <- as.character(variable_label)

  dat <- person_data %>%
    dplyr::mutate(
      category =
        make_category_label(
          data = person_data,
          variable = variable,
          label_variable =
            label_variable
        )
    ) %>%
    dplyr::select(
      respondent_id,
      category
    ) %>%
    dplyr::left_join(
      profile_long,
      by = "respondent_id",
      relationship = "many-to-many"
    ) %>%
    dplyr::left_join(
      survey_weights,
      by = "respondent_id"
    ) %>%
    dplyr::mutate(
      combined_weight =
        survey_weight *
        posterior_probability
    ) %>%
    dplyr::filter(
      !is.na(category),
      category != "",
      is.finite(
        combined_weight
      ),
      combined_weight > 0
    )

  dat %>%
    dplyr::group_by(
      class,
      profile,
      category
    ) %>%
    dplyr::summarise(
      n_contributing =
        dplyr::n_distinct(
          respondent_id
        ),
      weighted_count =
        sum(
          combined_weight
        ),
      effective_n_category =
        effective_n(
          combined_weight
        ),
      .groups = "drop"
    ) %>%
    dplyr::group_by(
      class,
      profile
    ) %>%
    dplyr::mutate(
      weighted_total_profile =
        sum(
          weighted_count
        ),
      proportion =
        weighted_count /
        weighted_total_profile,
      percent =
        proportion * 100
    ) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      study = study_value,
      country_label =
        country_label_value,
      weight_mode =
        weight_mode_value,
      weight_label =
        weight_label_value,
      assignment_method =
        "posterior",
      assignment_label =
        assignment_labels[["posterior"]],
      variable =
        variable_value,
      variable_label =
        variable_label_value
    )
}

###############################################################################
## 12) PROFILVERTEILUNGEN INNERHALB DER PARTEIEN
###############################################################################

prepare_party_profile_variable <- function(
    person_data,
    source_variable,
    display_variable
) {
  if (!source_variable %in% names(person_data)) {
    return(NULL)
  }

  source_values <- as.character(
    person_data[[source_variable]]
  )

  if (
    !is.na(display_variable) &&
    display_variable %in% names(person_data)
  ) {
    display_values <- as.character(
      person_data[[display_variable]]
    )
  } else {
    display_values <- source_values
  }

  display_values[
    is.na(display_values) |
      display_values == ""
  ] <- source_values[
    is.na(display_values) |
      display_values == ""
  ]

  tibble::tibble(
    respondent_id =
      as.character(
        person_data$respondent_id
      ),
    party_value =
      source_values,
    party =
      normalize_party_name(
        display_values
      )
  ) %>%
    dplyr::filter(
      !is.na(party_value),
      party_value != "",
      !is.na(party),
      party != ""
    )
}

summarise_party_profiles_hard <- function(
    party_data,
    profile_wide,
    survey_weights,
    study,
    weight_mode,
    source_variable,
    display_variable,
    variable_label
) {
  study_value <- as.character(study)
  weight_mode_value <- as.character(weight_mode)

  party_data %>%
    dplyr::left_join(
      profile_wide %>%
        dplyr::select(
          respondent_id,
          class = modal_class,
          profile = modal_profile
        ),
      by = "respondent_id"
    ) %>%
    dplyr::left_join(
      survey_weights,
      by = "respondent_id"
    ) %>%
    dplyr::filter(
      !is.na(class),
      is.finite(survey_weight),
      survey_weight > 0
    ) %>%
    dplyr::group_by(
      party_value,
      party,
      class,
      profile
    ) %>%
    dplyr::summarise(
      n_unweighted =
        dplyr::n_distinct(
          respondent_id
        ),
      weighted_count =
        sum(
          survey_weight
        ),
      .groups = "drop"
    ) %>%
    dplyr::group_by(
      party_value,
      party
    ) %>%
    dplyr::mutate(
      n_party_unweighted =
        sum(
          n_unweighted
        ),
      weighted_party_total =
        sum(
          weighted_count
        ),
      percent_unweighted =
        100 *
        n_unweighted /
        n_party_unweighted,
      percent_weighted =
        100 *
        weighted_count /
        weighted_party_total
    ) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      study =
        study_value,
      country_label =
        unname(
          country_labels[[
            study_value
          ]]
        ),
      weight_mode =
        weight_mode_value,
      weight_label =
        unname(
          weight_labels[[
            weight_mode_value
          ]]
        ),
      assignment_method =
        "hard",
      assignment_label =
        assignment_labels[[
          "hard"
        ]],
      source_variable =
        source_variable,
      display_variable =
        display_variable,
      variable_label =
        variable_label
    ) %>%
    dplyr::select(
      study,
      country_label,
      weight_mode,
      weight_label,
      assignment_method,
      assignment_label,
      source_variable,
      display_variable,
      variable_label,
      party_value,
      party,
      class,
      profile,
      n_unweighted,
      n_party_unweighted,
      percent_unweighted,
      weighted_count,
      weighted_party_total,
      percent_weighted
    )
}

summarise_party_profiles_posterior <- function(
    party_data,
    profile_long,
    survey_weights,
    study,
    weight_mode,
    source_variable,
    display_variable,
    variable_label
) {
  study_value <- as.character(study)
  weight_mode_value <- as.character(weight_mode)

  party_data %>%
    dplyr::left_join(
      profile_long,
      by = "respondent_id",
      relationship = "many-to-many"
    ) %>%
    dplyr::left_join(
      survey_weights,
      by = "respondent_id"
    ) %>%
    dplyr::mutate(
      combined_weight =
        survey_weight *
        posterior_probability
    ) %>%
    dplyr::filter(
      is.finite(
        combined_weight
      ),
      combined_weight > 0
    ) %>%
    dplyr::group_by(
      party_value,
      party,
      class,
      profile
    ) %>%
    dplyr::summarise(
      n_contributing =
        dplyr::n_distinct(
          respondent_id
        ),
      posterior_weighted_count =
        sum(
          combined_weight
        ),
      .groups = "drop"
    ) %>%
    dplyr::group_by(
      party_value,
      party
    ) %>%
    dplyr::mutate(
      posterior_weighted_party_total =
        sum(
          posterior_weighted_count
        ),
      percent_posterior_weighted =
        100 *
        posterior_weighted_count /
        posterior_weighted_party_total
    ) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      study =
        study_value,
      country_label =
        unname(
          country_labels[[
            study_value
          ]]
        ),
      weight_mode =
        weight_mode_value,
      weight_label =
        unname(
          weight_labels[[
            weight_mode_value
          ]]
        ),
      assignment_method =
        "posterior",
      assignment_label =
        assignment_labels[[
          "posterior"
        ]],
      source_variable =
        source_variable,
      display_variable =
        display_variable,
      variable_label =
        variable_label
    ) %>%
    dplyr::select(
      study,
      country_label,
      weight_mode,
      weight_label,
      assignment_method,
      assignment_label,
      source_variable,
      display_variable,
      variable_label,
      party_value,
      party,
      class,
      profile,
      n_contributing,
      posterior_weighted_count,
      posterior_weighted_party_total,
      percent_posterior_weighted
    )
}

###############################################################################
## 13) VERTEILUNGSPLOTS
###############################################################################

make_distribution_plot <- function(
    distribution_data,
    study,
    weight_mode,
    assignment_method,
    variable_label
) {
  study_value <- as.character(study)
  weight_mode_value <- as.character(weight_mode)
  country_label_value <- unname(
    country_labels[[study_value]]
  )
  weight_label_value <- unname(
    weight_labels[[weight_mode_value]]
  )

  labels_study <-
    class_labels[[study_value]]

  plot_data <- distribution_data %>%
    dplyr::mutate(
      profile_display =
        factor(
          stringr::str_wrap(
            profile,
            width = 28
          ),
          levels =
            stringr::str_wrap(
              unname(
                labels_study
              ),
              width = 28
            )
        ),
      category =
        factor(
          category,
          levels =
            unique(
              category
            )
        )
    )

  ggplot(
    plot_data,
    aes(
      x = percent,
      y = category,
      fill = category
    )
  ) +
    geom_col(
      width = 0.68,
      show.legend = FALSE
    ) +
    facet_wrap(
      ~ profile_display,
      nrow = 1
    ) +
    scale_x_continuous(
      labels =
        scales::label_percent(
          scale = 1,
          accuracy = 1,
          decimal.mark = ","
        ),
      limits = c(
        0,
        max(
          plot_data$percent,
          na.rm = TRUE
        ) * 1.08
      )
    ) +
    labs(
      title = paste0(
        country_label_value,
        " - ",
        variable_label,
        " nach Demokratieprofil"
      ),
      subtitle = paste0(
        assignment_labels[[
          assignment_method
        ]],
        ", ",
        weight_label_value
      ),
      x = "Anteil innerhalb des Demokratieprofils",
      y = NULL,
      caption = paste(
        "Dargestellt sind gewichtete deskriptive Anteile innerhalb der jeweiligen Demokratieprofile.",
        if (
          assignment_method == "hard"
        ) {
          "Die Profilzuordnung entspricht jeweils der höchsten posterioren Wahrscheinlichkeit."
        } else {
          "Die Profilbeiträge werden mit den posterioren Wahrscheinlichkeiten gewichtet."
        },
        sep = "\n"
      )
    ) +
    theme_minimal(
      base_size = 13
    ) +
    theme(
      plot.title =
        element_text(
          face = "bold",
          size = 17
        ),
      plot.subtitle =
        element_text(
          size = 11.5
        ),
      plot.caption.position =
        "plot",
      plot.caption =
        element_text(
          hjust = 0,
          size = 9.3,
          margin =
            margin(t = 12)
        ),
      strip.text =
        element_text(
          face = "bold",
          color = "white",
          size = 9.8
        ),
      strip.background =
        element_rect(
          fill = "#2C4056",
          color = "#2C4056"
        ),
      panel.grid.minor =
        element_blank(),
      panel.grid.major.y =
        element_blank()
    )
}

###############################################################################
## 13) ALLUVIAL-PLOTS FÜR KATEGORIALE VERTEILUNGEN
###############################################################################

make_categorical_alluvial_plot <- function(
    distribution_data,
    study,
    weight_mode,
    assignment_method,
    variable_label,
    conditional_labels = FALSE,
    conditional_note = NULL,
    n_valid = NA_integer_
) {
  if (!requireNamespace("ggalluvial", quietly = TRUE)) {
    return(NULL)
  }

  study_value <- as.character(study)
  weight_mode_value <- as.character(weight_mode)
  labels_study <- class_labels[[study_value]]

  plot_data <- distribution_data %>%
    dplyr::mutate(
      profile = factor(
        profile,
        levels = unname(labels_study)
      ),
      category = as.character(category)
    )

  grand_total <- sum(
    plot_data$weighted_count,
    na.rm = TRUE
  )

  profile_totals <- plot_data %>%
    dplyr::group_by(profile) %>%
    dplyr::summarise(
      total = sum(weighted_count, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      share = total / grand_total,
      profile_display = paste0(
        stringr::str_wrap(
          as.character(profile),
          width = 24
        ),
        "\n",
        scales::percent(
          share,
          accuracy = 0.1,
          decimal.mark = ","
        )
      )
    )

  category_totals <- plot_data %>%
    dplyr::group_by(category) %>%
    dplyr::summarise(
      total = sum(weighted_count, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::arrange(dplyr::desc(total)) %>%
    dplyr::mutate(
      share = total / grand_total,
      category_display = paste0(
        stringr::str_wrap(
          category,
          width = 24
        ),
        "\n",
        scales::percent(
          share,
          accuracy = 0.1,
          decimal.mark = ","
        )
      )
    )

  flow_data <- plot_data %>%
    dplyr::left_join(
      profile_totals %>%
        dplyr::select(
          profile,
          profile_display
        ),
      by = "profile"
    ) %>%
    dplyr::left_join(
      category_totals %>%
        dplyr::select(
          category,
          category_display,
          category_total = total
        ),
      by = "category"
    ) %>%
    dplyr::mutate(
      flow_id = dplyr::row_number(),
      profile_raw = as.character(profile),
      conditional_share =
        weighted_count / category_total,
      segment_label = dplyr::if_else(
        # In der 2x2-A4-Uebersicht bieten sehr kleine Segmente nicht genug
        # Platz fuer eine deutlich lesbare Prozentangabe.
        conditional_share >= 0.10,
        scales::percent(
          conditional_share,
          accuracy = 0.1,
          decimal.mark = ","
        ),
        NA_character_
      )
    )

  lodes_data <- dplyr::bind_rows(
    flow_data %>%
      dplyr::transmute(
        flow_id,
        axis = "Demokratieprofil",
        stratum = profile_display,
        profile_raw,
        weighted_count
      ),
    flow_data %>%
      dplyr::transmute(
        flow_id,
        axis = variable_label,
        stratum = category_display,
        profile_raw,
        weighted_count
      )
  ) %>%
    dplyr::mutate(
      axis = factor(
        axis,
        levels = c(
          "Demokratieprofil",
          variable_label
        )
      ),
      stratum = factor(
        stratum,
        levels = c(
          profile_totals$profile_display,
          category_totals$category_display
        )
      )
    )

  profile_color_values <- unname(
    profile_colors[
      unique(lodes_data$profile_raw)
    ]
  )
  names(profile_color_values) <-
    unique(lodes_data$profile_raw)

  p_alluvial <- ggplot(
    lodes_data,
    aes(
      x = axis,
      stratum = stratum,
      alluvium = flow_id,
      y = weighted_count
    )
  ) +
    ggalluvial::geom_alluvium(
      aes(fill = profile_raw),
      alpha = 0.72,
      width = 0.22,
      color = NA,
      knot.pos = 0.5
    ) +
    ggalluvial::geom_stratum(
      width = 0.22,
      fill = "grey94",
      color = "grey35",
      linewidth = 0.35
    ) +
    # Profilbeschriftungen links.
    ggalluvial::stat_stratum(
      geom = "text",
      data = function(x) {
        x %>%
          dplyr::filter(
            axis == "Demokratieprofil"
          )
      },
      aes(label = after_stat(stratum)),
      min.y = grand_total * 0.015,
      size = 3.5,
      lineheight = 0.95
    ) +
    # Größere Zielkategorien rechts.
    ggalluvial::stat_stratum(
      geom = "text",
      data = function(x) {
        x %>%
          dplyr::filter(
            axis != "Demokratieprofil"
          )
      },
      aes(label = after_stat(stratum)),
      min.y = grand_total * 0.075,
      size = 3.5,
      lineheight = 0.95
    ) +
    # Kleine Zielkategorien erhalten eine kleinere Schrift.
    ggalluvial::stat_stratum(
      geom = "text",
      data = function(x) {
        x %>%
          dplyr::filter(
            axis != "Demokratieprofil"
          )
      },
      aes(label = after_stat(stratum)),
      min.y = grand_total * 0.018,
      max.y = grand_total * 0.075,
      size = 2.6,
      lineheight = 0.88
    ) +
    scale_fill_manual(
      values = profile_color_values,
      guide = "none"
    ) +
    scale_x_discrete(
      expand = c(0.18, 0.18)
    ) +
    labs(
      x = NULL,
      y = "Gewichtete Häufigkeit"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid = element_blank(),
      axis.text.x = element_text(
        face = "bold",
        size = 11
      ),
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      plot.margin = margin(
        8,
        12,
        16,
        8
      )
    )

  caption_lines <- c(
    "Die Flüsse zeigen die deskriptive Zuordnung der Ausprägungen zu den Demokratieprofilen.",
    "Die Prozentwerte in den Bereichen beziehen sich auf den Anteil an allen gültigen Beobachtungen der jeweiligen Abbildung.",
    "Sehr kleine Zielkategorien werden zur besseren Lesbarkeit mit kleinerer Schrift beschriftet.",
    conditional_note,
    if (is.finite(n_valid)) {
      paste0(
        "N = ",
        format(
          n_valid,
          big.mark = ".",
          decimal.mark = ","
        )
      )
    } else {
      NULL
    }
  )

  caption_lines <- caption_lines[
    !is.na(caption_lines) &
      caption_lines != ""
  ]

  plot_title <- paste0(
    country_labels[[study_value]],
    " - ",
    variable_label,
    " nach Demokratieprofil"
  )

  plot_subtitle <- paste0(
    assignment_labels[[assignment_method]],
    ", ",
    weight_labels[[weight_mode_value]]
  )

  if (!isTRUE(conditional_labels)) {
    return(
      p_alluvial +
        labs(
          title = plot_title,
          subtitle = plot_subtitle,
          caption = diss_wrap_caption(caption_lines)
        ) +
        theme(
          plot.title = element_text(
            face = "bold",
            size = 17
          ),
          plot.subtitle = element_text(
            size = 11.5
          ),
          plot.caption.position = "plot",
          plot.caption = element_text(
            hjust = 0,
            size = 9.2,
            margin = margin(t = 14)
          ),
          plot.margin = margin(
            12,
            20,
            52,
            14
          )
        )
    )
  }

  composition_data <- flow_data %>%
    dplyr::mutate(
      category = factor(
        category,
        levels = rev(
          category_totals$category
        )
      ),
      profile = factor(
        profile,
        levels = unname(labels_study)
      )
    )

  p_composition <- ggplot(
    composition_data,
    aes(
      x = conditional_share,
      y = category,
      fill = profile_raw
    )
  ) +
    geom_col(
      width = 0.66,
      color = "white",
      linewidth = 0.35
    ) +
    geom_text(
      aes(label = segment_label),
      position = position_stack(vjust = 0.5),
      color = "white",
      fontface = "bold",
      # Die vier Alluvialdiagramme werden im Anhang zu einer 2x2-Uebersicht
      # verkleinert. Die Prozentwerte bleiben durch die groessere relative
      # Schrift auch bei 100-%-Ansicht im PDF lesbar.
      size = 4.5,
      na.rm = TRUE
    ) +
    scale_x_continuous(
      labels = scales::label_percent(
        accuracy = 1,
        decimal.mark = ","
      ),
      limits = c(0, 1),
      expand = c(0, 0)
    ) +
    scale_fill_manual(
      values = profile_color_values,
      guide = "none"
    ) +
    labs(
      title =
        "Profilzusammensetzung\ninnerhalb der Kategorien",
      x =
        "Anteil innerhalb der Kategorie",
      y = NULL
    ) +
    theme_minimal(base_size = 11.5) +
    theme(
      plot.title = element_text(
        face = "bold",
        size = 11.5,
        hjust = 0
      ),
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank(),
      axis.text.y = element_text(size = 9.2),
      axis.text.x = element_text(size = 9),
      axis.title.x = element_text(size = 9.5),
      plot.margin = margin(
        8,
        6,
        16,
        2
      )
    )

  if (
    requireNamespace(
      "patchwork",
      quietly = TRUE
    )
  ) {
    return(
      p_alluvial +
        p_composition +
        patchwork::plot_layout(
          widths = c(
            2.65,
            1.05
          )
        ) +
        patchwork::plot_annotation(
          title = plot_title,
          subtitle = paste0(
            plot_subtitle,
            " | Profilanteile innerhalb der Kategorien"
          ),
          caption = diss_wrap_caption(
            c(
              caption_lines,
              paste0(
                "Das rechte Panel zeigt die Zusammensetzung jeder ",
                "Zielkategorie nach Demokratieprofil; die Segmente ",
                "einer Kategorie ergeben zusammen 100 %."
              )
            )
          ),
          theme = theme(
            plot.title = element_text(
              face = "bold",
              size = 17
            ),
            plot.subtitle = element_text(
              size = 11.5
            ),
            plot.caption = element_text(
              hjust = 0,
              size = 9.2,
              margin = margin(t = 14)
            ),
            plot.margin = margin(
              10,
              12,
              8,
              12
            )
          )
        )
    )
  }

  warning(
    "Paket 'patchwork' fehlt. Die konditionale Variante wird nur als Alluvial-Plot ausgegeben.",
    call. = FALSE
  )

  p_alluvial +
    labs(
      title = plot_title,
      subtitle = plot_subtitle,
      caption = diss_wrap_caption(caption_lines)
    )
}
###############################################################################
## 14) LEGACY-ALLUVIAL-DATEN
###############################################################################

make_alluvial_data_hard <- function(
    person_data,
    profile_wide,
    survey_weights,
    study,
    weight_mode
) {
  study_value <- as.character(study)
  weight_mode_value <- as.character(weight_mode)
  country_label_value <- unname(
    country_labels[[study_value]]
  )
  weight_label_value <- unname(
    weight_labels[[weight_mode_value]]
  )

  dat <- person_data %>%
    dplyr::mutate(
      turnout_pattern =
        make_category_label(
          data = person_data,
          variable =
            "turnout_switcher",
          label_variable =
            "turnout_switcher_label"
        ),
      party_continuity =
        make_category_label(
          data = person_data,
          variable =
            "vote_same_party",
          label_variable =
            "vote_same_party_label"
        ),
      party_continuity =
        dplyr::if_else(
          is.na(
            party_continuity
          ) |
            party_continuity == "",
          "Nicht für Parteiwechsel klassifizierbar",
          party_continuity
        )
    ) %>%
    dplyr::select(
      respondent_id,
      turnout_pattern,
      party_continuity
    ) %>%
    dplyr::left_join(
      profile_wide %>%
        dplyr::select(
          respondent_id,
          class = modal_class,
          profile = modal_profile
        ),
      by = "respondent_id"
    ) %>%
    dplyr::left_join(
      survey_weights,
      by = "respondent_id"
    ) %>%
    dplyr::filter(
      !is.na(profile),
      !is.na(
        turnout_pattern
      ),
      turnout_pattern != "",
      is.finite(
        survey_weight
      ),
      survey_weight > 0
    ) %>%
    dplyr::group_by(
      profile,
      turnout_pattern,
      party_continuity
    ) %>%
    dplyr::summarise(
      n_unweighted =
        dplyr::n(),
      flow_weight =
        sum(
          survey_weight
        ),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      study = study_value,
      weight_mode =
        weight_mode_value,
      assignment_method =
        "hard"
    )

  dat
}

make_alluvial_data_posterior <- function(
    person_data,
    profile_long,
    survey_weights,
    study,
    weight_mode
) {
  study_value <- as.character(study)
  weight_mode_value <- as.character(weight_mode)
  country_label_value <- unname(
    country_labels[[study_value]]
  )
  weight_label_value <- unname(
    weight_labels[[weight_mode_value]]
  )

  person_data %>%
    dplyr::mutate(
      turnout_pattern =
        make_category_label(
          data = person_data,
          variable =
            "turnout_switcher",
          label_variable =
            "turnout_switcher_label"
        ),
      party_continuity =
        make_category_label(
          data = person_data,
          variable =
            "vote_same_party",
          label_variable =
            "vote_same_party_label"
        ),
      party_continuity =
        dplyr::if_else(
          is.na(
            party_continuity
          ) |
            party_continuity == "",
          "Nicht für Parteiwechsel klassifizierbar",
          party_continuity
        )
    ) %>%
    dplyr::select(
      respondent_id,
      turnout_pattern,
      party_continuity
    ) %>%
    dplyr::left_join(
      profile_long,
      by = "respondent_id",
      relationship = "many-to-many"
    ) %>%
    dplyr::left_join(
      survey_weights,
      by = "respondent_id"
    ) %>%
    dplyr::mutate(
      combined_weight =
        survey_weight *
        posterior_probability
    ) %>%
    dplyr::filter(
      !is.na(profile),
      !is.na(
        turnout_pattern
      ),
      turnout_pattern != "",
      is.finite(
        combined_weight
      ),
      combined_weight > 0
    ) %>%
    dplyr::group_by(
      profile,
      turnout_pattern,
      party_continuity
    ) %>%
    dplyr::summarise(
      n_contributing =
        dplyr::n_distinct(
          respondent_id
        ),
      flow_weight =
        sum(
          combined_weight
        ),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      study = study_value,
      weight_mode =
        weight_mode_value,
      assignment_method =
        "posterior"
    )
}

###############################################################################
## 14) ALLUVIAL-PLOT
###############################################################################

make_alluvial_plot <- function(
    alluvial_data,
    study,
    weight_mode,
    assignment_method
) {
  study_value <- as.character(study)
  weight_mode_value <- as.character(weight_mode)
  country_label_value <- unname(
    country_labels[[study_value]]
  )
  weight_label_value <- unname(
    weight_labels[[weight_mode_value]]
  )

  if (
    !requireNamespace(
      "ggalluvial",
      quietly = TRUE
    )
  ) {
    return(NULL)
  }

  plot_data <- alluvial_data %>%
    dplyr::mutate(
      profile =
        stringr::str_wrap(
          profile,
          width = 25
        ),
      turnout_pattern =
        stringr::str_wrap(
          turnout_pattern,
          width = 24
        ),
      party_continuity =
        stringr::str_wrap(
          party_continuity,
          width = 24
        )
    )

  ggplot(
    plot_data,
    aes(
      axis1 = profile,
      axis2 = turnout_pattern,
      axis3 = party_continuity,
      y = flow_weight
    )
  ) +
    ggalluvial::geom_alluvium(
      aes(
        fill = profile
      ),
      alpha = 0.58,
      width = 0.12
    ) +
    ggalluvial::geom_stratum(
      width = 0.12,
      fill = "grey94",
      color = "grey45"
    ) +
    ggalluvial::stat_stratum(
      geom = "text",
      aes(
        label =
          after_stat(
            stratum
          )
      ),
      size = 3.1
    ) +
    scale_x_discrete(
      limits = c(
        "Demokratieprofil",
        "Wahlbeteiligungsmuster",
        "Parteiwechsel"
      ),
      expand = c(
        0.07,
        0.07
      )
    ) +
    scale_fill_manual(
      values =
        profile_colors,
      guide = "none"
    ) +
    labs(
      title = paste0(
        country_label_value,
        " - Wahlbeteiligung und Parteiwechsel nach Demokratieprofil"
      ),
      subtitle = paste0(
        assignment_labels[[
          assignment_method
        ]],
        ", ",
        weight_label_value
      ),
      x = NULL,
      y = "Gewichtete Häufigkeit",
      caption = paste(
        "Die Flüsse zeigen die deskriptive Verteilung von Demokratieprofilen über Wahlbeteiligungsmuster bis zur Parteikontinuität.",
        "Personen ohne gültigen Vergleich zwischen zwei Parteiwahlen werden als nicht klassifizierbar ausgewiesen.",
        sep = "\n"
      )
    ) +
    theme_minimal(
      base_size = 13
    ) +
    theme(
      plot.title =
        element_text(
          face = "bold",
          size = 17
        ),
      plot.subtitle =
        element_text(
          size = 11.5
        ),
      plot.caption.position =
        "plot",
      plot.caption =
        element_text(
          hjust = 0,
          size = 9.2,
          margin =
            margin(t = 14)
        ),
      panel.grid =
        element_blank(),
      axis.text.x =
        element_text(
          face = "bold",
          size = 11
        )
    )
}

###############################################################################
## 15) DATEN LADEN
###############################################################################

if (!file.exists(PATH_DF)) {
  stop(
    "Analysedatensatz fehlt: ",
    PATH_DF,
    call. = FALSE
  )
}

df_all <- readRDS(
  PATH_DF
) %>%
  dplyr::mutate(
    respondent_id =
      as.character(
        respondent_id
      ),
    election_study_id =
      as.character(
        election_study_id
      )
  )

required_variables <- unique(c(
  "respondent_id",
  "election_study_id",
  DESCRIPTIVE_VARIABLES$variable,
  DESCRIPTIVE_VARIABLES$label_variable[
    !is.na(
      DESCRIPTIVE_VARIABLES$label_variable
    )
  ],
  PARTY_PROFILE_VARIABLES$source_variable,
  PARTY_PROFILE_VARIABLES$display_variable,
  unname(
    weight_map[
      !is.na(
        weight_map
      )
    ]
  )
))

availability <- tibble(
  variable =
    required_variables,
  available =
    required_variables %in%
      names(df_all)
)

diss_write_csv(
  availability,
  file.path(
    DIR_GLOBAL,
    "00_variable_availability.csv"
  )
)

missing_required <- availability %>%
  dplyr::filter(
    !available
  ) %>%
  dplyr::pull(
    variable
  )

if (length(missing_required) > 0) {
  warning(
    "Einige vorgesehene Variablen fehlen: ",
    paste(
      missing_required,
      collapse = ", "
    ),
    call. = FALSE
  )
}

likes_long_all <- build_likes_long(
  df_all
)

###############################################################################
## 16) LAUFPLAN
###############################################################################

run_grid <- purrr::map_dfr(
  STUDIES,
  function(study) {
    tibble(
      study = study,
      weight_mode =
        WEIGHT_MODES[[study]]
    )
  }
)

if (TEST_MODE) {
  run_grid <- run_grid %>%
    dplyr::filter(
      study ==
        TEST_STUDY,
      weight_mode ==
        TEST_WEIGHT_MODE
    )
}

diss_write_csv(
  run_grid,
  file.path(
    DIR_GLOBAL,
    "01_run_grid.csv"
  )
)

###############################################################################
## 17) EINEN FALL AUSWERTEN
###############################################################################

run_one_case <- function(
    study,
    weight_mode
) {
  # Stabile skalare Werte für alle späteren dplyr::mutate()-Aufrufe.
  # Dadurch können neu erzeugte Spalten gleichen Namens die Funktionsargumente
  # nicht innerhalb derselben mutate()-Auswertung überdecken.
  study_value <- as.character(study)
  weight_mode_value <- as.character(weight_mode)
  country_label_value <- unname(
    country_labels[[study_value]]
  )
  weight_label_value <- unname(
    weight_labels[[weight_mode_value]]
  )

  cat("\n============================================================\n")
  cat(
    "Deskriptive Parteianalyse: ",
    study,
    " | ",
    weight_mode,
    "\n",
    sep = ""
  )
  cat("============================================================\n")

  bundle_path <- file.path(
    DIR_BUNDLES,
    paste0(
      "twostep_measurement_bundle_",
      study_value,
      ".rds"
    )
  )

  if (!file.exists(bundle_path)) {
    stop(
      "Messmodell-Bundle fehlt: ",
      bundle_path,
      call. = FALSE
    )
  }

  bundle <- readRDS(
    bundle_path
  )

  assignment <- build_profile_assignment(
    study = study_value,
    bundle = bundle
  )

  person_country <- df_all %>%
    dplyr::filter(
      election_study_id ==
        study_value,
      respondent_id %in%
        assignment$wide$
          respondent_id
    )

  # Messmodell-Reihenfolge erhalten.
  person_country <- person_country[
    match(
      assignment$wide$
        respondent_id,
      person_country$
        respondent_id
    ),
    ,
    drop = FALSE
  ]

  weight_var <-
    unname(
      weight_map[[
        weight_mode
      ]]
    )

  if (is.na(weight_var)) {
    survey_weight <- rep(
      1,
      nrow(
        person_country
      )
    )
  } else {
    survey_weight <-
      suppressWarnings(
        as.numeric(
          person_country[[
            weight_var
          ]]
        )
      )
  }

  valid_weight <-
    is.finite(
      survey_weight
    ) &
    survey_weight > 0

  person_country <-
    person_country[
      valid_weight,
      ,
      drop = FALSE
    ]

  survey_weight <-
    survey_weight[
      valid_weight
    ]

  survey_weight <-
    survey_weight /
    mean(
      survey_weight
    )

  survey_weights <- tibble(
    respondent_id =
      person_country$
        respondent_id,
    survey_weight =
      survey_weight
  )

  profile_wide <- assignment$wide %>%
    dplyr::filter(
      respondent_id %in%
        person_country$
          respondent_id
    )

  profile_long <- assignment$long %>%
    dplyr::filter(
      respondent_id %in%
        person_country$
          respondent_id
    )

  likes_country <- likes_long_all %>%
    dplyr::filter(
      election_study_id ==
        study_value,
      respondent_id %in%
        person_country$
          respondent_id
    )

  party_screen <- likes_country %>%
    dplyr::group_by(
      party_short
    ) %>%
    dplyr::summarise(
      n_ratings =
        dplyr::n(),
      n_respondents =
        dplyr::n_distinct(
          respondent_id
        ),
      keep =
        n_ratings >=
          MIN_PARTY_RATINGS &
        n_respondents >=
          MIN_PARTY_RESPONDENTS,
      .groups = "drop"
    ) %>%
    dplyr::arrange(
      dplyr::desc(
        n_ratings
      )
    )

  keep_parties <- party_screen %>%
    dplyr::filter(
      keep
    ) %>%
    dplyr::slice_head(
      n =
        TOP_K_PARTIES
    ) %>%
    dplyr::pull(
      party_short
    )

  likes_country <- likes_country %>%
    dplyr::filter(
      party_short %in%
        keep_parties
    )

  dir_case <- file.path(
    DIR_OUT,
    study,
    weight_mode
  )

  dir_tables <- file.path(
    dir_case,
    "tables"
  )

  dir_plots <- file.path(
    dir_case,
    "plots"
  )

  dir_alluvial <- file.path(
    dir_case,
    "alluvial"
  )

  dir.create(
    dir_tables,
    recursive = TRUE,
    showWarnings = FALSE
  )
  dir.create(
    dir_plots,
    recursive = TRUE,
    showWarnings = FALSE
  )
  dir.create(
    dir_alluvial,
    recursive = TRUE,
    showWarnings = FALSE
  )

  diss_write_csv(
    party_screen,
    file.path(
      dir_tables,
      "00_party_screening.csv"
    )
  )

  ###########################################################################
  ## Parteibewertungen
  ###########################################################################

  likes_hard <- summarise_likes_hard(
    likes =
      likes_country,
    profile_wide =
      profile_wide,
    survey_weights =
      survey_weights,
    study = study_value,
    weight_mode =
      weight_mode
  )

  likes_posterior <-
    summarise_likes_posterior(
      likes =
        likes_country,
      profile_long =
        profile_long,
      survey_weights =
        survey_weights,
      study = study_value,
      weight_mode =
        weight_mode
    )

  likes_combined <- dplyr::bind_rows(
    likes_hard,
    likes_posterior
  )

  diss_write_csv(
    likes_hard,
    file.path(
      dir_tables,
      "01_party_likes_hard_assignment.csv"
    )
  )

  diss_write_csv(
    likes_posterior,
    file.path(
      dir_tables,
      "02_party_likes_posterior_weighted.csv"
    )
  )

  diss_write_csv(
    likes_combined,
    file.path(
      dir_tables,
      "03_party_likes_all_assignment_methods.csv"
    )
  )

  p_likes_hard <- make_party_like_plot(
    summary_data =
      likes_hard,
    study = study_value,
    weight_mode =
      weight_mode_value,
    assignment_method =
      "hard"
  )

  p_likes_posterior <-
    make_party_like_plot(
      summary_data =
        likes_posterior,
      study = study_value,
      weight_mode =
        weight_mode_value,
      assignment_method =
        "posterior"
    )

  save_plot_png(
    p_likes_hard,
    file.path(
      dir_plots,
      "party_likes_hard_assignment"
    ),
    width = ifelse(
      bundle$classes == 4,
      15.5,
      14.5
    ),
    height = 10.5
  )

  save_plot_png(
    p_likes_posterior,
    file.path(
      dir_plots,
      "party_likes_posterior_weighted"
    ),
    width = ifelse(
      bundle$classes == 4,
      15.5,
      14.5
    ),
    height = 10.5
  )

  ###########################################################################
  ## Profilverteilungen innerhalb der Parteikategorien
  ###########################################################################

  party_profile_results <- list()

  for (
    party_variable_i in
      PARTY_PROFILE_VARIABLES$
        source_variable
  ) {
    party_spec_i <-
      PARTY_PROFILE_VARIABLES %>%
      dplyr::filter(
        source_variable ==
          party_variable_i
      )

    display_variable_i <-
      party_spec_i$
        display_variable[[1]]

    party_variable_label_i <-
      party_spec_i$
        variable_label[[1]]

    party_data_i <-
      prepare_party_profile_variable(
        person_data =
          person_country,
        source_variable =
          party_variable_i,
        display_variable =
          display_variable_i
      )

    if (
      is.null(
        party_data_i
      ) ||
      nrow(
        party_data_i
      ) == 0
    ) {
      next
    }

    party_profiles_hard_i <-
      summarise_party_profiles_hard(
        party_data =
          party_data_i,
        profile_wide =
          profile_wide,
        survey_weights =
          survey_weights,
        study =
          study_value,
        weight_mode =
          weight_mode_value,
        source_variable =
          party_variable_i,
        display_variable =
          display_variable_i,
        variable_label =
          party_variable_label_i
      )

    party_profiles_posterior_i <-
      summarise_party_profiles_posterior(
        party_data =
          party_data_i,
        profile_long =
          profile_long,
        survey_weights =
          survey_weights,
        study =
          study_value,
        weight_mode =
          weight_mode_value,
        source_variable =
          party_variable_i,
        display_variable =
          display_variable_i,
        variable_label =
          party_variable_label_i
      )

    party_profiles_both_i <-
      dplyr::bind_rows(
        party_profiles_hard_i,
        party_profiles_posterior_i
      )

    party_profile_results[[
      party_variable_i
    ]] <- party_profiles_both_i

    diss_write_csv(
      party_profiles_hard_i,
      file.path(
        dir_tables,
        paste0(
          "party_profile_distribution_",
          party_variable_i,
          "_hard.csv"
        )
      )
    )

    diss_write_csv(
      party_profiles_posterior_i,
      file.path(
        dir_tables,
        paste0(
          "party_profile_distribution_",
          party_variable_i,
          "_posterior.csv"
        )
      )
    )

    diss_write_csv(
      party_profiles_both_i,
      file.path(
        dir_tables,
        paste0(
          "party_profile_distribution_",
          party_variable_i,
          "_both_methods.csv"
        )
      )
    )
  }

  party_profiles_all <-
    dplyr::bind_rows(
      party_profile_results
    )

  ###########################################################################
  ## Kategoriale Verteilungen
  ###########################################################################

  distribution_results <- list()

  for (
    variable_i in
      DESCRIPTIVE_VARIABLES$
        variable
  ) {
    spec_i <-
      DESCRIPTIVE_VARIABLES %>%
      dplyr::filter(
        variable ==
          variable_i
      )

    if (
      !variable_i %in%
        names(
          person_country
        )
    ) {
      next
    }

    label_var_i <-
      spec_i$
        label_variable[[1]]

    variable_label_i <-
      spec_i$
        variable_label[[1]]

    conditional_note_i <- dplyr::case_when(
      variable_i == "vote_same_party" ~
        paste0(
          "Die Auswertung umfasst nur Personen mit gültiger Parteiwahl ",
          "bei der aktuellen und der vorherigen Wahl. Die Profilanteile ",
          "beziehen sich deshalb auf diese selektierte Teilstichprobe."
        ),
      variable_i == "close_party_strength" ~
        paste0(
          "Die Stärke der Parteinähe wird nur für Personen ausgewertet, ",
          "die sich mindestens einer Partei nahe oder näher fühlen."
        ),
      TRUE ~ NA_character_
    )

    category_values_i <- make_category_label(
      data = person_country,
      variable = variable_i,
      label_variable = label_var_i
    )

    n_valid_i <- person_country %>%
      dplyr::transmute(
        respondent_id,
        category = category_values_i
      ) %>%
      dplyr::filter(
        !is.na(category),
        category != ""
      ) %>%
      dplyr::summarise(
        n_valid = dplyr::n_distinct(respondent_id)
      ) %>%
      dplyr::pull(n_valid)

    dist_hard <-
      summarise_distribution_hard(
        person_data =
          person_country,
        profile_wide =
          profile_wide,
        survey_weights =
          survey_weights,
        variable =
          variable_i,
        label_variable =
          label_var_i,
        variable_label =
          variable_label_i,
        study = study_value,
        weight_mode =
          weight_mode
      )

    dist_posterior <-
      summarise_distribution_posterior(
        person_data =
          person_country,
        profile_long =
          profile_long,
        survey_weights =
          survey_weights,
        variable =
          variable_i,
        label_variable =
          label_var_i,
        variable_label =
          variable_label_i,
        study = study_value,
        weight_mode =
          weight_mode
      )

    dist_combined <-
      dplyr::bind_rows(
        dist_hard,
        dist_posterior
      )

    distribution_results[[
      variable_i
    ]] <- dist_combined

    diss_write_csv(
      dist_hard,
      file.path(
        dir_tables,
        paste0(
          "distribution_",
          variable_i,
          "_hard.csv"
        )
      )
    )

    diss_write_csv(
      dist_posterior,
      file.path(
        dir_tables,
        paste0(
          "distribution_",
          variable_i,
          "_posterior.csv"
        )
      )
    )

    diss_write_csv(
      dist_combined,
      file.path(
        dir_tables,
        paste0(
          "distribution_",
          variable_i,
          "_both_methods.csv"
        )
      )
    )

    p_dist_hard <-
      make_categorical_alluvial_plot(
        distribution_data =
          dist_hard,
        study = study_value,
        weight_mode =
          weight_mode_value,
        assignment_method =
          "hard",
        variable_label =
          variable_label_i,
        conditional_note =
          conditional_note_i,
        n_valid =
          n_valid_i
      )

    p_dist_posterior <-
      make_categorical_alluvial_plot(
        distribution_data =
          dist_posterior,
        study = study_value,
        weight_mode =
          weight_mode_value,
        assignment_method =
          "posterior",
        variable_label =
          variable_label_i,
        conditional_note =
          conditional_note_i,
        n_valid =
          n_valid_i
      )

    p_dist_hard_conditional <-
      make_categorical_alluvial_plot(
        distribution_data =
          dist_hard,
        study = study_value,
        weight_mode =
          weight_mode_value,
        assignment_method =
          "hard",
        variable_label =
          variable_label_i,
        conditional_labels =
          TRUE,
        conditional_note =
          conditional_note_i,
        n_valid =
          n_valid_i
      )

    p_dist_posterior_conditional <-
      make_categorical_alluvial_plot(
        distribution_data =
          dist_posterior,
        study = study_value,
        weight_mode =
          weight_mode_value,
        assignment_method =
          "posterior",
        variable_label =
          variable_label_i,
        conditional_labels =
          TRUE,
        conditional_note =
          conditional_note_i,
        n_valid =
          n_valid_i
      )

    if (!is.null(p_dist_hard)) {
      save_plot_png(
        p_dist_hard,
        file.path(
          dir_alluvial,
          paste0(
            "alluvial_",
            variable_i,
            "_hard"
          )
        ),
        width = 15,
        height = 9.5
      )
    }

    if (!is.null(p_dist_posterior)) {
      save_plot_png(
        p_dist_posterior,
        file.path(
          dir_alluvial,
          paste0(
            "alluvial_",
            variable_i,
            "_posterior"
          )
        ),
        width = 15,
        height = 9.5
      )
    }

    if (!is.null(p_dist_hard_conditional)) {
      save_plot_png(
        p_dist_hard_conditional,
        file.path(
          dir_alluvial,
          paste0(
            "alluvial_",
            variable_i,
            "_hard_conditional"
          )
        ),
        width = 18,
        height = 9.5
      )
    }

    if (!is.null(p_dist_posterior_conditional)) {
      save_plot_png(
        p_dist_posterior_conditional,
        file.path(
          dir_alluvial,
          paste0(
            "alluvial_",
            variable_i,
            "_posterior_conditional"
          )
        ),
        width = 18,
        height = 9.5
      )
    }

  }

  distributions_all <-
    dplyr::bind_rows(
      distribution_results
    )

  ###########################################################################
  ## Alluvial-Daten und -Plots
  ###########################################################################

  alluvial_hard <-
    make_alluvial_data_hard(
      person_data =
        person_country,
      profile_wide =
        profile_wide,
      survey_weights =
        survey_weights,
      study = study_value,
      weight_mode =
        weight_mode
    )

  alluvial_posterior <-
    make_alluvial_data_posterior(
      person_data =
        person_country,
      profile_long =
        profile_long,
      survey_weights =
        survey_weights,
      study = study_value,
      weight_mode =
        weight_mode
    )

  diss_write_csv(
    alluvial_hard,
    file.path(
      dir_tables,
      "alluvial_voting_hard.csv"
    )
  )

  diss_write_csv(
    alluvial_posterior,
    file.path(
      dir_tables,
      "alluvial_voting_posterior.csv"
    )
  )

  if (FALSE && CREATE_ALLUVIAL_PLOTS) {
    p_alluvial_hard <-
      make_alluvial_plot(
        alluvial_data =
          alluvial_hard,
        study = study_value,
        weight_mode =
          weight_mode_value,
        assignment_method =
          "hard"
      )

    p_alluvial_posterior <-
      make_alluvial_plot(
        alluvial_data =
          alluvial_posterior,
        study = study_value,
        weight_mode =
          weight_mode_value,
        assignment_method =
          "posterior"
      )

    if (!is.null(p_alluvial_hard)) {
      save_plot_png(
        p_alluvial_hard,
        file.path(
          dir_alluvial,
          "voting_alluvial_hard"
        ),
        width = 15,
        height = 10
      )
    }

    if (
      !is.null(
        p_alluvial_posterior
      )
    ) {
      save_plot_png(
        p_alluvial_posterior,
        file.path(
          dir_alluvial,
          "voting_alluvial_posterior"
        ),
        width = 15,
        height = 10
      )
    }
  }

  diagnostics <- tibble(
    study = study_value,
    weight_mode =
      weight_mode_value,
    n_persons =
      nrow(
        person_country
      ),
    effective_weighted_n =
      effective_n(
        survey_weight
      ),
    n_party_ratings =
      nrow(
        likes_country
      ),
    n_parties =
      length(
        keep_parties
      ),
    parties =
      paste(
        keep_parties,
        collapse = " | "
      ),
    alluvial_package_available =
      requireNamespace(
        "ggalluvial",
        quietly = TRUE
      )
  )

  diss_write_csv(
    diagnostics,
    file.path(
      dir_tables,
      "99_diagnostics.csv"
    )
  )

  list(
    diagnostics =
      diagnostics,
    likes =
      likes_combined,
    party_profiles =
      party_profiles_all,
    distributions =
      distributions_all,
    alluvial =
      dplyr::bind_rows(
        alluvial_hard,
        alluvial_posterior
      )
  )
}

###############################################################################
## 18) ALLE FÄLLE AUSFÜHREN
###############################################################################

results <- vector(
  "list",
  nrow(
    run_grid
  )
)

failures <- list()

for (
  i in seq_len(
    nrow(
      run_grid
    )
  )
) {
  results[[i]] <- tryCatch(
    run_one_case(
      study =
        run_grid$
          study[[i]],
      weight_mode =
        run_grid$
          weight_mode[[i]]
    ),
    error = function(e) {
      failures[[
        length(
          failures
        ) + 1L
      ]] <<- tibble(
        study =
          run_grid$
            study[[i]],
        weight_mode =
          run_grid$
            weight_mode[[i]],
        error =
          conditionMessage(e)
      )

      message(
        "FEHLER: ",
        run_grid$
          study[[i]],
        " | ",
        run_grid$
          weight_mode[[i]],
        " | ",
        conditionMessage(e)
      )

      NULL
    }
  )
}

successful <- purrr::compact(
  results
)

failures_df <-
  dplyr::bind_rows(
    failures
  )

diss_write_csv(
  failures_df,
  file.path(
    DIR_GLOBAL,
    "90_failed_cases.csv"
  )
)

if (
  length(
    successful
  ) == 0
) {
  stop(
    "Keine deskriptive Analyse wurde erfolgreich abgeschlossen.",
    call. = FALSE
  )
}

diagnostics_all <-
  dplyr::bind_rows(
    purrr::map(
      successful,
      "diagnostics"
    )
  )

likes_all <-
  dplyr::bind_rows(
    purrr::map(
      successful,
      "likes"
    )
  )

party_profiles_all <-
  dplyr::bind_rows(
    purrr::map(
      successful,
      "party_profiles"
    )
  )

distributions_all <-
  dplyr::bind_rows(
    purrr::map(
      successful,
      "distributions"
    )
  )

alluvial_all <-
  dplyr::bind_rows(
    purrr::map(
      successful,
      "alluvial"
    )
  )

diss_write_csv(
  diagnostics_all,
  file.path(
    DIR_GLOBAL,
    "10_all_diagnostics.csv"
  )
)

diss_write_csv(
  likes_all,
  file.path(
    DIR_GLOBAL,
    "11_all_party_like_descriptives.csv"
  )
)

diss_write_csv(
  distributions_all,
  file.path(
    DIR_GLOBAL,
    "12_all_categorical_distributions.csv"
  )
)

diss_write_csv(
  alluvial_all,
  file.path(
    DIR_GLOBAL,
    "13_all_alluvial_voting_data.csv"
  )
)

diss_write_csv(
  party_profiles_all,
  file.path(
    DIR_GLOBAL,
    "14_all_party_profile_distributions.csv"
  )
)

cat("\n============================================================\n")
cat("DESKRIPTIVE PARTEIANALYSE ABGESCHLOSSEN\n")
cat("============================================================\n")

print(
  diagnostics_all,
  n = Inf,
  width = Inf
)

cat(
  "\nErfolgreiche Fälle: ",
  length(
    successful
  ),
  " von ",
  nrow(
    run_grid
  ),
  "\n",
  sep = ""
)

cat(
  "Fehlgeschlagene Fälle: ",
  nrow(
    failures_df
  ),
  "\n",
  sep = ""
)

if (
  !requireNamespace(
    "ggalluvial",
    quietly = TRUE
  )
) {
  cat(
    "\nHinweis: ggalluvial ist nicht installiert. ",
    "Die Alluvial-CSV-Dateien wurden erzeugt, die Alluvial-Plots jedoch nicht.\n",
    sep = ""
  )
}

cat(
  "\nOutputs:\n",
  DIR_OUT,
  "\n",
  sep = ""
)
# @ende

# rq3-06  Alluvialdiagramme für den Online-Anhang bündeln ----
# @schritt rq3-06
###############################################################################
## DISS_2026 — 06_03_appendix_rq3_alluvial_overviews.R
## Gemeinsame A4-Querformatübersichten der vier parteibezogenen
## Alluvialdiagramme für den Robustheitsanhang zu RQ3.
###############################################################################

suppressPackageStartupMessages({
  library(here)
  library(magick)
})

input_root <- here(
  "figures", "manuscript", "descriptives",
  "06_00_DESCRIPTIVE_PARTY_PROFILES_ALL_CASES_v16"
)

output_root <- here(
  "figures", "manuscript", "appendix", "rq3"
)

dir.create(output_root, recursive = TRUE, showWarnings = FALSE)

studies <- c("DEU_2021", "AUT_2017", "GRC_2019")

panel_files <- c(
  "alluvial_close_to_any_party_posterior_conditional.png",
  "alluvial_close_party_strength_hard_conditional.png",
  "alluvial_turnout_main_posterior_conditional.png",
  "alluvial_vote_same_party_posterior_conditional.png"
)

build_overview <- function(study) {
  panel_paths <- file.path(
    input_root,
    study,
    "demographic_weighted",
    "alluvial",
    panel_files
  )

  missing_paths <- panel_paths[!file.exists(panel_paths)]
  if (length(missing_paths) > 0L) {
    stop(
      "Fehlende Alluvialdiagramme für ", study, ":\n",
      paste(missing_paths, collapse = "\n"),
      call. = FALSE
    )
  }

  panels <- lapply(panel_paths, function(path) {
    image_read(path) |>
      image_background("white", flatten = TRUE) |>
      image_scale("2400x") |>
      image_border("white", geometry = "12x12")
  })

  row_top <- image_append(c(panels[[1]], panels[[2]]))
  row_bottom <- image_append(c(panels[[3]], panels[[4]]))

  overview <- image_append(c(row_top, row_bottom), stack = TRUE)

  output_path <- file.path(
    output_root,
    paste0(study, "_alluvial_overview_demographic_weighted_landscape.png")
  )

  image_write(overview, path = output_path, format = "png")
  message("✓ ", output_path)
}

invisible(lapply(studies, build_overview))
# @ende

# rq3-07  Soziodemografie und Einstellungen – Modelle ----
# @schritt rq3-07
###############################################################################
## DISS_2026 — 05_01_TWOSTEP_ALL_MODULES_ALL_CASES_v2.R
##
## Hauptanalyse der soziodemographischen Grundlagen und politischen
## Einstellungen der Demokratieprofile
##
## Fälle:
##   - Österreich 2017
##   - Deutschland 2021
##   - Griechenland 2019
##
## Module:
##   M0 Generationen
##   M1 Soziodemographische Merkmale
##   M2 Politische Involviertheit
##   M3 Einstellungen zum politischen System
##   M4 Politische Positionen
##   M5 Migrationsbezogene Einstellungen
##
## Methode:
##   Two-Step-Latent-Profile-Regression mit fixiertem LPA-Messmodell,
##   multinomialem Strukturmodell, schwacher Ridge-Regularisierung und
##   robusten Sandwich-Standardfehlern.
##
## Gewichte:
##   Österreich: ungewichtet, demographisch, politisch
##   Deutschland: ungewichtet, demographisch
##   Griechenland: ungewichtet, demographisch
##
## Das Skript:
##   - schätzt keine LPA neu,
##   - prüft binäre M1-Prädiktoren vorab anhand einheitlicher Mindestwerte,
##   - prüft die Arbeitslosenkategorie in M1 getrennt für jedes Land,
##   - schätzt alle Strukturmodelle,
##   - berechnet durchschnittliche Veränderungen der Profilwahrscheinlichkeiten,
##   - erzeugt Modell-, Diagnose- und Tabellenoutputs.
##
## Abbildungen werden im Abschnitt rq3-08 erstellt.
###############################################################################

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(tibble)
  library(stringr)
  library(ggplot2)
  library(scales)
  library(here)
  library(mclust)
})

options(dplyr.summarise.inform = FALSE)

###############################################################################
## 0) GLOBALE EINSTELLUNGEN
###############################################################################

VERSION <- "05_01_TWOSTEP_ALL_MODULES_MODELS_ALL_CASES_v2"

RUN_CONFIG <- tibble::tribble(
  ~study,     ~weight_mode,
  "AUT_2017", "unweighted",
  "AUT_2017", "demographic_weighted",
  "AUT_2017", "political_weighted",
  "DEU_2021", "unweighted",
  "DEU_2021", "demographic_weighted",
  "GRC_2019", "unweighted",
  "GRC_2019", "demographic_weighted"
)

MODULE_ORDER <- c(
  "M0_generations",
  "M1_sociodem",
  "M2_involvement",
  "M3_system",
  "M4_policy",
  "M5_nativism"
)

# Kombinierte Abbildungen der politischen Module.
# M0 und M1 bleiben eigenständige Grundlagenmodule und werden nicht in den
# politischen Gesamtplot aufgenommen.
COMBINED_MODULE_SETS <- list(
  involvement_system = c(
    "M2_involvement",
    "M3_system"
  ),
  policy_nativism = c(
    "M4_policy",
    "M5_nativism"
  ),
  all_political = c(
    "M2_involvement",
    "M3_system",
    "M4_policy",
    "M5_nativism"
  )
)

combined_module_titles <- c(
  involvement_system =
    "Politische Involviertheit und Einstellungen zum politischen System",
  policy_nativism =
    "Politische Positionen und migrationsbezogene Einstellungen",
  all_political =
    "Politische Einstellungen und Orientierungen"
)

module_effect_order <- list(
  M2_involvement = c(
    "pol_interest_rev",
    "pol_media_follow_rev",
    "internal_efficacy_rev"
  ),
  M3_system = c(
    "satisfaction_democracy_rev",
    "strong_leader_rules_rev",
    "gov_performance_overall_rev"
  ),
  M4_policy = c(
    "left_right_clean",
    "gov_decrease_income_diff_rev",
    "immig_good_econ_rev",
    "economy_state_rev"
  ),
  M5_nativism = c(
    "immig_increase_crime_rev",
    "grandparents_born_rev",
    "speak_language_rev"
  )
)

REFERENCE_CLASS <- c(
  AUT_2017 = 1L,
  DEU_2021 = 3L,
  GRC_2019 = 2L
)

# Hauptanalyse
N_SIM_DRAWS <- 2000L
SEED <- 20260721L
MAXIT <- 4000L
GRAD_TOL_GOOD <- 1e-3
GRAD_TOL_ACCEPTABLE <- 5e-3

# Vorabprüfung binärer Prädiktoren
MIN_BINARY_COUNT <- 30L
MIN_BINARY_EFFECTIVE_N <- 20
MIN_BINARY_WEIGHTED_SHARE <- 0.02

# Schwache Ridge-Regularisierung der Slopes; Intercepts bleiben unbestraft.
RIDGE_SD <- 2.5

OVERWRITE_OUTPUTS <- TRUE

###############################################################################
## 1) PFADE
###############################################################################

PATH_ANALYSIS <- here(
  "outputs", "models", "tidylpa_scaled_midpoint",
  "df_lpa_analysis_scaled_midpoint.rds"
)

DIR_BUNDLES <- here(
  "outputs", "diagnostics",
  "twostep_readiness_scaled_midpoint",
  "measurement_bundles"
)

DIR_OUT_ROOT <- here(
  "outputs", "models", "twostep_covariates",
  VERSION
)

DIR_GLOBAL <- file.path(DIR_OUT_ROOT, "global_outputs")

if (isTRUE(OVERWRITE_OUTPUTS) && dir.exists(DIR_OUT_ROOT)) {
  unlink(DIR_OUT_ROOT, recursive = TRUE, force = TRUE)
}

dir.create(DIR_GLOBAL, recursive = TRUE, showWarnings = FALSE)

###############################################################################
## 2) LABELS UND METADATEN
###############################################################################

country_labels <- c(
  AUT_2017 = "Österreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

module_labels <- c(
  M0_generations = "M0: Generationenzugehörigkeit",
  M1_sociodem = "M1: Soziodemographische Merkmale",
  M2_involvement = "M2: Politische Involviertheit",
  M3_system = "M3: Einstellungen zum politischen System",
  M4_policy = "M4: Politische Positionen",
  M5_nativism = "M5: Migrationsbezogene Einstellungen"
)

weight_map <- c(
  unweighted = NA_character_,
  demographic_weighted = "weight_polity_DEMOGRAPHIC",
  political_weighted = "weight_polity_POLITICAL"
)

weight_labels <- c(
  unweighted = "ungewichtet",
  demographic_weighted = "demographisch gewichtet",
  political_weighted = "politisch gewichtet"
)

class_labels <- list(
  AUT_2017 = c(
    "1" = "exklusionistisch und anti-elitär geneigte Grauzone",
    "2" = "anti-anti-elitäre Minimalpragmatiker",
    "3" = "anti-exklusionistische Minimalpragmatiker",
    "4" = "anti-elitäre und exklusionistische Minimalpragmatiker"
  ),
  DEU_2021 = c(
    "1" = "anti-populistische Pragmatiker",
    "2" = "exklusionistisch neigende Populisten",
    "3" = "pragmatisch geneigte Grauzone"
  ),
  GRC_2019 = c(
    "1" = "Pragmatisten",
    "2" = "populistisch geneigte Grauzone",
    "3" = "exklusionistisch geneigte und anti-pragmatische Populisten"
  )
)

profile_colors <- c(
  "exklusionistisch und anti-elitär geneigte Grauzone" = "#999999",
  "anti-anti-elitäre Minimalpragmatiker" = "#56B4E9",
  "anti-exklusionistische Minimalpragmatiker" = "#0072B2",
  "anti-elitäre und exklusionistische Minimalpragmatiker" = "#E69F00",
  "anti-populistische Pragmatiker" = "#009E73",
  "exklusionistisch neigende Populisten" = "#D55E00",
  "pragmatisch geneigte Grauzone" = "#999999",
  "Pragmatisten" = "#009E73",
  "populistisch geneigte Grauzone" = "#999999",
  "exklusionistisch geneigte und anti-pragmatische Populisten" = "#E69F00"
)

###############################################################################
## 3) MODULDEFINITIONEN
###############################################################################

generation_vars <- c(
  "gen_greatest",
  "gen_silent",
  "gen_baby_boomers",
  "gen_x",
  "gen_y"
)

m1_candidate_vars <- c(
  "gender_female",
  "age_clean",
  "education_recodedHigh",
  "education_recodedLow",
  "hh_income_rank",
  "rural_suburbs",
  "rural_smallmid",
  "rural_largecity",
  "empl_unemployed",
  "empl_student",
  "empl_out_lf"
)

binary_m1_vars <- c(
  "gender_female",
  "education_recodedHigh",
  "education_recodedLow",
  "rural_suburbs",
  "rural_smallmid",
  "rural_largecity",
  "empl_unemployed",
  "empl_student",
  "empl_out_lf"
)

m2_vars <- c(
  "pol_interest_rev",
  "pol_media_follow_rev",
  "internal_efficacy_rev"
)

m3_vars <- c(
  "satisfaction_democracy_rev",
  "strong_leader_rules_rev",
  "gov_performance_overall_rev"
)

m4_vars <- c(
  "left_right_clean",
  "gov_decrease_income_diff_rev",
  "immig_good_econ_rev",
  "economy_state_rev"
)

m5_vars <- c(
  "immig_increase_crime_rev",
  "grandparents_born_rev",
  "speak_language_rev"
)

# Diese Kontrollvariablen werden in M2 bis M5 verwendet, sofern sie das
# globale Screening bestehen.
control_candidates <- c(
  "gender_female",
  "age_clean",
  "education_recodedHigh",
  "education_recodedLow",
  "hh_income_rank",
  "empl_unemployed"
)

term_labels <- c(
  gen_greatest = "Generation: Greatest Generation",
  gen_silent = "Generation: Silent Generation",
  gen_baby_boomers = "Generation: Babyboomer",
  gen_x = "Generation: Generation X",
  gen_y = "Generation: Generation Y",
  gender_female = "Geschlecht: weiblich",
  age_clean = "Alter",
  education_recodedHigh = "Bildung: hoch",
  education_recodedLow = "Bildung: niedrig",
  hh_income_rank = "Relativer Haushaltseinkommensrang",
  rural_suburbs = "Wohnort: Vorort",
  rural_smallmid = "Wohnort: Klein-/Mittelstadt",
  rural_largecity = "Wohnort: Großstadt",
  empl_unemployed = "Erwerbsstatus: arbeitslos",
  empl_student = "Erwerbsstatus: Ausbildung/Studium",
  empl_out_lf = "Erwerbsstatus: nicht erwerbstätig",
  pol_interest_rev = "Politisches Interesse",
  pol_media_follow_rev = "Verfolgung politischer Nachrichten",
  internal_efficacy_rev = "Interne politische Wirksamkeit",
  satisfaction_democracy_rev = "Zufriedenheit mit der Demokratie",
  strong_leader_rules_rev = "Zustimmung zu einem starken Führer",
  gov_performance_overall_rev = "Bewertung der Regierungsleistung",
  left_right_clean = "Links-Rechts-Selbsteinstufung",
  gov_decrease_income_diff_rev = "Staat soll Einkommensunterschiede verringern",
  immig_good_econ_rev = "Zuwanderung ist gut für die Wirtschaft",
  economy_state_rev = "Bewertung der wirtschaftlichen Lage",
  immig_increase_crime_rev = "Zuwanderung erhöht Kriminalität",
  grandparents_born_rev = "Einheimische Abstammung",
  speak_language_rev = "Beherrschung der Landessprache"
)

effect_increments <- c(
  age_clean = 10,
  hh_income_rank = 0.2,
  left_right_clean = 2,
  pol_interest_rev = 1,
  pol_media_follow_rev = 1,
  internal_efficacy_rev = 1,
  satisfaction_democracy_rev = 1,
  strong_leader_rules_rev = 1,
  gov_performance_overall_rev = 1,
  gov_decrease_income_diff_rev = 1,
  immig_good_econ_rev = 1,
  economy_state_rev = 1,
  immig_increase_crime_rev = 1,
  grandparents_born_rev = 1,
  speak_language_rev = 1
)

###############################################################################
## 4) HILFSFUNKTIONEN: ALLGEMEIN
###############################################################################

`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

effective_n <- function(w) {
  if (length(w) == 0 || sum(w^2) == 0) return(NA_real_)
  sum(w)^2 / sum(w^2)
}

log_sum_exp_rows <- function(x) {
  row_max <- apply(x, 1, max)
  row_max + log(rowSums(exp(x - row_max)))
}

weighted_colmeans <- function(x, w) {
  colSums(x * w) / sum(w)
}

safe_inverse <- function(x, label) {
  inv <- tryCatch(
    solve(x),
    error = function(e) NULL
  )

  if (is.null(inv)) {
    warning(
      label,
      " ist singulär; verwende Moore-Penrose-Inverse.",
      call. = FALSE
    )
    inv <- MASS::ginv(x)
  }

  inv
}

make_psd <- function(vcov_matrix, tolerance = 1e-10) {
  eig <- eigen(
    (vcov_matrix + t(vcov_matrix)) / 2,
    symmetric = TRUE
  )

  eig$values[eig$values < tolerance] <- tolerance

  eig$vectors %*%
    diag(eig$values) %*%
    t(eig$vectors)
}

format_n <- function(n) {
  scales::label_number(
    big.mark = ".",
    decimal.mark = ",",
    accuracy = 1
  )(n)
}

gradient_status <- function(x) {
  dplyr::case_when(
    x < GRAD_TOL_GOOD ~ "sehr gut",
    x < GRAD_TOL_ACCEPTABLE ~ "akzeptabel",
    TRUE ~ "prüfen"
  )
}

###############################################################################
## 5) HILFSFUNKTIONEN: MODELL
###############################################################################

softmax_reference <- function(eta_nonref, classes, reference_class) {
  eta_all <- matrix(0, nrow = nrow(eta_nonref), ncol = classes)
  nonref_classes <- setdiff(seq_len(classes), reference_class)
  eta_all[, nonref_classes] <- eta_nonref

  row_max <- apply(eta_all, 1, max)
  exp_eta <- exp(eta_all - row_max)
  exp_eta / rowSums(exp_eta)
}

unpack_beta <- function(par, p, classes, reference_class) {
  nonref_classes <- setdiff(seq_len(classes), reference_class)

  beta_nonref <- matrix(
    par,
    nrow = p,
    ncol = length(nonref_classes)
  )

  beta_all <- matrix(0, nrow = p, ncol = classes)
  beta_all[, nonref_classes] <- beta_nonref
  beta_all
}

make_log_densities <- function(y, means, sigma) {
  classes <- ncol(means)
  out <- matrix(NA_real_, nrow = nrow(y), ncol = classes)

  for (k in seq_len(classes)) {
    out[, k] <- mclust::dmvnorm(
      data = y,
      mean = means[, k],
      sigma = sigma[, , k],
      log = TRUE
    )
  }

  out
}

make_objective <- function(
    x,
    log_density,
    weights,
    classes,
    reference_class,
    penalty_mask,
    ridge_sd
) {
  p <- ncol(x)
  nonref_classes <- setdiff(seq_len(classes), reference_class)

  function(par, gradient = FALSE) {
    beta_all <- unpack_beta(
      par,
      p = p,
      classes = classes,
      reference_class = reference_class
    )

    eta_nonref <- x %*%
      beta_all[, nonref_classes, drop = FALSE]

    pi_struct <- softmax_reference(
      eta_nonref,
      classes = classes,
      reference_class = reference_class
    )

    log_pi <- log(pmax(pi_struct, .Machine$double.xmin))
    log_joint <- log_pi + log_density
    log_mix <- log_sum_exp_rows(log_joint)

    ridge_penalty <- 0.5 * sum(
      (par[penalty_mask] / ridge_sd)^2
    )

    nll <- -sum(weights * log_mix) + ridge_penalty

    if (!gradient) return(nll)

    responsibilities <- exp(log_joint - log_mix)

    score_nonref <- matrix(
      0,
      nrow = p,
      ncol = length(nonref_classes)
    )

    for (j in seq_along(nonref_classes)) {
      k <- nonref_classes[[j]]

      score_nonref[, j] <- crossprod(
        x,
        weights * (
          responsibilities[, k] -
            pi_struct[, k]
        )
      )
    }

    gradient_nll <- -as.vector(score_nonref)
    gradient_nll[penalty_mask] <-
      gradient_nll[penalty_mask] +
      par[penalty_mask] / (ridge_sd^2)

    gradient_nll
  }
}

###############################################################################
## 6) HILFSFUNKTIONEN: DESIGNMATRIX UND GEGENFAKTEN
###############################################################################

design_column_for <- function(variable) {
  dplyr::case_when(
    variable == "age_clean" ~ "age_centered",
    variable == "hh_income_rank" ~ "income_centered",
    TRUE ~ variable
  )
}

make_design_matrix <- function(
    data,
    predictors,
    age_mean,
    income_mean,
    design_columns = NULL
) {
  data_design <- data %>%
    mutate(
      age_centered = age_clean - age_mean,
      income_centered = hh_income_rank - income_mean
    )

  design_terms <- purrr::map_chr(
    predictors,
    design_column_for
  )

  formula_model <- stats::reformulate(
    design_terms,
    intercept = TRUE
  )

  x_full <- model.matrix(
    formula_model,
    data = data_design
  )

  if (!is.null(design_columns)) {
    missing_columns <- setdiff(design_columns, colnames(x_full))

    if (length(missing_columns) > 0) {
      stop(
        "Designspalten fehlen in den Gegenfaktendaten: ",
        paste(missing_columns, collapse = ", "),
        call. = FALSE
      )
    }

    x_full <- x_full[, design_columns, drop = FALSE]
  }

  x_full
}

predict_class_probabilities <- function(
    par,
    newdata,
    predictors,
    age_mean,
    income_mean,
    classes,
    reference_class,
    design_columns
) {
  x_new <- make_design_matrix(
    data = newdata,
    predictors = predictors,
    age_mean = age_mean,
    income_mean = income_mean,
    design_columns = design_columns
  )

  beta_all <- unpack_beta(
    par,
    p = ncol(x_new),
    classes = classes,
    reference_class = reference_class
  )

  nonref_classes <- setdiff(seq_len(classes), reference_class)

  eta_nonref <- x_new %*%
    beta_all[, nonref_classes, drop = FALSE]

  softmax_reference(
    eta_nonref,
    classes = classes,
    reference_class = reference_class
  )
}

make_counterfactual_pair <- function(
    data,
    term,
    active_predictors
) {
  low <- data
  high <- data

  generation_group <- intersect(generation_vars, active_predictors)
  education_group <- intersect(
    c("education_recodedHigh", "education_recodedLow"),
    active_predictors
  )
  location_group <- intersect(
    c("rural_suburbs", "rural_smallmid", "rural_largecity"),
    active_predictors
  )
  employment_group <- intersect(
    c("empl_unemployed", "empl_student", "empl_out_lf"),
    active_predictors
  )

  if (term %in% generation_group) {
    low[generation_group] <- 0
    high[generation_group] <- 0
    high[[term]] <- 1

  } else if (term %in% education_group) {
    low[education_group] <- 0
    high[education_group] <- 0
    high[[term]] <- 1

  } else if (term %in% location_group) {
    low[location_group] <- 0
    high[location_group] <- 0
    high[[term]] <- 1

  } else if (term %in% employment_group) {
    low[employment_group] <- 0
    high[employment_group] <- 0
    high[[term]] <- 1

  } else if (term %in% binary_m1_vars) {
    low[[term]] <- 0
    high[[term]] <- 1

  } else if (term %in% names(effect_increments)) {
    increment <- unname(effect_increments[[term]])

    high[[term]] <- high[[term]] + increment

    if (term == "hh_income_rank") {
      high[[term]] <- pmin(high[[term]], 1)
    }

  } else {
    stop(
      "Keine Gegenfaktendefinition für Variable: ",
      term,
      call. = FALSE
    )
  }

  list(low = low, high = high)
}

###############################################################################
## 7) VORAB-SCREENING BINÄRER M1-PRÄDIKTOREN
###############################################################################

screen_binary_one_run <- function(
    df_all,
    study,
    weight_mode,
    bundle
) {
  weight_var <- unname(weight_map[[weight_mode]])

  df_country <- df_all %>%
    filter(.data$election_study_id == study)

  idx <- match(
    as.character(bundle$respondent_ids_step1),
    as.character(df_country$respondent_id)
  )

  if (anyNA(idx)) {
    stop(
      "Messmodell-IDs konnten beim Screening nicht zugeordnet werden.",
      call. = FALSE
    )
  }

  df_measurement <- df_country[idx, , drop = FALSE]

  purrr::map_dfr(
    binary_m1_vars,
    function(v) {
      vars_needed <- c(
        bundle$indicator_vars_analysis,
        v,
        if (!is.na(weight_var)) weight_var else character(0)
      )

      dat_v <- df_measurement %>%
        filter(
          if_all(
            all_of(vars_needed),
            ~ !is.na(.x)
          )
        )

      if (is.na(weight_var)) {
        w_raw <- rep(1, nrow(dat_v))
      } else {
        w_raw <- suppressWarnings(
          as.numeric(dat_v[[weight_var]])
        )
      }

      valid <- is.finite(w_raw) & w_raw > 0
      dat_v <- dat_v[valid, , drop = FALSE]
      w_raw <- w_raw[valid]

      counts <- tibble(
        value = dat_v[[v]],
        weight = w_raw
      ) %>%
        filter(.data$value %in% c(0, 1)) %>%
        group_by(value) %>%
        summarise(
          n = n(),
          weight_sum = sum(weight),
          effective_n = effective_n(weight),
          .groups = "drop"
        ) %>%
        complete(
          value = c(0, 1),
          fill = list(
            n = 0L,
            weight_sum = 0,
            effective_n = 0
          )
        )

      total_weight <- sum(counts$weight_sum)

      counts <- counts %>%
        mutate(
          weighted_share = if (total_weight > 0) weight_sum / total_weight else 0
        )

      min_count <- min(counts$n)
      min_eff_n <- min(counts$effective_n)
      min_share <- min(counts$weighted_share)

      tibble(
        study = study,
        weight_mode = weight_mode,
        variable = v,
        variable_label = unname(term_labels[v]),
        n_screening = nrow(dat_v),
        min_category_count = min_count,
        min_category_effective_n = min_eff_n,
        min_category_weighted_share = min_share,
        both_categories_present = all(counts$n > 0),
        pass_count = min_count >= MIN_BINARY_COUNT,
        pass_effective_n =
          min_eff_n >= MIN_BINARY_EFFECTIVE_N,
        pass_weighted_share =
          min_share >= MIN_BINARY_WEIGHTED_SHARE,
        pass_all =
          all(counts$n > 0) &&
          min_count >= MIN_BINARY_COUNT &&
          min_eff_n >= MIN_BINARY_EFFECTIVE_N &&
          min_share >= MIN_BINARY_WEIGHTED_SHARE
      )
    }
  )
}

###############################################################################
## 8) MODULSPEZIFIKATIONEN ERZEUGEN
###############################################################################

make_module_specs <- function(active_m1_vars) {
  active_controls <- intersect(
    control_candidates,
    active_m1_vars
  )

  list(
    M0_generations = list(
      predictors = generation_vars,
      effects = generation_vars,
      controls = character(0)
    ),
    M1_sociodem = list(
      predictors = active_m1_vars,
      effects = active_m1_vars,
      controls = character(0)
    ),
    M2_involvement = list(
      predictors = unique(c(active_controls, m2_vars)),
      effects = m2_vars,
      controls = active_controls
    ),
    M3_system = list(
      predictors = unique(c(active_controls, m3_vars)),
      effects = m3_vars,
      controls = active_controls
    ),
    M4_policy = list(
      predictors = unique(c(active_controls, m4_vars)),
      effects = m4_vars,
      controls = active_controls
    ),
    M5_nativism = list(
      predictors = unique(c(active_controls, m5_vars)),
      effects = m5_vars,
      controls = active_controls
    )
  )
}

###############################################################################
## 9) CAPTION
###############################################################################

make_caption <- function(
    n,
    module,
    excluded_binary_vars
) {
  unit_line <- dplyr::case_when(
    module == "M0_generations" ~
      paste0(
        "Veränderungseinheit: Wechsel von der Referenzgeneration ",
        "Generation Z zur jeweils genannten Generation."
      ),
    module == "M1_sociodem" ~
      paste0(
        "Veränderungseinheiten: binäre Merkmale von der Referenzkategorie ",
        "zur genannten Kategorie; Alter +10 Jahre; Einkommensrang bis zu +0,2."
      ),
    module == "M4_policy" ~
      paste0(
        "Veränderungseinheiten: Links-Rechts-Selbsteinstufung +2 Punkte; ",
        "alle übrigen Merkmale +1 Skalenpunkt."
      ),
    TRUE ~
      "Veränderungseinheit: jeweils +1 Skalenpunkt."
  )

  exclusion_line <- if (
    module == "M1_sociodem" &&
    length(excluded_binary_vars) > 0
  ) {
    paste0(
      "",
      paste(
        unname(term_labels[excluded_binary_vars]),
        collapse = ", "
      ),
      "."
    )
  } else {
    NULL
  }

  paste(
    paste0(
      "Lesehilfe: Die Punkte zeigen, um wie viele Prozentpunkte sich die ",
      "erwartete Wahrscheinlichkeit des jeweiligen Profils im Durchschnitt verändert."
    ),
    paste0(
      "Die dicke Linie umfasst die mittleren 50 % der simulierten Effekte; ",
      "die dünne Linie umfasst 95 % der simulierten Effekte."
    ),
    paste0(
      "Verblasste Schätzungen umfassen im 95%-Intervall den Wert 0."
    ),
    unit_line,
    exclusion_line,
    paste0("N der Analyse: ", format_n(n)),
    sep = "\n"
  )
}

###############################################################################
## 10) DATEN LADEN UND SCREENING
###############################################################################

if (!file.exists(PATH_ANALYSIS)) {
  stop(
    "Analysedatensatz fehlt:\n",
    PATH_ANALYSIS,
    call. = FALSE
  )
}

df_all <- readRDS(PATH_ANALYSIS)

required_general <- c(
  "respondent_id",
  "election_study_id"
)

missing_general <- setdiff(
  required_general,
  names(df_all)
)

if (length(missing_general) > 0) {
  stop(
    "Zentrale Variablen fehlen: ",
    paste(missing_general, collapse = ", "),
    call. = FALSE
  )
}

cat("\n============================================================\n")
cat("VORAB-SCREENING BINÄRER M1-PRÄDIKTOREN\n")
cat("============================================================\n")

screening_results <- purrr::map_dfr(
  seq_len(nrow(RUN_CONFIG)),
  function(i) {
    study_i <- RUN_CONFIG$study[[i]]
    weight_i <- RUN_CONFIG$weight_mode[[i]]

    path_bundle_i <- file.path(
      DIR_BUNDLES,
      paste0(
        "twostep_measurement_bundle_",
        study_i,
        ".rds"
      )
    )

    if (!file.exists(path_bundle_i)) {
      stop(
        "Messmodell-Bundle fehlt: ",
        path_bundle_i,
        call. = FALSE
      )
    }

    bundle_i <- readRDS(path_bundle_i)

    screen_binary_one_run(
      df_all = df_all,
      study = study_i,
      weight_mode = weight_i,
      bundle = bundle_i
    )
  }
)

global_screening <- screening_results %>%
  group_by(variable, variable_label) %>%
  summarise(
    pass_all_configurations = all(pass_all),
    failed_configurations = paste(
      paste0(
        study[!pass_all],
        "/",
        weight_mode[!pass_all]
      ),
      collapse = " | "
    ),
    minimum_count = min(min_category_count),
    minimum_effective_n = min(min_category_effective_n),
    minimum_weighted_share =
      min(min_category_weighted_share),
    .groups = "drop"
  )

excluded_binary_vars <- global_screening %>%
  filter(!pass_all_configurations) %>%
  pull(variable)

active_m1_vars <- setdiff(
  m1_candidate_vars,
  excluded_binary_vars
)

# Die politische Modellreihe behält ihren einheitlichen Kontrollsatz.
module_specs <- make_module_specs(active_m1_vars)
# Deutschland behält die beobachtete Gruppe trotz ihres Anteils unter 2 %.
# Fallzahl und effektive Fallzahl werden auch dort in der Vorprüfung verlangt.
unemployment_by_study <- screening_results %>%
  filter(variable == "empl_unemployed") %>%
  mutate(include_for_run = pass_all |
    (study == "DEU_2021" & both_categories_present & pass_count & pass_effective_n)) %>%
  group_by(study) %>%
  summarise(include_unemployed = all(include_for_run), .groups = "drop")

write_csv(
  screening_results,
  file.path(
    DIR_GLOBAL,
    "00_binary_predictor_screening_by_run.csv"
  )
)

write_csv(
  global_screening,
  file.path(
    DIR_GLOBAL,
    "01_binary_predictor_screening_global.csv"
  )
)

cat(
  "Ausgeschlossene binäre Prädiktoren: ",
  ifelse(
    length(excluded_binary_vars) == 0,
    "keine",
    paste(excluded_binary_vars, collapse = ", ")
  ),
  "\n",
  sep = ""
)

###############################################################################
## 11) EIN TWO-STEP-MODELL SCHÄTZEN
###############################################################################

run_twostep_model <- function(
    study,
    weight_mode,
    module
) {
  study_value <- as.character(study)
  weight_mode_value <- as.character(weight_mode)
  module_value <- as.character(module)

  cat("\n============================================================\n")
  cat(
    "Two-Step: ",
    study_value,
    " | ",
    weight_mode_value,
    " | ",
    module_value,
    "\n",
    sep = ""
  )
  cat("============================================================\n")

  spec <- module_specs[[module_value]]
  excluded_for_model <- excluded_binary_vars
  exclude_unemployed_cases <- FALSE
  if (module_value == "M1_sociodem") {
    include_unemployed <- unemployment_by_study$include_unemployed[
      match(study_value, unemployment_by_study$study)
    ]
    if (isTRUE(include_unemployed)) {
      excluded_for_model <- setdiff(excluded_for_model, "empl_unemployed")
    } else {
      excluded_for_model <- union(excluded_for_model, "empl_unemployed")
      exclude_unemployed_cases <- TRUE
    }
    spec$predictors <- setdiff(m1_candidate_vars, excluded_for_model)
    spec$effects <- spec$predictors
  }

  if (is.null(spec)) {
    stop(
      "Keine Modulspezifikation für ",
      module_value,
      call. = FALSE
    )
  }

  predictors <- spec$predictors
  effect_terms <- spec$effects
  controls <- spec$controls

  reference_class <- unname(
    REFERENCE_CLASS[[study_value]]
  )

  labels_study <- class_labels[[study_value]]

  path_bundle <- file.path(
    DIR_BUNDLES,
    paste0(
      "twostep_measurement_bundle_",
      study_value,
      ".rds"
    )
  )

  bundle <- readRDS(path_bundle)

  classes <- bundle$classes
  nonref_classes <- setdiff(
    seq_len(classes),
    reference_class
  )
  indicator_vars <- bundle$indicator_vars_analysis

  weight_var <- unname(
    weight_map[[weight_mode_value]]
  )

  required_vars <- unique(c(
    "respondent_id",
    "election_study_id",
    indicator_vars,
    predictors,
    if (exclude_unemployed_cases) "empl_unemployed",
    if (!is.na(weight_var)) {
      weight_var
    } else {
      character(0)
    }
  ))

  missing_vars <- setdiff(
    required_vars,
    names(df_all)
  )

  if (length(missing_vars) > 0) {
    stop(
      "Im Analysedatensatz fehlen Variablen für ",
      study_value,
      " / ",
      module_value,
      ": ",
      paste(missing_vars, collapse = ", "),
      call. = FALSE
    )
  }

  df_country <- df_all %>%
    filter(
      .data$election_study_id == study_value
    )

  measurement_ids <- as.character(
    bundle$respondent_ids_step1
  )

  match_index <- match(
    measurement_ids,
    as.character(df_country$respondent_id)
  )

  if (anyNA(match_index)) {
    stop(
      "Mindestens eine Messmodell-ID fehlt im Analysedatensatz.",
      call. = FALSE
    )
  }

  df_measurement_order <- df_country[
    match_index,
    ,
    drop = FALSE
  ]

  df_model <- df_measurement_order %>%
    filter(
      if_all(
        all_of(c(indicator_vars, predictors)),
        ~ !is.na(.x)
      )
    )

  # Nur ausdrücklich als arbeitslos erfasste Personen ausschließen. In AUT
  # wurde Arbeitslosigkeit nicht separat erhoben; dort trifft das auf 0 Fälle zu.
  if (exclude_unemployed_cases) {
    df_model <- filter(df_model, .data$empl_unemployed == 0)
  }

  if (nrow(df_model) == 0) {
    stop(
      "Keine vollständigen Fälle für ",
      study_value,
      " / ",
      module_value,
      call. = FALSE
    )
  }

  if (is.na(weight_var)) {
    weights_raw <- rep(
      1,
      nrow(df_model)
    )
  } else {
    weights_raw <- suppressWarnings(
      as.numeric(df_model[[weight_var]])
    )
  }

  valid_weight <- is.finite(weights_raw) &
    weights_raw > 0

  if (!all(valid_weight)) {
    df_model <- df_model[
      valid_weight,
      ,
      drop = FALSE
    ]
    weights_raw <- weights_raw[valid_weight]
  }

  weights <- weights_raw / mean(weights_raw)

  age_mean <- if (
    "age_clean" %in% predictors
  ) {
    weighted.mean(
      df_model$age_clean,
      w = weights
    )
  } else {
    0
  }

  income_mean <- if (
    "hh_income_rank" %in% predictors
  ) {
    weighted.mean(
      df_model$hh_income_rank,
      w = weights
    )
  } else {
    0
  }

  x <- make_design_matrix(
    data = df_model,
    predictors = predictors,
    age_mean = age_mean,
    income_mean = income_mean
  )

  design_rank <- qr(x)$rank

  if (design_rank < ncol(x)) {
    stop(
      "Designmatrix ist nicht vollrangig: Rang ",
      design_rank,
      " von ",
      ncol(x),
      ".",
      call. = FALSE
    )
  }

  y <- as.matrix(
    df_model[, indicator_vars, drop = FALSE]
  )
  storage.mode(y) <- "double"

  log_density <- make_log_densities(
    y = y,
    means = bundle$means,
    sigma = bundle$covariance
  )

  p <- ncol(x)

  penalty_mask <- rep(
    colnames(x) != "(Intercept)",
    times = length(nonref_classes)
  )

  objective <- make_objective(
    x = x,
    log_density = log_density,
    weights = weights,
    classes = classes,
    reference_class = reference_class,
    penalty_mask = penalty_mask,
    ridge_sd = RIDGE_SD
  )

  beta_start <- matrix(
    0,
    nrow = p,
    ncol = length(nonref_classes)
  )

  for (j in seq_along(nonref_classes)) {
    k <- nonref_classes[[j]]

    beta_start[1, j] <- log(
      bundle$mixing_proportions_step1[k] /
        bundle$mixing_proportions_step1[
          reference_class
        ]
    )
  }

  par_start <- as.vector(beta_start)

  fit_initial <- optim(
    par = par_start,
    fn = function(par) {
      objective(par, gradient = FALSE)
    },
    gr = function(par) {
      objective(par, gradient = TRUE)
    },
    method = "BFGS",
    control = list(
      maxit = MAXIT,
      reltol = 1e-10,
      trace = 0
    )
  )

  fit_refined <- optim(
    par = fit_initial$par,
    fn = function(par) {
      objective(par, gradient = FALSE)
    },
    gr = function(par) {
      objective(par, gradient = TRUE)
    },
    method = "BFGS",
    control = list(
      maxit = MAXIT,
      reltol = 1e-12,
      trace = 0
    )
  )

  par_hat <- fit_refined$par
  gradient_hat <- objective(
    par_hat,
    gradient = TRUE
  )
  max_abs_gradient <- max(
    abs(gradient_hat)
  )

  hessian_nll <- optimHess(
    par = par_hat,
    fn = function(par) {
      objective(par, gradient = FALSE)
    },
    gr = function(par) {
      objective(par, gradient = TRUE)
    }
  )

  hessian_symmetric <- (
    hessian_nll + t(hessian_nll)
  ) / 2

  hessian_eigenvalues <- eigen(
    hessian_symmetric,
    symmetric = TRUE,
    only.values = TRUE
  )$values

  hessian_tolerance <- max(
    abs(hessian_eigenvalues)
  ) * 1e-8

  hessian_rank <- sum(
    hessian_eigenvalues >
      hessian_tolerance
  )

  hessian_full_rank <- (
    hessian_rank ==
      nrow(hessian_symmetric)
  )

  vcov_model <- safe_inverse(
    hessian_symmetric,
    "Hesse-Matrix"
  )

  beta_hat_all <- unpack_beta(
    par = par_hat,
    p = p,
    classes = classes,
    reference_class = reference_class
  )

  eta_nonref <- x %*%
    beta_hat_all[
      ,
      nonref_classes,
      drop = FALSE
    ]

  pi_struct_hat <- softmax_reference(
    eta_nonref = eta_nonref,
    classes = classes,
    reference_class = reference_class
  )

  log_joint_hat <- log(
    pmax(
      pi_struct_hat,
      .Machine$double.xmin
    )
  ) + log_density

  log_mix_hat <- log_sum_exp_rows(
    log_joint_hat
  )

  responsibilities_hat <- exp(
    log_joint_hat - log_mix_hat
  )

  # Pro Profil ein gewichteter Scorevektor je Person, in derselben
  # Parameterreihenfolge wie die Koeffizienten. Ridge ist deterministisch.
  # Kleine Rundungsdifferenzen in der Kovarianzmatrix können bei der
  # Eigenzerlegung die Vorzeichen der Simulationsachsen wechseln. Für die
  # neu spezifizierten M1-Läufe die Rechenreihenfolge ihrer Vergleichsrechnung,
  # für alle übrigen Fits die bisherige Rechenreihenfolge beibehalten.
  revised_employment_model <- module_value == "M1_sociodem" &&
    study_value %in% c("DEU_2021", "GRC_2019")
  score_matrix <- do.call(cbind, lapply(nonref_classes, function(k) {
    score <- responsibilities_hat[, k] - pi_struct_hat[, k]
    if (revised_employment_model) x * (weights * score) else (weights * x) * score
  }))

  bread <- vcov_model
  meat <- crossprod(score_matrix)

  n_obs <- nrow(x)
  n_par <- length(par_hat)
  hc1_factor <- n_obs /
    max(n_obs - n_par, 1)

  vcov_robust <- bread %*%
    (hc1_factor * meat) %*%
    bread

  vcov_robust <- (
    vcov_robust + t(vcov_robust)
  ) / 2

  ###########################################################################
  ## Koeffiziententabelle
  ###########################################################################

  parameter_names <- character(0)

  for (k in nonref_classes) {
    parameter_names <- c(
      parameter_names,
      paste0(
        colnames(x),
        " :: ",
        labels_study[[as.character(k)]],
        " vs. ",
        labels_study[[
          as.character(reference_class)
        ]]
      )
    )
  }

  se_model <- sqrt(
    pmax(diag(vcov_model), 0)
  )
  se_robust <- sqrt(
    pmax(diag(vcov_robust), 0)
  )

  coef_table <- tibble(
    study = study_value,
    module = module_value,
    weight_mode = weight_mode_value,
    parameter = parameter_names,
    estimate = par_hat,
    se_model = se_model,
    conf_low_model =
      par_hat - 1.96 * se_model,
    conf_high_model =
      par_hat + 1.96 * se_model,
    se_robust = se_robust,
    conf_low_robust =
      par_hat - 1.96 * se_robust,
    conf_high_robust =
      par_hat + 1.96 * se_robust
  )

  ###########################################################################
  ## Durchschnittliche Profilprävalenzen
  ###########################################################################

  predicted_probs <- predict_class_probabilities(
    par = par_hat,
    newdata = df_model,
    predictors = predictors,
    age_mean = age_mean,
    income_mean = income_mean,
    classes = classes,
    reference_class = reference_class,
    design_columns = colnames(x)
  )

  profile_prevalence <- tibble(
    study = study_value,
    module = module_value,
    weight_mode = weight_mode_value,
    class = seq_len(classes),
    profile = unname(
      labels_study[
        as.character(seq_len(classes))
      ]
    ),
    step1_mixing_proportion =
      bundle$mixing_proportions_step1,
    average_structural_probability =
      weighted_colmeans(
        predicted_probs,
        weights
      ),
    average_updated_responsibility =
      weighted_colmeans(
        responsibilities_hat,
        weights
      )
  )

  ###########################################################################
  ## Substantive Wahrscheinlichkeitsveränderungen
  ###########################################################################

  set.seed(
    SEED +
      match(
        study_value,
        names(class_labels)
      ) * 10000L +
      match(
        weight_mode_value,
        names(weight_map)
      ) * 100L +
      match(
        module_value,
        MODULE_ORDER
      )
  )

  vcov_for_draws <- make_psd(
    vcov_robust
  )

  parameter_draws <- MASS::mvrnorm(
    n = N_SIM_DRAWS,
    mu = par_hat,
    Sigma = vcov_for_draws
  )

  change_point_list <- list()
  change_draw_list <- list()

  for (term in effect_terms) {
    cat(
      "  Effekt: ",
      term,
      "\n",
      sep = ""
    )

    cf <- make_counterfactual_pair(
      data = df_model,
      term = term,
      active_predictors = predictors
    )

    # Die Gegenfakten bleiben bei allen 2.000 Parameterziehungen dieselben.
    x_low <- make_design_matrix(cf$low, predictors, age_mean, income_mean, colnames(x))
    x_high <- make_design_matrix(cf$high, predictors, age_mean, income_mean, colnames(x))

    average_change <- function(parameters) {
      beta <- unpack_beta(parameters, ncol(x), classes, reference_class)
      probability <- function(design) {
        eta <- design %*% beta
        exp_eta <- exp(eta - matrixStats::rowMaxs(eta))
        exp_eta / rowSums(exp_eta)
      }
      weighted_colmeans(probability(x_high) - probability(x_low), weights)
    }
    change_hat <- average_change(par_hat)

    change_point_list[[term]] <- tibble(
      term = term,
      class = seq_len(classes),
      profile = unname(
        labels_study[
          as.character(seq_len(classes))
        ]
      ),
      estimate = change_hat
    )

    draw_changes <- t(vapply(
      seq_len(N_SIM_DRAWS),
      function(i) average_change(parameter_draws[i, ]),
      numeric(classes)
    ))

    change_draw_list[[term]] <-
      as_tibble(draw_changes) %>%
      setNames(
        paste0(
          "class_",
          seq_len(classes)
        )
      ) %>%
      mutate(
        draw = row_number(),
        term = term
      ) %>%
      pivot_longer(
        cols = starts_with("class_"),
        names_to = "class",
        values_to = "change"
      ) %>%
      mutate(
        class = as.integer(
          str_remove(
            .data$class,
            "class_"
          )
        ),
        profile = unname(
          labels_study[
            as.character(.data$class)
          ]
        )
      )
  }

  change_point <- bind_rows(
    change_point_list
  )

  change_draws <- bind_rows(
    change_draw_list
  )

  change_summary <- change_draws %>%
    group_by(
      term,
      class,
      profile
    ) %>%
    summarise(
      conf_low_95 =
        quantile(change, 0.025),
      conf_low_50 =
        quantile(change, 0.25),
      median = median(change),
      conf_high_50 =
        quantile(change, 0.75),
      conf_high_95 =
        quantile(change, 0.975),
      probability_positive =
        mean(change > 0),
      probability_negative =
        mean(change < 0),
      .groups = "drop"
    ) %>%
    left_join(
      change_point,
      by = c(
        "term",
        "class",
        "profile"
      )
    ) %>%
    mutate(
      study = study_value,
      country_label =
        country_labels[[study_value]],
      module = module_value,
      module_label =
        module_labels[[module_value]],
      weight_mode = weight_mode_value,
      weight_label =
        weight_labels[[weight_mode_value]],
      term_label =
        unname(term_labels[term]),
      clear_95 =
        conf_low_95 > 0 |
        conf_high_95 < 0,
      n = nrow(df_model)
    )

  sum_check <- change_summary %>%
    group_by(term, term_label) %>%
    summarise(
      sum_estimate = sum(estimate),
      maximum_absolute_effect =
        max(abs(estimate)),
      relative_deviation =
        abs(sum_estimate) /
        pmax(
          maximum_absolute_effect,
          1e-12
        ),
      .groups = "drop"
    ) %>%
    mutate(
      study = study_value,
      module = module_value,
      weight_mode = weight_mode_value
    )

  ###########################################################################
  ## Diagnose
  ###########################################################################

  fit_diagnostics <- tibble(
    study = study_value,
    module = module_value,
    weight_mode = weight_mode_value,
    weight_variable = ifelse(
      is.na(weight_var),
      "none",
      weight_var
    ),
    n = nrow(df_model),
    effective_weighted_n =
      effective_n(weights_raw),
    parameters = length(par_hat),
    predictors = length(predictors),
    effects_reported = length(effect_terms),
    controls = paste(
      controls,
      collapse = " | "
    ),
    active_predictors = paste(
      spec$predictors,
      collapse = " | "
    ),
    excluded_binary_variables = paste(
      excluded_for_model,
      collapse = " | "
    ),
    reference_class = reference_class,
    reference_profile =
      labels_study[[
        as.character(reference_class)
      ]],
    ridge_sd = RIDGE_SD,
    ridge_slopes_penalized =
      sum(penalty_mask),
    convergence_code_initial =
      fit_initial$convergence,
    convergence_code_refined =
      fit_refined$convergence,
    optimizer_message_initial =
      fit_initial$message %||% "",
    optimizer_message_refined =
      fit_refined$message %||% "",
    penalized_log_likelihood =
      -fit_refined$value,
    maximum_absolute_gradient =
      max_abs_gradient,
    gradient_status =
      gradient_status(max_abs_gradient),
    design_rank = design_rank,
    design_dimension = ncol(x),
    design_full_rank =
      design_rank == ncol(x),
    hessian_minimum_eigenvalue =
      min(hessian_eigenvalues),
    hessian_maximum_eigenvalue =
      max(hessian_eigenvalues),
    hessian_rank = hessian_rank,
    hessian_dimension =
      length(hessian_eigenvalues),
    hessian_full_rank =
      hessian_full_rank,
    hessian_positive_definite =
      all(hessian_eigenvalues > 0),
    weight_min = min(weights_raw),
    weight_max = max(weights_raw),
    weight_mean_raw =
      mean(weights_raw),
    weight_mean_normalized =
      mean(weights),
    maximum_probability_sum_deviation =
      max(
        abs(
          rowSums(predicted_probs) - 1
        )
      ),
    maximum_change_sum_deviation =
      max(abs(sum_check$sum_estimate))
  )

  ###########################################################################
  ## Outputordner und Dateien
  ###########################################################################

  dir_model <- file.path(
    DIR_OUT_ROOT,
    study_value,
    weight_mode_value,
    module_value
  )

  dirs <- list(
    results = file.path(
      dir_model,
      "results"
    ),
    tables = file.path(
      dir_model,
      "tables"
    ),
    plots = file.path(
      dir_model,
      "plots"
    ),
    objects = file.path(
      dir_model,
      "objects"
    )
  )

  purrr::walk(
    dirs,
    dir.create,
    recursive = TRUE,
    showWarnings = FALSE
  )

  write_csv(
    coef_table,
    file.path(
      dirs$tables,
      "twostep_multinomial_coefficients.csv"
    )
  )

  write_csv(
    profile_prevalence,
    file.path(
      dirs$results,
      "profile_prevalence_comparison.csv"
    )
  )

  write_csv(
    change_summary,
    file.path(
      dirs$results,
      "average_profile_probability_changes.csv"
    )
  )

  write_csv(
    sum_check,
    file.path(
      dirs$tables,
      "probability_change_sum_to_zero_check.csv"
    )
  )

  write_csv(
    fit_diagnostics,
    file.path(
      dirs$tables,
      "twostep_fit_diagnostics.csv"
    )
  )

  ###########################################################################
  ## Abbildungen
  ###########################################################################

  # Die Modellschätzung erzeugt bewusst keine Abbildungen.
  # Alle Einzel- und kombinierten Plots werden aus den gespeicherten
  # globalen CSV-Ergebnissen mit
  # 05_02_plot_twostep_all_modules_all_cases_v2_overwrite_existing_outputs.R erstellt.

  ###########################################################################
  ## Fit-Objekt
  ###########################################################################

  fit_object <- list(
    study = study_value,
    module = module_value,
    weight_mode = weight_mode_value,
    reference_class = reference_class,
    class_labels = labels_study,
    indicator_vars = indicator_vars,
    predictors = predictors,
    effect_terms = effect_terms,
    controls = controls,
    excluded_binary_variables =
      excluded_for_model,
    screening_thresholds = list(
      minimum_count =
        MIN_BINARY_COUNT,
      minimum_effective_n =
        MIN_BINARY_EFFECTIVE_N,
      minimum_weighted_share =
        MIN_BINARY_WEIGHTED_SHARE
    ),
    ridge_sd = RIDGE_SD,
    penalty_mask = penalty_mask,
    design_columns = colnames(x),
    age_mean = age_mean,
    income_mean = income_mean,
    coefficients = par_hat,
    vcov_model = vcov_model,
    vcov_robust = vcov_robust,
    hessian_nll = hessian_nll,
    convergence = fit_diagnostics,
    profile_prevalence =
      profile_prevalence,
    average_changes =
      change_summary,
    measurement_bundle_path =
      path_bundle
  )

  saveRDS(
    fit_object,
    file.path(
      dirs$objects,
      paste0(
        "twostep_fit_",
        study_value,
        "_",
        module_value,
        ".rds"
      )
    )
  )

  cat(
    "✓ abgeschlossen | N = ",
    nrow(df_model),
    " | max|Gradient| = ",
    signif(max_abs_gradient, 4),
    " | Gradient: ",
    gradient_status(max_abs_gradient),
    " | Hessianrang: ",
    hessian_rank,
    "/",
    length(hessian_eigenvalues),
    "\n",
    sep = ""
  )

  list(
    diagnostics = fit_diagnostics,
    coefficients = coef_table,
    changes = change_summary,
    sum_check = sum_check,
    prevalence = profile_prevalence
  )
}

###############################################################################
## 12) ALLE MODELLE AUSFÜHREN
###############################################################################

run_grid <- tidyr::crossing(
  RUN_CONFIG,
  module = MODULE_ORDER
) %>%
  # Das Screening oben und die Seed-Indizes beziehen sich weiterhin auf die
  # ursprüngliche Konfiguration. Hier beginnen die 15 berichteten Fits.
  filter(weight_mode == "demographic_weighted", module != "M0_generations") %>%
  arrange(
    match(study, c(
      "AUT_2017",
      "DEU_2021",
      "GRC_2019"
    )),
    match(
      weight_mode,
      names(weight_map)
    ),
    match(
      module,
      MODULE_ORDER
    )
  )

write_csv(
  run_grid,
  file.path(
    DIR_GLOBAL,
    "02_model_run_grid.csv"
  )
)

all_results <- vector(
  "list",
  nrow(run_grid)
)

failed_models <- list()

for (run_i in seq_len(nrow(run_grid))) {
  result_i <- tryCatch(
    run_twostep_model(
      study = run_grid$study[[run_i]],
      weight_mode =
        run_grid$weight_mode[[run_i]],
      module =
        run_grid$module[[run_i]]
    ),
    error = function(e) {
      failed_models[[length(failed_models) + 1L]] <<-
        tibble(
          study = run_grid$study[[run_i]],
          weight_mode =
            run_grid$weight_mode[[run_i]],
          module =
            run_grid$module[[run_i]],
          error_message =
            conditionMessage(e)
        )

      message(
        "FEHLER: ",
        run_grid$study[[run_i]],
        " | ",
        run_grid$weight_mode[[run_i]],
        " | ",
        run_grid$module[[run_i]],
        " | ",
        conditionMessage(e)
      )

      NULL
    }
  )

  all_results[run_i] <- list(result_i)
}

successful_results <- purrr::compact(
  all_results
)

if (length(successful_results) == 0) {
  stop(
    "Kein Modell wurde erfolgreich geschätzt.",
    call. = FALSE
  )
}

###############################################################################
## 13) GLOBALE OUTPUTS
###############################################################################

diagnostics_all <- bind_rows(
  purrr::map(
    successful_results,
    "diagnostics"
  )
)

coefficients_all <- bind_rows(
  purrr::map(
    successful_results,
    "coefficients"
  )
)

changes_all <- bind_rows(
  purrr::map(
    successful_results,
    "changes"
  )
)

sum_checks_all <- bind_rows(
  purrr::map(
    successful_results,
    "sum_check"
  )
)

prevalence_all <- bind_rows(
  purrr::map(
    successful_results,
    "prevalence"
  )
)

failed_models_df <- bind_rows(
  failed_models
)

write_csv(
  diagnostics_all,
  file.path(
    DIR_GLOBAL,
    "10_all_fit_diagnostics.csv"
  )
)

write_csv(
  coefficients_all,
  file.path(
    DIR_GLOBAL,
    "11_all_multinomial_coefficients.csv"
  )
)

write_csv(
  changes_all,
  file.path(
    DIR_GLOBAL,
    "12_all_average_profile_probability_changes.csv"
  )
)

write_csv(
  sum_checks_all,
  file.path(
    DIR_GLOBAL,
    "13_all_probability_change_sum_checks.csv"
  )
)

write_csv(
  prevalence_all,
  file.path(
    DIR_GLOBAL,
    "14_all_profile_prevalence_comparison.csv"
  )
)

write_csv(
  failed_models_df,
  file.path(
    DIR_GLOBAL,
    "15_failed_models.csv"
  )
)

###############################################################################
## 14) HINWEIS ZUR PLOTERSTELLUNG
###############################################################################

cat(
  "\nDie Modellschätzung ist abgeschlossen. ",
  "Abbildungen werden mit ",
  "Abschnitt rq3-08 erzeugt.\n",
  sep = ""
)

###############################################################################
## 15) MODELLÜBERSICHT
###############################################################################

model_overview <- diagnostics_all %>%
  dplyr::mutate(
    model_success = TRUE,
    numerical_status = dplyr::case_when(
      convergence_code_refined != 0 ~
        "Optimierung prüfen",
      !design_full_rank ~
        "Designmatrix prüfen",
      !hessian_full_rank ~
        "Hesse-Matrix prüfen",
      gradient_status == "prüfen" ~
        "Gradient prüfen",
      TRUE ~
        "numerisch akzeptabel"
    )
  ) %>%
  dplyr::select(
    study,
    module,
    weight_mode,
    n,
    effective_weighted_n,
    parameters,
    predictors,
    convergence_code_refined,
    maximum_absolute_gradient,
    gradient_status,
    design_full_rank,
    hessian_full_rank,
    hessian_positive_definite,
    maximum_probability_sum_deviation,
    maximum_change_sum_deviation,
    numerical_status
  )

write_csv(
  model_overview,
  file.path(
    DIR_GLOBAL,
    "16_model_overview.csv"
  )
)

###############################################################################
## 16) KONSOLENAUSGABE
###############################################################################

cat("\n============================================================\n")
cat("HAUPTANALYSE ABGESCHLOSSEN\n")
cat("============================================================\n\n")

print(
  model_overview,
  n = Inf,
  width = Inf
)

cat(
  "\nErfolgreiche Modelle: ",
  nrow(model_overview),
  " von ",
  nrow(run_grid),
  "\n",
  sep = ""
)

cat(
  "Fehlgeschlagene Modelle: ",
  nrow(failed_models_df),
  "\n",
  sep = ""
)

if (nrow(failed_models_df) > 0) {
  print(
    failed_models_df,
    n = Inf,
    width = Inf
  )
}

cat(
  "\nGlobale Outputs:\n",
  DIR_GLOBAL,
  "\n",
  sep = ""
)

cat(
  "\nHauptanalyse vollständig beendet.\n"
)
# @ende

# rq3-08  Soziodemografie und Einstellungen – Abbildungen ----
# @schritt rq3-08
source(if (file.exists("analysis/_activate_manuscript_exports.R")) "analysis/_activate_manuscript_exports.R" else "_activate_manuscript_exports.R")

###############################################################################
## DISS_2026 — 05_02_PLOT_TWOSTEP_ALL_MODULES_ALL_CASES_v1.R
##
## Reine Ploterstellung für die Ergebnisse aus
## 05_01_twostep_all_modules_models_all_cases_v2.R.
##
## Dieses Skript schätzt keine Modelle. Es liest die globalen CSV-Ergebnisse
## ein und erzeugt:
##   - Einzelplots je Land, Gewichtung und Modul
##   - kombinierte Plots der politischen Module
##
## Ausgaben: PNG und PDF.
###############################################################################

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(stringr)
  library(tibble)
  library(ggplot2)
  library(scales)
  library(here)
})

# Das Layout liest vor dem ersten Export Fontmetriken vom aktiven Gerät.
if (!interactive() && grDevices::dev.cur() == 1L) grDevices::pdf(file = NULL)

VERSION_MODELS <- "05_01_TWOSTEP_ALL_MODULES_MODELS_ALL_CASES_v2"
VERSION_PLOTS <- "05_02_PLOT_TWOSTEP_ALL_MODULES_ALL_CASES_v1"
CH09_FULL_PAGE_ONLY <- identical(Sys.getenv("DISS_CH09_FULL_PAGE_ONLY"), "true")
MODEL_SUBTITLE <- "Fixed-Parameter-Two-Step-Verfahren | gemeinsam modellierte Profilwahrscheinlichkeiten"

DIR_MODEL_ROOT <- here(
  "outputs", "models", "twostep_covariates",
  VERSION_MODELS
)

DIR_GLOBAL <- file.path(
  DIR_MODEL_ROOT,
  "global_outputs"
)

DIR_PLOTS <- here(
  "outputs", "plots",
  VERSION_PLOTS
)

dir.create(
  DIR_PLOTS,
  recursive = TRUE,
  showWarnings = FALSE
)

PATH_CHANGES <- file.path(
  DIR_GLOBAL,
  "12_all_average_profile_probability_changes.csv"
)

PATH_DIAGNOSTICS <- file.path(
  DIR_GLOBAL,
  "10_all_fit_diagnostics.csv"
)

required_files <- c(PATH_CHANGES, PATH_DIAGNOSTICS)

missing_files <- required_files[
  !file.exists(required_files)
]

if (length(missing_files) > 0) {
  stop(
    paste0(
      "Folgende Modellergebnisse fehlen:\n",
      paste(missing_files, collapse = "\n"),
      "\nBitte zuerst das 05_01-Berechnungsskript ausführen."
    ),
    call. = FALSE
  )
}

changes_all <- readr::read_csv(
  PATH_CHANGES,
  show_col_types = FALSE
)

diagnostics_all <- readr::read_csv(
  PATH_DIAGNOSTICS,
  show_col_types = FALSE
)

RUN_CONFIG <- tibble::tribble(
  ~study,     ~weight_mode,
  "AUT_2017", "unweighted",
  "AUT_2017", "demographic_weighted",
  "AUT_2017", "political_weighted",
  "DEU_2021", "unweighted",
  "DEU_2021", "demographic_weighted",
  "GRC_2019", "unweighted",
  "GRC_2019", "demographic_weighted"
)

MODULE_ORDER <- c(
  "M0_generations",
  "M1_sociodem",
  "M2_involvement",
  "M3_system",
  "M4_policy",
  "M5_nativism"
)

COMBINED_MODULE_SETS <- list(
  involvement_system = c(
    "M2_involvement",
    "M3_system"
  ),
  policy_nativism = c(
    "M4_policy",
    "M5_nativism"
  ),
  all_political = c(
    "M2_involvement",
    "M3_system",
    "M4_policy",
    "M5_nativism"
  )
)

combined_module_titles <- c(
  involvement_system =
    "Politische Involviertheit und Einstellungen zum politischen System",
  policy_nativism =
    "Politische Positionen und migrationsbezogene Einstellungen",
  all_political =
    "Politische Einstellungen und Orientierungen"
)

country_labels <- c(
  AUT_2017 = "Österreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

module_labels <- c(
  M0_generations = "M0: Generationenzugehörigkeit",
  M1_sociodem = "M1: Soziodemographische Merkmale",
  M2_involvement = "M2: Politische Involviertheit",
  M3_system = "M3: Einstellungen zum politischen System",
  M4_policy = "M4: Politische Positionen",
  M5_nativism = "M5: Migrationsbezogene Einstellungen"
)

weight_labels <- c(
  unweighted = "ungewichtet",
  demographic_weighted = "demographisch gewichtet",
  political_weighted = "politisch gewichtet"
)

class_labels <- list(
  AUT_2017 = c(
    "1" = "exklusionistisch und anti-elitär geneigte Grauzone",
    "2" = "anti-anti-elitäre Minimalpragmatiker",
    "3" = "anti-exklusionistische Minimalpragmatiker",
    "4" = "anti-elitäre und exklusionistische Minimalpragmatiker"
  ),
  DEU_2021 = c(
    "1" = "anti-populistische Pragmatiker",
    "2" = "exklusionistisch neigende Populisten",
    "3" = "pragmatisch geneigte Grauzone"
  ),
  GRC_2019 = c(
    "1" = "Pragmatisten",
    "2" = "populistisch geneigte Grauzone",
    "3" = "exklusionistisch geneigte und anti-pragmatische Populisten"
  )
)

profile_colors <- c(
  "exklusionistisch und anti-elitär geneigte Grauzone" = "#999999",
  "anti-anti-elitäre Minimalpragmatiker" = "#56B4E9",
  "anti-exklusionistische Minimalpragmatiker" = "#0072B2",
  "anti-elitäre und exklusionistische Minimalpragmatiker" = "#E69F00",
  "anti-populistische Pragmatiker" = "#009E73",
  "exklusionistisch neigende Populisten" = "#D55E00",
  "pragmatisch geneigte Grauzone" = "#999999",
  "Pragmatisten" = "#009E73",
  "populistisch geneigte Grauzone" = "#999999",
  "exklusionistisch geneigte und anti-pragmatische Populisten" = "#E69F00"
)

term_labels <- c(
  gen_greatest = "Generation: Greatest Generation",
  gen_silent = "Generation: Silent Generation",
  gen_baby_boomers = "Generation: Babyboomer",
  gen_x = "Generation: Generation X",
  gen_y = "Generation: Generation Y",
  gender_female = "Geschlecht: weiblich",
  age_clean = "Alter",
  education_recodedHigh = "Bildung: hoch",
  education_recodedLow = "Bildung: niedrig",
  hh_income_rank = "Haushaltseinkommen",
  rural_suburbs = "Wohnort: Vorort",
  rural_smallmid = "Wohnort: Klein-/Mittelstadt",
  rural_largecity = "Wohnort: Großstadt",
  empl_unemployed = "Erwerbsstatus: arbeitslos",
  empl_student = "Erwerbsstatus: Ausbildung/Studium",
  empl_out_lf = "Erwerbsstatus: außerhalb des Arbeitsmarkts",
  pol_interest_rev = "Politisches Interesse",
  pol_media_follow_rev = "Verfolgung politischer Nachrichten",
  internal_efficacy_rev = "Interne politische Wirksamkeit",
  satisfaction_democracy_rev = "Zufriedenheit mit der Demokratie",
  strong_leader_rules_rev = "Zustimmung zu einem starken Führer",
  gov_performance_overall_rev = "Bewertung der Regierungsleistung",
  left_right_clean = "Links-Rechts-Selbsteinstufung",
  gov_decrease_income_diff_rev = "Staat soll Einkommensunterschiede verringern",
  immig_good_econ_rev = "Zuwanderung ist gut für die Wirtschaft",
  economy_state_rev = "Bewertung der wirtschaftlichen Lage",
  immig_increase_crime_rev = "Zuwanderung erhöht Kriminalität",
  grandparents_born_rev = "Einheimische Abstammung",
  speak_language_rev = "Beherrschung der Landessprache"
)

module_effect_order <- list(
  M0_generations = c(
    "gen_greatest",
    "gen_silent",
    "gen_baby_boomers",
    "gen_x",
    "gen_y"
  ),
  M1_sociodem = c(
    "gender_female",
    "age_clean",
    "education_recodedHigh",
    "education_recodedLow",
    "hh_income_rank",
    "rural_suburbs",
    "rural_smallmid",
    "rural_largecity",
    "empl_unemployed",
    "empl_student",
    "empl_out_lf"
  ),
  M2_involvement = c(
    "pol_interest_rev",
    "pol_media_follow_rev",
    "internal_efficacy_rev"
  ),
  M3_system = c(
    "satisfaction_democracy_rev",
    "strong_leader_rules_rev",
    "gov_performance_overall_rev"
  ),
  M4_policy = c(
    "left_right_clean",
    "gov_decrease_income_diff_rev",
    "immig_good_econ_rev",
    "economy_state_rev"
  ),
  M5_nativism = c(
    "immig_increase_crime_rev",
    "grandparents_born_rev",
    "speak_language_rev"
  )
)

format_n <- function(x) {
  scales::number(
    x,
    accuracy = 1,
    big.mark = ".",
    decimal.mark = ","
  )
}

format_control_variables <- function(controls_string) {
  controls <- stringr::str_split(
    controls_string,
    "\\s*\\|\\s*"
  )[[1]]

  controls <- controls[
    !is.na(controls) &
      nzchar(controls)
  ]

  if (length(controls) == 0) {
    return("keine")
  }

  labels <- unname(
    term_labels[
      controls
    ]
  )

  labels[is.na(labels)] <- controls[is.na(labels)]

  paste(
    labels,
    collapse = ", "
  )
}

make_caption <- function(
    n,
    module,
    study
) {
  unit_line <- dplyr::case_when(
    module == "M0_generations" ~
      "Veränderungseinheiten: von der Referenzgeneration zur jeweils genannten Generation.",
    module == "M1_sociodem" ~
      paste0(
        "Veränderungseinheiten: binäre Merkmale von der Referenzkategorie ",
        "zur genannten Kategorie; Alter +10 Jahre; Haushaltseinkommen bis zu +0,2."
      ),
    module == "M4_policy" ~
      paste0(
        "Veränderungseinheiten: Links-Rechts-Selbsteinstufung +2 Punkte; ",
        "alle übrigen Merkmale +1 Skalenpunkt."
      ),
    TRUE ~
      "Veränderungseinheit: jeweils +1 Skalenpunkt."
  )

  employment_note <- if (module == "M1_sociodem" && study == "AUT_2017") {
    c(
      "Der österreichische Fragebogen enthielt keine eigene Antwortkategorie für Arbeitslose. Laut CSES wurden sie",
      "überwiegend unter »Sonstige außerhalb des Arbeitsmarkts« erfasst."
    )
  }

  paste(c(
    "Lesehilfe: Die Punkte zeigen, um wie viele Prozentpunkte sich die erwartete Wahrscheinlichkeit des jeweiligen Profils im Durchschnitt verändert.",
    "Die dicke Linie umfasst die mittleren 50 % der simulierten Effekte; die dünne Linie umfasst 95 % der simulierten Effekte.",
    "Verblasste Schätzungen umfassen im 95%-Intervall den Wert 0.",
    unit_line,
    employment_note,
    paste0(
      "N der Analyse: ",
      format_n(n)
    )
  ), collapse = "\n"
  )
}

make_combined_module_caption <- function(
    plot_data,
    modules,
    diagnostics_data,
    wrap_width = if (length(modules) >= 4L) 112 else 128
) {
  n_lines <- plot_data %>%
    dplyr::distinct(
      module,
      module_label,
      n
    ) %>%
    dplyr::mutate(
      module = factor(
        module,
        levels = modules
      )
    ) %>%
    dplyr::arrange(
      module
    ) %>%
    dplyr::transmute(
      line = paste0(
        module_label,
        ": N = ",
        format_n(n)
      )
    ) %>%
    dplyr::pull(
      line
    )

  control_table <- diagnostics_data %>%
    dplyr::filter(
      module %in% modules
    ) %>%
    dplyr::distinct(
      module,
      controls
    ) %>%
    dplyr::mutate(
      module = factor(
        module,
        levels = modules
      ),
      control_text = purrr::map_chr(
        controls,
        format_control_variables
      )
    ) %>%
    dplyr::arrange(
      module
    )

  # In den politischen Modulen ist das Kontrollvariablenset in der Regel
  # identisch. Fuer den Ganzseitenplot wird es deshalb einmal gemeinsam
  # ausgewiesen; nur tatsaechlich abweichende Sets bleiben modulspezifisch.
  control_lines <- if (
    nrow(control_table) > 0 &&
    dplyr::n_distinct(control_table$control_text) == 1L
  ) {
    module_ids <- stringr::str_extract(
      as.character(control_table$module),
      "^M[0-9]+"
    )
    paste0(
      "Kontrollvariablen (",
      paste(module_ids, collapse = "-"),
      "): ",
      control_table$control_text[[1]],
      "."
    )
  } else {
    control_table %>%
      dplyr::transmute(
        line = paste0(
          stringr::str_extract(
            as.character(module),
            "^M[0-9]+"
          ),
          ": Kontrollvariablen: ",
          control_text,
          "."
        )
      ) %>%
      dplyr::pull(
        line
      )
  }

  unit_lines <- c(
    if ("M2_involvement" %in% modules) {
      "M2: Veränderung jeweils um +1 Skalenpunkt."
    } else NULL,
    if ("M3_system" %in% modules) {
      "M3: Veränderung jeweils um +1 Skalenpunkt."
    } else NULL,
    if ("M4_policy" %in% modules) {
      paste0(
        "M4: Links-Rechts-Selbsteinstufung +2 Punkte; ",
        "alle übrigen Merkmale +1 Skalenpunkt."
      )
    } else NULL,
    if ("M5_nativism" %in% modules) {
      "M5: Veränderung jeweils um +1 Skalenpunkt."
    } else NULL
  )

  diss_wrap_caption(c(
    "Lesehilfe: Die Punkte zeigen die durchschnittliche Veränderung der erwarteten Profilwahrscheinlichkeit in Prozentpunkten.",
    "Dicke Linien umfassen die mittleren 50 %, dünne Linien 95 % der simulierten Effekte.",
    "Verblasste Schätzungen umfassen im 95%-Intervall den Wert 0.",
    paste(
      unit_lines,
      collapse = " "
    ),
    control_lines,
    paste(
      n_lines,
      collapse = " | "
    )
  ), width = wrap_width)
}

save_plot_both <- function(
    plot,
    png_path,
    pdf_path,
    width,
    height,
    manuscript_only_referenced = TRUE
) {
  if (CH09_FULL_PAGE_ONLY && !grepl("_full_page\\.png$", png_path)) {
    return(invisible(NULL))
  }
  preview_root <- Sys.getenv("DISS_CH09_FULL_PAGE_DIR")
  if (CH09_FULL_PAGE_ONLY && nzchar(preview_root)) {
    target <- file.path(preview_root, basename(dirname(dirname(dirname(png_path)))) , basename(png_path))
    return(save_manuscript_layout_copy(plot, target, width, height, bg = "white"))
  }
  dir.create(
    dirname(png_path),
    recursive = TRUE,
    showWarnings = FALSE
  )

  if (
    requireNamespace(
      "ragg",
      quietly = TRUE
    )
  ) {
    ggsave(
      filename = png_path,
      plot = plot,
      device = ragg::agg_png,
      width = width,
      height = height,
      units = "in",
      res = 320,
      manuscript_only_referenced = manuscript_only_referenced
    )
  } else {
    ggsave(
      filename = png_path,
      plot = plot,
      width = width,
      height = height,
      dpi = 320,
      manuscript_only_referenced = manuscript_only_referenced
    )
  }

  pdf_device <- if (isTRUE(capabilities("aqua"))) {
    function(filename, ...) grDevices::quartz(type = "pdf", file = filename, ...)
  } else if (capabilities("cairo")) {
    cairo_pdf
  } else {
    "pdf"
  }

  ggsave(
    filename = pdf_path,
    plot = plot,
    device = pdf_device,
    width = width,
    height = height
  )
}

###############################################################################
## EINZELPLOTS
###############################################################################

individual_grid <- changes_all %>%
  dplyr::distinct(
    study,
    weight_mode,
    module,
    module_label,
    n
  ) %>%
  dplyr::arrange(
    match(study, names(country_labels)),
    match(weight_mode, names(weight_labels)),
    match(module, MODULE_ORDER)
  )

if (CH09_FULL_PAGE_ONLY) individual_grid <- individual_grid[0, ]

individual_plot_log <- vector(
  "list",
  nrow(individual_grid)
)

for (i in seq_len(nrow(individual_grid))) {
  study_i <- individual_grid$study[[i]]
  weight_i <- individual_grid$weight_mode[[i]]
  module_i <- individual_grid$module[[i]]
  module_label_i <- individual_grid$module_label[[i]]
  n_i <- individual_grid$n[[i]]

  plot_data <- changes_all %>%
    dplyr::filter(
      study == study_i,
      weight_mode == weight_i,
      module == module_i
    )

  effect_terms_i <- intersect(
    module_effect_order[[
      module_i
    ]],
    plot_data$term
  )

  effect_order_i <- rev(
    effect_terms_i
  )

  axis_labels_i <- term_labels
  if (module_i == "M1_sociodem") {
    example <- if (study_i == "AUT_2017") {
      "(z. B. Ruhestand)"
    } else {
      "(z. B. Ruhestand, ohne Arbeitslose)"
    }
    axis_labels_i["empl_out_lf"] <- paste(term_labels["empl_out_lf"], example, sep = "\n")
  }

  plot_data <- plot_data %>%
    dplyr::mutate(
      term_label = factor(
        unname(axis_labels_i[term]),
        levels = unname(
          axis_labels_i[
            effect_order_i
          ]
        )
      ),
      profile_display = factor(
        stringr::str_wrap(
          profile,
          width = 28
        ),
        levels = stringr::str_wrap(
          unname(
            class_labels[[
              study_i
            ]]
          ),
          width = 28
        )
      )
    )

  max_abs_plot <- max(
    abs(
      c(
        plot_data$conf_low_95,
        plot_data$conf_high_95
      )
    ),
    na.rm = TRUE
  )

  x_limit <- max(
    0.05,
    max_abs_plot * 1.08
  )
  # In den vier schmalen Profilspalten sind drei symmetrische Marken deutlich
  # lesbarer als die bisher automatisch erzeugten fuenf Marken.
  x_limit <- ceiling(x_limit / 0.05) * 0.05

  p <- ggplot(
    plot_data,
    aes(
      x = estimate,
      y = term_label,
      color = profile
    )
  ) +
    geom_vline(
      xintercept = 0,
      linetype = "dashed",
      linewidth = 0.4,
      color = "grey45"
    ) +
    geom_segment(
      aes(
        x = conf_low_95,
        xend = conf_high_95,
        yend = term_label,
        alpha = clear_95
      ),
      linewidth = 0.85,
      na.rm = TRUE
    ) +
    geom_segment(
      aes(
        x = conf_low_50,
        xend = conf_high_50,
        yend = term_label,
        alpha = clear_95
      ),
      linewidth = 2.5,
      lineend = "round",
      na.rm = TRUE
    ) +
    geom_point(
      aes(
        alpha = clear_95
      ),
      size = 3.8,
      na.rm = TRUE
    ) +
    facet_wrap(
      ~ profile_display,
      nrow = 1
    ) +
    coord_cartesian(
      xlim = c(
        -x_limit,
        x_limit
      )
    ) +
    scale_x_continuous(
      breaks = c(-x_limit, 0, x_limit),
      labels = function(x) {
        labels <- scales::label_number(
          accuracy = 0.01,
          decimal.mark = ","
        )(x)
        labels <- sub(",?0+$", "", labels)
        labels[labels == "-0"] <- "0"
        labels
      }
    ) +
    scale_color_manual(
      values = profile_colors,
      guide = "none"
    ) +
    scale_alpha_manual(
      values = c(
        `TRUE` = 1,
        `FALSE` = 0.28
      ),
      guide = "none"
    ) +
    labs(
      title = paste0(
        country_labels[[study_i]],
        " - ",
        module_labels[[module_i]],
        " (",
        weight_labels[[weight_i]],
        ")"
      ),
      subtitle = MODEL_SUBTITLE,
      x = "Durchschnittliche Veränderung der erwarteten Profilwahrscheinlichkeit",
      y = NULL,
      caption = make_caption(
        n = n_i,
        module = module_i,
        study = study_i
      )
    ) +
    theme_minimal(
      base_size = 19
    ) +
    theme(
      plot.title = element_text(
        face = "bold",
        size = 24,
        hjust = 0,
        margin = margin(
          b = 4
        )
      ),
      plot.subtitle = element_text(
        size = 17,
        hjust = 0,
        margin = margin(
          b = 10
        )
      ),
      plot.caption.position = "plot",
      plot.caption = element_text(
        hjust = 0,
        size = 13.5,
        lineheight = 1.18,
        color = "grey25",
        margin = margin(
          t = 14
        )
      ),
      plot.margin = margin(
        t = 12,
        r = 20,
        b = 78,
        l = 14
      ),
      strip.text = element_text(
        face = "bold",
        color = "white",
        size = 14.5
      ),
      strip.background = element_rect(
        fill = "#2C4056",
        color = "#2C4056"
      ),
      axis.text = element_text(
        size = 14.5
      ),
      axis.title.x = element_text(
        size = 16
      ),
      panel.grid.minor =
        element_blank(),
      panel.spacing.x =
        grid::unit(
          1.2,
          "lines"
        )
    )

  classes_i <- length(
    class_labels[[
      study_i
    ]]
  )

  dir_i <- file.path(
    DIR_PLOTS,
    study_i,
    weight_i,
    module_i
  )

  file_stub_i <- paste(
    study_i,
    module_i,
    weight_i,
    "average_profile_probability_changes",
    sep = "_"
  )

  save_plot_both(
    plot = p,
    png_path = file.path(
      dir_i,
      paste0(
        file_stub_i,
        ".png"
      )
    ),
    pdf_path = file.path(
      dir_i,
      paste0(
        file_stub_i,
        ".pdf"
      )
    ),
    width = ifelse(
      classes_i == 4,
      15.5,
      14.5
    ),
    height = 11.4
  )

  individual_plot_log[[i]] <- individual_grid[i, ]
}

###############################################################################
## KOMBINIERTE MODULPLOTS
###############################################################################

make_combined_module_plot <- function(
    changes_data,
    study,
    weight_mode,
    set_name,
    modules
) {
  study_value <- as.character(
    study
  )

  weight_mode_value <- as.character(
    weight_mode
  )

  labels_study <- class_labels[[
    study_value
  ]]

  format_profile_strip <- function(x) {
    if (length(labels_study) == 4L) {
      x <- stringr::str_replace_all(
        x,
        stringr::fixed("anti-exklusionistische"),
        "anti-\nexklusionistische"
      )
      return(stringr::str_wrap(x, width = 19))
    }
    stringr::str_wrap(x, width = 27)
  }

  plot_data <- changes_data %>%
    dplyr::filter(
      .data$study ==
        .env$study_value,
      .data$weight_mode ==
        .env$weight_mode_value,
      .data$module %in%
        .env$modules
    )

  if (nrow(plot_data) == 0) {
    return(NULL)
  }

  term_level_list <- purrr::map(
    modules,
    function(module_i) {
      terms_i <- module_effect_order[[
        module_i
      ]]

      rev(
        unname(
          term_labels[
            terms_i
          ]
        )
      )
    }
  )

  term_levels <- unique(
    unlist(
      term_level_list,
      use.names = FALSE
    )
  )

  plot_data <- plot_data %>%
    dplyr::mutate(
      module_display = factor(
        stringr::str_remove(
          module_label,
          "^M[0-9]+:\\s*"
        ),
        levels = stringr::str_remove(
          unname(
            module_labels[
              modules
            ]
          ),
          "^M[0-9]+:\\s*"
        )
      ),
      term_label = factor(
        unname(term_labels[term]),
        levels = term_levels
      ),
      profile_display = factor(
        format_profile_strip(profile),
        levels = format_profile_strip(
          unname(labels_study)
        )
      )
    )

  max_abs_plot <- max(
    abs(
      c(
        plot_data$conf_low_95,
        plot_data$conf_high_95
      )
    ),
    na.rm = TRUE
  )

  x_limit <- max(
    0.05,
    max_abs_plot * 1.08
  )
  x_limit <- ceiling(x_limit / 0.05) * 0.05

  ggplot(
    plot_data,
    aes(
      x = estimate,
      y = term_label,
      color = profile
    )
  ) +
    geom_vline(
      xintercept = 0,
      linetype = "dashed",
      linewidth = 0.5,
      color = "grey45"
    ) +
    geom_segment(
      aes(
        x = conf_low_95,
        xend = conf_high_95,
        yend = term_label,
        alpha = clear_95
      ),
      linewidth = 0.85,
      na.rm = TRUE
    ) +
    geom_segment(
      aes(
        x = conf_low_50,
        xend = conf_high_50,
        yend = term_label,
        alpha = clear_95
      ),
      linewidth = 2.5,
      lineend = "round",
      na.rm = TRUE
    ) +
    geom_point(
      aes(
        alpha = clear_95
      ),
      size = 3.8,
      na.rm = TRUE
    ) +
    facet_grid(
      rows = vars(
        module_display
      ),
      cols = vars(
        profile_display
      ),
      scales = "free_y",
      space = "free_y",
      switch = "y"
    ) +
    coord_cartesian(
      xlim = c(
        -x_limit,
        x_limit
      )
    ) +
    scale_x_continuous(
      breaks = c(-x_limit, 0, x_limit),
      labels = function(x) {
        labels <- scales::label_number(
          accuracy = 0.01,
          decimal.mark = ","
        )(x)
        labels <- sub(",?0+$", "", labels)
        labels[labels == "-0"] <- "0"
        labels
      }
    ) +
    scale_color_manual(
      values = profile_colors,
      guide = "none"
    ) +
    scale_alpha_manual(
      values = c(
        `TRUE` = 1,
        `FALSE` = 0.28
      ),
      guide = "none"
    ) +
    labs(
      title = paste0(
        country_labels[[study_value]],
        " - ",
        combined_module_titles[[set_name]],
        " (",
        weight_labels[[weight_mode_value]],
        ")"
      ),
      subtitle = MODEL_SUBTITLE,
      x = "Durchschnittliche Veränderung der erwarteten Profilwahrscheinlichkeit",
      y = NULL,
      caption = make_combined_module_caption(
        plot_data = plot_data,
        modules = modules,
        diagnostics_data = diagnostics_all %>%
          dplyr::filter(
            study == study_value,
            weight_mode == weight_mode_value,
            module %in% modules
          )
      )
    ) +
    theme_minimal(
      base_size = 19
    ) +
    theme(
      plot.title = element_text(
        face = "bold",
        size = 24
      ),
      plot.subtitle = element_text(
        size = 17
      ),
      plot.caption = element_text(
        hjust = 0,
        size = 15.2,
        lineheight = 1.22,
        color = "grey20",
        margin = margin(
          t = 17
        )
      ),
      axis.text = element_text(
        size = 14.5
      ),
      axis.title.x = element_text(
        size = 16
      ),
      strip.text.x = element_text(
        face = "bold",
        color = "white",
        size = 14.5
      ),
      strip.text.y.left = element_text(
        face = "bold",
        color = "white",
        size = 13.5,
        angle = 0
      ),
      strip.background = element_rect(
        fill = "#2C4056",
        color = "#2C4056"
      ),
      strip.placement = "outside",
      panel.grid.minor = element_blank(),
      panel.spacing.x = grid::unit(
        1.8,
        "lines"
      ),
      panel.spacing.y = grid::unit(
        0.9,
        "lines"
      ),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.margin = margin(
        t = 14,
        r = 70,
        b = 98,
        l = 18
      )
    )
}

# Portrait A4 version: retain all labels and estimates, but reclaim width from
# the very wide horizontal module strips before increasing print-size type.
make_full_page_module_plot <- function(plot, original_width) {
  page_scale <- original_width / (155 / 25.4)
  page_modules <- MODULE_ORDER[MODULE_ORDER %in% plot$data$module]
  page_diagnostics <- diagnostics_all %>%
    filter(study == plot$data$study[[1]], weight_mode == plot$data$weight_mode[[1]])
  for (i in seq_along(plot$layers)) {
    if (inherits(plot$layers[[i]]$geom, "GeomPoint")) {
      plot$layers[[i]]$aes_params$size <- 1.45 * page_scale
    }
  }
  plot +
    coord_cartesian(xlim = plot$coordinates$limits$x * 1.18) +
    facet_grid(
      rows = vars(module_display), cols = vars(profile_display),
      scales = "free_y", space = "free_y", switch = "y",
      labeller = labeller(module_display = label_wrap_gen(width = 22))
    ) +
    scale_y_discrete(labels = function(x) stringr::str_wrap(x, width = 27)) +
    labs(
      title = stringr::str_wrap(plot$labels$title, width = 88),
      x = "Durchschnittliche Veränderung der\nerwarteten Profilwahrscheinlichkeit",
      caption = make_combined_module_caption(plot$data, page_modules, page_diagnostics, wrap_width = 124)
    ) +
    theme(
      strip.text.y.left = element_text(
        angle = 90, size = 7.25 * page_scale,
        margin = margin(3, 4, 3, 4)
      ),
      strip.text.x = element_text(lineheight = 0.98, margin = margin(5, 3, 5, 3)),
      axis.text.y = element_text(lineheight = 1.06),
      panel.spacing.x = grid::unit(2.8 * page_scale, "mm"),
      panel.spacing.y = grid::unit(0.55, "lines"),
      plot.caption = element_text(lineheight = 1.10, margin = margin(t = 14)),
      plot.margin = margin(8, 12, 10, 6)
    )
}

combined_plot_grid <- tidyr::crossing(
  RUN_CONFIG,
  set_name = names(
    COMBINED_MODULE_SETS
  )
)
if (CH09_FULL_PAGE_ONLY) {
  combined_plot_grid <- combined_plot_grid %>%
    filter(weight_mode == "demographic_weighted", set_name == "all_political")
}

combined_plot_log <- purrr::pmap_dfr(
  combined_plot_grid,
  function(
      study,
      weight_mode,
      set_name
  ) {
    study_value <- as.character(
      study
    )

    weight_mode_value <- as.character(
      weight_mode
    )

    modules_i <- COMBINED_MODULE_SETS[[
      set_name
    ]]

    p_i <- make_combined_module_plot(
      changes_data = changes_all,
      study = study_value,
      weight_mode =
        weight_mode_value,
      set_name = set_name,
      modules = modules_i
    )

    if (!is.null(p_i)) {
      classes_i <- length(
        class_labels[[
          study_value
        ]]
      )

      width_i <- if (
        classes_i == 4
      ) {
        19.5
      } else {
        18.5
      }

      height_i <- dplyr::case_when(
        length(modules_i) == 2 ~ 14.0,
        length(modules_i) == 3 ~ 16.2,
        TRUE ~ 18.8
      )

      dir_i <- file.path(
        DIR_PLOTS,
        study_value,
        weight_mode_value,
        "combined_plots"
      )

      file_stub_i <- paste(
        study_value,
        set_name,
        weight_mode_value,
        "combined_average_profile_probability_changes",
        sep = "_"
      )

      save_plot_both(
        plot = p_i,
        png_path = file.path(
          dir_i,
          paste0(
            file_stub_i,
            ".png"
          )
        ),
        pdf_path = file.path(
          dir_i,
          paste0(
            file_stub_i,
            ".pdf"
          )
        ),
        width = width_i,
        height = height_i
      )

      if (
        identical(set_name, "all_political") &&
        identical(weight_mode_value, "demographic_weighted")
      ) {
        page_stub_i <- paste0(
          file_stub_i,
          "_full_page"
        )
        save_plot_both(
          plot = make_full_page_module_plot(p_i, width_i),
          png_path = file.path(
            dir_i,
            paste0(page_stub_i, ".png")
          ),
          pdf_path = file.path(
            dir_i,
            paste0(page_stub_i, ".pdf")
          ),
          width = width_i,
          height = width_i * 220 / 155,
          manuscript_only_referenced = FALSE
        )
      }
    }

    tibble(
      study = study_value,
      weight_mode =
        weight_mode_value,
      set_name = set_name,
      modules = paste(
        modules_i,
        collapse = " | "
      ),
      plot_created =
        !is.null(
          p_i
        )
    )
  }
)

if (!diss_manuscript_only_mode()) {
  readr::write_csv(
    dplyr::bind_rows(
      individual_plot_log
    ),
    file.path(
      DIR_PLOTS,
      "01_individual_plot_log.csv"
    )
  )

  readr::write_csv(
    combined_plot_log,
    file.path(
      DIR_PLOTS,
      "02_combined_plot_log.csv"
    )
  )
}

cat(
  "\nPLOTERSTELLUNG ABGESCHLOSSEN\n",
  "Outputs: ",
  DIR_PLOTS,
  "\n",
  sep = ""
)
# @ende

# grafik-rq3-druck  Politische Einstellungen im Vollseitenlayout von Kapitel 9 ----
# @schritt grafik-rq3-druck
# Der Vollseitenexport verwendet die in rq3-07 neu geschätzten Modelltabellen.
# rq3-08 stellt bereits die Arbeitsgrafiken und die soziodemografischen Druckgrafiken her.
source("ablauf/baustein.R", local = TRUE)
Sys.setenv(DISS_CH09_FULL_PAGE_ONLY = "true", DISS_MANUSCRIPT_ONLY = "true")
eval(abschnitt_ausdruecke("rq3-08"), envir = environment())
# @ende


# rq3-09  Parteivariablen – vier nominale Modelle je Land ----
# @schritt rq3-09
###############################################################################
## DISS_2026 — 06_TWOSTEP_NOMINAL_PARTY_ANALYSIS_ALL_CASES_v2.R
##
## Gemeinsame Two-Step-Analyse nominaler Parteivariablen
##
## WICHTIG:
## Dieses Skript erzeugt oder rekodiert keine Ausgangsvariablen erneut.
## Es verwendet ausschließlich die in
##   04_A_prepare_complete_analysis_data_scaled_midpoint_v3.R
## vorbereiteten Variablen aus:
##   outputs/models/tidylpa_scaled_midpoint/
##   df_lpa_analysis_scaled_midpoint.rds
##
## Modell:
##   P(Demokratieindikatoren, Parteiergebnis | Kontrollen)
##     = Summe über Profile aus
##       fixierter LPA-Dichte
##       × Profilwahrscheinlichkeit unter Kontrollen
##       × Parteiwahrscheinlichkeit unter Profil und Kontrollen
##
## Die Messparameter der LPA bleiben fixiert. Im zweiten Schritt werden
## gemeinsam geschätzt:
##   1. die Profilprävalenz in Abhängigkeit von Kontrollvariablen;
##   2. die nominale Parteiwahrscheinlichkeit in Abhängigkeit vom latenten
##      Demokratieprofil und denselben Kontrollvariablen.
##
## Spezifikationen:
##   P1: soziodemographische Kontrollen
##   P2: P1 + Links-Rechts-Selbsteinstufung
##
## Hauptoutputs:
##   - erwartete Parteiwahrscheinlichkeiten je Demokratieprofil
##   - Differenzen der Parteiwahrscheinlichkeiten gegenüber Referenzprofil
##   - 50%- und 95%-Simulationsintervalle
##   - vollständige numerische Diagnostik
###############################################################################

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(tibble)
  library(stringr)
  library(ggplot2)
  library(scales)
  library(here)
  library(mclust)
})

options(dplyr.summarise.inform = FALSE)

###############################################################################
## 0) GLOBALE EINSTELLUNGEN
###############################################################################

VERSION <- "06_01_TWOSTEP_NOMINAL_PARTY_MODELS_ALL_CASES_v2"

STUDIES <- c(
  "AUT_2017",
  "DEU_2021",
  "GRC_2019"
)

# Vollständige Hauptanalyse:
TEST_MODE <- FALSE

# Im Testmodus wird nur eine kleine Auswahl gerechnet.
TEST_STUDY <- "AUT_2017"
TEST_OUTCOMES <- c(
  "vote_lh_current_short_20262301",
  "vote_prev_lh_short_20262301",
  "close_party_short_20262301",
  "best_party_short_20262301"
)
TEST_WEIGHT_MODE <- "demographic_weighted"
TEST_SPECIFICATION <- "P2"

RUN_CONFIG <- tibble::tribble(
  ~study,     ~weight_mode,
  "AUT_2017", "unweighted",
  "AUT_2017", "demographic_weighted",
  "AUT_2017", "political_weighted",
  "DEU_2021", "unweighted",
  "DEU_2021", "demographic_weighted",
  "GRC_2019", "unweighted",
  "GRC_2019", "demographic_weighted"
)

OUTCOME_CONFIG <- tibble::tribble(
  ~outcome_var,                              ~outcome_label,
  "fav_party_short_20262301",                "Am besten bewertete Partei",
  "close_party_short_20262301",              "Nahe stehende Partei",
  "best_party_short_20262301",               "Partei, von der man sich am besten repräsentiert fühlt",
  "vote_lh_current_short_20262301",          "Aktuelle Wahlentscheidung",
  "vote_prev_lh_short_20262301",             "Vorherige Wahlentscheidung"
)

SPECIFICATIONS <- c("P1", "P2")

REFERENCE_CLASS <- c(
  AUT_2017 = 1L,
  DEU_2021 = 3L,
  GRC_2019 = 2L
)

# Parteikategorien werden länderspezifisch und outcome-spezifisch geprüft.
MIN_PARTY_COUNT <- 30L
MIN_PARTY_SHARE <- 0.02
MIN_PARTY_EFFECTIVE_N <- 20
MIN_OUTCOME_CATEGORIES <- 2L
OTHER_LABEL <- "OTHER"

ELECTION_OUTCOMES <- c(
  "vote_lh_current_short_20262301",
  "vote_prev_lh_short_20262301"
)

CLOSENESS_OUTCOMES <- c(
  "close_party_short_20262301",
  "best_party_short_20262301"
)

# Parteien, die unabhängig von den allgemeinen Mindestschwellen in den
# länderspezifisch harmonisierten Vergleich aufgenommen werden sollen,
# sofern sie in der jeweiligen Ausgangsvariable tatsächlich beobachtet sind.
FORCED_COMPARISON_PARTIES <- list(
  AUT_2017 = c("NEOS"),
  # Bei den Wahlvariablen werden CDU und CSU gemeinsam über die Rohkategorie
  # CDU modelliert und als CDU/CSU bezeichnet. Bei Parteinähe und bester
  # Repräsentation fasst CSES ausdrücklich genannte CDU und allgemein
  # genannte Union zusammen. Der zusätzliche CSU-Code bezeichnet Personen,
  # die ausdrücklich die CSU nannten (E3010_2 und E3024_3, Deutschland 2021).
  DEU_2021 = c("CSU"),
  GRC_2019 = c("ELLINIKI")
)

# Numerische Einstellungen
RIDGE_SD <- 2.5
N_SIM_DRAWS <- 1500L
SEED <- 20260721L
MAXIT <- 5000L
GRAD_TOL_GOOD <- 1e-3
GRAD_TOL_ACCEPTABLE <- 5e-3
OVERWRITE_OUTPUTS <- TRUE

###############################################################################
## 1) PFADE
###############################################################################

PATH_ANALYSIS <- here(
  "outputs", "models", "tidylpa_scaled_midpoint",
  "df_lpa_analysis_scaled_midpoint.rds"
)

DIR_BUNDLES <- here(
  "outputs", "diagnostics",
  "twostep_readiness_scaled_midpoint",
  "measurement_bundles"
)

DIR_OUT_ROOT <- here(
  "outputs", "models", "twostep_party_nominal",
  VERSION
)

DIR_GLOBAL <- file.path(
  DIR_OUT_ROOT,
  "global_outputs"
)

if (isTRUE(OVERWRITE_OUTPUTS) && dir.exists(DIR_OUT_ROOT)) {
  unlink(
    DIR_OUT_ROOT,
    recursive = TRUE,
    force = TRUE
  )
}

dir.create(
  DIR_GLOBAL,
  recursive = TRUE,
  showWarnings = FALSE
)

###############################################################################
## 2) LABELS UND KONTROLLVARIABLEN
###############################################################################

country_labels <- c(
  AUT_2017 = "Österreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

weight_map <- c(
  unweighted = NA_character_,
  demographic_weighted = "weight_polity_DEMOGRAPHIC",
  political_weighted = "weight_polity_POLITICAL"
)

weight_labels <- c(
  unweighted = "ungewichtet",
  demographic_weighted = "demographisch gewichtet",
  political_weighted = "politisch gewichtet"
)

class_labels <- list(
  AUT_2017 = c(
    "1" = "exklusionistisch und anti-elitär geneigte Grauzone",
    "2" = "anti-anti-elitäre Minimalpragmatiker",
    "3" = "anti-exklusionistische Minimalpragmatiker",
    "4" = "anti-elitäre und exklusionistische Minimalpragmatiker"
  ),
  DEU_2021 = c(
    "1" = "anti-populistische Pragmatiker",
    "2" = "exklusionistisch neigende Populisten",
    "3" = "pragmatisch geneigte Grauzone"
  ),
  GRC_2019 = c(
    "1" = "Pragmatisten",
    "2" = "populistisch geneigte Grauzone",
    "3" = "exklusionistisch geneigte und anti-pragmatische Populisten"
  )
)

profile_colors <- c(
  "exklusionistisch und anti-elitär geneigte Grauzone" = "#999999",
  "anti-anti-elitäre Minimalpragmatiker" = "#56B4E9",
  "anti-exklusionistische Minimalpragmatiker" = "#0072B2",
  "anti-elitäre und exklusionistische Minimalpragmatiker" = "#E69F00",
  "anti-populistische Pragmatiker" = "#009E73",
  "exklusionistisch neigende Populisten" = "#D55E00",
  "pragmatisch geneigte Grauzone" = "#999999",
  "Pragmatisten" = "#009E73",
  "populistisch geneigte Grauzone" = "#999999",
  "exklusionistisch geneigte und anti-pragmatische Populisten" = "#E69F00"
)

# Einheitliche Parteifarben für die kombinierten Abbildungen.
# Nicht hinterlegte Kleinparteien erhalten weiter unten ein neutrales Grau.
party_colors <- c(
  # Österreich
  OEVP = "#63C3D1",
  SPOE = "#E31E2D",
  FPOE = "#0056A4",
  GRUENE = "#6BA325",
  NEOS = "#E5007D",
  PILZ = "#4C8A2B",
  KPOE = "#A40000",
  BZOE = "#F28E00",
  STRONACH = "#F4C300",
  FLOE = "#1F78B4",
  GILT = "#8C6D31",
  CPO = "#7F7F7F",

  # Deutschland
  CDU = "#111111",
  CSU = "#008AC5",
  SPD = "#E3000F",
  AFD = "#009EE0",
  FDP = "#FFED00",
  LINKE = "#BE3075",
  TIERSCHUTZ = "#65A30D",
  PARTEI = "#B00020",
  PIRATEN = "#F28C00",
  FW = "#F28C00",
  OEDP = "#F28C00",
  VOLT = "#502379",

  # Griechenland
  ND = "#1B5AA6",
  SYRIZA = "#EE1C25",
  KINAL = "#2EAD4A",
  KKE = "#C8102E",
  XA = "#222222",
  ELLINIKI = "#244A9B",
  MERA25 = "#D81B60",
  DISI = "#5B9BD5",
  POTAMI = "#6CC5D3",
  EK = "#7A7A7A",
  PLEFSI = "#7B2CBF",

  DID_NOT_VOTE = "#666666",
  OTHER = "#A6A6A6"
)

# Zusätzliche kombinierte Abbildungen. Die Einzelplots bleiben unverändert bestehen.
COMBINED_PLOT_SETS <- list(
  vote_current_previous = c(
    "vote_lh_current_short_20262301",
    "vote_prev_lh_short_20262301"
  ),
  closeness_best = c(
    "close_party_short_20262301",
    "best_party_short_20262301"
  )
)

combined_plot_titles <- c(
  vote_current_previous = "Aktuelle und vorherige Wahlentscheidung",
  closeness_best = "Parteinähe und politische Repräsentation"
)

combined_outcome_labels <- c(
  vote_lh_current_short_20262301 = "Aktuelle Wahlentscheidung",
  vote_prev_lh_short_20262301 = "Vorherige Wahlentscheidung",
  close_party_short_20262301 = "Nahe stehende Partei",
  best_party_short_20262301 = "Am besten repräsentierende Partei"
)

combined_outcome_shapes <- c(
  vote_lh_current_short_20262301 = 16,
  vote_prev_lh_short_20262301 = 18,
  close_party_short_20262301 = 15,
  best_party_short_20262301 = 17
)

# Je Paar wird die erste Variable kräftig und die zweite in einer
# verblassten Variante derselben Parteifarbe dargestellt.
combined_outcome_alpha <- c(
  vote_lh_current_short_20262301 = 1.00,
  vote_prev_lh_short_20262301 = 0.38,
  close_party_short_20262301 = 1.00,
  best_party_short_20262301 = 0.38
)

# Die Sammelkategorie kann zwischen Outcomes unterschiedliche Kleinparteien enthalten
# und wird deshalb in den direkten Vergleichsplots nicht dargestellt.
EXCLUDE_OTHER_FROM_COMBINED_PLOTS <- FALSE

# Die Variablen werden nur verwendet, nicht neu erzeugt.
CONTROLS_P1 <- c(
  "gender_female",
  "age_clean",
  "education_recodedHigh",
  "education_recodedLow",
  "hh_income_rank",
  "rural_largecity"
)

CONTROLS_P2 <- c(
  CONTROLS_P1,
  "left_right_clean"
)

control_labels <- c(
  gender_female = "Geschlecht: weiblich",
  age_clean = "Alter",
  education_recodedHigh = "Bildung: hoch",
  education_recodedLow = "Bildung: niedrig",
  hh_income_rank = "Relativer Haushaltseinkommensrang",
  rural_largecity = "Wohnort: Großstadt",
  left_right_clean = "Links-Rechts-Selbsteinstufung"
)

###############################################################################
## 3) HILFSFUNKTIONEN: ALLGEMEIN
###############################################################################

`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

effective_n <- function(w) {
  if (length(w) == 0 || sum(w^2) == 0) {
    return(NA_real_)
  }

  sum(w)^2 / sum(w^2)
}

log_sum_exp_rows <- function(x) {
  row_max <- apply(x, 1, max)
  row_max + log(
    rowSums(
      exp(x - row_max)
    )
  )
}

safe_inverse <- function(x, label) {
  inv <- tryCatch(
    solve(x),
    error = function(e) NULL
  )

  if (is.null(inv)) {
    warning(
      label,
      " ist singulär; verwende Moore-Penrose-Inverse.",
      call. = FALSE
    )
    inv <- MASS::ginv(x)
  }

  inv
}

make_psd <- function(vcov_matrix, tolerance = 1e-10) {
  eig <- eigen(
    (vcov_matrix + t(vcov_matrix)) / 2,
    symmetric = TRUE
  )

  eig$values[
    eig$values < tolerance
  ] <- tolerance

  eig$vectors %*%
    diag(eig$values) %*%
    t(eig$vectors)
}

gradient_status <- function(x) {
  dplyr::case_when(
    x < GRAD_TOL_GOOD ~ "sehr gut",
    x < GRAD_TOL_ACCEPTABLE ~ "akzeptabel",
    TRUE ~ "prüfen"
  )
}

format_n <- function(n) {
  scales::label_number(
    big.mark = ".",
    decimal.mark = ",",
    accuracy = 1
  )(n)
}

clean_party_text <- function(x) {
  x <- as.character(x)

  remove_values <- c(
    "",
    "Refused",
    "Don't Know",
    "Don't know",
    "Missing",
    "Election Study Notes",
    "Other candidate/party (nfs)",
    "Invalid/blank ballot",
    "Invalid / blank ballot",
    "None of the parties"
  )

  x[x %in% remove_values] <- NA_character_
  x
}

harmonize_party_category <- function(
    x,
    study,
    outcome_var
) {
  x <- clean_party_text(x)

  # DISI war bei der vorherigen griechischen Wahl eine eigenständige
  # Antwortkategorie, ist für den direkten Vergleich mit der Wahl 2019 aber
  # nicht als separate Partei sinnvoll. Die Fälle bleiben erhalten und gehen
  # in die outcome-spezifische Sammelkategorie Andere ein.
  if (
    identical(
      as.character(study),
      "GRC_2019"
    ) &&
    identical(
      as.character(outcome_var),
      "vote_prev_lh_short_20262301"
    )
  ) {
    x[
      x == "DISI"
    ] <- OTHER_LABEL
  }

  x
}

pretty_party_label <- function(
    x,
    outcome_var = NULL
) {
  x <- as.character(x)

  outcome_var_value <- if (
    is.null(outcome_var) ||
    length(outcome_var) == 0
  ) {
    NA_character_
  } else {
    as.character(
      outcome_var[[1]]
    )
  }

  cdu_label <- if (
    isTRUE(
      outcome_var_value %in% c(
        "vote_lh_current_short_20262301",
        "vote_prev_lh_short_20262301"
      )
    )
  ) {
    "CDU/CSU"
  } else {
    "CDU"
  }

  out <- dplyr::recode(
    x,
    "FPOE" = "FPÖ",
    "OEVP" = "ÖVP",
    "SPOE" = "SPÖ",
    "GRUENE" = "GRÜNE",
    "KPOE" = "KPÖ",
    "BZOE" = "BZÖ",
    "FLOE" = "FLÖ",
    "OEDP" = "ÖDP",
    "ELLINIKI" = "Greek Solution",
    "EK" = "Union of Centrists",
    "DID_NOT_VOTE" = "Nicht gewählt",
    "did not vote" = "Nicht gewählt",
    "OTHER" = "Andere",
    .default = x
  )

  out[x == "CDU"] <- cdu_label
  out
}

###############################################################################
## 4) HILFSFUNKTIONEN: DESIGNMATRIZEN
###############################################################################

make_control_data <- function(
    data,
    controls,
    centers = NULL
) {
  out <- data

  if ("age_clean" %in% controls) {
    age_center <- if (
      is.null(centers$age)
    ) {
      mean(out$age_clean, na.rm = TRUE)
    } else {
      centers$age
    }

    out$age_centered <- (
      out$age_clean - age_center
    )
  }

  if ("hh_income_rank" %in% controls) {
    income_center <- if (
      is.null(centers$income)
    ) {
      mean(out$hh_income_rank, na.rm = TRUE)
    } else {
      centers$income
    }

    out$income_centered <- (
      out$hh_income_rank - income_center
    )
  }

  if ("left_right_clean" %in% controls) {
    lr_center <- if (
      is.null(centers$left_right)
    ) {
      mean(out$left_right_clean, na.rm = TRUE)
    } else {
      centers$left_right
    }

    out$left_right_centered <- (
      out$left_right_clean - lr_center
    )
  }

  out
}

control_design_terms <- function(controls) {
  purrr::map_chr(
    controls,
    function(v) {
      dplyr::case_when(
        v == "age_clean" ~ "age_centered",
        v == "hh_income_rank" ~ "income_centered",
        v == "left_right_clean" ~ "left_right_centered",
        TRUE ~ v
      )
    }
  )
}

make_control_matrix <- function(
    data,
    controls,
    centers,
    columns = NULL
) {
  data_design <- make_control_data(
    data = data,
    controls = controls,
    centers = centers
  )

  terms <- control_design_terms(
    controls
  )

  formula_control <- stats::reformulate(
    terms,
    intercept = TRUE
  )

  x <- model.matrix(
    formula_control,
    data = data_design
  )

  if (!is.null(columns)) {
    missing_columns <- setdiff(
      columns,
      colnames(x)
    )

    if (length(missing_columns) > 0) {
      stop(
        "Kontrollspalten fehlen: ",
        paste(
          missing_columns,
          collapse = ", "
        ),
        call. = FALSE
      )
    }

    x <- x[
      ,
      columns,
      drop = FALSE
    ]
  }

  x
}

make_outcome_design_by_class <- function(
    x_control,
    classes,
    reference_class
) {
  n <- nrow(x_control)
  class_nonref <- setdiff(
    seq_len(classes),
    reference_class
  )

  result <- vector(
    "list",
    classes
  )

  for (k in seq_len(classes)) {
    class_dummies <- matrix(
      0,
      nrow = n,
      ncol = length(class_nonref)
    )

    colnames(class_dummies) <- paste0(
      "latent_profile_",
      class_nonref
    )

    if (k %in% class_nonref) {
      class_dummies[
        ,
        paste0("latent_profile_", k)
      ] <- 1
    }

    result[[k]] <- cbind(
      x_control,
      class_dummies
    )
  }

  result
}

###############################################################################
## 5) HILFSFUNKTIONEN: PARAMETER
###############################################################################

softmax_reference <- function(
    eta_nonref,
    categories,
    reference_category
) {
  eta_all <- matrix(
    0,
    nrow = nrow(eta_nonref),
    ncol = categories
  )

  nonref_categories <- setdiff(
    seq_len(categories),
    reference_category
  )

  eta_all[
    ,
    nonref_categories
  ] <- eta_nonref

  row_max <- apply(
    eta_all,
    1,
    max
  )

  exp_eta <- exp(
    eta_all - row_max
  )

  exp_eta / rowSums(exp_eta)
}

unpack_matrix <- function(
    par,
    rows,
    columns_nonref,
    total_columns,
    reference_column
) {
  nonref <- setdiff(
    seq_len(total_columns),
    reference_column
  )

  matrix_nonref <- matrix(
    par,
    nrow = rows,
    ncol = columns_nonref
  )

  matrix_all <- matrix(
    0,
    nrow = rows,
    ncol = total_columns
  )

  matrix_all[, nonref] <- matrix_nonref
  matrix_all
}

split_parameters <- function(
    par,
    p_alpha,
    classes,
    reference_class,
    p_gamma,
    parties,
    reference_party
) {
  n_alpha <- p_alpha * (classes - 1L)
  n_gamma <- p_gamma * (parties - 1L)

  alpha_par <- par[
    seq_len(n_alpha)
  ]

  gamma_par <- par[
    n_alpha + seq_len(n_gamma)
  ]

  alpha <- unpack_matrix(
    par = alpha_par,
    rows = p_alpha,
    columns_nonref = classes - 1L,
    total_columns = classes,
    reference_column = reference_class
  )

  gamma <- unpack_matrix(
    par = gamma_par,
    rows = p_gamma,
    columns_nonref = parties - 1L,
    total_columns = parties,
    reference_column = reference_party
  )

  list(
    alpha = alpha,
    gamma = gamma,
    n_alpha = n_alpha,
    n_gamma = n_gamma
  )
}

###############################################################################
## 6) HILFSFUNKTIONEN: LIKELIHOOD
###############################################################################

make_log_densities <- function(
    y,
    means,
    sigma
) {
  classes <- ncol(means)

  out <- matrix(
    NA_real_,
    nrow = nrow(y),
    ncol = classes
  )

  for (k in seq_len(classes)) {
    out[, k] <- mclust::dmvnorm(
      data = y,
      mean = means[, k],
      sigma = sigma[, , k],
      log = TRUE
    )
  }

  out
}

party_probabilities_by_class <- function(
    gamma,
    z_by_class,
    parties,
    reference_party
) {
  classes <- length(z_by_class)

  result <- vector(
    "list",
    classes
  )

  nonref_parties <- setdiff(
    seq_len(parties),
    reference_party
  )

  for (k in seq_len(classes)) {
    eta_nonref <- z_by_class[[k]] %*%
      gamma[
        ,
        nonref_parties,
        drop = FALSE
      ]

    result[[k]] <- softmax_reference(
      eta_nonref = eta_nonref,
      categories = parties,
      reference_category = reference_party
    )
  }

  result
}

make_joint_objective <- function(
    x_alpha,
    z_by_class,
    log_density,
    party_index,
    weights,
    classes,
    reference_class,
    parties,
    reference_party,
    penalty_mask,
    ridge_sd
) {
  p_alpha <- ncol(x_alpha)
  p_gamma <- ncol(z_by_class[[1]])
  nonref_classes <- setdiff(
    seq_len(classes),
    reference_class
  )
  nonref_parties <- setdiff(
    seq_len(parties),
    reference_party
  )

  function(par, gradient = FALSE) {
    pars <- split_parameters(
      par = par,
      p_alpha = p_alpha,
      classes = classes,
      reference_class = reference_class,
      p_gamma = p_gamma,
      parties = parties,
      reference_party = reference_party
    )

    eta_class_nonref <- x_alpha %*%
      pars$alpha[
        ,
        nonref_classes,
        drop = FALSE
      ]

    pi_class <- softmax_reference(
      eta_nonref = eta_class_nonref,
      categories = classes,
      reference_category = reference_class
    )

    q_party <- party_probabilities_by_class(
      gamma = pars$gamma,
      z_by_class = z_by_class,
      parties = parties,
      reference_party = reference_party
    )

    n <- nrow(x_alpha)

    log_q_observed <- matrix(
      NA_real_,
      nrow = n,
      ncol = classes
    )

    for (k in seq_len(classes)) {
      log_q_observed[, k] <- log(
        pmax(
          q_party[[k]][
            cbind(
              seq_len(n),
              party_index
            )
          ],
          .Machine$double.xmin
        )
      )
    }

    log_joint <- log(
      pmax(
        pi_class,
        .Machine$double.xmin
      )
    ) +
      log_density +
      log_q_observed

    log_mix <- log_sum_exp_rows(
      log_joint
    )

    ridge_penalty <- 0.5 * sum(
      (par[penalty_mask] / ridge_sd)^2
    )

    nll <- -sum(
      weights * log_mix
    ) + ridge_penalty

    if (!gradient) {
      return(nll)
    }

    responsibilities <- exp(
      log_joint - log_mix
    )

    score_alpha <- matrix(
      0,
      nrow = p_alpha,
      ncol = length(nonref_classes)
    )

    for (j in seq_along(nonref_classes)) {
      k <- nonref_classes[[j]]

      score_alpha[, j] <- crossprod(
        x_alpha,
        weights * (
          responsibilities[, k] -
            pi_class[, k]
        )
      )
    }

    score_gamma <- matrix(
      0,
      nrow = p_gamma,
      ncol = length(nonref_parties)
    )

    for (j in seq_along(nonref_parties)) {
      party_j <- nonref_parties[[j]]
      outcome_indicator <- as.numeric(
        party_index == party_j
      )

      score_j <- rep(
        0,
        p_gamma
      )

      for (k in seq_len(classes)) {
        score_j <- score_j +
          crossprod(
            z_by_class[[k]],
            weights *
              responsibilities[, k] *
              (
                outcome_indicator -
                  q_party[[k]][, party_j]
              )
          )
      }

      score_gamma[, j] <- score_j
    }

    gradient_nll <- -c(
      as.vector(score_alpha),
      as.vector(score_gamma)
    )

    gradient_nll[penalty_mask] <-
      gradient_nll[penalty_mask] +
      par[penalty_mask] / (ridge_sd^2)

    gradient_nll
  }
}

###############################################################################
## 7) PARTEIKATEGORIEN SCREENEN UND HARMONISIEREN
###############################################################################

screen_party_categories <- function(
    df_all,
    study,
    outcome_var,
    bundle
) {
  study_value <- as.character(
    study
  )

  outcome_var_value <- as.character(
    outcome_var
  )

  df_country <- df_all %>%
    dplyr::filter(
      .data$election_study_id ==
        .env$study_value
    )

  idx <- match(
    as.character(
      bundle$respondent_ids_step1
    ),
    as.character(
      df_country$respondent_id
    )
  )

  if (anyNA(idx)) {
    stop(
      "Messmodell-IDs konnten beim Partei-Screening nicht zugeordnet werden.",
      call. = FALSE
    )
  }

  indicator_vars <- bundle$indicator_vars_analysis

  dat <- df_country[
    idx,
    ,
    drop = FALSE
  ] %>%
    dplyr::mutate(
      party_raw = harmonize_party_category(
        .data[[outcome_var_value]],
        study = study_value,
        outcome_var = outcome_var_value
      )
    ) %>%
    dplyr::filter(
      !is.na(.data$party_raw),
      if_all(
        all_of(indicator_vars),
        ~ !is.na(.x)
      )
    )

  if (nrow(dat) == 0) {
    return(
      list(
        screening = tibble(),
        keep_categories = character(0)
      )
    )
  }

  screening <- dat %>%
    dplyr::count(
      party_raw,
      name = "n"
    ) %>%
    dplyr::mutate(
      share = n / sum(n),
      effective_n = n,
      pass_count =
        n >= MIN_PARTY_COUNT,
      pass_share =
        share >= MIN_PARTY_SHARE,
      pass_effective_n =
        effective_n >=
          MIN_PARTY_EFFECTIVE_N,
      keep_separate =
        pass_count &
        pass_share &
        pass_effective_n,
      study = study_value,
      outcome_var = outcome_var_value,
      party_label =
        pretty_party_label(
          party_raw,
          outcome_var = outcome_var_value
        )
    ) %>%
    dplyr::arrange(desc(n))

  keep_categories <- screening %>%
    dplyr::filter(keep_separate) %>%
    pull(party_raw)

  list(
    screening = screening,
    keep_categories = keep_categories
  )
}

recode_party_categories <- function(
    x,
    keep_categories,
    study,
    outcome_var
) {
  x <- harmonize_party_category(
    x,
    study = study,
    outcome_var = outcome_var
  )

  dplyr::case_when(
    is.na(x) ~ NA_character_,
    x %in% keep_categories ~ x,
    TRUE ~ OTHER_LABEL
  )
}

###############################################################################
## 8) MODELLSTICHPROBE AUFBAUEN
###############################################################################

build_model_sample <- function(
    df_all,
    bundle,
    study,
    weight_mode,
    outcome_var,
    controls,
    keep_categories
) {
  indicator_vars <- bundle$indicator_vars_analysis
  weight_var <- unname(
    weight_map[[weight_mode]]
  )

  required_vars <- unique(c(
    "respondent_id",
    "election_study_id",
    indicator_vars,
    outcome_var,
    controls,
    if (!is.na(weight_var)) {
      weight_var
    } else {
      character(0)
    }
  ))

  missing_vars <- setdiff(
    required_vars,
    names(df_all)
  )

  if (length(missing_vars) > 0) {
    stop(
      "Fehlende Variablen: ",
      paste(
        missing_vars,
        collapse = ", "
      ),
      call. = FALSE
    )
  }

  df_country <- df_all %>%
    dplyr::filter(
      .data$election_study_id == study
    )

  idx <- match(
    as.character(
      bundle$respondent_ids_step1
    ),
    as.character(
      df_country$respondent_id
    )
  )

  if (anyNA(idx)) {
    stop(
      "Messmodell-IDs konnten nicht vollständig zugeordnet werden.",
      call. = FALSE
    )
  }

  dat <- df_country[
    idx,
    ,
    drop = FALSE
  ] %>%
    dplyr::mutate(
      party_outcome = recode_party_categories(
        .data[[outcome_var]],
        keep_categories =
          keep_categories,
        study = study,
        outcome_var = outcome_var
      )
    ) %>%
    dplyr::filter(
      !is.na(.data$party_outcome),
      if_all(
        all_of(c(
          indicator_vars,
          controls
        )),
        ~ !is.na(.x)
      )
    )

  if (is.na(weight_var)) {
    weights_raw <- rep(
      1,
      nrow(dat)
    )
  } else {
    weights_raw <- suppressWarnings(
      as.numeric(
        dat[[weight_var]]
      )
    )
  }

  valid_weight <- is.finite(
    weights_raw
  ) & weights_raw > 0

  dat <- dat[
    valid_weight,
    ,
    drop = FALSE
  ]

  weights_raw <- weights_raw[
    valid_weight
  ]

  if (nrow(dat) == 0) {
    stop(
      "Keine vollständigen Fälle.",
      call. = FALSE
    )
  }

  weights <- weights_raw /
    mean(weights_raw)

  party_frequency <- dat %>%
    dplyr::count(
      party_outcome,
      name = "n"
    ) %>%
    dplyr::arrange(desc(n))

  valid_categories <- party_frequency %>%
    dplyr::filter(n > 0) %>%
    pull(party_outcome)

  dat <- dat %>%
    dplyr::filter(
      .data$party_outcome %in%
        valid_categories
    ) %>%
    dplyr::mutate(
      party_outcome = factor(
        party_outcome,
        levels = valid_categories
      )
    )

  list(
    data = dat,
    weights_raw = weights_raw,
    weights = weights,
    weight_var = weight_var,
    party_frequency = party_frequency
  )
}

###############################################################################
## 9) VORHERSAGEN UND KONTRASTE
###############################################################################

predict_party_by_profile <- function(
    par,
    newdata,
    controls,
    centers,
    x_control_columns,
    classes,
    reference_class,
    parties,
    reference_party
) {
  x_control <- make_control_matrix(
    data = newdata,
    controls = controls,
    centers = centers,
    columns = x_control_columns
  )

  z_by_class <- make_outcome_design_by_class(
    x_control = x_control,
    classes = classes,
    reference_class = reference_class
  )

  p_alpha <- ncol(x_control)
  p_gamma <- ncol(z_by_class[[1]])

  pars <- split_parameters(
    par = par,
    p_alpha = p_alpha,
    classes = classes,
    reference_class = reference_class,
    p_gamma = p_gamma,
    parties = parties,
    reference_party = reference_party
  )

  party_probabilities_by_class(
    gamma = pars$gamma,
    z_by_class = z_by_class,
    parties = parties,
    reference_party = reference_party
  )
}

summarise_profile_party_probabilities <- function(
    probabilities_by_class,
    weights,
    party_levels,
    labels_study,
    outcome_var
) {
  purrr::map_dfr(
    seq_along(probabilities_by_class),
    function(k) {
      average_probability <- colSums(
        probabilities_by_class[[k]] *
          weights
      ) / sum(weights)

      tibble(
        class = k,
        profile =
          labels_study[[as.character(k)]],
        party = party_levels,
        party_label =
          pretty_party_label(
            party_levels,
            outcome_var = outcome_var
          ),
        probability =
          average_probability
      )
    }
  )
}

###############################################################################
## 10) ABBILDUNGEN
###############################################################################

format_control_list <- function(controls) {
  labels <- unname(
    control_labels[
      controls
    ]
  )

  labels <- labels[
    !is.na(labels)
  ]

  if (length(labels) == 0) {
    return("keine")
  }

  paste(
    labels,
    collapse = ", "
  )
}

make_probability_caption <- function(
    n,
    controls
) {
  paste(
    paste0(
      "Die Punkte zeigen die durchschnittlich erwartete Wahrscheinlichkeit ",
      "der jeweiligen Parteikategorie für Personen des genannten Demokratieprofils."
    ),
    paste0(
      "Dicke Linien umfassen die mittleren 50 %, dünne Linien 95 % ",
      "der simulierten Schätzwerte."
    ),
    paste0(
      "Innerhalb jeder Parteivariable ergeben die Wahrscheinlichkeiten aller ",
      "dargestellten Antwortkategorien zusammen 100 %."
    ),
    paste0(
      "Kontrollvariablen: ",
      format_control_list(
        controls
      ),
      "."
    ),
    paste0(
      "N der Analyse: ",
      format_n(n)
    ),
    sep = "\n"
  )
}

make_contrast_caption <- function(
    n,
    reference_profile,
    controls
) {
  paste(
    paste0(
      "Die Punkte zeigen, um wie viele Prozentpunkte sich die erwartete ",
      "Parteiwahrscheinlichkeit gegenüber dem Referenzprofil unterscheidet."
    ),
    paste0(
      "Positive Werte bezeichnen eine höhere, negative Werte eine niedrigere ",
      "Parteiwahrscheinlichkeit als im Referenzprofil."
    ),
    paste0(
      "Dicke Linien umfassen die mittleren 50 %, dünne Linien 95 % ",
      "der simulierten Schätzwerte."
    ),
    paste0(
      "Referenzprofil: ",
      reference_profile,
      "."
    ),
    paste0(
      "Kontrollvariablen: ",
      format_control_list(
        controls
      ),
      "."
    ),
    paste0(
      "N der Analyse: ",
      format_n(n)
    ),
    sep = "\n"
  )
}

###############################################################################
## 11) DATEN LADEN UND AUSGANGSVARIABLEN PRÜFEN
###############################################################################

if (!file.exists(PATH_ANALYSIS)) {
  stop(
    "Gemeinsamer Analysedatensatz fehlt:\n",
    PATH_ANALYSIS,
    call. = FALSE
  )
}

df_all <- readRDS(
  PATH_ANALYSIS
)

required_base_vars <- unique(c(
  "respondent_id",
  "election_study_id",
  unlist(
    OUTCOME_CONFIG$outcome_var
  ),
  CONTROLS_P2,
  unname(
    weight_map[
      !is.na(weight_map)
    ]
  )
))

variable_availability <- tibble(
  variable = required_base_vars,
  available =
    required_base_vars %in%
      names(df_all)
)

write_csv(
  variable_availability,
  file.path(
    DIR_GLOBAL,
    "00_input_variable_availability.csv"
  )
)

missing_required <- variable_availability %>%
  dplyr::filter(!available)

if (nrow(missing_required) > 0) {
  warning(
    "Im durch Skript 04 vorbereiteten Datensatz fehlen Variablen: ",
    paste(
      missing_required$variable,
      collapse = ", "
    ),
    call. = FALSE
  )
}

# Nur vorhandene Outcomes werden analysiert.
OUTCOME_CONFIG_ACTIVE <- OUTCOME_CONFIG %>%
  dplyr::filter(
    outcome_var %in% names(df_all)
  )

if (nrow(OUTCOME_CONFIG_ACTIVE) == 0) {
  stop(
    "Keine der vorgesehenen Parteivariablen ist im Analysedatensatz vorhanden.",
    call. = FALSE
  )
}

###############################################################################
## 12) PARTEIKATEGORIEN EINMALIG SCREENEN
###############################################################################

party_screening_list <- list()
party_category_map <- list()

for (study_i in STUDIES) {
  bundle_path_i <- file.path(
    DIR_BUNDLES,
    paste0(
      "twostep_measurement_bundle_",
      study_i,
      ".rds"
    )
  )

  if (!file.exists(bundle_path_i)) {
    stop(
      "Messmodell-Bundle fehlt: ",
      bundle_path_i,
      call. = FALSE
    )
  }

  bundle_i <- readRDS(
    bundle_path_i
  )

  for (outcome_i in OUTCOME_CONFIG_ACTIVE$outcome_var) {
    screen_i <- screen_party_categories(
      df_all = df_all,
      study = study_i,
      outcome_var = outcome_i,
      bundle = bundle_i
    )

    key_i <- paste(
      study_i,
      outcome_i,
      sep = "__"
    )

    party_category_map[[key_i]] <-
      screen_i$keep_categories

    if (nrow(screen_i$screening) > 0) {
      party_screening_list[[key_i]] <-
        screen_i$screening
    }
  }
}

# Länderspezifische Harmonisierung der in den vier Vergleichsvariablen
# separat ausgewiesenen Parteien.
#
# 1. Ausgangspunkt ist die Vereinigungsmenge der separat ausgewiesenen
#    Parteien aus aktueller und vorheriger Wahlentscheidung.
# 2. NEOS (Österreich) beziehungsweise Greek Solution (Griechenland) werden
#    ergänzt, sofern sie in der jeweiligen Variable beobachtet werden.
# 3. Parteinähe und beste Repräsentation dürfen nur Parteien separat
#    ausweisen, die zum harmonisierten Wahlparteienset gehören.
# 4. Eine Partei kann nur in einem Outcome modelliert werden, wenn dort
#    mindestens ein beobachteter Fall vorliegt. Kategorien mit N = 0 können
#    nicht künstlich in ein multinomiales Modell aufgenommen werden.

party_harmonization_log <- list()

for (study_i in STUDIES) {
  election_keys_i <- paste(
    study_i,
    ELECTION_OUTCOMES,
    sep = "__"
  )

  election_set_i <- unique(
    unlist(
      party_category_map[
        election_keys_i
      ],
      use.names = FALSE
    )
  )

  election_set_i <- setdiff(
    election_set_i,
    c(
      OTHER_LABEL,
      "DID_NOT_VOTE"
    )
  )

  forced_i <- FORCED_COMPARISON_PARTIES[[
    study_i
  ]]

  comparison_outcomes_i <- c(
    ELECTION_OUTCOMES,
    CLOSENESS_OUTCOMES
  )

  # Parteien dürfen nur erzwungen werden, wenn sie wenigstens in einer der
  # relevanten Variablen tatsächlich vorkommen.
  observed_any_i <- party_screening_list %>%
    purrr::keep(
      ~ nrow(.x) > 0 &&
        unique(.x$study) == study_i &&
        unique(.x$outcome_var) %in%
          comparison_outcomes_i
    ) %>%
    purrr::map(
      ~ .x$party_raw[
        .x$n > 0
      ]
    ) %>%
    unlist(
      use.names = FALSE
    ) %>%
    unique()

  forced_observed_i <- intersect(
    forced_i,
    observed_any_i
  )

  harmonized_election_set_i <- unique(
    c(
      election_set_i,
      forced_observed_i
    )
  )

  for (outcome_i in comparison_outcomes_i) {
    key_i <- paste(
      study_i,
      outcome_i,
      sep = "__"
    )

    screening_i <- party_screening_list[[
      key_i
    ]]

    if (
      is.null(screening_i) ||
      nrow(screening_i) == 0
    ) {
      next
    }

    observed_i <- screening_i$party_raw[
      screening_i$n > 0
    ]

    original_keep_i <- party_category_map[[
      key_i
    ]]

    if (outcome_i %in% ELECTION_OUTCOMES) {
      final_keep_i <- unique(
        c(
          original_keep_i,
          intersect(
            forced_observed_i,
            observed_i
          )
        )
      )
    } else {
      final_keep_i <- intersect(
        harmonized_election_set_i,
        observed_i
      )
    }

    final_keep_i <- setdiff(
      final_keep_i,
      c(
        OTHER_LABEL,
        "DID_NOT_VOTE"
      )
    )

    # Nichtwahl bleibt bei Wahlvariablen als eigenständige Kategorie erhalten,
    # sofern sie das ursprüngliche Screening bestanden hat.
    if (
      outcome_i %in% ELECTION_OUTCOMES &&
      "DID_NOT_VOTE" %in%
        original_keep_i
    ) {
      final_keep_i <- c(
        final_keep_i,
        "DID_NOT_VOTE"
      )
    }

    party_category_map[[
      key_i
    ]] <- unique(
      final_keep_i
    )

    party_harmonization_log[[
      key_i
    ]] <- tibble(
      study = study_i,
      outcome_var = outcome_i,
      party_raw = screening_i$party_raw,
      party_label = pretty_party_label(
        screening_i$party_raw,
        outcome_var = outcome_i
      ),
      n = screening_i$n,
      passed_original_screening =
        screening_i$party_raw %in%
        original_keep_i,
      in_harmonized_election_set =
        screening_i$party_raw %in%
        harmonized_election_set_i,
      forced_comparison_party =
        screening_i$party_raw %in%
        forced_observed_i,
      kept_in_final_model =
        screening_i$party_raw %in%
        final_keep_i
    )
  }
}

party_screening_all <- bind_rows(
  party_screening_list
) %>%
  dplyr::left_join(
    bind_rows(
      party_harmonization_log
    ) %>%
      dplyr::select(
        study,
        outcome_var,
        party_raw,
        passed_original_screening,
        in_harmonized_election_set,
        forced_comparison_party,
        kept_in_final_model
      ),
    by = c(
      "study",
      "outcome_var",
      "party_raw"
    )
  )

write_csv(
  bind_rows(
    party_harmonization_log
  ),
  file.path(
    DIR_GLOBAL,
    "02_party_harmonization_log.csv"
  )
)

write_csv(
  party_screening_all,
  file.path(
    DIR_GLOBAL,
    "01_party_category_screening.csv"
  )
)

###############################################################################
## 13) EIN MODELL SCHÄTZEN
###############################################################################

run_one_party_model <- function(
    study,
    weight_mode,
    outcome_var,
    outcome_label,
    specification
) {
  study_value <- as.character(study)
  weight_value <- as.character(weight_mode)
  outcome_value <- as.character(outcome_var)
  outcome_label_value <- as.character(outcome_label)
  specification_value <- as.character(specification)

  cat("\n============================================================\n")
  cat(
    "Two-Step-Parteimodell: ",
    study_value,
    " | ",
    weight_value,
    " | ",
    outcome_value,
    " | ",
    specification_value,
    "\n",
    sep = ""
  )
  cat("============================================================\n")

  controls <- if (
    specification_value == "P1"
  ) {
    CONTROLS_P1
  } else {
    CONTROLS_P2
  }

  controls <- controls[
    controls %in% names(df_all)
  ]

  reference_class <- unname(
    REFERENCE_CLASS[[study_value]]
  )

  labels_study <- class_labels[[study_value]]

  # Als eigene skalare Objekte speichern. Innerhalb von dplyr::mutate()
  # kann eine neu erzeugte Spalte gleichen Namens sonst das Objekt aus der
  # Funktionsumgebung überdecken.
  reference_class_value <- reference_class
  reference_profile_value <- labels_study[[
    as.character(reference_class_value)
  ]]

  bundle_path <- file.path(
    DIR_BUNDLES,
    paste0(
      "twostep_measurement_bundle_",
      study_value,
      ".rds"
    )
  )

  bundle <- readRDS(
    bundle_path
  )

  classes <- bundle$classes
  indicator_vars <-
    bundle$indicator_vars_analysis

  category_key <- paste(
    study_value,
    outcome_value,
    sep = "__"
  )

  keep_categories <-
    party_category_map[[category_key]]

  if (
    is.null(keep_categories) ||
    length(keep_categories) == 0
  ) {
    stop(
      "Keine separat ausweisbare Parteikategorie nach Screening.",
      call. = FALSE
    )
  }

  sample_obj <- build_model_sample(
    df_all = df_all,
    bundle = bundle,
    study = study_value,
    weight_mode = weight_value,
    outcome_var = outcome_value,
    controls = controls,
    keep_categories = keep_categories
  )

  dat <- sample_obj$data
  weights_raw <- sample_obj$weights_raw
  weights <- sample_obj$weights

  party_levels <- levels(
    dat$party_outcome
  )

  parties <- length(
    party_levels
  )

  if (parties < MIN_OUTCOME_CATEGORIES) {
    stop(
      "Weniger als zwei Parteikategorien in der Modellstichprobe.",
      call. = FALSE
    )
  }

  # Größte Kategorie als numerisch stabile Referenz.
  party_counts <- table(
    dat$party_outcome
  )

  reference_party_label <- names(
    which.max(party_counts)
  )

  reference_party <- match(
    reference_party_label,
    party_levels
  )

  centers <- list(
    age = if ("age_clean" %in% controls) {
      weighted.mean(
        dat$age_clean,
        w = weights
      )
    } else {
      NULL
    },
    income = if (
      "hh_income_rank" %in% controls
    ) {
      weighted.mean(
        dat$hh_income_rank,
        w = weights
      )
    } else {
      NULL
    },
    left_right = if (
      "left_right_clean" %in% controls
    ) {
      weighted.mean(
        dat$left_right_clean,
        w = weights
      )
    } else {
      NULL
    }
  )

  x_control <- make_control_matrix(
    data = dat,
    controls = controls,
    centers = centers
  )

  if (qr(x_control)$rank < ncol(x_control)) {
    stop(
      "Kontrollmatrix ist nicht vollrangig.",
      call. = FALSE
    )
  }

  z_by_class <- make_outcome_design_by_class(
    x_control = x_control,
    classes = classes,
    reference_class = reference_class
  )

  y_measurement <- as.matrix(
    dat[
      ,
      indicator_vars,
      drop = FALSE
    ]
  )

  storage.mode(
    y_measurement
  ) <- "double"

  log_density <- make_log_densities(
    y = y_measurement,
    means = bundle$means,
    sigma = bundle$covariance
  )

  party_index <- as.integer(
    dat$party_outcome
  )

  p_alpha <- ncol(
    x_control
  )

  p_gamma <- ncol(
    z_by_class[[1]]
  )

  n_alpha <- p_alpha *
    (classes - 1L)

  n_gamma <- p_gamma *
    (parties - 1L)

  # Alpha: Intercepts unbestraft, Kontrollslopes regularisiert.
  alpha_penalty <- rep(
    colnames(x_control) != "(Intercept)",
    times = classes - 1L
  )

  # Gamma: Outcome-Intercepts unbestraft; Profil- und Kontrollkoeffizienten
  # werden schwach regularisiert.
  gamma_penalty <- rep(
    colnames(z_by_class[[1]]) != "(Intercept)",
    times = parties - 1L
  )

  penalty_mask <- c(
    alpha_penalty,
    gamma_penalty
  )

  objective <- make_joint_objective(
    x_alpha = x_control,
    z_by_class = z_by_class,
    log_density = log_density,
    party_index = party_index,
    weights = weights,
    classes = classes,
    reference_class = reference_class,
    parties = parties,
    reference_party = reference_party,
    penalty_mask = penalty_mask,
    ridge_sd = RIDGE_SD
  )

  ###########################################################################
  ## Startwerte
  ###########################################################################

  alpha_start <- matrix(
    0,
    nrow = p_alpha,
    ncol = classes - 1L
  )

  nonref_classes <- setdiff(
    seq_len(classes),
    reference_class
  )

  for (j in seq_along(nonref_classes)) {
    k <- nonref_classes[[j]]

    alpha_start[1, j] <- log(
      bundle$mixing_proportions_step1[k] /
        bundle$mixing_proportions_step1[
          reference_class
        ]
    )
  }

  gamma_start <- matrix(
    0,
    nrow = p_gamma,
    ncol = parties - 1L
  )

  nonref_parties <- setdiff(
    seq_len(parties),
    reference_party
  )

  observed_party_proportions <- as.numeric(
    party_counts
  ) / sum(
    party_counts
  )

  for (j in seq_along(nonref_parties)) {
    party_j <- nonref_parties[[j]]

    gamma_start[1, j] <- log(
      observed_party_proportions[party_j] /
        observed_party_proportions[
          reference_party
        ]
    )
  }

  par_start <- c(
    as.vector(alpha_start),
    as.vector(gamma_start)
  )

  ###########################################################################
  ## Optimierung
  ###########################################################################

  fit_initial <- optim(
    par = par_start,
    fn = function(par) {
      objective(
        par,
        gradient = FALSE
      )
    },
    gr = function(par) {
      objective(
        par,
        gradient = TRUE
      )
    },
    method = "BFGS",
    control = list(
      maxit = MAXIT,
      reltol = 1e-10,
      trace = 0
    )
  )

  fit_refined <- optim(
    par = fit_initial$par,
    fn = function(par) {
      objective(
        par,
        gradient = FALSE
      )
    },
    gr = function(par) {
      objective(
        par,
        gradient = TRUE
      )
    },
    method = "BFGS",
    control = list(
      maxit = MAXIT,
      reltol = 1e-12,
      trace = 0
    )
  )

  par_hat <- fit_refined$par

  gradient_hat <- objective(
    par_hat,
    gradient = TRUE
  )

  max_abs_gradient <- max(
    abs(
      gradient_hat
    )
  )

  hessian_nll <- optimHess(
    par = par_hat,
    fn = function(par) {
      objective(
        par,
        gradient = FALSE
      )
    },
    gr = function(par) {
      objective(
        par,
        gradient = TRUE
      )
    }
  )

  hessian_symmetric <- (
    hessian_nll +
      t(hessian_nll)
  ) / 2

  hessian_eigenvalues <- eigen(
    hessian_symmetric,
    symmetric = TRUE,
    only.values = TRUE
  )$values

  hessian_tolerance <- max(
    abs(
      hessian_eigenvalues
    )
  ) * 1e-8

  hessian_rank <- sum(
    hessian_eigenvalues >
      hessian_tolerance
  )

  vcov_model <- safe_inverse(
    hessian_symmetric,
    "Hesse-Matrix"
  )

  ###########################################################################
  ## Robuste Sandwich-Kovarianz
  ###########################################################################

  # Individuelle Scores werden numerisch aus der unpenalisierten
  # Einzelbeobachtungs-Likelihood approximiert.
  individual_score <- function(
      par,
      i
  ) {
    objective_i <- make_joint_objective(
      x_alpha = x_control[
        i,
        ,
        drop = FALSE
      ],
      z_by_class = purrr::map(
        z_by_class,
        ~ .x[
          i,
          ,
          drop = FALSE
        ]
      ),
      log_density = log_density[
        i,
        ,
        drop = FALSE
      ],
      party_index = party_index[i],
      weights = 1,
      classes = classes,
      reference_class = reference_class,
      parties = parties,
      reference_party = reference_party,
      penalty_mask = rep(
        FALSE,
        length(par)
      ),
      ridge_sd = RIDGE_SD
    )

    -objective_i(
      par,
      gradient = TRUE
    ) * weights[i]
  }

  score_matrix <- t(
    vapply(
      seq_len(nrow(dat)),
      function(i) {
        individual_score(
          par_hat,
          i
        )
      },
      numeric(
        length(par_hat)
      )
    )
  )

  bread <- vcov_model
  meat <- crossprod(
    score_matrix
  )

  hc1_factor <- nrow(dat) /
    max(
      nrow(dat) -
        length(par_hat),
      1
    )

  vcov_robust <- bread %*%
    (
      hc1_factor *
        meat
    ) %*%
    bread

  vcov_robust <- (
    vcov_robust +
      t(vcov_robust)
  ) / 2

  ###########################################################################
  ## Punktschätzungen
  ###########################################################################

  predicted_by_class <- predict_party_by_profile(
    par = par_hat,
    newdata = dat,
    controls = controls,
    centers = centers,
    x_control_columns =
      colnames(x_control),
    classes = classes,
    reference_class = reference_class,
    parties = parties,
    reference_party = reference_party
  )

  probability_point <- summarise_profile_party_probabilities(
    probabilities_by_class =
      predicted_by_class,
    weights = weights,
    party_levels = party_levels,
    labels_study = labels_study,
    outcome_var = outcome_value
  )

  reference_profile_probabilities <-
    probability_point %>%
    dplyr::filter(
      class == reference_class
    ) %>%
    dplyr::select(
      party,
      reference_probability =
        probability
    )

  contrast_point <- probability_point %>%
    dplyr::left_join(
      reference_profile_probabilities,
      by = "party"
    ) %>%
    dplyr::mutate(
      difference =
        probability -
        reference_probability
    )

  ###########################################################################
  ## Simulationsintervalle
  ###########################################################################

  set.seed(
    SEED +
      match(
        study_value,
        STUDIES
      ) * 100000L +
      match(
        weight_value,
        names(weight_map)
      ) * 10000L +
      match(
        outcome_value,
        OUTCOME_CONFIG_ACTIVE$outcome_var
      ) * 100L +
      match(
        specification_value,
        SPECIFICATIONS
      )
  )

  vcov_for_draws <- make_psd(
    vcov_robust
  )

  parameter_draws <- MASS::mvrnorm(
    n = N_SIM_DRAWS,
    mu = par_hat,
    Sigma = vcov_for_draws
  )

  probability_draws <- vector(
    "list",
    N_SIM_DRAWS
  )

  for (draw_i in seq_len(N_SIM_DRAWS)) {
    pred_draw <- predict_party_by_profile(
      par = parameter_draws[
        draw_i,
      ],
      newdata = dat,
      controls = controls,
      centers = centers,
      x_control_columns =
        colnames(x_control),
      classes = classes,
      reference_class = reference_class,
      parties = parties,
      reference_party = reference_party
    )

    probability_draws[[draw_i]] <-
      summarise_profile_party_probabilities(
        probabilities_by_class =
          pred_draw,
        weights = weights,
        party_levels = party_levels,
        labels_study = labels_study,
        outcome_var = outcome_value
      ) %>%
      dplyr::mutate(
        draw = draw_i
      )
  }

  probability_draws_df <- bind_rows(
    probability_draws
  )

  probability_summary <- probability_draws_df %>%
    dplyr::group_by(
      class,
      profile,
      party,
      party_label
    ) %>%
    dplyr::summarise(
      conf_low_95 =
        quantile(probability, 0.025),
      conf_low_50 =
        quantile(probability, 0.25),
      median =
        median(probability),
      conf_high_50 =
        quantile(probability, 0.75),
      conf_high_95 =
        quantile(probability, 0.975),
      .groups = "drop"
    ) %>%
    dplyr::left_join(
      probability_point,
      by = c(
        "class",
        "profile",
        "party",
        "party_label"
      )
    ) %>%
    dplyr::mutate(
      study = study_value,
      country_label =
        country_labels[[study_value]],
      outcome_var = outcome_value,
      outcome_label =
        outcome_label_value,
      weight_mode = weight_value,
      weight_label =
        weight_labels[[weight_value]],
      specification =
        specification_value,
      n = nrow(dat)
    )

  contrast_draws_df <- probability_draws_df %>%
    dplyr::group_by(draw, party) %>%
    dplyr::mutate(
      reference_probability =
        probability[
          class == reference_class
        ],
      difference =
        probability -
        reference_probability
    ) %>%
    ungroup()

  contrast_summary <- contrast_draws_df %>%
    dplyr::filter(
      class != reference_class
    ) %>%
    dplyr::group_by(
      class,
      profile,
      party,
      party_label
    ) %>%
    dplyr::summarise(
      conf_low_95 =
        quantile(difference, 0.025),
      conf_low_50 =
        quantile(difference, 0.25),
      median =
        median(difference),
      conf_high_50 =
        quantile(difference, 0.75),
      conf_high_95 =
        quantile(difference, 0.975),
      probability_positive =
        mean(difference > 0),
      probability_negative =
        mean(difference < 0),
      .groups = "drop"
    ) %>%
    dplyr::left_join(
      contrast_point %>%
        dplyr::filter(
          class != reference_class
        ) %>%
        dplyr::select(
          class,
          profile,
          party,
          party_label,
          difference
        ),
      by = c(
        "class",
        "profile",
        "party",
        "party_label"
      )
    ) %>%
    dplyr::mutate(
      clear_95 =
        conf_low_95 > 0 |
        conf_high_95 < 0,
      study = study_value,
      country_label =
        country_labels[[study_value]],
      outcome_var = outcome_value,
      outcome_label =
        outcome_label_value,
      weight_mode = weight_value,
      weight_label =
        weight_labels[[weight_value]],
      specification =
        specification_value,
      reference_class =
        .env$reference_class_value,
      reference_profile =
        .env$reference_profile_value,
      n = nrow(dat)
    )

  ###########################################################################
  ## Diagnosen
  ###########################################################################

  probability_sum_check <- probability_summary %>%
    dplyr::group_by(class, profile) %>%
    dplyr::summarise(
      probability_sum =
        sum(probability),
      deviation_from_one =
        probability_sum - 1,
      .groups = "drop"
    )

  contrast_sum_check <- contrast_summary %>%
    dplyr::group_by(class, profile) %>%
    dplyr::summarise(
      contrast_sum =
        sum(difference),
      .groups = "drop"
    )

  diagnostics <- tibble(
    study = study_value,
    outcome_var = outcome_value,
    outcome_label =
      outcome_label_value,
    weight_mode = weight_value,
    specification =
      specification_value,
    n = nrow(dat),
    effective_weighted_n =
      effective_n(weights_raw),
    classes = classes,
    party_categories = parties,
    party_levels = paste(
      party_levels,
      collapse = " | "
    ),
    reference_party =
      reference_party_label,
    reference_profile =
      reference_profile_value,
    controls = paste(
      controls,
      collapse = " | "
    ),
    parameters =
      length(par_hat),
    ridge_sd = RIDGE_SD,
    convergence_code_initial =
      fit_initial$convergence,
    convergence_code_refined =
      fit_refined$convergence,
    maximum_absolute_gradient =
      max_abs_gradient,
    gradient_status =
      gradient_status(
        max_abs_gradient
      ),
    hessian_minimum_eigenvalue =
      min(
        hessian_eigenvalues
      ),
    hessian_rank =
      hessian_rank,
    hessian_dimension =
      length(
        hessian_eigenvalues
      ),
    hessian_full_rank =
      hessian_rank ==
        length(
          hessian_eigenvalues
        ),
    hessian_positive_definite =
      all(
        hessian_eigenvalues > 0
      ),
    maximum_probability_sum_deviation =
      max(
        abs(
          probability_sum_check$
            deviation_from_one
        )
      ),
    maximum_contrast_sum_deviation =
      max(
        abs(
          contrast_sum_check$
            contrast_sum
        )
      ),
    penalized_log_likelihood =
      -fit_refined$value
  )

  ###########################################################################
  ## Outputordner
  ###########################################################################

  dir_model <- file.path(
    DIR_OUT_ROOT,
    study_value,
    weight_value,
    outcome_value,
    specification_value
  )

  dirs <- list(
    results = file.path(
      dir_model,
      "results"
    ),
    tables = file.path(
      dir_model,
      "tables"
    ),
    plots = file.path(
      dir_model,
      "plots"
    ),
    objects = file.path(
      dir_model,
      "objects"
    )
  )

  purrr::walk(
    dirs,
    dir.create,
    recursive = TRUE,
    showWarnings = FALSE
  )

  write_csv(
    sample_obj$party_frequency,
    file.path(
      dirs$tables,
      "party_category_frequencies.csv"
    )
  )

  write_csv(
    diagnostics,
    file.path(
      dirs$tables,
      "fit_diagnostics.csv"
    )
  )

  write_csv(
    probability_summary,
    file.path(
      dirs$results,
      "party_probabilities_by_profile.csv"
    )
  )

  write_csv(
    contrast_summary,
    file.path(
      dirs$results,
      "party_probability_contrasts.csv"
    )
  )

  write_csv(
    probability_sum_check,
    file.path(
      dirs$tables,
      "party_probability_sum_check.csv"
    )
  )

  write_csv(
    contrast_sum_check,
    file.path(
      dirs$tables,
      "party_contrast_sum_check.csv"
    )
  )

  ###########################################################################
  ## Plot 1: Parteiwahrscheinlichkeiten nach Profil
  ###########################################################################

  probability_plot_data <-
    probability_summary %>%
    dplyr::mutate(
      party_label = factor(
        party_label,
        levels = rev(
          unique(
            party_label[
              order(
                probability,
                decreasing = TRUE
              )
            ]
          )
        )
      ),
      profile_display =
        str_wrap(
          profile,
          width = 28
        )
    )

  # Abbildungen werden bewusst nicht in diesem Skript erzeugt.
  # Dafür ist 06_02_plot_nominal_party_results_all_cases_v2.R zuständig.

  # Eindeutiger Dateistamm für das gespeicherte Fit-Objekt. In der früheren
  # Fassung wurde dieser zusammen mit dem Plotblock entfernt, obwohl er auch
  # für das Speichern der Modelle benötigt wird.
  file_stub <- paste(
    study_value,
    outcome_value,
    weight_value,
    specification_value,
    sep = "_"
  )

  ###########################################################################
  ## Fit-Objekt speichern
  ###########################################################################

  fit_object <- list(
    study = study_value,
    outcome_var = outcome_value,
    outcome_label =
      outcome_label_value,
    weight_mode = weight_value,
    specification =
      specification_value,
    controls = controls,
    centers = centers,
    class_labels =
      labels_study,
    reference_class =
      reference_class,
    party_levels =
      party_levels,
    reference_party =
      reference_party,
    reference_party_label =
      reference_party_label,
    coefficients =
      par_hat,
    vcov_model =
      vcov_model,
    vcov_robust =
      vcov_robust,
    hessian_nll =
      hessian_nll,
    diagnostics =
      diagnostics,
    party_probabilities =
      probability_summary,
    party_contrasts =
      contrast_summary,
    measurement_bundle_path =
      bundle_path,
    input_data_path =
      PATH_ANALYSIS
  )

  saveRDS(
    fit_object,
    file.path(
      dirs$objects,
      paste0(
        "twostep_party_fit_",
        file_stub,
        ".rds"
      )
    )
  )

  cat(
    "✓ abgeschlossen | N = ",
    nrow(dat),
    " | Parteien = ",
    parties,
    " | max|Gradient| = ",
    signif(
      max_abs_gradient,
      4
    ),
    " | ",
    gradient_status(
      max_abs_gradient
    ),
    " | Hessianrang = ",
    hessian_rank,
    "/",
    length(
      hessian_eigenvalues
    ),
    "\n",
    sep = ""
  )

  list(
    diagnostics = diagnostics,
    probabilities =
      probability_summary,
    contrasts =
      contrast_summary,
    probability_sum_check =
      probability_sum_check,
    contrast_sum_check =
      contrast_sum_check
  )
}

###############################################################################
## 14) MODELLRASTER ERZEUGEN
###############################################################################

run_grid <- tidyr::crossing(
  RUN_CONFIG,
  OUTCOME_CONFIG_ACTIVE,
  specification =
    SPECIFICATIONS
) %>%
  # Die ursprüngliche Outcome-Reihenfolge bleibt für die Seeds erhalten.
  dplyr::filter(weight_mode == "demographic_weighted", specification == "P2",
                outcome_var %in% c(ELECTION_OUTCOMES, CLOSENESS_OUTCOMES))

if (isTRUE(TEST_MODE)) {
  run_grid <- run_grid %>%
    dplyr::filter(
      study == TEST_STUDY,
      outcome_var %in%
        TEST_OUTCOMES,
      weight_mode ==
        TEST_WEIGHT_MODE,
      specification ==
        TEST_SPECIFICATION
    )
}

write_csv(
  run_grid,
  file.path(
    DIR_GLOBAL,
    "02_model_run_grid.csv"
  )
)

###############################################################################
## 15) ALLE MODELLE AUSFÜHREN
###############################################################################

all_results <- vector(
  "list",
  nrow(run_grid)
)

failed_models <- list()

for (run_i in seq_len(nrow(run_grid))) {
  result_i <- tryCatch(
    run_one_party_model(
      study =
        run_grid$study[[run_i]],
      weight_mode =
        run_grid$weight_mode[[run_i]],
      outcome_var =
        run_grid$outcome_var[[run_i]],
      outcome_label =
        run_grid$outcome_label[[run_i]],
      specification =
        run_grid$specification[[run_i]]
    ),
    error = function(e) {
      failed_models[[
        length(failed_models) + 1L
      ]] <<- tibble(
        study =
          run_grid$study[[run_i]],
        weight_mode =
          run_grid$weight_mode[[run_i]],
        outcome_var =
          run_grid$outcome_var[[run_i]],
        specification =
          run_grid$specification[[run_i]],
        error_message =
          conditionMessage(e)
      )

      message(
        "FEHLER: ",
        run_grid$study[[run_i]],
        " | ",
        run_grid$weight_mode[[run_i]],
        " | ",
        run_grid$outcome_var[[run_i]],
        " | ",
        run_grid$specification[[run_i]],
        " | ",
        conditionMessage(e)
      )

      NULL
    }
  )

  all_results[[run_i]] <- result_i
}

successful_results <- purrr::compact(
  all_results
)

failed_models_df <- bind_rows(
  failed_models
)

write_csv(
  failed_models_df,
  file.path(
    DIR_GLOBAL,
    "15_failed_models.csv"
  )
)

if (length(successful_results) == 0) {
  stop(
    "Kein Parteimodell wurde erfolgreich geschätzt.",
    call. = FALSE
  )
}

###############################################################################
## 16) GLOBALE OUTPUTS
###############################################################################

diagnostics_all <- bind_rows(
  purrr::map(
    successful_results,
    "diagnostics"
  )
)

probabilities_all <- bind_rows(
  purrr::map(
    successful_results,
    "probabilities"
  )
)

contrasts_all <- bind_rows(
  purrr::map(
    successful_results,
    "contrasts"
  )
)

probability_sum_checks_all <- bind_rows(
  purrr::map(
    successful_results,
    "probability_sum_check"
  )
)

contrast_sum_checks_all <- bind_rows(
  purrr::map(
    successful_results,
    "contrast_sum_check"
  )
)

write_csv(
  diagnostics_all,
  file.path(
    DIR_GLOBAL,
    "10_all_fit_diagnostics.csv"
  )
)

write_csv(
  probabilities_all,
  file.path(
    DIR_GLOBAL,
    "11_all_party_probabilities_by_profile.csv"
  )
)

write_csv(
  contrasts_all,
  file.path(
    DIR_GLOBAL,
    "12_all_party_probability_contrasts.csv"
  )
)

write_csv(
  probability_sum_checks_all,
  file.path(
    DIR_GLOBAL,
    "13_all_party_probability_sum_checks.csv"
  )
)

write_csv(
  contrast_sum_checks_all,
  file.path(
    DIR_GLOBAL,
    "14_all_party_contrast_sum_checks.csv"
  )
)

model_overview <- diagnostics_all %>%
  dplyr::mutate(
    numerical_status = case_when(
      convergence_code_refined != 0 ~
        "Optimierung prüfen",
      !hessian_full_rank ~
        "Hesse-Matrix prüfen",
      gradient_status == "prüfen" ~
        "Gradient prüfen",
      TRUE ~
        "numerisch akzeptabel"
    )
  ) %>%
  dplyr::select(
    study,
    outcome_var,
    weight_mode,
    specification,
    n,
    effective_weighted_n,
    classes,
    party_categories,
    parameters,
    convergence_code_refined,
    maximum_absolute_gradient,
    gradient_status,
    hessian_full_rank,
    hessian_positive_definite,
    maximum_probability_sum_deviation,
    maximum_contrast_sum_deviation,
    numerical_status
  )

write_csv(
  model_overview,
  file.path(
    DIR_GLOBAL,
    "16_model_overview.csv"
  )
)

###############################################################################
## 17) HINWEIS ZUR PLOTERSTELLUNG
###############################################################################

cat(
  "\nDie Modellschätzung ist abgeschlossen. Abbildungen werden separat mit ",
  "06_02_plot_nominal_party_results_all_cases_v2.R erzeugt.\n",
  sep = ""
)

###############################################################################
## 18) ABSCHLUSSAUSGABE
###############################################################################

cat("\n============================================================\n")
cat("NOMINALE TWO-STEP-PARTEIANALYSE ABGESCHLOSSEN\n")
cat("============================================================\n\n")

print(
  model_overview,
  n = Inf,
  width = Inf
)

cat(
  "\nErfolgreiche Modelle: ",
  nrow(model_overview),
  " von ",
  nrow(run_grid),
  "\n",
  sep = ""
)

cat(
  "Fehlgeschlagene Modelle: ",
  nrow(failed_models_df),
  "\n",
  sep = ""
)

if (nrow(failed_models_df) > 0) {
  print(
    failed_models_df,
    n = Inf,
    width = Inf
  )
}

cat(
  "\nGlobale Outputs:\n",
  DIR_GLOBAL,
  "\n",
  sep = ""
)

cat(
  "\nKeine Ausgangsvariable wurde in diesem Skript neu erzeugt oder überschrieben.\n"
)
# @ende

# rq3-10  Parteivariablen – Abbildungen ----
# @schritt rq3-10
source(if (file.exists("analysis/_activate_manuscript_exports.R")) "analysis/_activate_manuscript_exports.R" else "_activate_manuscript_exports.R")

###############################################################################
## DISS_2026 — 06_02_PLOT_NOMINAL_PARTY_RESULTS_ALL_CASES_v7.R
##
## Reine P loterstellung für die Ergebnisse aus
## 06_01_TWOSTEP_NOMINAL_PARTY_MODELS_ALL_CASES_v2.
##
## Dieses Skript schätzt keine Modelle. Es liest ausschließlich die globalen
## CSV-Ergebnisse des Berechnungsskripts ein und erzeugt:
##   - Einzelplots der erwarteten Parteiwahrscheinlichkeiten
##   - Einzelplots der Profildifferenzen
##   - kombinierte Plots für aktuelle/vorherige Wahlentscheidung
##   - kombinierte Plots für Parteinähe/beste Repräsentation
##
## Die outcome-spezifische Sammelkategorie Andere wird mit dargestellt.
## Ausschließlich PNG-Ausgaben.
###############################################################################

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(stringr)
  library(tibble)
  library(ggplot2)
  library(scales)
  library(here)
  library(patchwork)
})

VERSION_MODELS <- "06_01_TWOSTEP_NOMINAL_PARTY_MODELS_ALL_CASES_v2"
VERSION_PLOTS <- "06_02_PLOT_NOMINAL_PARTY_RESULTS_ALL_CASES_v7"
CH09_FULL_PAGE_ONLY <- identical(Sys.getenv("DISS_CH09_FULL_PAGE_ONLY"), "true")
APPENDIX_CONTRASTS_ONLY <- identical(Sys.getenv("DISS_APPENDIX_CONTRASTS_ONLY"), "true")
stopifnot(!(CH09_FULL_PAGE_ONLY && APPENDIX_CONTRASTS_ONLY))

DIR_MODEL_ROOT <- here(
  "outputs", "models",
  "twostep_party_nominal",
  VERSION_MODELS
)

DIR_GLOBAL <- file.path(
  DIR_MODEL_ROOT,
  "global_outputs"
)

DIR_PLOTS <- here(
  "outputs", "plots",
  VERSION_PLOTS
)

dir.create(
  DIR_PLOTS,
  recursive = TRUE,
  showWarnings = FALSE
)

PATH_PROBABILITIES <- file.path(
  DIR_GLOBAL,
  "11_all_party_probabilities_by_profile.csv"
)

PATH_CONTRASTS <- file.path(
  DIR_GLOBAL,
  "12_all_party_probability_contrasts.csv"
)

PATH_DIAGNOSTICS <- file.path(
  DIR_GLOBAL,
  "10_all_fit_diagnostics.csv"
)

required_files <- c(
  PATH_PROBABILITIES,
  PATH_CONTRASTS,
  PATH_DIAGNOSTICS
)

missing_files <- required_files[
  !file.exists(
    required_files
  )
]

if (length(missing_files) > 0) {
  stop(
    paste0(
      "Folgende Modellergebnisse fehlen:\n",
      paste(
        missing_files,
        collapse = "\n"
      ),
      "\nBitte zuerst das 06_01-Berechnungsskript ausführen."
    ),
    call. = FALSE
  )
}

probabilities_all <- readr::read_csv(
  PATH_PROBABILITIES,
  show_col_types = FALSE
)

contrasts_all <- readr::read_csv(
  PATH_CONTRASTS,
  show_col_types = FALSE
)

diagnostics_all <- readr::read_csv(
  PATH_DIAGNOSTICS,
  show_col_types = FALSE
)

country_labels <- c(
  AUT_2017 = "Österreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

weight_labels <- c(
  unweighted = "ungewichtet",
  demographic_weighted = "demographisch gewichtet",
  political_weighted = "politisch gewichtet"
)

class_labels <- list(
  AUT_2017 = c(
    "1" = "exklusionistisch und anti-elitär geneigte Grauzone",
    "2" = "anti-anti-elitäre Minimalpragmatiker",
    "3" = "anti-exklusionistische Minimalpragmatiker",
    "4" = "anti-elitäre und exklusionistische Minimalpragmatiker"
  ),
  DEU_2021 = c(
    "1" = "anti-populistische Pragmatiker",
    "2" = "exklusionistisch neigende Populisten",
    "3" = "pragmatisch geneigte Grauzone"
  ),
  GRC_2019 = c(
    "1" = "Pragmatisten",
    "2" = "populistisch geneigte Grauzone",
    "3" = "exklusionistisch geneigte und anti-pragmatische Populisten"
  )
)

control_labels <- c(
  gender_female = "Geschlecht: weiblich",
  age_clean = "Alter",
  education_recodedHigh = "Bildung: hoch",
  education_recodedLow = "Bildung: niedrig",
  hh_income_rank = "Haushaltseinkommen",
  rural_largecity = "Wohnort: Großstadt",
  left_right_clean = "Links-Rechts-Selbsteinstufung"
)

CONTROLS_P1 <- c(
  "gender_female",
  "age_clean",
  "education_recodedHigh",
  "education_recodedLow",
  "hh_income_rank",
  "rural_largecity"
)

CONTROLS_P2 <- c(
  CONTROLS_P1,
  "left_right_clean"
)

party_colors <- c(
  CDU = "#000000",
  CSU = "#008AC5",
  AFD = "#009EE0",
  SPD = "#E3000F",
  FDP = "#FFED00",
  GRUENE = "#1AA037",
  LINKE = "#BE3075",
  OEVP = "#63C3D1",
  SPOE = "#E31E24",
  FPOE = "#0056A4",
  NEOS = "#E5007D",
  PILZ = "#7A9A01",
  KPOE = "#B00020",
  ND = "#1B5AA6",
  SYRIZA = "#EE1C25",
  KINAL = "#2EAD4A",
  KKE = "#C8102E",
  XA = "#222222",
  ELLINIKI = "#244A9B",
  MERA25 = "#D81B60",
  DISI = "#5B9BD5",
  POTAMI = "#6CC5D3",
  EK = "#7A7A7A",
  PLEFSI = "#7B2CBF",
  DID_NOT_VOTE = "#666666",
  OTHER = "#A6A6A6"
)

COMBINED_PLOT_SETS <- list(
  vote_current_previous = c(
    "vote_lh_current_short_20262301",
    "vote_prev_lh_short_20262301"
  ),
  closeness_best = c(
    "close_party_short_20262301",
    "best_party_short_20262301"
  )
)

# Bei den deutschen Affinitätsfragen enthält der gemeinsame CSES-Code
# sowohl ausdrückliche CDU-Nennungen als auch allgemeine Unionsnennungen.
label_union_responses <- function(results) {
  union_responses <- results$study == "DEU_2021" &
    results$outcome_var %in% COMBINED_PLOT_SETS$closeness_best &
    results$party == "CDU"
  results$party_label[union_responses] <- "CDU oder Union"
  results
}
probabilities_all <- label_union_responses(probabilities_all)
contrasts_all <- label_union_responses(contrasts_all)

combined_plot_titles <- c(
  vote_current_previous = "Aktuelle und vorherige Wahlentscheidung",
  closeness_best = "Parteinähe und politische Repräsentation"
)

combined_contrast_titles <- c(
  vote_current_previous =
    "Profildifferenzen bei aktueller und vorheriger Wahlentscheidung",
  closeness_best =
    "Profildifferenzen bei Parteinähe und politischer Repräsentation"
)

combined_outcome_labels <- c(
  vote_lh_current_short_20262301 = "Aktuelle Wahlentscheidung",
  vote_prev_lh_short_20262301 = "Vorherige Wahlentscheidung",
  close_party_short_20262301 = "Nahe stehende Partei",
  best_party_short_20262301 = "Am besten repräsentierende Partei"
)
# Vor dem Layout anwenden, damit die Legende die neue Textbreite reserviert.
combined_outcome_labels <- diss_label_text(combined_outcome_labels)

combined_outcome_shapes <- c(
  vote_lh_current_short_20262301 = 16,
  vote_prev_lh_short_20262301 = 18,
  close_party_short_20262301 = 15,
  best_party_short_20262301 = 17
)

combined_outcome_alpha <- c(
  vote_lh_current_short_20262301 = 1.00,
  vote_prev_lh_short_20262301 = 0.38,
  close_party_short_20262301 = 1.00,
  best_party_short_20262301 = 0.38
)

format_n <- function(x) {
  scales::number(
    x,
    accuracy = 1,
    big.mark = ".",
    decimal.mark = ","
  )
}

format_control_list <- function(controls) {
  paste(
    unname(
      control_labels[
        controls
      ]
    ),
    collapse = ", "
  )
}

save_plot_png <- function(
    plot,
    filename,
    width,
    height,
    manuscript_only_referenced = TRUE
) {
  if (APPENDIX_CONTRASTS_ONLY && !grepl(
    "/(AUT_2017|DEU_2021|GRC_2019)/demographic_weighted/P2/combined_plots/(closeness_best|vote_current_previous)_contrasts\\.png$",
    filename
  )) return(invisible(NULL))
  appendix_preview_root <- Sys.getenv("DISS_APPENDIX_CONTRASTS_DIR")
  if (APPENDIX_CONTRASTS_ONLY && nzchar(appendix_preview_root)) {
    # Preserve the path tail so the exact same manuscript sizing rule applies.
    target <- file.path(appendix_preview_root, VERSION_PLOTS,
      sub(paste0("^.*", VERSION_PLOTS, "/"), "", filename))
    return(save_manuscript_layout_copy(plot, target, width, height, bg = "white"))
  }
  if (CH09_FULL_PAGE_ONLY && !grepl("_full_page\\.png$", filename)) {
    return(invisible(NULL))
  }
  preview_root <- Sys.getenv("DISS_CH09_FULL_PAGE_DIR")
  if (CH09_FULL_PAGE_ONLY && nzchar(preview_root)) {
    target <- file.path(preview_root, basename(dirname(dirname(dirname(dirname(filename))))), basename(filename))
    return(save_manuscript_layout_copy(plot, target, width, height, bg = "white"))
  }
  dir.create(
    dirname(filename),
    recursive = TRUE,
    showWarnings = FALSE
  )

  if (
    requireNamespace(
      "ragg",
      quietly = TRUE
    )
  ) {
    ggsave(
      filename = filename,
      plot = plot,
      device = ragg::agg_png,
      width = width,
      height = height,
      units = "in",
      res = 320,
      manuscript_only_referenced = manuscript_only_referenced
    )
  } else {
    ggsave(
      filename = filename,
      plot = plot,
      width = width,
      height = height,
      dpi = 320,
      manuscript_only_referenced = manuscript_only_referenced
    )
  }
}

make_probability_caption <- function(
    n,
    controls
) {
  diss_wrap_caption(c(
    "Die Punkte zeigen die durchschnittlich erwartete Wahrscheinlichkeit der jeweiligen Parteikategorie für Personen des genannten Demokratieprofils.",
    "Dicke Linien umfassen die mittleren 50 %, dünne Linien 95 % der simulierten Schätzwerte.",
    "Innerhalb jeder Parteivariable ergeben die Wahrscheinlichkeiten aller dargestellten Antwortkategorien zusammen 100 %.",
    paste0(
      "Andere bezeichnet die outcome-spezifische Sammelkategorie der Parteien, die nicht separat ausgewiesen werden."
    ),
    paste0(
      "Kontrollvariablen: ",
      format_control_list(
        controls
      ),
      "."
    ),
    paste0(
      "N der Analyse: ",
      format_n(n),
      "."
    )
  ))
}

make_contrast_caption <- function(
    n,
    reference_profile,
    controls
) {
  diss_wrap_caption(c(
    "Die Punkte zeigen, um wie viele Prozentpunkte sich die erwartete Parteiwahrscheinlichkeit gegenüber dem Referenzprofil unterscheidet.",
    "Positive Werte bezeichnen eine höhere, negative Werte eine niedrigere Parteiwahrscheinlichkeit als im Referenzprofil.",
    "Dicke Linien umfassen die mittleren 50 %, dünne Linien 95 % der simulierten Schätzwerte.",
    paste0(
      "Referenzprofil: ",
      reference_profile,
      "."
    ),
    paste0(
      "Kontrollvariablen: ",
      format_control_list(
        controls
      ),
      "."
    ),
    paste0(
      "N der Analyse: ",
      format_n(n),
      "."
    )
  ))
}

make_combined_contrast_caption <- function(
    outcomes,
    controls,
    n_range,
    reference_profile,
    wrap_width = 128
) {
  n_text <- if (
    length(
      unique(
        n_range
      )
    ) == 1
  ) {
    paste0(
      "N der Analysen: ",
      format_n(
        unique(
          n_range
        )
      ),
      "."
    )
  } else {
    paste0(
      "N der Analysen: ",
      format_n(
        min(
          n_range
        )
      ),
      " bis ",
      format_n(
        max(
          n_range
        )
      ),
      "."
    )
  }

  diss_wrap_caption(c(
    "Die Punkte zeigen, um wie viele Prozentpunkte sich die erwartete Parteiwahrscheinlichkeit gegenüber dem Referenzprofil unterscheidet.",
    "Positive Werte bezeichnen eine höhere, negative Werte eine niedrigere Parteiwahrscheinlichkeit als im Referenzprofil.",
    "Dicke Linien umfassen die mittleren 50 %, dünne Linien 95 % der simulierten Schätzwerte.",
    paste0(
      "Referenzprofil: ",
      reference_profile,
      "."
    ),
    "Andere bezeichnet für jede Parteivariable separat die Sammelkategorie der Parteien, die nicht eigenständig ausgewiesen werden; ihre Zusammensetzung kann zwischen den Parteivariablen variieren.",
    paste0(
      "Kontrollvariablen: ",
      format_control_list(
        controls
      ),
      "."
    ),
    n_text
  ), width = wrap_width)
}

make_combined_caption <- function(
    outcomes,
    controls,
    n_range,
    wrap_width = 128
) {
  n_text <- if (
    length(
      unique(
        n_range
      )
    ) == 1
  ) {
    paste0(
      "N der Analysen: ",
      format_n(
        unique(
          n_range
        )
      ),
      "."
    )
  } else {
    paste0(
      "N der Analysen: ",
      format_n(
        min(
          n_range
        )
      ),
      " bis ",
      format_n(
        max(
          n_range
        )
      ),
      "."
    )
  }

  diss_wrap_caption(c(
    "Die Punkte zeigen die erwartete Wahrscheinlichkeit der jeweiligen Parteikategorie.",
    "Dicke Linien umfassen die mittleren 50 %, dünne Linien 95 % der simulierten Schätzwerte.",
    "Innerhalb jeder Parteivariable ergeben die Wahrscheinlichkeiten aller Antwortkategorien zusammen 100 %.",
    "Andere bezeichnet für jede Parteivariable separat die Sammelkategorie der Parteien, die nicht eigenständig ausgewiesen werden; ihre Zusammensetzung kann zwischen den Parteivariablen variieren.",
    paste0(
      "Kontrollvariablen: ",
      format_control_list(
        controls
      ),
      "."
    ),
    n_text
  ), width = wrap_width)
}

###############################################################################
## EINZELPLOTS
###############################################################################

individual_groups <- probabilities_all %>%
  dplyr::distinct(
    study,
    outcome_var,
    outcome_label,
    weight_mode,
    specification
  )

if (CH09_FULL_PAGE_ONLY || APPENDIX_CONTRASTS_ONLY) individual_groups <- individual_groups[0, ]

individual_plot_log <- list()

for (i in seq_len(nrow(individual_groups))) {
  group_i <- individual_groups[i, ]

  study_i <- group_i$study[[1]]
  outcome_i <- group_i$outcome_var[[1]]
  outcome_label_i <- group_i$outcome_label[[1]]
  weight_i <- group_i$weight_mode[[1]]
  specification_i <- group_i$specification[[1]]

  controls_i <- if (
    specification_i == "P1"
  ) {
    CONTROLS_P1
  } else {
    CONTROLS_P2
  }

  n_i <- diagnostics_all %>%
    dplyr::filter(
      study == study_i,
      outcome_var == outcome_i,
      weight_mode == weight_i,
      specification == specification_i
    ) %>%
    dplyr::pull(
      n
    ) %>%
    unique()

  probability_i <- probabilities_all %>%
    dplyr::filter(
      study == study_i,
      outcome_var == outcome_i,
      weight_mode == weight_i,
      specification == specification_i
    ) %>%
    dplyr::mutate(
      party_label = factor(
        party_label,
        levels = rev(
          unique(
            party_label
          )
        )
      ),
      profile_display = factor(
        stringr::str_wrap(
          profile,
          width = 28
        ),
        levels = stringr::str_wrap(
          unname(
            class_labels[[
              study_i
            ]]
          ),
          width = 28
        )
      )
    )

  contrast_i <- contrasts_all %>%
    dplyr::filter(
      study == study_i,
      outcome_var == outcome_i,
      weight_mode == weight_i,
      specification == specification_i
    ) %>%
    dplyr::mutate(
      party_label = factor(
        party_label,
        levels = rev(
          unique(
            party_label
          )
        )
      ),
      profile_display = factor(
        stringr::str_wrap(
          profile,
          width = 28
        ),
        levels = stringr::str_wrap(
          unique(
            profile
          ),
          width = 28
        )
      )
    )

  p_probability <- ggplot(
    probability_i,
    aes(
      x = probability,
      y = party_label,
      color = party
    )
  ) +
    geom_segment(
      aes(
        x = conf_low_95,
        xend = conf_high_95,
        yend = party_label
      ),
      linewidth = 0.85
    ) +
    geom_segment(
      aes(
        x = conf_low_50,
        xend = conf_high_50,
        yend = party_label
      ),
      linewidth = 2.5,
      lineend = "round"
    ) +
    geom_point(
      size = 3.8
    ) +
    facet_wrap(
      ~ profile_display,
      nrow = 1
    ) +
    scale_x_continuous(
      labels = scales::label_percent(
        accuracy = 1,
        decimal.mark = ","
      )
    ) +
    scale_color_manual(
      values = party_colors,
      guide = "none"
    ) +
    labs(
      title = paste0(
        country_labels[[study_i]],
        " - ",
        outcome_label_i,
        " (",
        weight_labels[[weight_i]],
        ")"
      ),
      subtitle = "Erwartete Parteiwahrscheinlichkeiten nach Demokratieprofil",
      x = "Erwartete Wahrscheinlichkeit",
      y = NULL,
      caption = make_probability_caption(
        n = n_i,
        controls = controls_i
      )
    ) +
    theme_minimal(
      base_size = 19
    ) +
    theme(
      plot.title = element_text(
        face = "bold",
        size = 24
      ),
      plot.subtitle = element_text(
        size = 17
      ),
      plot.caption.position = "plot",
      plot.caption = element_text(
        hjust = 0,
        size = 15.2,
        lineheight = 1.22,
        margin = margin(t = 14)
      ),
      strip.text = element_text(
        face = "bold",
        color = "white",
        size = 16.5
      ),
      strip.background = element_rect(
        fill = "#2C4056",
        color = "#2C4056"
      ),
      axis.text = element_text(
        size = 16.5
      ),
      axis.title.x = element_text(
        size = 16
      ),
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      panel.spacing.x = grid::unit(
        1.2,
        "lines"
      ),
      plot.margin = margin(
        12,
        20,
        82,
        14
      )
    )

  reference_profile_i <- diagnostics_all %>%
    dplyr::filter(
      study == study_i,
      outcome_var == outcome_i,
      weight_mode == weight_i,
      specification == specification_i
    ) %>%
    dplyr::pull(
      reference_profile
    ) %>%
    unique()

  p_contrast <- ggplot(
    contrast_i,
    aes(
      x = difference,
      y = party_label,
      color = party
    )
  ) +
    geom_vline(
      xintercept = 0,
      linetype = "dashed",
      linewidth = 0.5,
      color = "grey45"
    ) +
    geom_segment(
      aes(
        x = conf_low_95,
        xend = conf_high_95,
        yend = party_label
      ),
      linewidth = 0.85
    ) +
    geom_segment(
      aes(
        x = conf_low_50,
        xend = conf_high_50,
        yend = party_label
      ),
      linewidth = 2.5,
      lineend = "round"
    ) +
    geom_point(
      size = 3.8
    ) +
    facet_wrap(
      ~ profile_display,
      nrow = 1
    ) +
    scale_x_continuous(
      labels = scales::label_percent(
        accuracy = 1,
        decimal.mark = ","
      )
    ) +
    scale_color_manual(
      values = party_colors,
      guide = "none"
    ) +
    labs(
      title = paste0(
        country_labels[[study_i]],
        " - ",
        outcome_label_i,
        " (",
        weight_labels[[weight_i]],
        ")"
      ),
      subtitle = "Unterschiede der Parteiwahrscheinlichkeit gegenüber dem Referenzprofil",
      x = "Differenz der erwarteten Parteiwahrscheinlichkeit",
      y = NULL,
      caption = make_contrast_caption(
        n = n_i,
        reference_profile =
          reference_profile_i,
        controls = controls_i
      )
    ) +
    theme_minimal(
      base_size = 19
    ) +
    theme(
      plot.title = element_text(
        face = "bold",
        size = 24
      ),
      plot.subtitle = element_text(
        size = 17
      ),
      plot.caption.position = "plot",
      plot.caption = element_text(
        hjust = 0,
        size = 15.2,
        lineheight = 1.22,
        margin = margin(t = 14)
      ),
      strip.text = element_text(
        face = "bold",
        color = "white",
        size = 16.5
      ),
      strip.background = element_rect(
        fill = "#2C4056",
        color = "#2C4056"
      ),
      axis.text = element_text(
        size = 16.5
      ),
      axis.title.x = element_text(
        size = 16
      ),
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      panel.spacing.x = grid::unit(
        1.2,
        "lines"
      ),
      plot.margin = margin(
        12,
        20,
        82,
        14
      )
    )

  classes_i <- length(
    class_labels[[
      study_i
    ]]
  )

  width_i <- if (
    classes_i == 4
  ) {
    19.5
  } else {
    18.5
  }

  dir_i <- file.path(
    DIR_PLOTS,
    study_i,
    weight_i,
    specification_i,
    outcome_i
  )

  save_plot_png(
    p_probability,
    file.path(
      dir_i,
      "party_probabilities.png"
    ),
    width = width_i,
    height = 12.8
  )

  save_plot_png(
    p_contrast,
    file.path(
      dir_i,
      "party_contrasts.png"
    ),
    width = width_i,
    height = 12.8
  )

  individual_plot_log[[
    length(
      individual_plot_log
    ) + 1L
  ]] <- group_i
}

###############################################################################
## KOMBINIERTE PLOTS
###############################################################################

combined_groups <- probabilities_all %>%
  dplyr::filter(
    outcome_var %in%
      unique(
        unlist(
          COMBINED_PLOT_SETS
        )
      )
  ) %>%
  dplyr::distinct(
    study,
    weight_mode,
    specification
  )

if (CH09_FULL_PAGE_ONLY || APPENDIX_CONTRASTS_ONLY) {
  combined_groups <- combined_groups %>%
    filter(weight_mode == "demographic_weighted", specification == "P2")
}
if (APPENDIX_CONTRASTS_ONLY) {
  combined_groups <- combined_groups %>% filter(study %in% names(country_labels))
}

combined_plot_log <- list()

for (i in seq_len(nrow(combined_groups))) {
  study_i <- combined_groups$study[[i]]
  weight_i <- combined_groups$weight_mode[[i]]
  specification_i <- combined_groups$specification[[i]]

  controls_i <- if (
    specification_i == "P1"
  ) {
    CONTROLS_P1
  } else {
    CONTROLS_P2
  }

  page_plots_i <- list()
  page_n_i <- numeric(0)
  page_outcomes_i <- character(0)

  for (
    set_name_i in
      names(
        COMBINED_PLOT_SETS
      )
  ) {
    outcomes_i <- COMBINED_PLOT_SETS[[
      set_name_i
    ]]

    plot_data <- probabilities_all %>%
      dplyr::filter(
        study == study_i,
        weight_mode == weight_i,
        specification == specification_i,
        outcome_var %in%
          outcomes_i
      )

    if (nrow(plot_data) == 0) {
      next
    }

    outcome_order_i <- outcomes_i[
      outcomes_i %in%
        unique(
          plot_data$outcome_var
        )
    ]

    party_order_i <- plot_data %>%
      dplyr::group_by(
        party,
        party_label
      ) %>%
      dplyr::summarise(
        maximum_probability =
          max(
            probability,
            na.rm = TRUE
          ),
        .groups = "drop"
      ) %>%
      dplyr::arrange(
        maximum_probability
      ) %>%
      dplyr::pull(
        party_label
      )

    plot_data <- plot_data %>%
      dplyr::mutate(
        party_label = factor(
          party_label,
          levels =
            party_order_i
        ),
        profile_display = factor(
          stringr::str_wrap(
            profile,
            width = 28
          ),
          levels =
            stringr::str_wrap(
              unname(
                class_labels[[
                  study_i
                ]]
              ),
              width = 28
            )
        ),
        outcome_label =
          factor(
            combined_outcome_labels[
              outcome_var
            ],
            levels =
              unname(
                combined_outcome_labels[
                  outcome_order_i
                ]
              )
          ),
        outcome_alpha =
          unname(
            combined_outcome_alpha[
              outcome_var
            ]
          ),
        party_position =
          as.numeric(
            party_label
          ),
        outcome_position =
          match(
            outcome_var,
            outcome_order_i
          )
      )

    # Fester symmetrischer Versatz der beiden Parteivariablen. Dadurch liegen
    # Punkt, 50%-Intervall und 95%-Intervall je Outcome auf einer eigenen,
    # horizontalen Höhe und überdecken einander nicht.
    outcome_offsets_i <- if (
      length(
        outcome_order_i
      ) == 2L
    ) {
      c(
        0.20,
        -0.20
      )
    } else {
      seq(
        from = 0.22,
        to = -0.22,
        length.out =
          length(
            outcome_order_i
          )
      )
    }

    names(
      outcome_offsets_i
    ) <- outcome_order_i

    plot_data <- plot_data %>%
      dplyr::mutate(
        outcome_offset =
          unname(
            outcome_offsets_i[
              outcome_var
            ]
          ),
        y_position =
          party_position +
          outcome_offset
      )

    p_combined <- ggplot(
      plot_data,
      aes(
        x = probability,
        y = y_position,
        color = party,
        shape = outcome_label,
        alpha = outcome_label,
        group = interaction(
          party,
          outcome_label
        )
      )

    ) +
      geom_segment(
        aes(
          x = conf_low_95,
          xend = conf_high_95,
          yend = y_position
        ),
        linewidth = 0.85
      ) +
      geom_segment(
        aes(
          x = conf_low_50,
          xend = conf_high_50,
          yend = y_position
        ),
        linewidth = 2.5,
        lineend = "round"
      ) +
      geom_point(
        size = 3.8
      ) +
      facet_wrap(
        ~ profile_display,
        nrow = 1
      ) +
      scale_x_continuous(
        labels = scales::label_percent(
          accuracy = 1,
          decimal.mark = ","
        )
      ) +
      scale_y_continuous(
        breaks = seq_along(
          levels(
            plot_data$party_label
          )
        ),
        labels = levels(
          plot_data$party_label
        ),
        expand = expansion(
          add = c(
            0.60,
            0.60
          )
        )
      ) +
      scale_color_manual(
        values = party_colors,
        guide = "none"
      ) +
      scale_shape_manual(
        values = unname(
          combined_outcome_shapes[
            outcome_order_i
          ]
        ),
        breaks = unname(
          combined_outcome_labels[
            outcome_order_i
          ]
        ),
        name = NULL
      ) +
      scale_alpha_manual(
        values = unname(
          combined_outcome_alpha[
            outcome_order_i
          ]
        ),
        breaks = unname(
          combined_outcome_labels[
            outcome_order_i
          ]
        ),
        name = NULL
      ) +
      guides(
        shape = guide_legend(
          override.aes = list(
            alpha = unname(
              combined_outcome_alpha[
                outcome_order_i
              ]
            ),
            size = 4.2
          )
        ),
        alpha = "none"
      ) +
      labs(
        title = paste0(
          country_labels[[study_i]],
          " - ",
          combined_plot_titles[[
            set_name_i
          ]],
          " (",
          weight_labels[[weight_i]],
          ")"
        ),
        subtitle = "Erwartete Parteiwahrscheinlichkeiten nach Demokratieprofil",
        x = "Erwartete Wahrscheinlichkeit",
        y = NULL,
        caption = make_combined_caption(
          outcomes =
            outcome_order_i,
          controls =
            controls_i,
          n_range =
            plot_data$n
        )
      ) +
      theme_minimal(
        base_size = 19
      ) +
      theme(
        plot.title = element_text(
          face = "bold",
          size = 24
        ),
        plot.subtitle = element_text(
          size = 17
        ),
        plot.caption.position = "plot",
        plot.caption = element_text(
          hjust = 0,
          size = 15.2,
          lineheight = 1.22,
          margin = margin(
            t = 17
          )
        ),
        strip.text = element_text(
          face = "bold",
          color = "white",
          size = 16.5
        ),
        strip.background = element_rect(
          fill = "#2C4056",
          color = "#2C4056"
        ),
        axis.text = element_text(
          size = 16.5
        ),
        axis.title.x = element_text(
          size = 16
        ),
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        panel.spacing.x = grid::unit(
          1.2,
          "lines"
        ),
        legend.position = "bottom",
        legend.title = element_text(
          face = "bold",
          size = 16
        ),
        legend.text = element_text(
          size = 14.5
        ),
        plot.margin = margin(
          12,
          28,
          88,
          14
        )
      )

    page_panel_title_i <- paste0(
      if (identical(set_name_i, "vote_current_previous")) "(a) " else "(b) ",
      combined_plot_titles[[set_name_i]]
    )

    page_plots_i[[set_name_i]] <- p_combined +
      labs(
        title = page_panel_title_i,
        subtitle = NULL,
        caption = NULL
      ) +
      theme(
        plot.title = element_text(
          face = "bold",
          margin = margin(b = 6)
        ),
        plot.margin = margin(
          6,
          16,
          6,
          8
        )
      )

    page_n_i <- c(page_n_i, plot_data$n)
    page_outcomes_i <- c(
      page_outcomes_i,
      as.character(outcome_order_i)
    )

    classes_i <- length(
      class_labels[[
        study_i
      ]]
    )

    width_i <- if (
      classes_i == 4
    ) {
      20.5
    } else {
      19.5
    }

    dir_i <- file.path(
      DIR_PLOTS,
      study_i,
      weight_i,
      specification_i,
      "combined_plots"
    )

    save_plot_png(
      p_combined,
      file.path(
        dir_i,
        paste0(
          set_name_i,
          ".png"
        )
      ),
      width = width_i,
      height = 13.8
    )

    combined_plot_log[[
      length(
        combined_plot_log
      ) + 1L
    ]] <- tibble(
      study = study_i,
      weight_mode = weight_i,
      specification =
        specification_i,
      plot_type = "probabilities",
      plot_set = set_name_i,
      outcomes = paste(
        outcome_order_i,
        collapse = " | "
      ),
      n_rows =
        nrow(
          plot_data
        )
    )

    #########################################################################
    ## Kombinierter Kontrastplot
    #########################################################################

    contrast_plot_data <- contrasts_all %>%
      dplyr::filter(
        study == study_i,
        weight_mode == weight_i,
        specification == specification_i,
        outcome_var %in%
          outcomes_i
      )

    if (nrow(contrast_plot_data) > 0) {
      contrast_outcome_order_i <- outcomes_i[
        outcomes_i %in%
          unique(
            contrast_plot_data$outcome_var
          )
      ]

      contrast_party_order_i <- contrast_plot_data %>%
        dplyr::group_by(
          party,
          party_label
        ) %>%
        dplyr::summarise(
          maximum_absolute_difference =
            max(
              abs(
                difference
              ),
              na.rm = TRUE
            ),
          .groups = "drop"
        ) %>%
        dplyr::arrange(
          maximum_absolute_difference
        ) %>%
        dplyr::pull(
          party_label
        )

      contrast_plot_data <- contrast_plot_data %>%
        dplyr::mutate(
          party_label = factor(
            party_label,
            levels =
              contrast_party_order_i
          ),
          profile_display = factor(
            stringr::str_wrap(
              profile,
              width = 28
            ),
            levels =
              stringr::str_wrap(
                unique(
                  profile
                ),
                width = 28
              )
          ),
          outcome_label =
            factor(
              combined_outcome_labels[
                outcome_var
              ],
              levels =
                unname(
                  combined_outcome_labels[
                    contrast_outcome_order_i
                  ]
                )
            ),
          party_position =
            as.numeric(
              party_label
            )
        )

      contrast_offsets_i <- if (
        length(
          contrast_outcome_order_i
        ) == 2L
      ) {
        c(
          0.20,
          -0.20
        )
      } else {
        seq(
          from = 0.22,
          to = -0.22,
          length.out =
            length(
              contrast_outcome_order_i
            )
        )
      }

      names(
        contrast_offsets_i
      ) <- contrast_outcome_order_i

      contrast_plot_data <- contrast_plot_data %>%
        dplyr::mutate(
          outcome_offset =
            unname(
              contrast_offsets_i[
                outcome_var
              ]
            ),
          y_position =
            party_position +
            outcome_offset
        )

      reference_profile_i <- diagnostics_all %>%
        dplyr::filter(
          study == study_i,
          weight_mode == weight_i,
          specification == specification_i,
          outcome_var %in%
            contrast_outcome_order_i
        ) %>%
        dplyr::pull(
          reference_profile
        ) %>%
        unique()

      reference_profile_text_i <- paste(
        reference_profile_i,
        collapse = " / "
      )

      combined_contrast_title_i <- paste0(
        country_labels[[study_i]], " - ",
        combined_contrast_titles[[set_name_i]], " (",
        weight_labels[[weight_i]], ")"
      )
      appendix_contrast_i <- weight_i == "demographic_weighted" && specification_i == "P2"
      # A.18–A.23 use the physical text/symbol sizes of the Chapter 9 plots.
      # Wrap long titles/captions without changing their content or canvas size.
      if (appendix_contrast_i) {
        combined_contrast_title_i <- stringr::str_wrap(
          combined_contrast_title_i, width = 86
        )
      }

      p_combined_contrast <- ggplot(
        contrast_plot_data,
        aes(
          x = difference,
          y = y_position,
          color = party,
          shape = outcome_label,
          alpha = outcome_label,
          group = interaction(
            party,
            outcome_label
          )
        )
      ) +
        geom_vline(
          xintercept = 0,
          linetype = "dashed",
          linewidth = 0.55,
          color = "grey45"
        ) +
        geom_segment(
          aes(
            x = conf_low_95,
            xend = conf_high_95,
            yend = y_position
          ),
          linewidth = 0.85
        ) +
        geom_segment(
          aes(
            x = conf_low_50,
            xend = conf_high_50,
            yend = y_position
          ),
          linewidth = 2.5,
          lineend = "round"
        ) +
        geom_point(
          size = 3.8
        ) +
        facet_wrap(
          ~ profile_display,
          nrow = 1
        ) +
        scale_x_continuous(
          labels = scales::label_percent(
            accuracy = 1,
            decimal.mark = ","
          )
        ) +
        scale_y_continuous(
          breaks = seq_along(
            levels(
              contrast_plot_data$party_label
            )
          ),
          labels = levels(
            contrast_plot_data$party_label
          ),
          expand = expansion(
            add = c(
              0.60,
              0.60
            )
          )
        ) +
        scale_color_manual(
          values = party_colors,
          guide = "none"
        ) +
        scale_shape_manual(
          values = unname(
            combined_outcome_shapes[
              contrast_outcome_order_i
            ]
          ),
          breaks = unname(
            combined_outcome_labels[
              contrast_outcome_order_i
            ]
          ),
          name = NULL
        ) +
        scale_alpha_manual(
          values = unname(
            combined_outcome_alpha[
              contrast_outcome_order_i
            ]
          ),
          breaks = unname(
            combined_outcome_labels[
              contrast_outcome_order_i
            ]
          ),
          name = NULL
        ) +
        guides(
          shape = guide_legend(
            override.aes = list(
              alpha = unname(
                combined_outcome_alpha[
                  contrast_outcome_order_i
                ]
              ),
              size = 4.2
            )
          ),
          alpha = "none"
        ) +
        labs(
          title = combined_contrast_title_i,
          subtitle =
            "Unterschiede der Parteiwahrscheinlichkeit gegenüber dem Referenzprofil",
          x =
            "Differenz der erwarteten Parteiwahrscheinlichkeit",
          y = NULL,
          caption =
            make_combined_contrast_caption(
              outcomes =
                contrast_outcome_order_i,
              controls =
                controls_i,
              n_range =
                contrast_plot_data$n,
              reference_profile =
                reference_profile_text_i,
              wrap_width = if (appendix_contrast_i) 110 else 128
            )
        ) +
        theme_minimal(
          base_size = 19
        ) +
        theme(
          plot.title = element_text(
            face = "bold",
            size = 24
          ),
          plot.subtitle = element_text(
            size = 17
          ),
          plot.caption.position = "plot",
          plot.caption = element_text(
            hjust = 0,
            size = 15.2,
            lineheight = 1.22,
            margin = margin(
              t = 17
            )
          ),
          strip.text = element_text(
            face = "bold",
            color = "white",
            size = 16.5
          ),
          strip.background = element_rect(
            fill = "#2C4056",
            color = "#2C4056"
          ),
          axis.text = element_text(
            size = 16.5
          ),
          axis.title.x = element_text(
            size = 16
          ),
          panel.grid.minor = element_blank(),
          panel.grid.major.y = element_blank(),
          panel.spacing.x = grid::unit(
            1.2,
            "lines"
          ),
          legend.position = "bottom",
          legend.title = element_text(
            face = "bold",
            size = 16
          ),
          legend.text = element_text(
            size = 14.5
          ),
          plot.margin = margin(
            12,
            28,
            88,
            14
          )
        )

      if (appendix_contrast_i) {
        appendix_scale_i <- width_i / (155 / 25.4)
        appendix_fonts_i <- diss_resolve_figure_style(file.path(
          dir_i, paste0(set_name_i, "_contrasts.png")
        ))$font_pt
        p_combined_contrast <- apply_dissertation_sizes(
          p_combined_contrast, multiplier = appendix_scale_i,
          font_pt = appendix_fonts_i
        ) + theme(
          strip.text = element_text(lineheight = 1.03),
          plot.caption = element_text(lineheight = 1.12),
          plot.margin = margin(12, 28, 24, 14)
        ) + guides(shape = guide_legend(override.aes = list(
          alpha = unname(combined_outcome_alpha[contrast_outcome_order_i]),
          size = 1.5 * appendix_scale_i
        )))
        for (layer_i in seq_along(p_combined_contrast$layers)) {
          layer <- p_combined_contrast$layers[[layer_i]]
          if (inherits(layer$geom, "GeomPoint")) {
            layer$aes_params$size <- 1.5 * appendix_scale_i
          } else if (inherits(layer$geom, "GeomSegment")) {
            # Match the unchanged Chapter 9 95%/50% interval widths at 155 mm.
            layer$aes_params$linewidth <- layer$aes_params$linewidth * width_i / 20.5
          }
          p_combined_contrast$layers[[layer_i]] <- layer
        }
      }

      save_plot_png(
        p_combined_contrast,
        file.path(
          dir_i,
          paste0(
            set_name_i,
            "_contrasts.png"
          )
        ),
        width = width_i,
        height = 13.8
      )

      combined_plot_log[[
        length(
          combined_plot_log
        ) + 1L
      ]] <- tibble(
        study = study_i,
        weight_mode = weight_i,
        specification =
          specification_i,
        plot_type = "contrasts",
        plot_set = set_name_i,
        outcomes = paste(
          contrast_outcome_order_i,
          collapse = " | "
        ),
        n_rows =
          nrow(
            contrast_plot_data
          )
      )
    }
  }

  if (
    !APPENDIX_CONTRASTS_ONLY &&
    identical(weight_i, "demographic_weighted") &&
    identical(specification_i, "P2") &&
    all(names(COMBINED_PLOT_SETS) %in% names(page_plots_i))
  ) {
    page_width_i <- 20.5
    page_scale_i <- page_width_i / (155 / 25.4)

    page_dir_i <- file.path(
      DIR_PLOTS,
      study_i,
      weight_i,
      specification_i,
      "combined_plots"
    )

    page_size_theme_i <- theme_dissertation_sizes(
      title = 8 * page_scale_i,
      subtitle = 6.5 * page_scale_i,
      axis_title = 7.5 * page_scale_i,
      axis_text = 8 * page_scale_i,
      legend_title = 7.5 * page_scale_i,
      legend_text = 7.5 * page_scale_i,
      facet = 7.25 * page_scale_i,
      panel_tag = 6.5 * page_scale_i,
      caption = 7 * page_scale_i
    )

    # Full-page symbols should remain visible at their final 155 mm width.
    for (page_set_i in names(page_plots_i)) {
      for (layer_i in seq_along(page_plots_i[[page_set_i]]$layers)) {
        layer <- page_plots_i[[page_set_i]]$layers[[layer_i]]
        if (inherits(layer$geom, "GeomPoint")) layer$aes_params$size <- 1.5 * page_scale_i
        page_plots_i[[page_set_i]]$layers[[layer_i]] <- layer
      }
    }

    # Reserve a further 3 mm below each legend at the printed page width.
    page_panel_margin_i <- margin(2, 3, 2 + 8.5 * page_scale_i, 2)
    page_vote_i <- page_plots_i[["vote_current_previous"]] +
      page_size_theme_i +
      theme(
        plot.title = element_text(face = "bold"),
        strip.text = element_text(lineheight = 1.03),
        legend.position = "bottom",
        plot.margin = page_panel_margin_i
      )
    page_affinity_i <- page_plots_i[["closeness_best"]] +
      page_size_theme_i +
      theme(
        plot.title = element_text(face = "bold"),
        strip.text = element_text(lineheight = 1.03),
        legend.position = "bottom",
        plot.margin = page_panel_margin_i
      )

    page_header_i <- cowplot::ggdraw() +
      cowplot::draw_label(
        stringr::str_wrap(paste0(
          country_labels[[study_i]],
          " - Wahlentscheidungen und Parteiaffinitäten (",
          weight_labels[[weight_i]],
          ")"
        ), width = 88),
        x = 0,
        y = 0.72,
        hjust = 0,
        vjust = 0.5,
        fontface = "bold",
        size = 8.5 * page_scale_i
      ) +
      cowplot::draw_label(
        "Erwartete Parteiwahrscheinlichkeiten nach Demokratieprofil",
        x = 0,
        y = 0.20,
        hjust = 0,
        vjust = 0.5,
        size = 6.5 * page_scale_i
      )

    page_caption_i <- cowplot::ggdraw() +
      cowplot::draw_label(
        make_combined_caption(
          outcomes = unique(page_outcomes_i),
          controls = controls_i,
          n_range = page_n_i,
          wrap_width = 110
        ),
        x = 0,
        y = 1,
        hjust = 0,
        vjust = 1,
        size = 7 * page_scale_i,
        lineheight = 1.12
      )

    p_party_full_page_i <- cowplot::plot_grid(
        page_header_i,
        page_vote_i,
        page_affinity_i,
        page_caption_i,
        ncol = 1,
        rel_heights = c(0.07, 0.385, 0.385, 0.16),
        align = "v",
        axis = "lr"
      ) +
      theme(
        plot.background = element_rect(
          fill = "white",
          color = NA
        )
      )

    save_plot_png(
      p_party_full_page_i,
      file.path(
        page_dir_i,
        "vote_affinity_full_page.png"
      ),
      width = page_width_i,
      height = page_width_i * 220 / 155,
      manuscript_only_referenced = FALSE
    )
  }
}

if (!diss_manuscript_only_mode()) {
  readr::write_csv(
    dplyr::bind_rows(
      individual_plot_log
    ),
    file.path(
      DIR_PLOTS,
      "01_individual_plot_log.csv"
    )
  )

  readr::write_csv(
    dplyr::bind_rows(
      combined_plot_log
    ),
    file.path(
      DIR_PLOTS,
      "02_combined_plot_log.csv"
    )
  )
}

cat(
  "\nPLOTERSTELLUNG ABGESCHLOSSEN\n",
  "Outputs: ",
  DIR_PLOTS,
  "\n",
  sep = ""
)
# @ende

# rq3-11  Affektive Polarisierung – historische Startwerte und HC1 ----
# @schritt rq3-11
source(if (file.exists("analysis/_activate_manuscript_exports.R")) "analysis/_activate_manuscript_exports.R" else "_activate_manuscript_exports.R")

###############################################################################
## DISS_2026 — AFFEKTIVE POLARISIERUNG: ALLE FÄLLE UND GEWICHTUNGEN
##
## Finale Analyse für Österreich 2017, Deutschland 2021 und Griechenland 2019.
## Ungewichtete und demographisch gewichtete Modelle werden für alle Fälle
## berechnet. Politisch gewichtete Modelle werden ausschließlich für Österreich
## berechnet, da nur dort ein politisches Analysegewicht vorliegt.
##
## Einzelanalysen: WV, WCD, UCD und WVD.
## Kombinierte Plots: ausschließlich WCD, UCD und WVD.
###############################################################################

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(stringr)
  library(tibble)
  library(ggplot2)
  library(scales)
  library(here)
})

###############################################################################
## 0) GLOBALE EINSTELLUNGEN
###############################################################################

if (!exists("ANALYSIS_VERSION", inherits = FALSE)) {
  ANALYSIS_VERSION <- "07_01_affective_polarization_all_cases_v3_HC1"
}

if (!exists("MANUSCRIPT_EXPORT_ALL_COMBINED", inherits = FALSE)) {
  MANUSCRIPT_EXPORT_ALL_COMBINED <- TRUE
}

AP_MEASURES <- c(
  "ap_weighted_variation",
  "ap_close_weighted_distance",
  "ap_close_unweighted_distance",
  "ap_vote_weighted_distance"
)

AP_LABELS <- c(
  ap_weighted_variation = "Affektive Polarisierung (WV)",
  ap_close_weighted_distance = "Affektive Polarisierung (WCD)",
  ap_close_unweighted_distance = "Affektive Polarisierung (UCD)",
  ap_vote_weighted_distance = "Affektive Polarisierung (WVD)"
)

AP_SHORT <- c(
  ap_weighted_variation = "WV",
  ap_close_weighted_distance = "WCD",
  ap_close_unweighted_distance = "UCD",
  ap_vote_weighted_distance = "WVD"
)

MEASURE_SHAPES <- c(
  "Affektive Polarisierung (WCD)" = 17,
  "Affektive Polarisierung (UCD)" = 15,
  "Affektive Polarisierung (WVD)" = 18
)

class_labels <- list(
  AUT_2017 = c(
    "1" = "exklusionistisch und anti-elitär geneigte Grauzone",
    "2" = "anti-anti-elitäre Minimalpragmatiker",
    "3" = "anti-exklusionistische Minimalpragmatiker",
    "4" = "anti-elitäre und exklusionistische Minimalpragmatiker"
  ),
  DEU_2021 = c(
    "1" = "anti-populistische Pragmatiker",
    "2" = "exklusionistisch neigende Populisten",
    "3" = "pragmatisch geneigte Grauzone"
  ),
  GRC_2019 = c(
    "1" = "Pragmatisten",
    "2" = "populistisch geneigte Grauzone",
    "3" = "exklusionistisch geneigte und anti-pragmatische Populisten"
  )
)

profile_colors <- c(
  "exklusionistisch und anti-elitär geneigte Grauzone" = "#999999",
  "anti-anti-elitäre Minimalpragmatiker" = "#56B4E9",
  "anti-exklusionistische Minimalpragmatiker" = "#0072B2",
  "anti-elitäre und exklusionistische Minimalpragmatiker" = "#E69F00",
  "anti-populistische Pragmatiker" = "#009E73",
  "exklusionistisch neigende Populisten" = "#D55E00",
  "pragmatisch geneigte Grauzone" = "#999999",
  "Pragmatisten" = "#009E73",
  "populistisch geneigte Grauzone" = "#999999",
  "exklusionistisch geneigte und anti-pragmatische Populisten" = "#E69F00"
)

###############################################################################
## 1) EXTERNES HC1-MODELLTEMPLATE
###############################################################################


.hc1_template_candidates <- c(
  file.path(getwd(), "analysis", "07_01_ap_hc1_from_saved_models_template.R"),
  file.path(getwd(), "07_01_ap_hc1_from_saved_models_template.R")
)
.hc1_template_file <- .hc1_template_candidates[file.exists(.hc1_template_candidates)]
if (!length(.hc1_template_file)) {
  stop("HC1-Modelltemplate nicht gefunden: 07_01_ap_hc1_from_saved_models_template.R")
}
template_text <- paste(
  readLines(.hc1_template_file[[1]], warn = FALSE, encoding = "UTF-8"),
  collapse = "\n"
)
rm(.hc1_template_candidates, .hc1_template_file)

###############################################################################
## 2) ANALYSEKONFIGURATION
###############################################################################

MASTER_VERSION <- ANALYSIS_VERSION

STUDIES <- c(
  "AUT_2017",
  "DEU_2021",
  "GRC_2019"
)

AVAILABLE_STUDY_WEIGHTS <- tibble::tribble(
  ~study,     ~weight_mode,
  "AUT_2017", "unweighted",
  "AUT_2017", "demographic_weighted",
  "AUT_2017", "political_weighted",
  "DEU_2021", "unweighted",
  "DEU_2021", "demographic_weighted",
  "GRC_2019", "unweighted",
  "GRC_2019", "demographic_weighted"
)

WEIGHT_VARIABLES <- c(
  unweighted = NA_character_,
  demographic_weighted = "weight_polity_DEMOGRAPHIC",
  political_weighted = "weight_polity_POLITICAL"
)

WEIGHT_LABELS_DE <- c(
  unweighted = "ungewichtet",
  demographic_weighted = "demographisch gewichtet",
  political_weighted = "politisch gewichtet"
)

WEIGHT_STUBS <- c(
  unweighted = "UNWEIGHTED",
  demographic_weighted = "DEMOGRAPHIC",
  political_weighted = "POLITICAL"
)

COUNTRY_LABELS_DE <- c(
  AUT_2017 = "Österreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

DISTANCE_MEASURES <- c(
  "ap_close_weighted_distance",
  "ap_close_unweighted_distance",
  "ap_vote_weighted_distance"
)

DISTANCE_LABELS <- unname(
  AP_LABELS[
    DISTANCE_MEASURES
  ]
)

AP_DEFINITIONS_COMBINED <- c(
  ap_close_weighted_distance =
    "WCD = Weighted Close Distance (gewichtete Distanz zur nächststehenden Partei)",
  ap_close_unweighted_distance =
    "UCD = Unweighted Close Distance (ungewichtete Distanz zur nächststehenden Partei)",
  ap_vote_weighted_distance =
    "WVD = Weighted Vote Distance (gewichtete Distanz zur gewählten Partei)"
)

CONTROL_TEXT_DE <-
  paste(
    "Geschlecht, Alter, Links-Rechts-Selbsteinstufung,",
    "Bildung und Wohnortgröße"
  )

DIR_MODELS <- here(
  "outputs", "models", ANALYSIS_VERSION
)

DIR_PLOTS_INDIVIDUAL <- here(
  "outputs", "plots", ANALYSIS_VERSION, "individual"
)

DIR_PLOTS_COMBINED <- here(
  "outputs", "plots", ANALYSIS_VERSION, "combined"
)

DIR_TABLES_INDIVIDUAL <- here(
  "outputs", "tables", ANALYSIS_VERSION, "individual"
)

DIR_TABLES_COMBINED <- here(
  "outputs", "tables", ANALYSIS_VERSION, "combined"
)

DIR_DIAGNOSTICS <- here(
  "outputs", "diagnostics", ANALYSIS_VERSION
)

purrr::walk(
  c(
    DIR_MODELS,
    DIR_PLOTS_INDIVIDUAL,
    DIR_PLOTS_COMBINED,
    DIR_TABLES_INDIVIDUAL,
    DIR_TABLES_COMBINED,
    DIR_DIAGNOSTICS
  ),
  dir.create,
  recursive = TRUE,
  showWarnings = FALSE
)

###############################################################################
## 3) FALL-GEWICHT-MAẞ-KOMBINATIONEN
###############################################################################

PATH_ANALYSIS_MASTER <- here(
  "outputs",
  "models",
  "tidylpa_scaled_midpoint",
  "df_lpa_analysis_scaled_midpoint.rds"
)

if (!file.exists(PATH_ANALYSIS_MASTER)) {
  stop(
    "Analysedatensatz fehlt: ",
    PATH_ANALYSIS_MASTER,
    call. = FALSE
  )
}

df_master_check <- readRDS(
  PATH_ANALYSIS_MASTER
)

run_grid <- AVAILABLE_STUDY_WEIGHTS %>%
  tidyr::crossing(
    ap_measure = AP_MEASURES
  ) %>%
  dplyr::mutate(
    weight_variable =
      unname(
        WEIGHT_VARIABLES[
          weight_mode
        ]
      ),
    weight_available =
      purrr::map2_lgl(
        study,
        weight_variable,
        function(study_i, weight_i) {
          if (is.na(weight_i)) {
            return(TRUE)
          }

          if (!weight_i %in% names(df_master_check)) {
            return(FALSE)
          }

          x_i <- suppressWarnings(
            as.numeric(
              df_master_check[
                df_master_check$election_study_id == study_i,
                weight_i,
                drop = TRUE
              ]
            )
          )

          any(
            is.finite(x_i) &
              x_i > 0
          )
        }
      )
  )

if (any(!run_grid$weight_available)) {
  unavailable <- run_grid %>%
    dplyr::filter(
      !weight_available
    ) %>%
    dplyr::distinct(
      study,
      weight_mode,
      weight_variable
    )

  stop(
    paste0(
      "Eine vorgesehene Gewichtung fehlt oder enthält keine positiven Werte:\n",
      paste(
        paste0(
          unavailable$study,
          " | ",
          unavailable$weight_mode,
          " | ",
          unavailable$weight_variable
        ),
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

run_grid <- run_grid %>%
  dplyr::filter(weight_mode == "demographic_weighted", ap_measure %in% DISTANCE_MEASURES) %>%
  dplyr::select(
    -weight_available
  )

diss_write_csv(
  run_grid,
  file.path(
    DIR_DIAGNOSTICS,
    "00_model_grid.csv"
  )
)

active_grid <- run_grid

###############################################################################
## 4) ALLE EINZELMODELLE BERECHNEN
###############################################################################

run_results <- vector(
  "list",
  nrow(
    active_grid
  )
)

for (i in seq_len(nrow(active_grid))) {

  study_i <- active_grid$study[[i]]
  weight_i <- active_grid$weight_mode[[i]]
  measure_i <- active_grid$ap_measure[[i]]

  measure_stub_i <- AP_SHORT[[measure_i]]
  weight_stub_i <- WEIGHT_STUBS[[weight_i]]

  version_i <- paste(
    study_i,
    weight_stub_i,
    measure_stub_i,
    sep = "__"
  )

  model_dir_i <- file.path(
    DIR_MODELS,
    study_i,
    weight_stub_i,
    measure_stub_i
  )

  individual_plot_dir_i <- file.path(
    DIR_PLOTS_INDIVIDUAL,
    study_i,
    weight_stub_i,
    measure_stub_i
  )

  individual_table_dir_i <- file.path(
    DIR_TABLES_INDIVIDUAL,
    study_i,
    weight_stub_i,
    measure_stub_i
  )

  purrr::walk(
    c(
      model_dir_i,
      individual_plot_dir_i,
      individual_table_dir_i
    ),
    dir.create,
    recursive = TRUE,
    showWarnings = FALSE
  )

  script_i <- paste0(
    'VERSION <- "', version_i, '"\n',
    'ANALYSIS_STUDY <- "', study_i, '"\n',
    'ANALYSIS_WEIGHT_MODE <- "', weight_i, '"\n',
    'ANALYSIS_AP_MEASURE <- "', measure_i, '"\n',
    'ANALYSIS_OUTPUT_DIR <- "',
    normalizePath(
      model_dir_i,
      winslash = "/",
      mustWork = FALSE
    ),
    '"\n',
    template_text
  )

  temp_script_i <- file.path(
    tempdir(),
    paste0(
      "07_01_",
      version_i,
      ".R"
    )
  )

  writeLines(
    script_i,
    temp_script_i,
    useBytes = TRUE
  )

  cat(
    "\n============================================================\n",
    COUNTRY_LABELS_DE[[study_i]],
    " | ",
    WEIGHT_LABELS_DE[[weight_i]],
    " | ",
    AP_LABELS[[measure_i]],
    "\n============================================================\n",
    sep = ""
  )

  result_i <- tryCatch(
    {
      source(
        temp_script_i,
        echo = FALSE,
        local = new.env(
          parent = globalenv()
        )
      )

      plot_files_i <- list.files(
        file.path(
          model_dir_i,
          "plots"
        ),
        full.names = TRUE,
        pattern = "\\.png$"
      )

      table_files_i <- list.files(
        model_dir_i,
        full.names = TRUE,
        pattern = "\\.csv$"
      )

      if (length(plot_files_i) > 0) {
        file.copy(
          plot_files_i,
          individual_plot_dir_i,
          overwrite = TRUE
        )
      }

      if (length(table_files_i) > 0) {
        file.copy(
          table_files_i,
          individual_table_dir_i,
          overwrite = TRUE
        )
      }

      tibble::tibble(
        study = study_i,
        weight_mode = weight_i,
        ap_measure = measure_i,
        acronym = measure_stub_i,
        status = "SUCCESS",
        error = NA_character_
      )
    },
    error = function(e) {
      tibble::tibble(
        study = study_i,
        weight_mode = weight_i,
        ap_measure = measure_i,
        acronym = measure_stub_i,
        status = "FAILED",
        error = conditionMessage(e)
      )
    }
  )

  run_results[[i]] <- result_i
}

run_overview <- dplyr::bind_rows(
  run_results
)

diss_write_csv(
  run_overview,
  file.path(
    DIR_DIAGNOSTICS,
    "01_model_run_overview.csv"
  )
)

successful_grid <- run_overview %>%
  dplyr::filter(
    status == "SUCCESS"
  )

if (nrow(successful_grid) == 0) {
  stop(
    "Keines der Modelle wurde erfolgreich berechnet.",
    call. = FALSE
  )
}

###############################################################################
## 5) ERGEBNISSE EINLESEN UND ZUSAMMENFÜHREN
###############################################################################

read_model_result <- function(
    study,
    weight_mode,
    ap_measure,
    filename
) {
  study_arg <- as.character(study[[1]])
  weight_mode_arg <- as.character(weight_mode[[1]])
  ap_measure_arg <- as.character(ap_measure[[1]])

  model_dir_i <- file.path(
    DIR_MODELS,
    study_arg,
    WEIGHT_STUBS[[weight_mode_arg]],
    AP_SHORT[[ap_measure_arg]]
  )

  path_i <- file.path(
    model_dir_i,
    filename
  )

  if (!file.exists(path_i)) {
    warning(
      "Ergebnisdatei fehlt: ",
      path_i,
      call. = FALSE
    )
    return(tibble::tibble())
  }

  readr::read_csv(
    path_i,
    show_col_types = FALSE
  ) %>%
    dplyr::mutate(
      study = .env$study_arg,
      weight_mode = .env$weight_mode_arg,
      ap_measure = .env$ap_measure_arg,
      acronym = unname(AP_SHORT[.env$ap_measure_arg]),
      ap_label = unname(AP_LABELS[.env$ap_measure_arg]),
      country_label = unname(COUNTRY_LABELS_DE[.env$study_arg]),
      weight_label = unname(WEIGHT_LABELS_DE[.env$weight_mode_arg])
    )
}

map_successful_results <- function(filename) {
  purrr::pmap_dfr(
    successful_grid %>%
      dplyr::select(
        study,
        weight_mode,
        ap_measure
      ),
    function(
        study,
        weight_mode,
        ap_measure
    ) {
      read_model_result(
        study =
          study,
        weight_mode =
          weight_mode,
        ap_measure =
          ap_measure,
        filename =
          filename
      )
    }
  )
}

contrasts_all <- map_successful_results(
  "02_profile_to_ap_contrasts_vs_grayzone.csv"
)

predictions_all <- map_successful_results(
  "04_ap_to_profile_predicted_probabilities.csv"
)

changes_all <- map_successful_results(
  "05_ap_to_profile_probability_change_1sd.csv"
)

diagnostics_a <- map_successful_results(
  "03_profile_to_ap_diagnostics.csv"
)

diagnostics_b <- map_successful_results(
  "06_ap_to_profile_diagnostics.csv"
)

diagnostics_all <- dplyr::bind_rows(
  diagnostics_a,
  diagnostics_b
)

diss_write_csv(
  contrasts_all,
  file.path(
    DIR_TABLES_COMBINED,
    "01_all_profile_to_ap_contrasts.csv"
  )
)

diss_write_csv(
  predictions_all,
  file.path(
    DIR_TABLES_COMBINED,
    "02_all_ap_to_profile_predictions.csv"
  )
)

diss_write_csv(
  changes_all,
  file.path(
    DIR_TABLES_COMBINED,
    "03_all_probability_changes_1sd.csv"
  )
)

diss_write_csv(
  diagnostics_all,
  file.path(
    DIR_DIAGNOSTICS,
    "02_all_model_diagnostics.csv"
  )
)

###############################################################################
## 6) HILFSFUNKTIONEN FÜR KOMBINIERTE PLOTS
###############################################################################

wrap_caption_paragraphs <- function(
    paragraphs,
    width = 108
) {
  paste(
    vapply(
      paragraphs,
      function(x) {
        stringr::str_wrap(
          x,
          width = width
        )
      },
      character(1)
    ),
    collapse = "\n"
  )
}


format_n <- function(x) {
  scales::comma(
    x,
    big.mark = ".",
    decimal.mark = ",",
    accuracy = 1
  )
}

make_n_line <- function(
    diagnostics_data,
    study_i,
    weight_i
) {
  n_tbl <- diagnostics_data %>%
    dplyr::filter(
      direction == "ap_to_profile",
      study == study_i,
      weight_mode == weight_i,
      ap_measure %in% DISTANCE_MEASURES
    ) %>%
    dplyr::select(
      ap_measure,
      n
    ) %>%
    dplyr::distinct() %>%
    dplyr::mutate(
      ap_measure =
        factor(
          ap_measure,
          levels =
            DISTANCE_MEASURES
        )
    ) %>%
    dplyr::arrange(
      ap_measure
    )

  paste0(
    AP_SHORT[
      as.character(
        n_tbl$ap_measure
      )
    ],
    ": N = ",
    vapply(
      n_tbl$n,
      format_n,
      character(1)
    ),
    collapse = "; "
  )
}

distance_definition_line <- paste(
  AP_DEFINITIONS_COMBINED,
  collapse = "; "
)

make_combined_caption <- function(
    type,
    n_line
) {
  common <- c(
    paste0(
      "Operationalisierungen: ",
      distance_definition_line,
      "."
    ),
    paste0(
      "Analyseumfang: ",
      n_line,
      "."
    ),
    paste0(
      "Kontrollvariablen: ",
      CONTROL_TEXT_DE,
      "."
    )
  )

  paragraphs <- switch(
    type,

    profile_to_ap = c(
      paste0(
        "Lesehilfe: Die Werte geben an, um wie viele Punkte sich die erwartete ",
        "affektive Polarisierung des jeweiligen Profils von der Grauzone ",
        "unterscheidet. Ein Wert von 1,0 entspricht einem Unterschied von ",
        "einem Skalenpunkt."
      ),
      common[1:2],
      "Distal-Outcome-Modelle im Fixed-Parameter-Two-Step-Verfahren.",
      common[3]
    ),

    probability_change = c(
      paste0(
        "Lesehilfe: Die Werte zeigen, um wie viele Prozentpunkte sich die ",
        "vorhergesagte Wahrscheinlichkeit des jeweiligen Profils im Durchschnitt ",
        "verändert, wenn das jeweilige AP-Maß um eine Standardabweichung steigt. ",
        "Ein Wert von 0,10 entspricht einem Anstieg um 10 Prozentpunkte; ein ",
        "Wert von -0,10 einem Rückgang um 10 Prozentpunkte."
      ),
      common[1:2],
      paste0(
        "Die Prädiktoren wurden innerhalb des jeweiligen Landes standardisiert; ",
        "die Effekte der drei Distanzmaße sind deshalb unmittelbar vergleichbar."
      ),
      "Multinomiale Regressionen im Fixed-Parameter-Two-Step-Verfahren.",
      common[3]
    ),

    probabilities = c(
      paste0(
        "Lesehilfe: Null bezeichnet den gewichteten Mittelwert des jeweiligen ",
        "AP-Maßes. Ein Wert von +1 entspricht einer Standardabweichung oberhalb, ",
        "ein Wert von -1 einer Standardabweichung unterhalb dieses Mittelwerts."
      ),
      paste0(
        "Die unterschiedlichen Ausgangsniveaus der Linien berücksichtigen die ",
        "empirischen Profilgrößen."
      ),
      common[1:2],
      "Multinomiale Regressionen im Fixed-Parameter-Two-Step-Verfahren.",
      common[3]
    )
  )

  wrap_caption_paragraphs(
    paragraphs,
    width = 108
  )
}

###############################################################################
## 7) KOMBINIERTE PLOTS JE FALL UND GEWICHTUNG
###############################################################################

successful_study_weights <- successful_grid %>%
  dplyr::distinct(
    study,
    weight_mode
  )

for (j in seq_len(nrow(successful_study_weights))) {

  study_j <- successful_study_weights$study[[j]]
  weight_j <- successful_study_weights$weight_mode[[j]]

  country_label_j <- COUNTRY_LABELS_DE[[study_j]]
  weight_label_j <- WEIGHT_LABELS_DE[[weight_j]]
  weight_stub_j <- WEIGHT_STUBS[[weight_j]]

  plot_dir_j <- file.path(
    DIR_PLOTS_COMBINED,
    study_j,
    weight_stub_j
  )

  dir.create(
    plot_dir_j,
    recursive = TRUE,
    showWarnings = FALSE
  )

  n_line_j <- make_n_line(
    diagnostics_data =
      diagnostics_all,
    study_i =
      study_j,
    weight_i =
      weight_j
  )

  profile_order_j <- unname(
    class_labels[[study_j]]
  )

  # A) Profile -> AP
  contrasts_j <- contrasts_all %>%
    dplyr::filter(
      study == study_j,
      weight_mode == weight_j,
      ap_measure %in% DISTANCE_MEASURES
    ) %>%
    dplyr::mutate(
      ap_label =
        factor(
          ap_label,
          levels =
            DISTANCE_LABELS
        ),
      profile_label =
        factor(
          profile_label,
          levels =
            profile_order_j
        )
    )

  if (nrow(contrasts_j) > 0) {
    plot_a_j <- ggplot(
      contrasts_j,
      aes(
        x =
          difference,
        y =
          profile_label,
        shape =
          ap_label,
        group =
          ap_label
      )
    ) +
      geom_vline(
        xintercept = 0,
        linewidth = 0.5,
        linetype = "dashed",
        color = "grey50"
      ) +
      geom_errorbar(
        aes(
          xmin =
            conf_low,
          xmax =
            conf_high
        ),
        orientation = "y",
        width = 0,
        position =
          position_dodge(
            width = 0.5
          ),
        linewidth = 0.8
      ) +
      geom_point(
        position =
          position_dodge(
            width = 0.5
          ),
        size = 3
      ) +
      scale_shape_manual(
        values =
          MEASURE_SHAPES[
            DISTANCE_LABELS
          ],
        name =
          "Operationalisierung"
      ) +
      labs(
        title =
          paste0(
            country_label_j,
            " – Affektive Polarisierung nach Demokratieprofil"
          ),
        subtitle =
          paste0(
            "Distanzmaße; adjustierte Unterschiede gegenüber der Grauzone, ",
            weight_label_j
          ),
        x =
          "Adjustierte Differenz in affektiver Polarisierung",
        y =
          NULL,
        caption =
          make_combined_caption(
            type =
              "profile_to_ap",
            n_line =
              n_line_j
          )
      ) +
      theme_minimal(
        base_size = 13
      ) +
      theme(
        plot.title =
          element_text(
            face = "bold"
          ),
        plot.title.position =
          "plot",
        plot.caption.position =
          "plot",
        panel.grid.minor =
          element_blank(),
        legend.position =
          "bottom",
        plot.caption =
          element_text(
            hjust = 0,
            lineheight = 1.10,
            size = 9.2,
            margin =
              margin(
                t = 12
              )
          ),
        plot.margin =
          margin(
            t = 15,
            r = 25,
            b = 40,
            l = 15
          )
      )

    ggsave(
      filename =
        file.path(
          plot_dir_j,
          "01_distance_measures_profile_to_ap.png"
        ),
      plot =
        plot_a_j,
      width = 14,
      height = 9.5,
      dpi = 300,
      manuscript_only_referenced =
        !isTRUE(MANUSCRIPT_EXPORT_ALL_COMBINED)
    )
  }

  # B) +1 SD AP -> Profilwahrscheinlichkeit
  changes_j <- changes_all %>%
    dplyr::filter(
      study == study_j,
      weight_mode == weight_j,
      ap_measure %in% DISTANCE_MEASURES
    ) %>%
    dplyr::mutate(
      ap_label =
        factor(
          ap_label,
          levels =
            DISTANCE_LABELS
        ),
      profile_label =
        factor(
          profile_label,
          levels =
            profile_order_j
        )
    )

  if (nrow(changes_j) > 0) {
    plot_b_j <- ggplot(
      changes_j,
      aes(
        x =
          probability_change_1sd,
        y =
          profile_label,
        shape =
          ap_label,
        group =
          ap_label
      )
    ) +
      geom_vline(
        xintercept = 0,
        linewidth = 0.5,
        linetype = "dashed",
        color = "grey50"
      ) +
      geom_errorbar(
        aes(
          xmin =
            conf_low,
          xmax =
            conf_high
        ),
        orientation = "y",
        width = 0,
        position =
          position_dodge(
            width = 0.5
          ),
        linewidth = 0.8
      ) +
      geom_point(
        position =
          position_dodge(
            width = 0.5
          ),
        size = 3
      ) +
      scale_shape_manual(
        values =
          MEASURE_SHAPES[
            DISTANCE_LABELS
          ],
        name =
          "Operationalisierung"
      ) +
      scale_x_continuous(
        labels =
          scales::label_percent(
            accuracy = 1,
            decimal.mark = ","
          )
      ) +
      labs(
        title =
          paste0(
            country_label_j,
            " – Veränderung der Profilwahrscheinlichkeit"
          ),
        subtitle =
          paste0(
            "Distanzmaße; Veränderung bei +1 Standardabweichung, ",
            weight_label_j
          ),
        x =
          "Durchschnittliche Veränderung der vorhergesagten Profilwahrscheinlichkeit",
        y =
          NULL,
        caption =
          make_combined_caption(
            type =
              "probability_change",
            n_line =
              n_line_j
          )
      ) +
      theme_minimal(
        base_size = 13
      ) +
      theme(
        plot.title =
          element_text(
            face = "bold"
          ),
        plot.title.position =
          "plot",
        plot.caption.position =
          "plot",
        panel.grid.minor =
          element_blank(),
        legend.position =
          "bottom",
        plot.caption =
          element_text(
            hjust = 0,
            lineheight = 1.10,
            size = 9.2,
            margin =
              margin(
                t = 12
              )
          ),
        plot.margin =
          margin(
            t = 15,
            r = 25,
            b = 40,
            l = 15
          )
      )

    ggsave(
      filename =
        file.path(
          plot_dir_j,
          "02_distance_measures_probability_change_1sd.png"
        ),
      plot =
        plot_b_j,
      width = 14,
      height = 10,
      dpi = 300,
      manuscript_only_referenced =
        !isTRUE(MANUSCRIPT_EXPORT_ALL_COMBINED)
    )
  }

  # C) Wahrscheinlichkeitskurven
  predictions_j <- predictions_all %>%
    dplyr::filter(
      study == study_j,
      weight_mode == weight_j,
      ap_measure %in% DISTANCE_MEASURES
    ) %>%
    dplyr::mutate(
      ap_label =
        factor(
          ap_label,
          levels =
            DISTANCE_LABELS
        ),
      profile_label =
        factor(
          profile_label,
          levels =
            profile_order_j
        )
    )

  if (nrow(predictions_j) > 0) {
    plot_c_j <- ggplot(
      predictions_j,
      aes(
        x =
          ap_z,
        y =
          probability,
        color =
          profile_label,
        fill =
          profile_label
      )
    ) +
      geom_ribbon(
        aes(
          ymin =
            conf_low,
          ymax =
            conf_high
        ),
        alpha = 0.10,
        color = NA
      ) +
      geom_line(
        linewidth = 1
      ) +
      facet_wrap(
        vars(
          ap_label
        ),
        ncol = 3
      ) +
      scale_color_manual(
        values =
          profile_colors,
        name =
          "Demokratieprofil"
      ) +
      scale_fill_manual(
        values =
          profile_colors,
        guide = "none"
      ) +
      scale_y_continuous(
        labels =
          scales::label_percent(
            accuracy = 1,
            decimal.mark = ","
          ),
        limits = c(
          0,
          1
        )
      ) +
      labs(
        title =
          paste0(
            country_label_j,
            " – Affektive Polarisierung und Profilwahrscheinlichkeit"
          ),
        subtitle =
          paste0(
            "Distanzmaße auf einer standardisierten Skala, ",
            weight_label_j
          ),
        x =
          "Affektive Polarisierung in Standardabweichungen",
        y =
          "Vorhergesagte Wahrscheinlichkeit",
        caption =
          make_combined_caption(
            type =
              "probabilities",
            n_line =
              n_line_j
          )
      ) +
      theme_minimal(
        base_size = 13
      ) +
      theme(
        plot.title =
          element_text(
            face = "bold"
          ),
        plot.title.position =
          "plot",
        plot.caption.position =
          "plot",
        panel.grid.minor =
          element_blank(),
        legend.position =
          "bottom",
        strip.text =
          element_text(
            face = "bold"
          ),
        plot.caption =
          element_text(
            hjust = 0,
            lineheight = 1.10,
            size = 9.2,
            margin =
              margin(
                t = 12
              )
          ),
        plot.margin =
          margin(
            t = 15,
            r = 25,
            b = 40,
            l = 15
          )
      )

    ggsave(
      filename =
        file.path(
          plot_dir_j,
          "03_distance_measures_profile_probabilities_zscale.png"
        ),
      plot =
        plot_c_j,
      width = 16,
      height = 10,
      dpi = 300,
      manuscript_only_referenced =
        !isTRUE(MANUSCRIPT_EXPORT_ALL_COMBINED)
    )
  }
}

###############################################################################
## 8) ABSCHLUSS
###############################################################################

cat(
  "\n============================================================\n",
  "ALLE FÄLLE UND GEWICHTUNGEN ABGESCHLOSSEN\n",
  "============================================================\n",
  "Modelle: ", DIR_MODELS, "\n",
  "Plots: ", here("outputs", "plots", ANALYSIS_VERSION), "\n",
  "Tabellen: ", here("outputs", "tables", ANALYSIS_VERSION), "\n",
  "Diagnostik: ", DIR_DIAGNOSTICS, "\n\n",
  "Politische Gewichtungen werden ausschließlich für Österreich berechnet.\n",
  "Kombinierte Plots enthalten ausschließlich WCD, UCD und WVD.\n",
  sep = ""
)
# @ende

# rq3-12  Affektive Polarisierung – Kontrollvarianten ----
# @schritt rq3-12
# Separater AP-Kontrollvariablenvergleich, 11.11.2026.
# Aus der Projektwurzel ausführen: python3 replikation.py schritt rq3-12
# Ausschließlich outputs/sensitivity/ap_controls_2026-11-11/ wird geschrieben.
# Bestehende Schätzungen und das LPA-Messmodell werden nur gelesen.

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
})
ROOT <- normalizePath(getwd())
OUT <- file.path(ROOT, "outputs/sensitivity/ap_controls_2026-11-11")
stopifnot(file.exists(file.path(ROOT, "analysis/07_01_ap_hc1_from_saved_models_template.R")))
if (file.exists(file.path(OUT, "COMPLETE.json"))) {
  stop("Dieser Vergleich ist bereits abgeschlossen. Vorhandene Ergebnisse werden nicht überschrieben.")
}
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(OUT, "models"), showWarnings = FALSE)
dir.create(file.path(OUT, "tables"), showWarnings = FALSE)
dir.create(file.path(OUT, "figures"), showWarnings = FALSE)
N_DRAWS <- 2000L
RIDGE_SD <- 10

# Nur mathematische Funktionsdefinitionen und Bezeichnungen übernehmen;
# der ausführende Teil des ursprünglichen Skripts wird niemals ausgeführt.
template <- file.path(ROOT, "analysis/07_01_ap_hc1_from_saved_models_template.R")
helpers <- c("log_sum_exp_rows", "safe_inverse", "make_psd", "hc1_sandwich",
             "weighted_sd", "make_log_densities", "softmax_reference", "unpack_beta",
             "make_distal_objective", "make_structural_objective", "predict_probabilities",
             "class_labels", "reference_classes")
for (expr in parse(template)) {
  if (is.call(expr) && identical(expr[[1]], as.name("<-")) &&
      is.symbol(expr[[2]]) && as.character(expr[[2]]) %in% helpers) eval(expr)
}
stopifnot(all(vapply(helpers, exists, logical(1))))
# Algebraisch identische, schnellere Zeilenmaxima für die Simulationen.
log_sum_exp_rows <- function(x) {
  row_max <- matrixStats::rowMaxs(x)
  row_max + log(rowSums(exp(x - row_max)))
}
softmax_reference <- function(eta_nonref, classes, reference_class) {
  eta <- matrix(0, nrow(eta_nonref), classes)
  eta[, setdiff(seq_len(classes), reference_class)] <- eta_nonref
  z <- exp(eta - matrixStats::rowMaxs(eta))
  z / rowSums(z)
}
class_labels <- lapply(class_labels, function(x) gsub("neigende", "geneigte", x, fixed=TRUE))
BASE_CONTROLS <- c("gender_female", "age_clean", "left_right_clean",
                   "education_recodedHigh", "rural_largecity")
EDU_CONTROLS <- c(BASE_CONTROLS, "education_recodedLow")
INCOME_CONTROLS <- c(EDU_CONTROLS, "hh_income_rank")
SPEC_CONTROLS <- list(S0=BASE_CONTROLS, S1=EDU_CONTROLS, S2=EDU_CONTROLS,
                     S3=INCOME_CONTROLS,
                     S4=setdiff(INCOME_CONTROLS, "left_right_clean"))
SPEC_LABELS <- c(S0="S0: bisheriges Modell", S1="S1: Bildung dreistufig",
                 S2="S2: Bildung dreistufig, Einkommensfälle",
                 S3="S3: zusätzlich Haushaltseinkommen",
                 S4="S4: wie S3, ohne Links-Rechts")
MEASURES <- c(WCD="ap_close_weighted_distance", UCD="ap_close_unweighted_distance",
              WVD="ap_vote_weighted_distance")
COUNTRIES <- c(AUT_2017="Österreich 2017", DEU_2021="Deutschland 2021",
               GRC_2019="Griechenland 2019")
DATA_PATH <- file.path(ROOT, "outputs/models/tidylpa_scaled_midpoint/df_lpa_analysis_scaled_midpoint.rds")
dat <- readRDS(DATA_PATH)
dat$respondent_id <- as.character(dat$respondent_id)
dat$election_study_id <- as.character(dat$election_study_id)

config <- list(date="2026-11-11", weights="demographic_weighted", ridge_sd=RIDGE_SD,
               simulations=N_DRAWS, specs=SPEC_CONTROLS, labels=SPEC_LABELS,
               measures=MEASURES, countries=COUNTRIES,
               ap_standardization="Baseline mean and weighted SD fixed within each country and measure for ALL specifications",
               probability_contrast="Symmetric AP +/- 0.5 baseline SD, observed covariate distribution, weighted average",
               measurement_model="Original unweighted LPA means/covariances fixed; original mixing proportions fixed in distal model",
               baseline="S0 point estimates and HC1 covariance copied from saved v3_HC1 models; baseline reoptimization is diagnostic only",
               template_md5=unname(tools::md5sum(template)), data_md5=unname(tools::md5sum(DATA_PATH)))
jsonlite::write_json(config, file.path(OUT,"config.json"), pretty=TRUE, auto_unbox=TRUE)
source("ablauf/baustein.R", local = TRUE)
writeLines(abschnitt_text("rq3-12"), file.path(OUT, "analysis_script.R"), useBytes = TRUE)

write_table <- function(x, name) write.csv(x, file.path(OUT,"tables",paste0(name,".csv")),
                                         row.names=FALSE, na="", fileEncoding="UTF-8")
bind_rows_safe <- function(x) bind_rows(x)
center_controls <- function(df, controls, weights) {
  raw <- as.matrix(df[,controls,drop=FALSE]); storage.mode(raw) <- "double"
  centers <- colSums(raw * weights)/sum(weights)
  list(x=sweep(raw,2,centers,"-"), center=centers)
}

fit_multistart <- function(objective, starts) {
  fits <- lapply(starts, function(start) tryCatch({
    f <- nlminb(start, objective=function(p) objective(p,FALSE),
                gradient=function(p) objective(p,TRUE),
                control=list(iter.max=3000, eval.max=6000, rel.tol=1e-12, x.tol=1e-10))
    f$max_gradient <- max(abs(objective(f$par,TRUE)))
    f
  }, error=function(e) list(objective=Inf, convergence=999L, message=conditionMessage(e))))
  values <- vapply(fits, function(x) x$objective, numeric(1))
  if (!any(is.finite(values))) stop("Alle Optimierungsstarts fehlgeschlagen")
  best <- fits[[which.min(values)]]
  # BFGS-Nachpolitur nur, wenn sie das Optimum nicht verschlechtert.
  initial_hessian <- optimHess(best$par, function(p) objective(p,FALSE), function(p) objective(p,TRUE))
  parameter_scale <- 1/sqrt(pmax(abs(diag(initial_hessian)),1e-6))
  polish <- optim(best$par, function(p) objective(p,FALSE), function(p) objective(p,TRUE),
                  method="BFGS", control=list(maxit=5000,reltol=1e-14,parscale=parameter_scale))
  polished_gradient <- max(abs(objective(polish$par,TRUE)))
  if (is.finite(polish$value) && polish$value <= best$objective + 1e-7 &&
      polish$convergence==0L &&
      (polished_gradient < best$max_gradient ||
       (best$convergence!=0L && polished_gradient < 0.001))) {
    best$par <- polish$par; best$objective <- polish$value
    best$convergence <- polish$convergence
    best$max_gradient <- max(abs(objective(polish$par,TRUE)))
  }
  h <- optimHess(best$par, function(p) objective(p,FALSE), function(p) objective(p,TRUE))
  h <- (h+t(h))/2
  ev <- eigen(h,symmetric=TRUE,only.values=TRUE)$values
  if (min(ev) <= 0 || best$max_gradient > 0.005 || best$convergence != 0L) {
    stop(sprintf("Ungültige Lösung: convergence=%d (%s); gradient=%.6g; min eigenvalue=%.6g; polish=%d/%.6g",
                 best$convergence,best$message,best$max_gradient,min(ev),polish$convergence,polished_gradient))
  }
  best$hessian <- h
  best$min_hessian_eigen <- min(ev)
  best$start_objectives <- values
  best
}

infer_effects <- function(par_a, cov_a, par_b, cov_b, x_b, weights, classes, reference,
                          labels, seed, baseline=NULL) {
  set.seed(seed)
  draws_a <- MASS::mvrnorm(N_DRAWS, par_a, make_psd(cov_a))
  a <- bind_rows(lapply(setdiff(seq_len(classes),reference), function(k) {
    values <- draws_a[,k]-draws_a[,reference]
    data.frame(direction="profile_to_ap", profile_class=k, profile_label=labels[[as.character(k)]],
               estimate=par_a[k]-par_a[reference],
               conf_low=unname(quantile(values,.025)),conf_high=unname(quantile(values,.975)))
  }))
  means <- data.frame(profile_class=seq_len(classes),profile_label=unname(labels),
                      estimate=par_a[seq_len(classes)],
                      conf_low=apply(draws_a[,seq_len(classes),drop=FALSE],2,quantile,.025),
                      conf_high=apply(draws_a[,seq_len(classes),drop=FALSE],2,quantile,.975))
  set.seed(seed+1L)
  draws_b <- MASS::mvrnorm(N_DRAWS, par_b, make_psd(cov_b))
  low <- high <- x_b
  low[,"ap_z"] <- x_b[,"ap_z"]-.5
  high[,"ap_z"] <- x_b[,"ap_z"]+.5
  effect <- function(p) colSums(weights*(predict_probabilities(p,high,classes,reference)-
                                        predict_probabilities(p,low,classes,reference)))/sum(weights)
  point <- effect(par_b)
  sims <- t(vapply(seq_len(N_DRAWS),function(i) effect(draws_b[i,]),numeric(classes)))
  stopifnot(abs(sum(point))<1e-12, max(abs(rowSums(sims)))<1e-12)
  b <- data.frame(direction="ap_to_profile",profile_class=seq_len(classes),
                  profile_label=unname(labels),estimate=point*100,
                  conf_low=apply(sims,2,quantile,.025)*100,
                  conf_high=apply(sims,2,quantile,.975)*100)
  if (!is.null(baseline)) {
    # S0 inhaltlich exakt wie im bisherigen Ergebnis, einschließlich Intervalle.
    aa <- baseline$a$contrasts; bb <- baseline$b$average_probability_changes
    ia <- match(a$profile_class,aa$profile_class);ib <- match(b$profile_class,bb$profile_class)
    stopifnot(max(abs(a$estimate-aa$difference[ia]))<1e-8,
              max(abs(b$estimate-bb$probability_change_1sd[ib]*100))<1e-8)
    a$conf_low <- aa$conf_low[ia]; a$conf_high <- aa$conf_high[ia]
    b$conf_low <- bb$conf_low[ib]*100; b$conf_high <- bb$conf_high[ib]*100
  }
  list(effects=bind_rows(a,b),means=means)
}

effects <- samples <- diagnostics <- baseline_checks <- list()
for (study in names(COUNTRIES)) {
  bundle_path <- file.path(ROOT,"outputs/diagnostics/twostep_readiness_scaled_midpoint/measurement_bundles",
                           paste0("twostep_measurement_bundle_",study,".rds"))
  bundle <- readRDS(bundle_path)
  country <- dat[dat$election_study_id==study,]
  country <- country[match(as.character(bundle$respondent_ids_step1),country$respondent_id),]
  stopifnot(!anyNA(country$respondent_id))
  K <- bundle$classes; ref <- unname(reference_classes[[study]])
  mixing <- bundle$mixing_proportions_step1/sum(bundle$mixing_proportions_step1)
  ind <- bundle$indicator_vars_analysis
  for (measure in names(MEASURES)) {
    variable <- MEASURES[[measure]]
    key <- paste(study,measure,sep="_")
    cache <- file.path(OUT,"models",paste0(key,"_comparison.rds"))
    if (file.exists(cache)) {
      cached <- readRDS(cache)
      effects[[key]] <- cached$effects;samples[[key]] <- cached$samples
      diagnostics[[key]] <- cached$diagnostics;baseline_checks[[key]] <- cached$baseline_checks
      cat("Vorhandener separater Vergleich gelesen: ",key,"\n",sep="");flush.console();next
    }
    src <- file.path(ROOT,"outputs/models/07_01_affective_polarization_all_cases_v3_HC1",
                      study,"DEMOGRAPHIC",measure)
    saved_a <- readRDS(file.path(src,"model_profile_to_ap.rds"))
    saved_b <- readRDS(file.path(src,"model_ap_to_profile.rds"))
    ok <- complete.cases(country[,c(ind,variable,BASE_CONTROLS)]) &
      is.finite(country[[variable]]) & is.finite(country$weight_polity_DEMOGRAPHIC) &
      country$weight_polity_DEMOGRAPHIC>0
    base <- country[ok,]
    stopifnot(nrow(base)==saved_a$diagnostics$n, nrow(base)==saved_b$diagnostics$n)
    base_w <- base$weight_polity_DEMOGRAPHIC/mean(base$weight_polity_DEMOGRAPHIC)
    base_center <- center_controls(base,BASE_CONTROLS,base_w)$center
    ap_mean <- weighted.mean(base[[variable]],base_w)
    ap_sd <- weighted_sd(base[[variable]],base_w)
    stopifnot(abs(ap_mean-saved_b$diagnostics$ap_mean)<1e-10,
              abs(ap_sd-saved_b$diagnostics$ap_sd)<1e-10)
    inc_ok <- complete.cases(base[,c("hh_income_rank","education_recodedLow")])
    seed <- 20260730L + match(study,names(COUNTRIES))*10000L + 200L +
      match(measure,c("WV","WCD","UCD","WVD"))
    model_outputs <- case_effects <- case_samples <- case_diagnostics <- list()
    case_checks <- NULL
    for (spec in names(SPEC_CONTROLS)) {
      df <- if(spec %in% c("S2","S3","S4")) base[inc_ok,] else base
      controls <- SPEC_CONTROLS[[spec]]
      stopifnot(all(complete.cases(df[,controls])), length(unique(df$respondent_id))==nrow(df))
      w <- df$weight_polity_DEMOGRAPHIC/mean(df$weight_polity_DEMOGRAPHIC)
      cc <- center_controls(df,controls,w); X <- cc$x
      z <- (df[[variable]]-ap_mean)/ap_sd
      xb <- cbind("(Intercept)"=1,ap_z=z,X)
      stopifnot(qr(xb)$rank==ncol(xb))
      density <- make_log_densities(as.matrix(df[,ind]),bundle$means,bundle$covariance)
      objective_a <- make_distal_objective(df[[variable]],X,density,mixing,w,K,RIDGE_SD)
      mask <- rep(colnames(xb)!="(Intercept)",K-1L)
      objective_b <- make_structural_objective(xb,density,w,K,ref,mask,RIDGE_SD)

      # Die Baseline ist ein zulässiger Start der erweiterten Modelle;
      # neue Koeffizienten beginnen bei null. Intercepts werden umzentriert.
      old_gamma <- setNames(saved_a$par[K+seq_along(BASE_CONTROLS)],BASE_CONTROLS)
      gamma <- setNames(rep(0,length(controls)),controls)
      common <- intersect(controls,BASE_CONTROLS);gamma[common] <- old_gamma[common]
      shift <- sum(old_gamma[common]*(cc$center[common]-base_center[common]))
      start_a <- c(saved_a$par[seq_len(K)]+shift,gamma,tail(saved_a$par,1))
      old_beta <- matrix(saved_b$par,nrow=length(BASE_CONTROLS)+2L,
                         dimnames=list(c("(Intercept)","ap_z",BASE_CONTROLS),NULL))
      beta <- matrix(0,ncol(xb),K-1L,dimnames=list(colnames(xb),NULL))
      common_beta <- intersect(rownames(beta),rownames(old_beta))
      beta[common_beta,] <- old_beta[common_beta,,drop=FALSE]
      beta["(Intercept)",] <- beta["(Intercept)",] +
        colSums(old_beta[common,,drop=FALSE]*(cc$center[common]-base_center[common]))
      start_b <- as.vector(beta)
      post <- exp(sweep(density,2,log(mixing),"+")-
                    log_sum_exp_rows(sweep(density,2,log(mixing),"+")))
      initial_means <- colSums(post*w*df[[variable]])/colSums(post*w)
      neutral_a <- c(initial_means,rep(0,length(controls)),log(weighted_sd(df[[variable]],w)))
      neutral_beta <- beta*0
      neutral_beta[1,] <- log(mixing[setdiff(seq_len(K),ref)]/mixing[ref])
      set.seed(seed+match(spec,names(SPEC_CONTROLS)))
      starts_a <- list(start_a,neutral_a,start_a+rnorm(length(start_a),0,.03))
      starts_b <- list(start_b,as.vector(neutral_beta),start_b+rnorm(length(start_b),0,.03))
      fa <- fit_multistart(objective_a,starts_a)
      fb <- fit_multistart(objective_b,starts_b)
      if (spec=="S0") {
        oa <- objective_a(saved_a$par);ob <- objective_b(saved_b$par)
        stopifnot(abs(oa-saved_a$diagnostics$objective)<1e-7,
                  abs(ob-saved_b$diagnostics$objective)<1e-7)
        case_checks <- data.frame(study=study,measure=measure,
          direction=c("profile_to_ap","ap_to_profile"),
          saved_objective=c(oa,ob),refit_objective=c(fa$objective,fb$objective),
          improvement=c(oa-fa$objective,ob-fb$objective),
          max_parameter_difference=c(max(abs(fa$par-saved_a$par)),max(abs(fb$par-saved_b$par))))
        par_a <- saved_a$par;par_b <- saved_b$par
        cov_a <- saved_a$vcov_hc1;cov_b <- saved_b$vcov_hc1
        score_a <- saved_a$score_matrix;score_b <- saved_b$score_matrix
      } else {
        par_a <- fa$par;par_b <- fb$par
        # Unpenalisierte individuelle Scores, mit denselben Analysegewichten.
        score_a <- t(vapply(seq_len(nrow(df)),function(i) {
          oi <- make_distal_objective(df[[variable]][i],X[i,,drop=FALSE],
                   density[i,,drop=FALSE],mixing,1,K,Inf)
          -oi(par_a,TRUE)*w[i]
        },numeric(length(par_a))))
        score_b <- t(vapply(seq_len(nrow(df)),function(i) {
          oi <- make_structural_objective(xb[i,,drop=FALSE],density[i,,drop=FALSE],
                    1,K,ref,rep(FALSE,length(par_b)),Inf)
          -oi(par_b,TRUE)*w[i]
        },numeric(length(par_b))))
        cov_a <- hc1_sandwich(solve(fa$hessian),score_a)$vcov
        cov_b <- hc1_sandwich(solve(fb$hessian),score_b)$vcov
      }
      for (cv in list(cov_a,cov_b)) {
        stopifnot(min(eigen(cv,symmetric=TRUE,only.values=TRUE)$values)>-1e-8)
      }
      # Analytische Gradienten unabhängig numerisch an einem nichtoptimalen
      # Parametervektor prüfen (einmal je Modellrichtung und Kombination).
      if (spec=="S3") {
        ga <- numDeriv::grad(function(p) objective_a(p,FALSE),neutral_a)
        gb <- numDeriv::grad(function(p) objective_b(p,FALSE),as.vector(neutral_beta))
        stopifnot(max(abs(ga-objective_a(neutral_a,TRUE))/(1+abs(ga)))<1e-5,
                  max(abs(gb-objective_b(as.vector(neutral_beta),TRUE))/(1+abs(gb)))<1e-5)
      }
      inf <- infer_effects(par_a,cov_a,par_b,cov_b,xb,w,K,ref,class_labels[[study]],seed,
                           if(spec=="S0") list(a=saved_a,b=saved_b) else NULL)
      ef <- inf$effects %>% mutate(study=study,measure=measure,spec=spec,n=nrow(df),
                                   excludes_zero=conf_low>0 | conf_high<0,
                                   ap_baseline_sd=ap_sd)
      case_effects[[spec]] <- ef
      case_samples[[spec]] <- data.frame(study=study,measure=measure,spec=spec,
                   n=nrow(df),n_baseline=nrow(base),lost=nrow(base)-nrow(df),
                   loss_pct=100*(nrow(base)-nrow(df))/nrow(base),
                   effective_n=sum(w)^2/sum(w^2),
                   controls=paste(controls,collapse=" | "),ap_baseline_mean=ap_mean,ap_baseline_sd=ap_sd,
                   ap_sample_sd=weighted_sd(df[[variable]],w))
      case_diagnostics[[spec]] <- data.frame(study=study,measure=measure,spec=spec,
                   direction=c("profile_to_ap","ap_to_profile"),n=nrow(df),
                   objective=c(objective_a(par_a),objective_b(par_b)),
                   max_gradient=c(max(abs(objective_a(par_a,TRUE))),max(abs(objective_b(par_b,TRUE)))),
                   convergence=c(fa$convergence,fb$convergence),
                   min_hessian_eigen=c(fa$min_hessian_eigen,fb$min_hessian_eigen),
                   n_parameters=c(length(par_a),length(par_b)),
                   hc1_factor=nrow(df)/(nrow(df)-c(length(par_a),length(par_b))))
      model_outputs[[spec]] <- list(spec=spec,ids=df$respondent_id,controls=controls,
           control_centers=cc$center,ap_mean=ap_mean,ap_sd=ap_sd,weights=w,
           profile_to_ap=list(par=par_a,vcov_hc1=cov_a,
                              fit=if(spec=="S0") saved_a$fit else fa,
                              baseline_refit_check=if(spec=="S0") fa else NULL,
                              score_matrix=score_a,
                              adjusted_means=inf$means),
           ap_to_profile=list(par=par_b,vcov_hc1=cov_b,
                              fit=if(spec=="S0") saved_b$fit else fb,
                              baseline_refit_check=if(spec=="S0") fb else NULL,
                              score_matrix=score_b),
           baseline_source=src,measurement_bundle=bundle_path)
      cat(sprintf("%s %s: %s, N=%d, Gradienten %.3g / %.3g\n",study,measure,spec,nrow(df),
                  tail(case_diagnostics[[spec]]$max_gradient,2)[1],
                  tail(case_diagnostics[[spec]]$max_gradient,1)));flush.console()
    }
    result <- list(models=model_outputs,effects=bind_rows(case_effects),samples=bind_rows(case_samples),
                   diagnostics=bind_rows(case_diagnostics),baseline_checks=case_checks)
    stopifnot(identical(result$models$S0$ids,result$models$S1$ids),
              identical(result$models$S2$ids,result$models$S3$ids),
              identical(result$models$S3$ids,result$models$S4$ids))
    saveRDS(result,cache)
    effects[[key]] <- result$effects;samples[[key]] <- result$samples
    diagnostics[[key]] <- result$diagnostics;baseline_checks[[key]] <- result$baseline_checks
    write_table(bind_rows(effects),"effects_partial")
  }
}

all_effects <- bind_rows(effects)
all_samples <- bind_rows(samples)
all_diagnostics <- bind_rows(diagnostics)
all_baseline_checks <- bind_rows(baseline_checks)
write_table(all_effects,"effects")
write_table(all_samples,"samples")
write_table(all_diagnostics,"fit_diagnostics")
write_table(all_baseline_checks,"baseline_reoptimization_checks")
comparisons <- list()
pairs <- list(education=c("S0","S1"),sample=c("S1","S2"),
              income=c("S2","S3"),combined=c("S0","S3"),left_right=c("S3","S4"))
for (label in names(pairs)) {
  ss <- pairs[[label]]
  old <- all_effects %>% filter(spec==ss[1]) %>% select(study,measure,direction,profile_class,
                                    old_estimate=estimate,old_excludes_zero=excludes_zero)
  comparisons[[label]] <- all_effects %>% filter(spec==ss[2]) %>%
    left_join(old,by=c("study","measure","direction","profile_class")) %>%
    mutate(comparison=label,from=ss[1],to=ss[2],change=estimate-old_estimate,
           sign_change=sign(estimate)!=sign(old_estimate),
           interval_status_change=excludes_zero!=old_excludes_zero)
}
changes <- bind_rows(comparisons)
write_table(changes,"comparison_changes")
write_table(changes %>% group_by(comparison,direction) %>%
              summarise(n=n(),max_abs_change=max(abs(change)),mean_abs_change=mean(abs(change)),
                        sign_changes=sum(sign_change),interval_status_changes=sum(interval_status_change),
                        .groups="drop"),"comparison_summary")

# Separate wissenschaftliche Vergleichsgrafiken, ohne Eingriff in Manuskriptplots.
spec_colors <- c(S0="#555555",S1="#0072B2",S2="#E69F00",S3="#009E73",S4="#CC79A7")
for (study in names(COUNTRIES)) {
  for (direction in c("profile_to_ap","ap_to_profile")) {
    dd <- all_effects %>% filter(.data$study==.env$study,.data$direction==.env$direction) %>%
      mutate(spec=factor(spec,levels=names(SPEC_LABELS)),
             measure=factor(measure,levels=names(MEASURES)),
             profile_display=factor(paste0("P",profile_class),
                                    levels=paste0("P",sort(unique(profile_class)))))
    stopifnot(all(dd$study==study), all(dd$direction==direction),
              nrow(dd)==length(MEASURES)*length(SPEC_CONTROLS)*
                (length(class_labels[[study]])-as.integer(direction=="profile_to_ap")))
    pos <- position_dodge(width=.72)
    unit <- if(direction=="profile_to_ap") "AP-Punkte gegenüber dem Referenzprofil" else
      "Veränderung der Profilwahrscheinlichkeit (Prozentpunkte)"
    title <- paste0(COUNTRIES[[study]]," · ",if(direction=="profile_to_ap")
                      "Profilunterschiede in affektiver Polarisierung" else "Affektive Polarisierung und Profilwahrscheinlichkeiten")
    labels <- class_labels[[study]]
    profile_note <- paste(paste0("P",names(labels),": ",unname(labels)),collapse="; ")
    notes <- paste(strwrap(profile_note,width=125),collapse="\n")
    if(direction=="profile_to_ap") notes <- paste0(notes,"\nReferenz: P",reference_classes[[study]],". ")
    else notes <- paste0(notes,"\nVeränderung um eine Standardabweichung der bisherigen Modellstichprobe. ")
    notes <- paste0(notes,"Punkte: Schätzwerte; Linien: 95-Prozent-Simulationsintervalle (HC1).")
    p <- ggplot(dd,aes(x=estimate,y=profile_display,color=spec,group=spec))+
      geom_vline(xintercept=0,linetype=2,color="grey65",linewidth=.35)+
      geom_errorbar(aes(xmin=conf_low,xmax=conf_high),orientation="y",width=.13,
                    position=pos,linewidth=.5)+
      geom_point(position=pos,size=1.8)+facet_wrap(~measure,nrow=1,scales="free_x")+
      scale_color_manual(values=spec_colors,labels=SPEC_LABELS,drop=FALSE)+
      labs(title=title,subtitle="Separater Kontrollvariablenvergleich · demografisch gewichtet",
           x=unit,y=NULL,color=NULL,caption=notes)+
      theme_minimal(base_size=11)+
      theme(panel.grid.minor=element_blank(),panel.grid.major.y=element_blank(),
            legend.position="bottom",legend.text=element_text(size=9),
            plot.title=element_text(face="bold",size=14),
            plot.caption=element_text(hjust=0,size=8),plot.margin=margin(12,14,12,12))+
      guides(color=guide_legend(ncol=2,byrow=TRUE))
    ggsave(file.path(OUT,"figures",paste0(study,"_",direction,".png")),p,
           width=12,height=7.6,dpi=200,bg="white")
  }
}
jsonlite::write_json(list(completed=as.character(Sys.time()),models=nrow(all_diagnostics),
                          effects=nrow(all_effects),fit_convergence=unique(all_diagnostics$convergence),
                          max_new_gradient=max(all_diagnostics$max_gradient[all_diagnostics$spec!="S0"]),
                          maximum_baseline_objective_improvement=max(all_baseline_checks$improvement)),
                     file.path(OUT,"COMPLETE.json"),pretty=TRUE,auto_unbox=TRUE)
cat("ABGESCHLOSSEN: ",OUT,"\n",sep="")
# @ende

# rq3-13  Affektive Polarisierung – Hauptspezifikation und Einkommensvergleich ----
# @schritt rq3-13
###############################################################################
## EINSTIEGSPUNKT: AP-ANALYSEN MIT HC1-SANDWICH-KOVARIANZMATRIZEN
##
## Aktive Hauptspezifikation seit 11.11.2026: dreistufige Bildung mit
## Links-Rechts-Kontrolle. Haushaltseinkommen nur als Robustheitsprüfung.
## Aus der Projektwurzel oder aus analysis/ ausführen. Frühere Versionen
## bleiben erhalten; neue Modelle und Grafiken liegen unter v4_EDU3_HC1.
###############################################################################

# AP-Hauptmodell mit dreistufiger Bildung ----

# AP-Hauptspezifikation: dreistufige Bildung, mit Links-Rechts, ohne Einkommen.
# Frühere Analyseversionen und der Kontrollvergleich werden ausschließlich gelesen.
suppressPackageStartupMessages({library(dplyr);library(ggplot2)})
ROOT <- normalizePath(if (dir.exists("analysis")) "." else "..")
setwd(ROOT)
VERSION <- "07_01_affective_polarization_all_cases_v4_EDU3_HC1"
MODEL_DIR <- file.path(ROOT,"outputs/models",VERSION)
TABLE_DIR <- file.path(ROOT,"outputs/tables",VERSION,"combined")
DIAG_DIR <- file.path(ROOT,"outputs/diagnostics",VERSION)
for (p in c(MODEL_DIR,TABLE_DIR,DIAG_DIR)) dir.create(p,recursive=TRUE,showWarnings=FALSE)
RIDGE_SD <- 10; N_DRAWS <- 2000L
BASE_CONTROLS <- c("gender_female","age_clean","left_right_clean","education_recodedHigh","rural_largecity")
CONTROLS <- c(BASE_CONTROLS,"education_recodedLow")
MEASURES <- c(WV="ap_weighted_variation",WCD="ap_close_weighted_distance",
              UCD="ap_close_unweighted_distance",WVD="ap_vote_weighted_distance")
COUNTRIES <- c(AUT_2017="Österreich 2017",DEU_2021="Deutschland 2021",GRC_2019="Griechenland 2019")
WEIGHTS <- c(UNWEIGHTED="unweighted",DEMOGRAPHIC="demographic_weighted",POLITICAL="political_weighted")
WEIGHT_VARS <- c(UNWEIGHTED=NA_character_,DEMOGRAPHIC="weight_polity_DEMOGRAPHIC",POLITICAL="weight_polity_POLITICAL")
WEIGHT_LABELS <- c(UNWEIGHTED="ungewichtet",DEMOGRAPHIC="demografisch gewichtet",POLITICAL="politisch gewichtet")
COMPARISON <- file.path(ROOT,"outputs/sensitivity/ap_controls_2026-11-11")
helpers <- c("log_sum_exp_rows","safe_inverse","make_psd","hc1_sandwich","weighted_sd",
             "make_log_densities","softmax_reference","unpack_beta","make_distal_objective",
             "make_structural_objective","predict_probabilities","class_labels","reference_classes")
for(e in parse("analysis/07_01_ap_hc1_from_saved_models_template.R")) {
  if(is.call(e) && identical(e[[1]],as.name("<-")) && is.symbol(e[[2]]) &&
     as.character(e[[2]]) %in% helpers) eval(e)
}
source("ablauf/baustein.R", local = TRUE)
for(e in abschnitt_ausdruecke("rq3-12")) {
  if(is.call(e) && identical(e[[1]],as.name("<-")) && is.symbol(e[[2]]) &&
     as.character(e[[2]]) %in% c("fit_multistart","center_controls","log_sum_exp_rows","softmax_reference")) eval(e)
}
class_labels <- lapply(class_labels,function(x) gsub("neigende","geneigte",x,fixed=TRUE))
dat <- readRDS("outputs/models/tidylpa_scaled_midpoint/df_lpa_analysis_scaled_midpoint.rds")
dat$respondent_id <- as.character(dat$respondent_id)
write_table <- function(x,p) write.csv(x,p,row.names=FALSE,na="",fileEncoding="UTF-8")

derive <- function(model,df,variable,K,ref,labels,seed) {
  pa <- model$profile_to_ap$par;pb <- model$ap_to_profile$par;w <- model$weights
  x <- center_controls(df,model$controls,w)$x
  xb <- cbind("(Intercept)"=1,ap_z=(df[[variable]]-model$ap_mean)/model$ap_sd,x)
  set.seed(seed);da <- MASS::mvrnorm(N_DRAWS,pa,make_psd(model$profile_to_ap$vcov_hc1))
  quants <- function(v) setNames(as.list(unname(quantile(v,c(.025,.975,.25,.75)))),c("conf_low","conf_high","conf_low50","conf_high50"))
  a <- bind_rows(lapply(setdiff(seq_len(K),ref),function(k) {
    data.frame(profile_class=k,profile_label=labels[[as.character(k)]],reference_class=ref,
      reference_label=labels[[as.character(ref)]],difference=pa[k]-pa[ref],
      quants(da[,k]-da[,ref]))
  }))
  means <- bind_rows(lapply(seq_len(K),function(k) data.frame(profile_class=k,
    profile_label=labels[[as.character(k)]],adjusted_mean=pa[k],quants(da[,k]))))
  set.seed(seed+1L);db <- MASS::mvrnorm(N_DRAWS,pb,make_psd(model$ap_to_profile$vcov_hc1))
  low <- high <- xb;low[,"ap_z"]<-xb[,"ap_z"]-.5;high[,"ap_z"]<-xb[,"ap_z"]+.5
  effect <- function(p) colSums(w*(predict_probabilities(p,high,K,ref)-predict_probabilities(p,low,K,ref)))/sum(w)
  point <- effect(pb);sims<-t(vapply(seq_len(N_DRAWS),function(i) effect(db[i,]),numeric(K)))
  stopifnot(abs(sum(point))<1e-12,max(abs(rowSums(sims)))<1e-12)
  b <- bind_rows(lapply(seq_len(K),function(k) data.frame(profile_class=k,
    profile_label=labels[[as.character(k)]],probability_change_1sd=point[k],quants(sims[,k]))))
  list(contrasts=a,means=means,changes=b)
}

all_a <- all_b <- all_means <- all_diag <- list()
for(study in names(COUNTRIES)) {
  bundle_path <- file.path("outputs/diagnostics/twostep_readiness_scaled_midpoint/measurement_bundles",paste0("twostep_measurement_bundle_",study,".rds"))
  bundle<-readRDS(bundle_path);K<-bundle$classes;ref<-reference_classes[[study]];ind<-bundle$indicator_vars_analysis
  country<-dat[as.character(dat$election_study_id)==study,];country<-country[match(as.character(bundle$respondent_ids_step1),country$respondent_id),]
  stopifnot(!anyNA(country$respondent_id));mixing<-bundle$mixing_proportions_step1/sum(bundle$mixing_proportions_step1)
  for(wstub in "DEMOGRAPHIC") {
    for(measure in c("WCD", "UCD", "WVD")) {
      variable<-MEASURES[[measure]];key<-paste(study,wstub,measure,sep="_")
      target<-file.path(MODEL_DIR,study,wstub,measure);dir.create(target,recursive=TRUE,showWarnings=FALSE)
      cache<-file.path(target,"analysis_bundle.rds")
      if(file.exists(cache)) {
        res<-readRDS(cache);cat("Vorhandene v4 gelesen: ",key,"\n",sep="")
      } else {
        src<-file.path("outputs/models/07_01_affective_polarization_all_cases_v3_HC1",study,wstub,measure)
        old_a<-readRDS(file.path(src,"model_profile_to_ap.rds"));old_b<-readRDS(file.path(src,"model_ap_to_profile.rds"))
        raw_w<-if(wstub=="UNWEIGHTED") rep(1,nrow(country)) else country[[WEIGHT_VARS[[wstub]]]]
        ok<-complete.cases(country[,c(ind,variable,CONTROLS)]) & is.finite(country[[variable]]) & is.finite(raw_w) & raw_w>0
        df<-country[ok,];w<-raw_w[ok]/mean(raw_w[ok]);stopifnot(nrow(df)==old_a$diagnostics$n)
        ap_mean<-weighted.mean(df[[variable]],w);ap_sd<-weighted_sd(df[[variable]],w)
        seed<-20260730L+match(study,names(COUNTRIES))*10000L+match(wstub,names(WEIGHTS))*100L+match(measure,names(MEASURES))
        cc<-center_controls(df,CONTROLS,w);x<-cc$x;xb<-cbind("(Intercept)"=1,ap_z=(df[[variable]]-ap_mean)/ap_sd,x)
        density<-make_log_densities(as.matrix(df[,ind]),bundle$means,bundle$covariance)
        oa<-make_distal_objective(df[[variable]],x,density,mixing,w,K,RIDGE_SD)
        ob<-make_structural_objective(xb,density,w,K,ref,rep(colnames(xb)!="(Intercept)",K-1L),RIDGE_SD)
        if(wstub=="DEMOGRAPHIC" && measure!="WV") {
          cmp<-readRDS(file.path(COMPARISON,"models",paste0(study,"_",measure,"_comparison.rds")))
          model<-cmp$models$S1
          stopifnot(identical(as.character(model$ids),df$respondent_id),max(abs(model$weights-w))<1e-12,
                    abs(model$ap_sd-ap_sd)<1e-12,identical(model$controls,CONTROLS))
          provenance<-"Geprüftes S1 des separaten Kontrollvergleichs übernommen"
        } else {
          start_a<-c(old_a$par[seq_len(K+length(BASE_CONTROLS))],0,tail(old_a$par,1))
          old_beta<-matrix(old_b$par,nrow=length(BASE_CONTROLS)+2L)
          start_b<-as.vector(rbind(old_beta,0))
          post<-exp(sweep(density,2,log(mixing),"+")-log_sum_exp_rows(sweep(density,2,log(mixing),"+")))
          neutral_a<-c(colSums(post*w*df[[variable]])/colSums(post*w),rep(0,length(CONTROLS)),log(ap_sd))
          neutral_b<-matrix(0,ncol(xb),K-1L);neutral_b[1,]<-log(mixing[setdiff(seq_len(K),ref)]/mixing[ref])
          set.seed(seed);fa<-fit_multistart(oa,list(start_a,neutral_a,start_a+rnorm(length(start_a),0,.03)))
          fb<-fit_multistart(ob,list(start_b,as.vector(neutral_b),start_b+rnorm(length(start_b),0,.03)))
          sa<-t(vapply(seq_len(nrow(df)),function(i) -make_distal_objective(df[[variable]][i],x[i,,drop=FALSE],density[i,,drop=FALSE],mixing,1,K,Inf)(fa$par,TRUE)*w[i],numeric(length(fa$par))))
          sb<-t(vapply(seq_len(nrow(df)),function(i) -make_structural_objective(xb[i,,drop=FALSE],density[i,,drop=FALSE],1,K,ref,rep(FALSE,length(fb$par)),Inf)(fb$par,TRUE)*w[i],numeric(length(fb$par))))
          ca<-hc1_sandwich(solve(fa$hessian),sa)$vcov;cb<-hc1_sandwich(solve(fb$hessian),sb)$vcov
          stopifnot(min(eigen(ca,symmetric=TRUE,only.values=TRUE)$values)>-1e-8,min(eigen(cb,symmetric=TRUE,only.values=TRUE)$values)>-1e-8)
          model<-list(ids=df$respondent_id,controls=CONTROLS,control_centers=cc$center,ap_mean=ap_mean,ap_sd=ap_sd,weights=w,
            profile_to_ap=list(par=fa$par,fit=fa,vcov_hc1=ca,score_matrix=sa),
            ap_to_profile=list(par=fb$par,fit=fb,vcov_hc1=cb,score_matrix=sb),measurement_bundle=bundle_path)
          provenance<-"Dreistufige Bildung neu geschätzt; v3 als Startwert"
        }
        ef<-derive(model,df,variable,K,ref,class_labels[[study]],seed)
        if(wstub=="DEMOGRAPHIC" && measure!="WV") {
          expected<-cmp$effects[cmp$effects$spec=="S1",]
          stopifnot(max(abs(ef$contrasts$difference-expected$estimate[expected$direction=="profile_to_ap"]))<1e-10,
            max(abs(ef$changes$probability_change_1sd*100-expected$estimate[expected$direction=="ap_to_profile"]))<1e-10,
            max(abs(ef$changes$conf_low*100-expected$conf_low[expected$direction=="ap_to_profile"]))<1e-9)
        }
        meta<-function(d) d %>% mutate(study=.env$study,weight_mode=WEIGHTS[[.env$wstub]],ap_measure=.env$variable,
          acronym=.env$measure,ap_label=paste0("Affektive Polarisierung (",.env$measure,")"),country_label=COUNTRIES[[.env$study]],weight_label=WEIGHT_LABELS[[.env$wstub]])
        dg<-bind_rows(lapply(c("profile_to_ap","ap_to_profile"),function(direction) {
          m<-model[[direction]];o<-if(direction=="profile_to_ap") oa else ob
          data.frame(direction=direction,inference="HC1_sandwich",source_analysis_version=VERSION,n=nrow(df),
            n_parameters=length(m$par),hc1_factor=nrow(df)/(nrow(df)-length(m$par)),convergence=m$fit$convergence,
            objective=o(m$par),max_abs_gradient=max(abs(o(m$par,TRUE))),min_hessian_eigen=m$fit$min_hessian_eigen,
            controls=paste(CONTROLS,collapse=" | "),reference_class=ref,reference_label=class_labels[[study]][[as.character(ref)]],
            ap_mean=ap_mean,ap_sd=ap_sd,provenance=provenance)
        })) %>% meta()
        stopifnot(all(dg$convergence==0),all(dg$max_abs_gradient<.005),all(dg$min_hessian_eigen>0))
        res<-list(model=model,contrasts=meta(ef$contrasts),means=meta(ef$means),changes=meta(ef$changes),diagnostics=dg)
        ma<-model$profile_to_ap;ma$vcov<-ma$vcov_hc1;ma$contrasts<-res$contrasts;ma$profile_means<-res$means;ma$diagnostics<-dg[dg$direction=="profile_to_ap",]
        mb<-model$ap_to_profile;mb$vcov<-mb$vcov_hc1;mb$average_probability_changes<-res$changes;mb$diagnostics<-dg[dg$direction=="ap_to_profile",]
        saveRDS(ma,file.path(target,"model_profile_to_ap.rds"));saveRDS(mb,file.path(target,"model_ap_to_profile.rds"));saveRDS(res,cache)
        cat(key,": N=",nrow(df),"; ",provenance,"\n",sep="");flush.console()
      }
      all_a[[key]]<-res$contrasts;all_b[[key]]<-res$changes;all_means[[key]]<-res$means;all_diag[[key]]<-res$diagnostics
    }
  }
}
write_table(bind_rows(all_a),file.path(TABLE_DIR,"01_all_profile_to_ap_contrasts.csv"))
write_table(bind_rows(all_means),file.path(TABLE_DIR,"02_all_profile_adjusted_means.csv"))
write_table(bind_rows(all_b),file.path(TABLE_DIR,"03_all_probability_changes_1sd.csv"))
write_table(bind_rows(all_diag),file.path(DIAG_DIR,"02_all_model_diagnostics.csv"))
writeLines(abschnitt_text("rq3-13"), file.path(DIAG_DIR, "analysis_script.R"), useBytes = TRUE)
jsonlite::write_json(list(version=VERSION,completed=as.character(Sys.time()),models=nrow(bind_rows(all_diag)),
  controls=CONTROLS,income="Only in separate demographic robustness comparison S2/S3",
  measurement="Fixed original LPA; distal mixing proportions unchanged",simulations=N_DRAWS,
  main_demographic="S1 point estimates and intervals exactly reproduce the checked control comparison"),
  file.path(DIAG_DIR,"COMPLETE.json"),pretty=TRUE,auto_unbox=TRUE)
cat("ABGESCHLOSSEN: ",VERSION,"\n",sep="")

# AP-Abbildungen für Kapitel 9 ----

# Baut fuer Kapitel 09 je Land einen A4-Querformat-Doppelplot aus den bereits
# berechneten HC1-Ergebnistabellen. Die statistischen Modelle werden nicht neu
# geschaetzt und die bisherigen Einzelplots bleiben unveraendert.

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(ggplot2)
  library(scales)
  library(patchwork)
  library(here)
})

source(here("analysis", "_figure_style.R"))

ANALYSIS_VERSION <- "07_01_affective_polarization_all_cases_v4_EDU3_HC1"

DIR_TABLES <- here(
  "outputs", "tables", ANALYSIS_VERSION, "combined"
)
DIR_DIAGNOSTICS <- here(
  "outputs", "diagnostics", ANALYSIS_VERSION
)
DIR_TARGET <- here(
  "figures", "manuscript", "plots", ANALYSIS_VERSION, "combined"
)

PATH_CONTRASTS <- file.path(
  DIR_TABLES,
  "01_all_profile_to_ap_contrasts.csv"
)
PATH_CHANGES <- file.path(
  DIR_TABLES,
  "03_all_probability_changes_1sd.csv"
)
PATH_DIAGNOSTICS <- file.path(
  DIR_DIAGNOSTICS,
  "02_all_model_diagnostics.csv"
)

required_files <- c(
  PATH_CONTRASTS,
  PATH_CHANGES,
  PATH_DIAGNOSTICS
)
missing_files <- required_files[!file.exists(required_files)]
if (length(missing_files)) {
  stop(
    "Fehlende HC1-Ergebnistabellen:\n",
    paste(missing_files, collapse = "\n"),
    call. = FALSE
  )
}

contrasts_all <- readr::read_csv(
  PATH_CONTRASTS,
  show_col_types = FALSE
)
changes_all <- readr::read_csv(
  PATH_CHANGES,
  show_col_types = FALSE
)
diagnostics_all <- readr::read_csv(
  PATH_DIAGNOSTICS,
  show_col_types = FALSE
)

STUDIES <- c("DEU_2021", "AUT_2017", "GRC_2019")
WEIGHT_MODE <- "demographic_weighted"
WEIGHT_STUB <- "DEMOGRAPHIC"

COUNTRY_LABELS <- c(
  DEU_2021 = "Deutschland 2021",
  AUT_2017 = "Österreich 2017",
  GRC_2019 = "Griechenland 2019"
)

PROFILE_LABELS <- list(
  DEU_2021 = c(
    "anti-populistische Pragmatiker",
    "exklusionistisch geneigte Populisten",
    "pragmatisch geneigte Grauzone"
  ),
  AUT_2017 = c(
    "exklusionistisch und anti-elitär geneigte Grauzone",
    "anti-anti-elitäre Minimalpragmatiker",
    "anti-exklusionistische Minimalpragmatiker",
    "anti-elitäre und exklusionistische Minimalpragmatiker"
  ),
  GRC_2019 = c(
    "Pragmatisten",
    "populistisch geneigte Grauzone",
    "exklusionistisch geneigte und anti-pragmatische Populisten"
  )
)

MEASURE_ORDER <- c("WCD", "UCD", "WVD")
MEASURE_LABELS <- c(
  WCD = "Affektive Polarisierung (WCD)",
  UCD = "Affektive Polarisierung (UCD)",
  WVD = "Affektive Polarisierung (WVD)"
)
MEASURE_SHAPES <- c(
  "Affektive Polarisierung (WCD)" = 17,
  "Affektive Polarisierung (UCD)" = 15,
  "Affektive Polarisierung (WVD)" = 18
)

format_n <- function(x) {
  scales::number(
    x,
    accuracy = 1,
    big.mark = ".",
    decimal.mark = ","
  )
}

make_n_line <- function(study_i) {
  n_table <- diagnostics_all %>%
    dplyr::filter(
      direction == "ap_to_profile",
      study == study_i,
      weight_mode == WEIGHT_MODE,
      acronym %in% MEASURE_ORDER
    ) %>%
    dplyr::distinct(acronym, n) %>%
    dplyr::mutate(
      acronym = factor(acronym, levels = MEASURE_ORDER)
    ) %>%
    dplyr::arrange(acronym)

  paste0(
    as.character(n_table$acronym),
    ": N = ",
    vapply(n_table$n, format_n, character(1)),
    collapse = "; "
  )
}

make_page_caption <- function(study_i) {
  diss_wrap_caption(c(
    paste0(
      "In Panel (a) ist affektive Polarisierung ein metrisches distales Outcome. ",
      "Die Punkte zeigen die Differenz der adjustierten Mittelwerte zur jeweiligen Grauzone."
    ),
    paste0(
      "Panel (b) zeigt im multinomialen Logit-Modell die mittlere Änderung der Profilwahrscheinlichkeit ",
      "bei einem um eine Standardabweichung höheren Polarisierungswert."
    ),
    paste0(
      "WCD und UCD messen die gewichtete bzw. ungewichtete Distanz zur nächststehenden Partei. ",
      "WVD misst die gewichtete Distanz zur gewählten Partei."
    ),
    paste0("Analyseumfang: ", make_n_line(study_i), "."),
    paste0(
      "Die Intervalle beruhen auf HC1-Sandwich-Kovarianzmatrizen. ",
      "Dicke Linien umfassen die mittleren 50 %, dünne Linien 95 % der simulierten Schätzwerte."
    ),
    paste0(
      "Kontrollvariablen: Geschlecht, Alter, Links-Rechts-Selbsteinstufung, ",
      "niedrige und hohe Bildung (Referenz: mittlere Bildung) und Großstadtwohnsitz."
    )
  ), width = 175)
}

prepare_plot_data <- function(data, study_i) {
  data %>%
    dplyr::filter(
      study == study_i,
      weight_mode == WEIGHT_MODE,
      acronym %in% MEASURE_ORDER
    ) %>%
    dplyr::mutate(
      ap_label = factor(
        unname(MEASURE_LABELS[acronym]),
        levels = unname(MEASURE_LABELS[MEASURE_ORDER])
      ),
      profile_display = factor(
        stringr::str_wrap(profile_label, width = 25),
        levels = stringr::str_wrap(
          PROFILE_LABELS[[study_i]],
          width = 25
        )
      )
    )
}

for (study_i in STUDIES) {
  contrasts_i <- prepare_plot_data(contrasts_all, study_i)
  changes_i <- prepare_plot_data(changes_all, study_i)

  if (!nrow(contrasts_i) || !nrow(changes_i)) {
    warning("Unvollständige AP-Tabellen für ", study_i)
    next
  }

  plot_a_i <- ggplot(
    contrasts_i,
    aes(
      x = difference,
      y = profile_display,
      shape = ap_label,
      group = ap_label
    )
  ) +
    geom_vline(
      xintercept = 0,
      linewidth = 0.5,
      linetype = "dashed",
      color = "grey50"
    ) +
    geom_errorbar(
      aes(xmin = conf_low, xmax = conf_high),
      orientation = "y",
      width = 0,
      position = position_dodge(width = 0.52),
      linewidth = 0.5
    ) +
    geom_errorbar(
      aes(xmin = conf_low50, xmax = conf_high50),
      orientation = "y", width = 0,
      position = position_dodge(width = 0.52), linewidth = 1.1
    ) +
    geom_point(
      position = position_dodge(width = 0.52),
      size = 3
    ) +
    scale_shape_manual(
      values = MEASURE_SHAPES,
      drop = FALSE,
      name = "Operationalisierung"
    ) +
    labs(
      title = "(a) Niveauunterschiede gegenüber der Grauzone",
      x = "Adjustierte Differenz in affektiver Polarisierung",
      y = NULL
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid.minor = element_blank(),
      legend.position = "bottom",
      plot.margin = margin(8, 12, 6, 8)
    )

  plot_b_i <- ggplot(
    changes_i,
    aes(
      x = probability_change_1sd,
      y = profile_display,
      shape = ap_label,
      group = ap_label
    )
  ) +
    geom_vline(
      xintercept = 0,
      linewidth = 0.5,
      linetype = "dashed",
      color = "grey50"
    ) +
    geom_errorbar(
      aes(xmin = conf_low, xmax = conf_high),
      orientation = "y",
      width = 0,
      position = position_dodge(width = 0.52),
      linewidth = 0.5
    ) +
    geom_errorbar(
      aes(xmin = conf_low50, xmax = conf_high50),
      orientation = "y", width = 0,
      position = position_dodge(width = 0.52), linewidth = 1.1
    ) +
    geom_point(
      position = position_dodge(width = 0.52),
      size = 3
    ) +
    scale_shape_manual(
      values = MEASURE_SHAPES,
      drop = FALSE,
      name = "Operationalisierung"
    ) +
    scale_x_continuous(
      labels = scales::label_percent(
        accuracy = 1,
        decimal.mark = ","
      )
    ) +
    labs(
      title = "(b) Veränderung der Profilwahrscheinlichkeit (+1 SD)",
      x = "Durchschnittliche Veränderung der Profilwahrscheinlichkeit",
      y = NULL
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid.minor = element_blank(),
      legend.position = "bottom",
      plot.margin = margin(8, 12, 6, 8)
    )

  target_i <- file.path(
    DIR_TARGET, study_i, WEIGHT_STUB, "00_ap_double_landscape.png"
  )
  caption_size_i <- diss_resolve_figure_style(target_i)$font_pt[["caption"]]
  page_size_theme_i <- theme_dissertation_sizes(
    title = 8,
    subtitle = 6.5,
    axis_title = 7,
    axis_text = 6.8,
    legend_title = 6.5,
    legend_text = 6.25,
    facet = 6.5,
    panel_tag = 6.5,
    caption = caption_size_i
  )

  legend_plot_i <-
    plot_a_i +
      page_size_theme_i +
      theme(
        legend.position = "bottom",
        legend.direction = "horizontal",
        legend.box.margin = margin(0, 0, 0, 0)
      ) +
      guides(
        shape = guide_legend(
          nrow = 1,
          byrow = TRUE
        )
      )

  # Beim Vermessen der Legende kein Rplots.pdf im Arbeitsverzeichnis erzeugen.
  legend_table_i <- cowplot::as_grob(legend_plot_i)
  legend_index_i <- which(
    legend_table_i$layout$name == "guide-box-bottom"
  )
  if (!length(legend_index_i)) {
    stop("Die gemeinsame AP-Legende konnte nicht extrahiert werden.")
  }
  legend_i <- legend_table_i$grobs[[legend_index_i[[1]]]]

  plot_a_page_i <- plot_a_i +
    page_size_theme_i +
    theme(
      plot.title = element_text(face = "bold"),
      legend.position = "none",
      plot.margin = margin(2, 5, 2, 2)
    )
  plot_b_page_i <- plot_b_i +
    page_size_theme_i +
    theme(
      plot.title = element_text(face = "bold"),
      legend.position = "none",
      plot.margin = margin(2, 2, 2, 5)
    )

  header_i <- cowplot::ggdraw() +
    cowplot::draw_label(
      paste0(
        COUNTRY_LABELS[[study_i]],
        " - Affektive Polarisierung und Profilzugehörigkeit"
      ),
      x = 0,
      y = 0.72,
      hjust = 0,
      vjust = 0.5,
      fontface = "bold",
      size = 8.5
    ) +
    cowplot::draw_label(
      "Fixed-Parameter-Two-Step-Verfahren, demografisch gewichtet",
      x = 0,
      y = 0.18,
      hjust = 0,
      vjust = 0.5,
      size = 6.5
    )

  body_i <- cowplot::plot_grid(
    plot_a_page_i,
    plot_b_page_i,
    ncol = 2,
    rel_widths = c(1, 1),
    align = "h",
    axis = "tb"
  )

  caption_i <- cowplot::ggdraw() +
    cowplot::draw_label(
      make_page_caption(study_i),
      x = 0,
      y = 1,
      hjust = 0,
      vjust = 1,
      size = caption_size_i,
      lineheight = 1.12
    )

  page_plot_i <- cowplot::plot_grid(
    header_i,
    body_i,
    legend_i,
    caption_i,
    ncol = 1,
    rel_heights = c(0.10, 0.60, 0.10, 0.20),
    align = "v",
    axis = "lr"
  )

  save_manuscript_layout_copy(
    plot = page_plot_i,
    filename = target_i,
    original_width = 241,
    original_height = 145,
    original_units = "mm",
    target_width_mm = 241,
    target_dpi = 600,
    harmonize_text_geoms = FALSE,
    bg = "white"
  )

  message("Kapitel-09-Querformatplot: ", target_i)
}

# Einkommensvergleich für den Anhang ----

# Geprüfte S1/S2/S3-Ergebnisse für das neue Anhangkapitel aufbereiten.
# Keine Neuschätzung; ausschließlich eigene Tabellen-/Grafikpfade schreiben.
suppressPackageStartupMessages({library(dplyr);library(ggplot2);library(cowplot)})
ROOT <- normalizePath(if(dir.exists("analysis")) "." else "..")
setwd(ROOT)
SOURCE <- file.path(ROOT,"outputs/sensitivity/ap_controls_2026-11-11")
OUT <- file.path(ROOT,"outputs/sensitivity/ap_income_2026-11-11")
FIG <- file.path(ROOT,"figures/manuscript/plots/07_01_affective_polarization_all_cases_v4_EDU3_HC1/income_robustness")
dir.create(OUT,recursive=TRUE,showWarnings=FALSE);dir.create(FIG,recursive=TRUE,showWarnings=FALSE)
x <- read.csv(file.path(SOURCE,"tables/effects.csv")) %>% filter(spec %in% c("S1","S2","S3"))
samples <- read.csv(file.path(SOURCE,"tables/samples.csv")) %>% filter(spec %in% c("S1","S2","S3"))
write.csv(x,file.path(OUT,"effects.csv"),row.names=FALSE,fileEncoding="UTF-8")
write.csv(samples,file.path(OUT,"samples.csv"),row.names=FALSE,fileEncoding="UTF-8")
COUNTRIES <- c(DEU_2021="Deutschland 2021",AUT_2017="Österreich 2017",GRC_2019="Griechenland 2019")
REF <- c(DEU_2021=3,AUT_2017=1,GRC_2019=2)
COLORS <- c(S1="#333333",S2="#0072B2",S3="#D55E00")
LABELS <- c(S1="Hauptmodell",S2="Einkommensfälle, ohne Einkommenskontrolle",S3="Einkommensfälle, mit Einkommenskontrolle")
main_a<-read.csv('outputs/tables/07_01_affective_polarization_all_cases_v4_EDU3_HC1/combined/01_all_profile_to_ap_contrasts.csv')
main_b<-read.csv('outputs/tables/07_01_affective_polarization_all_cases_v4_EDU3_HC1/combined/03_all_probability_changes_1sd.csv')
stopifnot(nrow(x)==153,nrow(samples)==27)
for(study_i in names(COUNTRIES)) {
  d <- x %>% filter(study==.env$study_i) %>% mutate(spec=factor(spec,levels=names(LABELS)),
    measure=factor(measure,levels=c("WCD","UCD","WVD")),
    profile=factor(paste0("P",profile_class),levels=paste0("P",sort(unique(profile_class)))))
  # Hauptmodell in Anhang und Kapitel 9 muss exakt dasselbe Ergebnis sein.
  for(dir_i in c("profile_to_ap","ap_to_profile")) {
    m<-if(dir_i=="profile_to_ap") main_a else main_b
    m<-m[m$study==study_i & m$weight_mode=="demographic_weighted" & m$acronym!="WV",]
    z<-d[d$direction==dir_i & d$spec=="S1",]
    idx<-match(paste(z$measure,z$profile_class),paste(m$acronym,m$profile_class))
    pred<-if(dir_i=="profile_to_ap") m$difference[idx] else m$probability_change_1sd[idx]*100
    stopifnot(!anyNA(idx),max(abs(z$estimate-pred))<1e-10)
  }
  one_plot <- function(direction_i,title_i,xlab_i) {
    dd<-d %>% filter(direction==.env$direction_i)
    pos<-position_dodge(width=.60)
    ggplot(dd,aes(x=estimate,y=profile,color=spec,shape=spec,group=spec))+
      geom_vline(xintercept=0,color="grey55",linetype=2,linewidth=.25)+
      geom_errorbar(aes(xmin=conf_low,xmax=conf_high),orientation="y",width=.08,linewidth=.35,position=pos)+
      geom_point(size=1.35,position=pos)+
      facet_wrap(~measure,nrow=1,scales="free_x")+
      scale_color_manual(values=COLORS,labels=LABELS,drop=FALSE)+
      scale_shape_manual(values=c(S1=16,S2=17,S3=15),labels=LABELS,drop=FALSE)+
      scale_x_continuous(labels=scales::label_number(decimal.mark=",",big.mark="."))+
      labs(title=title_i,x=xlab_i,y=NULL,color=NULL,shape=NULL)+
      theme_minimal(base_size=6.5)+theme(panel.grid.minor=element_blank(),panel.grid.major.y=element_blank(),
        plot.title=element_text(face="bold",size=7),strip.text=element_text(size=6.5),axis.text=element_text(size=6),
        axis.title=element_text(size=6.5),legend.text=element_text(size=6),legend.key.height=grid::unit(3,"mm"),
        legend.position="bottom",plot.margin=margin(3,4,3,4))+
      guides(color=guide_legend(ncol=1),shape=guide_legend(ncol=1))
  }
  p1<-one_plot("profile_to_ap","(a) Niveauunterschiede gegenüber der Grauzone","Differenz in AP-Punkten")
  p2<-one_plot("ap_to_profile","(b) AP und Profilwahrscheinlichkeit (+1 SD)","Veränderung der Profilwahrscheinlichkeit (Prozentpunkte)")
  labels<-d %>% distinct(profile_class,profile_label) %>% arrange(profile_class)
  notes<-paste(paste0("P",labels$profile_class,": ",labels$profile_label),collapse="; ")
  notes<-paste0(notes,". Referenz in Panel (a): P",REF[[study_i]],".\n",
    "Punkte: Schätzwerte; Linien: 95-Prozent-Simulationsintervalle (HC1). AP-Skalierung in allen Varianten wie im Hauptmodell.")
  notes<-paste(vapply(strsplit(notes,"\n",fixed=TRUE)[[1]],function(t) paste(strwrap(t,width=111),collapse="\n"),character(1)),collapse="\n")
  header<-ggdraw()+draw_label(paste0(COUNTRIES[[study_i]]," – Robustheitsprüfung mit Haushaltseinkommen"),
    x=.01,y=.75,hjust=0,size=8,fontface="bold")+
    draw_label("Demografisch gewichtet; dreistufige Bildung und Links-Rechts-Kontrolle in allen Varianten",
      x=.01,y=.25,hjust=0,size=6)
  legend_table<-ggplotGrob(p1)
  legend_index<-which(legend_table$layout$name=="guide-box-bottom")
  stopifnot(length(legend_index)==1L)
  legend<-legend_table$grobs[[legend_index]]
  stopifnot(inherits(legend,"gtable"),length(legend$grobs)>0)
  caption<-ggdraw()+draw_label(notes,x=.01,y=.95,hjust=0,vjust=1,size=6,lineheight=1.08)
  p<-plot_grid(header,p1+theme(legend.position="none"),p2+theme(legend.position="none"),legend,caption,
    ncol=1,rel_heights=c(.055,.36,.36,.09,.135))
  ggsave(file.path(FIG,paste0(study_i,"_income_robustness.png")),p,width=155,height=205,units="mm",dpi=600,bg="white")
  cat("Anhanggrafik: ",study_i,"\n",sep="")
}
writeLines(abschnitt_text("rq3-13"), file.path(OUT, "analysis_script.R"), useBytes = TRUE)
jsonlite::write_json(list(source=SOURCE,specs=c("S1","S2","S3"),
  description="Main model; income-complete sample without income control; same sample with household income",
  main_agreement="All S1 point estimates equal v4 demographic main results",figures=FIG),
  file.path(OUT,"provenance.json"),pretty=TRUE,auto_unbox=TRUE)
# @ende

# rq3-14  Modale Robustheitsprüfung – Soziodemografie und Einstellungen ----
# @schritt rq3-14
# Aufruf im Projektverzeichnis:
# python3 replikation.py schritt rq3-14
suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(purrr)
})
project <- here::here()
out_dir <- file.path(project, "RQ_Arbeitsdateien", "RQ3", "Robustheit_modale_Zuordnung", "soz_einstellungen")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
source("ablauf/baustein.R", local = TRUE)

# Nur die benannten Definitionen importieren. Die Hauptskripte enthalten
# außerdem Aufrufe zum Neuberechnen und Überschreiben der Hauptanalyse.
load_definitions <- function(definitions, requested) {
  for (expr in definitions) {
    if (is.call(expr) && identical(expr[[1L]], as.name("<-")) &&
        is.symbol(expr[[2L]]) && as.character(expr[[2L]]) %in% requested) {
      eval(expr, envir = parent.frame())
    }
  }
  stopifnot(all(vapply(requested, exists, logical(1), envir = parent.frame(), inherits = FALSE)))
}
load_definitions(abschnitt_ausdruecke("rq3-07"), c(
  "VERSION", "REFERENCE_CLASS", "MODULE_ORDER", "SEED", "N_SIM_DRAWS",
  "generation_vars", "binary_m1_vars", "effect_increments", "design_column_for",
  "make_design_matrix", "make_counterfactual_pair", "make_psd", "unpack_beta",
  "make_objective", "softmax_reference", "log_sum_exp_rows",
  "weight_map", "module_labels", "class_labels"
))
load_definitions(abschnitt_ausdruecke("rq3-08"), "term_labels")
main_dir <- file.path(project, "outputs", "models", "twostep_covariates", VERSION)
all_main <- readr::read_csv(file.path(main_dir, "global_outputs", "12_all_average_profile_probability_changes.csv"),
                             show_col_types = FALSE)
all_data <- readRDS(file.path(project, "outputs", "models", "tidylpa_scaled_midpoint",
                             "df_lpa_analysis_scaled_midpoint.rds"))
weight_mode <- "demographic_weighted"
model_ids <- MODULE_ORDER[grepl("^M[1-5]_", MODULE_ORDER)]

probabilities <- function(design, beta) {
  eta <- design %*% beta
  numerator <- exp(eta - matrixStats::rowMaxs(eta))
  numerator / rowSums(numerator)
}

# Multinomiales Modell der beobachteten modalen Kategorie. Die Strafe liegt
# ausschließlich auf den Steigungsparametern. HC1 verwendet gewichtete
# individuelle Scores und die inverse Hesse-Matrix der penalisierten Schätzung.
fit_modal <- function(x, modal_class, w, ref, k, penalty_mask, ridge_sd) {
  alternatives <- setdiff(seq_len(k), ref)
  p <- ncol(x)
  indicator <- diag(k)[modal_class, alternatives, drop = FALSE]
  model_rows <- seq_len(nrow(x))
  par <- numeric(p * length(alternatives))
  precision <- as.numeric(penalty_mask) / ridge_sd^2
  evaluate <- function(par) {
    beta <- unpack_beta(par, p, k, ref)
    prob <- probabilities(x, beta)
    negloglik <- -sum(w * log(prob[cbind(model_rows, modal_class)])) + sum(precision * par^2) / 2
    list(prob = prob, loss = negloglik)
  }
  for (iteration in seq_len(45L)) {
    evaluated <- evaluate(par)
    prob <- evaluated$prob[, alternatives, drop = FALSE]
    score <- do.call(cbind, lapply(seq_along(alternatives), function(j) {
      x * (w * (indicator[, j] - prob[, j]))
    }))
    grad <- precision * par - colSums(score)
    hessian <- diag(precision)
    for (j in seq_along(alternatives)) {
      rows_j <- (j - 1L) * p + seq_len(p)
      for (h in seq_along(alternatives)) {
        cols_h <- (h - 1L) * p + seq_len(p)
        block_weight <- w * prob[, j] * (as.integer(j == h) - prob[, h])
        hessian[rows_j, cols_h] <- hessian[rows_j, cols_h] + crossprod(x, x * block_weight)
      }
    }
    if (max(abs(grad)) < 1e-7) break
    step <- solve(hessian, grad)
    scale <- 1
    while (evaluate(par - scale * step)$loss > evaluated$loss + 1e-10) {
      scale <- scale / 2
      if (scale < 1e-9) stop("Schrittweitensuche fehlgeschlagen")
    }
    par <- par - scale * step
  }
  stopifnot(max(abs(grad)) < 1e-7, nrow(x) > length(par))
  bread <- chol2inv(chol(hessian))
  hc1 <- nrow(x) / (nrow(x) - length(par))
  robust <- hc1 * bread %*% crossprod(score) %*% bread
  list(par = par, hc1 = hc1, robust = (robust + t(robust)) / 2,
       max_gradient = max(abs(grad)), hessian_min = min(eigen(hessian, symmetric = TRUE, only.values = TRUE)$values))
}

analyse_model <- function(study_id, module_id, bundle, country_data, assignment) {
  main_fit <- readRDS(file.path(main_dir, study_id, weight_mode, module_id, "objects",
                                paste0("twostep_fit_", study_id, "_", module_id, ".rds")))
  stopifnot(main_fit$reference_class == REFERENCE_CLASS[[study_id]],
            main_fit$weight_mode == weight_mode, main_fit$module == module_id,
            identical(main_fit$indicator_vars, bundle$indicator_vars_analysis))
  k <- bundle$classes
  ref <- main_fit$reference_class
  predictors <- main_fit$predictors
  terms <- main_fit$effect_terms
  weight_var <- weight_map[[weight_mode]]
  include <- complete.cases(country_data[c(main_fit$indicator_vars, predictors)]) &
    is.finite(country_data[[weight_var]]) & country_data[[weight_var]] > 0
  if (module_id == "M1_sociodem") {
    stopifnot(("empl_unemployed" %in% predictors) == (study_id != "AUT_2017"))
    if (study_id == "AUT_2017") include <- include & country_data$empl_unemployed == 0
  }
  data <- country_data[which(include), , drop = FALSE]
  modal_class <- assignment[which(include)]
  w_raw <- data[[weight_var]]
  w <- w_raw / mean(w_raw)
  effective_n <- sum(w)^2 / sum(w^2)
  stopifnot(nrow(data) == main_fit$convergence$n, length(unique(modal_class)) == k,
            max(abs(effective_n - main_fit$convergence$effective_weighted_n)) < 1e-8,
            all(c("age_clean", "hh_income_rank") %in% predictors),
            abs(weighted.mean(data$age_clean, w) - main_fit$age_mean) < 1e-10,
            abs(weighted.mean(data$hh_income_rank, w) - main_fit$income_mean) < 1e-10)
  design <- function(d) make_design_matrix(d, predictors, main_fit$age_mean, main_fit$income_mean, main_fit$design_columns)
  x <- design(data)
  stopifnot(qr(x)$rank == ncol(x), !anyNA(x),
            all(main_fit$penalty_mask == rep(colnames(x) != "(Intercept)", k - 1L)))
  modal_fit <- fit_modal(x, modal_class, w, ref, k, main_fit$penalty_mask, main_fit$ridge_sd)
  stopifnot(modal_fit$hessian_min > 0)
  # Unabhängige Prüfung mit dem Likelihood-Code des Hauptmodells. Bei
  # beobachteter Kategorie hat die zugewiesene Klasse den Log-Gewichtswert
  # 0 und jede andere Klasse -Inf. Damit entsteht die modale Likelihood.
  observed_log_weights <- matrix(-Inf, nrow(x), k)
  observed_log_weights[cbind(seq_len(nrow(x)), modal_class)] <- 0
  original_objective <- make_objective(x, observed_log_weights, w, k, ref,
                                       main_fit$penalty_mask, main_fit$ridge_sd)
  crosscheck_gradient <- max(abs(original_objective(modal_fit$par, gradient = TRUE)))
  stopifnot(crosscheck_gradient < 1e-7)
  seed <- SEED + match(study_id, names(class_labels)) * 10000L +
    match(weight_mode, names(weight_map)) * 100L + match(module_id, MODULE_ORDER)
  set.seed(seed)
  draws <- MASS::mvrnorm(N_SIM_DRAWS, modal_fit$par, make_psd(modal_fit$robust))
  main_results <- all_main[all_main$study == study_id & all_main$module == module_id &
                             all_main$weight_mode == weight_mode, ]
  stopifnot(nrow(main_results) == k * length(terms))
  comparison <- lapply(terms, function(term) {
    pair <- make_counterfactual_pair(data, term, predictors)
    xlo <- design(pair$low)
    xhi <- design(pair$high)
    average <- function(par) {
      beta <- unpack_beta(par, ncol(x), k, ref)
      drop(crossprod(w, probabilities(xhi, beta) - probabilities(xlo, beta))) / sum(w)
    }
    main_term <- main_results[main_results$term == term, ] |> arrange(class)
    stopifnot(identical(as.integer(main_term$class), seq_len(k)),
              max(abs(main_term$estimate - average(main_fit$coefficients))) < 1e-10)
    simulated <- vapply(seq_len(N_SIM_DRAWS), function(i) average(draws[i, ]), numeric(k))
    stopifnot(max(abs(colSums(simulated))) < 1e-10)
    intervals <- t(apply(simulated, 1L, quantile, probs = c(.025, .975), names = FALSE))
    label <- term_labels[[term]]
    if (term == "empl_out_lf") label <- if (study_id == "AUT_2017") {
      "Außerhalb des Arbeitsmarkts (z. B. Ruhestand)"
    } else "Außerhalb des Arbeitsmarkts (ohne Arbeitslose)"
    tibble(country = substr(study_id, 1, 3), model = module_id,
           model_label = sub("^M[1-5]: ", "", module_labels[[module_id]]),
           profile = seq_len(k), profile_label = unname(main_fit$class_labels),
           term = term, item_label = label, estimand = "profilkontrast", unit = "Prozentpunkte",
           main = 100 * main_term$estimate, main_lo = 100 * main_term$conf_low_95,
           main_hi = 100 * main_term$conf_high_95, modal = 100 * average(modal_fit$par),
           modal_lo = 100 * intervals[, 1], modal_hi = 100 * intervals[, 2],
           delta = modal - main, n = nrow(data))
  }) |> bind_rows()
  counts <- tabulate(modal_class, nbins = k)
  stopifnot(all(is.finite(as.matrix(comparison[c("main", "main_lo", "main_hi", "modal", "modal_lo", "modal_hi")]))))
  diagnostic <- tibble(study = study_id, model = module_id, n_main = main_fit$convergence$n,
                       n_modal = nrow(data), effective_n = effective_n, weight = weight_var,
                       n_modal_profiles = paste(counts, collapse = "|"),
                       reference = ref, parameters = length(modal_fit$par),
                       ridge_sd = main_fit$ridge_sd, hc1 = modal_fit$hc1, n_sim = N_SIM_DRAWS, seed = seed,
           max_abs_gradient = modal_fit$max_gradient, crosscheck_gradient = crosscheck_gradient,
           min_hessian_eigenvalue = modal_fit$hessian_min,
                       predictors = paste(predictors, collapse = "|"))
  list(comparison = comparison, diagnostic = diagnostic)
}

all_fits <- list()
for (study_id in names(REFERENCE_CLASS)) {
  bundle <- readRDS(file.path(project, "outputs", "diagnostics", "twostep_readiness_scaled_midpoint",
                              "measurement_bundles", paste0("twostep_measurement_bundle_", study_id, ".rds")))
  country_data <- all_data[all_data$election_study_id == study_id, , drop = FALSE]
  ids <- bundle$respondent_ids_step1
  stopifnot(!anyDuplicated(country_data$respondent_id), !anyDuplicated(ids))
  id_index <- match(ids, as.character(country_data$respondent_id))
  stopifnot(!anyNA(id_index))
  country_data <- country_data[id_index, , drop = FALSE]
  posterior <- bundle$posterior_step1
  stopifnot(all(is.finite(posterior)), max(abs(rowSums(posterior) - 1)) < 1e-8,
            all(rowSums(posterior == matrixStats::rowMaxs(posterior)) == 1L))
  assignment <- max.col(posterior, ties.method = "first")
  stopifnot(identical(assignment, as.integer(bundle$classification_step1)),
            all(assignment == country_data$lpa_class))
  for (module_id in model_ids) {
    message(study_id, " / ", module_id)
    all_fits[[paste(study_id, module_id)]] <- analyse_model(study_id, module_id, bundle, country_data, assignment)
  }
}
comparison <- bind_rows(lapply(all_fits, "[[", "comparison"))
diagnostics <- bind_rows(lapply(all_fits, "[[", "diagnostic"))
stopifnot(nrow(diagnostics) == 15L, !anyDuplicated(comparison[c("country", "model", "profile", "term")]))
readr::write_csv(comparison, file.path(out_dir, "vergleich.csv"))
readr::write_csv(diagnostics, file.path(out_dir, "diagnostik.csv"))
# @ende

# rq3-15  Modale Robustheitsprüfung – Parteivariablen ----
# @schritt rq3-15
# Modale Three-Step-Vergleichsmodelle der vier Parteifragen in Kapitel 9.
# Aufruf aus dem Projektstamm: python3 replikation.py schritt rq3-15
suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(purrr)
})

target <- "RQ_Arbeitsdateien/RQ3/Robustheit_modale_Zuordnung/parteien"
dir.create(target, recursive = TRUE, showWarnings = FALSE)
source("ablauf/baustein.R", local = TRUE)
fits_dir <- file.path("outputs/models/twostep_party_nominal",
                      "06_01_TWOSTEP_NOMINAL_PARTY_MODELS_ALL_CASES_v2")
bundle_dir <- "outputs/diagnostics/twostep_readiness_scaled_midpoint/measurement_bundles"
data_path <- "outputs/models/tidylpa_scaled_midpoint/df_lpa_analysis_scaled_midpoint.rds"

# Nur vorhandene Funktionsdefinitionen und die zwei Konstanten laden. Der
# ausführbare Teil des Hauptskripts schreibt Ergebnisse und wird nie ausgeführt.
helper_names <- c("weight_map", "OTHER_LABEL", "clean_party_text", "harmonize_party_category",
                  "recode_party_categories", "build_model_sample", "make_control_data",
                  "control_design_terms", "make_control_matrix", "make_outcome_design_by_class",
                  "make_log_densities", "make_joint_objective", "split_parameters", "unpack_matrix",
                  "softmax_reference", "party_probabilities_by_class", "log_sum_exp_rows",
                  "effective_n", "make_psd")
helpers <- new.env(parent = environment())
for (expr in abschnitt_ausdruecke("rq3-09")) {
  if (is.call(expr) && identical(expr[[1]], as.name("<-")) &&
      as.character(expr[[2]])[1] %in% helper_names) eval(expr, helpers)
}
stopifnot(all(helper_names %in% ls(helpers)))

outcomes <- c(close_party_short_20262301 = "Parteinähe",
              best_party_short_20262301 = "Beste Repräsentation",
              vote_lh_current_short_20262301 = "Aktuelle Wahlentscheidung",
              vote_prev_lh_short_20262301 = "Vorherige Wahlentscheidung")
seeds <- c(AUT_2017 = 830100L, DEU_2021 = 830200L, GRC_2019 = 830300L)
df_all <- readRDS(data_path)
draw_count <- 1500L

# Referenzpartei erhält den linearen Prädiktor null. Zeilenmaxima schützen
# auch bei seltenen Kategorien und großen Simulationsziehungen vor Überlauf.
softmax <- function(eta) {
  scaled <- exp(eta - matrixStats::rowMaxs(eta))
  scaled / rowSums(scaled)
}

fit_modal <- function(z, party, weights, j, ref, ridge_sd, initial) {
  nonref <- setdiff(seq_len(j), ref)
  p <- ncol(z)
  n <- nrow(z)
  y <- outer(party, nonref, "==")
  penalty <- rep(colnames(z) != "(Intercept)", length(nonref)) / ridge_sd^2
  terms_at <- function(beta) {
    eta <- matrix(0, n, j)
    eta[, nonref] <- z %*% matrix(beta, nrow = p)
    prob <- softmax(eta)
    list(prob = prob[, nonref, drop = FALSE],
         nll = -sum(weights * log(prob[cbind(seq_len(n), party)])) +
           sum(penalty * beta^2) / 2)
  }
  derivs <- function(prob, beta) {
    gradient <- as.vector(crossprod(z, weights * (prob - y))) + penalty * beta
    hessian <- diag(penalty)
    for (a in seq_along(nonref)) {
      ia <- (a - 1L) * p + seq_len(p)
      for (b in seq_len(a)) {
        ib <- (b - 1L) * p + seq_len(p)
        vw <- weights * prob[, a] * ((a == b) - prob[, b])
        block <- crossprod(z, vw * z)
        hessian[ia, ib] <- hessian[ia, ib] + block
        if (a != b) hessian[ib, ia] <- t(block)
      }
    }
    list(gradient = gradient, hessian = hessian)
  }
  beta <- initial
  for (iteration in seq_len(80L)) {
    state <- terms_at(beta)
    der <- derivs(state$prob, beta)
    if (max(abs(der$gradient)) < 1e-6) break
    step <- solve(der$hessian, der$gradient)
    alpha <- 1
    while (alpha > 1e-8) {
      candidate <- terms_at(beta - alpha * step)$nll
      if (is.finite(candidate) && candidate <= state$nll + 1e-10) break
      alpha <- alpha / 2
    }
    stopifnot(alpha > 1e-8)
    beta <- beta - alpha * step
  }
  grad_max <- max(abs(der$gradient))
  stopifnot(grad_max < 1e-6, iteration < 80L, n > length(beta))
  scores <- do.call(cbind, lapply(seq_along(nonref), function(a) {
    weights * (y[, a] - state$prob[, a]) * z
  }))
  bread <- chol2inv(chol(der$hessian))
  hc1_factor <- n / (n - length(beta))
  vcov <- crossprod(scores %*% bread) * hc1_factor
  list(beta = beta, vcov = vcov, grad_max = grad_max, iterations = iteration,
       hc1_factor = hc1_factor, hessian_min = min(eigen(der$hessian, symmetric = TRUE,
                                                         only.values = TRUE)$values))
}

run_model <- function(study, outcome, bundle, modal_assignment) {
  path <- file.path(fits_dir, study, "demographic_weighted", outcome, "P2")
  fit_path <- list.files(file.path(path, "objects"), pattern = "\\.rds$", full.names = TRUE)
  stopifnot(length(fit_path) == 1L)
  fit <- readRDS(fit_path)
  stopifnot(fit$weight_mode == "demographic_weighted", fit$specification == "P2",
            fit$study == study, fit$outcome_var == outcome)
  # Die gespeicherten Kategorien enthalten genau die parteispezifische
  # Länderauswahl. Alle übrigen gültigen Angaben werden zu OTHER rekodiert.
  sample <- helpers$build_model_sample(df_all, bundle, study, fit$weight_mode, outcome,
                                       fit$controls, fit$party_levels)
  dat <- sample$data
  w <- sample$weights
  party <- as.integer(dat$party_outcome)
  n <- nrow(dat)
  j <- length(fit$party_levels)
  k <- bundle$classes
  ref <- fit$reference_party
  ref_class <- fit$reference_class
  idx <- match(dat$respondent_id, bundle$respondent_ids_step1)
  stopifnot(!anyNA(idx), !anyDuplicated(idx), n == fit$diagnostics$n,
            identical(levels(dat$party_outcome), fit$party_levels),
            abs(helpers$effective_n(w) - fit$diagnostics$effective_weighted_n) < 1e-7)
  modal <- modal_assignment[idx]
  cell_counts <- table(factor(modal, levels = seq_len(k)), dat$party_outcome)
  x <- helpers$make_control_matrix(dat, fit$controls, fit$centers)
  designs <- helpers$make_outcome_design_by_class(x, k, ref_class)
  z <- designs[[ref_class]]
  for (id in seq_len(k)) z[modal == id, ] <- designs[[id]][modal == id, , drop = FALSE]
  stopifnot(qr(z)$rank == ncol(z))

  # Reproduktion des Hauptmodells an seinem gespeicherten Koeffizientenvektor:
  # Prüft zugleich Befragte, Parteicodes, Gewichte, Kontroll- und Messdaten.
  ridge_sd <- fit$diagnostics$ridge_sd
  log_density <- helpers$make_log_densities(as.matrix(dat[, bundle$indicator_vars_analysis]),
                                            bundle$means, bundle$covariance)
  mask <- c(rep(colnames(x) != "(Intercept)", k - 1L),
            rep(colnames(z) != "(Intercept)", j - 1L))
  objective <- helpers$make_joint_objective(x, designs, log_density, party, w, k,
                                            ref_class, j, ref, mask, ridge_sd)
  ll_error <- abs(objective(fit$coefficients) + fit$diagnostics$penalized_log_likelihood)
  stopifnot(ll_error < 1e-6)
  gamma_main <- tail(fit$coefficients, ncol(z) * (j - 1L))
  result <- fit_modal(z, party, w, j, ref, ridge_sd, gamma_main)

  # Für jedes Profil werden alle Personen mit ihren beobachteten Kontrollen
  # eingesetzt. Erst danach werden die individuellen Wahrscheinlichkeiten
  # mit den Gewichten der vollständigen Fälle gemittelt.
  standardise <- function(beta) {
    coeff <- matrix(0, ncol(z), j)
    coeff[, -ref] <- beta
    base <- x %*% coeff[seq_len(ncol(x)), , drop = FALSE]
    vapply(seq_len(k), function(id) {
      shift <- if (id == ref_class) numeric(j) else coeff[paste0("latent_profile_", id) == colnames(z), ]
      prob <- softmax(sweep(base, 2L, shift, "+"))
      as.numeric(crossprod(w, prob)) / sum(w)
    }, numeric(j))
  }
  point <- standardise(result$beta)
  point_main <- standardise(gamma_main)
  main_prob <- fit$party_probabilities
  main_index <- cbind(match(main_prob$party, fit$party_levels), main_prob$class)
  pred_error <- max(abs(main_prob$probability - point_main[main_index]))
  stopifnot(pred_error < 1e-9, max(abs(colSums(point) - 1)) < 1e-9)
  seed <- seeds[[study]] + match(outcome, names(outcomes))
  set.seed(seed)
  draws <- MASS::mvrnorm(draw_count, result$beta, helpers$make_psd(result$vcov))
  simulations <- vapply(seq_len(draw_count), function(i) standardise(draws[i, ]),
                        matrix(0, j, k))
  # Kontraste innerhalb jeder Ziehung bilden. Getrennt simulierte Intervalle
  # der beiden Profile dürfen nicht für die Differenz subtrahiert werden.
  reference_draws <- matrix(simulations[, ref_class, ], nrow = j)
  differences <- simulations
  for (id in seq_len(k)) differences[, id, ] <- simulations[, id, ] - reference_draws
  point_diff <- sweep(point, 1L, point[, ref_class], "-")
  stopifnot(max(abs(colSums(point_diff))) < 1e-9)
  compare <- function(main_df, point_matrix, array, estimand, value, unit) {
    lo <- apply(array, c(1, 2), quantile, probs = 0.025)
    hi <- apply(array, c(1, 2), quantile, probs = 0.975)
    key <- cbind(match(main_df$party, fit$party_levels), main_df$class)
    labels <- main_df$party_label
    if (study == "DEU_2021" && outcome %in% names(outcomes)[1:2]) {
      labels[main_df$party == "CDU"] <- "CDU oder Union"
    }
    labels[main_df$party == "AFD"] <- "AfD"
    tibble(country = substr(study, 1, 3), model = sub("_short_20262301$", "", outcome),
           model_label = unname(outcomes[outcome]), profile = main_df$class,
           item_label = labels, estimand = estimand, unit = unit,
           main = main_df[[value]] * 100, main_lo = main_df$conf_low_95 * 100,
           main_hi = main_df$conf_high_95 * 100, modal = point_matrix[key] * 100,
           modal_lo = lo[key] * 100, modal_hi = hi[key] * 100,
           reference_profile = ref_class, item = main_df$party, n = n)
  }
  comparison <- bind_rows(compare(main_prob, point, simulations, "parteiniveau", "probability",
                                  "Prozent"),
                          compare(fit$party_contrasts, point_diff, differences, "parteikontrast",
                                  "difference", "Prozentpunkte"))
  diagnoses <- tibble(country = substr(study, 1, 3), model = comparison$model[1],
                      n = n, effective_n = helpers$effective_n(w), classes = k, parties = j,
                      reference_profile = ref_class, reference_party = fit$reference_party_label,
                      main_loglik_reproduction_error = ll_error, main_prediction_error = pred_error,
                      main_grad_max = fit$diagnostics$maximum_absolute_gradient,
                      main_convergence = fit$diagnostics$convergence_code_refined,
                      modal_iterations = result$iterations, modal_grad_max = result$grad_max,
                      modal_hessian_min = result$hessian_min, parameters = length(result$beta),
                      hc1_factor = result$hc1_factor, ridge_sd = ridge_sd, draws = draw_count,
                      simulation_seed = seed,
                      empty_profile_party_cells = sum(cell_counts == 0),
                      smallest_nonempty_cell = min(cell_counts[cell_counts > 0]))
  message(study, " | ", outcome, " | n=", n, " | max. Gradient=", signif(result$grad_max, 3))
  list(comparison = comparison, diagnoses = diagnoses)
}

all_results <- list()
for (study in names(seeds)) {
  bundle <- readRDS(file.path(bundle_dir, paste0("twostep_measurement_bundle_", study, ".rds")))
  posterior <- bundle$posterior_step1
  stopifnot(!anyNA(posterior), all(abs(rowSums(posterior) - 1) < 1e-8),
            !anyDuplicated(bundle$respondent_ids_step1))
  modal <- max.col(posterior, ties.method = "first")
  stopifnot(identical(as.integer(bundle$classification_step1), modal),
            all(rowSums(posterior == matrixStats::rowMaxs(posterior)) == 1L))
  for (outcome in names(outcomes)) {
    all_results[[paste(study, outcome)]] <- run_model(study, outcome, bundle, modal)
  }
}
comparisons <- bind_rows(lapply(all_results, "[[", "comparison"))
diagnostics <- bind_rows(lapply(all_results, "[[", "diagnoses"))
stopifnot(nrow(diagnostics) == 12L, !anyNA(comparisons), !anyNA(diagnostics),
          !anyDuplicated(comparisons[c("country", "model", "estimand", "profile", "item")]),
          all(comparisons$main_lo <= comparisons$main_hi),
          all(comparisons$modal_lo <= comparisons$modal_hi))

# Auch die eingelesenen KIs mit der konkreten Quelle der Kapitelabbildungen
# abgleichen. Damit würde ein veralteter Sammel- oder Einzelfit auffallen.
verify_figure_input <- function(filename, estimand_name, value_col) {
  published <- readr::read_csv(file.path(fits_dir, "global_outputs", filename),
                               show_col_types = FALSE)
  fig <- published %>%
    filter(weight_mode == "demographic_weighted", specification == "P2",
           outcome_var %in% names(outcomes)) %>%
    transmute(country = substr(study, 1, 3), model = sub("_short_20262301$", "", outcome_var),
              profile = class, item = party, point = .data[[value_col]] * 100,
              lo = conf_low_95 * 100, hi = conf_high_95 * 100)
  rows <- filter(comparisons, estimand == estimand_name)
  check <- inner_join(rows, fig, by = c("country", "model", "profile", "item"),
                      relationship = "one-to-one")
  stopifnot(nrow(check) == nrow(rows), nrow(check) == nrow(fig),
            max(abs(check$main - check$point), abs(check$main_lo - check$lo),
                abs(check$main_hi - check$hi)) < 1e-9)
}
verify_figure_input("11_all_party_probabilities_by_profile.csv", "parteiniveau", "probability")
verify_figure_input("12_all_party_probability_contrasts.csv", "parteikontrast", "difference")
readr::write_csv(comparisons, file.path(target, "vergleich.csv"))
readr::write_csv(diagnostics, file.path(target, "diagnostik.csv"))
# @ende

# rq3-16  Modale Robustheitsprüfung – affektive Polarisierung ----
# @schritt rq3-16
# Aus der Projektwurzel mit Rscript ausführen. Die Hauptmodelle werden nur gelesen.
suppressPackageStartupMessages(library(dplyr))
outdir <- "RQ_Arbeitsdateien/RQ3/Robustheit_modale_Zuordnung/polarisierung"
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
source_version <- "07_01_affective_polarization_all_cases_v4_EDU3_HC1"
studies <- c("AUT_2017", "DEU_2021", "GRC_2019")
measures <- c(WCD = "ap_close_weighted_distance", UCD = "ap_close_unweighted_distance",
              WVD = "ap_vote_weighted_distance")
controls <- c("gender_female", "age_clean", "left_right_clean", "education_recodedHigh",
              "rural_largecity", "education_recodedLow")
RIDGE_SD <- 10
N_DRAWS <- 2000L

# Nur benötigte Definitionen aus den Analyseskripten übernehmen. Das Ausführen
# der gesamten Hauptskripte würde deren Ausgaben neu schreiben.
source("ablauf/baustein.R", local = TRUE)
load_definitions <- function(definitions, names) {
  found <- character()
  for (expr in definitions) {
    if (!is.call(expr) || !identical(expr[[1]], as.name("<-")) || !is.symbol(expr[[2]])) next
    name <- as.character(expr[[2]])
    if (!name %in% names) next
    eval(expr, envir = parent.frame())
    found <- c(found, name)
  }
  stopifnot(setequal(names, found))
}
load_definitions(parse("analysis/07_01_ap_hc1_from_saved_models_template.R"),
                 c("hc1_sandwich", "make_psd", "weighted_sd", "reference_classes",
                   "unpack_beta", "make_distal_objective", "make_structural_objective",
                   "predict_probabilities"))
load_definitions(abschnitt_ausdruecke("rq3-12"),
                 c("center_controls", "log_sum_exp_rows", "softmax_reference", "fit_multistart"))
load_definitions(abschnitt_ausdruecke("rq3-13"), "derive")

data <- readRDS("outputs/models/tidylpa_scaled_midpoint/df_lpa_analysis_scaled_midpoint.rds")
data$respondent_id <- as.character(data$respondent_id)
table_dir <- file.path("outputs/tables", source_version, "combined")
original_tables <- lapply(c(contrasts = "01_all_profile_to_ap_contrasts.csv",
                            means = "02_all_profile_adjusted_means.csv",
                            changes = "03_all_probability_changes_1sd.csv"),
                          function(file) read.csv(file.path(table_dir, file)))

check_close <- function(actual, expected, tolerance = 1e-9) {
  stopifnot(length(actual) == length(expected), all(is.finite(actual)),
            all(is.finite(expected)), max(abs(actual - expected)) < tolerance)
}

compare_estimates <- function(original, modal, table_type, column, estimand, scale, table) {
  archived <- table[table$study == original$study[1] &
                      table$acronym == original$acronym[1] &
                      table$weight_mode == "demographic_weighted", ]
  stopifnot(identical(original$profile_class, modal$profile_class),
            identical(archived$profile_class, original$profile_class))
  for (col in c(column, "conf_low", "conf_high")) check_close(original[[col]], archived[[col]])
  reverse <- table_type == "changes"
  acronym <- original$acronym[1]
  reference <- if (table_type == "contrasts") original$reference_class else NA_integer_
  data.frame(country = substr(original$study, 1, 3),
             model = paste(if (reverse) "ap_zu_profil" else "profil_zu_ap", acronym, sep = "_"),
             model_label = if (reverse) paste(acronym, "als Prädiktor") else paste(acronym, "als Ergebnis"),
             profile = original$profile_class, profile_label = original$profile_label,
             item_label = acronym, estimand = estimand, reference_profile = reference,
             unit = if (reverse) "Prozentpunkte" else "Skalenpunkte",
             main = original[[column]] * scale, main_lo = original$conf_low * scale,
             main_hi = original$conf_high * scale, modal = modal[[column]] * scale,
             modal_lo = modal$conf_low * scale, modal_hi = modal$conf_high * scale)
}

comparisons <- diagnostics <- class_sizes <- list()
fits <- list()
for (study in studies) {
  bundle <- readRDS(file.path("outputs/diagnostics/twostep_readiness_scaled_midpoint/measurement_bundles",
                              paste0("twostep_measurement_bundle_", study, ".rds")))
  K <- bundle$classes
  ref <- reference_classes[[study]]
  ids <- as.character(bundle$respondent_ids_step1)
  posterior <- bundle$posterior_step1
  check_close(rowSums(posterior), rep(1, length(ids)))
  class <- max.col(posterior, ties.method = "first")
  stopifnot(!anyDuplicated(ids), identical(class, as.integer(bundle$classification_step1)))
  country <- data[data$election_study_id == study, ]
  stopifnot(!anyDuplicated(country$respondent_id))
  country <- country[match(ids, country$respondent_id), ]
  stopifnot(identical(ids, country$respondent_id))
  for (measure in names(measures)) {
    key <- paste(study, measure)
    variable <- measures[[measure]]
    main <- readRDS(file.path("outputs/models", source_version, study, "DEMOGRAPHIC",
                              measure, "analysis_bundle.rds"))
    saved <- main$model
    ok <- complete.cases(country[, c(bundle$indicator_vars_analysis, variable, controls)]) &
      is.finite(country[[variable]]) & is.finite(country$weight_polity_DEMOGRAPHIC) &
      country$weight_polity_DEMOGRAPHIC > 0
    df <- country[ok, ]
    y <- df[[variable]]
    w <- df$weight_polity_DEMOGRAPHIC / mean(df$weight_polity_DEMOGRAPHIC)
    N <- nrow(df)
    stopifnot(identical(df$respondent_id, as.character(saved$ids)),
              identical(saved$controls, controls), all(main$diagnostics$n == N),
              all(main$diagnostics$weight_mode == "demographic_weighted"),
              all(main$diagnostics$reference_class == ref))
    check_close(w, saved$weights)
    check_close(weighted.mean(y, w), saved$ap_mean)
    check_close(weighted_sd(y, w), saved$ap_sd)
    centered <- center_controls(df, controls, w)
    x <- centered$x
    check_close(centered$center, saved$control_centers)
    xb <- cbind("(Intercept)" = 1, ap_z = (y - saved$ap_mean) / saved$ap_sd, x)

    # Eine einzige Klasse geht mit Gewicht eins ein. Eine Log-Dichte von -Inf
    # für jede andere Klasse reduziert die ursprünglichen Zielfunktionen exakt
    # auf eine lineare Normalregression bzw. ein gewöhnliches multinomiales Logit.
    assigned <- class[ok]
    index <- cbind(seq_len(N), assigned)
    membership <- matrix(0, N, K)
    membership[index] <- 1
    log_membership <- log(membership)
    stopifnot(all(colSums(membership) > 0))
    distal <- make_distal_objective(y, x, log_membership, rep(1, K), w, K, RIDGE_SD)
    penalty_mask <- rep(colnames(xb) != "(Intercept)", K - 1L)
    structural <- make_structural_objective(xb, log_membership, w, K, ref, penalty_mask, RIDGE_SD)
    design <- cbind(membership, x)
    regression <- lm.wfit(design, y, w)
    start_a <- c(regression$coefficients, log(sqrt(weighted.mean(regression$residuals^2, w))))
    fit_a <- fit_multistart(distal, list(start_a, saved$profile_to_ap$par))
    fit_b <- fit_multistart(structural, list(rep(0, length(saved$ap_to_profile$par)), saved$ap_to_profile$par))
    # Unpenalisierte, pro Person gewichtete Scores, analytisch für beobachtete
    # Profilzugehörigkeiten. Gleiches HC1 und gleicher Ridge-Maskensatz wie in v4.
    p_a <- fit_a$par
    sigma <- exp(tail(p_a, 1))
    residuals <- y - drop(design %*% head(p_a, -1))
    score_a <- cbind(design * (w * residuals / sigma^2), w * (residuals^2 / sigma^2 - 1))
    gamma <- p_a[K + seq_along(controls)]
    penalty_a <- c(rep(0, K), gamma, 0) / RIDGE_SD^2
    check_close(colSums(score_a) - penalty_a, -distal(p_a, TRUE))
    check_close(distal(p_a), -sum(w * dnorm(residuals, sd = sigma, log = TRUE)) +
                  sum(gamma^2)/(2 * RIDGE_SD^2))
    p_b <- fit_b$par
    probs <- predict_probabilities(p_b, xb, K, ref)
    score_b <- do.call(cbind, lapply(setdiff(seq_len(K), ref),
                                      function(k) xb * (w * (membership[, k] - probs[, k]))))
    check_close(colSums(score_b) - p_b * penalty_mask / RIDGE_SD^2, -structural(p_b, TRUE))
    check_close(structural(p_b), -sum(w * log(probs[index])) +
                  sum(p_b[penalty_mask]^2)/(2 * RIDGE_SD^2))
    cov_a <- hc1_sandwich(solve(fit_a$hessian), score_a)$vcov
    cov_b <- hc1_sandwich(solve(fit_b$hessian), score_b)$vcov
    stopifnot(min(eigen(cov_a, symmetric = TRUE, only.values = TRUE)$values) > 0,
              min(eigen(cov_b, symmetric = TRUE, only.values = TRUE)$values) > 0)
    model <- list(controls = controls, weights = w, ap_mean = saved$ap_mean, ap_sd = saved$ap_sd,
                  profile_to_ap = list(par = p_a, vcov_hc1 = cov_a),
                  ap_to_profile = list(par = p_b, vcov_hc1 = cov_b))
    labels <- setNames(main$means$profile_label, main$means$profile_class)
    # Identische Reihenfolge und Seeds wie in derive() des Hauptskripts.
    seed <- 20260730L + match(study, studies) * 10000L + 2L * 100L + match(measure, c("WV", names(measures)))
    modal <- derive(model, df, variable, K, ref, labels, seed)
    comparisons[[key]] <- bind_rows(
      compare_estimates(main$means, modal$means, "means", "adjusted_mean",
                        "apniveau", 1, original_tables$means),
      compare_estimates(main$contrasts, modal$contrasts, "contrasts", "difference",
                        "apkontrast", 1, original_tables$contrasts),
      compare_estimates(main$changes, modal$changes, "changes", "probability_change_1sd",
                        "profilkontrast", 100, original_tables$changes))
    fits[[key]] <- list(profile_to_ap = model$profile_to_ap, ap_to_profile = model$ap_to_profile,
                        controls = controls, control_centers = centered$center, ap_mean = saved$ap_mean,
                        ap_sd = saved$ap_sd, reference = ref, seed = seed)
    diagnostics[[key]] <- data.frame(country = substr(study, 1, 3), measure = measure,
      model = paste(c("profil_zu_ap", "ap_zu_profil"), measure, sep = "_"),
      n = N, n_main = main$diagnostics$n, same_respondent_ids = TRUE,
      max_weight_difference = max(abs(w - saved$weights)), ridge_sd = RIDGE_SD, draws = N_DRAWS,
      ap_mean = saved$ap_mean, ap_sd = saved$ap_sd, reference_profile = ref,
      hc1 = N / (N - c(length(p_a), length(p_b))),
      convergence = c(fit_a$convergence, fit_b$convergence),
      max_abs_gradient = c(fit_a$max_gradient, fit_b$max_gradient),
      min_hessian_eigen = c(fit_a$min_hessian_eigen, fit_b$min_hessian_eigen))
    class_sizes[[key]] <- data.frame(country = substr(study, 1, 3), measure = measure,
      profile = seq_len(K), n = colSums(membership), weighted_share = colSums(membership * w)/sum(w))
    message(key, " abgeschlossen, N = ", N)
  }
}
comparison <- bind_rows(comparisons)
comparison$delta <- comparison$modal - comparison$main
diagnostic <- bind_rows(diagnostics)
stopifnot(nrow(comparison) == 81L, nrow(diagnostic) == 18L,
          all(is.finite(as.matrix(comparison[, c("main", "main_lo", "main_hi", "modal", "modal_lo", "modal_hi")]))),
          !anyDuplicated(comparison[, c("country", "model", "profile", "estimand")]),
          all(comparison$main_lo <= comparison$main_hi), all(comparison$modal_lo <= comparison$modal_hi))
write_out <- function(x, filename) write.csv(x, file.path(outdir, filename), row.names = FALSE, na = "")
write_out(comparison, "vergleich.csv")
write_out(diagnostic, "modelldiagnostik.csv")
write_out(bind_rows(class_sizes), "klassengroessen.csv")
saveRDS(fits, file.path(outdir, "modelle.rds"))
# @ende

})
