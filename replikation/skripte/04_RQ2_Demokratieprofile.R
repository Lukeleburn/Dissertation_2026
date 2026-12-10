# RQ2 – Latente Demokratieprofile bestimmen
#
# Eingaben: Für die Neuschätzung die operationalisierten Indizes. Für den Archivweg die drei gespeicherten LPA-Lösungen.
# Ergebnis: Modellvergleiche, Stabilitätsprüfungen und Profilgrafiken. Im Archivweg liegen den berichteten Profilen die gespeicherten Lösungen zugrunde.
#
# Abschnitte in Ausführungsreihenfolge
#   01.12                 Modellfamilien und Profilzahlen vergleichen (beide Wege)
#   01.13                 Länderlösungen aus wiederholten Starts auswählen (Neuschätzung)
#   lpa-archiv            Ursprüngliche Profilzuordnungen aus dem Archiv wiederherstellen (Archiv)
#   01.14                 Stabilität der Lösungen prüfen (beide Wege)
#   01.15                 Konkurrierende Profillösungen für Deutschland (beide Wege)
#   01.16                 Profilanteile und Profilverläufe darstellen (beide Wege)
#   01.17                 Profildimensionen länderübergreifend vergleichen (beide Wege)
#   kontext-01            Profilgrafiken für Kapitel 8 (beide Wege)
#   kontext-02            Ergänzende LPA-Grafiken (beide Wege)
#   rq2-item-lpa           Konstrukt- und Einzelitem-LPA vergleichen (Archiv)
#
# Gesamten Baustein in der Laufkopie starten: Rscript --vanilla skripte/04_RQ2_Demokratieprofile.R
# Einzelnen Abschnitt starten, z. B.: python3 replikation.py schritt 01.12
# Jeder R-Abschnitt läuft in einer eigenen R-Sitzung.

source("ablauf/baustein.R", local = TRUE)

# Beim direkten Aufruf startet der Baustein sofort. Beim Sourcen in RStudio
# bleibt die Sitzung nach der Ausführung geöffnet.
if (!interactive() && sys.nframe() == 0L) {
  baustein_starten("rq2")
  quit(save = "no")
}

baustein_starten("rq2", {

# 01.12  Modellfamilien und Profilzahlen vergleichen ----
# @schritt 01.12
source(if (file.exists("analysis/_activate_manuscript_exports.R")) "analysis/_activate_manuscript_exports.R" else "_activate_manuscript_exports.R")

###############################################################################
## DISS_2026 — 03_A_lpa_fit_by_case_scaled_midpoint.R
## LPA Schritt 1: Fit-Indizes zur Bestimmung der Klassenanzahl
##
## Replikation der LPA mit skalenmittig transformierter Operationalisierung:
##   5er-Items: (x - 3) / 2; 4er-Items: (x - 2.5) / 1.5;
##   Konstruktwerte = Mittelwerte der itemweise transformierten Items
##
## Modelle:   tidyLPA Model 1, 2, 3, 6 (laenderspezifisch)
##            Benannt nach Varianz-/Kovarianzstruktur
## Output:    Fit-Tabellen + Elbow-Diagnose + Plots
##            -> Grundlage fuer manuelle Loesung in 03_B
##
## Input:  data/processed/cses5/derived/
##         CSES5_20262301_operationalised_scaled_midpoint.rds
## Output: outputs/tables/tidylpa_scaled_midpoint/fit/
##         outputs/plots/tidylpa_scaled_midpoint/fit/
##
## Wichtig: Dieses Skript ueberschreibt die Fit-Outputs der scaled_midpoint-LPA.
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(tidyLPA)
  library(here)
})

set.seed(20262301)

OVERWRITE_OUTPUTS <- TRUE

###############################################################################
## 0) PFADE
###############################################################################

DIR_DERIVED    <- here("data", "processed", "cses5", "derived")
PATH_IN        <- file.path(DIR_DERIVED,
                            "CSES5_20262301_operationalised_scaled_midpoint.rds")

DIR_TABLES_FIT <- here("outputs", "tables", "tidylpa_scaled_midpoint", "fit")
DIR_PLOTS_FIT  <- here("outputs", "plots",  "tidylpa_scaled_midpoint", "fit")

for (d in c(DIR_TABLES_FIT, DIR_PLOTS_FIT)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

if (OVERWRITE_OUTPUTS) {
  unlink(list.files(DIR_TABLES_FIT, full.names = TRUE), recursive = TRUE, force = TRUE)
  unlink(list.files(DIR_PLOTS_FIT,  full.names = TRUE), recursive = TRUE, force = TRUE)
}

###############################################################################
## 1) MODELL-BEZEICHNUNGEN
##    Intern: tidyLPA-Modellnummern (1, 2, 3, 6)
##    Extern: qualitative Bezeichnung der Varianz-/Kovarianzstruktur
##    Model 4 + 5 von mclust generell nicht unterstuetzt
###############################################################################

model_labels <- c(
  "1" = "Gleiche Varianzen / Keine Kovarianzen",
  "2" = "Freie Varianzen / Keine Kovarianzen",
  "3" = "Gleiche Varianzen / Gleiche Kovarianzen",
  "6" = "Freie Varianzen / Freie Kovarianzen"
)

# Langform fuer Konsolen-Output
model_labels_long <- c(
  "1" = "Gleiche Varianzen, keine Kovarianzen",
  "2" = "Freie Varianzen, keine Kovarianzen",
  "3" = "Gleiche Varianzen, gleiche Kovarianzen",
  "6" = "Freie Varianzen, freie Kovarianzen"
)

###############################################################################
## 2) LAENDERSPEZIFISCHE SCORE-VARIABLEN
###############################################################################

study_vars <- list(
  AUT_2017 = list(
    vars  = c("EXCL_score_scaled_midpoint",
              "Anti_Elitist_score_scaled_midpoint",
              "Minimal_PRG_score_scaled_midpoint"),
    short = c("EXCL", "AE", "MPRG")
  ),
  DEU_2021 = list(
    vars  = c("EXCL_score_scaled_midpoint",
              "POPU_score_scaled_midpoint",
              "PRG_score_scaled_midpoint"),
    short = c("EXCL", "POP", "PRG")
  ),
  GRC_2019 = list(
    vars  = c("EXCL_score_scaled_midpoint",
              "POPU_score_scaled_midpoint",
              "PRG_score_scaled_midpoint"),
    short = c("EXCL", "POP", "PRG")
  )
)

study_name_map <- c(
  AUT_2017 = "Österreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

###############################################################################
## 3) EINSTELLUNGEN
##
##    study_models: laenderspezifisch
##    Erlaubte Modelle in tidyLPA/mclust nach Diagnostik:
##    AUT_2017: 1, 3
##    DEU_2021/GRC_2019: 1, 2, 3, 6
##
##    Workflow bei Konvergenzfehler:
##    -> Fehlermeldung zeigt betroffene Modelle
##    -> Modell aus dem jeweiligen Land entfernen
##    -> Script erneut laufen lassen
###############################################################################

G_MAX <- 5L

study_models <- list(
  AUT_2017 = c(1, 3),       # Modelle 2 + 6 konvergieren in AUT nur fuer G = 1
  DEU_2021 = c(1, 2, 3, 6),
  GRC_2019 = c(1, 2, 3, 6)
)

###############################################################################
## 4) FARBPALETTE
###############################################################################

# Intern nach Modellnummer, extern nach Label
pal_models <- c(
  "Gleiche Varianzen / Keine Kovarianzen"    = "#2166AC",
  "Freie Varianzen / Keine Kovarianzen"      = "#D6604D",
  "Gleiche Varianzen / Gleiche Kovarianzen"  = "#4DAC26",
  "Freie Varianzen / Freie Kovarianzen"      = "#8B008B"
)

###############################################################################
## 5) HILFSFUNKTIONEN
###############################################################################

# Modellnummern -> qualitative Labels
label_models <- function(model_nums) {
  model_labels[as.character(model_nums)]
}

# Dynamische Palette fuer vorhandene Modelle
get_palette <- function(model_nums) {
  lbls <- label_models(model_nums)
  pal_models[lbls[lbls %in% names(pal_models)]]
}

# Fit-Tabelle mit qualitativen Labels anreichern
enrich_fit_tbl <- function(fit_tbl) {
  fit_tbl %>%
    mutate(
      model_label = factor(
        model_labels[as.character(Model)],
        levels = unname(model_labels)
      )
    )
}

# Konvergenz-Check: bricht pro Land ab
check_convergence <- function(warns, study, models) {

  convergence_warns <- warns[
    str_detect(
      warns,
      regex(paste0("could not estimate|",
                   "did not converge|",
                   "singular|",
                   "failed"),
            ignore_case = TRUE)
    )
  ]

  if (length(convergence_warns) == 0) return(invisible(TRUE))

  cat("\n")
  cat("============================================================\n")
  cat("FEHLER: Konvergenzprobleme in", study, ":\n\n")
  for (w in convergence_warns) cat("  ->", w, "\n")

  failed_nums <- str_extract_all(
    convergence_warns,
    "(?<=model )\\d+"
  ) %>%
    unlist() %>%
    as.integer() %>%
    unique() %>%
    sort()

  remaining <- setdiff(models, failed_nums)

  cat("\nLoesungsvorschlag:\n")
  if (length(failed_nums) > 0) {
    failed_lbls <- model_labels_long[
      as.character(failed_nums)
    ]
    cat("  Nicht-konvergierte Modelle:\n")
    for (i in seq_along(failed_nums)) {
      cat(sprintf("    -> %s\n",
                  failed_lbls[i]))
    }
    cat("  study_models[[\"", study, "\"]] <- c(",
        paste(remaining, collapse = ", "), ")\n",
        sep = "")
  } else {
    cat("  study_models fuer", study,
        "reduzieren und erneut laufen lassen.\n")
  }
  cat("============================================================\n")

  stop(
    paste0("Konvergenzprobleme in ", study,
           ". Siehe Konsolen-Output oben."),
    call. = FALSE
  )
}

# Fit-Tabelle extrahieren — bricht bei NA in BIC ab
extract_fit_tbl <- function(lpa_obj, study) {

  raw <- tryCatch(
    get_fit(lpa_obj),
    error = function(e) {
      stop(
        "get_fit() fehlgeschlagen fuer ", study,
        ":\n", e$message,
        call. = FALSE
      )
    }
  )

  raw <- raw[, nchar(names(raw)) > 0, drop = FALSE]
  fit <- as_tibble(raw) %>% arrange(Model, Classes)

  na_bic <- fit %>%
    filter(is.na(BIC)) %>%
    mutate(
      lbl = paste0(
        model_labels[as.character(Model)],
        " | G = ", Classes
      )
    )

  if (nrow(na_bic) > 0) {
    cat("\n")
    cat("============================================================\n")
    cat("FEHLER: NA in BIC fuer", study,
        "— stiller Konvergenzfehler:\n")
    for (x in na_bic$lbl) cat("  ->", x, "\n")

    failed_models <- unique(na_bic$Model)
    remaining     <- setdiff(
      study_models[[study]], failed_models
    )
    cat("\nLoesungsvorschlag:\n")
    cat("  study_models[[\"", study, "\"]] <- c(",
        paste(remaining, collapse = ", "), ")\n",
        sep = "")
    cat("============================================================\n")
    stop(
      paste0("NA in BIC fuer ", study,
             ". Siehe Konsolen-Output oben."),
      call. = FALSE
    )
  }

  fit
}

# BIC-Differenzen je Modell
compute_elbow <- function(fit_tbl) {
  fit_tbl %>%
    filter(!is.na(BIC)) %>%
    arrange(Model, Classes) %>%
    group_by(Model) %>%
    mutate(
      BIC_diff     = lag(BIC) - BIC,
      BIC_diff_pct = BIC_diff /
        max(BIC_diff, na.rm = TRUE) * 100
    ) %>%
    ungroup()
}

###############################################################################
## 6) VISUALISIERUNG
###############################################################################

# --- 6A: Fit-Indizes (4 Panels) ---
plot_fit_indices <- function(fit_tbl, study_label,
                             model_nums) {

  df <- enrich_fit_tbl(fit_tbl) %>%
    select(model_label, Classes,
           any_of(c("AIC", "BIC",
                    "SABIC", "Entropy"))) %>%
    mutate(Classes = as.integer(Classes)) %>%
    pivot_longer(cols      = -c(model_label, Classes),
                 names_to  = "index",
                 values_to = "value") %>%
    filter(!is.na(value)) %>%
    mutate(
      index = recode(index, "Entropy" = "Entropie"),
      index = factor(
        index,
        levels = c("BIC", "AIC", "SABIC", "Entropie")
      )
    )

  pal <- get_palette(model_nums)

  ggplot(df,
         aes(x        = Classes,
             y        = value,
             group    = model_label,
             color    = model_label,
             linetype = model_label)) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 2.2) +
    facet_wrap(~ index, scales = "free_y", ncol = 2) +
    scale_x_continuous(breaks = 1:G_MAX) +
    scale_color_manual(values = pal) +
    labs(
      title    = paste0(study_label,
                        " - Fit-Indizes (Schritt 1)"),
      subtitle = paste0(
        "G = 1:", G_MAX,
        " | niedrigere Werte bei BIC/AIC/SABIC = besser | ",
        "höhere Entropie = besser"),
      x        = "Anzahl der Klassen (G)",
      y        = "Wert",
      color    = "Varianzstruktur",
      linetype = "Varianzstruktur"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title       = element_text(face = "bold"),
      plot.subtitle    = element_text(size  = 9,
                                      color = "grey40"),
      strip.text       = element_text(face = "bold"),
      legend.position  = "bottom",
      legend.title     = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    ) +
    guides(color    = guide_legend(nrow = 2),
           linetype = guide_legend(nrow = 2))
}

# --- 6B: BIC-Differenzen ---
plot_bic_diff <- function(elbow_tbl, study_label,
                          model_nums) {

  df <- enrich_fit_tbl(elbow_tbl) %>%
    filter(!is.na(BIC_diff)) %>%
    mutate(
      transition = paste0("G=", Classes - 1,
                          "->", Classes),
      transition = factor(transition,
                          levels = unique(transition))
    )

  pal <- get_palette(model_nums)

  ggplot(df,
         aes(x     = transition,
             y     = BIC_diff,
             fill  = model_label,
             group = model_label)) +
    geom_col(position = "dodge", width = 0.65) +
    geom_text(
      aes(label = paste0(round(BIC_diff_pct, 0), "%")),
      position = position_dodge(width = 0.65),
      vjust    = -0.4,
      size     = 2.8,
      fontface = "bold"
    ) +
    scale_fill_manual(values = pal) +
    scale_y_continuous(
      expand = expansion(mult = c(0, 0.18))
    ) +
    labs(
      title    = paste0(study_label,
                        " - BIC-Verbesserung pro Schritt"),
      subtitle = paste0(
        "% = Anteil am größten BIC-Gewinn | ",
        "Elbow = deutlicher Rückgang des Zugewinns"),
      x    = "Übergang zwischen Klassenlösungen",
      y    = "BIC-Verbesserung",
      fill = "Varianzstruktur"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title       = element_text(face = "bold"),
      plot.subtitle    = element_text(size  = 9,
                                      color = "grey40"),
      legend.position  = "bottom",
      legend.title     = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    ) +
    guides(fill = guide_legend(nrow = 2))
}

# --- 6C: BIC-Kurve ---
plot_bic_curve <- function(fit_tbl, study_label,
                           model_nums) {

  df <- enrich_fit_tbl(fit_tbl) %>%
    filter(!is.na(BIC)) %>%
    mutate(Classes = as.integer(Classes))

  best <- df %>%
    group_by(model_label) %>%
    slice_min(BIC, n = 1, with_ties = FALSE) %>%
    ungroup()

  pal <- get_palette(model_nums)

  ggplot(df,
         aes(x     = Classes,
             y     = BIC,
             group = model_label,
             color = model_label)) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 2.2) +
    geom_point(data  = best,
               shape = 18, size = 5,
               inherit.aes = TRUE) +
    geom_label(
      data        = best,
      aes(label   = paste0("G=", Classes)),
      size        = 3,
      nudge_y     = diff(range(df$BIC)) * 0.06,
      show.legend = FALSE
    ) +
    scale_x_continuous(breaks = 1:G_MAX) +
    scale_color_manual(values = pal) +
    labs(
      title    = paste0(study_label, " - BIC-Kurve"),
      subtitle = paste0(
        "Raute = BIC-Minimum | ",
        "sichtbarer Knick als zusätzlicher Orientierungspunkt"),
      x     = "Anzahl der Klassen (G)",
      y     = "BIC",
      color = "Varianzstruktur"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title       = element_text(face = "bold"),
      plot.subtitle    = element_text(size  = 9,
                                      color = "grey40"),
      legend.position  = "bottom",
      legend.title     = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    ) +
    guides(color = guide_legend(nrow = 2))
}

# --- 6D: Entropy ---
plot_entropy <- function(fit_tbl, study_label,
                         model_nums) {

  df <- enrich_fit_tbl(fit_tbl) %>%
    filter(!is.na(Entropy), Classes > 1) %>%
    mutate(Classes = as.integer(Classes))

  pal <- get_palette(model_nums)

  ggplot(df,
         aes(x     = Classes,
             y     = Entropy,
             group = model_label,
             color = model_label)) +
    geom_hline(yintercept = 0.80,
               linetype   = "dashed",
               color      = "grey50") +
    geom_line(linewidth = 0.8) +
    geom_point(size = 2.2) +
    annotate("text",
             x     = max(df$Classes),
             y     = 0.80,
             label = "Schwelle = 0.80",
             hjust = 1,
             vjust = -0.5,
             size  = 3,
             color = "grey40") +
    scale_x_continuous(breaks = 2:G_MAX) +
    scale_y_continuous(
      limits = c(
        min(0.5,
            min(df$Entropy, na.rm = TRUE) - 0.05),
        1.0
      ),
      breaks = seq(0.5, 1.0, 0.1)
    ) +
    scale_color_manual(values = pal) +
    labs(
      title    = paste0(study_label,
                        " - Entropie nach Klassenzahl"),
      subtitle = "Gestrichelte Linie = empfohlene Schwelle von 0.80",
      x        = "Anzahl der Klassen (G)",
      y        = "Entropie",
      color    = "Varianzstruktur"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title       = element_text(face = "bold"),
      plot.subtitle    = element_text(size  = 9,
                                      color = "grey40"),
      legend.position  = "bottom",
      legend.title     = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    ) +
    guides(color = guide_legend(nrow = 2))
}

###############################################################################
## 7) DATEN LADEN + VALIDIERUNG
###############################################################################

if (!file.exists(PATH_IN)) {
  stop(
    "Operationalised RDS nicht gefunden: ", PATH_IN, "\n",
    "Bitte zuerst 02_D_operationalisation_build_scaled_midpoint_safe.R ausfuehren.",
    call. = FALSE
  )
}

df_full <- readRDS(PATH_IN)
stopifnot("election_study_id" %in% names(df_full))

target_studies <- names(study_vars)

cat("Alle Studien im Datensatz:\n")
print(table(df_full$election_study_id))

df_full <- df_full %>%
  filter(election_study_id %in% target_studies)

cat("\nNach Filter (operationalisierte Studien):\n")
print(table(df_full$election_study_id))

for (study in target_studies) {
  missing <- setdiff(study_vars[[study]]$vars,
                     names(df_full))
  if (length(missing) > 0) {
    stop(
      "Fehlende Variablen fuer ", study, ": ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
}

cat("\nLaenderspezifische Varianzstruktur-Modelle:\n")
for (s in target_studies) {
  lbls <- model_labels_long[
    as.character(study_models[[s]])
  ]
  cat(sprintf("  %s:\n", s))
  for (l in lbls) cat(sprintf("    - %s\n", l))
}
cat("\nAlle scaled_midpoint-Score-Variablen vorhanden. Starte LPA...\n")

###############################################################################
## 8) HAUPTSCHLEIFE
###############################################################################

fit_results  <- list()
all_fit_tbls <- list()

for (study in target_studies) {

  cat("\n============================================================\n")
  cat("Fit-Indizes:", study, "\n")
  cat("============================================================\n")

  cfg         <- study_vars[[study]]
  study_label <- study_name_map[study]
  models      <- study_models[[study]]

  dat_study <- df_full %>%
    filter(election_study_id == study) %>%
    select(respondent_id, all_of(cfg$vars)) %>%
    drop_na()

  X <- dat_study %>%
    select(all_of(cfg$vars)) %>%
    rename_with(~ cfg$short)

  n_cc <- nrow(X)
  cat("N (vollständige Fälle):", n_cc, "\n")
  cat("Varianzstruktur-Modelle:\n")
  for (m in models) {
    cat(sprintf("  - %s\n",
                model_labels_long[as.character(m)]))
  }
  cat("G_MAX:", G_MAX, "\n\n")

  # ----------------------------------------------------------
  # A) Modelle schaetzen
  # ----------------------------------------------------------
  cat("Schaetze Modelle...\n")

  warns   <- character(0)
  lpa_all <- withCallingHandlers(
    X %>%
      estimate_profiles(
        n_profiles = 1:G_MAX,
        models     = models
      ),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  check_convergence(warns, study, models)

  # ----------------------------------------------------------
  # B) Fit-Tabelle
  # ----------------------------------------------------------
  fit_tbl   <- extract_fit_tbl(lpa_all, study)
  elbow_tbl <- compute_elbow(fit_tbl)

  # ----------------------------------------------------------
  # C) Konsolen-Output
  # ----------------------------------------------------------
  cat("\n--- Fit-Indizes ---\n")

  fit_tbl_print <- fit_tbl %>%
    mutate(
      Varianzstruktur = model_labels[
        as.character(Model)
      ]
    ) %>%
    select(Varianzstruktur, Classes,
           any_of(c("AIC", "BIC",
                    "SABIC", "Entropy"))) %>%
    rename(
      Klassen = Classes,
      Entropie = Entropy
    ) %>%
    mutate(across(where(is.numeric),
                  ~ round(., 3)))

  print(fit_tbl_print, n = Inf)

  cat("\n--- BIC-Differenzen ---\n")

  elbow_print <- elbow_tbl %>%
    filter(!is.na(BIC_diff)) %>%
    mutate(
      Varianzstruktur = model_labels[
        as.character(Model)
      ]
    ) %>%
    select(Varianzstruktur, Classes,
           BIC, BIC_diff, BIC_diff_pct) %>%
    rename(
      Klassen = Classes,
      BIC_Differenz = BIC_diff,
      BIC_Differenz_Prozent = BIC_diff_pct
    ) %>%
    mutate(across(where(is.numeric),
                  ~ round(., 1)))

  print(elbow_print, n = Inf)

  cat("\n--- Elbow-Empfehlung (50%-Schwelle) ---\n")
  for (m in sort(unique(fit_tbl$Model))) {

    lbl      <- model_labels_long[as.character(m)]
    m_tbl    <- elbow_tbl %>%
      filter(Model == m, !is.na(BIC_diff))
    max_jump <- max(m_tbl$BIC_diff, na.rm = TRUE)

    elbow_g <- m_tbl %>%
      filter(BIC_diff < 0.50 * max_jump) %>%
      slice(1) %>%
      pull(Classes)

    best_g <- fit_tbl %>%
      filter(Model == m) %>%
      slice_min(BIC, n = 1,
                with_ties = FALSE) %>%
      pull(Classes)

    entropy_at_elbow <- if (length(elbow_g) > 0) {
      fit_tbl %>%
        filter(Model == m,
               Classes == elbow_g) %>%
        pull(Entropy) %>%
        round(3)
    } else NA

    cat(sprintf(
      paste0("  %s:\n",
             "    BIC-Minimum = G=%d | ",
             "Elbow (50%%) = G=%s | ",
             "Entropie am Elbow = %s\n"),
      lbl,
      best_g,
      ifelse(length(elbow_g) == 0, "-",
             as.character(elbow_g)),
      ifelse(is.na(entropy_at_elbow), "-",
             as.character(entropy_at_elbow))
    ))
  }

  cat("\n-> Eintragen in 03_B_lpa_multi_init_scaled_midpoint.R:\n")
  cat("  ", study,
      "= list(model = ?, classes = ?),\n")

  # ----------------------------------------------------------
  # D) Plots
  # ----------------------------------------------------------
  p_fit  <- plot_fit_indices(fit_tbl,  study_label,
                             models)
  p_diff <- plot_bic_diff(elbow_tbl,   study_label,
                          models)
  p_bic  <- plot_bic_curve(fit_tbl,    study_label,
                           models)
  p_ent  <- plot_entropy(fit_tbl,      study_label,
                         models)

  ggsave(
    file.path(DIR_PLOTS_FIT,
              paste0("fit_indices_", study, ".png")),
    p_fit,  width = 12, height = 8, dpi = 300
  )
  ggsave(
    file.path(DIR_PLOTS_FIT,
              paste0("bic_diff_",   study, ".png")),
    p_diff, width = 12, height = 6, dpi = 300
  )
  ggsave(
    file.path(DIR_PLOTS_FIT,
              paste0("bic_curve_",  study, ".png")),
    p_bic,  width = 10, height = 6, dpi = 300
  )
  ggsave(
    file.path(DIR_PLOTS_FIT,
              paste0("entropy_",    study, ".png")),
    p_ent,  width = 10, height = 6, dpi = 300
  )

  cat("\nPlots gespeichert fuer", study, "\n")

  # ----------------------------------------------------------
  # E) Tabellen + RDS speichern
  # ----------------------------------------------------------
  write_csv(
    fit_tbl %>%
      mutate(
        study              = study,
        n                  = n_cc,
        variance_structure = model_labels[
          as.character(Model)
        ]
      ) %>%
      select(study, n, variance_structure,
             Classes,
             any_of(c("AIC", "BIC",
                      "SABIC", "Entropy"))),
    file.path(DIR_TABLES_FIT,
              paste0("fit_indices_", study, ".csv"))
  )

  write_csv(
    elbow_tbl %>%
      filter(!is.na(BIC_diff)) %>%
      mutate(
        study              = study,
        n                  = n_cc,
        variance_structure = model_labels[
          as.character(Model)
        ]
      ) %>%
      select(study, n, variance_structure,
             Classes, BIC,
             BIC_diff, BIC_diff_pct),
    file.path(DIR_TABLES_FIT,
              paste0("bic_diff_",   study, ".csv"))
  )

  saveRDS(
    lpa_all,
    file.path(DIR_TABLES_FIT,
              paste0("lpa_all_",    study, ".rds"))
  )

  fit_results[[study]] <- list(
    fit_tbl   = fit_tbl,
    elbow_tbl = elbow_tbl,
    lpa_all   = lpa_all,
    n_cc      = n_cc
  )

  all_fit_tbls[[study]] <- fit_tbl %>%
    mutate(
      study              = study,
      n                  = n_cc,
      variance_structure = model_labels[
        as.character(Model)
      ]
    )
}

###############################################################################
## 9) KOMBINIERTE TABELLE ALLE LAENDER
###############################################################################

all_fit_combined <- bind_rows(all_fit_tbls) %>%
  select(study, n, variance_structure, Classes,
         any_of(c("AIC", "BIC", "SABIC", "Entropy"))) %>%
  mutate(across(where(is.numeric), ~ round(., 3)))

write_csv(
  all_fit_combined,
  file.path(DIR_TABLES_FIT,
            "fit_indices_ALL_studies.csv")
)

###############################################################################
## 10) FERTIG
###############################################################################

cat("\n============================================================\n")
cat("Fit-Index-Analyse abgeschlossen.\n\n")
cat("Tabellen: ", DIR_TABLES_FIT, "\n")
cat("Plots:    ", DIR_PLOTS_FIT,  "\n\n")
cat("Kombinierte Fit-Tabelle (alle Laender):\n")
print(all_fit_combined, n = Inf)
cat("\n")
cat("NAECHSTER SCHRITT:\n")
cat("  1) Fit-Plots und BIC-Differenzen inspizieren\n")
cat("  2) Loesung je Land auswaehlen\n")
cat("  3) In 03_B_lpa_multi_init_scaled_midpoint.R eintragen:\n")
for (s in target_studies) {
  cat("    ", s,
      "= list(model = ?, classes = ?),\n")
}
cat("============================================================\n")
# @ende

# 01.13  Länderlösungen aus wiederholten Starts auswählen ----
# @schritt 01.13
###############################################################################
## DISS_2026 — 03_B_lpa_multi_init_scaled_midpoint.R
## LPA Schritt 2a: finale Multi-Init-Schaetzung der LPA
##
## Varianzstruktur + Klassenanzahl: aus 03_A / 03_B2 bestimmt.
## Dieses Skript erzeugt die verbindlichen finalen LPA-Ergebnisse fuer alle
## Folgeanalysen. Die finale Loesung wird aus mehreren Schaetzlaeufen auf den
## Originaldaten ausgewaehlt und anschliessend als RDS, Schaetzwerttabelle und
## Assignment-Datei inklusive Posterior-Wahrscheinlichkeiten gespeichert.
##
## Input:  data/processed/cses5/derived/
##         CSES5_20262301_operationalised_scaled_midpoint.rds
## Output: outputs/models/tidylpa_scaled_midpoint/lpa_final_*.rds
##         outputs/tables/tidylpa_scaled_midpoint/final/
##
## Hinweis zur Operationalisierung:
## Die verwendeten Scores beruhen auf der itemweisen skalenmittigen
## Transformation. Fuenfstufige Items werden mit (x - 3) / 2 transformiert,
## vierstufige Items mit (x - 2.5) / 1.5. Die Konstruktwerte entstehen danach
## als Mittelwerte der transformierten Items.
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(tidyLPA)
  library(here)
})

set.seed(20262301)

###############################################################################
## 0) EINSTELLUNGEN UND PFADE
###############################################################################

OVERWRITE_OUTPUTS <- TRUE
N_MULTI_STARTS    <- 100L
BASE_SEED         <- 20262301L
MIN_CLASS_PCT_WARN <- 2.0

DIR_DERIVED <- here("data", "processed", "cses5", "derived")
PATH_IN <- file.path(
  DIR_DERIVED,
  "CSES5_20262301_operationalised_scaled_midpoint.rds"
)

DIR_TABLES_FIT <- here("outputs", "tables", "tidylpa_scaled_midpoint", "fit")
DIR_MODELS <- here("outputs", "models", "tidylpa_scaled_midpoint")
DIR_TABLES_FINAL <- here("outputs", "tables", "tidylpa_scaled_midpoint", "final")

for (d in c(DIR_MODELS, DIR_TABLES_FINAL)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

if (OVERWRITE_OUTPUTS) {
  unlink(file.path(DIR_MODELS, "lpa_final_*.rds"))
  unlink(file.path(DIR_TABLES_FINAL, "*.csv"))
}

###############################################################################
## 1) MODELL-BEZEICHNUNGEN UND GEWAEHLTE LOESUNGEN
###############################################################################

model_labels <- c(
  "1" = "Gleiche Varianzen / Keine Kovarianzen",
  "2" = "Freie Varianzen / Keine Kovarianzen",
  "3" = "Gleiche Varianzen / Gleiche Kovarianzen",
  "6" = "Freie Varianzen / Freie Kovarianzen"
)

model_labels_long <- c(
  "1" = "Gleiche Varianzen, keine Kovarianzen",
  "2" = "Freie Varianzen, keine Kovarianzen",
  "3" = "Gleiche Varianzen, gleiche Kovarianzen",
  "6" = "Freie Varianzen, freie Kovarianzen"
)

chosen_solution <- list(
  AUT_2017 = list(model = 3L, classes = 4L),
  DEU_2021 = list(model = 2L, classes = 3L),
  GRC_2019 = list(model = 2L, classes = 3L)
)

study_vars <- list(
  AUT_2017 = list(
    vars  = c("EXCL_score_scaled_midpoint",
              "Anti_Elitist_score_scaled_midpoint",
              "Minimal_PRG_score_scaled_midpoint"),
    short = c("EXCL", "AE", "MPRG")
  ),
  DEU_2021 = list(
    vars  = c("EXCL_score_scaled_midpoint",
              "POPU_score_scaled_midpoint",
              "PRG_score_scaled_midpoint"),
    short = c("EXCL", "POP", "PRG")
  ),
  GRC_2019 = list(
    vars  = c("EXCL_score_scaled_midpoint",
              "POPU_score_scaled_midpoint",
              "PRG_score_scaled_midpoint"),
    short = c("EXCL", "POP", "PRG")
  )
)

study_name_map <- c(
  AUT_2017 = "Österreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

###############################################################################
## 2) HILFSFUNKTIONEN
###############################################################################

suggest_class_labels <- function(means_df, short_names) {
  labels <- apply(means_df, 1, function(row) {
    ranked  <- order(row, decreasing = TRUE)
    hi      <- short_names[ranked[1]]
    lo      <- short_names[ranked[length(ranked)]]
    mid_idx <- ranked[2]
    mid_dir <- ifelse(row[mid_idx] >= 0, "mid+", "mid-")
    paste0(hi, "-high / ", short_names[mid_idx], "-", mid_dir, " / ", lo, "-low")
  })
  dupes <- duplicated(labels) | duplicated(labels, fromLast = TRUE)
  if (any(dupes)) labels[dupes] <- paste0(labels[dupes], " (", which(dupes), ")")
  labels
}

relevant_warnings <- function(warns) {
  warns[
    str_detect(
      warns,
      regex("could not estimate|did not converge|singular|failed", ignore_case = TRUE)
    )
  ]
}

extract_fit_safe <- function(mod) {
  fit <- tryCatch(get_fit(mod), error = function(e) tibble())
  if (nrow(fit) == 0) {
    return(tibble(AIC = NA_real_, BIC = NA_real_, SABIC = NA_real_, Entropy = NA_real_))
  }

  fit <- fit %>% as_tibble() %>% slice(1)

  get_num <- function(dat, nm) {
    if (nm %in% names(dat)) {
      suppressWarnings(as.numeric(dat[[nm]][1]))
    } else {
      NA_real_
    }
  }

  tibble(
    AIC = get_num(fit, "AIC"),
    BIC = get_num(fit, "BIC"),
    SABIC = get_num(fit, "SABIC"),
    Entropy = get_num(fit, "Entropy")
  )
}

extract_means <- function(mod, short_names, K) {
  means_raw <- get_estimates(mod) %>%
    filter(Category == "Means") %>%
    select(Parameter, Class, Estimate) %>%
    pivot_wider(names_from = Parameter, values_from = Estimate) %>%
    arrange(Class)

  means_df <- means_raw %>% select(-Class) %>% as.data.frame()
  rownames(means_df) <- as.character(seq_len(K))
  colnames(means_df) <- short_names
  means_df
}

run_lpa_once <- function(X, sol, seed) {
  set.seed(seed)
  warns <- character(0)
  t_start <- proc.time()

  mod <- withCallingHandlers(
    X %>% estimate_profiles(n_profiles = sol$classes, models = sol$model),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  elapsed <- as.numeric((proc.time() - t_start)["elapsed"])
  list(model = mod, warnings = warns, elapsed = elapsed)
}

posterior_cols <- function(pred_tbl, K) {
  cprob <- pred_tbl %>%
    select(starts_with("CPROB"))

  if (ncol(cprob) != K) {
    warning("Anzahl der CPROB-Spalten weicht von K ab: ", ncol(cprob), " vs. ", K)
  }

  cprob %>%
    rename_with(~ paste0("posterior_class_", str_extract(.x, "\\d+"))) %>%
    mutate(across(everything(), ~ round(.x, 4)))
}

###############################################################################
## 3) DATEN LADEN
###############################################################################

if (!file.exists(PATH_IN)) stop("RDS nicht gefunden: ", PATH_IN, call. = FALSE)

df_full <- readRDS(PATH_IN) %>%
  filter(election_study_id %in% names(chosen_solution))

cat("Stichprobengroessen:\n")
print(table(df_full$election_study_id))
cat("\nMulti-Init-Laeufe je finaler Loesung:", N_MULTI_STARTS, "\n")

###############################################################################
## 4) HAUPTSCHLEIFE
###############################################################################

all_multi_init_summary <- list()

for (study in names(chosen_solution)) {

  cat("\n============================================================\n")
  cat("Finale Multi-Init-LPA:", study, "\n")
  cat("============================================================\n")

  cfg <- study_vars[[study]]
  sol <- chosen_solution[[study]]
  K <- sol$classes
  var_lbl <- model_labels_long[as.character(sol$model)]

  dat_study <- df_full %>%
    filter(election_study_id == study) %>%
    select(respondent_id, all_of(cfg$vars)) %>%
    drop_na()

  X <- dat_study %>%
    select(all_of(cfg$vars)) %>%
    rename_with(~ cfg$short)

  n_cc <- nrow(X)

  cat("Modell: ", var_lbl, "\n", sep = "")
  cat("Klassen:", K, "\n")
  cat("N vollstaendige Faelle:", n_cc, "\n\n")

  run_rows <- list()
  model_objects <- list()

  for (i in seq_len(N_MULTI_STARTS)) {
    seed_i <- BASE_SEED + i - 1L
    cat(sprintf("  Lauf %03d/%03d | seed=%d\n", i, N_MULTI_STARTS, seed_i))

    result <- tryCatch(
      run_lpa_once(X, sol, seed_i),
      error = function(e) e
    )

    if (inherits(result, "error")) {
      run_rows[[i]] <- tibble(
        study = study,
        study_label = study_name_map[study],
        run_id = i,
        seed = seed_i,
        model = sol$model,
        variance_structure = model_labels[as.character(sol$model)],
        classes_total = K,
        n_complete = n_cc,
        success = FALSE,
        converged = FALSE,
        warning_count = NA_integer_,
        warning_text = conditionMessage(result),
        elapsed_sec = NA_real_,
        min_class_pct = NA_real_,
        n_classes_nonempty = NA_integer_,
        AIC = NA_real_, BIC = NA_real_, SABIC = NA_real_, Entropy = NA_real_
      )
      next
    }

    mod <- result$model
    pred_tbl <- get_data(mod) %>% as_tibble()
    class_assign <- pred_tbl$Class
    class_counts <- table(factor(class_assign, levels = seq_len(K)))
    min_pct <- min(as.numeric(class_counts) / n_cc * 100)
    n_nonempty <- sum(class_counts > 0)
    rel_warns <- relevant_warnings(result$warnings)
    fit_row <- extract_fit_safe(mod)

    run_rows[[i]] <- tibble(
      study = study,
      study_label = study_name_map[study],
      run_id = i,
      seed = seed_i,
      model = sol$model,
      variance_structure = model_labels[as.character(sol$model)],
      classes_total = K,
      n_complete = n_cc,
      success = TRUE,
      converged = length(rel_warns) == 0,
      warning_count = length(result$warnings),
      warning_text = paste(unique(result$warnings), collapse = " | "),
      elapsed_sec = result$elapsed,
      min_class_pct = min_pct,
      n_classes_nonempty = n_nonempty
    ) %>% bind_cols(fit_row)

    model_objects[[as.character(i)]] <- mod
  }

  runs_tbl <- bind_rows(run_rows) %>%
    mutate(
      acceptable = success & converged & n_classes_nonempty == K & min_class_pct >= MIN_CLASS_PCT_WARN,
      selection_rank = case_when(
        acceptable ~ 1L,
        success & converged & n_classes_nonempty == K ~ 2L,
        success ~ 3L,
        TRUE ~ 4L
      )
    ) %>%
    arrange(selection_rank, BIC, AIC, desc(Entropy), run_id)

  write_csv(
    runs_tbl,
    file.path(DIR_TABLES_FINAL, paste0("lpa_multi_init_runs_", study, ".csv"))
  )

  selected_run <- runs_tbl %>% slice(1)
  selected_id <- as.character(selected_run$run_id)
  mod_best <- model_objects[[selected_id]]

  if (is.null(mod_best)) {
    stop("Keine schaetzbare LPA-Loesung fuer ", study, ".", call. = FALSE)
  }

  cat("\nAusgewaehlter Lauf:\n")
  print(selected_run %>% select(run_id, seed, BIC, AIC, SABIC, Entropy, min_class_pct, converged, warning_count))

  pred_tbl <- get_data(mod_best) %>% as_tibble()
  class_assign <- pred_tbl$Class
  posterior_tbl <- posterior_cols(pred_tbl, K)
  posterior_max <- posterior_tbl %>% apply(1, max)

  means_df <- extract_means(mod_best, cfg$short, K)
  class_counts <- table(factor(class_assign, levels = seq_len(K)))
  class_tbl <- tibble(
    class_num = as.character(seq_len(K)),
    n = as.integer(class_counts),
    pct = round(as.numeric(class_counts) / n_cc * 100, 1)
  )
  avg_posterior <- as.numeric(tapply(posterior_max, class_assign, mean))

  fit_selected <- extract_fit_safe(mod_best)

  estimates_tbl <- tibble(
    study = study,
    study_label = study_name_map[study],
    selected_run_id = selected_run$run_id,
    selected_seed = selected_run$seed,
    variance_structure = var_lbl,
    model = sol$model,
    classes_total = K,
    n_complete = n_cc
  ) %>%
    bind_cols(class_tbl %>% mutate(avg_posterior = round(avg_posterior, 3))) %>%
    bind_cols(as_tibble(round(means_df, 3))) %>%
    bind_cols(fit_selected %>% mutate(across(everything(), ~ round(.x, 3))))

  write_csv(
    estimates_tbl,
    file.path(DIR_TABLES_FINAL, paste0("lpa_estimates_", study, ".csv"))
  )

  assignment_tbl <- dat_study %>%
    mutate(
      lpa_class = as.integer(class_assign),
      lpa_posterior = round(posterior_max, 4)
    ) %>%
    bind_cols(posterior_tbl)

  write_csv(
    assignment_tbl,
    file.path(DIR_TABLES_FINAL, paste0("lpa_assignment_", study, ".csv"))
  )

  saveRDS(
    mod_best,
    file.path(DIR_MODELS, paste0("lpa_final_", study, ".rds"))
  )

  summary_tbl <- runs_tbl %>%
    summarise(
      study = first(study),
      study_label = first(study_label),
      model = first(model),
      variance_structure = first(variance_structure),
      classes_total = first(classes_total),
      n_complete = first(n_complete),
      n_runs = n(),
      n_success = sum(success, na.rm = TRUE),
      n_converged = sum(converged, na.rm = TRUE),
      n_acceptable = sum(acceptable, na.rm = TRUE),
      selected_run_id = selected_run$run_id,
      selected_seed = selected_run$seed,
      selected_BIC = selected_run$BIC,
      selected_AIC = selected_run$AIC,
      selected_SABIC = selected_run$SABIC,
      selected_Entropy = selected_run$Entropy,
      selected_min_class_pct = selected_run$min_class_pct,
      unique_BIC_values = n_distinct(round(BIC[success], 6), na.rm = TRUE)
    )

  write_csv(
    summary_tbl,
    file.path(DIR_TABLES_FINAL, paste0("lpa_multi_init_summary_", study, ".csv"))
  )

  all_multi_init_summary[[study]] <- summary_tbl

  cat("\nMittelwerte je Klasse (skalenmittig transformierte Scores):\n")
  print(round(means_df, 3))

  cat("\nKlassengroessen + Posterior:\n")
  print(class_tbl %>% mutate(avg_posterior = round(avg_posterior, 3)))

  suggested <- suggest_class_labels(means_df, cfg$short)
  names(suggested) <- as.character(seq_len(K))

  cat("\n-> Vorschlag fuer class_labels:\n")
  cat(study, "= c(\n", sep = "")
  for (k in names(suggested)) {
    comma <- ifelse(k != names(suggested)[length(suggested)], ",", "")
    cat(sprintf('  "%s" = "%s"%s\n', k, suggested[k], comma))
  }
  cat("),\n")

  cat("\nGespeichert:\n")
  cat("  -> ", file.path(DIR_MODELS, paste0("lpa_final_", study, ".rds")), "\n", sep = "")
  cat("  -> ", file.path(DIR_TABLES_FINAL, paste0("lpa_assignment_", study, ".csv")), "\n", sep = "")
  cat("  -> ", file.path(DIR_TABLES_FINAL, paste0("lpa_estimates_", study, ".csv")), "\n", sep = "")
  cat("  -> ", file.path(DIR_TABLES_FINAL, paste0("lpa_multi_init_runs_", study, ".csv")), "\n", sep = "")
}

bind_rows(all_multi_init_summary) %>%
  write_csv(file.path(DIR_TABLES_FINAL, "lpa_multi_init_summary_all.csv"))

cat("\n============================================================\n")
cat("Finale Multi-Init-Schaetzung abgeschlossen.\n")
cat("Die Assignment-Dateien enthalten lpa_class, lpa_posterior und posterior_class_*.\n")
cat("Naechster Schritt: 03_B1 Stabilitaetspruefung und danach 03_C Plots/Tabellen.\n")
cat("============================================================\n")
# @ende

# lpa-archiv  Ursprüngliche Profilzuordnungen aus dem Archiv wiederherstellen ----
# @schritt lpa-archiv
# RQ3 mit den archivierten Messmodellen vorbereiten. 04_A liest die drei
# hier erzeugten Tabellen im ursprünglichen Format von 03_B.
# Aufruf aus dem Arbeitsverzeichnis des Pakets: python3 replikation.py schritt lpa-archiv

studies <- c("AUT_2017", "DEU_2021", "GRC_2019")
references <- read.delim("modelle/referenzwerte.tsv")
expected_hashes <- setNames(references$bundle_sha256, references$study)
bundle_dir <- file.path("outputs", "diagnostics", "twostep_readiness_scaled_midpoint", "measurement_bundles")
target_dir <- file.path("outputs", "tables", "tidylpa_scaled_midpoint", "final")
bundles <- file.path(bundle_dir, paste0("twostep_measurement_bundle_", studies, ".rds"))
targets <- file.path(target_dir, paste0("lpa_assignment_", studies, ".csv"))

stopifnot(all(file.exists(bundles)))
bundle_hashes <- vapply(bundles, function(f) {
  digest::digest(readRDS(f), algo = "sha256", serializeVersion = 2L)
}, character(1))
stopifnot(all(unname(bundle_hashes) == unname(expected_hashes[studies])))
dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)
fit_dir <- file.path("outputs", "models", "tidylpa_scaled_midpoint")
dir.create(fit_dir, recursive = TRUE, showWarnings = FALSE)
fit_paths <- file.path("referenz", "lpa", paste0("lpa_final_", studies, ".rds"))
summary_path <- file.path("referenz", "lpa", "lpa_multi_init_summary_all.csv")
stopifnot(all(file.copy(fit_paths, fit_dir, overwrite = TRUE)),
          all(tools::sha256sum(fit_paths) == unname(tools::sha256sum(file.path(fit_dir, basename(fit_paths))))),
          file.copy(summary_path, target_dir, overwrite = TRUE))


write_assignments <- function() {
  temporary <- vapply(studies, function(study) tempfile(study, tmpdir = target_dir), character(1))
  on.exit(unlink(temporary), add = TRUE)
  for (i in seq_along(studies)) {
    model <- readRDS(bundles[i])
    ids <- model$respondent_ids_step1
    posterior <- model$posterior_step1
    stopifnot(identical(model$study, studies[i]), !anyNA(ids), !anyDuplicated(ids),
              nrow(posterior) == length(ids), ncol(posterior) == model$classes,
              all(abs(rowSums(posterior) - 1) < 1e-8),
              identical(max.col(posterior, ties.method = "first"), model$classification_step1))
    indicators <- as.data.frame(model$measurement_data_step1)
    names(indicators) <- model$indicator_vars_analysis
    saved_probabilities <- as.data.frame(round(posterior, 4))
    names(saved_probabilities) <- paste0("posterior_class_", seq_len(model$classes))
    assignment <- data.frame(
      respondent_id = ids, indicators, lpa_class = model$classification_step1,
      lpa_posterior = round(apply(posterior, 1, max), 4), saved_probabilities
    )
    readr::write_csv(assignment, temporary[i])
  }
  existing <- file.exists(targets)
  if (any(existing) && any(tools::sha256sum(targets[existing]) != tools::sha256sum(temporary[existing]))) {
    stop("Im Zielordner liegen abweichende Zuordnungen. Bitte die Referenzroute in einem eigenen Arbeitsverzeichnis starten.")
  }
  if (any(!existing)) {
    stopifnot(all(file.rename(temporary[!existing], targets[!existing])))
  }
  message("Die drei ursprünglichen Zuordnungstabellen stehen für 04_A bereit.")
}
write_assignments()
# @ende

# 01.14  Stabilität der Lösungen prüfen ----
# @schritt 01.14
source(if (file.exists("analysis/_activate_manuscript_exports.R")) "analysis/_activate_manuscript_exports.R" else "_activate_manuscript_exports.R")

###############################################################################
## DISS_2026 — 03_B1_lpa_stability_scaled_midpoint.R
## LPA Stabilitaetspruefung fuer scaled-midpoint Operationalisierung
##
## Zweck:
##   Prueft, ob die in 03_B gewaehlten finalen LPA-Loesungen stabil bleiben,
##   wenn dieselbe Modell-Klassen-Kombination mehrfach geschaetzt wird.
##
## Wichtig:
##   tidyLPA/mclust fuehrt keine Mplus-artige Multi-Start-Diagnostik aus.
##   Diese Datei prueft deshalb zwei praktische Stabilitaetsaspekte:
##     1) Seed-Stabilitaet ohne Datenveraenderung
##     2) Jitter-Stabilitaet mit minimal gestoerten Scores
##
## Output:
##   outputs/tables/tidylpa_scaled_midpoint/stability/
##   outputs/plots/tidylpa_scaled_midpoint/stability/
##
## Dieses Skript ueberschreibt nur die Stabilitaetsoutputs. Die finalen
## 03_B-Outputs bleiben unveraendert.
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(tidyLPA)
  library(mclust)
  library(here)
})

set.seed(20262301)

OVERWRITE_OUTPUTS <- TRUE

###############################################################################
## 0) EINSTELLUNGEN
###############################################################################

## Falls die Pruefung schneller laufen soll, diese Werte reduzieren.
N_REPS_SEED_ONLY <- 20L
N_REPS_JITTER    <- 50L
JITTER_SD        <- 0.01

BASE_SEED <- 20262301L

###############################################################################
## 1) PFADE
###############################################################################

DIR_DERIVED <- here("data", "processed", "cses5", "derived")
PATH_IN <- file.path(
  DIR_DERIVED,
  "CSES5_20262301_operationalised_scaled_midpoint.rds"
)

DIR_MODELS <- here("outputs", "models", "tidylpa_scaled_midpoint")
DIR_FINAL  <- here("outputs", "tables", "tidylpa_scaled_midpoint", "final")

DIR_TABLES <- here("outputs", "tables",
                   "tidylpa_scaled_midpoint", "stability")
DIR_PLOTS  <- here("outputs", "plots",
                   "tidylpa_scaled_midpoint", "stability")

for (d in c(DIR_TABLES, DIR_PLOTS)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

if (OVERWRITE_OUTPUTS) {
  unlink(list.files(DIR_TABLES, full.names = TRUE), recursive = TRUE, force = TRUE)
  unlink(list.files(DIR_PLOTS,  full.names = TRUE), recursive = TRUE, force = TRUE)
}

###############################################################################
## 2) MODELL- UND VARIABLENDEFINITIONEN
###############################################################################

chosen_solution <- list(
  AUT_2017 = list(model = 3, classes = 4),
  DEU_2021 = list(model = 2, classes = 3),
  GRC_2019 = list(model = 2, classes = 3)
)

study_vars <- list(
  AUT_2017 = list(
    vars  = c("EXCL_score_scaled_midpoint",
              "Anti_Elitist_score_scaled_midpoint",
              "Minimal_PRG_score_scaled_midpoint"),
    short = c("EXCL", "AE", "MPRG")
  ),
  DEU_2021 = list(
    vars  = c("EXCL_score_scaled_midpoint",
              "POPU_score_scaled_midpoint",
              "PRG_score_scaled_midpoint"),
    short = c("EXCL", "POP", "PRG")
  ),
  GRC_2019 = list(
    vars  = c("EXCL_score_scaled_midpoint",
              "POPU_score_scaled_midpoint",
              "PRG_score_scaled_midpoint"),
    short = c("EXCL", "POP", "PRG")
  )
)

study_labels <- c(
  AUT_2017 = "Österreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

model_labels <- c(
  "1" = "Gleiche Varianzen / Keine Kovarianzen",
  "2" = "Freie Varianzen / Keine Kovarianzen",
  "3" = "Gleiche Varianzen / Gleiche Kovarianzen",
  "6" = "Freie Varianzen / Freie Kovarianzen"
)

###############################################################################
## 3) HILFSFUNKTIONEN
###############################################################################

make_scenarios <- function() {
  bind_rows(
    tibble(
      scenario = "seed_only",
      scenario_label = "Seed-Pruefung",
      rep_id = seq_len(N_REPS_SEED_ONLY),
      jitter_sd = 0
    ),
    tibble(
      scenario = "jitter",
      scenario_label = paste0("Jitter-Pruefung (SD = ", JITTER_SD, ")"),
      rep_id = seq_len(N_REPS_JITTER),
      jitter_sd = JITTER_SD
    )
  ) %>%
    mutate(seed = BASE_SEED + row_number())
}

extract_means <- function(mod, short_names, classes_total) {
  get_estimates(mod) %>%
    filter(Category == "Means") %>%
    select(Parameter, Class, Estimate) %>%
    pivot_wider(names_from = Parameter,
                values_from = Estimate) %>%
    arrange(Class) %>%
    select(-Class) %>%
    as.matrix() %>%
    `colnames<-`(short_names) %>%
    `rownames<-`(as.character(seq_len(classes_total)))
}

extract_fit <- function(mod) {
  fit <- suppressWarnings(get_fit(mod))

  tibble(
    AIC = pick_fit_value(fit, "AIC"),
    BIC = pick_fit_value(fit, "BIC"),
    SABIC = pick_fit_value(fit, "SABIC"),
    Entropy = pick_fit_value(fit, "Entropy")
  )
}

pick_fit_value <- function(fit, name) {
  if (name %in% names(fit)) {
    return(as.numeric(fit[[name]][1]))
  }
  if (tolower(name) %in% names(fit)) {
    return(as.numeric(fit[[tolower(name)]][1]))
  }
  NA_real_
}

all_permutations <- function(x) {
  if (length(x) == 1) {
    return(matrix(x, nrow = 1))
  }
  do.call(
    rbind,
    lapply(seq_along(x), function(i) {
      cbind(x[i], all_permutations(x[-i]))
    })
  )
}

match_classes_by_means <- function(ref_means, rep_means) {
  k <- nrow(ref_means)
  perms <- all_permutations(seq_len(k))

  losses <- apply(perms, 1, function(p) {
    sum((ref_means - rep_means[p, , drop = FALSE])^2)
  })

  best <- perms[which.min(losses), ]

  tibble(
    rep_class = as.integer(best),
    ref_class = seq_len(k),
    distance = sqrt(rowSums(
      (ref_means - rep_means[best, , drop = FALSE])^2
    ))
  )
}

run_lpa_once <- function(X, sol, seed, jitter_sd) {
  set.seed(seed)

  X_run <- X
  if (jitter_sd > 0) {
    X_run <- X_run %>%
      mutate(across(
        everything(),
        ~ .x + rnorm(length(.x), mean = 0, sd = jitter_sd)
      ))
  }

  warns <- character(0)

  mod <- withCallingHandlers(
    X_run %>%
      estimate_profiles(
        n_profiles = sol$classes,
        models = sol$model
      ),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  list(
    model = mod,
    warnings = warns
  )
}

###############################################################################
## 4) DATEN LADEN
###############################################################################

if (!file.exists(PATH_IN)) {
  stop("Input-RDS nicht gefunden: ", PATH_IN, call. = FALSE)
}

df_full <- readRDS(PATH_IN) %>%
  filter(election_study_id %in% names(chosen_solution))

###############################################################################
## 5) STABILITAETSPRUEFUNG
###############################################################################

scenario_tbl <- make_scenarios()

all_runs <- list()
all_means <- list()
all_class_sizes <- list()
all_matches <- list()

for (study in names(chosen_solution)) {

  cat("\n")
  cat("============================================================\n")
  cat("Stabilitaetspruefung:", study, "\n")
  cat("============================================================\n")

  cfg <- study_vars[[study]]
  sol <- chosen_solution[[study]]
  k <- sol$classes

  dat_study <- df_full %>%
    filter(election_study_id == study) %>%
    select(respondent_id, all_of(cfg$vars)) %>%
    drop_na()

  X <- dat_study %>%
    select(all_of(cfg$vars)) %>%
    rename_with(~ cfg$short)

  n_cc <- nrow(X)

  ref_assign_path <- file.path(
    DIR_FINAL,
    paste0("lpa_assignment_", study, ".csv")
  )
  ref_model_path <- file.path(
    DIR_MODELS,
    paste0("lpa_final_", study, ".rds")
  )

  if (!file.exists(ref_assign_path)) {
    stop("Referenz-Assignment nicht gefunden: ",
         ref_assign_path, call. = FALSE)
  }
  if (!file.exists(ref_model_path)) {
    stop("Referenzmodell nicht gefunden: ",
         ref_model_path, call. = FALSE)
  }

  ref_assign <- read_csv(ref_assign_path,
                         show_col_types = FALSE) %>%
    pull(lpa_class)

  ref_mod <- readRDS(ref_model_path)
  ref_means <- extract_means(ref_mod, cfg$short, k)

  cat("Referenzloesung:\n")
  cat("  Modell: ", model_labels[as.character(sol$model)], "\n", sep = "")
  cat("  Klassen:", k, "\n")
  cat("  N:      ", n_cc, "\n")
  cat("  Replikationen:",
      nrow(scenario_tbl), "\n\n")

  for (i in seq_len(nrow(scenario_tbl))) {
    sc <- scenario_tbl[i, ]

    cat(sprintf(
      "  [%s] %03d/%03d | seed=%d | jitter_sd=%.3f\n",
      study, i, nrow(scenario_tbl), sc$seed, sc$jitter_sd
    ))

    result <- tryCatch(
      run_lpa_once(
        X = X,
        sol = sol,
        seed = sc$seed,
        jitter_sd = sc$jitter_sd
      ),
      error = function(e) e
    )

    run_key <- paste(study, sc$scenario, sc$rep_id, sep = "_")

    if (inherits(result, "error")) {
      all_runs[[run_key]] <- tibble(
        study = study,
        study_label = study_labels[study],
        scenario = sc$scenario,
        scenario_label = sc$scenario_label,
        rep_id = sc$rep_id,
        seed = sc$seed,
        jitter_sd = sc$jitter_sd,
        model = sol$model,
        variance_structure = model_labels[as.character(sol$model)],
        classes_total = k,
        n_complete = n_cc,
        converged = FALSE,
        warning_count = NA_integer_,
        warning_text = conditionMessage(result),
        ARI = NA_real_,
        mean_class_distance = NA_real_,
        max_class_distance = NA_real_,
        AIC = NA_real_,
        BIC = NA_real_,
        SABIC = NA_real_,
        Entropy = NA_real_
      )
      next
    }

    mod <- result$model
    pred_tbl <- get_data(mod) %>%
      as_tibble()

    class_assign <- pred_tbl$Class
    rep_means <- extract_means(mod, cfg$short, k)
    class_match <- match_classes_by_means(ref_means, rep_means)

    class_map <- setNames(class_match$ref_class,
                          class_match$rep_class)
    aligned_class <- as.integer(class_map[as.character(class_assign)])

    ari <- adjustedRandIndex(ref_assign, aligned_class)

    fit_row <- extract_fit(mod)

    relevant_warns <- result$warnings[
      str_detect(
        result$warnings,
        regex(
          paste0("could not estimate|did not converge|singular"),
          ignore_case = TRUE
        )
      )
    ]

    all_runs[[run_key]] <- tibble(
      study = study,
      study_label = study_labels[study],
      scenario = sc$scenario,
      scenario_label = sc$scenario_label,
      rep_id = sc$rep_id,
      seed = sc$seed,
      jitter_sd = sc$jitter_sd,
      model = sol$model,
      variance_structure = model_labels[as.character(sol$model)],
      classes_total = k,
      n_complete = n_cc,
      converged = length(relevant_warns) == 0,
      warning_count = length(result$warnings),
      warning_text = paste(unique(result$warnings),
                           collapse = " | "),
      ARI = ari,
      mean_class_distance = mean(class_match$distance),
      max_class_distance = max(class_match$distance)
    ) %>%
      bind_cols(fit_row)

    means_aligned <- rep_means[class_match$rep_class, ,
                               drop = FALSE]
    rownames(means_aligned) <- as.character(class_match$ref_class)

    all_means[[run_key]] <- as_tibble(
      means_aligned,
      rownames = "ref_class"
    ) %>%
      pivot_longer(
        cols = all_of(cfg$short),
        names_to = "construct",
        values_to = "estimate"
      ) %>%
      mutate(
        study = study,
        study_label = study_labels[study],
        scenario = sc$scenario,
        scenario_label = sc$scenario_label,
        rep_id = sc$rep_id,
        seed = sc$seed,
        ref_class = as.integer(ref_class)
      ) %>%
      relocate(study, study_label, scenario, scenario_label,
               rep_id, seed, ref_class, construct)

    all_class_sizes[[run_key]] <- tibble(
      rep_class = class_assign
    ) %>%
      mutate(ref_class = as.integer(
        class_map[as.character(rep_class)]
      )) %>%
      dplyr::count(ref_class, name = "n") %>%
      complete(ref_class = seq_len(k),
               fill = list(n = 0L)) %>%
      mutate(
        pct = round(n / n_cc * 100, 1),
        study = study,
        study_label = study_labels[study],
        scenario = sc$scenario,
        scenario_label = sc$scenario_label,
        rep_id = sc$rep_id,
        seed = sc$seed
      ) %>%
      relocate(study, study_label, scenario, scenario_label,
               rep_id, seed, ref_class)

    all_matches[[run_key]] <- class_match %>%
      mutate(
        study = study,
        study_label = study_labels[study],
        scenario = sc$scenario,
        scenario_label = sc$scenario_label,
        rep_id = sc$rep_id,
        seed = sc$seed
      ) %>%
      relocate(study, study_label, scenario, scenario_label,
               rep_id, seed)
  }
}

###############################################################################
## 6) OUTPUT-TABELLEN
###############################################################################

run_tbl <- bind_rows(all_runs)
means_tbl <- bind_rows(all_means)
size_tbl <- bind_rows(all_class_sizes)
match_tbl <- bind_rows(all_matches)

summary_tbl <- run_tbl %>%
  group_by(study, study_label, scenario, scenario_label) %>%
  summarise(
    n_runs = n(),
    n_converged = sum(converged, na.rm = TRUE),
    pct_converged = round(n_converged / n_runs * 100, 1),
    ARI_mean = round(mean(ARI, na.rm = TRUE), 3),
    ARI_min = round(min(ARI, na.rm = TRUE), 3),
    ARI_max = round(max(ARI, na.rm = TRUE), 3),
    mean_class_distance = round(
      mean(mean_class_distance, na.rm = TRUE), 3
    ),
    max_class_distance = round(
      max(max_class_distance, na.rm = TRUE), 3
    ),
    BIC_mean = round(mean(BIC, na.rm = TRUE), 1),
    Entropy_mean = round(mean(Entropy, na.rm = TRUE), 3),
    .groups = "drop"
  )

write_csv(run_tbl, file.path(DIR_TABLES, "lpa_stability_runs.csv"))
write_csv(means_tbl, file.path(DIR_TABLES, "lpa_stability_means_long.csv"))
write_csv(size_tbl, file.path(DIR_TABLES, "lpa_stability_class_sizes.csv"))
write_csv(match_tbl, file.path(DIR_TABLES, "lpa_stability_class_matching.csv"))
write_csv(summary_tbl, file.path(DIR_TABLES, "lpa_stability_summary.csv"))

###############################################################################
## 7) PLOTS
###############################################################################

theme_stability <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      plot.subtitle = element_text(size = 11, color = "grey35"),
      plot.caption = element_text(size = 10, color = "grey35",
                                  hjust = 0),
      strip.text = element_text(face = "bold"),
      panel.grid.minor = element_blank(),
      legend.position = "bottom"
    )
}

p_ari <- run_tbl %>%
  filter(converged) %>%
  ggplot(aes(x = scenario_label, y = ARI, color = scenario_label)) +
  geom_boxplot(width = 0.55, outlier.alpha = 0.5) +
  geom_jitter(width = 0.08, alpha = 0.35, size = 1.2) +
  facet_wrap(~ study_label, nrow = 1) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(
    title = "Stabilitaet der LPA-Klassenzuordnung",
    subtitle = "Adjusted Rand Index gegenueber der finalen Referenzloesung",
    x = NULL,
    y = "Adjusted Rand Index",
    color = NULL,
    caption = "ARI = 1 bedeutet identische Klassenzuordnung; die Klassennummern wurden vor dem Vergleich ueber die Profilmittelwerte ausgerichtet."
  ) +
  theme_stability() +
  theme(axis.text.x = element_blank())

ggsave(
  file.path(DIR_PLOTS, "lpa_stability_ari.png"),
  p_ari,
  width = 12,
  height = 6,
  dpi = 320
)

p_distance <- run_tbl %>%
  filter(converged) %>%
  ggplot(aes(x = scenario_label,
             y = mean_class_distance,
             color = scenario_label)) +
  geom_boxplot(width = 0.55, outlier.alpha = 0.5) +
  geom_jitter(width = 0.08, alpha = 0.35, size = 1.2) +
  facet_wrap(~ study_label, nrow = 1) +
  labs(
    title = "Stabilitaet der Profilmittelwerte",
    subtitle = "Mittlere Distanz der replizierten Profilzentren zur Referenzloesung",
    x = NULL,
    y = "Mittlere Distanz",
    color = NULL
  ) +
  theme_stability() +
  theme(axis.text.x = element_blank())

ggsave(
  file.path(DIR_PLOTS, "lpa_stability_mean_distances.png"),
  p_distance,
  width = 12,
  height = 6,
  dpi = 320
)

p_fit <- run_tbl %>%
  filter(converged) %>%
  select(study_label, scenario_label, rep_id,
         BIC, AIC, SABIC, Entropy) %>%
  pivot_longer(
    cols = c(BIC, AIC, SABIC, Entropy),
    names_to = "fit_index",
    values_to = "value"
  ) %>%
  mutate(
    fit_index = recode(
      fit_index,
      Entropy = "Entropie"
    )
  ) %>%
  ggplot(aes(x = scenario_label, y = value,
             color = scenario_label)) +
  geom_boxplot(width = 0.55, outlier.alpha = 0.5) +
  facet_grid(fit_index ~ study_label, scales = "free_y") +
  labs(
    title = "Stabilitaet der Fit-Indizes",
    subtitle = "Streuung der Fit-Indizes ueber wiederholte Schaetzungen",
    x = NULL,
    y = "Wert",
    color = NULL
  ) +
  theme_stability() +
  theme(axis.text.x = element_blank())

ggsave(
  file.path(DIR_PLOTS, "lpa_stability_fit_indices.png"),
  p_fit,
  width = 12,
  height = 8,
  dpi = 320
)

###############################################################################
## 8) KONSOLENZUSAMMENFASSUNG
###############################################################################

cat("\n")
cat("============================================================\n")
cat("Stabilitaetspruefung abgeschlossen.\n\n")
cat("Zusammenfassung:\n")
print(summary_tbl, n = Inf)
cat("\nTabellen:\n  ", DIR_TABLES, "\n", sep = "")
cat("Plots:\n  ", DIR_PLOTS, "\n", sep = "")
cat("============================================================\n")
# @ende

# 01.15  Konkurrierende Profillösungen für Deutschland ----
# @schritt 01.15
source(if (file.exists("analysis/_activate_manuscript_exports.R")) "analysis/_activate_manuscript_exports.R" else "_activate_manuscript_exports.R")

###############################################################################
## DISS_2026 — 03_B2_lpa_deu_solution_diagnostics_scaled_midpoint.R
## Deutschland-Diagnostik fuer konkurrierende LPA-Loesungen
##
## Zweck:
##   Prueft fuer Deutschland 2021 mehrere plausible Modell-Klassen-Kombinationen.
##   Entscheidend ist nicht nur der Fit, sondern vor allem:
##     1) Stabilitaet der Klassenzuordnung
##     2) Stabilitaet der Profilmittelwerte
##     3) keine extrem kleinen Klassen
##     4) interpretierbare Profilstruktur
##
## Vorgehen:
##   Fuer jeden Kandidaten wird zunaechst eine Referenzloesung geschaetzt.
##   Anschliessend wird dieselbe Modell-Klassen-Kombination mehrfach erneut
##   geschaetzt:
##     - Seed-Pruefung ohne Datenveraenderung
##     - Jitter-Pruefung mit minimal gestoerten Scores
##
## Output:
##   outputs/tables/tidylpa_scaled_midpoint/deu_solution_diagnostics/
##   outputs/plots/tidylpa_scaled_midpoint/deu_solution_diagnostics/
##
## Dieses Skript ueberschreibt nur die DEU-Diagnostikoutputs. Die finalen
## 03_B-Outputs bleiben unveraendert.
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(tidyLPA)
  library(mclust)
  library(here)
})

set.seed(20262301)

OVERWRITE_OUTPUTS <- TRUE

###############################################################################
## 0) EINSTELLUNGEN
###############################################################################

STUDY <- "DEU_2021"

## Bei Bedarf erhoehen. Fuer eine erste Diagnose sind diese Werte ausreichend.
N_REPS_SEED_ONLY <- 10L
N_REPS_JITTER    <- 25L
JITTER_SD        <- 0.01

BASE_SEED <- 20262301L

## Kandidatenlogik:
##   Modell 1: gleiche Varianzen, keine Kovarianzen
##   Modell 2: freie Varianzen, keine Kovarianzen
##   Modell 3: gleiche Varianzen, gleiche Kovarianzen
##   Modell 6: freie Varianzen, freie Kovarianzen
##
## Modell 6 mit 4 Klassen ist bewusst optional, weil es deutlich
## parameterreicher ist. Bei Bedarf include = TRUE setzen.
candidates_deu <- tribble(
  ~model, ~classes, ~include,
  1L,     3L,       TRUE,
  1L,     4L,       TRUE,
  2L,     3L,       TRUE,
  2L,     4L,       TRUE,
  3L,     3L,       TRUE,
  3L,     4L,       TRUE,
  6L,     3L,       TRUE,
  6L,     4L,       FALSE
) %>%
  filter(include) %>%
  mutate(
    candidate_id = paste0("M", model, "_G", classes)
  )

###############################################################################
## 1) PFADE
###############################################################################

DIR_DERIVED <- here("data", "processed", "cses5", "derived")
PATH_IN <- file.path(
  DIR_DERIVED,
  "CSES5_20262301_operationalised_scaled_midpoint.rds"
)

DIR_TABLES <- here("outputs", "tables",
                   "tidylpa_scaled_midpoint",
                   "deu_solution_diagnostics")
DIR_PLOTS <- here("outputs", "plots",
                  "tidylpa_scaled_midpoint",
                  "deu_solution_diagnostics")
DIR_MODELS <- here("outputs", "models",
                   "tidylpa_scaled_midpoint",
                   "deu_solution_diagnostics")

for (d in c(DIR_TABLES, DIR_PLOTS, DIR_MODELS)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

if (OVERWRITE_OUTPUTS) {
  unlink(list.files(DIR_TABLES, full.names = TRUE), recursive = TRUE, force = TRUE)
  unlink(list.files(DIR_PLOTS,  full.names = TRUE), recursive = TRUE, force = TRUE)
  unlink(list.files(DIR_MODELS, full.names = TRUE), recursive = TRUE, force = TRUE)
}

###############################################################################
## 2) LABELS UND VARIABLEN
###############################################################################

study_label <- "Deutschland 2021"

score_vars <- c(
  "EXCL_score_scaled_midpoint",
  "POPU_score_scaled_midpoint",
  "PRG_score_scaled_midpoint"
)

short_names <- c("EXCL", "POP", "PRG")

model_labels <- c(
  "1" = "Gleiche Varianzen / Keine Kovarianzen",
  "2" = "Freie Varianzen / Keine Kovarianzen",
  "3" = "Gleiche Varianzen / Gleiche Kovarianzen",
  "6" = "Freie Varianzen / Freie Kovarianzen"
)

###############################################################################
## 3) HILFSFUNKTIONEN
###############################################################################

make_scenarios <- function() {
  bind_rows(
    tibble(
      scenario = "seed_only",
      scenario_label = "Seed-Pruefung",
      rep_id = seq_len(N_REPS_SEED_ONLY),
      jitter_sd = 0
    ),
    tibble(
      scenario = "jitter",
      scenario_label = paste0("Jitter-Pruefung (SD = ", JITTER_SD, ")"),
      rep_id = seq_len(N_REPS_JITTER),
      jitter_sd = JITTER_SD
    )
  ) %>%
    mutate(seed = BASE_SEED + row_number())
}

pick_fit_value <- function(fit, name) {
  if (name %in% names(fit)) {
    return(as.numeric(fit[[name]][1]))
  }
  if (tolower(name) %in% names(fit)) {
    return(as.numeric(fit[[tolower(name)]][1]))
  }
  NA_real_
}

extract_fit <- function(mod) {
  fit <- suppressWarnings(get_fit(mod))

  tibble(
    AIC = pick_fit_value(fit, "AIC"),
    BIC = pick_fit_value(fit, "BIC"),
    SABIC = pick_fit_value(fit, "SABIC"),
    Entropy = pick_fit_value(fit, "Entropy")
  )
}

extract_means <- function(mod, classes_total) {
  get_estimates(mod) %>%
    filter(Category == "Means") %>%
    select(Parameter, Class, Estimate) %>%
    pivot_wider(names_from = Parameter,
                values_from = Estimate) %>%
    arrange(Class) %>%
    select(-Class) %>%
    as.matrix() %>%
    `colnames<-`(short_names) %>%
    `rownames<-`(as.character(seq_len(classes_total)))
}

all_permutations <- function(x) {
  if (length(x) == 1) {
    return(matrix(x, nrow = 1))
  }
  do.call(
    rbind,
    lapply(seq_along(x), function(i) {
      cbind(x[i], all_permutations(x[-i]))
    })
  )
}

match_classes_by_means <- function(ref_means, rep_means) {
  k <- nrow(ref_means)
  perms <- all_permutations(seq_len(k))

  losses <- apply(perms, 1, function(p) {
    sum((ref_means - rep_means[p, , drop = FALSE])^2)
  })

  best <- perms[which.min(losses), ]

  tibble(
    rep_class = as.integer(best),
    ref_class = seq_len(k),
    distance = sqrt(rowSums(
      (ref_means - rep_means[best, , drop = FALSE])^2
    ))
  )
}

run_lpa_once <- function(X, model, classes, seed, jitter_sd) {
  set.seed(seed)

  X_run <- X
  if (jitter_sd > 0) {
    X_run <- X_run %>%
      mutate(across(
        everything(),
        ~ .x + rnorm(length(.x), mean = 0, sd = jitter_sd)
      ))
  }

  warns <- character(0)

  mod <- withCallingHandlers(
    X_run %>%
      estimate_profiles(
        n_profiles = classes,
        models = model
      ),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  list(
    model = mod,
    warnings = warns
  )
}

make_candidate_label <- function(model, classes) {
  paste0(
    "M", model, " / G", classes, "\n",
    model_labels[as.character(model)]
  )
}

###############################################################################
## 4) DATEN LADEN
###############################################################################

if (!file.exists(PATH_IN)) {
  stop("Input-RDS nicht gefunden: ", PATH_IN, call. = FALSE)
}

df_full <- readRDS(PATH_IN)

dat_study <- df_full %>%
  filter(election_study_id == STUDY) %>%
  select(respondent_id, all_of(score_vars)) %>%
  drop_na()

X <- dat_study %>%
  select(all_of(score_vars)) %>%
  rename_with(~ short_names)

n_cc <- nrow(X)

cat("\n")
cat("============================================================\n")
cat("Deutschland-Diagnostik konkurrierender LPA-Loesungen\n")
cat("============================================================\n")
cat("N (vollstaendige Faelle):", n_cc, "\n")
cat("Kandidaten:\n")
print(
  candidates_deu %>%
    mutate(
      variance_structure = model_labels[as.character(model)]
    ) %>%
    select(candidate_id, model, classes, variance_structure),
  n = Inf
)

###############################################################################
## 5) REFERENZ- UND STABILITAETSSCHAETZUNGEN
###############################################################################

scenario_tbl <- make_scenarios()

reference_tbls <- list()
run_tbls <- list()
means_tbls <- list()
sizes_tbls <- list()
matches_tbls <- list()

for (cand_i in seq_len(nrow(candidates_deu))) {

  cand <- candidates_deu[cand_i, ]
  candidate_id <- cand$candidate_id
  model <- cand$model
  classes <- cand$classes
  candidate_label <- make_candidate_label(model, classes)

  cat("\n")
  cat("------------------------------------------------------------\n")
  cat("Kandidat:", candidate_id, "\n")
  cat("Modell:  ", model_labels[as.character(model)], "\n", sep = "")
  cat("Klassen: ", classes, "\n", sep = "")
  cat("------------------------------------------------------------\n")

  ref_seed <- BASE_SEED + cand_i * 1000L

  ref_result <- tryCatch(
    run_lpa_once(
      X = X,
      model = model,
      classes = classes,
      seed = ref_seed,
      jitter_sd = 0
    ),
    error = function(e) e
  )

  if (inherits(ref_result, "error")) {
    warning("Referenzloesung fehlgeschlagen fuer ",
            candidate_id, ": ", conditionMessage(ref_result))

    reference_tbls[[candidate_id]] <- tibble(
      candidate_id = candidate_id,
      candidate_label = candidate_label,
      model = model,
      variance_structure = model_labels[as.character(model)],
      classes_total = classes,
      reference_converged = FALSE,
      reference_warning_text = conditionMessage(ref_result),
      AIC = NA_real_,
      BIC = NA_real_,
      SABIC = NA_real_,
      Entropy = NA_real_
    )
    next
  }

  ref_mod <- ref_result$model
  ref_pred <- get_data(ref_mod) %>%
    as_tibble()
  ref_assign <- ref_pred$Class
  ref_means <- extract_means(ref_mod, classes)
  ref_fit <- extract_fit(ref_mod)

  saveRDS(
    ref_mod,
    file.path(DIR_MODELS,
              paste0("lpa_deu_reference_", candidate_id, ".rds"))
  )

  ref_sizes <- tibble(ref_class = ref_assign) %>%
    dplyr::count(ref_class, name = "n") %>%
    complete(ref_class = seq_len(classes),
             fill = list(n = 0L)) %>%
    mutate(
      pct = round(n / n_cc * 100, 1)
    )

  reference_tbls[[candidate_id]] <- tibble(
    candidate_id = candidate_id,
    candidate_label = candidate_label,
    model = model,
    variance_structure = model_labels[as.character(model)],
    classes_total = classes,
    n_complete = n_cc,
    reference_converged = TRUE,
    reference_warning_count = length(ref_result$warnings),
    reference_warning_text = paste(unique(ref_result$warnings),
                                   collapse = " | "),
    min_class_pct = min(ref_sizes$pct),
    max_class_pct = max(ref_sizes$pct)
  ) %>%
    bind_cols(ref_fit)

  ref_means_tbl <- as_tibble(ref_means,
                             rownames = "ref_class") %>%
    mutate(
      ref_class = as.integer(ref_class),
      candidate_id = candidate_id,
      candidate_label = candidate_label,
      model = model,
      classes_total = classes
    ) %>%
    relocate(candidate_id, candidate_label,
             model, classes_total, ref_class)

  write_csv(
    ref_means_tbl,
    file.path(DIR_TABLES,
              paste0("reference_means_", candidate_id, ".csv"))
  )

  write_csv(
    ref_sizes %>%
      mutate(
        candidate_id = candidate_id,
        candidate_label = candidate_label,
        model = model,
        classes_total = classes
      ) %>%
      relocate(candidate_id, candidate_label,
               model, classes_total),
    file.path(DIR_TABLES,
              paste0("reference_class_sizes_", candidate_id, ".csv"))
  )

  for (i in seq_len(nrow(scenario_tbl))) {
    sc <- scenario_tbl[i, ]

    cat(sprintf(
      "  [%s] %03d/%03d | seed=%d | jitter_sd=%.3f\n",
      candidate_id, i, nrow(scenario_tbl), sc$seed, sc$jitter_sd
    ))

    result <- tryCatch(
      run_lpa_once(
        X = X,
        model = model,
        classes = classes,
        seed = sc$seed,
        jitter_sd = sc$jitter_sd
      ),
      error = function(e) e
    )

    run_key <- paste(candidate_id, sc$scenario, sc$rep_id, sep = "_")

    if (inherits(result, "error")) {
      run_tbls[[run_key]] <- tibble(
        candidate_id = candidate_id,
        candidate_label = candidate_label,
        model = model,
        variance_structure = model_labels[as.character(model)],
        classes_total = classes,
        scenario = sc$scenario,
        scenario_label = sc$scenario_label,
        rep_id = sc$rep_id,
        seed = sc$seed,
        jitter_sd = sc$jitter_sd,
        n_complete = n_cc,
        converged = FALSE,
        warning_count = NA_integer_,
        warning_text = conditionMessage(result),
        ARI = NA_real_,
        mean_class_distance = NA_real_,
        max_class_distance = NA_real_,
        AIC = NA_real_,
        BIC = NA_real_,
        SABIC = NA_real_,
        Entropy = NA_real_
      )
      next
    }

    mod <- result$model
    pred_tbl <- get_data(mod) %>%
      as_tibble()

    class_assign <- pred_tbl$Class
    rep_means <- extract_means(mod, classes)
    class_match <- match_classes_by_means(ref_means, rep_means)

    class_map <- setNames(class_match$ref_class,
                          class_match$rep_class)
    aligned_class <- as.integer(
      class_map[as.character(class_assign)]
    )

    ari <- adjustedRandIndex(ref_assign, aligned_class)
    fit_row <- extract_fit(mod)

    relevant_warns <- result$warnings[
      str_detect(
        result$warnings,
        regex(
          paste0("could not estimate|did not converge|singular"),
          ignore_case = TRUE
        )
      )
    ]

    run_tbls[[run_key]] <- tibble(
      candidate_id = candidate_id,
      candidate_label = candidate_label,
      model = model,
      variance_structure = model_labels[as.character(model)],
      classes_total = classes,
      scenario = sc$scenario,
      scenario_label = sc$scenario_label,
      rep_id = sc$rep_id,
      seed = sc$seed,
      jitter_sd = sc$jitter_sd,
      n_complete = n_cc,
      converged = length(relevant_warns) == 0,
      warning_count = length(result$warnings),
      warning_text = paste(unique(result$warnings),
                           collapse = " | "),
      ARI = ari,
      mean_class_distance = mean(class_match$distance),
      max_class_distance = max(class_match$distance)
    ) %>%
      bind_cols(fit_row)

    means_aligned <- rep_means[class_match$rep_class, ,
                               drop = FALSE]
    rownames(means_aligned) <- as.character(class_match$ref_class)

    means_tbls[[run_key]] <- as_tibble(
      means_aligned,
      rownames = "ref_class"
    ) %>%
      pivot_longer(
        cols = all_of(short_names),
        names_to = "construct",
        values_to = "estimate"
      ) %>%
      mutate(
        candidate_id = candidate_id,
        candidate_label = candidate_label,
        model = model,
        variance_structure = model_labels[as.character(model)],
        classes_total = classes,
        scenario = sc$scenario,
        scenario_label = sc$scenario_label,
        rep_id = sc$rep_id,
        seed = sc$seed,
        ref_class = as.integer(ref_class)
      ) %>%
      relocate(candidate_id, candidate_label,
               model, variance_structure, classes_total,
               scenario, scenario_label, rep_id, seed,
               ref_class, construct)

    sizes_tbls[[run_key]] <- tibble(
      rep_class = class_assign
    ) %>%
      mutate(ref_class = as.integer(
        class_map[as.character(rep_class)]
      )) %>%
      dplyr::count(ref_class, name = "n") %>%
      complete(ref_class = seq_len(classes),
               fill = list(n = 0L)) %>%
      mutate(
        pct = round(n / n_cc * 100, 1),
        candidate_id = candidate_id,
        candidate_label = candidate_label,
        model = model,
        variance_structure = model_labels[as.character(model)],
        classes_total = classes,
        scenario = sc$scenario,
        scenario_label = sc$scenario_label,
        rep_id = sc$rep_id,
        seed = sc$seed
      ) %>%
      relocate(candidate_id, candidate_label,
               model, variance_structure, classes_total,
               scenario, scenario_label, rep_id, seed,
               ref_class)

    matches_tbls[[run_key]] <- class_match %>%
      mutate(
        candidate_id = candidate_id,
        candidate_label = candidate_label,
        model = model,
        variance_structure = model_labels[as.character(model)],
        classes_total = classes,
        scenario = sc$scenario,
        scenario_label = sc$scenario_label,
        rep_id = sc$rep_id,
        seed = sc$seed
      ) %>%
      relocate(candidate_id, candidate_label,
               model, variance_structure, classes_total,
               scenario, scenario_label, rep_id, seed)
  }
}

###############################################################################
## 6) OUTPUT-TABELLEN
###############################################################################

reference_tbl <- bind_rows(reference_tbls)
run_tbl <- bind_rows(run_tbls)
means_tbl <- bind_rows(means_tbls)
size_tbl <- bind_rows(sizes_tbls)
match_tbl <- bind_rows(matches_tbls)

stability_summary <- run_tbl %>%
  group_by(candidate_id, candidate_label, model,
           variance_structure, classes_total,
           scenario, scenario_label) %>%
  summarise(
    n_runs = n(),
    n_converged = sum(converged, na.rm = TRUE),
    pct_converged = round(n_converged / n_runs * 100, 1),
    ARI_mean = round(mean(ARI, na.rm = TRUE), 3),
    ARI_median = round(median(ARI, na.rm = TRUE), 3),
    ARI_min = round(min(ARI, na.rm = TRUE), 3),
    ARI_max = round(max(ARI, na.rm = TRUE), 3),
    mean_class_distance = round(
      mean(mean_class_distance, na.rm = TRUE), 3
    ),
    max_class_distance = round(
      max(max_class_distance, na.rm = TRUE), 3
    ),
    BIC_mean = round(mean(BIC, na.rm = TRUE), 1),
    SABIC_mean = round(mean(SABIC, na.rm = TRUE), 1),
    Entropy_mean = round(mean(Entropy, na.rm = TRUE), 3),
    .groups = "drop"
  )

candidate_decision_tbl <- stability_summary %>%
  select(candidate_id, candidate_label, model,
         variance_structure, classes_total,
         scenario, ARI_median, ARI_min,
         mean_class_distance, max_class_distance,
         pct_converged, BIC_mean, SABIC_mean,
         Entropy_mean) %>%
  pivot_wider(
    names_from = scenario,
    values_from = c(ARI_median, ARI_min,
                    mean_class_distance,
                    max_class_distance,
                    pct_converged)
  ) %>%
  left_join(
    reference_tbl %>%
      select(candidate_id, min_class_pct, max_class_pct,
             BIC_ref = BIC, SABIC_ref = SABIC,
             Entropy_ref = Entropy),
    by = "candidate_id"
  ) %>%
  mutate(
    stability_flag = case_when(
      ARI_median_seed_only >= 0.95 &
        ARI_median_jitter >= 0.90 &
        min_class_pct >= 5 ~ "hoch",
      ARI_median_seed_only >= 0.80 &
        ARI_median_jitter >= 0.75 &
        min_class_pct >= 3 ~ "mittel",
      TRUE ~ "niedrig"
    )
  ) %>%
  arrange(
    factor(stability_flag, levels = c("hoch", "mittel", "niedrig")),
    desc(ARI_median_jitter),
    mean_class_distance_jitter,
    SABIC_ref
  )

write_csv(reference_tbl,
          file.path(DIR_TABLES, "deu_candidate_reference_fit.csv"))
write_csv(run_tbl,
          file.path(DIR_TABLES, "deu_candidate_stability_runs.csv"))
write_csv(means_tbl,
          file.path(DIR_TABLES, "deu_candidate_means_long.csv"))
write_csv(size_tbl,
          file.path(DIR_TABLES, "deu_candidate_class_sizes.csv"))
write_csv(match_tbl,
          file.path(DIR_TABLES, "deu_candidate_class_matching.csv"))
write_csv(stability_summary,
          file.path(DIR_TABLES, "deu_candidate_stability_summary.csv"))
write_csv(candidate_decision_tbl,
          file.path(DIR_TABLES, "deu_candidate_decision_table.csv"))

###############################################################################
## 7) PLOTS
###############################################################################

theme_diag <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      plot.subtitle = element_text(size = 11, color = "grey35"),
      plot.caption = element_text(size = 10, color = "grey35",
                                  hjust = 0),
      strip.text = element_text(face = "bold"),
      panel.grid.minor = element_blank(),
      legend.position = "bottom"
    )
}

p_ari <- run_tbl %>%
  filter(converged) %>%
  mutate(
    candidate_label = fct_reorder(candidate_label, ARI, .fun = median)
  ) %>%
  ggplot(aes(x = candidate_label, y = ARI,
             color = scenario_label)) +
  geom_boxplot(width = 0.55, outlier.alpha = 0.5) +
  geom_jitter(width = 0.08, alpha = 0.25, size = 1) +
  coord_flip(ylim = c(0, 1)) +
  labs(
    title = "Deutschland 2021: Stabilitaet konkurrierender LPA-Loesungen",
    subtitle = "Adjusted Rand Index gegenueber der kandidatenspezifischen Referenzloesung",
    x = NULL,
    y = "Adjusted Rand Index",
    color = NULL,
    caption = "ARI = 1 bedeutet identische Klassenzuordnung; Klassennummern wurden vor dem Vergleich ueber Profilmittelwerte ausgerichtet."
  ) +
  theme_diag()

ggsave(
  file.path(DIR_PLOTS, "deu_candidate_stability_ari.png"),
  p_ari,
  width = 12,
  height = 7,
  dpi = 320
)

p_distance <- run_tbl %>%
  filter(converged) %>%
  mutate(
    candidate_label = fct_reorder(
      candidate_label,
      mean_class_distance,
      .fun = median,
      .desc = TRUE
    )
  ) %>%
  ggplot(aes(x = candidate_label,
             y = mean_class_distance,
             color = scenario_label)) +
  geom_boxplot(width = 0.55, outlier.alpha = 0.5) +
  geom_jitter(width = 0.08, alpha = 0.25, size = 1) +
  coord_flip() +
  labs(
    title = "Deutschland 2021: Stabilitaet der Profilmittelwerte",
    subtitle = "Mittlere Distanz der replizierten Profilzentren zur kandidatenspezifischen Referenzloesung",
    x = NULL,
    y = "Mittlere Distanz",
    color = NULL
  ) +
  theme_diag()

ggsave(
  file.path(DIR_PLOTS, "deu_candidate_mean_distances.png"),
  p_distance,
  width = 12,
  height = 7,
  dpi = 320
)

p_fit <- reference_tbl %>%
  filter(reference_converged) %>%
  select(candidate_label, BIC, AIC, SABIC, Entropy) %>%
  pivot_longer(
    cols = c(BIC, AIC, SABIC, Entropy),
    names_to = "fit_index",
    values_to = "value"
  ) %>%
  mutate(
    fit_index = recode(fit_index, Entropy = "Entropie"),
    candidate_label = fct_reorder(candidate_label, value,
                                  .fun = min)
  ) %>%
  ggplot(aes(x = candidate_label, y = value)) +
  geom_col(fill = "grey35", width = 0.65) +
  coord_flip() +
  facet_wrap(~ fit_index, scales = "free_x") +
  labs(
    title = "Deutschland 2021: Fit der Kandidatenloesungen",
    subtitle = "Referenzschaetzung je Modell-Klassen-Kombination",
    x = NULL,
    y = "Wert"
  ) +
  theme_diag() +
  theme(legend.position = "none")

ggsave(
  file.path(DIR_PLOTS, "deu_candidate_reference_fit.png"),
  p_fit,
  width = 12,
  height = 7,
  dpi = 320
)

reference_means_all <- map_dfr(
  candidates_deu$candidate_id,
  function(cid) {
    path <- file.path(DIR_TABLES,
                      paste0("reference_means_", cid, ".csv"))
    if (!file.exists(path)) return(tibble())
    read_csv(path, show_col_types = FALSE)
  }
)

p_profiles <- reference_means_all %>%
  pivot_longer(
    cols = all_of(short_names),
    names_to = "construct",
    values_to = "estimate"
  ) %>%
  mutate(
    ref_class = paste0("Klasse ", ref_class),
    candidate_label = fct_inorder(candidate_label)
  ) %>%
  ggplot(aes(x = construct, y = estimate,
             group = ref_class, color = ref_class)) +
  geom_hline(yintercept = 0, linetype = "dashed",
             color = "grey50") +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  facet_wrap(~ candidate_label, ncol = 2) +
  labs(
    title = "Deutschland 2021: Profilmittelwerte der Kandidatenloesungen",
    subtitle = "Referenzloesungen auf skalenmittig transformierten Scores",
    x = NULL,
    y = "Profilmittelwert",
    color = NULL
  ) +
  theme_diag()

ggsave(
  file.path(DIR_PLOTS, "deu_candidate_reference_profiles.png"),
  p_profiles,
  width = 12,
  height = 10,
  dpi = 320
)

###############################################################################
## 8) KONSOLENZUSAMMENFASSUNG
###############################################################################

cat("\n")
cat("============================================================\n")
cat("Deutschland-Diagnostik abgeschlossen.\n\n")
cat("Entscheidungstabelle:\n")
print(candidate_decision_tbl, n = Inf)
cat("\nTabellen:\n  ", DIR_TABLES, "\n", sep = "")
cat("Plots:\n  ", DIR_PLOTS, "\n", sep = "")
cat("Referenzmodelle:\n  ", DIR_MODELS, "\n", sep = "")
cat("============================================================\n")
# @ende

# 01.16  Profilanteile und Profilverläufe darstellen ----
# @schritt 01.16
source(if (file.exists("analysis/_activate_manuscript_exports.R")) "analysis/_activate_manuscript_exports.R" else "_activate_manuscript_exports.R")

###############################################################################
## DISS_2026 — 03_C_lpa_class_plots_scaled_midpoint_DE_v2_layout05_wide_UPDATED_SORTED.R
## LPA Schritt 2b: Klassenbenennung + deutschsprachige Plots + Tabellen
## scaled_midpoint-Version
## Update: Größenbalken absteigend; Profilachsen in festgelegter Konstrukt-Reihenfolge
##
## Voraussetzung: 03_B_lpa_multi_init_scaled_midpoint.R wurde ausgefuehrt
## und hat die finalen Multi-Init-Assignments inklusive posterior_class_* erzeugt.
##
## Gewichtung: LPA ungewichtet (Standard)
##             Deskriptive Statistiken:
##             - ungewichtet
##             - gewichtet (demographic)
##             - AUT zusaetzlich: political
##
## Input:  outputs/models/tidylpa_scaled_midpoint/lpa_final_*.rds
##         outputs/tables/tidylpa_scaled_midpoint/fit/fit_indices_*.csv
##         outputs/tables/tidylpa_scaled_midpoint/final/lpa_assignment_*.csv
##         data/processed/cses5/derived/
##         CSES5_20262301_operationalised_scaled_midpoint.rds
##
## Output: outputs/plots/tidylpa_scaled_midpoint/plots/{LAND}/...
##         outputs/tables/tidylpa_scaled_midpoint/plots/
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(tidyLPA)
  library(cowplot)
  library(scales)
  library(here)
})

OVERWRITE_OUTPUTS <- TRUE

###############################################################################
## 0) PFADE
###############################################################################

DIR_DERIVED      <- here("data", "processed",
                         "cses5", "derived")
PATH_IN          <- file.path(
  DIR_DERIVED,
  "CSES5_20262301_operationalised_scaled_midpoint.rds"
)

DIR_TABLES_FIT   <- here("outputs", "tables",
                         "tidylpa_scaled_midpoint", "fit")
DIR_MODELS       <- here("outputs", "models",
                         "tidylpa_scaled_midpoint")
DIR_PLOTS        <- here("outputs", "plots",
                         "tidylpa_scaled_midpoint", "plots")
DIR_TABLES_FINAL_IN <- here("outputs", "tables",
                            "tidylpa_scaled_midpoint", "final")
migration_table_cache <- Sys.getenv("DISS_MIGRATION_TABLE_CACHE", "")
DIR_TABLES_FINAL <- if (
  diss_manuscript_only_mode() && nzchar(migration_table_cache)
) {
  file.path(migration_table_cache, "tidylpa_scaled_midpoint", "plots")
} else {
  here("outputs", "tables", "tidylpa_scaled_midpoint", "plots")
}

for (d in c(DIR_PLOTS, DIR_TABLES_FINAL)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

if (OVERWRITE_OUTPUTS) {
  unlink(list.files(DIR_TABLES_FINAL, full.names = TRUE), recursive = TRUE, force = TRUE)
  unlink(list.files(DIR_PLOTS,        full.names = TRUE), recursive = TRUE, force = TRUE)
}

###############################################################################
## 1) MODELL-BEZEICHNUNGEN
###############################################################################

model_labels <- c(
  "1" = "Gleiche Varianzen / Keine Kovarianzen",
  "2" = "Freie Varianzen / Keine Kovarianzen",
  "3" = "Gleiche Varianzen / Gleiche Kovarianzen",
  "6" = "Freie Varianzen / Freie Kovarianzen"
)

model_labels_long <- c(
  "1" = "gleiche Varianzen, keine Kovarianzen",
  "2" = "freie Varianzen, keine Kovarianzen",
  "3" = "gleiche Varianzen, gleiche Kovarianzen",
  "6" = "freie Varianzen, freie Kovarianzen"
)

###############################################################################
## 2) KLASSENNAMEN
###############################################################################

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

###############################################################################
## 3) KONFIGURATION
###############################################################################

studies <- c("AUT_2017", "DEU_2021", "GRC_2019")

study_name_map <- c(
  AUT_2017 = "Österreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

chosen_solution <- list(
  AUT_2017 = list(model = 3, classes = 4),
  DEU_2021 = list(model = 2, classes = 3),
  GRC_2019 = list(model = 2, classes = 3)
)

study_vars <- list(
  # Gewünschte Reihenfolge in den Profilplots:
  # populistisch/anti-elitär -> pragmatisch -> exklusionistisch
  AUT_2017 = list(
    vars       = c("Anti_Elitist_score_scaled_midpoint",
                   "Minimal_PRG_score_scaled_midpoint",
                   "EXCL_score_scaled_midpoint"),
    short      = c("AE", "MPRG", "EXCL"),
    top_labels = c("Anti-elitäre Demokratie",
                   "Minimal-pragmatische Demokratie",
                   "Exklusionistische Demokratie"),
    bot_labels = c("Anti-anti-elitär",
                   "Anti-minimal-pragmatisch",
                   "Anti-exklusionistisch")
  ),
  DEU_2021 = list(
    vars       = c("POPU_score_scaled_midpoint",
                   "PRG_score_scaled_midpoint",
                   "EXCL_score_scaled_midpoint"),
    short      = c("POP", "PRG", "EXCL"),
    top_labels = c("Populistische Demokratie",
                   "Pragmatische Demokratie",
                   "Exklusionistische Demokratie"),
    bot_labels = c("Anti-populistisch",
                   "Anti-pragmatisch",
                   "Anti-exklusionistisch")
  ),
  GRC_2019 = list(
    vars       = c("POPU_score_scaled_midpoint",
                   "PRG_score_scaled_midpoint",
                   "EXCL_score_scaled_midpoint"),
    short      = c("POP", "PRG", "EXCL"),
    top_labels = c("Populistische Demokratie",
                   "Pragmatische Demokratie",
                   "Exklusionistische Demokratie"),
    bot_labels = c("Anti-populistisch",
                   "Anti-pragmatisch",
                   "Anti-exklusionistisch")
  )
)

# Weight-Konfiguration je Land
# demographic: alle Laender
# political:   nur AUT
weight_config <- list(
  AUT_2017 = c("unweighted",
               "weighted_demographic",
               "weighted_political"),
  DEU_2021 = c("unweighted",
               "weighted_demographic"),
  GRC_2019 = c("unweighted",
               "weighted_demographic")
)

weight_vars <- list(
  weighted_demographic =
    "weight_polity_DEMOGRAPHIC",
  weighted_political   =
    "weight_polity_POLITICAL"
)

###############################################################################
## 4) FARBPALETTE — angepasst an 05_A
###############################################################################

# Gleiche Profilfarben wie in den 05_A-Skripten.
# Die Namen stehen ohne Zeilenumbrueche; get_named_pal()
# ordnet sie den jeweils verwendeten Plotlabels stabil zu.
class_colors_05 <- c(
  # AUT_2017
  "exklusionistisch und anti-elitär geneigte Grauzone" = "#999999",
  "anti-anti-elitäre Minimalpragmatiker" = "#56B4E9",
  "anti-exklusionistische Minimalpragmatiker" = "#0072B2",
  "anti-elitäre und exklusionistische Minimalpragmatiker" = "#E69F00",

  # DEU_2021
  "anti-populistische Pragmatiker" = "#009E73",
  "exklusionistisch neigende Populisten" = "#D55E00",
  "pragmatisch geneigte Grauzone" = "#999999",

  # GRC_2019
  "Pragmatisten" = "#009E73",
  "populistisch geneigte Grauzone" = "#999999",
  "exklusionistisch geneigte und anti-pragmatische Populisten" = "#E69F00"
)

# Fallback, falls spaeter weitere Profile ergaenzt werden.
pal_fallback <- c(
  "#1B9E77", "#D95F02", "#7570B3", "#E7298A",
  "#66A61E", "#E6AB02", "#A6761D", "#666666"
)

normalise_profile_label <- function(x) {
  as.character(x) %>%
    stringr::str_replace_all("\\n", " ") %>%
    stringr::str_squish()
}

get_pal <- function(study) {
  levels_full <- class_labels[[study]]
  keys <- normalise_profile_label(levels_full)
  pal <- unname(class_colors_05[keys])

  miss <- is.na(pal)
  if (any(miss)) {
    pal[miss] <- pal_fallback[seq_len(sum(miss))]
  }

  pal
}

get_named_pal <- function(study) {
  levels <- get_label_levels(study)

  keys <- normalise_profile_label(levels)
  pal <- unname(class_colors_05[keys])
  miss <- is.na(pal)
  if (any(miss)) {
    pal[miss] <- pal_fallback[seq_len(sum(miss))]
  }

  setNames(pal, levels)
}

###############################################################################
## 5) VALIDIERUNG
###############################################################################

pending <- names(Filter(is.null, class_labels))

if (length(pending) > 0) {
  cat("\n")
  cat("============================================================\n")
  cat("STOPP: Klassennamen fehlen noch:\n\n")
  for (s in pending) {
    K <- chosen_solution[[s]]$classes
    cat(sprintf("  %s = c(\n", s))
    for (k in 1:K) {
      comma <- ifelse(k < K, ",", "")
      cat(sprintf('    "%d" = "..."%s\n',
                  k, comma))
    }
    cat("  ),\n\n")
  }
  cat("Bitte:\n")
  cat("  1) 03b1 Konsolen-Output pruefen\n")
  cat("  2) Namen in Sektion 2 eintragen\n")
  cat("  3) Script erneut laufen lassen\n")
  cat("============================================================\n")
  stop("Klassennamen fehlen. Siehe oben.",
       call. = FALSE)
}

cat("Alle Klassennamen gesetzt. Starte...\n\n")

###############################################################################
## 6) DATEN LADEN
###############################################################################

# Rohdaten fuer Weights
if (!file.exists(PATH_IN)) {
  stop("Rohdaten nicht gefunden: ",
       PATH_IN, call. = FALSE)
}
df_raw <- readRDS(PATH_IN)
cat("✓ Rohdaten geladen | N =",
    nrow(df_raw), "\n")

fit_list        <- list()
assignment_list <- list()

for (study in studies) {

  # Fit-Indizes laden
  fit_path <- file.path(
    DIR_TABLES_FIT,
    paste0("fit_indices_", study, ".csv")
  )
  if (file.exists(fit_path)) {
    fit_list[[study]] <- read_csv(
      fit_path, show_col_types = FALSE
    )
  }

  # Assignment laden
  # Weight- und Label-Spalten entfernen
  # falls bereits aus vorherigem Lauf
  # in CSV vorhanden -> verhindert
  # doppelte .x/.y Spalten
  assign_path <- file.path(
    DIR_TABLES_FINAL_IN,
    paste0("lpa_assignment_",
           study, ".csv")
  )
  if (!file.exists(assign_path)) {
    stop(
      "Assignment CSV nicht gefunden: ",
      assign_path,
      "\nBitte zuerst 03b1 ausfuehren.",
      call. = FALSE
    )
  }

  assignment_list[[study]] <- read_csv(
    assign_path,
    show_col_types = FALSE
  ) %>%
    select(-any_of(c(
      "lpa_class_label",
      "weight_polity_DEMOGRAPHIC",
      "weight_polity_POLITICAL",
      "weight_polity_DEMOGRAPHIC.x",
      "weight_polity_DEMOGRAPHIC.y",
      "weight_polity_POLITICAL.x",
      "weight_polity_POLITICAL.y"
    )))

  cat("✓ Geladen:", study,
      "| N =",
      nrow(assignment_list[[study]]),
      "\n")
}

# Weights aus Rohdaten joinen
for (study in studies) {

  weight_cols <- c(
    "respondent_id",
    "weight_polity_DEMOGRAPHIC"
  )
  if (study == "AUT_2017") {
    weight_cols <- c(
      weight_cols,
      "weight_polity_POLITICAL"
    )
  }

  weights_study <- df_raw %>%
    filter(election_study_id == study) %>%
    select(any_of(weight_cols))

  assignment_list[[study]] <-
    assignment_list[[study]] %>%
    left_join(weights_study,
              by = "respondent_id")

  # Pruefen ob Join erfolgreich
  joined_cols <- names(
    assignment_list[[study]]
  )
  missing_w <- setdiff(
    weight_cols[-1],
    joined_cols
  )
  if (length(missing_w) > 0) {
    warning(sprintf(
      "⚠ Weight-Spalten nach Join nicht",
      " gefunden in %s: %s",
      study,
      paste(missing_w, collapse = ", ")
    ))
  } else {
    cat(sprintf(
      "✓ Weights gejoined: %s | Spalten: %s\n",
      study,
      paste(weight_cols[-1],
            collapse = ", ")
    ))
  }
}

###############################################################################
## 7) PROFIL-MITTELWERTE BERECHNEN
##    Funktion fuer gewichtet + ungewichtet
###############################################################################

compute_profile_means <- function(
    study,
    weight_type = "unweighted") {

  cfg   <- study_vars[[study]]
  sol   <- chosen_solution[[study]]
  tbl   <- assignment_list[[study]]
  lbl   <- class_labels[[study]]
  K     <- sol$classes

  # Entropy + Fit: Doppelfilter
  fit_row <- fit_list[[study]] %>%
    filter(
      Classes == sol$classes,
      variance_structure ==
        model_labels[as.character(sol$model)]
    ) %>%
    slice(1)

  entropy_val <- as.numeric(fit_row$Entropy)

  # Gewichte vorbereiten
  if (weight_type == "unweighted") {
    tbl <- tbl %>%
      mutate(.w = 1)
  } else {
    wvar <- weight_vars[[weight_type]]
    if (!wvar %in% names(tbl)) {
      stop(
        sprintf(
          "Weight-Variable '%s' nicht in %s",
          wvar, study
        ),
        call. = FALSE
      )
    }
    tbl <- tbl %>%
      mutate(.w = .data[[wvar]]) %>%
      filter(!is.na(.w))
  }

  # Gewichtete Mittelwerte + SD
  means <- tbl %>%
    select(lpa_class, all_of(cfg$vars),
           .w) %>%
    group_by(lpa_class) %>%
    summarise(
      across(
        all_of(cfg$vars),
        list(
          mean = ~ weighted.mean(
            .x, w = .w, na.rm = TRUE),
          sd   = ~ sqrt(
            sum(.w * (.x - weighted.mean(
              .x, w = .w,
              na.rm = TRUE))^2,
              na.rm = TRUE) /
              sum(.w, na.rm = TRUE)
          )
        )
      ),
      n      = n(),
      n_wtd  = sum(.w, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      pct         = n_wtd /
        sum(n_wtd) * 100,
      class_label = lbl[
        as.character(lpa_class)
      ],
      study        = study,
      study_label  = study_name_map[study],
      weight_type  = weight_type,
      entropy      = entropy_val,
      BIC          = as.numeric(fit_row$BIC),
      AIC          = as.numeric(fit_row$AIC),
      SABIC        = as.numeric(fit_row$SABIC)
    )

  # Spalten umbenennen
  for (i in seq_along(cfg$vars)) {
    old_m <- paste0(cfg$vars[i], "_mean")
    old_s <- paste0(cfg$vars[i], "_sd")
    new_m <- paste0(cfg$short[i], "_mean")
    new_s <- paste0(cfg$short[i], "_sd")
    means <- means %>%
      rename(!!new_m := all_of(old_m),
             !!new_s := all_of(old_s))
  }

  means
}

# Alle Kombinationen berechnen
profile_means_all <- list()

for (study in studies) {
  for (wtype in weight_config[[study]]) {
    key <- paste0(study, "__", wtype)
    profile_means_all[[key]] <-
      compute_profile_means(study, wtype)
    cat(sprintf(
      "✓ Mittelwerte: %s | %s | Entropy = %.3f\n",
      study, wtype,
      unique(profile_means_all[[key]]$entropy)
    ))
  }
}

# Ungewichtete Mittelwerte als Hauptreferenz
profile_means_list <- list()
for (study in studies) {
  key <- paste0(study, "__unweighted")
  profile_means_list[[study]] <-
    profile_means_all[[key]]
}

###############################################################################
## 8) HILFSFUNKTIONEN
###############################################################################

get_label_levels <- function(study) {
  means <- profile_means_list[[study]]
  means %>%
    arrange(lpa_class) %>%
    pull(class_label)
}

wrap_profile_labels <- function(x, width = 24) {
  stringr::str_wrap(as.character(x), width = width)
}

wrap_dimension_labels <- function(x, width = 20) {
  x %>%
    as.character() %>%
    stringr::str_replace_all(
      c(
        "Anti-elitäre Demokratie" = "Anti-elitäre\nDemokratie",
        "Anti-anti-elitistisch" = "Anti-anti-\nelitistisch",
        "Minimal-pragmatische Demokratie" = "Minimal-pragmatische\nDemokratie",
        "Anti-minimal-pragmatisch" = "Anti-minimal-\npragmatisch",
        "Exklusionistische Demokratie" = "Exklusionistische\nDemokratie",
        "Anti-exklusionistisch" = "Anti-\nexklusionistisch",
        "Populistische Demokratie" = "Populistische\nDemokratie",
        "Anti-populistisch" = "Anti-\npopulistisch",
        "Pragmatische Demokratie" = "Pragmatische\nDemokratie",
        "Anti-pragmatisch" = "Anti-\npragmatisch"
      )
    )
}

# Weight-Label fuer Plot-Titel
weight_label <- c(
  "unweighted"           = "ungewichtet",
  "weighted_demographic" = "demografisch gewichtet",
  "weighted_political"   = "politisch gewichtet"
)

###############################################################################
## 9) PLOT-FUNKTIONEN
###############################################################################

# ----------------------------------------------------------
# 9A: Profilplot
# ----------------------------------------------------------

make_profile_plot <- function(
    study,
    means = NULL,
    wtype = "unweighted") {

  if (is.null(means)) {
    means <- profile_means_list[[study]]
  }

  cfg     <- study_vars[[study]]
  K       <- chosen_solution[[study]]$classes
  pal     <- get_named_pal(study)
  var_lbl <- model_labels_long[
    as.character(
      chosen_solution[[study]]$model
    )
  ]
  entropy <- unique(means$entropy)
  levels  <- get_label_levels(study)

  df_long <- means %>%
    select(
      lpa_class,
      class_label,
      ends_with("_mean")
    ) %>%
    pivot_longer(
      cols      = ends_with("_mean"),
      names_to  = "dimension",
      values_to = "mean_value"
    ) %>%
    mutate(
      dim_bot = factor(
        str_remove(dimension, "_mean"),
        levels = cfg$short,
        labels = wrap_dimension_labels(
          cfg$bot_labels,
          width = 18
        )
      ),
      class_label = factor(
        class_label,
        levels = levels
      )
    )

  y_min <- -1
  y_max <-  1

  # Österreich hat besonders lange Dimensionsbezeichnungen. Nur dort
  # werden die oberen Labels stärker umgebrochen und etwas kleiner gesetzt.
  top_labels_plot <- if (study == "AUT_2017") {
    c(
      "Anti-elitäre\nDemokratie",
      "Minimal-\npragmatische\nDemokratie",
      "Exklusionistische\nDemokratie"
    )
  } else {
    wrap_dimension_labels(
      cfg$top_labels,
      width = 20
    )
  }

  top_label_size <- if (study == "AUT_2017") 4.6 else 4.6
  bottom_label_size <- if (study == "AUT_2017") 13 else 15

  ann_df <- tibble(
    x     = seq_along(cfg$top_labels),
    label = top_labels_plot,
    y     = y_max + 0.11
  )

  wtd_n <- if ("n_wtd" %in% names(means)) {
    round(sum(means$n_wtd))
  } else {
    sum(means$n)
  }

  ggplot(
    df_long,
    aes(
      x     = dim_bot,
      y     = mean_value,
      group = class_label,
      color = class_label
    )
  ) +
    geom_hline(
      yintercept = 0,
      linetype   = "dashed",
      color      = "grey65",
      linewidth  = 0.55
    ) +
    geom_line(
      linewidth = 1.25
    ) +
    geom_point(
      size = 4.1
    ) +
    annotate(
      "text",
      x          = ann_df$x,
      y          = ann_df$y,
      label      = ann_df$label,
      size       = top_label_size,
      color      = "grey25",
      hjust      = 0.5,
      vjust      = 0.5,
      fontface   = "bold",
      lineheight = 0.9
    ) +
    scale_color_manual(
      values = pal,
      name   = "Latentes Profil"
    ) +
    scale_y_continuous(
      breaks = seq(-1, 1, 0.5)
    ) +
    coord_cartesian(
      ylim = c(y_min, y_max),
      clip = "off"
    ) +
    labs(
      title = paste0(
        study_name_map[study],
        " — LPA-Profilplot"
      ),
      subtitle = paste0(
        K, " latente Profile | ",
        var_lbl, " | ",
        "N = ", wtd_n, " | ",
        "Entropy = ", round(entropy, 3),
        " | ", weight_label[wtype]
      ),
      x = NULL,
      y = "Profilmittelwerte"
    ) +
    theme_minimal(
      base_size = 18
    ) +
    theme(
      plot.title = element_text(
        face = "bold",
        size = 22
      ),
      plot.subtitle = element_text(
        size       = 13,
        color      = "grey40",
        lineheight = 0.95
      ),

      axis.title.y = element_text(
        size   = 17,
        margin = margin(r = 10)
      ),
      axis.text.y = element_text(
        size = 15
      ),
      axis.text.x = element_text(
        face       = "bold",
        size       = bottom_label_size,
        lineheight = 0.9
      ),

      legend.position = "right",
      legend.title = element_text(
        face = "bold",
        size = 15
      ),
      legend.text = element_text(
        size       = 13,
        lineheight = 0.95
      ),
      legend.key.height = unit(
        0.8,
        "cm"
      ),
      legend.key.width = unit(
        0.6,
        "cm"
      ),

      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),

      plot.margin = margin(
        42, 14, 12, 14
      )
    )
}

# ----------------------------------------------------------
# 9B: Klassengroessen
# ----------------------------------------------------------

make_size_plot <- function(
    study,
    means = NULL,
    wtype = "unweighted",
    hide_x_labels = FALSE) {

  if (is.null(means)) {
    means <- profile_means_list[[study]]
  }

  K      <- chosen_solution[[study]]$classes
  pal    <- get_named_pal(study)
  levels <- get_label_levels(study)

  # Balken nach Profilgröße sortieren: größtes Profil links,
  # danach absteigend. Die Farblegende/Profilfarben bleiben an den
  # ursprünglichen Profilbezeichnungen ausgerichtet.
  size_order <- means %>%
    arrange(desc(pct), lpa_class) %>%
    pull(class_label) %>%
    as.character()

  # Nur für Österreich werden die langen Profilnamen enger umgebrochen.
  profile_wrap_width <- if (study == "AUT_2017") 18 else 24

  df <- means %>%
    mutate(
      class_label = factor(
        class_label,
        levels = levels
      ),
      class_label_plot = factor(
        wrap_profile_labels(
          class_label,
          width = profile_wrap_width
        ),
        levels = wrap_profile_labels(
          size_order,
          width = profile_wrap_width
        )
      ),
      pct_label = paste0(
        round(pct, 1), "%\n(n=", n, ")"
      )
    )

  size_axis_text <- if (study == "AUT_2017") 7.2 else 8

  ggplot(df,
         aes(x    = class_label_plot,
             y    = pct,
             fill = class_label)) +
    geom_col(width = 0.65,
             show.legend = FALSE) +
    geom_text(aes(label = pct_label),
              vjust    = -0.3,
              size     = 3.2,
              fontface = "bold") +
    scale_fill_manual(values = pal) +
    scale_y_continuous(
      limits = c(0, max(df$pct) * 1.3),
      labels = label_percent(scale = 1)
    ) +
    labs(
      title    = paste0(
        study_name_map[study],
        " — Profilgrößen"),
      subtitle = paste0(
        "Gesamt-N = ", sum(df$n), " | ",
        "Entropy = ",
        round(unique(df$entropy), 3),
        " | ", weight_label[wtype]),
      x = NULL,
      y = "Anteil (%)"
    ) +
    theme_minimal(base_size = 16) +
    theme(
      plot.title         = element_text(
        face = "bold"),
      plot.subtitle      = element_text(
        size = 10, color = "grey40"),
      axis.text.x        = element_text(
        size       = size_axis_text,
        hjust      = 0.5,
        lineheight = 0.85),
      axis.ticks.x       = element_blank(),
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_blank()
    ) +
    theme(
      axis.text.x = if (hide_x_labels) {
        element_blank()
      } else {
        element_text(
          size       = 8,
          hjust      = 0.5,
          lineheight = 0.85
        )
      }
    )
}

# ----------------------------------------------------------
# 9C: Posterior-Verteilung
# ----------------------------------------------------------

make_uncertainty_plot <- function(
    study,
    tbl,
    lbl,
    wtype = "unweighted") {

  pal     <- get_named_pal(study)
  levels  <- get_label_levels(study)
  var_lbl <- model_labels_long[
    as.character(
      chosen_solution[[study]]$model
    )
  ]

  df <- tbl %>%
    mutate(
      class_label = factor(
        lbl[as.character(lpa_class)],
        levels = levels
      )
    )

  # Profilspezifische Mediane. Sie werden nicht im Plot beschriftet,
  # sondern in Klammern an die jeweiligen Profilnamen der Legende angefügt.
  median_df <- df %>%
    filter(!is.na(lpa_posterior), !is.na(class_label)) %>%
    group_by(class_label) %>%
    summarise(
      median_posterior = median(lpa_posterior, na.rm = TRUE),
      .groups = "drop"
    )

  median_lookup <- setNames(
    label_number(
      accuracy = 0.01,
      decimal.mark = ","
    )(median_df$median_posterior),
    as.character(median_df$class_label)
  )

  legend_labels <- setNames(
    paste0(levels, " (Median: ", median_lookup[levels], ")"),
    levels
  )

  ggplot(df,
         aes(x     = lpa_posterior,
             fill  = class_label,
             color = class_label)) +
    geom_density(alpha     = 0.35,
                 linewidth = 0.7) +
    geom_vline(xintercept = 0.80,
               linetype   = "dashed",
               color      = "grey40") +
    annotate("text",
             x     = 0.80, y = Inf,
             label = "0,80",
             hjust = -0.2, vjust = 1.5,
             size  = 3, color = "grey40") +
    scale_fill_manual(
      values = pal,
      breaks = levels,
      labels = legend_labels,
      name   = "Latentes Profil"
    ) +
    scale_color_manual(
      values = pal,
      breaks = levels,
      labels = legend_labels,
      name   = "Latentes Profil"
    ) +
    scale_x_continuous(
      limits = c(0, 1.04),
      breaks = seq(0, 1, 0.2),
      labels = label_number(
        accuracy = 0.1,
        decimal.mark = ","
      ),
      expand = expansion(mult = c(0.01, 0.06))
    ) +
    coord_cartesian(clip = "off") +
    labs(
      title    = paste0(
        study_name_map[study],
        " — Klassifikationssicherheit"),
      subtitle = paste0(
        "gestrichelt = 0,80 | ",
        var_lbl,
        " | ", weight_label[wtype]),
      x = "Max. Posterior-Wahrscheinlichkeit",
      y = "Dichte",
      caption = paste0(
        "Dargestellt ist für jedes latente Profil die Verteilung der maximalen ",
        "posterioren Zugehörigkeitswahrscheinlichkeit der ihm zugeordneten Personen.\n",
        "Je weiter die Verteilung rechts liegt, desto eindeutiger ist die Klassenzuordnung.\n",
        "Die profilspezifischen Mediane sind in der Legende ausgewiesen."
      )
    ) +
    theme_minimal(base_size = 16) +
    theme(
      plot.title       = element_text(
        face = "bold"),
      plot.subtitle    = element_text(
        size = 12, color = "grey40"),
      plot.caption     = element_text(
        size = 8.5,
        color = "grey35",
        hjust = 0,
        lineheight = 1.05,
        margin = margin(t = 8)
      ),
      legend.position  = "right",
      legend.title     = element_text(
        face = "bold", size = 14),
      legend.text      = element_text(
        size = 9, lineheight = 0.9),
      panel.grid.minor = element_blank(),
      plot.margin      = margin(
        10, 28, 10, 10
      )
    )
}

# ----------------------------------------------------------
# 9D: Avg. Posterior je Klasse
# ----------------------------------------------------------

make_avg_posterior_plot <- function(
    study,
    tbl,
    lbl,
    wtype = "unweighted") {

  pal     <- get_named_pal(study)
  levels  <- get_label_levels(study)
  var_lbl <- model_labels_long[
    as.character(
      chosen_solution[[study]]$model
    )
  ]

  avg_tbl <- tbl %>%
    mutate(
      class_label = factor(
        lbl[as.character(lpa_class)],
        levels = levels
      )
    ) %>%
    group_by(class_label) %>%
    summarise(
      avg_post = mean(lpa_posterior,
                      na.rm = TRUE),
      n        = n(),
      .groups  = "drop"
    ) %>%
    mutate(
      class_label_plot = factor(
        wrap_profile_labels(class_label, width = 24),
        levels = wrap_profile_labels(levels, width = 24)
      )
    )

  ggplot(avg_tbl,
         aes(x    = class_label_plot,
             y    = avg_post,
             fill = class_label)) +
    geom_col(width = 0.65,
             show.legend = FALSE) +
    geom_text(
      aes(label = paste0(
        round(avg_post, 3),
        "\n(n=", n, ")"
      )),
      vjust    = -0.4,
      size     = 3.5,
      fontface = "bold"
    ) +
    geom_hline(yintercept = 0.80,
               linetype   = "dashed",
               color      = "grey40") +
    geom_hline(yintercept = 0.70,
               linetype   = "dotted",
               color      = "grey60") +
    scale_fill_manual(values = pal) +
    scale_y_continuous(
      limits = c(0, 1.15),
      breaks = seq(0, 1, 0.1),
      labels = label_number(accuracy = 0.1)
    ) +
    labs(
      title    = paste0(
        study_name_map[study],
        " — Durchschnittliche Posterior-Wahrscheinlichkeit nach Profil"),
      subtitle = paste0(
        "gestrichelt = 0,80 | gepunktet = 0,70 | ",
        var_lbl,
        " | ", weight_label[wtype]),
      x = NULL,
      y = "Durchschn. max. Posterior-Wahrscheinlichkeit"
    ) +
    theme_minimal(base_size = 16) +
    theme(
      plot.title         = element_text(
        face = "bold"),
      plot.subtitle      = element_text(
        size = 12, color = "grey40"),
      axis.text.x        = element_text(
        size       = 10,
        lineheight = 0.85),
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_blank()
    )
}

# ----------------------------------------------------------
# 9E: Posterior-Verteilung je Profil
# ----------------------------------------------------------

make_posterior_by_profile_plot <- function(
    study,
    tbl,
    lbl,
    wtype = "unweighted") {

  pal     <- get_named_pal(study)
  levels  <- get_label_levels(study)
  var_lbl <- model_labels_long[
    as.character(
      chosen_solution[[study]]$model
    )
  ]

  df <- tbl %>%
    mutate(
      class_label = factor(
        lbl[as.character(lpa_class)],
        levels = levels
      ),
      class_label_plot = factor(
        wrap_profile_labels(class_label, width = 30),
        levels = wrap_profile_labels(levels, width = 30)
      )
    )

  ggplot(df,
         aes(x     = lpa_posterior,
             fill  = class_label,
             color = class_label)) +
    geom_histogram(
      aes(y = after_stat(density)),
      bins     = 25,
      alpha    = 0.35,
      linewidth = 0.25,
      boundary = 0
    ) +
    geom_density(
      linewidth = 0.9,
      alpha     = 0.85
    ) +
    geom_vline(
      xintercept = 0.80,
      linetype   = "dashed",
      color      = "grey40",
      linewidth  = 0.6
    ) +
    facet_wrap(
      ~ class_label_plot,
      ncol = 2,
      scales = "fixed"
    ) +
    scale_fill_manual(
      values = pal,
      guide  = "none"
    ) +
    scale_color_manual(
      values = pal,
      guide  = "none"
    ) +
    scale_x_continuous(
      limits = c(0, 1),
      breaks = seq(0, 1, 0.2),
      labels = label_number(
        accuracy = 0.1,
        decimal.mark = ","
      )
    ) +
    scale_y_continuous(
      limits = c(0, 10),
      breaks = seq(0, 10, 2.5),
      labels = label_number(
        accuracy = 0.1,
        decimal.mark = ","
      ),
      expand = expansion(mult = c(0, 0.02))
    ) +
    labs(
      title = paste0(
        study_name_map[study],
        " — Posterior-Verteilungen nach Profil"
      ),
      subtitle = paste0(
        "Histogramm und Dichte der maximalen Posterior-Wahrscheinlichkeit | ",
        var_lbl,
        " | ", weight_label[wtype]
      ),
      x = "Max. Posterior-Wahrscheinlichkeit",
      y = "Dichte"
    ) +
    theme_minimal(base_size = 16) +
    theme(
      plot.title       = element_text(
        face = "bold"),
      plot.subtitle    = element_text(
        size = 12, color = "grey40"),
      strip.text       = element_text(
        face = "bold",
        size = 12,
        lineheight = 0.9),
      panel.grid.minor = element_blank()
    )
}

# ----------------------------------------------------------
# 9F: Posterior-Verteilung je Profil über alle Personen
# ----------------------------------------------------------

make_posterior_membership_all_plot <- function(
    study,
    tbl,
    lbl,
    wtype = "unweighted") {

  pal     <- get_named_pal(study)
  levels  <- get_label_levels(study)
  var_lbl <- model_labels_long[
    as.character(
      chosen_solution[[study]]$model
    )
  ]

  post_cols <- names(tbl) %>%
    stringr::str_subset("^posterior_class_")

  if (length(post_cols) == 0) {
    stop(
      "Keine posterior_class_* Spalten gefunden fuer ",
      study,
      ". Bitte 03_B_lpa_multi_init_scaled_midpoint.R erneut laufen lassen.",
      call. = FALSE
    )
  }

  df <- tbl %>%
    select(all_of(post_cols)) %>%
    pivot_longer(
      cols      = everything(),
      names_to  = "posterior_class",
      values_to = "posterior_probability"
    ) %>%
    mutate(
      lpa_class = stringr::str_remove(
        posterior_class,
        "^posterior_class_"
      ),
      class_label = factor(
        lbl[lpa_class],
        levels = levels
      ),
      class_label_plot = factor(
        wrap_profile_labels(class_label, width = 30),
        levels = wrap_profile_labels(levels, width = 30)
      )
    )

  ggplot(df,
         aes(x     = posterior_probability,
             fill  = class_label,
             color = class_label)) +
    geom_histogram(
      aes(y = after_stat(density)),
      bins      = 25,
      alpha     = 0.35,
      linewidth = 0.25,
      boundary  = 0
    ) +
    geom_density(
      linewidth = 0.9,
      alpha     = 0.85
    ) +
    facet_wrap(
      ~ class_label_plot,
      ncol   = 2,
      scales = "free_y"
    ) +
    scale_fill_manual(
      values = pal,
      guide  = "none"
    ) +
    scale_color_manual(
      values = pal,
      guide  = "none"
    ) +
    scale_x_continuous(
      limits = c(0, 1),
      breaks = seq(0, 1, 0.2),
      labels = label_number(
        accuracy = 0.1,
        decimal.mark = ","
      )
    ) +
    labs(
      title = paste0(
        study_name_map[study],
        " — Profilwahrscheinlichkeiten über alle Personen"
      ),
      subtitle = paste0(
        "Histogramm und Dichte der posterior_class_* Wahrscheinlichkeiten | ",
        var_lbl,
        " | ", weight_label[wtype]
      ),
      x = "Posterior-Wahrscheinlichkeit für das jeweilige Profil",
      y = "Dichte"
    ) +
    theme_minimal(base_size = 16) +
    theme(
      plot.title       = element_text(
        face = "bold"),
      plot.subtitle    = element_text(
        size = 12, color = "grey40"),
      strip.text       = element_text(
        face = "bold",
        size = 12,
        lineheight = 0.9),
      panel.grid.minor = element_blank()
    )
}

# ----------------------------------------------------------
# 9G: Kombinierter Größen- und Profilplot
# ----------------------------------------------------------

make_size_profile_combined <- function(
    study,
    means = NULL,
    wtype = "unweighted") {

  if (is.null(means)) {
    means <- profile_means_list[[study]]
  }

  combined_size_axis_text <- if (study == "AUT_2017") 11 else 14

  p_size <- make_size_plot(
    study, means, wtype,
    hide_x_labels = FALSE
  ) +
    labs(title = "Profilgrößen") +
    theme(
      plot.title = element_text(
        face = "bold", size = 14),
      plot.subtitle = element_blank(),
      axis.text.x = element_text(
        size = combined_size_axis_text,
        hjust = 0.5,
        lineheight = 0.82
      )
    )

  p_prof <- make_profile_plot(
    study, means, wtype
  ) +
    labs(title = "") +
    theme(
      plot.title = element_text(
        face = "bold", size = 14),
      plot.subtitle = element_blank(),
      legend.position = "none"
    )

  legend_combined <- get_legend(
    make_profile_plot(
      study, means, wtype
    ) +
      theme(
        legend.position  = "bottom",
        legend.direction = "horizontal",
        legend.title     = element_text(
          face = "bold", size = 12),
        legend.text      = element_text(
          size = 9,
          lineheight = 0.9)
      ) +
      guides(
        color = guide_legend(
          nrow = 2,
          byrow = TRUE,
          override.aes = list(
            linewidth = 1.4,
            size = 3
          )
        )
      )
  )

  title_combined <- ggdraw() +
    draw_label(
      paste0(
        study_name_map[study],
        " — Profilgrößen und Profilmittelwerte"
      ),
      fontface = "bold",
      size     = 16,
      x        = 0,
      hjust    = 0
    )

  subtitle_combined <- ggdraw() +
    draw_label(
      paste0(
        weight_label[wtype],
        " | harte Klassenzuordnung und Profile entlang der Profilmittelwerte"
      ),
      color = "grey40",
      size  = 14,
      x     = 0,
      hjust = 0
    )

  body_combined <- plot_grid(
    p_size,
    p_prof,
    nrow       = 1,
    rel_widths = c(1.25, 1.35),
    align      = "hv"
  )

  plot_grid(
    title_combined,
    subtitle_combined,
    body_combined,
    legend_combined,
    nrow        = 4,
    rel_heights = c(0.06, 0.04, 1, 0.22)
  )
}

# ----------------------------------------------------------
# 9H: Dimensionspaare — 2D Scatterplot-Matrix
#     Alle Dimensions-Kombinationen
# ----------------------------------------------------------

make_clr_pairs <- function(
    study,
    wtype = "unweighted") {

  cfg    <- study_vars[[study]]
  tbl    <- assignment_list[[study]]
  lbl    <- class_labels[[study]]
  K      <- chosen_solution[[study]]$classes
  pal    <- get_named_pal(study)
  levels <- get_label_levels(study)
  vars   <- cfg$vars
  short  <- cfg$short
  tlabs  <- cfg$top_labels
  n_dim  <- length(vars)

  # Daten vorbereiten
  df_plot <- tbl %>%
    select(lpa_class,
           all_of(vars)) %>%
    mutate(
      class_label = factor(
        lbl[as.character(lpa_class)],
        levels = levels
      )
    ) %>%
    rename_with(
      ~ short,
      all_of(vars)
    )

  # Alle Paare bestimmen
  pairs <- combn(n_dim, 2,
                 simplify = FALSE)

  plot_list <- lapply(pairs, function(p) {

    xv  <- short[p[1]]
    yv  <- short[p[2]]
    xl  <- tlabs[p[1]]
    yl  <- tlabs[p[2]]

    ggplot(df_plot,
           aes(x     = .data[[xv]],
               y     = .data[[yv]],
               color = class_label)) +
      geom_point(alpha = 0.35,
                 size  = 1.2) +
      geom_density_2d(
        linewidth = 0.5,
        alpha     = 0.7
      ) +
      scale_color_manual(
        values = pal,
        name   = "Latentes Profil",
        breaks = levels,
        labels = wrap_profile_labels(levels, width = 34)
      ) +
      labs(
        x = xl,
        y = yl
      ) +
      theme_minimal(base_size = 10) +
      theme(
        legend.position  = "none",
        panel.grid.minor = element_blank(),
        axis.title       = element_text(
          size = 8, face = "bold",
          lineheight = 0.85)
      )
  })

  # Legende separat extrahieren
  legend_plot <- get_legend(
    ggplot(df_plot,
           aes(x     = .data[[short[1]]],
               y     = .data[[short[2]]],
               color = class_label)) +
      geom_point() +
      scale_color_manual(
        values = pal,
        name   = "Latentes Profil",
        breaks = levels,
        labels = wrap_profile_labels(levels, width = 34)
      ) +
      theme_minimal() +
      theme(
        legend.position = "right",
        legend.title    = element_text(
          face = "bold", size = 10),
        legend.text     = element_text(
          size = 9, lineheight = 0.9)
      )
  )

  # Grid zusammenbauen
  # Bei 3 Dimensionen: 3 Paare
  # Anordnung: 2x2 Grid + Legende rechts
  pairs_grid <- plot_grid(
    plotlist = plot_list,
    nrow     = ceiling(
      length(plot_list) / 2
    ),
    align    = "hv"
  )

  title_clr <- ggdraw() +
    draw_label(
      paste0(
        study_name_map[study],
        " — Dimensionspaare | ",
        weight_label[wtype]
      ),
      fontface = "bold",
      size     = 13,
      x        = 0.5,
      hjust    = 0.5
    )

  subtitle_clr <- ggdraw() +
    draw_label(
      paste0(
        "Zweidimensionale Klassifikationsräume | ",
        "Punkte = Befragte | ",
        "Konturen = Dichte"
      ),
      color = "grey40",
      size  = 9,
      x     = 0.5,
      hjust = 0.5
    )

  full_plot <- plot_grid(
    title_clr,
    subtitle_clr,
    plot_grid(pairs_grid, legend_plot,
              nrow       = 1,
              rel_widths = c(1, 0.25)),
    nrow        = 3,
    rel_heights = c(0.07, 0.04, 1)
  )

  full_plot
}

###############################################################################
## 10) HAUPTSCHLEIFE
###############################################################################

results <- list()

for (study in studies) {

  cat("\n")
  cat("============================================================\n")
  cat("Verarbeite:", study, "\n")
  cat("============================================================\n")

  lbl <- class_labels[[study]]
  tbl <- assignment_list[[study]]

  for (wtype in weight_config[[study]]) {

    cat(sprintf("\n  -> %s\n", wtype))

    # Unterordner
    DIR_PLOTS_STUDY <- file.path(
      DIR_PLOTS, study, wtype
    )
    dir.create(DIR_PLOTS_STUDY,
               recursive    = TRUE,
               showWarnings = FALSE)

    # Aktuelle Mittelwerte
    key   <- paste0(study, "__", wtype)
    means <- profile_means_all[[key]]

    # -- Profilplot --
    p_prof <- make_profile_plot(
      study, means, wtype
    )
    ggsave(
      file.path(DIR_PLOTS_STUDY,
                paste0("profile_",
                       study, ".png")),
      p_prof,
      width = 11.5, height = 6, dpi = 300
    )
    cat("     ✓ profile\n")

    # -- Klassengroessen --
    p_size <- make_size_plot(
      study, means, wtype
    )
    ggsave(
      file.path(DIR_PLOTS_STUDY,
                paste0("sizes_",
                       study, ".png")),
      p_size,
      width = 12, height = 5.5, dpi = 300
    )
    cat("     ✓ sizes\n")

    # -- Kombinierter Plot: Profilgroessen + Profilmittelwerte --
    p_combined <- make_size_profile_combined(
      study, means, wtype
    )
    ggsave(
      file.path(DIR_PLOTS_STUDY,
                paste0("combined_profile_sizes_",
                       study, ".png")),
      p_combined,
      width = 16, height = 7.2, dpi = 300
    )
    cat("     ✓ combined_profile_sizes\n")

    # Uncertainty + Posterior:
    # nur ungewichtet (basiert auf
    # Posterior-Wahrscheinlichkeiten,
    # nicht auf Weights)
    if (wtype == "unweighted") {

      p_unc <- make_uncertainty_plot(
        study, tbl, lbl, wtype
      )
      ggsave(
        file.path(DIR_PLOTS_STUDY,
                  paste0("uncertainty_",
                         study, ".png")),
        p_unc,
        width = 11, height = 5, dpi = 300
      )
      cat("     ✓ uncertainty\n")

      p_post <- make_avg_posterior_plot(
        study, tbl, lbl, wtype
      )
      ggsave(
        file.path(DIR_PLOTS_STUDY,
                  paste0("avg_posterior_",
                         study, ".png")),
        p_post,
        width = 10, height = 5, dpi = 300
      )
      cat("     ✓ avg_posterior\n")

      p_post_by_profile <- make_posterior_by_profile_plot(
        study, tbl, lbl, wtype
      )
      ggsave(
        file.path(DIR_PLOTS_STUDY,
                  paste0("posterior_by_profile_",
                         study, ".png")),
        p_post_by_profile,
        width = 11.5, height = 7, dpi = 300
      )
      cat("     ✓ posterior_by_profile\n")

      # Klassifikationsdiagnostik je Profil (ungewichtet)
      posterior_diagnostics <- tbl %>%
        mutate(
          class_label = lbl[as.character(lpa_class)]
        ) %>%
        group_by(lpa_class, class_label) %>%
        summarise(
          n = n(),
          avg_posterior = mean(lpa_posterior, na.rm = TRUE),
          median_posterior = median(lpa_posterior, na.rm = TRUE),
          pct_posterior_ge_070 = mean(lpa_posterior >= 0.70, na.rm = TRUE) * 100,
          pct_posterior_ge_080 = mean(lpa_posterior >= 0.80, na.rm = TRUE) * 100,
          .groups = "drop"
        ) %>%
        mutate(
          across(c(avg_posterior, median_posterior), ~ round(.x, 3)),
          across(starts_with("pct_"), ~ round(.x, 1))
        )

      write_csv(
        posterior_diagnostics,
        file.path(
          DIR_TABLES_FINAL,
          paste0("lpa_posterior_diagnostics_", study, ".csv")
        )
      )
      cat("     ✓ posterior diagnostics CSV\n")

      p_post_all <- make_posterior_membership_all_plot(
        study, tbl, lbl, wtype
      )
      ggsave(
        file.path(DIR_PLOTS_STUDY,
                  paste0("posterior_membership_all_",
                         study, ".png")),
        p_post_all,
        width = 11.5, height = 7, dpi = 300
      )
      cat("     ✓ posterior_membership_all\n")

      # Dimensionspaare: nur ungewichtet
      p_clr <- make_clr_pairs(
        study, wtype
      )
      ggsave(
        file.path(DIR_PLOTS_STUDY,
                  paste0("clr_pairs_",
                         study, ".png")),
        p_clr,
        width  = 12,
        height = 8,
        dpi    = 300
      )
      cat("     ✓ clr_pairs\n")
    }

    # -- Summary-Tabelle --
    summary_tbl <- means %>%
      select(study, study_label,
             weight_type,
             lpa_class, class_label,
             n, pct, entropy,
             BIC, AIC, SABIC,
             ends_with("_mean"),
             ends_with("_sd")) %>%
      mutate(
        pct     = round(pct,     1),
        entropy = round(entropy, 3),
        BIC     = round(BIC,     1),
        AIC     = round(AIC,     1),
        SABIC   = round(SABIC,   1),
        across(ends_with("_mean"),
               ~ round(.x, 3)),
        across(ends_with("_sd"),
               ~ round(.x, 3))
      )

    write_csv(
      summary_tbl,
      file.path(
        DIR_TABLES_FINAL,
        paste0("lpa_summary_",
               study, "_",
               wtype, ".csv")
      )
    )
    cat("     ✓ summary CSV\n")
  }

  # Assignment mit Labels updaten
  # (einmalig, nicht je wtype)
  assignment_updated <- tbl %>%
    mutate(
      lpa_class_label = lbl[
        as.character(lpa_class)
      ]
    )
  write_csv(
    assignment_updated,
    file.path(
      DIR_TABLES_FINAL,
      paste0("lpa_assignment_",
             study, ".csv")
    )
  )

  results[[study]] <- list(
    entropy = unique(
      profile_means_list[[study]]$entropy
    ),
    n       = sum(
      profile_means_list[[study]]$n
    )
  )
}

###############################################################################
## 11) FERTIG
###############################################################################

cat("\n")
cat("============================================================\n")
cat("03_C_lpa_class_plots_scaled_midpoint_DE_v2_layout05_wide abgeschlossen.\n\n")
cat("Ordnerstruktur:\n")
cat("  outputs/plots/tidylpa_scaled_midpoint/plots/\n")
for (s in studies) {
  cat(sprintf("    %s/\n", s))
  for (wt in weight_config[[s]]) {
    cat(sprintf("      %s/\n", wt))
    cat(sprintf(
      "        profile_%s.png\n", s))
    cat(sprintf(
      "        sizes_%s.png\n", s))
    cat(sprintf(
      "        combined_profile_sizes_%s.png\n", s))
    if (wt == "unweighted") {
      cat(sprintf(
        "        uncertainty_%s.png\n", s))
      cat(sprintf(
        "        avg_posterior_%s.png\n", s))
      cat(sprintf(
        "        posterior_by_profile_%s.png\n", s))
      cat(sprintf(
        "        posterior_membership_all_%s.png\n", s))
      cat(sprintf(
        "        clr_pairs_%s.png\n", s))
    }
  }
}
cat("\nEntropy-Werte (ungewichtet):\n")
for (s in studies) {
  cat(sprintf("  %s: %.3f\n",
              s, results[[s]]$entropy))
}
cat("============================================================\n")
# @ende

# 01.17  Profildimensionen länderübergreifend vergleichen ----
# @schritt 01.17
source(if (file.exists("analysis/_activate_manuscript_exports.R")) "analysis/_activate_manuscript_exports.R" else "_activate_manuscript_exports.R")

###############################################################################
## DISS_2026 — 03_D: Dimensionsvergleich der latenten Einstellungsprofile
##
## Dieses Skript erzeugt die Tabellen für den Dimensionsvergleich sowie die
## zwei gesetzten fallvergleichenden Abbildungen. Es berechnet für jede
## Kombination aus Fall und Demokratiedimension fünf Kennwerte:
##
##   1) gewichtete mittlere Paardistanz,
##   2) Zustimmungsintensität,
##   3) Ablehnungsintensität,
##   4) Aktivierungswert,
##   5) gewichteten Gesamtmittelwert.
##
## Zusätzlich werden Rangtabellen für
##   a) Vergleiche der Dimensionen innerhalb eines Falls und
##   b) Vergleiche der Fälle innerhalb derselben Dimension
## ausgegeben.
##
## Abbildungen:
##   1) Profilmittelwerte im Fallvergleich
##   2) Grauzonenvergleich als Lollipop-Plot
##
## Voraussetzung:
##   Die ungewichteten Profilzusammenfassungen aus 03_C müssen vorliegen:
##
##   outputs/tables/tidylpa_scaled_midpoint/plots/
##     lpa_summary_AUT_2017_unweighted.csv
##     lpa_summary_DEU_2021_unweighted.csv
##     lpa_summary_GRC_2019_unweighted.csv
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(cowplot)
  library(scales)
  library(here)
})

###############################################################################
## 0) PFADE
###############################################################################

migration_table_cache <- Sys.getenv("DISS_MIGRATION_TABLE_CACHE", "")
DIR_TABLES_IN <- if (
  diss_manuscript_only_mode() && nzchar(migration_table_cache)
) {
  file.path(migration_table_cache, "tidylpa_scaled_midpoint", "plots")
} else {
  here("outputs", "tables", "tidylpa_scaled_midpoint", "plots")
}

DIR_TABLES_OUT <- here(
  "outputs", "tables", "tidylpa_scaled_midpoint",
  "cross_case_hypotheses"
)

DIR_PLOTS_OUT <- here(
  "outputs", "plots", "tidylpa_scaled_midpoint",
  "cross_case_hypotheses"
)

for (d in c(DIR_TABLES_OUT, DIR_PLOTS_OUT)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

###############################################################################
## 1) KONFIGURATION
###############################################################################

studies <- c("AUT_2017", "DEU_2021", "GRC_2019")

study_name_map <- c(
  AUT_2017 = "Österreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

# Die Bezeichnungen bleiben fallspezifisch:
# Österreich: anti-elitär und minimal-pragmatisch
# Deutschland/Griechenland: populistisch und pragmatisch
dimension_label_map <- tribble(
  ~study,     ~dimension_key, ~dimension_label,
  "AUT_2017", "POP_AE",       "Anti-elitär",
  "AUT_2017", "PRG_MPRG",     "Minimal-pragmatisch",
  "AUT_2017", "EXCL",         "Exklusionistisch",
  "DEU_2021", "POP_AE",       "Populistisch",
  "DEU_2021", "PRG_MPRG",     "Pragmatisch",
  "DEU_2021", "EXCL",         "Exklusionistisch",
  "GRC_2019", "POP_AE",       "Populistisch",
  "GRC_2019", "PRG_MPRG",     "Pragmatisch",
  "GRC_2019", "EXCL",         "Exklusionistisch"
)

dimension_order <- c("POP_AE", "PRG_MPRG", "EXCL")

hypothesis_dimension <- tribble(
  ~study,     ~dimension_key,
  "AUT_2017", "EXCL",
  "DEU_2021", "PRG_MPRG",
  "GRC_2019", "POP_AE"
)


# Profilbezeichnungen der Grauzonen
grey_zone_labels <- c(
  AUT_2017 = "exklusionistisch und anti-elitär geneigte Grauzone",
  DEU_2021 = "pragmatisch geneigte Grauzone",
  GRC_2019 = "populistisch geneigte Grauzone"
)

# Profilfarben für die beiden Abbildungen
class_colors <- c(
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

hypothesis_fill <- c(
  AUT_2017 = "#D55E00",
  DEU_2021 = "#009E73",
  GRC_2019 = "#CC79A7"
)

axis_labels_by_study <- list(
  AUT_2017 = c(
    "Anti-elitäre\nDimension",
    "Minimal-pragmatische\nDimension",
    "Exklusionistische\nDimension"
  ),
  DEU_2021 = c(
    "Populistische\nDimension",
    "Pragmatische\nDimension",
    "Exklusionistische\nDimension"
  ),
  GRC_2019 = c(
    "Populistische\nDimension",
    "Pragmatische\nDimension",
    "Exklusionistische\nDimension"
  )
)

###############################################################################
## 2) DATEN LADEN UND HARMONISIEREN
###############################################################################

read_summary <- function(study_id) {
  path <- file.path(
    DIR_TABLES_IN,
    paste0("lpa_summary_", study_id, "_unweighted.csv")
  )

  if (!file.exists(path)) {
    stop(
      "Eingabedatei fehlt: ", path,
      "\nBitte zuerst das 03_C-Skript vollständig ausführen.",
      call. = FALSE
    )
  }

  read_csv(path, show_col_types = FALSE)
}

summary_raw <- map_dfr(studies, read_summary)

required_columns <- c("study", "lpa_class", "class_label", "pct")
missing_columns <- setdiff(required_columns, names(summary_raw))

if (length(missing_columns) > 0) {
  stop(
    "In den Eingabedateien fehlen folgende Spalten: ",
    paste(missing_columns, collapse = ", "),
    call. = FALSE
  )
}

profile_long <- summary_raw %>%
  mutate(
    study = as.character(study),
    profile_share_raw = pct / 100
  ) %>%
  pivot_longer(
    cols = matches("^(AE|POP|MPRG|PRG|EXCL)_mean$"),
    names_to = "source_dimension",
    values_to = "profile_mean"
  ) %>%
  mutate(
    dimension_key = case_when(
      source_dimension %in% c("AE_mean", "POP_mean") ~ "POP_AE",
      source_dimension %in% c("MPRG_mean", "PRG_mean") ~ "PRG_MPRG",
      source_dimension == "EXCL_mean" ~ "EXCL",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(
    study %in% studies,
    !is.na(dimension_key),
    !is.na(profile_mean),
    !is.na(profile_share_raw)
  ) %>%
  # Falls die Prozentanteile aufgrund von Rundung nicht exakt 100 ergeben,
  # werden sie innerhalb jedes Falls auf Summe 1 normiert.
  group_by(study) %>%
  mutate(
    profile_share = profile_share_raw / sum(
      profile_share_raw[!duplicated(lpa_class)],
      na.rm = TRUE
    )
  ) %>%
  ungroup() %>%
  left_join(
    dimension_label_map,
    by = c("study", "dimension_key")
  ) %>%
  mutate(
    study_label = unname(study_name_map[study]),
    dimension_key = factor(dimension_key, levels = dimension_order),
    profile_label_plot = paste0(
      class_label, " (",
      number(pct, accuracy = 0.1, decimal.mark = ","), " %)"
    ),
    profile_color = unname(class_colors[class_label])
  )

if (any(is.na(profile_long$dimension_label))) {
  stop(
    "Mindestens eine Dimension konnte keinem fallspezifischen Namen zugeordnet werden.",
    call. = FALSE
  )
}

if (any(is.na(profile_long$profile_color))) {
  missing_labels <- profile_long %>%
    filter(is.na(profile_color)) %>%
    distinct(class_label) %>%
    pull(class_label)

  stop(
    "Für folgende Profile fehlen Farben: ",
    paste(missing_labels, collapse = ", "),
    call. = FALSE
  )
}

###############################################################################
## 3) DEFINITION DER FÜNF KENNWERTE
###############################################################################

## 3.1 Gewichtete mittlere Paardistanz
##
## Für jedes Profilpaar i und j wird auf einer Dimension zunächst der absolute
## Abstand der beiden Profilmittelwerte berechnet:
##
##   d_ij = |x_i - x_j|
##
## Dieser Abstand wird mit dem Produkt der Profilanteile gewichtet:
##
##   w_ij = p_i * p_j
##
## Die gewichtete mittlere Paardistanz lautet:
##
##                      Summe_{i<j}(w_ij * d_ij)
##   D_ld = ------------------------------------------------
##                           Summe_{i<j}(w_ij)
##
## Interpretation:
##   Je größer D_ld, desto stärker unterscheiden sich die substanziell
##   relevanten Profile auf der betreffenden Dimension. Durch die Gewichtung
##   bestimmen kleine Randprofile das Ergebnis weniger stark als große Profile.
##
##
## 3.2 Zustimmungsintensität
##
## Nur positive Profilmittelwerte gehen in das Maß ein:
##
##   Z_ld = Summe_k p_k * max(x_k, 0)
##
## Interpretation:
##   Je größer Z_ld, desto stärker und breiter ist die betreffende Perspektive
##   in zustimmender Richtung in der Bevölkerung verankert.
##
##
## 3.3 Ablehnungsintensität
##
## Nur negative Profilmittelwerte gehen als positive Beträge in das Maß ein:
##
##   A_ld = Summe_k p_k * max(-x_k, 0)
##
## Interpretation:
##   Je größer A_ld, desto stärker und breiter ist die betreffende Perspektive
##   in ablehnender Richtung in der Bevölkerung verankert.
##
##
## 3.4 Aktivierungswert
##
## Positive und negative Ausprägungen werden unabhängig von ihrer Richtung
## über ihren absoluten Betrag berücksichtigt:
##
##   V_ld = Summe_k p_k * |x_k|
##        = Z_ld + A_ld
##
## Interpretation:
##   Je größer V_ld, desto stärker ist die Bevölkerung auf dieser Dimension
##   insgesamt positioniert. Der Wert unterscheidet nicht zwischen Zustimmung
##   und Ablehnung.
##
##
## 3.5 Gewichteter Gesamtmittelwert
##
##   M_ld = Summe_k p_k * x_k
##        = Z_ld - A_ld
##
## Interpretation:
##   Positive Werte zeigen eine durchschnittlich zustimmende, negative Werte
##   eine durchschnittlich ablehnende Ausrichtung. Ein Wert nahe null kann
##   allerdings entweder geringe Aktivierung oder eine Balance aus starker
##   Zustimmung und starker Ablehnung bedeuten. Deshalb wird M_ld stets
##   gemeinsam mit dem Aktivierungswert und der Paardistanz interpretiert.

###############################################################################
## 4) PAARWEISE DISTANZEN BERECHNEN
###############################################################################

make_pairwise_distances <- function(dat) {
  dat <- dat %>%
    arrange(lpa_class) %>%
    distinct(lpa_class, .keep_all = TRUE)

  if (nrow(dat) < 2) {
    stop(
      "Für mindestens eine Fall-Dimensions-Kombination wurden weniger als ",
      "zwei Profile gefunden.",
      call. = FALSE
    )
  }

  pairs <- combn(seq_len(nrow(dat)), 2)

  tibble(
    profile_1 = dat$class_label[pairs[1, ]],
    profile_2 = dat$class_label[pairs[2, ]],
    mean_1 = dat$profile_mean[pairs[1, ]],
    mean_2 = dat$profile_mean[pairs[2, ]],
    share_1 = dat$profile_share[pairs[1, ]],
    share_2 = dat$profile_share[pairs[2, ]],
    absolute_distance = abs(mean_1 - mean_2),
    pair_weight = share_1 * share_2,
    weighted_distance_component = absolute_distance * pair_weight
  )
}

pairwise_distances <- profile_long %>%
  group_by(
    study, study_label, dimension_key, dimension_label
  ) %>%
  group_modify(~ make_pairwise_distances(.x)) %>%
  ungroup()

pairwise_summary <- pairwise_distances %>%
  group_by(
    study, study_label, dimension_key, dimension_label
  ) %>%
  summarise(
    weighted_mean_pairwise_distance =
      sum(weighted_distance_component) / sum(pair_weight),
    n_profile_pairs = n(),
    .groups = "drop"
  )

###############################################################################
## 5) RICHTUNG, VERBREITUNG UND AKTIVIERUNG BERECHNEN
###############################################################################

direction_metrics <- profile_long %>%
  group_by(
    study, study_label, dimension_key, dimension_label
  ) %>%
  summarise(
    n_profiles = n_distinct(lpa_class),

    # Summe der positiven, mit Profilanteilen gewichteten Mittelwerte
    approval_intensity = sum(
      profile_share * pmax(profile_mean, 0)
    ),

    # Summe der negativen Beträge, mit Profilanteilen gewichtet
    rejection_intensity = sum(
      profile_share * pmax(-profile_mean, 0)
    ),

    # Gewichtete absolute Ausprägung unabhängig von der Richtung
    activation_value = sum(
      profile_share * abs(profile_mean)
    ),

    # Gerichteter profilgrößengewichteter Gesamtmittelwert
    weighted_overall_mean = sum(
      profile_share * profile_mean
    ),

    .groups = "drop"
  )

###############################################################################
## 6) GEMEINSAME HAUPTTABELLE
###############################################################################

dimension_metrics <- direction_metrics %>%
  left_join(
    pairwise_summary,
    by = c(
      "study", "study_label", "dimension_key", "dimension_label"
    )
  ) %>%
  left_join(
    hypothesis_dimension %>%
      mutate(hypothesis_relevant = TRUE),
    by = c("study", "dimension_key")
  ) %>%
  mutate(
    hypothesis_relevant = replace_na(hypothesis_relevant, FALSE),

    # Algebraische Kontrollidentitäten:
    activation_check =
      activation_value - (approval_intensity + rejection_intensity),

    mean_check =
      weighted_overall_mean -
      (approval_intensity - rejection_intensity)
  ) %>%
  arrange(
    factor(study, levels = studies),
    dimension_key
  )

# Sicherheitsprüfung der beiden Identitäten:
stopifnot(
  all(abs(dimension_metrics$activation_check) < 1e-10),
  all(abs(dimension_metrics$mean_check) < 1e-10)
)

dimension_metrics_output <- dimension_metrics %>%
  transmute(
    Fall = study_label,
    Dimension = dimension_label,
    `Gewichtete mittlere Paardistanz` =
      weighted_mean_pairwise_distance,
    Zustimmungsintensität = approval_intensity,
    Ablehnungsintensität = rejection_intensity,
    Aktivierungswert = activation_value,
    `Gewichteter Gesamtmittelwert` = weighted_overall_mean,
    `Hypothesenrelevante Dimension` = hypothesis_relevant
  )

write_csv(
  dimension_metrics_output,
  file.path(
    DIR_TABLES_OUT,
    "lpa_dimension_metrics_main.csv"
  )
)

###############################################################################
## 7) WITHIN-CASE-RÄNGE
###############################################################################

# Diese Tabelle ordnet innerhalb jedes Falls die drei Dimensionen.
#
# Rang 1 bedeutet:
#   - höchste Differenzierung bei der gewichteten Paardistanz,
#   - höchste positive Verbreitung bei der Zustimmungsintensität,
#   - höchste negative Verbreitung bei der Ablehnungsintensität,
#   - höchste allgemeine Positionierung beim Aktivierungswert.
#
# Beim gewichteten Gesamtmittelwert werden zwei Ränge ausgewiesen:
#   - Rang Zustimmung: vom positivsten zum negativsten Mittelwert,
#   - Rang Ablehnung: vom negativsten zum positivsten Mittelwert.

within_case_ranks <- dimension_metrics %>%
  group_by(study, study_label) %>%
  mutate(
    rank_differentiation_within_case =
      min_rank(desc(weighted_mean_pairwise_distance)),
    rank_approval_within_case =
      min_rank(desc(approval_intensity)),
    rank_rejection_within_case =
      min_rank(desc(rejection_intensity)),
    rank_activation_within_case =
      min_rank(desc(activation_value)),
    rank_overall_mean_approval_within_case =
      min_rank(desc(weighted_overall_mean)),
    rank_overall_mean_rejection_within_case =
      min_rank(weighted_overall_mean)
  ) %>%
  ungroup() %>%
  transmute(
    Fall = study_label,
    Dimension = dimension_label,
    `Rang Differenzierung innerhalb des Falls` =
      rank_differentiation_within_case,
    `Rang Zustimmungsintensität innerhalb des Falls` =
      rank_approval_within_case,
    `Rang Ablehnungsintensität innerhalb des Falls` =
      rank_rejection_within_case,
    `Rang Aktivierung innerhalb des Falls` =
      rank_activation_within_case,
    `Rang gerichteter Mittelwert: Zustimmung` =
      rank_overall_mean_approval_within_case,
    `Rang gerichteter Mittelwert: Ablehnung` =
      rank_overall_mean_rejection_within_case
  )

write_csv(
  within_case_ranks,
  file.path(
    DIR_TABLES_OUT,
    "lpa_dimension_metrics_within_case_ranks.csv"
  )
)

###############################################################################
## 8) CROSS-CASE-RÄNGE
###############################################################################

# Diese Tabelle vergleicht für jede inhaltlich korrespondierende Dimension
# die drei Fälle miteinander.
#
# Achtung:
#   Die erste Dimension heißt in Österreich "Anti-elitär", in Deutschland und
#   Griechenland "Populistisch". Ebenso ist die österreichische
#   minimal-pragmatische Dimension nicht vollständig identisch mit der
#   pragmatischen Dimension der beiden anderen Fälle. Die Rangbildung ist
#   rechnerisch möglich, muss aber im Text unter dieser konzeptionellen
#   Einschränkung interpretiert werden.

cross_case_ranks <- dimension_metrics %>%
  group_by(dimension_key) %>%
  mutate(
    rank_differentiation_cross_case =
      min_rank(desc(weighted_mean_pairwise_distance)),
    rank_approval_cross_case =
      min_rank(desc(approval_intensity)),
    rank_rejection_cross_case =
      min_rank(desc(rejection_intensity)),
    rank_activation_cross_case =
      min_rank(desc(activation_value)),
    rank_overall_mean_approval_cross_case =
      min_rank(desc(weighted_overall_mean)),
    rank_overall_mean_rejection_cross_case =
      min_rank(weighted_overall_mean)
  ) %>%
  ungroup() %>%
  transmute(
    Vergleichsdimension = case_when(
      dimension_key == "POP_AE" ~
        "Populistisch / anti-elitär",
      dimension_key == "PRG_MPRG" ~
        "Pragmatisch / minimal-pragmatisch",
      dimension_key == "EXCL" ~
        "Exklusionistisch"
    ),
    Fall = study_label,
    `Fallspezifische Dimensionsbezeichnung` = dimension_label,
    `Rang Differenzierung im Fallvergleich` =
      rank_differentiation_cross_case,
    `Rang Zustimmungsintensität im Fallvergleich` =
      rank_approval_cross_case,
    `Rang Ablehnungsintensität im Fallvergleich` =
      rank_rejection_cross_case,
    `Rang Aktivierung im Fallvergleich` =
      rank_activation_cross_case,
    `Rang gerichteter Mittelwert: Zustimmung` =
      rank_overall_mean_approval_cross_case,
    `Rang gerichteter Mittelwert: Ablehnung` =
      rank_overall_mean_rejection_cross_case
  )

write_csv(
  cross_case_ranks,
  file.path(
    DIR_TABLES_OUT,
    "lpa_dimension_metrics_cross_case_ranks.csv"
  )
)

###############################################################################
## 9) AUSFÜHRLICHE PAARWEISE PRÜFTABELLE
###############################################################################

pairwise_output <- pairwise_distances %>%
  transmute(
    Fall = study_label,
    Dimension = dimension_label,
    `Profil 1` = profile_1,
    `Profil 2` = profile_2,
    `Mittelwert Profil 1` = mean_1,
    `Mittelwert Profil 2` = mean_2,
    `Anteil Profil 1` = share_1,
    `Anteil Profil 2` = share_2,
    `Absolute Paardistanz` = absolute_distance,
    Paargewicht = pair_weight,
    `Gewichteter Distanzbeitrag` = weighted_distance_component
  )

write_csv(
  pairwise_output,
  file.path(
    DIR_TABLES_OUT,
    "lpa_dimension_metrics_pairwise_details.csv"
  )
)

###############################################################################
## 10) DEUTSCHLAND-/EXCEL-KOMPATIBLE VERSION DER HAUPTTABELLE
###############################################################################

# Diese zusätzliche Datei verwendet Semikolon als Feldtrenner und Komma als
# Dezimalzeichen. Dadurch werden Werte wie -0,466 in deutschsprachigen
# Tabellenkalkulationsprogrammen nicht fälschlich als -466 importiert.

dimension_metrics_output_de <- dimension_metrics_output %>%
  mutate(
    across(
      where(is.numeric),
      ~ format(
        .x,
        decimal.mark = ",",
        scientific = FALSE,
        trim = TRUE,
        digits = 10
      )
    )
  )

write_delim(
  dimension_metrics_output_de,
  file.path(
    DIR_TABLES_OUT,
    "lpa_dimension_metrics_main_de.csv"
  ),
  delim = ";",
  na = ""
)


###############################################################################
## 11) PROFILMITTELWERTE IM FALLVERGLEICH
###############################################################################

make_profile_panel <- function(study_id) {
  dat <- profile_long %>%
    filter(study == study_id) %>%
    mutate(
      axis_id = as.integer(dimension_key)
    ) %>%
    arrange(lpa_class, axis_id)

  labels_this_study <- axis_labels_by_study[[study_id]]

  salient_key <- hypothesis_dimension %>%
    filter(study == study_id) %>%
    pull(dimension_key)

  salient_x <- match(salient_key, dimension_order)

  pal <- dat %>%
    distinct(profile_label_plot, profile_color) %>%
    deframe()

  # Die äußeren Hervorhebungsrechtecke werden an die sichtbaren x-Grenzen
  # geklemmt. Andernfalls verwirft scale_x_continuous() das gesamte Rechteck,
  # sobald xmin (Griechenland) oder xmax (Österreich) außerhalb des Limits liegt.
  highlight_rect <- tibble(
    xmin = max(0.7, salient_x - 0.45),
    xmax = min(3.3, salient_x + 0.45),
    ymin = -1,
    ymax = 1
  )

  ggplot(dat, aes(x = axis_id, y = profile_mean)) +
    geom_rect(
      data = highlight_rect,
      aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
      inherit.aes = FALSE,
      fill = unname(hypothesis_fill[study_id]),
      alpha = 0.13,
      colour = NA
    ) +
    geom_hline(yintercept = 0, linewidth = 0.45, colour = "grey35") +
    geom_line(
      aes(
        group = lpa_class,
        colour = profile_label_plot
      ),
      linewidth = 0.85,
      lineend = "round"
    ) +
    geom_point(
      aes(
        colour = profile_label_plot,
        size = pct
      ),
      alpha = 0.95
    ) +
    scale_colour_manual(values = pal, drop = FALSE) +
    scale_size_continuous(
      range = c(2.5, 6.5),
      breaks = c(10, 20, 30, 40, 50, 60),
      labels = label_number(suffix = " %", decimal.mark = ",")
    ) +
    scale_x_continuous(
      breaks = 1:3,
      labels = labels_this_study,
      limits = c(0.7, 3.3),
      expand = expansion(mult = 0)
    ) +
    scale_y_continuous(
      limits = c(-1, 1),
      breaks = seq(-1, 1, by = 0.25),
      labels = label_number(decimal.mark = ",", accuracy = 0.01)
    ) +
    labs(
      title = unname(study_name_map[study_id]),
      x = NULL,
      y = if (study_id == studies[1]) "Profilmittelwert" else NULL,
      colour = NULL,
      size = "Profilanteil"
    ) +
    theme_minimal(base_size = 18) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      plot.title = element_text(face = "bold", hjust = 0.5, size = 16),
      axis.text.x = element_text(face = "bold", size = 14),
      legend.position = "bottom",
      legend.box = "vertical",
      legend.text = element_text(size = 13),
      plot.margin = margin(8, 16, 8, 16)
    ) +
    guides(
      colour = guide_legend(
        ncol = 1,
        override.aes = list(linewidth = 1.1, size = 2.8)
      ),
      size = "none"
    )
}

profile_panels <- map(studies, make_profile_panel)

p_profile_grid <- plot_grid(
  plotlist = profile_panels,
  nrow = 1,
  align = "hv",
  axis = "tb"
)

p_profile_comparison <- ggdraw() +
  draw_plot(p_profile_grid, x = 0, y = 0, width = 1, height = 0.90) +
  draw_label(
    "Profilmittelwerte im Fallvergleich",
    x = 0.02, y = 0.992,
    hjust = 0, vjust = 1,
    fontface = "bold", size = 18
  ) +
  draw_label(
    paste(
      "Die Linien verbinden die drei Profilmittelwerte;",
      "die Hinterlegung markiert die jeweils hypothesenrelevante Dimension."
    ),
    x = 0.02, y = 0.952,
    hjust = 0, vjust = 1,
    size = 16
  )

ggsave(
  file.path(DIR_PLOTS_OUT, "02_profile_means_point_line_comparison.png"),
  p_profile_comparison,
  width = 20, height = 9.5, dpi = 320,
  bg = "white"
)

###############################################################################
## 12) GRAUZONENKENNWERTE UND LOLLIPOP-PLOT
###############################################################################

grey_zone_metrics <- profile_long %>%
  filter(class_label == unname(grey_zone_labels[study])) %>%
  group_by(study, study_label, class_label, pct) %>%
  summarise(
    mean_absolute_distance_from_zero = mean(abs(profile_mean)),
    max_absolute_distance_from_zero = max(abs(profile_mean)),
    rms_distance_from_zero = sqrt(mean(profile_mean^2)),
    .groups = "drop"
  ) %>%
  mutate(
    classic_grey_zone_score = 1 - mean_absolute_distance_from_zero
  )

write_csv(
  grey_zone_metrics,
  file.path(DIR_TABLES_OUT, "lpa_cross_case_grey_zone_metrics.csv")
)

grey_plot_long <- grey_zone_metrics %>%
  select(
    study, study_label, class_label, pct,
    mean_absolute_distance_from_zero,
    max_absolute_distance_from_zero
  ) %>%
  pivot_longer(
    cols = c(
      mean_absolute_distance_from_zero,
      max_absolute_distance_from_zero,
      pct
    ),
    names_to = "metric",
    values_to = "value"
  ) %>%
  mutate(
    metric = recode(
      metric,
      mean_absolute_distance_from_zero =
        "Mittlere absolute Distanz vom Nullpunkt",
      max_absolute_distance_from_zero =
        "Maximale absolute Distanz vom Nullpunkt",
      pct = "Profilanteil in Prozent"
    ),
    metric = factor(
      metric,
      levels = c(
        "Mittlere absolute Distanz vom Nullpunkt",
        "Maximale absolute Distanz vom Nullpunkt",
        "Profilanteil in Prozent"
      )
    ),
    study_label = factor(
      study_label,
      levels = rev(unname(study_name_map[studies]))
    ),
    value_label = if_else(
      metric == "Profilanteil in Prozent",
      paste0(number(value, accuracy = 0.1, decimal.mark = ","), " %"),
      number(value, accuracy = 0.01, decimal.mark = ",")
    )
  )

p_grey_zone <- ggplot(
  grey_plot_long,
  aes(y = study_label, x = value)
) +
  geom_segment(
    aes(x = 0, xend = value, yend = study_label),
    linewidth = 1.0,
    colour = "grey65",
    lineend = "round"
  ) +
  geom_point(
    size = 5.2,
    colour = "grey40"
  ) +
  geom_text(
    aes(label = value_label),
    hjust = -0.35,
    size = 5.0
  ) +
  facet_wrap(~ metric, scales = "free_x", nrow = 1) +
  scale_x_continuous(
    expand = expansion(mult = c(0, 0.22))
  ) +
  labs(
    title = "Vergleich der Grauzonenprofile",
    subtitle = paste(
      "Kleine Distanzwerte sprechen für schwache inhaltliche Konturierung;",
      "der Profilanteil beschreibt die empirische Reichweite der Grauzone."
    ),
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 18) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold", size = 16),
    axis.text.y = element_text(face = "bold", size = 15),
    axis.text.x = element_text(size = 13),
    plot.title = element_text(face = "bold", size = 20),
    plot.subtitle = element_text(size = 16),
    plot.margin = margin(12, 28, 12, 18)
  )

ggsave(
  file.path(DIR_PLOTS_OUT, "05_grey_zone_comparison_lollipop.png"),
  p_grey_zone,
  width = 18, height = 7.2, dpi = 320,
  bg = "white"
)

###############################################################################
## 13) KONTROLLAUSGABE
###############################################################################

print(
  dimension_metrics_output %>%
    mutate(
      across(
        where(is.numeric),
        ~ round(.x, 3)
      )
    ),
  n = Inf
)

cat("\nErstellt:\n")
cat("  lpa_dimension_metrics_main.csv\n")
cat("  lpa_dimension_metrics_main_de.csv\n")
cat("  lpa_dimension_metrics_within_case_ranks.csv\n")
cat("  lpa_dimension_metrics_cross_case_ranks.csv\n")
cat("  lpa_dimension_metrics_pairwise_details.csv\n")
cat("  lpa_cross_case_grey_zone_metrics.csv\n")
cat("  02_profile_means_point_line_comparison.png\n")
cat("  05_grey_zone_comparison_lollipop.png\n\n")
# @ende

# kontext-01  Profilgrafiken für Kapitel 8 ----
# @schritt kontext-01
###############################################################################
## Kapitel 08: Manuskriptplots harmonisieren
##
## Das Skript liest ausschließlich bereits erzeugte LPA-Tabellen ein. Es
## schätzt keine Modelle neu und verändert keine Analyseergebnisse.
##
## Modi:
##   python3 replikation.py schritt kontext-01 variants
##     -> drei Profilplot-Varianten im Vorschauordner
##
##   python3 replikation.py schritt kontext-01 final
##     -> ausgewählte Variante und alle übrigen Kapitel-08-Abbildungen im
##        Manuskriptordner
##
##   python3 replikation.py schritt kontext-01 labels-deu
##     -> nur die beiden deutschen Grafiken und den Fallvergleich aktualisieren
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(cowplot)
  library(scales)
  library(here)
})
source("analysis/_figure_labels.R")
ggsave <- diss_editorial_ggsave

mode <- commandArgs(trailingOnly = TRUE)
mode <- if (length(mode) == 0) "final" else tail(mode, 1)

if (!mode %in% c("variants", "final", "labels-deu")) {
  stop("Modus muss 'variants', 'final' oder 'labels-deu' sein.", call. = FALSE)
}

studies <- c("AUT_2017", "DEU_2021", "GRC_2019")

study_name_map <- c(
  AUT_2017 = "Österreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

model_labels <- c(
  AUT_2017 = "gleiche Varianzen, gleiche Kovarianzen",
  DEU_2021 = "freie Varianzen, keine Kovarianzen",
  GRC_2019 = "freie Varianzen, keine Kovarianzen"
)

study_config <- list(
  AUT_2017 = list(
    short = c("AE", "MPRG", "EXCL"),
    top = c(
      "Anti-elitäre\nDemokratie",
      "Minimal-\npragmatische\nDemokratie",
      "Exklusionistische\nDemokratie"
    ),
    bottom = c(
      "Anti-anti-\nelitär",
      "Anti-minimal-\npragmatisch",
      "Anti-\nexklusionistisch"
    ),
    salient = 3,
    salient_fill = "#E69F00"
  ),
  DEU_2021 = list(
    short = c("POP", "PRG", "EXCL"),
    top = c(
      "Populistische\nDemokratie",
      "Pragmatische\nDemokratie",
      "Exklusionistische\nDemokratie"
    ),
    bottom = c(
      "Anti-\npopulistisch",
      "Anti-\npragmatisch",
      "Anti-\nexklusionistisch"
    ),
    salient = 2,
    salient_fill = "#009E73"
  ),
  GRC_2019 = list(
    short = c("POP", "PRG", "EXCL"),
    top = c(
      "Populistische\nDemokratie",
      "Pragmatische\nDemokratie",
      "Exklusionistische\nDemokratie"
    ),
    bottom = c(
      "Anti-\npopulistisch",
      "Anti-\npragmatisch",
      "Anti-\nexklusionistisch"
    ),
    salient = 1,
    salient_fill = "#CC79A7"
  )
)

class_colors <- c(
  "exklusionistisch und anti-elitär geneigte Grauzone" = "#999999",
  "anti-anti-elitäre Minimalpragmatiker" = "#56B4E9",
  "anti-exklusionistische Minimalpragmatiker" = "#0072B2",
  "anti-elitäre und exklusionistische Minimalpragmatiker" = "#E69F00",
  "anti-populistische Pragmatiker" = "#009E73",
  "exklusionistisch geneigte Populisten" = "#D55E00",
  "pragmatisch geneigte Grauzone" = "#999999",
  "Pragmatisten" = "#009E73",
  "populistisch geneigte Grauzone" = "#999999",
  "exklusionistisch geneigte und anti-pragmatische Populisten" = "#E69F00"
)

table_dir <- here(
  "outputs", "tables", "tidylpa_scaled_midpoint", "plots"
)

manuscript_dir <- here(
  "figures", "manuscript", "plots", "tidylpa_scaled_midpoint"
)

preview_dir <- here(
  "analysis", "figure_harmonization", "ch08_profile_variants"
)

dir.create(preview_dir, recursive = TRUE, showWarnings = FALSE)

# Redaktionelle Bezeichnung nur für die Darstellung vereinheitlichen.
# Gespeicherte Tabellen, Modelle und Klassenzuordnungen bleiben unverändert.
display_profile_label <- function(x) {
  stringr::str_replace_all(
    x,
    fixed("exklusionistisch neigende Populisten"),
    "exklusionistisch geneigte Populisten"
  )
}

read_summary <- function(study) {
  readr::read_csv(
    file.path(table_dir, paste0("lpa_summary_", study, "_unweighted.csv")),
    show_col_types = FALSE
  ) |>
    mutate(class_label = display_profile_label(class_label))
}

read_assignment <- function(study) {
  readr::read_csv(
    file.path(table_dir, paste0("lpa_assignment_", study, ".csv")),
    show_col_types = FALSE
  ) |>
    mutate(lpa_class_label = display_profile_label(lpa_class_label))
}

palette_for <- function(means) {
  labels <- means |> arrange(lpa_class) |> pull(class_label)
  setNames(unname(class_colors[labels]), labels)
}

wrap_profiles <- function(x, study) {
  width <- if (study == "AUT_2017") 18 else 24
  stringr::str_wrap(x, width = width)
}

profile_long <- function(study, means) {
  cfg <- study_config[[study]]

  means |>
    select(lpa_class, class_label, ends_with("_mean")) |>
    pivot_longer(
      cols = ends_with("_mean"),
      names_to = "dimension",
      values_to = "mean_value"
    ) |>
    mutate(
      dimension = str_remove(dimension, "_mean"),
      axis_id = match(dimension, cfg$short),
      axis_label = factor(axis_id, levels = 1:3, labels = cfg$bottom),
      class_label = factor(
        class_label,
        levels = means |> arrange(lpa_class) |> pull(class_label)
      )
    )
}

make_profile_panel <- function(study, means, line_width, point_size) {
  cfg <- study_config[[study]]
  pal <- palette_for(means)
  dat <- profile_long(study, means)
  top_annotations <- tibble(x = 1:3, y = 1.11, label = cfg$top)
  bottom_size <- if (study == "AUT_2017") 13 else 15

  ggplot(
    dat,
    aes(
      x = axis_label,
      y = mean_value,
      group = class_label,
      colour = class_label
    )
  ) +
    geom_hline(
      yintercept = 0,
      linetype = "dashed",
      colour = "grey65",
      linewidth = 0.55
    ) +
    geom_line(linewidth = line_width, lineend = "round") +
    geom_point(size = point_size) +
    geom_text(
      data = top_annotations,
      aes(x = x, y = y, label = label),
      inherit.aes = FALSE,
      size = 4.6,
      colour = "grey25",
      fontface = "bold",
      lineheight = 0.9
    ) +
    scale_colour_manual(values = pal, name = "Latentes Profil") +
    scale_y_continuous(breaks = seq(-1, 1, 0.5)) +
    coord_cartesian(ylim = c(-1, 1), clip = "off") +
    labs(x = NULL, y = "Profilmittelwerte") +
    theme_minimal(base_size = 18) +
    theme(
      axis.title.y = element_text(size = 17, margin = margin(r = 10)),
      axis.text.y = element_text(size = 15),
      axis.text.x = element_text(
        face = "bold",
        size = bottom_size,
        lineheight = 0.9
      ),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      legend.position = "none",
      plot.margin = margin(42, 14, 12, 14)
    )
}

make_size_panel <- function(study, means, percent_size) {
  pal <- palette_for(means)
  size_order <- means |>
    arrange(desc(pct), lpa_class) |>
    pull(class_label)
  x_size <- if (study == "AUT_2017") 11 else 14

  dat <- means |>
    mutate(
      class_label = factor(
        class_label,
        levels = means |> arrange(lpa_class) |> pull(class_label)
      ),
      class_label_plot = factor(
        wrap_profiles(as.character(class_label), .env$study),
        levels = wrap_profiles(size_order, .env$study)
      ),
      pct_label = paste0(
        formatC(pct, format = "f", digits = 1, decimal.mark = ","),
        " %\n(n = ", n, ")"
      )
    )

  ggplot(dat, aes(x = class_label_plot, y = pct, fill = class_label)) +
    geom_col(width = 0.65, show.legend = FALSE) +
    geom_text(
      aes(label = pct_label),
      vjust = -0.28,
      size = percent_size,
      fontface = "bold",
      lineheight = 0.95
    ) +
    scale_fill_manual(values = pal) +
    scale_y_continuous(
      limits = c(0, max(dat$pct) * 1.31),
      labels = label_percent(scale = 1, decimal.mark = ",")
    ) +
    labs(title = "Profilgrößen", x = NULL, y = "Anteil (%)") +
    theme_minimal(base_size = 16) +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      axis.text.x = element_text(
        size = x_size,
        hjust = 0.5,
        lineheight = 0.82
      ),
      axis.ticks.x = element_blank(),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank()
    )
}

make_combined <- function(study, line_width, point_size, percent_size) {
  means <- read_summary(study)
  pal <- palette_for(means)
  # Die vier langen österreichischen Profilnamen benötigen im Satz eine
  # gezielte Vergrößerung; die übrigen Fälle bleiben unverändert.
  legend_text_size <- 14

  size_plot <- make_size_panel(study, means, percent_size)
  profile_plot <- make_profile_panel(study, means, line_width, point_size)

  legend_plot <- ggplot(
    profile_long(study, means),
    aes(
      x = axis_label,
      y = mean_value,
      group = class_label,
      colour = class_label
    )
  ) +
    geom_line(linewidth = line_width) +
    geom_point(size = point_size) +
    scale_colour_manual(values = pal, name = "Latentes Profil") +
    guides(
      colour = guide_legend(
        nrow = 2,
        byrow = TRUE,
        override.aes = list(linewidth = line_width, size = point_size)
      )
    ) +
    theme_void() +
    theme(
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.title = element_text(face = "bold", size = 12),
      legend.text = element_text(size = legend_text_size, lineheight = 0.9)
    )

  # cowplot baut zur Extraktion neben der Legende auch die unsichtbaren
  # Panel-Layer. Deren Warnungen betreffen ausschließlich diese verworfenen
  # Panel-Grobs, nicht die Daten oder die ausgegebene Legende.
  legend <- suppressWarnings(
    cowplot::get_plot_component(legend_plot, "guide-box-bottom")
  )

  title <- ggdraw() +
    draw_label(
      paste0(study_name_map[[study]], " — Profilgrößen und Profilmittelwerte"),
      fontface = "bold",
      size = 16,
      x = 0,
      hjust = 0
    )

  subtitle <- ggdraw() +
    draw_label(
      "ungewichtet | harte Klassenzuordnung und Profile entlang der Profilmittelwerte",
      colour = "grey40",
      size = 14,
      x = 0,
      hjust = 0
    )

  body <- plot_grid(
    size_plot,
    profile_plot,
    nrow = 1,
    rel_widths = c(1.25, 1.35),
    align = "hv"
  )

  plot_grid(
    title,
    subtitle,
    body,
    legend,
    nrow = 4,
    rel_heights = c(0.06, 0.04, 1, 0.22)
  )
}

make_uncertainty <- function(study) {
  assignment <- read_assignment(study)
  means <- read_summary(study)
  pal <- palette_for(means)
  levels <- means |> arrange(lpa_class) |> pull(class_label)
  legend_title_size <- if (study == "AUT_2017") 16 else 15
  legend_text_size <- if (study == "AUT_2017") 14 else 12

  dat <- assignment |>
    mutate(class_label = factor(lpa_class_label, levels = levels))

  medians <- dat |>
    group_by(class_label) |>
    summarise(median = median(lpa_posterior, na.rm = TRUE), .groups = "drop")

  median_lookup <- setNames(
    label_number(accuracy = 0.01, decimal.mark = ",")(medians$median),
    as.character(medians$class_label)
  )

  legend_labels <- setNames(
    paste0(levels, " (Median: ", median_lookup[levels], ")"),
    levels
  )

  ggplot(
    dat,
    aes(x = lpa_posterior, fill = class_label, colour = class_label)
  ) +
    geom_density(alpha = 0.32, linewidth = 1.05) +
    geom_vline(
      xintercept = 0.80,
      linetype = "dashed",
      colour = "grey40",
      linewidth = 0.8
    ) +
    annotate(
      "text",
      x = 0.80,
      y = Inf,
      label = "0,80",
      hjust = -0.2,
      vjust = 1.5,
      size = 4.3,
      colour = "grey40"
    ) +
    scale_fill_manual(
      values = pal,
      breaks = levels,
      labels = legend_labels,
      name = "Latentes Profil"
    ) +
    scale_colour_manual(values = pal, guide = "none") +
    scale_x_continuous(
      limits = c(0, 1.04),
      breaks = seq(0, 1, 0.2),
      labels = label_number(accuracy = 0.1, decimal.mark = ","),
      expand = expansion(mult = c(0.01, 0.06))
    ) +
    coord_cartesian(clip = "off") +
    labs(
      title = paste0(study_name_map[[study]], " — Klassifikationssicherheit"),
      subtitle = paste0(
        "gestrichelt = 0,80 | ", model_labels[[study]], " | ungewichtet"
      ),
      x = "Max. Posterior-Wahrscheinlichkeit",
      y = "Dichte",
      caption = paste0(
        "Lesehilfe: Dargestellt ist für jedes Profil die Verteilung der maximalen posterioren ",
        "Zugehörigkeitswahrscheinlichkeit.\n",
        "Je weiter die Verteilung rechts liegt, desto eindeutiger ist die Klassenzuordnung.\n",
        "Die profilspezifischen Mediane stehen in der Legende."
      )
    ) +
    theme_minimal(base_size = 18) +
    theme(
      plot.title = element_text(face = "bold", size = 22),
      plot.subtitle = element_text(size = 14, colour = "grey40"),
      axis.title = element_text(size = 17),
      axis.text = element_text(size = 15),
      plot.caption = element_text(
        # Entspricht der Lesehilfe der Kapitel-09-Einzelplots.
        size = 15.2,
        colour = "grey35",
        hjust = 0,
        lineheight = 1.05,
        margin = margin(t = 10)
      ),
      legend.position = "right",
      legend.title = element_text(face = "bold", size = legend_title_size),
      legend.text = element_text(size = legend_text_size, lineheight = 0.9),
      panel.grid.minor = element_blank(),
      plot.margin = margin(12, 30, 12, 12)
    )
}

make_cross_case <- function(line_width, point_size) {
  all_means <- map_dfr(studies, read_summary)

  make_panel <- function(study) {
    means <- all_means |> filter(.data$study == .env$study)
    cfg <- study_config[[study]]
    pal <- palette_for(means)

    dat <- profile_long(study, means) |>
      left_join(
        means |> select(lpa_class, pct),
        by = "lpa_class"
      ) |>
      mutate(profile_label_plot = paste0(
        stringr::str_wrap(as.character(class_label), width = 38), " (",
        formatC(
          pct,
          format = "f",
          digits = 1,
          decimal.mark = ","
        ),
        " %)"
      ))

    pal_plot <- dat |>
      distinct(profile_label_plot, class_label) |>
      transmute(
        profile_label_plot,
        colour = unname(pal[as.character(class_label)])
      ) |>
      tibble::deframe()

    rect <- tibble(
      xmin = cfg$salient - 0.45,
      xmax = cfg$salient + 0.45,
      ymin = -1,
      ymax = 1
    )

    ggplot(dat, aes(x = axis_id, y = mean_value)) +
      geom_rect(
        data = rect,
        aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
        inherit.aes = FALSE,
        fill = cfg$salient_fill,
        alpha = 0.13
      ) +
      geom_hline(yintercept = 0, linewidth = 0.55, colour = "grey35") +
      geom_line(
        aes(group = lpa_class, colour = profile_label_plot),
        linewidth = line_width,
        lineend = "round"
      ) +
      geom_point(
        aes(colour = profile_label_plot, size = pct),
        alpha = 0.98
      ) +
      scale_colour_manual(values = pal_plot, drop = FALSE) +
      scale_size_continuous(range = c(point_size - 1.5, point_size + 2.5)) +
      scale_x_continuous(
        breaks = 1:3,
        labels = str_replace_all(cfg$top, "Demokratie", "Dimension"),
        expand = expansion(mult = 0)
      ) +
      scale_y_continuous(
        breaks = seq(-1, 1, 0.25),
        labels = label_number(decimal.mark = ",", accuracy = 0.01)
      ) +
      coord_cartesian(
        xlim = c(0.55, 3.45),
        ylim = c(-1, 1),
        clip = "off"
      ) +
      labs(
        title = study_name_map[[study]],
        x = NULL,
        y = if (study == studies[[1]]) "Profilmittelwert" else NULL,
        colour = NULL
      ) +
      theme_minimal(base_size = 18) +
      theme(
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        plot.title = element_text(face = "bold", hjust = 0.5, size = 16),
        axis.text.x = element_text(face = "bold", size = 12, lineheight = 0.9),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        legend.position = "bottom",
        legend.box = "vertical",
        legend.text = element_text(size = 10.5, lineheight = 0.9),
        plot.margin = margin(8, 22, 8, 22)
      ) +
      guides(
        colour = guide_legend(
          ncol = 1,
          override.aes = list(linewidth = line_width, size = point_size)
        ),
        size = "none"
      )
  }

  panels <- map(studies, make_panel)
  grid <- plot_grid(plotlist = panels, nrow = 1, align = "hv", axis = "tb")

  ggdraw() +
    draw_plot(grid, x = 0, y = 0, width = 1, height = 0.90) +
    draw_label(
      "Profilmittelwerte im Fallvergleich",
      x = 0.02,
      y = 0.992,
      hjust = 0,
      vjust = 1,
      fontface = "bold",
      size = 18
    ) +
    draw_label(
      paste(
        "Die Linien verbinden die drei Profilmittelwerte;",
        "die Hinterlegung markiert die jeweils hypothesenrelevante Dimension."
      ),
      x = 0.02,
      y = 0.952,
      hjust = 0,
      vjust = 1,
      size = 14
    )
}

variants <- tribble(
  ~variant, ~line_width, ~point_size, ~percent_size,
  "A_ausgangsnah", 1.35, 4.4, 3.4,
  "B_moderat",      1.80, 5.4, 4.2,
  "C_markant",      2.25, 6.4, 5.0
)

save_png <- function(plot, file, width = 16, height = 7.2) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  ggsave(
    filename = file,
    plot = plot,
    width = width,
    height = height,
    dpi = 300,
    bg = "white"
  )
}

if (mode == "variants") {
  pwalk(
    variants,
    function(variant, line_width, point_size, percent_size) {
      for (study in studies) {
        save_png(
          make_combined(study, line_width, point_size, percent_size),
          file.path(preview_dir, paste0(study, "_", variant, ".png"))
        )
      }
    }
  )

  message("Varianten gespeichert unter: ", preview_dir)
}

if (mode %in% c("final", "labels-deu")) {
  # Nach Prüfung im gerenderten A4-PDF ausgewählte markante Variante: In der
  # verkleinerten Druckdarstellung sind ihre Markierungen am besten lesbar,
  # während die unveränderten Textgrößen weiterhin das visuelle Raster führen.
  selected <- variants |> filter(variant == "C_markant")
  line_width <- selected$line_width[[1]]
  point_size <- selected$point_size[[1]]
  percent_size <- selected$percent_size[[1]]

  render_studies <- if (mode == "labels-deu") "DEU_2021" else studies
  for (study in render_studies) {
    study_out <- file.path(manuscript_dir, "plots", study, "unweighted")

    save_png(
      make_combined(study, line_width, point_size, percent_size),
      file.path(study_out, paste0("combined_profile_sizes_", study, ".png"))
    )
    message("  ✓ Profilplot: ", study)

    save_png(
      make_uncertainty(study),
      file.path(study_out, paste0("uncertainty_", study, ".png"))
    )
    message("  ✓ Klassifikationssicherheit: ", study)
  }

  # Die drei separaten Panel-Legenden erzeugen beim Zusammenbau mit cowplot
  # Warnungen für verworfene Hilfs-Layer. Die zugrunde liegenden Paneldaten
  # wurden zuvor vollständig auf fehlende Werte geprüft.
  suppressWarnings(
    save_png(
      make_cross_case(line_width, point_size),
      file.path(
        manuscript_dir,
        "cross_case_hypotheses",
        "02_profile_means_point_line_comparison.png"
      ),
      width = 16,
      height = 8.1
    )
  )
  message("  ✓ Fallvergleich")

  message("Finale Kapitel-08-Abbildungen gespeichert unter: ", manuscript_dir)
}
# @ende

# kontext-02  Ergänzende LPA-Grafiken ----
# @schritt kontext-02
###############################################################################
## Anhang RQ2: LPA-Diagnostikplots im Layout von Kapitel 08
##
## Das Skript liest ausschließlich bereits erzeugte Ergebnistabellen ein.
## Es schätzt keine Modelle neu und verändert keine Analyseergebnisse.
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(cowplot)
  library(scales)
  library(here)
})
source("analysis/_figure_labels.R")
ggsave <- diss_editorial_ggsave

studies <- c("AUT_2017", "DEU_2021", "GRC_2019")

study_name_map <- c(
  AUT_2017 = "Österreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

model_labels_long <- c(
  AUT_2017 = "gleiche Varianzen, gleiche Kovarianzen",
  DEU_2021 = "freie Varianzen, keine Kovarianzen",
  GRC_2019 = "freie Varianzen, keine Kovarianzen"
)

study_config <- list(
  AUT_2017 = list(
    vars = c(
      "Anti_Elitist_score_scaled_midpoint",
      "Minimal_PRG_score_scaled_midpoint",
      "EXCL_score_scaled_midpoint"
    ),
    short = c("AE", "MPRG", "EXCL"),
    labels = c(
      "Anti-elitäre Demokratie",
      "Minimal-pragmatische Demokratie",
      "Exklusionistische Demokratie"
    )
  ),
  DEU_2021 = list(
    vars = c(
      "POPU_score_scaled_midpoint",
      "PRG_score_scaled_midpoint",
      "EXCL_score_scaled_midpoint"
    ),
    short = c("POP", "PRG", "EXCL"),
    labels = c(
      "Populistische Demokratie",
      "Pragmatische Demokratie",
      "Exklusionistische Demokratie"
    )
  ),
  GRC_2019 = list(
    vars = c(
      "POPU_score_scaled_midpoint",
      "PRG_score_scaled_midpoint",
      "EXCL_score_scaled_midpoint"
    ),
    short = c("POP", "PRG", "EXCL"),
    labels = c(
      "Populistische Demokratie",
      "Pragmatische Demokratie",
      "Exklusionistische Demokratie"
    )
  )
)

class_colors <- c(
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

model_colors <- c(
  "Gleiche Varianzen / Keine Kovarianzen" = "#2166AC",
  "Freie Varianzen / Keine Kovarianzen" = "#D6604D",
  "Gleiche Varianzen / Gleiche Kovarianzen" = "#4DAC26",
  "Freie Varianzen / Freie Kovarianzen" = "#8B008B"
)

scenario_colors <- c(
  "Jitter-Prüfung (SD = 0,01)" = "#F8766D",
  "Seed-Prüfung" = "#00BFC4"
)

table_root <- here("outputs", "tables", "tidylpa_scaled_midpoint")
figure_root <- here(
  "figures", "manuscript", "plots", "tidylpa_scaled_midpoint"
)

theme_appendix <- function(base_size = 18) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title = element_text(face = "bold", size = 22),
      plot.subtitle = element_text(size = 14, colour = "grey40"),
      plot.caption = element_text(
        size = 12,
        colour = "grey35",
        hjust = 0,
        lineheight = 1.05,
        margin = margin(t = 10)
      ),
      axis.title = element_text(size = 17),
      axis.text = element_text(size = 14),
      strip.text = element_text(face = "bold", size = 15, lineheight = 0.9),
      legend.title = element_text(face = "bold", size = 14),
      legend.text = element_text(size = 12, lineheight = 0.9),
      panel.grid.minor = element_blank(),
      legend.position = "bottom",
      plot.background = element_rect(fill = "white", colour = NA),
      panel.background = element_rect(fill = "white", colour = NA),
      plot.margin = margin(12, 24, 12, 12)
    )
}

save_png <- function(plot, filename, width = 16, height = 8.1) {
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  ggsave(
    filename = filename,
    plot = plot,
    width = width,
    height = height,
    dpi = 300,
    bg = "white"
  )
  message("  ✓ ", filename)
}

read_summary <- function(study) {
  readr::read_csv(
    file.path(
      table_root, "plots", paste0("lpa_summary_", study, "_unweighted.csv")
    ),
    show_col_types = FALSE
  )
}

read_assignment <- function(study) {
  readr::read_csv(
    file.path(table_root, "plots", paste0("lpa_assignment_", study, ".csv")),
    show_col_types = FALSE
  )
}

profile_palette <- function(study) {
  levels <- read_summary(study) |>
    arrange(lpa_class) |>
    pull(class_label)
  setNames(unname(class_colors[levels]), levels)
}

###############################################################################
## 1) Fit-Indizes
###############################################################################

make_fit_plot <- function(study) {
  dat <- readr::read_csv(
    file.path(table_root, "fit", paste0("fit_indices_", study, ".csv")),
    show_col_types = FALSE
  ) |>
    select(variance_structure, Classes, AIC, BIC, SABIC, Entropie = Entropy) |>
    pivot_longer(
      cols = c(BIC, AIC, SABIC, Entropie),
      names_to = "index",
      values_to = "value"
    ) |>
    filter(!is.na(value)) |>
    mutate(
      index = factor(index, levels = c("BIC", "AIC", "SABIC", "Entropie")),
      variance_structure = factor(
        variance_structure,
        levels = names(model_colors)
      )
    )

  ggplot(
    dat,
    aes(
      x = Classes,
      y = value,
      colour = variance_structure,
      linetype = variance_structure,
      group = variance_structure
    )
  ) +
    geom_line(linewidth = 1.25) +
    geom_point(size = 4.2) +
    facet_wrap(~ index, scales = "free_y", ncol = 2) +
    scale_x_continuous(breaks = 1:5) +
    scale_colour_manual(values = model_colors, drop = TRUE) +
    labs(
      title = paste0(study_name_map[[study]], " — Fit-Indizes"),
      subtitle = paste0(
        "G = 1–5 | niedrigere BIC-, AIC- und SABIC-Werte sowie höhere Entropie sind günstiger"
      ),
      x = "Anzahl der Profile (G)",
      y = "Wert",
      colour = "Modellspezifikation",
      linetype = "Modellspezifikation"
    ) +
    theme_appendix() +
    theme(
      legend.box = "vertical",
      legend.key.width = unit(1.4, "cm")
    ) +
    guides(
      colour = guide_legend(nrow = 2, byrow = TRUE),
      linetype = guide_legend(nrow = 2, byrow = TRUE)
    )
}

for (study in studies) {
  save_png(
    make_fit_plot(study),
    file.path(figure_root, "fit", paste0("fit_indices_", study, ".png")),
    height = 9.6
  )
}

###############################################################################
## 2) Stabilität konkurrierender Lösungen in Deutschland
###############################################################################

recode_scenario <- function(x) {
  dplyr::recode(
    x,
    "Jitter-Pruefung (SD = 0.01)" = "Jitter-Prüfung (SD = 0,01)",
    "Seed-Pruefung" = "Seed-Prüfung",
    .default = x
  )
}

candidate_runs <- readr::read_csv(
  file.path(
    table_root, "deu_solution_diagnostics", "deu_candidate_stability_runs.csv"
  ),
  show_col_types = FALSE
) |>
  filter(converged) |>
  mutate(scenario_label = recode_scenario(scenario_label))

candidate_theme <- theme_appendix() +
  theme(
    axis.text.y = element_text(size = 13, lineheight = 0.9),
    legend.title = element_blank()
  )

p_candidate_ari <- candidate_runs |>
  mutate(candidate_label = fct_reorder(candidate_label, ARI, .fun = median)) |>
  ggplot(aes(x = candidate_label, y = ARI, colour = scenario_label)) +
  geom_boxplot(width = 0.55, outlier.alpha = 0.5, linewidth = 0.8) +
  geom_jitter(width = 0.08, alpha = 0.30, size = 2) +
  coord_flip(ylim = c(0, 1)) +
  scale_colour_manual(values = scenario_colors) +
  labs(
    title = "Deutschland 2021 — Stabilität konkurrierender LPA-Lösungen",
    subtitle = "Adjusted Rand Index gegenüber der jeweils modellspezifischen Referenzlösung",
    x = NULL,
    y = "Adjusted Rand Index",
    colour = NULL,
    caption = paste(
      "ARI = 1 bedeutet eine identische Profilzuordnung.",
      "Die Profilnummern wurden vor dem Vergleich anhand der Profilmittelwerte ausgerichtet."
    )
  ) +
  candidate_theme

save_png(
  p_candidate_ari,
  file.path(
    figure_root, "deu_solution_diagnostics", "deu_candidate_stability_ari.png"
  )
)

p_candidate_distance <- candidate_runs |>
  mutate(
    candidate_label = fct_reorder(
      candidate_label,
      mean_class_distance,
      .fun = median,
      .desc = TRUE
    )
  ) |>
  ggplot(
    aes(
      x = candidate_label,
      y = mean_class_distance,
      colour = scenario_label
    )
  ) +
  geom_boxplot(width = 0.55, outlier.alpha = 0.5, linewidth = 0.8) +
  geom_jitter(width = 0.08, alpha = 0.30, size = 2) +
  coord_flip() +
  scale_colour_manual(values = scenario_colors) +
  labs(
    title = "Deutschland 2021 — Stabilität der Profilmittelwerte",
    subtitle = paste(
      "Mittlere Distanz der replizierten Profilzentren zur jeweils",
      "modellspezifischen Referenzlösung"
    ),
    x = NULL,
    y = "Mittlere Distanz",
    colour = NULL,
    caption = "Niedrigere Werte zeigen eine stabilere Lage der Profilzentren an."
  ) +
  candidate_theme

save_png(
  p_candidate_distance,
  file.path(
    figure_root,
    "deu_solution_diagnostics",
    "deu_candidate_mean_distances.png"
  )
)

###############################################################################
## 3) Stabilität der finalen Lösungen im Fallvergleich
###############################################################################

stability_runs <- readr::read_csv(
  file.path(table_root, "stability", "lpa_stability_runs.csv"),
  show_col_types = FALSE
) |>
  filter(converged) |>
  mutate(
    scenario_label = recode_scenario(scenario_label),
    study_label = factor(
      study_label,
      levels = c("Deutschland 2021", "Griechenland 2019", "Österreich 2017")
    )
  )

p_stability_ari <- ggplot(
  stability_runs,
  aes(x = scenario_label, y = ARI, colour = scenario_label)
) +
  geom_boxplot(width = 0.55, outlier.alpha = 0.5, linewidth = 0.8) +
  geom_jitter(width = 0.08, alpha = 0.35, size = 2) +
  facet_wrap(~ study_label, nrow = 1) +
  coord_cartesian(ylim = c(0, 1)) +
  scale_colour_manual(values = scenario_colors) +
  labs(
    title = "Stabilität der LPA-Profilzuordnung",
    subtitle = "Adjusted Rand Index gegenüber der finalen Referenzlösung",
    x = NULL,
    y = "Adjusted Rand Index",
    colour = NULL,
    caption = paste(
      "ARI = 1 bedeutet eine identische Profilzuordnung.",
      "Die Profilnummern wurden vor dem Vergleich anhand der Profilmittelwerte ausgerichtet."
    )
  ) +
  theme_appendix() +
  theme(axis.text.x = element_blank(), legend.title = element_blank())

save_png(
  p_stability_ari,
  file.path(figure_root, "stability", "lpa_stability_ari.png")
)

p_stability_distance <- ggplot(
  stability_runs,
  aes(x = scenario_label, y = mean_class_distance, colour = scenario_label)
) +
  geom_boxplot(width = 0.55, outlier.alpha = 0.5, linewidth = 0.8) +
  geom_jitter(width = 0.08, alpha = 0.35, size = 2) +
  facet_wrap(~ study_label, nrow = 1) +
  scale_colour_manual(values = scenario_colors) +
  labs(
    title = "Stabilität der Profilmittelwerte",
    subtitle = "Mittlere Distanz der replizierten Profilzentren zur finalen Referenzlösung",
    x = NULL,
    y = "Mittlere Distanz",
    colour = NULL,
    caption = "Niedrigere Werte zeigen eine stabilere Lage der Profilzentren an."
  ) +
  theme_appendix() +
  theme(axis.text.x = element_blank(), legend.title = element_blank())

save_png(
  p_stability_distance,
  file.path(figure_root, "stability", "lpa_stability_mean_distances.png")
)

###############################################################################
## 4) Profilwahrscheinlichkeiten über alle Personen
###############################################################################

make_posterior_all <- function(study) {
  assignment <- read_assignment(study)
  summary <- read_summary(study)
  levels <- summary |>
    arrange(lpa_class) |>
    pull(class_label)
  label_lookup <- setNames(summary$class_label, summary$lpa_class)
  palette <- profile_palette(study)

  dat <- assignment |>
    select(starts_with("posterior_class_")) |>
    pivot_longer(
      everything(),
      names_to = "posterior_class",
      values_to = "posterior_probability"
    ) |>
    mutate(
      lpa_class = str_remove(posterior_class, "^posterior_class_"),
      class_label = factor(label_lookup[lpa_class], levels = levels),
      class_label_plot = factor(
        str_wrap(as.character(class_label), width = 32),
        levels = str_wrap(levels, width = 32)
      )
    )

  ggplot(
    dat,
    aes(
      x = posterior_probability,
      fill = class_label,
      colour = class_label
    )
  ) +
    geom_histogram(
      aes(y = after_stat(density)),
      bins = 25,
      alpha = 0.35,
      linewidth = 0.35,
      boundary = 0
    ) +
    geom_density(linewidth = 1.25, alpha = 0.85) +
    facet_wrap(~ class_label_plot, ncol = 2, scales = "free_y") +
    scale_fill_manual(values = palette, guide = "none") +
    scale_colour_manual(values = palette, guide = "none") +
    scale_x_continuous(
      limits = c(0, 1),
      breaks = seq(0, 1, 0.2),
      labels = label_number(accuracy = 0.1, decimal.mark = ",")
    ) +
    labs(
      title = paste0(
        study_name_map[[study]],
        " — Profilwahrscheinlichkeiten über alle Personen"
      ),
      subtitle = paste0(
        "Histogramm und Dichte der posterioren Zugehörigkeitswahrscheinlichkeiten | ",
        model_labels_long[[study]],
        " | ungewichtet"
      ),
      x = "Posteriorwahrscheinlichkeit für das jeweilige Profil",
      y = "Dichte"
    ) +
    theme_appendix() +
    theme(legend.position = "none")
}

###############################################################################
## 5) Zweidimensionale Profilräume
###############################################################################

make_dimension_pairs <- function(study) {
  cfg <- study_config[[study]]
  assignment <- read_assignment(study)
  summary <- read_summary(study)
  levels <- summary |>
    arrange(lpa_class) |>
    pull(class_label)
  palette <- profile_palette(study)

  dat <- assignment |>
    select(lpa_class_label, all_of(cfg$vars)) |>
    mutate(class_label = factor(lpa_class_label, levels = levels)) |>
    select(-lpa_class_label) |>
    rename_with(~ cfg$short, all_of(cfg$vars))

  pairs <- combn(seq_along(cfg$short), 2, simplify = FALSE)

  panels <- map(pairs, function(pair) {
    x_var <- cfg$short[pair[[1]]]
    y_var <- cfg$short[pair[[2]]]

    ggplot(
      dat,
      aes(x = .data[[x_var]], y = .data[[y_var]], colour = class_label)
    ) +
      geom_point(alpha = 0.35, size = 2) +
      geom_density_2d(linewidth = 0.75, alpha = 0.75) +
      scale_colour_manual(values = palette, guide = "none") +
      scale_x_continuous(
        breaks = seq(-1, 1, 0.5),
        labels = label_number(decimal.mark = ",", accuracy = 0.1)
      ) +
      scale_y_continuous(
        breaks = seq(-1, 1, 0.5),
        labels = label_number(decimal.mark = ",", accuracy = 0.1)
      ) +
      labs(x = cfg$labels[pair[[1]]], y = cfg$labels[pair[[2]]]) +
      theme_minimal(base_size = 16) +
      theme(
        axis.title = element_text(face = "bold", size = 14, lineheight = 0.9),
        axis.text = element_text(size = 12),
        panel.grid.minor = element_blank(),
        plot.background = element_rect(fill = "white", colour = NA),
        panel.background = element_rect(fill = "white", colour = NA),
        plot.margin = margin(8, 12, 8, 8)
      )
  })

  legend_plot <- ggplot(
    dat,
    aes(x = .data[[cfg$short[[1]]]], y = .data[[cfg$short[[2]]]], colour = class_label)
  ) +
    geom_point(size = 3) +
    scale_colour_manual(
      values = palette,
      breaks = levels,
      labels = str_wrap(levels, width = 35),
      name = "Latentes Profil"
    ) +
    theme_void(base_size = 14) +
    theme(
      legend.position = "right",
      legend.title = element_text(face = "bold", size = 15),
      legend.text = element_text(size = 12, lineheight = 0.9),
      plot.background = element_rect(fill = "white", colour = NA)
    )

  legend <- cowplot::get_legend(legend_plot)
  legend_panel <- ggdraw() +
    theme(plot.background = element_rect(fill = "white", colour = NA)) +
    draw_grob(legend, x = 0.03, y = 0.08, width = 0.94, height = 0.84)

  body <- plot_grid(
    plotlist = c(panels, list(legend_panel)),
    ncol = 2,
    align = "hv"
  )

  title <- ggdraw() +
    theme(plot.background = element_rect(fill = "white", colour = NA)) +
    draw_label(
      paste0(study_name_map[[study]], " — Zweidimensionale Profilräume"),
      fontface = "bold",
      size = 22,
      x = 0.01,
      hjust = 0
    )

  subtitle <- ggdraw() +
    theme(plot.background = element_rect(fill = "white", colour = NA)) +
    draw_label(
      "Punkte = Befragte | Konturen = Dichte | ungewichtet",
      colour = "grey40",
      size = 14,
      x = 0.01,
      hjust = 0
    )

  plot_grid(
    title,
    subtitle,
    body,
    nrow = 3,
    rel_heights = c(0.11, 0.07, 1)
  ) +
    theme(plot.background = element_rect(fill = "white", colour = NA))
}

for (study in studies) {
  target_dir <- file.path(figure_root, "plots", study, "unweighted")

  save_png(
    make_posterior_all(study),
    file.path(target_dir, paste0("posterior_membership_all_", study, ".png")),
    height = 8.4
  )

  save_png(
    make_dimension_pairs(study),
    file.path(target_dir, paste0("clr_pairs_", study, ".png")),
    height = 9.4
  )
}

message("Alle RQ2-Anhangsplots wurden aus den gespeicherten Tabellen aktualisiert.")
# @ende

# rq2-item-lpa  Konstrukt- und Einzelitem-LPA vergleichen ----
# @schritt rq2-item-lpa
status <- system2(file.path(R.home("bin"), "Rscript"),
                  c("--vanilla", "skripte/ergaenzungen/item_lpa/erstellen.R", "--stabilitaet"))
if (status != 0L) stop("Konstrukt- und Einzelitem-LPA vergleichen fehlgeschlagen (Status ", status, ").", call. = FALSE)
# @ende



})
