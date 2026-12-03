# @schritt lpa-rekonstruieren
# Stellt die gespeicherten Lösungen mit den ausgewählten Originalstarts und den
# vom Nutzer aufbereiteten CSES-Fällen wieder her. Nur in der lokalen Laufkopie.
suppressPackageStartupMessages({
  library(tidyverse)
  library(tidyLPA)
})
source("ablauf/baustein.R")
mode <- readLines(".laufmodus", n = 1L, warn = FALSE)
stopifnot(length(mode) == 1L, mode %in% c("archiv", "neuschaetzung"))

# Dieselben Definitionen wie beim Vergleich aller 100 Starts. Der übrige
# Abschnitt 01.13 soll hier weder rechnen noch vorhandene Resultate ändern.
definitions <- c("study_vars", "chosen_solution", "run_lpa_once")
for (expr in abschnitt_ausdruecke("01.13")) {
  if (is.call(expr) && identical(expr[[1L]], as.name("<-")) &&
      is.symbol(expr[[2L]]) && as.character(expr[[2L]]) %in% definitions) {
    eval(expr)
  }
}
stopifnot(all(vapply(definitions, exists, logical(1), inherits = FALSE,
                     envir = .GlobalEnv)))

ref_dir <- file.path("referenz", "lpa")
bundle_dir <- file.path("outputs", "diagnostics", "twostep_readiness_scaled_midpoint",
                        "measurement_bundles")
selected <- read.csv(file.path(ref_dir, "lpa_multi_init_summary_all.csv"))
references <- read.delim(file.path("modelle", "referenzwerte.tsv"))
stopifnot(identical(selected$study, references$study),
          identical(selected$study, names(chosen_solution)))
input_path <- file.path("data", "processed", "cses5", "derived",
                        "CSES5_20262301_operationalised_scaled_midpoint.rds")
if (!file.exists(input_path)) stop("Zuerst die Abschnitte 01.01, 01.02 und 01.05 ausführen.")
df_full <- readRDS(input_path)
object_hash <- function(x) digest::digest(x, algo = "sha256", serializeVersion = 2L)

# Wenn die dokumentierte Rechenumgebung abweicht, darf eine neue Lösung
# nicht unbemerkt an die Stelle des archivierten Referenzmodells treten.
verify <- function(object, expected, study, label) {
  if (!identical(object_hash(object), expected)) {
    stop(study, ": ", label, " weicht von der archivierten Lösung ab. ",
         "Bitte CSES-Release, R-Version und Paketversionen mit der Anleitung vergleichen.",
         call. = FALSE)
  }
}

restore <- function() {
  pending <- tempfile("lpa-", tmpdir = ref_dir)
  if (!dir.create(pending)) stop("Temporäres Modellverzeichnis konnte nicht angelegt werden.")
  on.exit(unlink(pending, recursive = TRUE), add = TRUE)
  from <- to <- character()
  for (i in seq_len(nrow(selected))) {
    study <- selected$study[i]
    cfg <- study_vars[[study]]
    sol <- chosen_solution[[study]]
    model <- readRDS(file.path("modelle", paste0("messparameter_", study, ".rds")))
    dat_study <- df_full %>%
      filter(election_study_id == study) %>%
      select(respondent_id, all_of(cfg$vars)) %>%
      drop_na()
    stopifnot(nrow(dat_study) == references$n[i],
              identical(model$indicator_vars_analysis, cfg$vars),
              model$classes == sol$classes, model$model_number_tidyLPA == sol$model)
    X <- dat_study %>% select(all_of(cfg$vars)) %>% rename_with(~ cfg$short)
    fit <- run_lpa_once(X, sol, selected$selected_seed[i])$model
    verify(fit, references$fit_sha256[i], study, "Der vollständige tidyLPA-Fit")
    mc <- fit[[1L]]$model
    fit_name <- paste0("lpa_final_", study, ".rds")
    bundle_name <- paste0("twostep_measurement_bundle_", study, ".rds")

    # Einzelne Fallinformationen nur aus dem lokal rekonstruierten Fit und
    # Datensatz übernehmen. Das gespeicherte z ist das Ergebnis des Modelllaufs.
    model$measurement_data_step1 <- as.matrix(mc$data)
    model$posterior_step1 <- as.matrix(mc$z)
    model$classification_step1 <- as.integer(mc$classification)
    model$respondent_ids_step1 <- dat_study$respondent_id
    model$fit_path <- file.path("outputs", "models", "tidylpa_scaled_midpoint", fit_name)
    model$assignment_path <- file.path("outputs", "tables", "tidylpa_scaled_midpoint",
                                       "final", paste0("lpa_assignment_", study, ".csv"))
    # Reihenfolge entsprechend dem originalen Bundle aus rq3-03-bundles-neu.
    model <- model[c("study", "class_labels", "model_number_tidyLPA", "model_name_mclust",
                     "classes", "indicator_vars_analysis", "indicator_names_fit", "indicator_short",
                     "means", "covariance", "mixing_proportions_step1", "measurement_data_step1",
                     "posterior_step1", "classification_step1", "respondent_ids_step1",
                     "fit_path", "assignment_path", "measurement_model_weighted", "note")]
    verify(model, references$bundle_sha256[i], study, "Das vollständige Messmodell-Bundle")
    saveRDS(fit, file.path(pending, fit_name))
    saveRDS(model, file.path(pending, bundle_name))
    files <- c(fit_name, bundle_name)
    from <- c(from, file.path(pending, files))
    to <- c(to, file.path(ref_dir, files))
    if (mode == "archiv") {
      from <- c(from, file.path(pending, bundle_name))
      to <- c(to, file.path(bundle_dir, bundle_name))
    }
    message(study, ": vollständiger Fit und Bundle für ", nrow(X), " Fälle geprüft.")
  }

  # Vor dem Schreiben alle Ziele prüfen. Gleichwertige Ergebnisse eines früheren
  # Aufrufs können erhalten bleiben, auch wenn sie anders komprimiert wurden.
  existing <- file.exists(to)
  for (i in which(existing)) {
    if (!identical(object_hash(readRDS(from[i])), object_hash(readRDS(to[i])))) {
      stop("Vorhandene Datei enthält eine andere Lösung: ", to[i],
           ". Bitte eine eigene Laufkopie verwenden.", call. = FALSE)
    }
  }
  for (i in which(!existing)) {
    dir.create(dirname(to[i]), recursive = TRUE, showWarnings = FALSE)
    draft <- tempfile("lpa-", tmpdir = dirname(to[i]))
    if (!file.copy(from[i], draft) || !file.rename(draft, to[i])) {
      unlink(draft)
      stop("Datei konnte nicht bereitgestellt werden: ", to[i], call. = FALSE)
    }
  }
}

restore()
# @ende
