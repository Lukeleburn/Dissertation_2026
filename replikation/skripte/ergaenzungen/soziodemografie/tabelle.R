# Druckanhang: Soziodemografische Zusammensetzung der Demokratieprofile.
# Aufruf in der Arbeitskopie nach rq3-01: Rscript --vanilla skripte/ergaenzungen/soziodemografie/tabelle.R
analysis_path <- file.path("outputs", "models", "tidylpa_scaled_midpoint", "df_lpa_analysis_scaled_midpoint.rds")
bundle_dir <- file.path("referenz", "lpa")
out <- file.path("outputs", "ergaenzungen", "soziodemografie")
if (!file.exists(analysis_path)) {
  stop("Der Analysedatensatz fehlt. Das Skript nach rq3-01 im Stammverzeichnis der Arbeitskopie ausführen.", call. = FALSE)
}
analysis_data <- readRDS(analysis_path)
income_levels <- c(AUT_2017 = 20L, GRC_2019 = 5L, DEU_2021 = 13L)

weighted_median <- function(x, weights) {
  ord <- order(x)
  cumulative <- cumsum(weights[ord])
  x[ord[match(TRUE, cumulative >= sum(weights) / 2)]]
}

describe_country <- function(study) {
  bundle <- readRDS(file.path(bundle_dir, paste0("twostep_measurement_bundle_", study, ".rds")))
  country <- analysis_data[analysis_data$election_study_id == study, , drop = FALSE]
  ids <- as.character(bundle$respondent_ids_step1)
  stopifnot(!anyDuplicated(ids), !anyDuplicated(country$respondent_id))
  data <- country[match(ids, country$respondent_id), , drop = FALSE]
  post <- bundle$posterior_step1
  stopifnot(identical(as.character(data$respondent_id), ids), nrow(post) == nrow(data),
            all(is.finite(post)), all(abs(rowSums(post) - 1) < 1e-10),
            all(rowSums(post == apply(post, 1L, max)) == 1L))
  profile <- max.col(post, ties.method = "first")
  stopifnot(identical(profile, as.integer(bundle$classification_step1)),
            all(profile == data$lpa_class))

  # Die bereinigten Variablen entsprechen Kapitel 9. Sondercodes und fehlende
  # Antworten wurden in der Datenaufbereitung in NA übersetzt.
  income_code <- data$hh_income_code_clean
  k <- unname(income_levels[study])
  stopifnot(all(is.na(income_code) | income_code %in% seq_len(k)),
            isTRUE(all.equal(data$hh_income_rank, (income_code - 1) / (k - 1))))
  employment <- c(Employed = "Erwerbstätig", Student = "Ausbildung/Studium",
                  "Out of labor force" = "Außerhalb des Arbeitsmarkts")
  if (study != "AUT_2017") employment <- c(employment, Unemployed = "Arbeitslos")

  describe_profile <- function(j) {
    sample <- data[profile == j, , drop = FALSE]
    weights <- as.numeric(sample$weight_polity_DEMOGRAPHIC)
    weight_ok <- is.finite(weights) & weights > 0

    describe <- function(merkmal, variable, labels = NULL, einheit = "Prozent") {
      x <- sample[[variable]]
      median_value <- NA_real_
      if (is.null(labels)) {
        valid <- weight_ok & is.finite(x)
        numerator <- NA_integer_
        values <- NA_real_
        if (any(valid)) {
          values <- weighted.mean(x[valid], weights[valid])
          median_value <- weighted_median(x[valid], weights[valid])
        }
        categories <- "Mittelwert"
      } else {
        x <- as.character(x)
        stopifnot(all(is.na(x) | x %in% names(labels)))
        valid <- weight_ok & !is.na(x)
        category <- factor(x[valid], levels = names(labels))
        numerator <- as.integer(table(category))
        weight_by_category <- tapply(weights[valid], category, sum, default = 0)
        values <- rep(NA_real_, length(labels))
        if (any(valid)) values <- 100 * as.numeric(weight_by_category) / sum(weights[valid])
        categories <- unname(labels)
        stopifnot(sum(numerator) == sum(valid), !any(valid) || abs(sum(values) - 100) < 1e-10)
      }
      data.frame(study, profil_id = j, profilname = unname(bundle$class_labels[j]),
                 n = nrow(sample), merkmal, kategorie = categories, einheit, wert = values, median = median_value,
                 n_gueltig = sum(valid), n_kategorie = numerator,
                 nenner_gewicht = sum(weights[valid]), darstellung = "tabelle")
    }

    rbind(describe("Geschlecht", "gender_binary", c(Male = "Männer", Female = "Frauen")),
          describe("Bildung", "education_recoded", c(Low = "Niedrig", Medium = "Mittel", High = "Hoch")),
          describe("Wohnort", "rural_urban_recoded", c(Rural = "Dorf/Land", Suburban = "Vorort",
                                                       Town = "Klein-/Mittelstadt", "Large city" = "Großstadt")),
          describe("Erwerbsstatus", "empl_status_4cat", employment),
          describe("Alter", "age_clean", einheit = "Jahre"),
          describe("Einkommensposition", "hh_income_rank", einheit = "Skalenpunkte (0–1)"))
  }
  result <- do.call(rbind, lapply(seq_len(bundle$classes), describe_profile))
  stopifnot(sum(unique(result[c("profil_id", "n")])$n) == length(ids),
            all(result$n_gueltig <= result$n))
  result
}

result <- do.call(rbind, lapply(names(income_levels), describe_country))
stopifnot(!anyDuplicated(result[c("study", "profil_id", "merkmal", "kategorie")]))
dir.create(out, recursive = TRUE, showWarnings = FALSE)
csv <- file.path(out, "profilwerte_gesamt.csv")
write.csv(result, csv, row.names = FALSE, fileEncoding = "UTF-8")
source(file.path("skripte", "ergaenzungen", "soziodemografie", "darstellung.R"), local = TRUE)
schreibe_tabelle(csv, file.path(out, "tabelle.md"))
