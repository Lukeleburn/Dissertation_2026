# Transformierte Einzelitems für dieselben Personen wie in der Hauptanalyse.
data_path <- file.path(lauf, "data/processed/cses5/derived/CSES5_20262301_operationalised_scaled_midpoint.rds")
data <- readRDS(data_path)
for (study in studies) {
  excl <- c("majority_over_minority_rev", "minorities_adapt_rev", "follow_customs_rev",
            "immig_harm_culture_rev", "born_country_rev")
  pop <- c("people_make_policy_rev", "pol_no_care_rev", "pol_for_rich_rev",
           "corruption_widespread_rev", "pol_main_problem_rev")
  prg <- c("comp_sellout", "voting_makes_difference", "power_makes_difference", "pol_trustworthy_rev")
  scores <- c("EXCL_score_scaled_midpoint", "POPU_score_scaled_midpoint", "PRG_score_scaled_midpoint")
  if (study == "AUT_2017") {
    pop <- pop[-1]
    prg <- prg[2:3]
    scores[2:3] <- c("Anti_Elitist_score_scaled_midpoint", "Minimal_PRG_score_scaled_midpoint")
  }
  items <- c(excl, pop, prg)
  scale_max <- ifelse(items %in% c("follow_customs_rev", "born_country_rev", "corruption_widespread_rev"), 4, 5)
  cases <- data[data$election_study_id == study, ]
  cases <- cases[complete.cases(cases[, c("respondent_id", items)]), ]
  raw <- as.matrix(cases[, items])
  stopifnot(all(raw >= 1), all(sweep(raw, 2, scale_max, "<=")), all(raw == round(raw)))
  X <- sweep(sweep(raw, 2, (scale_max + 1)/2), 2, (scale_max - 1)/2, "/")
  reconstructed <- cbind(rowMeans(X[, excl]), rowMeans(X[, pop]), rowMeans(X[, prg]))
  base_fit <- readRDS(file.path(lauf, "referenz/lpa", paste0("twostep_measurement_bundle_", study, ".rds")))
  old_index <- match(cases$respondent_id, base_fit$respondent_ids_step1)
  stopifnot(!anyDuplicated(cases$respondent_id), !anyNA(old_index),
            length(old_index) == length(base_fit$respondent_ids_step1),
            all(is.finite(reconstructed)),
            max(abs(reconstructed - as.matrix(cases[, scores]))) < 1e-12,
            max(abs(reconstructed - as.matrix(base_fit$measurement_data_step1[old_index, ]))) < 1e-12)
  ordner <- file.path(arbeit, study)
  dir.create(ordner, recursive = TRUE, showWarnings = FALSE)
  saveRDS(list(X = X, respondent_id = cases$respondent_id), file.path(ordner, "itemdaten.rds"))
}
