###############################################################################
## HC1-NACHBERECHNUNG DER AP-MODELLE
##
## Dieses Template wird vom 07er Master-Skript fuer jede Kombination aus
## Land, Gewichtung und AP-Mass ausgefuehrt. Die bereits geschaetzten
## Koeffizienten der v2-Modelle bleiben unveraendert. Neu berechnet werden:
##   - die modellbasierte Bread-Matrix aus der penalisierten Hesse-Matrix,
##   - die HC1-Sandwich-Kovarianz aus individuellen, unpenalisierten Scores,
##   - alle 95%-Simulationsintervalle auf Basis der HC1-Kovarianz.
###############################################################################

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tibble)
  library(purrr)
  library(here)
  library(MASS)
  library(mclust)
})

N_SIM_DRAWS <- 2000L
RIDGE_SD <- 10
BASE_SEED <- 20260730L
SOURCE_ANALYSIS_VERSION <- "07_01_affective_polarization_all_cases_v2"

# Der Master uebergibt fuer jedes Teilmodell einen eigenen versionierten
# Zielordner unter diesem Namen. Bei einem direkten Testlauf ist alternativ
# auch ein bereits gesetztes DIR_OUT zulaessig.
if (exists("ANALYSIS_OUTPUT_DIR", inherits = FALSE)) {
  DIR_OUT <- ANALYSIS_OUTPUT_DIR
} else if (!exists("DIR_OUT", inherits = FALSE)) {
  stop("Weder ANALYSIS_OUTPUT_DIR noch DIR_OUT wurde gesetzt.")
}

weight_map <- c(
  unweighted = NA_character_,
  demographic_weighted = "weight_polity_DEMOGRAPHIC",
  political_weighted = "weight_polity_POLITICAL"
)

weight_stubs <- c(
  unweighted = "UNWEIGHTED",
  demographic_weighted = "DEMOGRAPHIC",
  political_weighted = "POLITICAL"
)

ap_short <- c(
  ap_weighted_variation = "WV",
  ap_close_weighted_distance = "WCD",
  ap_close_unweighted_distance = "UCD",
  ap_vote_weighted_distance = "WVD"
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

reference_classes <- c(
  AUT_2017 = 1L,
  DEU_2021 = 3L,
  GRC_2019 = 2L
)

control_candidates <- c(
  "gender_female",
  "age_clean",
  "left_right_clean",
  "education_recodedHigh",
  "rural_largecity"
)

log_sum_exp_rows <- function(x) {
  row_max <- apply(x, 1, max)
  row_max + log(rowSums(exp(x - row_max)))
}

safe_inverse <- function(x, label) {
  out <- tryCatch(solve(x), error = function(e) NULL)
  if (is.null(out)) {
    warning(label, " ist singulaer; verwende Moore-Penrose-Inverse.", call. = FALSE)
    out <- MASS::ginv(x)
  }
  (out + t(out)) / 2
}

make_psd <- function(x, tolerance = 1e-10) {
  eig <- eigen((x + t(x)) / 2, symmetric = TRUE)
  eig$values[eig$values < tolerance] <- tolerance
  eig$vectors %*% diag(eig$values) %*% t(eig$vectors)
}

hc1_sandwich <- function(bread, score_matrix) {
  n_obs <- nrow(score_matrix)
  n_par <- ncol(score_matrix)
  hc1_factor <- n_obs / max(n_obs - n_par, 1L)
  out <- bread %*% (hc1_factor * crossprod(score_matrix)) %*% bread
  list(
    vcov = (out + t(out)) / 2,
    factor = hc1_factor,
    n_obs = n_obs,
    n_par = n_par
  )
}

weighted_sd <- function(x, w) {
  mu <- stats::weighted.mean(x, w)
  denominator <- sum(w) - sum(w^2) / sum(w)
  sqrt(sum(w * (x - mu)^2) / denominator)
}

make_log_densities <- function(y, means, sigma) {
  out <- matrix(NA_real_, nrow = nrow(y), ncol = ncol(means))
  for (k in seq_len(ncol(means))) {
    out[, k] <- mclust::dmvnorm(
      data = y,
      mean = means[, k],
      sigma = sigma[, , k],
      log = TRUE
    )
  }
  out
}

softmax_reference <- function(eta_nonref, classes, reference_class) {
  eta_all <- matrix(0, nrow = nrow(eta_nonref), ncol = classes)
  nonref <- setdiff(seq_len(classes), reference_class)
  eta_all[, nonref] <- eta_nonref
  row_max <- apply(eta_all, 1, max)
  exp_eta <- exp(eta_all - row_max)
  exp_eta / rowSums(exp_eta)
}

unpack_beta <- function(par, p, classes, reference_class) {
  nonref <- setdiff(seq_len(classes), reference_class)
  beta_all <- matrix(0, nrow = p, ncol = classes)
  beta_all[, nonref] <- matrix(par, nrow = p, ncol = length(nonref))
  beta_all
}

make_distal_objective <- function(
    outcome,
    controls_matrix,
    log_measurement_density,
    mixing_proportions,
    weights,
    classes,
    ridge_sd) {
  q <- ncol(controls_matrix)

  function(par, gradient = FALSE) {
    mu <- par[seq_len(classes)]
    gamma <- if (q > 0) par[classes + seq_len(q)] else numeric(0)
    log_sigma <- par[classes + q + 1L]
    sigma <- exp(log_sigma)
    linear_controls <- if (q > 0) {
      as.vector(controls_matrix %*% gamma)
    } else {
      rep(0, length(outcome))
    }

    outcome_mean <- sweep(
      matrix(linear_controls, nrow = length(outcome), ncol = classes),
      2,
      mu,
      "+"
    )
    log_outcome_density <- matrix(
      stats::dnorm(
        rep(outcome, times = classes),
        mean = as.vector(outcome_mean),
        sd = sigma,
        log = TRUE
      ),
      nrow = length(outcome),
      ncol = classes
    )
    log_joint <- sweep(
      log_measurement_density + log_outcome_density,
      2,
      log(pmax(mixing_proportions, .Machine$double.xmin)),
      "+"
    )
    log_mix <- log_sum_exp_rows(log_joint)
    ridge <- if (q > 0) 0.5 * sum((gamma / ridge_sd)^2) else 0
    nll <- -sum(weights * log_mix) + ridge
    if (!gradient) return(nll)

    responsibilities <- exp(log_joint - log_mix)
    residuals <- matrix(
      outcome,
      nrow = length(outcome),
      ncol = classes
    ) - outcome_mean
    gradient_mu <- -colSums(
      responsibilities * weights * residuals / sigma^2
    )
    gradient_gamma <- if (q > 0) {
      -as.vector(crossprod(
        controls_matrix,
        weights * rowSums(responsibilities * residuals) / sigma^2
      )) + gamma / ridge_sd^2
    } else {
      numeric(0)
    }
    expected_squared_residual <- rowSums(responsibilities * residuals^2)
    gradient_log_sigma <- sum(
      weights * (1 - expected_squared_residual / sigma^2)
    )
    c(gradient_mu, gradient_gamma, gradient_log_sigma)
  }
}

make_structural_objective <- function(
    x,
    log_measurement_density,
    weights,
    classes,
    reference_class,
    penalty_mask,
    ridge_sd) {
  p <- ncol(x)
  nonref <- setdiff(seq_len(classes), reference_class)

  function(par, gradient = FALSE) {
    beta_all <- unpack_beta(par, p, classes, reference_class)
    eta_nonref <- x %*% beta_all[, nonref, drop = FALSE]
    pi_struct <- softmax_reference(eta_nonref, classes, reference_class)
    log_joint <- log(pmax(pi_struct, .Machine$double.xmin)) +
      log_measurement_density
    log_mix <- log_sum_exp_rows(log_joint)
    ridge <- 0.5 * sum((par[penalty_mask] / ridge_sd)^2)
    nll <- -sum(weights * log_mix) + ridge
    if (!gradient) return(nll)

    responsibilities <- exp(log_joint - log_mix)
    score_nonref <- matrix(0, nrow = p, ncol = length(nonref))
    for (j in seq_along(nonref)) {
      k <- nonref[[j]]
      score_nonref[, j] <- crossprod(
        x,
        weights * (responsibilities[, k] - pi_struct[, k])
      )
    }
    gradient_nll <- -as.vector(score_nonref)
    gradient_nll[penalty_mask] <- gradient_nll[penalty_mask] +
      par[penalty_mask] / ridge_sd^2
    gradient_nll
  }
}

predict_probabilities <- function(par, x_new, classes, reference_class) {
  nonref <- setdiff(seq_len(classes), reference_class)
  beta_all <- unpack_beta(par, ncol(x_new), classes, reference_class)
  softmax_reference(
    x_new %*% beta_all[, nonref, drop = FALSE],
    classes,
    reference_class
  )
}

###############################################################################
## Daten, Messmodell und gespeicherte v2-Punktschaetzungen
###############################################################################

path_analysis <- here(
  "outputs", "models", "tidylpa_scaled_midpoint",
  "df_lpa_analysis_scaled_midpoint.rds"
)
bundle_path <- here(
  "outputs", "diagnostics", "twostep_readiness_scaled_midpoint",
  "measurement_bundles",
  paste0("twostep_measurement_bundle_", ANALYSIS_STUDY, ".rds")
)

df_all <- readRDS(path_analysis) %>%
  mutate(
    respondent_id = as.character(respondent_id),
    election_study_id = as.character(election_study_id)
  )
bundle <- readRDS(bundle_path)
classes <- bundle$classes
reference_class <- unname(reference_classes[[ANALYSIS_STUDY]])
labels_study <- class_labels[[ANALYSIS_STUDY]]
indicator_vars <- bundle$indicator_vars_analysis
weight_variable <- unname(weight_map[[ANALYSIS_WEIGHT_MODE]])
active_controls <- intersect(control_candidates, names(df_all))

df_country <- df_all %>% filter(election_study_id == ANALYSIS_STUDY)
match_index <- match(
  as.character(bundle$respondent_ids_step1),
  df_country$respondent_id
)
if (anyNA(match_index)) stop("Messmodell-ID fehlt im Analysedatensatz.")

df_model <- df_country[match_index, , drop = FALSE] %>%
  filter(if_all(all_of(c(indicator_vars, ANALYSIS_AP_MEASURE, active_controls)),
                ~ !is.na(.x)))

ap_raw <- suppressWarnings(as.numeric(df_model[[ANALYSIS_AP_MEASURE]]))
valid_ap <- is.finite(ap_raw)
df_model <- df_model[valid_ap, , drop = FALSE]
ap_raw <- ap_raw[valid_ap]

weights_raw <- if (is.na(weight_variable)) {
  rep(1, nrow(df_model))
} else {
  suppressWarnings(as.numeric(df_model[[weight_variable]]))
}
valid_weight <- is.finite(weights_raw) & weights_raw > 0
df_model <- df_model[valid_weight, , drop = FALSE]
ap_raw <- ap_raw[valid_weight]
weights_raw <- weights_raw[valid_weight]
weights <- weights_raw / mean(weights_raw)

controls_matrix <- matrix(
  NA_real_,
  nrow = nrow(df_model),
  ncol = length(active_controls),
  dimnames = list(NULL, active_controls)
)
for (j in seq_along(active_controls)) {
  x_j <- suppressWarnings(as.numeric(df_model[[active_controls[[j]]]]))
  controls_matrix[, j] <- x_j - stats::weighted.mean(x_j, weights)
}

y_measurement <- as.matrix(df_model[, indicator_vars, drop = FALSE])
storage.mode(y_measurement) <- "double"
log_measurement_density <- make_log_densities(
  y_measurement,
  bundle$means,
  bundle$covariance
)
mixing_proportions <- bundle$mixing_proportions_step1
mixing_proportions <- mixing_proportions / sum(mixing_proportions)
ap_mean <- stats::weighted.mean(ap_raw, weights)
ap_sd <- weighted_sd(ap_raw, weights)
ap_z <- (ap_raw - ap_mean) / ap_sd

# Der historische HC1-Schritt nutzt die archivierten v2-Punktschätzungen.
# Die Referenztabelle enthält die Parameter in der ursprünglichen Reihenfolge
# und in voller Präzision sowie die früheren Optimierungsdiagnosen.
source_a_file <- source_b_file <- here("referenz", "ap_v2_parameter.tsv")
v2_parameters <- utils::read.delim(source_a_file, stringsAsFactors = FALSE,
                                   colClasses = "character")
read_v2_parameters <- function(direction) {
  selected <- v2_parameters[
    v2_parameters$study == ANALYSIS_STUDY &
      v2_parameters$weight == unname(weight_stubs[[ANALYSIS_WEIGHT_MODE]]) &
      v2_parameters$measure == unname(ap_short[[ANALYSIS_AP_MEASURE]]) &
      v2_parameters$direction == direction, , drop = FALSE
  ]
  selected <- selected[order(as.integer(selected$par_index)), , drop = FALSE]
  metadata <- unique(selected[c("n", "convergence", "objective_hex", "function_evals",
                                "gradient_evals", "sha256_rds")])
  stopifnot(nrow(metadata) == 1L,
            identical(as.integer(selected$par_index), seq_len(nrow(selected))))
  # Hexadezimaldarstellung bewahrt jeden gespeicherten Double-Wert exakt.
  par <- as.numeric(selected$estimate_hex)
  counts <- setNames(as.integer(c(metadata$function_evals, metadata$gradient_evals)),
                     c("function", "gradient"))
  stopifnot(all(is.finite(par)))
  fit <- list(par = par, value = as.numeric(metadata$objective_hex), counts = counts,
              convergence = as.integer(metadata$convergence), message = NULL)
  list(par = par, fit = fit, diagnostics = list(n = as.integer(metadata$n)))
}
source_a <- read_v2_parameters("profile_to_ap")
source_b <- read_v2_parameters("ap_to_profile")

if (!identical(as.integer(source_a$diagnostics$n[[1]]), as.integer(nrow(df_model)))) {
  stop("Fallzahl stimmt nicht mit dem gespeicherten v2-Modell ueberein.")
}

seed_i <- BASE_SEED +
  match(ANALYSIS_STUDY, names(class_labels)) * 10000L +
  match(ANALYSIS_WEIGHT_MODE, names(weight_map)) * 100L +
  match(ANALYSIS_AP_MEASURE, names(ap_short))

###############################################################################
## Richtung A: Profil -> AP, HC1 fuer alle Parameter
###############################################################################

par_hat_a <- source_a$par
objective_a <- make_distal_objective(
  ap_raw,
  controls_matrix,
  log_measurement_density,
  mixing_proportions,
  weights,
  classes,
  RIDGE_SD
)
if (length(par_hat_a) != classes + ncol(controls_matrix) + 1L) {
  stop("Unerwartete Parameterzahl in Richtung A.")
}
hessian_a <- stats::optimHess(
  par_hat_a,
  fn = function(par) objective_a(par, FALSE),
  gr = function(par) objective_a(par, TRUE)
)
hessian_a <- (hessian_a + t(hessian_a)) / 2
vcov_model_a <- safe_inverse(hessian_a, "Hesse-Matrix Richtung A")

score_matrix_a <- t(vapply(
  seq_len(nrow(df_model)),
  function(i) {
    objective_i <- make_distal_objective(
      ap_raw[i],
      controls_matrix[i, , drop = FALSE],
      log_measurement_density[i, , drop = FALSE],
      mixing_proportions,
      1,
      classes,
      Inf
    )
    -objective_i(par_hat_a, TRUE) * weights[i]
  },
  numeric(length(par_hat_a))
))
hc1_a <- hc1_sandwich(vcov_model_a, score_matrix_a)
vcov_hc1_a <- hc1_a$vcov

set.seed(seed_i)
draws_a <- MASS::mvrnorm(
  N_SIM_DRAWS,
  mu = par_hat_a,
  Sigma = make_psd(vcov_hc1_a)
)
mu_hat <- par_hat_a[seq_len(classes)]
mu_draws <- draws_a[, seq_len(classes), drop = FALSE]

profile_means_a <- purrr::map_dfr(seq_len(classes), function(k) {
  tibble(
    study = ANALYSIS_STUDY,
    weight_mode = ANALYSIS_WEIGHT_MODE,
    ap_measure = ANALYSIS_AP_MEASURE,
    profile_class = k,
    profile_label = labels_study[[as.character(k)]],
    estimate = mu_hat[[k]],
    conf_low = unname(stats::quantile(mu_draws[, k], 0.025)),
    conf_high = unname(stats::quantile(mu_draws[, k], 0.975))
  )
})

contrasts_a <- purrr::map_dfr(
  setdiff(seq_len(classes), reference_class),
  function(k) {
    contrast_draws <- mu_draws[, k] - mu_draws[, reference_class]
    tibble(
      study = ANALYSIS_STUDY,
      weight_mode = ANALYSIS_WEIGHT_MODE,
      ap_measure = ANALYSIS_AP_MEASURE,
      profile_class = k,
      profile_label = labels_study[[as.character(k)]],
      reference_class = reference_class,
      reference_label = labels_study[[as.character(reference_class)]],
      difference = mu_hat[[k]] - mu_hat[[reference_class]],
      conf_low = unname(stats::quantile(contrast_draws, 0.025)),
      conf_high = unname(stats::quantile(contrast_draws, 0.975))
    )
  }
)

diagnostics_a <- tibble(
  direction = "profile_to_ap",
  inference = "HC1_sandwich",
  source_analysis_version = SOURCE_ANALYSIS_VERSION,
  study = ANALYSIS_STUDY,
  weight_mode = ANALYSIS_WEIGHT_MODE,
  ap_measure = ANALYSIS_AP_MEASURE,
  n = nrow(df_model),
  n_parameters = length(par_hat_a),
  hc1_factor = hc1_a$factor,
  convergence = source_a$fit$convergence,
  objective = objective_a(par_hat_a, FALSE),
  max_abs_gradient = max(abs(objective_a(par_hat_a, TRUE))),
  controls = paste(active_controls, collapse = " | ")
)

###############################################################################
## Richtung B: AP -> Profil, HC1 fuer die latente multinomiale Regression
###############################################################################

x_b <- cbind("(Intercept)" = 1, ap_z = ap_z, controls_matrix)
p_b <- ncol(x_b)
nonref_classes <- setdiff(seq_len(classes), reference_class)
penalty_mask_b <- rep(
  colnames(x_b) != "(Intercept)",
  times = length(nonref_classes)
)
par_hat_b <- source_b$par
if (length(par_hat_b) != p_b * length(nonref_classes)) {
  stop("Unerwartete Parameterzahl in Richtung B.")
}
objective_b <- make_structural_objective(
  x_b,
  log_measurement_density,
  weights,
  classes,
  reference_class,
  penalty_mask_b,
  RIDGE_SD
)
hessian_b <- stats::optimHess(
  par_hat_b,
  fn = function(par) objective_b(par, FALSE),
  gr = function(par) objective_b(par, TRUE)
)
hessian_b <- (hessian_b + t(hessian_b)) / 2
vcov_model_b <- safe_inverse(hessian_b, "Hesse-Matrix Richtung B")

score_matrix_b <- t(vapply(
  seq_len(nrow(df_model)),
  function(i) {
    objective_i <- make_structural_objective(
      x_b[i, , drop = FALSE],
      log_measurement_density[i, , drop = FALSE],
      1,
      classes,
      reference_class,
      rep(FALSE, length(par_hat_b)),
      Inf
    )
    -objective_i(par_hat_b, TRUE) * weights[i]
  },
  numeric(length(par_hat_b))
))
hc1_b <- hc1_sandwich(vcov_model_b, score_matrix_b)
vcov_hc1_b <- hc1_b$vcov

set.seed(seed_i + 1L)
draws_b <- MASS::mvrnorm(
  N_SIM_DRAWS,
  mu = par_hat_b,
  Sigma = make_psd(vcov_hc1_b)
)

ap_grid_z <- seq(-2, 2, length.out = 81)
x_grid_b <- matrix(0, nrow = length(ap_grid_z), ncol = p_b)
colnames(x_grid_b) <- colnames(x_b)
x_grid_b[, "(Intercept)"] <- 1
x_grid_b[, "ap_z"] <- ap_grid_z
prob_hat_b <- predict_probabilities(
  par_hat_b,
  x_grid_b,
  classes,
  reference_class
)

prob_draw_array <- array(
  NA_real_,
  dim = c(N_SIM_DRAWS, length(ap_grid_z), classes)
)
for (s in seq_len(N_SIM_DRAWS)) {
  prob_draw_array[s, , ] <- predict_probabilities(
    draws_b[s, ],
    x_grid_b,
    classes,
    reference_class
  )
}

prediction_table_b <- purrr::map_dfr(seq_len(classes), function(k) {
  tibble(
    study = ANALYSIS_STUDY,
    weight_mode = ANALYSIS_WEIGHT_MODE,
    ap_measure = ANALYSIS_AP_MEASURE,
    ap_z = ap_grid_z,
    ap_raw = ap_mean + ap_grid_z * ap_sd,
    profile_class = k,
    profile_label = labels_study[[as.character(k)]],
    probability = prob_hat_b[, k],
    conf_low = apply(prob_draw_array[, , k, drop = FALSE], 2, quantile, 0.025),
    conf_high = apply(prob_draw_array[, , k, drop = FALSE], 2, quantile, 0.975)
  )
})

x_low_b <- x_b
x_high_b <- x_b
x_low_b[, "ap_z"] <- ap_z - 0.5
x_high_b[, "ap_z"] <- ap_z + 0.5
prob_low_hat <- predict_probabilities(
  par_hat_b, x_low_b, classes, reference_class
)
prob_high_hat <- predict_probabilities(
  par_hat_b, x_high_b, classes, reference_class
)
ame_hat <- colSums(weights * (prob_high_hat - prob_low_hat)) / sum(weights)
ame_draws <- matrix(NA_real_, nrow = N_SIM_DRAWS, ncol = classes)
for (s in seq_len(N_SIM_DRAWS)) {
  prob_low_s <- predict_probabilities(
    draws_b[s, ], x_low_b, classes, reference_class
  )
  prob_high_s <- predict_probabilities(
    draws_b[s, ], x_high_b, classes, reference_class
  )
  ame_draws[s, ] <- colSums(
    weights * (prob_high_s - prob_low_s)
  ) / sum(weights)
}

ame_table_b <- purrr::map_dfr(seq_len(classes), function(k) {
  tibble(
    study = ANALYSIS_STUDY,
    weight_mode = ANALYSIS_WEIGHT_MODE,
    ap_measure = ANALYSIS_AP_MEASURE,
    profile_class = k,
    profile_label = labels_study[[as.character(k)]],
    probability_change_1sd = ame_hat[[k]],
    conf_low = unname(stats::quantile(ame_draws[, k], 0.025)),
    conf_high = unname(stats::quantile(ame_draws[, k], 0.975))
  )
})

diagnostics_b <- tibble(
  direction = "ap_to_profile",
  inference = "HC1_sandwich",
  source_analysis_version = SOURCE_ANALYSIS_VERSION,
  study = ANALYSIS_STUDY,
  weight_mode = ANALYSIS_WEIGHT_MODE,
  ap_measure = ANALYSIS_AP_MEASURE,
  reference_class = reference_class,
  reference_label = labels_study[[as.character(reference_class)]],
  n = nrow(df_model),
  n_parameters = length(par_hat_b),
  hc1_factor = hc1_b$factor,
  convergence = source_b$fit$convergence,
  objective = objective_b(par_hat_b, FALSE),
  max_abs_gradient = max(abs(objective_b(par_hat_b, TRUE))),
  ap_mean = ap_mean,
  ap_sd = ap_sd,
  controls = paste(active_controls, collapse = " | ")
)

###############################################################################
## Versionierte Outputs; v2 bleibt unangetastet
###############################################################################

dir.create(DIR_OUT, recursive = TRUE, showWarnings = FALSE)

saveRDS(
  list(
    fit = source_a$fit,
    par = par_hat_a,
    vcov = vcov_hc1_a,
    vcov_model = vcov_model_a,
    vcov_hc1 = vcov_hc1_a,
    hessian_nll = hessian_a,
    score_matrix = score_matrix_a,
    profile_means = profile_means_a,
    contrasts = contrasts_a,
    diagnostics = diagnostics_a,
    source_model = source_a_file
  ),
  file.path(DIR_OUT, "model_profile_to_ap.rds")
)

saveRDS(
  list(
    fit = source_b$fit,
    par = par_hat_b,
    vcov = vcov_hc1_b,
    vcov_model = vcov_model_b,
    vcov_hc1 = vcov_hc1_b,
    hessian_nll = hessian_b,
    score_matrix = score_matrix_b,
    predictions = prediction_table_b,
    average_probability_changes = ame_table_b,
    diagnostics = diagnostics_b,
    source_model = source_b_file
  ),
  file.path(DIR_OUT, "model_ap_to_profile.rds")
)

diss_write_csv(profile_means_a, file.path(DIR_OUT, "01_profile_to_ap_adjusted_means.csv"))
diss_write_csv(contrasts_a, file.path(DIR_OUT, "02_profile_to_ap_contrasts_vs_grayzone.csv"))
diss_write_csv(diagnostics_a, file.path(DIR_OUT, "03_profile_to_ap_diagnostics.csv"))
diss_write_csv(prediction_table_b, file.path(DIR_OUT, "04_ap_to_profile_predicted_probabilities.csv"))
diss_write_csv(ame_table_b, file.path(DIR_OUT, "05_ap_to_profile_probability_change_1sd.csv"))
diss_write_csv(diagnostics_b, file.path(DIR_OUT, "06_ap_to_profile_diagnostics.csv"))
diss_write_csv(
  bind_rows(diagnostics_a, diagnostics_b),
  file.path(DIR_OUT, "00_model_overview.csv")
)

cat(
  "HC1-Nachberechnung abgeschlossen: ",
  ANALYSIS_STUDY, " | ", ANALYSIS_WEIGHT_MODE, " | ", ANALYSIS_AP_MEASURE,
  "\n",
  sep = ""
)
