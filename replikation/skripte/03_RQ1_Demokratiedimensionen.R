# RQ1 – Demokratiedimensionen prüfen
#
# Eingaben: Bereinigte Daten, skalenmittige Indizes und EFA-Faktorwerte aus den Bausteinen 01 und 02.
# Ergebnis: Reliabilitäten, Faktorenstruktur, Skalenvergleiche und ergänzende Robustheitsanalysen für Kapitel 7 und den Anhang.
#
# Abschnitte in Ausführungsreihenfolge
#   01.03                 Reliabilität und Faktorenstruktur (beide Wege)
#   01.04                 Item- und Skalenverteilungen (beide Wege)
#   01.07                 Vier Skalentransformationen vergleichen (beide Wege)
#   01.08                 Empirische Bedeutung und Robustheit der Dimensionen (beide Wege)
#   01.09                 Alternative Operationalisierungen der populistischen Dimension (beide Wege)
#   01.10                 Drei- und Zwei-Faktoren-Modelle vergleichen (beide Wege)
#   01.11                 Unterscheidbarkeit der Faktoren prüfen (beide Wege)
#
# Gesamten Baustein in der Laufkopie starten: Rscript --vanilla skripte/03_RQ1_Demokratiedimensionen.R
# Einzelnen Abschnitt starten, z. B.: python3 replikation.py schritt 01.03
# Jeder R-Abschnitt läuft in einer eigenen R-Sitzung.

source("ablauf/baustein.R", local = TRUE)

# Beim direkten Aufruf startet der Baustein sofort. Beim Sourcen in RStudio
# bleibt die Sitzung nach der Ausführung geöffnet.
if (!interactive() && sys.nframe() == 0L) {
  baustein_starten("rq1")
  quit(save = "no")
}

baustein_starten("rq1", {

# 01.03  Reliabilität und Faktorenstruktur ----
# @schritt 01.03
###############################################################################
## DISS_2026 — 01_A_Reli_Vali.R
## Reliabilität, CFA & EFA
## Konstrukte: Exclusionist Democracy (EXCL), Populist Democracy (POPU),
##             Pragmatist Democracy (PRG)
## Fälle:      AUT_2017, DEU_2021, GRC_2019
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(psych)
  library(GPArotation)
  library(lavaan)
  library(gt)
  library(here)
})

###############################################################################
## 0) GLOBALE EINSTELLUNGEN
###############################################################################

DIR_OUT  <- here("outputs", "reli_vali_DE_v3_CFA_tables_wide")
DIR_PNG  <- file.path(DIR_OUT, "png")
DIR_PNGC <- file.path(DIR_OUT, "png_cfa")
DIR_PNGL <- file.path(DIR_OUT, "png_labels")
DIR_CSV  <- file.path(DIR_OUT, "csv")

for (d in c(DIR_OUT, DIR_PNG, DIR_PNGC, DIR_PNGL, DIR_CSV)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

ITALIC_CROSSLOADINGS <- TRUE
CUTOFF               <- 0.30

expected_studies <- c("AUT_2017",
                      "DEU_2021",
                      "GRC_2019")
factor_names     <- c("EXCL", "POPU", "PRG")

construct_labels <- c(
  EXCL = "Exklusionistische Demokratie",
  POPU = "Populistische Demokratie",
  PRG  = "Pragmatische Demokratie"
)

study_labels <- c(
  AUT_2017 = "Österreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

###############################################################################
## 1) DATEN & ITEMS
###############################################################################

CSES5 <- readRDS(here(
  "data", "processed", "cses5",
  "derived",
  "CSES5_20262301_prepared.rds"
))

stopifnot(
  "election_study_id" %in% names(CSES5),
  "respondent_id"     %in% names(CSES5)
)

missing_studies <- setdiff(
  expected_studies,
  unique(CSES5$election_study_id)
)
if (length(missing_studies) > 0) {
  stop("Fehlende Studien: ",
       paste(missing_studies,
             collapse = ", "))
}

CSES5_sub <- CSES5 %>%
  filter(
    election_study_id %in% expected_studies
  )
cat("N je Studie:\n")
print(table(CSES5_sub$election_study_id))

# -------------------------------------------------------
# Item-Pools (vollständig)
# -------------------------------------------------------
all_items_excl <- c(
  "majority_over_minority_rev",
  "minorities_adapt_rev",
  "follow_customs_rev",
  "immig_harm_culture_rev",
  "born_country_rev"
)
all_items_popu <- c(
  "people_make_policy_rev",
  "pol_no_care_rev",
  "pol_for_rich_rev",
  "corruption_widespread_rev",
  "pol_main_problem_rev"
)
all_items_prg <- c(
  "comp_sellout",
  "voting_makes_difference",
  "power_makes_difference",
  "pol_trustworthy_rev"
)

all_items <- c(
  all_items_excl,
  all_items_popu,
  all_items_prg
)

# -------------------------------------------------------
# Länderspezifische Messmodelle (nach EFA angepasst)
# -------------------------------------------------------
study_models <- list(

  # AUT: nach EFA angepasst
  #   POPU: people_make_policy_rev entfernt
  #   PRG:  nur voting + power (comp_sellout
  #         + pol_trustworthy_rev entfernt)
  AUT_2017 = list(
    EXCL = list(
      items      = all_items_excl,
      label      = "Exklusionistische Demokratie",
      score_name = "EXCL_score"
    ),
    POPU = list(
      items      = all_items_popu[2:5],
      label      = "Anti-elitistische Demokratie",
      score_name = "Anti_Elitist_score"
    ),
    PRG  = list(
      items      = c("voting_makes_difference",
                     "power_makes_difference"),
      label      = "Minimal-pragmatische Demokratie",
      score_name = "Minimal_PRG_score"
    )
  ),

  DEU_2021 = list(
    EXCL = list(
      items      = all_items_excl,
      label      = "Exklusionistische Demokratie",
      score_name = "EXCL_score"
    ),
    POPU = list(
      items      = all_items_popu,
      label      = "Populistische Demokratie",
      score_name = "POPU_score"
    ),
    PRG  = list(
      items      = all_items_prg,
      label      = "Pragmatische Demokratie",
      score_name = "PRG_score"
    )
  ),

  GRC_2019 = list(
    EXCL = list(
      items      = all_items_excl,
      label      = "Exklusionistische Demokratie",
      score_name = "EXCL_score"
    ),
    POPU = list(
      items      = all_items_popu,
      label      = "Populistische Demokratie",
      score_name = "POPU_score"
    ),
    PRG  = list(
      items      = all_items_prg,
      label      = "Pragmatische Demokratie",
      score_name = "PRG_score"
    )
  )
)

# -------------------------------------------------------
# EFA Item-Metadaten (für EFA: alle 14 Items)
# -------------------------------------------------------
item_labels_short <- c(
  paste0("EXCL", 1:5),
  paste0("POPU", 1:5),
  paste0("PRG",  1:4)
)
item_labels_long <- c(
  "Mehrheit soll sich gegenüber Minderheiten durchsetzen (rekodiert)",
  "Minderheiten sollen sich nationalen Gepflogenheiten anpassen (rekodiert)",
  "Befolgung nationaler Gepflogenheiten ist wichtig (rekodiert)",
  "Einwanderer schaden der nationalen Kultur (rekodiert)",
  "Im Land geboren zu sein ist wichtig (rekodiert)",
  "Das Volk, nicht Politiker, soll Politik bestimmen (rekodiert)",
  "Politiker kümmern sich nicht um die Menschen (rekodiert)",
  "Politiker dienen nur Reichen und Mächtigen (rekodiert)",
  "Politische Korruption ist weit verbreitet (rekodiert)",
  "Politiker sind das Hauptproblem (rekodiert)",
  "Ablehnung von: Kompromiss bedeutet Verrat an eigenen Prinzipien",
  "Es macht einen großen Unterschied, wer politische Macht ausübt",
  "Wählen macht einen großen Unterschied",
  "Die meisten Politiker sind vertrauenswürdig (rekodiert)"
)
item_construct <- c(
  rep("Exklusionistische Demokratie", 5),
  rep("Populistische Demokratie",     5),
  rep("Pragmatische Demokratie",   4)
)
item_factor <- c(
  rep(1, 5),
  rep(2, 5),
  rep(3, 4)
)

# Zielmatrix für Target Rotation
target_matrix <- matrix(
  c(1,0,0, 1,0,0, 1,0,0, 1,0,0, 1,0,0,
    0,1,0, 0,1,0, 0,1,0, 0,1,0, 0,1,0,
    0,0,1, 0,0,1, 0,0,1, 0,0,1),
  nrow = 14, ncol = 3, byrow = TRUE
)

###############################################################################
## 2) CFA MODELLE (länderspezifisch aus study_models)
###############################################################################

# Hilfsfunktion: lavaan Syntax aus study_models bauen
build_cfa_model <- function(study,
                            add_residuals = FALSE) {

  sm <- study_models[[study]]

  excl_items <- paste(
    sm$EXCL$items, collapse = " + "
  )
  popu_items <- paste(
    sm$POPU$items, collapse = " + "
  )
  prg_items  <- paste(
    sm$PRG$items,  collapse = " + "
  )

  base <- sprintf(
    "EXCL =~ %s\nPOPU =~ %s\nPRG  =~ %s",
    excl_items, popu_items, prg_items
  )

  if (!add_residuals) return(base)

  # Correlated residuals
  # (nur wenn Items vorhanden)
  res <- c()

  # EXCL: ascriptive & cultural belonging
  excl <- sm$EXCL$items
  if (all(c("born_country_rev",
            "follow_customs_rev") %in% excl)) {
    res <- c(res,
             "born_country_rev ~~ follow_customs_rev")
  }
  if (all(c("born_country_rev",
            "minorities_adapt_rev") %in% excl)) {
    res <- c(res,
             "born_country_rev ~~ minorities_adapt_rev")
  }
  if (all(c("follow_customs_rev",
            "minorities_adapt_rev") %in% excl)) {
    res <- c(res,
             "follow_customs_rev ~~ minorities_adapt_rev")
  }

  # POPU: elite alienation
  popu <- sm$POPU$items
  if (all(c("pol_no_care_rev",
            "pol_for_rich_rev") %in% popu)) {
    res <- c(res,
             "pol_no_care_rev ~~ pol_for_rich_rev")
  }
  if (all(c("pol_no_care_rev",
            "pol_main_problem_rev") %in% popu)) {
    res <- c(res,
             "pol_no_care_rev ~~ pol_main_problem_rev")
  }

  # PRG: external efficacy
  prg <- sm$PRG$items
  if (all(c("voting_makes_difference",
            "power_makes_difference") %in% prg)) {
    res <- c(res,
             "voting_makes_difference ~~ power_makes_difference")
  }

  if (length(res) > 0) {
    paste(base,
          "\n# Correlated residuals",
          paste(res, collapse = "\n"),
          sep = "\n")
  } else {
    base
  }
}

###############################################################################
## 3) HILFSFUNKTIONEN
###############################################################################

align_factors <- function(loadings_raw,
                          target_matrix,
                          factor_names) {
  cong      <- psych::factor.congruence(
    loadings_raw, target_matrix
  )
  order_idx <- apply(abs(cong), 2, which.max)
  if (length(unique(order_idx)) <
      length(order_idx)) {
    warning("Faktor-Zuordnung nicht eindeutig")
  }
  loadings_ordered <- loadings_raw[
    , order_idx, drop = FALSE
  ]
  colnames(loadings_ordered) <- factor_names
  for (j in seq_along(factor_names)) {
    target_items <- which(
      target_matrix[, j] == 1
    )
    if (mean(loadings_ordered[target_items, j],
             na.rm = TRUE) < 0) {
      loadings_ordered[, j] <-
        loadings_ordered[, j] * -1
      cat("Vorzeichen gespiegelt:",
          factor_names[j], "\n")
    }
  }
  list(loadings  = loadings_ordered,
       order_idx = order_idx)
}

save_png <- function(tbl,
                     filename,
                     dir    = DIR_PNG,
                     expand = 15) {
  path <- file.path(dir, filename)
  gt::gtsave(tbl,
             filename = path,
             expand   = expand)
  cat("Gespeichert:", path, "\n")
}

build_efa_gt <- function(loadings_ord,
                         item_labels_short,
                         item_construct,
                         item_factor,
                         eigenvalues,
                         var_explained,
                         factor_names,
                         study,
                         rotation_label,
                         cutoff      = 0.30,
                         italic_cross = TRUE) {

  n_items <- nrow(loadings_ord)
  df <- as.data.frame(
    matrix(
      sprintf("%.3f", loadings_ord),
      nrow = n_items
    ),
    stringsAsFactors = FALSE
  )
  colnames(df) <- factor_names
  df <- df %>%
    mutate(
      item_label = item_labels_short,
      construct  = item_construct,
      .before    = everything()
    )

  footer <- tibble(
    construct  = c("", ""),
    item_label = c("Eigenwert",
                   "Erklärte Varianz")
  )
  for (j in seq_along(factor_names)) {
    footer[[factor_names[j]]] <- c(
      sprintf("%.2f", eigenvalues[j]),
      sprintf("%.1f%%", var_explained[j])
    )
  }

  tbl <- bind_rows(df, footer) %>%
    gt(rowname_col  = "item_label",
       groupname_col = "construct") %>%
    tab_header(
      title    = paste("EFA-Ladungsmatrix —",
                       rotation_label),
      subtitle = study_labels[study]
    ) %>%
    tab_stubhead(label = "Item") %>%
    cols_label(
      EXCL = "Exklusionistische Demokratie",
      POPU = "Populistische Demokratie",
      PRG  = "Pragmatische Demokratie"
    ) %>%
    tab_style(
      cell_text(weight = "bold"),
      cells_column_labels()
    ) %>%
    tab_style(
      cell_text(weight = "bold"),
      cells_row_groups()
    ) %>%
    tab_style(
      cell_borders(sides  = "top",
                   weight = px(2)),
      cells_body(rows = n_items + 1)
    ) %>%
    tab_footnote(paste0(
      "Fett = primäre Ladung (|λ| ≥ ",
      cutoff, "). ",
      ifelse(italic_cross,
             paste0("Kursiv = Kreuzladung (|λ| ≥ ",
                    cutoff, ")."),
             paste0("Kreuzladungen (|λ| ≥ ",
                    cutoff, ") in normaler Schrift."))
    ))

  for (i in seq_len(n_items)) {
    for (j in seq_along(factor_names)) {
      val <- loadings_ord[i, j]
      if (item_factor[i] == j &
          abs(val) >= cutoff) {
        tbl <- tbl %>%
          tab_style(
            cell_text(weight = "bold"),
            cells_body(
              columns = factor_names[j],
              rows    = i
            )
          )
      } else if (item_factor[i] != j &
                 abs(val) >= cutoff &
                 italic_cross) {
        tbl <- tbl %>%
          tab_style(
            cell_text(style = "italic"),
            cells_body(
              columns = factor_names[j],
              rows    = i
            )
          )
      }
    }
  }
  tbl
}

build_efa_gt_labels <- function(loadings_ord,
                                item_labels_short,
                                item_labels_long,
                                item_construct,
                                item_factor,
                                eigenvalues,
                                var_explained,
                                factor_names,
                                study,
                                cutoff       = 0.30,
                                italic_cross = TRUE) {

  n_items <- nrow(loadings_ord)
  df <- as.data.frame(
    matrix(
      sprintf("%.3f", loadings_ord),
      nrow = n_items
    ),
    stringsAsFactors = FALSE
  )
  colnames(df) <- factor_names
  df <- df %>%
    mutate(
      item_short = item_labels_short,
      item_label = item_labels_long,
      construct  = item_construct,
      .before    = everything()
    )

  footer <- tibble(
    construct  = c("", ""),
    item_short = c("Eigenwert",
                   "Erklärte Varianz"),
    item_label = c("", "")
  )
  for (j in seq_along(factor_names)) {
    footer[[factor_names[j]]] <- c(
      sprintf("%.2f", eigenvalues[j]),
      sprintf("%.1f%%", var_explained[j])
    )
  }

  tbl <- bind_rows(df, footer) %>%
    gt(rowname_col  = "item_short",
       groupname_col = "construct") %>%
    tab_header(
      title    = paste(
        "EFA-Ladungsmatrix —",
        "Zielrotation (TargetQ, oblique)"
      ),
      subtitle = study_labels[study]
    ) %>%
    tab_stubhead(label = "Item") %>%
    cols_label(
      item_label = "Itemformulierung",
      EXCL = "Exklusionistische Demokratie",
      POPU = "Populistische Demokratie",
      PRG  = "Pragmatische Demokratie"
    ) %>%
    tab_style(
      cell_text(weight = "bold"),
      cells_column_labels()
    ) %>%
    tab_style(
      cell_text(weight = "bold"),
      cells_row_groups()
    ) %>%
    tab_style(
      cell_text(size = px(16)),
      cells_body(columns = "item_label")
    ) %>%
    tab_style(
      cell_borders(sides  = "top",
                   weight = px(2)),
      cells_body(rows = n_items + 1)
    ) %>%
    cols_width(
      item_label ~ px(320),
      EXCL ~ px(80),
      POPU ~ px(80),
      PRG  ~ px(80)
    ) %>%
    tab_footnote(paste0(
      "Die Items sind so ausgerichtet, dass hohe Skalenwerte hohe Zustimmung zum jeweiligen Konstrukt anzeigen. ",
      "(rekodiert) = umgepolt. ",
      "Fett = primäre Ladung (|λ| ≥ ",
      cutoff, "). ",
      ifelse(italic_cross,
             paste0("Kursiv = Kreuzladung (|λ| ≥ ",
                    cutoff, ")."),
             paste0("Kreuzladungen (|λ| ≥ ",
                    cutoff, ") in normaler Schrift."))
    ))

  for (i in seq_len(n_items)) {
    for (j in seq_along(factor_names)) {
      val <- loadings_ord[i, j]
      if (item_factor[i] == j &
          abs(val) >= cutoff) {
        tbl <- tbl %>%
          tab_style(
            cell_text(weight = "bold"),
            cells_body(
              columns = factor_names[j],
              rows    = i
            )
          )
      } else if (item_factor[i] != j &
                 abs(val) >= cutoff &
                 italic_cross) {
        tbl <- tbl %>%
          tab_style(
            cell_text(style = "italic"),
            cells_body(
              columns = factor_names[j],
              rows    = i
            )
          )
      }
    }
  }
  tbl
}

# ----------------------------------------------------------
# EFA-Tabellen zusätzlich als CSV vorbereiten
# ----------------------------------------------------------
make_efa_csv_table <- function(loadings_ord,
                               item_labels_short,
                               item_labels_long,
                               item_construct,
                               item_factor,
                               eigenvalues,
                               var_explained,
                               factor_names,
                               study,
                               rotation_label) {

  n_items <- nrow(loadings_ord)

  load_df <- as_tibble(
    round(as.data.frame(loadings_ord), 3)
  )
  names(load_df) <- factor_names

  load_df <- load_df %>%
    mutate(
      study          = study,
      study_label    = unname(study_labels[study]),
      rotation       = rotation_label,
      row_type       = "loading",
      construct      = item_construct,
      item_short     = item_labels_short,
      item_label     = item_labels_long,
      primary_factor = factor_names[item_factor],
      .before        = 1
    )

  footer_eigen <- tibble(
    study          = study,
    study_label    = unname(study_labels[study]),
    rotation       = rotation_label,
    row_type       = "eigenvalue",
    construct      = "",
    item_short     = "Eigenwert",
    item_label     = "",
    primary_factor = NA_character_
  )
  footer_var <- tibble(
    study          = study,
    study_label    = unname(study_labels[study]),
    rotation       = rotation_label,
    row_type       = "variance_pct",
    construct      = "",
    item_short     = "Erklärte Varianz (%)",
    item_label     = "",
    primary_factor = NA_character_
  )

  for (j in seq_along(factor_names)) {
    footer_eigen[[factor_names[j]]] <- round(eigenvalues[j], 3)
    footer_var[[factor_names[j]]]   <- round(var_explained[j], 1)
  }

  bind_rows(load_df, footer_eigen, footer_var)
}

###############################################################################
## 4) HAUPTSCHLEIFE: Reliabilität + EFA
###############################################################################

fit_results    <- list()
reli_results   <- list()
efa_tables     <- list()
efa_csv_tables <- list()

for (study in expected_studies) {

  cat("\n============================================================\n")
  cat(study, "\n")
  cat("============================================================\n")

  dat_study <- CSES5_sub %>%
    filter(election_study_id == study) %>%
    select(all_of(all_items)) %>%
    drop_na()
  cat("N:", nrow(dat_study), "\n")

  # ----------------------------------------------------------
  # 4a) Reliabilität (länderspezifische Items)
  # ----------------------------------------------------------
  sm <- study_models[[study]]
  items_model <- unique(c(
    sm$EXCL$items,
    sm$POPU$items,
    sm$PRG$items
  ))
  dat_model <- CSES5_sub %>%
    filter(election_study_id == study) %>%
    select(all_of(items_model)) %>%
    drop_na()

  for (construct in names(sm)) {
    items_c <- sm[[construct]]$items
    dat_c   <- dat_model %>%
      select(all_of(items_c))

    alpha_res <- psych::alpha(
      dat_c, warnings = FALSE
    )
    omega_res <- tryCatch(
      psych::omega(
        dat_c,
        nfactors = 1,
        plot     = FALSE,
        warnings = FALSE
      ),
      error = function(e) NULL
    )

    reli_results[[
      paste(study, construct, sep = "_")
    ]] <- tibble(
      study     = study,
      construct = construct,
      label     = sm[[construct]]$label,
      n         = nrow(dat_c),
      alpha     = round(
        alpha_res$total$raw_alpha, 3
      ),
      alpha_std = round(
        alpha_res$total$std.alpha, 3
      ),
      omega_h   = if (!is.null(omega_res))
        round(omega_res$omega_h,   3)
      else NA_real_,
      omega_t   = if (!is.null(omega_res))
        round(omega_res$omega.tot, 3)
      else NA_real_
    )
  }

  # ----------------------------------------------------------
  # 4b) EFA — Varimax
  # ----------------------------------------------------------
  fa_v <- psych::fa(
    dat_study,
    nfactors = 3,
    rotate   = "varimax",
    fm       = "minres"
  )
  aligned_v <- align_factors(
    as.matrix(fa_v$loadings),
    target_matrix,
    factor_names
  )
  load_v <- aligned_v$loadings
  ev_v   <- fa_v$values[1:3]
  var_v  <- round(
    colSums(load_v^2) / nrow(load_v) * 100, 1
  )

  gt_v <- build_efa_gt(
    load_v, item_labels_short,
    item_construct, item_factor,
    ev_v, var_v, factor_names, study,
    "Varimax (orthogonal)",
    CUTOFF, ITALIC_CROSSLOADINGS
  )

  # ----------------------------------------------------------
  # 4c) EFA — Oblimin
  # ----------------------------------------------------------
  fa_o <- psych::fa(
    dat_study,
    nfactors = 3,
    rotate   = "oblimin",
    fm       = "minres"
  )
  aligned_o <- align_factors(
    as.matrix(fa_o$loadings),
    target_matrix,
    factor_names
  )
  load_o <- aligned_o$loadings
  ev_o   <- fa_o$values[1:3]
  var_o  <- round(
    colSums(load_o^2) / nrow(load_o) * 100, 1
  )

  if (!is.null(fa_o$Phi)) {
    phi_o <- fa_o$Phi[
      aligned_o$order_idx,
      aligned_o$order_idx
    ]
    rownames(phi_o) <- colnames(phi_o) <-
      factor_names
    cat("Faktorkorrelationen (Oblimin):\n")
    print(round(phi_o, 3))
  }

  gt_o <- build_efa_gt(
    load_o, item_labels_short,
    item_construct, item_factor,
    ev_o, var_o, factor_names, study,
    "Oblimin (oblique)",
    CUTOFF, ITALIC_CROSSLOADINGS
  )

  # ----------------------------------------------------------
  # 4d) EFA — Target (TargetQ)
  # ----------------------------------------------------------
  fa_unrot <- psych::fa(
    dat_study,
    nfactors = 3,
    rotate   = "none",
    fm       = "minres"
  )
  rotated_t <- GPArotation::GPFoblq(
    A          = fa_unrot$loadings,
    method     = "targetQ",
    methodArgs = list(Target = target_matrix)
  )
  load_raw_t           <- rotated_t$loadings
  rownames(load_raw_t) <- all_items
  aligned_t <- align_factors(
    load_raw_t, target_matrix, factor_names
  )
  load_t <- aligned_t$loadings
  ev_t   <- fa_unrot$values[1:3]
  var_t  <- round(
    colSums(load_t^2) / nrow(load_t) * 100, 1
  )

  tucker_phi <- round(
    diag(psych::factor.congruence(
      load_t, target_matrix
    )), 3
  )
  names(tucker_phi) <- factor_names
  cat("Tucker's phi:\n")
  print(tucker_phi)

  if (!is.null(rotated_t$Phi)) {
    phi_t <- rotated_t$Phi[
      aligned_t$order_idx,
      aligned_t$order_idx
    ]
    rownames(phi_t) <- colnames(phi_t) <-
      factor_names
    cat("Faktorkorrelationen (Target):\n")
    print(round(phi_t, 3))
  }

  gt_t <- build_efa_gt(
    load_t, item_labels_short,
    item_construct, item_factor,
    ev_t, var_t, factor_names, study,
    "Zielrotation (TargetQ, oblique)",
    CUTOFF, ITALIC_CROSSLOADINGS
  )
  gt_t_labels <- build_efa_gt_labels(
    load_t, item_labels_short,
    item_labels_long, item_construct,
    item_factor, ev_t, var_t,
    factor_names, study,
    CUTOFF, ITALIC_CROSSLOADINGS
  )

  efa_tables[[study]] <- list(
    varimax    = gt_v,
    oblimin    = gt_o,
    target     = gt_t,
    target_lbl = gt_t_labels
  )

  efa_csv_tables[[study]] <- list(
    varimax = make_efa_csv_table(
      load_v, item_labels_short, item_labels_long,
      item_construct, item_factor,
      ev_v, var_v, factor_names, study,
      "Varimax (orthogonal)"
    ),
    oblimin = make_efa_csv_table(
      load_o, item_labels_short, item_labels_long,
      item_construct, item_factor,
      ev_o, var_o, factor_names, study,
      "Oblimin (oblique)"
    ),
    target = make_efa_csv_table(
      load_t, item_labels_short, item_labels_long,
      item_construct, item_factor,
      ev_t, var_t, factor_names, study,
      "Zielrotation (TargetQ, oblique)"
    )
  )

  # ----------------------------------------------------------
  # 4e) CFA — läuft NACH EFA
  #     mit länderspezifischen Items
  # ----------------------------------------------------------
  cat("\n--- CFA:", study, "---\n")

  model_base_s <- build_cfa_model(
    study,
    add_residuals = FALSE
  )
  model_mod_s  <- build_cfa_model(
    study,
    add_residuals = TRUE
  )

  cat("Basismodell:\n")
  cat(model_base_s, "\n\n")
  cat("Modifiziertes Modell:\n")
  cat(model_mod_s,  "\n\n")

  # CFA Daten: nur Items die im
  # länderspezifischen Modell sind
  items_study <- unique(c(
    sm$EXCL$items,
    sm$POPU$items,
    sm$PRG$items
  ))
  dat_cfa <- CSES5_sub %>%
    filter(election_study_id == study) %>%
    select(all_of(items_study)) %>%
    drop_na()
  cat("N CFA:", nrow(dat_cfa), "\n")

  fit_base <- lavaan::cfa(
    model_base_s,
    data      = dat_cfa,
    estimator = "MLR",
    std.lv    = TRUE
  )
  fit_mod <- lavaan::cfa(
    model_mod_s,
    data      = dat_cfa,
    estimator = "MLR",
    std.lv    = TRUE
  )

  idx_names <- c(
    "chisq", "df", "cfi", "tli",
    "rmsea", "rmsea.ci.lower",
    "rmsea.ci.upper", "srmr"
  )
  idx_b <- lavaan::fitMeasures(
    fit_base, idx_names
  )
  idx_m <- lavaan::fitMeasures(
    fit_mod, idx_names
  )

  cat(sprintf(
    "CFA Basismodell: CFI=%.3f | RMSEA=%.3f | SRMR=%.3f\n",
    idx_b["cfi"], idx_b["rmsea"],
    idx_b["srmr"]
  ))
  cat(sprintf(
    "CFA modifiziertes Modell: CFI=%.3f | RMSEA=%.3f | SRMR=%.3f\n",
    idx_m["cfi"], idx_m["rmsea"],
    idx_m["srmr"]
  ))

  fit_results[[study]] <- tibble(
    study    = study,
    model    = c("Basismodell", "Modifiziertes Modell"),
    chisq    = round(c(
      idx_b["chisq"], idx_m["chisq"]
    ), 2),
    df       = as.integer(c(
      idx_b["df"], idx_m["df"]
    )),
    cfi      = round(c(
      idx_b["cfi"], idx_m["cfi"]
    ), 3),
    tli      = round(c(
      idx_b["tli"], idx_m["tli"]
    ), 3),
    rmsea    = round(c(
      idx_b["rmsea"], idx_m["rmsea"]
    ), 3),
    rmsea_lo = round(c(
      idx_b["rmsea.ci.lower"],
      idx_m["rmsea.ci.lower"]
    ), 3),
    rmsea_hi = round(c(
      idx_b["rmsea.ci.upper"],
      idx_m["rmsea.ci.upper"]
    ), 3),
    srmr     = round(c(
      idx_b["srmr"], idx_m["srmr"]
    ), 3)
  )
}

###############################################################################
## 5) PNG OUTPUTS — EFA
###############################################################################

cat("\n--- Speichere EFA PNGs ---\n")

for (study in expected_studies) {
  save_png(
    efa_tables[[study]]$varimax,
    paste0("efa_varimax_", study, ".png"),
    dir = DIR_PNG
  )
  save_png(
    efa_tables[[study]]$oblimin,
    paste0("efa_oblimin_", study, ".png"),
    dir = DIR_PNG
  )
  save_png(
    efa_tables[[study]]$target,
    paste0("efa_target_", study, ".png"),
    dir = DIR_PNG
  )
  save_png(
    efa_tables[[study]]$target_lbl,
    paste0("efa_target_labels_",
           study, ".png"),
    dir = DIR_PNGL
  )
}

###############################################################################
## 5b) CSV OUTPUTS — EFA
###############################################################################

cat("\n--- Speichere EFA CSVs ---\n")

for (study in expected_studies) {
  readr::write_csv(
    efa_csv_tables[[study]]$varimax,
    file.path(DIR_CSV, paste0("efa_varimax_", study, ".csv"))
  )
  readr::write_csv(
    efa_csv_tables[[study]]$oblimin,
    file.path(DIR_CSV, paste0("efa_oblimin_", study, ".csv"))
  )
  readr::write_csv(
    efa_csv_tables[[study]]$target,
    file.path(DIR_CSV, paste0("efa_target_", study, ".csv"))
  )

  # Alias für die Target-Tabelle mit langen Labels; beide Dateien
  # enthalten item_short und item_label und können im QMD unterschiedlich
  # gesetzt werden.
  readr::write_csv(
    efa_csv_tables[[study]]$target,
    file.path(DIR_CSV, paste0("efa_target_labels_", study, ".csv"))
  )

  cat("Gespeichert:", file.path(DIR_CSV, paste0("efa_varimax_", study, ".csv")), "\n")
  cat("Gespeichert:", file.path(DIR_CSV, paste0("efa_oblimin_", study, ".csv")), "\n")
  cat("Gespeichert:", file.path(DIR_CSV, paste0("efa_target_", study, ".csv")), "\n")
  cat("Gespeichert:", file.path(DIR_CSV, paste0("efa_target_labels_", study, ".csv")), "\n")
}

###############################################################################
## 6) PNG OUTPUTS — CFA: Tabelle A (Fit-Indizes)
###############################################################################

cat("\n--- Speichere CFA PNGs ---\n")

fit_df_raw <- bind_rows(fit_results) %>%
  mutate(
    study_label = unname(study_labels[study])
  ) %>%
  select(
    study, study_label, model,
    chisq, df, cfi, tli,
    rmsea, rmsea_lo, rmsea_hi, srmr
  )

fit_df <- fit_df_raw %>%
  mutate(
    chisq_str   = sprintf("%.2f", chisq),
    rmsea_str   = sprintf(
      "%.3f [%.3f, %.3f]",
      rmsea, rmsea_lo, rmsea_hi
    )
  ) %>%
  select(
    study_label, model,
    chisq_str, df,
    cfi, tli,
    rmsea_str, srmr
  )

# ----------------------------------------------------------
# CSV OUTPUTS — CFA-Fit
# ----------------------------------------------------------
# Rohformat: numerische Spalten für flexible QMD-/LaTeX-Tabellen
readr::write_csv(
  fit_df_raw,
  file.path(DIR_CSV, "tableA_cfa_fit_indices_raw.csv")
)

# Anzeigeformat: entspricht der PNG-Tabelle mit formatiertem RMSEA-KI
readr::write_csv(
  fit_df %>%
    rename(
      Studie = study_label,
      Modell = model,
      `χ²` = chisq_str,
      `RMSEA [90%-KI]` = rmsea_str,
      CFI = cfi,
      TLI = tli,
      SRMR = srmr
    ),
  file.path(DIR_CSV, "tableA_cfa_fit_indices.csv")
)

cat("Gespeichert:", file.path(DIR_CSV, "tableA_cfa_fit_indices_raw.csv"), "\n")
cat("Gespeichert:", file.path(DIR_CSV, "tableA_cfa_fit_indices.csv"), "\n")

tbl_A <- fit_df %>%
  gt(groupname_col = "study_label") %>%
  tab_header(
    title    = "CFA-Modellfit-Indizes",
    subtitle = paste(
      "Basismodell vs. modifiziertes Modell —",
      "Österreich 2017, Deutschland 2021,",
      "Griechenland 2019"
    )
  ) %>%
  cols_label(
    model     = "Modell",
    chisq_str = "χ²",
    df        = "df",
    cfi       = "CFI",
    tli       = "TLI",
    rmsea_str = "RMSEA [90%-KI]",
    srmr      = "SRMR"
  ) %>%
  tab_style(
    cell_text(weight = "bold"),
    cells_column_labels()
  ) %>%
  tab_style(
    cell_text(weight = "bold"),
    cells_row_groups()
  ) %>%
  tab_footnote(paste(
    "Schätzung: MLR (Maximum-Likelihood-Schätzung).",
    "CFI/TLI: ≥ .95 = gut, ≥ .90 = akzeptabel.",
    "RMSEA: < .06 = gut, < .08 = akzeptabel.",
    "SRMR: < .08 = gut.",
    "Das modifizierte Modell enthält theoretisch begründete korrelierte Residuen.",
    "AUT_2017: POPU = anti-elitistisch (4 Items),",
    "PRG = minimal-pragmatisch (2 Items).",
    "DEU_2021/GRC_2019: vollständige Itemsets."
  )) %>%
  cols_width(
    model     ~ px(125),
    chisq_str ~ px(95),
    df        ~ px(55),
    cfi       ~ px(75),
    tli       ~ px(75),
    rmsea_str ~ px(230),
    srmr      ~ px(75)
  ) %>%
  tab_options(table.width = px(820))

save_png(
  tbl_A,
  "tableA_cfa_fit_indices.png",
  dir = DIR_PNGC
)

###############################################################################
## 7) PNG OUTPUTS — CFA: Tabelle B (Reliabilität)
###############################################################################

reli_df <- bind_rows(reli_results) %>%
  mutate(
    study_label = unname(study_labels[study])
  ) %>%
  arrange(study, construct) %>%
  transmute(
    study,
    study_label,
    construct,
    label,
    n,
    alpha = alpha,
    omega = omega_t
  )

# ----------------------------------------------------------
# CSV OUTPUTS — Reliabilität
# ----------------------------------------------------------
# Rohformat: länderspezifische Konstruktschlüssel bleiben erhalten
readr::write_csv(
  reli_df,
  file.path(DIR_CSV, "tableB_reliability_raw.csv")
)

# Anzeigeformat: entspricht der PNG-Tabelle
readr::write_csv(
  reli_df %>%
    select(study_label, label, n, alpha, omega) %>%
    rename(
      Studie = study_label,
      Konstrukt = label,
      N = n,
      `Cronbachs α` = alpha,
      `McDonalds ω` = omega
    ),
  file.path(DIR_CSV, "tableB_reliability.csv")
)

cat("Gespeichert:", file.path(DIR_CSV, "tableB_reliability_raw.csv"), "\n")
cat("Gespeichert:", file.path(DIR_CSV, "tableB_reliability.csv"), "\n")

tbl_B <- reli_df %>%
  select(-study, -construct) %>%
  gt(groupname_col = "study_label") %>%
  tab_header(
    title    = "Reliabilitätsschätzungen",
    subtitle = paste(
      "Cronbachs α und McDonalds ω —",
      "Österreich 2017, Deutschland 2021,",
      "Griechenland 2019"
    )
  ) %>%
  cols_label(
    label     = "Konstrukt",
    n         = "N",
    alpha     = "Cronbachs α",
    omega     = "McDonalds ω"
  ) %>%
  tab_style(
    cell_text(weight = "bold"),
    cells_column_labels()
  ) %>%
  tab_style(
    cell_text(weight = "bold"),
    cells_row_groups()
  ) %>%
  fmt_missing(
    columns      = everything(),
    missing_text = "—"
  ) %>%
  tab_footnote(paste(
    "α = Cronbachs Alpha.",
    "ω = McDonalds Omega.",
    "Akzeptable Reliabilität: α / ω ≥ .60.",
    "AUT_2017: länderspezifische Itemsets",
    "nach EFA-Anpassung."
  )) %>%
  cols_width(
    label     ~ px(300),
    n         ~ px(80),
    alpha     ~ px(120),
    omega     ~ px(120)
  ) %>%
  tab_options(table.width = px(820))

save_png(
  tbl_B,
  "tableB_reliability.png",
  dir = DIR_PNGC
)

for (study_i in expected_studies) {
  reli_country_df <- reli_df %>%
    filter(study == study_i) %>%
    select(label, n, alpha, omega)

  readr::write_csv(
    reli_country_df %>%
      rename(
        Konstrukt = label,
        N = n,
        `Cronbachs α` = alpha,
        `McDonalds ω` = omega
      ),
    file.path(DIR_CSV, paste0("tableB_reliability_", study_i, ".csv"))
  )
  cat("Gespeichert:", file.path(DIR_CSV, paste0("tableB_reliability_", study_i, ".csv")), "\n")

  tbl_B_country <- reli_country_df %>%
    gt() %>%
    tab_header(
      title    = "Reliabilitätsschätzungen",
      subtitle = paste(
        "Cronbachs α und McDonalds ω —",
        study_labels[study_i]
      )
    ) %>%
    cols_label(
      label   = "Konstrukt",
      n       = "N",
      alpha   = "Cronbachs α",
      omega   = "McDonalds ω"
    ) %>%
    tab_style(
      cell_text(weight = "bold"),
      cells_column_labels()
    ) %>%
    fmt_missing(
      columns      = everything(),
      missing_text = "—"
    ) %>%
    tab_footnote(paste(
      "α = Cronbachs Alpha.",
      "ω = McDonalds Omega.",
      "Akzeptable Reliabilität: α / ω ≥ .60."
    )) %>%
    cols_width(
      label   ~ px(300),
      n       ~ px(80),
      alpha   ~ px(120),
      omega   ~ px(120)
    ) %>%
    tab_options(table.width = px(820))

  save_png(
    tbl_B_country,
    paste0("tableB_reliability_", study_i, ".png"),
    dir = DIR_PNGC
  )
}

###############################################################################
## 8) FERTIG
###############################################################################

cat("\n============================================================\n")
cat("Alle Outputs gespeichert.\n\n")
cat("EFA CSVs (", DIR_CSV, "):\n")
for (study in expected_studies) {
  cat("  efa_varimax_",       study, ".csv\n", sep="")
  cat("  efa_oblimin_",       study, ".csv\n", sep="")
  cat("  efa_target_",        study, ".csv\n", sep="")
  cat("  efa_target_labels_", study, ".csv\n", sep="")
}
cat("\nEFA PNGs (", DIR_PNG, "):\n")
for (study in expected_studies) {
  cat("  efa_varimax_",       study, ".png\n", sep="")
  cat("  efa_oblimin_",       study, ".png\n", sep="")
  cat("  efa_target_",        study, ".png\n", sep="")
}
cat("\nEFA Label PNGs (", DIR_PNGL, "):\n")
for (study in expected_studies) {
  cat("  efa_target_labels_", study, ".png\n", sep="")
}
cat("\nCFA/Reliabilität CSVs (", DIR_CSV, "):\n")
cat("  tableA_cfa_fit_indices.csv\n")
cat("  tableA_cfa_fit_indices_raw.csv\n")
cat("  tableB_reliability.csv\n")
cat("  tableB_reliability_raw.csv\n")
for (study in expected_studies) {
  cat("  tableB_reliability_", study, ".csv\n", sep="")
}
cat("\nCFA PNGs (", DIR_PNGC, "):\n")
cat("  tableA_cfa_fit_indices.png\n")
cat("  tableB_reliability.png\n")
for (study in expected_studies) {
  cat("  tableB_reliability_", study, ".png\n", sep="")
}
cat("============================================================\n")
# @ende

# 01.04  Item- und Skalenverteilungen ----
# @schritt 01.04
source(if (file.exists("analysis/_activate_manuscript_exports.R")) "analysis/_activate_manuscript_exports.R" else "_activate_manuscript_exports.R")

###############################################################################
## DISS_2026 — 01_B_deskriptive_item_skalen_histogramme_DE.R
## Deskriptive Analyse der verwendeten Demokratie-Items und Skalen
## + Histogramme der Items, Faktorwerte und Rohwert/z-Vergleiche
##
## Messmodelle:
##   AUT_2017:
##     EXCL = EXCL1–5        (exklusionistische Demokratie)          5 Items
##     POPU = POPU2–5        (anti-elitistische Demokratie)          4 Items
##     PRG  = PRG2–3         (minimal-pragmatische Demokratie)       2 Items
##
##   DEU_2021 + GRC_2019:
##     EXCL = EXCL1–5        (exklusionistische Demokratie)          5 Items
##     POPU = POPU1–5        (populistische Demokratie)              5 Items
##     PRG  = PRG1–4         (pragmatische Demokratie)               4 Items
##
## Methode: Faktorwerte aus EFA mit obliquer Target-Rotation (TargetQ)
##
## Input:  data/processed/cses5/derived/CSES5_20262301_prepared.rds
## Output: outputs/tables/cses5/01_B_deskriptive_item_skalen_histogramme_DE/
##         outputs/plots/cses5/01_B_deskriptive_item_skalen_histogramme_DE/ (PNG + PDF)
##
## Hinweis: Dieses Skript ist eine reine deskriptive Vorstufe. Es liest den
##          vorbereiteten CSES5-Datensatz ein, rekonstruiert die Skalenwerte
##          in-memory und schreibt keine Datendatei zurück.
###############################################################################
suppressPackageStartupMessages({
  library(tidyverse)
  library(psych)
  library(GPArotation)
  library(cowplot)
  library(ggh4x)
  library(here)
})

###############################################################################
## 0) PFADE
###############################################################################

DIR_DERIVED <- here("data", "processed", "cses5", "derived")
dir.create(DIR_DERIVED, recursive = TRUE, showWarnings = FALSE)

PATH_IN  <- file.path(DIR_DERIVED, "CSES5_20262301_prepared.rds")

DIR_TAB  <- here("outputs", "tables", "cses5", "01_B_deskriptive_item_skalen_histogramme_DE")
dir.create(DIR_TAB, recursive = TRUE, showWarnings = FALSE)
PATH_SUMMARY <- file.path(DIR_TAB, "summary_factorscores_20262301.csv")
PATH_ITEM_DESC <- file.path(DIR_TAB, "deskriptive_items_20262301.csv")
PATH_SCALE_DESC <- file.path(DIR_TAB, "deskriptive_skalen_20262301.csv")

DIR_HIST        <- here("outputs", "plots", "cses5", "01_B_deskriptive_item_skalen_histogramme_DE")
DIR_HIST_SCORES <- file.path(DIR_HIST, "scores_png")
DIR_HIST_ITEMS  <- file.path(DIR_HIST, "items_png")
DIR_HIST_ALL_ITEMS <- file.path(DIR_HIST, "all_postulated_items_png")
DIR_HIST_PDF    <- file.path(DIR_HIST, "pdf")
for (d in c(DIR_HIST_SCORES, DIR_HIST_ITEMS, DIR_HIST_ALL_ITEMS, DIR_HIST_PDF)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

if (!file.exists(PATH_IN)) {
  stop("Input RDS nicht gefunden: ", PATH_IN)
}

###############################################################################
## 1) DATEN LADEN
###############################################################################

CSES5 <- readRDS(PATH_IN)
stopifnot("election_study_id" %in% names(CSES5),
          "respondent_id"     %in% names(CSES5))

cat("Datensatz geladen | N =", nrow(CSES5), "| Variablen =", ncol(CSES5), "\n")
cat("N je Studie:\n"); print(table(CSES5$election_study_id))

###############################################################################
## 2) ITEM-DEFINITIONEN
###############################################################################

all_items_excl <- c("majority_over_minority_rev", "minorities_adapt_rev",
                    "follow_customs_rev",          "immig_harm_culture_rev",
                    "born_country_rev")

all_items_popu <- c("people_make_policy_rev",  "pol_no_care_rev",
                    "pol_for_rich_rev",         "corruption_widespread_rev",
                    "pol_main_problem_rev")

all_items_prg  <- c("comp_sellout",           "voting_makes_difference",
                    "power_makes_difference",  "pol_trustworthy_rev")

# Zentrale Item-Metadaten (Kurzname + langer Name)
item_meta <- tribble(
  ~var,                          ~short,   ~long,
  "majority_over_minority_rev",  "EXCL1",  "Mehrheit soll sich gegenüber Minderheitsrechten durchsetzen (rekodiert)",
  "minorities_adapt_rev",        "EXCL2",  "Minderheiten sollen sich nationalen Gepflogenheiten anpassen (rekodiert)",
  "follow_customs_rev",          "EXCL3",  "Befolgung nationaler Gepflogenheiten ist wichtig (rekodiert)",
  "immig_harm_culture_rev",      "EXCL4",  "Einwanderer schaden der nationalen Kultur (rekodiert)",
  "born_country_rev",            "EXCL5",  "Im Land geboren zu sein ist wichtig (rekodiert)",
  "people_make_policy_rev",      "POPU1",  "Das Volk, nicht Politiker, soll Politik bestimmen (rekodiert)",
  "pol_no_care_rev",             "POPU2",  "Politiker kümmern sich nicht um die Menschen (rekodiert)",
  "pol_for_rich_rev",            "POPU3",  "Politiker dienen nur Reichen und Mächtigen (rekodiert)",
  "corruption_widespread_rev",   "POPU4",  "Politische Korruption ist weit verbreitet (rekodiert)",
  "pol_main_problem_rev",        "POPU5",  "Politiker sind das Hauptproblem (rekodiert)",
  "comp_sellout",                "PRG1",   "Ablehnung von: Kompromiss bedeutet Ausverkauf (rekodiert)",
  "voting_makes_difference",     "PRG2",   "Wählen macht einen großen Unterschied",
  "power_makes_difference",      "PRG3",   "Wer Macht hat, macht einen großen Unterschied",
  "pol_trustworthy_rev",         "PRG4",   "Die meisten Politiker sind vertrauenswürdig (rekodiert)"
)

# Länderspezifische Messmodelle
study_models <- list(

  AUT_2017 = list(
    EXCL = list(items      = all_items_excl,
                label      = "Exklusionistische Demokratie",
                score_name = "EXCL_score"),
    POPU = list(items      = all_items_popu[2:5],
                label      = "Anti-elitistische Demokratie",
                score_name = "Anti_Elitist_score"),
    PRG  = list(items      = c("voting_makes_difference",
                               "power_makes_difference"),
                label      = "Minimal-pragmatische Demokratie",
                score_name = "Minimal_PRG_score")
  ),

  DEU_2021 = list(
    EXCL = list(items      = all_items_excl,
                label      = "Exklusionistische Demokratie",
                score_name = "EXCL_score"),
    POPU = list(items      = all_items_popu,
                label      = "Populistische Demokratie",
                score_name = "POPU_score"),
    PRG  = list(items      = all_items_prg,
                label      = "Pragmatische Demokratie",
                score_name = "PRG_score")
  ),

  GRC_2019 = list(
    EXCL = list(items      = all_items_excl,
                label      = "Exklusionistische Demokratie",
                score_name = "EXCL_score"),
    POPU = list(items      = all_items_popu,
                label      = "Populistische Demokratie",
                score_name = "POPU_score"),
    PRG  = list(items      = all_items_prg,
                label      = "Pragmatische Demokratie",
                score_name = "PRG_score")
  )
)

study_labels <- c(
  AUT_2017 = "Österreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

###############################################################################
## 3) HILFSFUNKTIONEN
###############################################################################

build_target <- function(model) {
  n_excl  <- length(model$EXCL$items)
  n_popu  <- length(model$POPU$items)
  n_prg   <- length(model$PRG$items)
  n_total <- n_excl + n_popu + n_prg
  target  <- matrix(0, nrow = n_total, ncol = 3)
  target[1:n_excl,                         1] <- 1
  target[(n_excl+1):(n_excl+n_popu),       2] <- 1
  target[(n_excl+n_popu+1):n_total,        3] <- 1
  target
}

align_factors <- function(loadings_raw, target_matrix, factor_names) {
  cong      <- psych::factor.congruence(loadings_raw, target_matrix)
  order_idx <- apply(abs(cong), 2, which.max)
  if (length(unique(order_idx)) < length(order_idx)) {
    warning("Faktor-Zuordnung nicht eindeutig")
  }
  loadings_ordered <- loadings_raw[, order_idx, drop = FALSE]
  colnames(loadings_ordered) <- factor_names
  for (j in seq_along(factor_names)) {
    target_items <- which(target_matrix[, j] == 1)
    if (mean(loadings_ordered[target_items, j], na.rm = TRUE) < 0) {
      loadings_ordered[, j] <- loadings_ordered[, j] * -1
      cat("  Vorzeichen gespiegelt:", factor_names[j], "\n")
    }
  }
  list(loadings = loadings_ordered, order_idx = order_idx)
}

###############################################################################
## 4) FAKTORWERTE BERECHNEN JE LAND
###############################################################################

scores_list  <- list()
summary_list <- list()
factor_names <- c("EXCL", "POPU", "PRG")

for (study in names(study_models)) {

  cat("\n============================================================\n")
  cat(study, "\n")
  cat("============================================================\n")

  model       <- study_models[[study]]
  items_study <- c(model$EXCL$items, model$POPU$items, model$PRG$items)

  dat_study <- CSES5 %>%
    filter(election_study_id == study) %>%
    select(respondent_id, all_of(items_study)) %>%
    drop_na()

  cat("N (complete cases):", nrow(dat_study), "\n")

  dat_items <- dat_study %>% select(all_of(items_study))
  target    <- build_target(model)

  fa_unrot <- psych::fa(dat_items, nfactors = 3,
                        rotate = "none", fm = "minres")

  rotated <- GPArotation::GPFoblq(
    A          = fa_unrot$loadings,
    method     = "targetQ",
    methodArgs = list(Target = target)
  )

  load_raw           <- rotated$loadings
  rownames(load_raw) <- items_study
  aligned            <- align_factors(load_raw, target, factor_names)
  load_aligned       <- aligned$loadings

  cat("\nLadungen (ausgerichtet):\n")
  print(round(load_aligned, 3))

  fs <- psych::factor.scores(
    x      = dat_items,
    f      = load_aligned,
    method = "regression",
    rho    = cor(dat_items, use = "pairwise.complete.obs")
  )

  scores_raw <- as.data.frame(fs$scores)
  colnames(scores_raw) <- factor_names

  scores_z <- as.data.frame(scale(scores_raw))
  colnames(scores_z) <- paste0(factor_names, "_z")

  sn_excl <- model$EXCL$score_name
  sn_popu <- model$POPU$score_name
  sn_prg  <- model$PRG$score_name

  scores_named <- scores_raw %>%
    rename(!!sn_excl := EXCL,
           !!sn_popu := POPU,
           !!sn_prg  := PRG)

  scores_named_z <- scores_z %>%
    rename(!!paste0(sn_excl, "_z") := EXCL_z,
           !!paste0(sn_popu, "_z") := POPU_z,
           !!paste0(sn_prg,  "_z") := PRG_z)

  scores_list[[study]] <- bind_cols(
    dat_study %>% select(respondent_id),
    scores_named,
    scores_named_z
  )

  tucker <- round(diag(psych::factor.congruence(load_aligned, target)), 3)
  names(tucker) <- factor_names
  cat("\nTucker's phi:\n"); print(tucker)

  if (!is.null(rotated$Phi)) {
    phi <- rotated$Phi[aligned$order_idx, aligned$order_idx]
    rownames(phi) <- colnames(phi) <- factor_names
    cat("\nFaktorkorrelationen:\n"); print(round(phi, 3))
  }

  summary_list[[study]] <- tibble(
    study      = study,
    construct  = c(model$EXCL$label, model$POPU$label, model$PRG$label),
    score_name = c(sn_excl, sn_popu, sn_prg),
    n_items    = c(length(model$EXCL$items),
                   length(model$POPU$items),
                   length(model$PRG$items)),
    tucker_phi = tucker,
    n_valid    = nrow(dat_study),
    mean_score = c(mean(scores_named[[sn_excl]]),
                   mean(scores_named[[sn_popu]]),
                   mean(scores_named[[sn_prg]])),
    sd_score   = c(sd(scores_named[[sn_excl]]),
                   sd(scores_named[[sn_popu]]),
                   sd(scores_named[[sn_prg]]))
  )

  cat("\nSummary:\n"); print(summary_list[[study]])
}

###############################################################################
## 5) SCORES IN CSES5 JOINEN
###############################################################################

cat("\n============================================================\n")
cat("Faktorwerte werden wieder mit CSES5 verbunden...\n")

score_pattern <- "EXCL_score|POPU_score|PRG_score|Anti_Elitist|Minimal_PRG"
CSES5_clean   <- CSES5 %>% select(-matches(score_pattern))

scores_combined <- bind_rows(
  lapply(names(scores_list), function(s) {
    scores_list[[s]] %>% mutate(election_study_id = s)
  })
)

CSES5_operationalised <- CSES5_clean %>%
  left_join(scores_combined, by = c("respondent_id", "election_study_id"))

stopifnot(!any(str_detect(names(CSES5_operationalised), "\\.x|\\.y")))

score_vars <- names(CSES5_operationalised)[
  str_detect(names(CSES5_operationalised), score_pattern)
]
cat("Score-Variablen (", length(score_vars), "):\n")
print(score_vars)

###############################################################################
## 6) DESKRIPTIVE TABELLEN
###############################################################################

cat("\n============================================================\n")
cat("Erstelle deskriptive Tabellen für Items und Skalen...\n")

make_item_descriptives <- function(dat, model, study) {
  item_map <- bind_rows(
    tibble(
      var = model$EXCL$items,
      construct = model$EXCL$label,
      item_short = paste0("EXCL", seq_along(model$EXCL$items))
    ),
    tibble(
      var = model$POPU$items,
      construct = model$POPU$label,
      item_short = paste0("POPU", seq_along(model$POPU$items))
    ),
    tibble(
      var = model$PRG$items,
      construct = model$PRG$label,
      item_short = paste0("PRG", seq_along(model$PRG$items))
    )
  ) %>%
    left_join(item_meta, by = "var") %>%
    mutate(item_label = coalesce(.data$long, .data$item_short))

  dat %>%
    filter(.data$election_study_id == .env$study) %>%
    select(any_of(item_map$var)) %>%
    pivot_longer(everything(), names_to = "var", values_to = "value") %>%
    mutate(value_num = suppressWarnings(as.numeric(as.character(.data$value)))) %>%
    left_join(item_map, by = "var") %>%
    group_by(var, item_short, item_label, construct) %>%
    summarise(
      study = .env$study,
      study_label = .env$study_labels[[.env$study]],
      n_total = n(),
      n_valid = sum(!is.na(.data$value_num)),
      n_missing = sum(is.na(.data$value_num)),
      mean = mean(.data$value_num, na.rm = TRUE),
      sd = sd(.data$value_num, na.rm = TRUE),
      min = min(.data$value_num, na.rm = TRUE),
      max = max(.data$value_num, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    select(study, study_label, construct, item_short, var, item_label,
           n_total, n_valid, n_missing, mean, sd, min, max)
}

make_scale_descriptives <- function(dat, model, study) {
  scale_map <- tibble(
    construct = c(model$EXCL$label, model$POPU$label, model$PRG$label),
    score_raw = c(model$EXCL$score_name,
                  model$POPU$score_name,
                  model$PRG$score_name),
    score_z = paste0(c(model$EXCL$score_name,
                       model$POPU$score_name,
                       model$PRG$score_name), "_z")
  )

  bind_rows(
    scale_map %>%
      transmute(construct, score = score_raw, scaling = "Faktorisiert"),
    scale_map %>%
      transmute(construct, score = score_z, scaling = " Faktorisiert + z-standardisiert")
  ) %>%
    left_join(
      dat %>%
        filter(.data$election_study_id == .env$study) %>%
        select(all_of(c(scale_map$score_raw, scale_map$score_z))) %>%
        pivot_longer(everything(), names_to = "score", values_to = "value"),
      by = "score"
    ) %>%
    group_by(construct, score, scaling) %>%
    summarise(
      study = .env$study,
      study_label = .env$study_labels[[.env$study]],
      n_total = n(),
      n_valid = sum(!is.na(.data$value)),
      n_missing = sum(is.na(.data$value)),
      mean = mean(.data$value, na.rm = TRUE),
      sd = sd(.data$value, na.rm = TRUE),
      min = min(.data$value, na.rm = TRUE),
      max = max(.data$value, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    select(study, study_label, construct, score, scaling,
           n_total, n_valid, n_missing, mean, sd, min, max)
}

item_descriptives <- bind_rows(
  lapply(names(study_models), function(study) {
    make_item_descriptives(CSES5, study_models[[study]], study)
  })
)

scale_descriptives <- bind_rows(
  lapply(names(study_models), function(study) {
    make_scale_descriptives(CSES5_operationalised, study_models[[study]], study)
  })
)

write_csv(item_descriptives, PATH_ITEM_DESC)
write_csv(scale_descriptives, PATH_SCALE_DESC)
cat("Item-Deskription gespeichert:  ", PATH_ITEM_DESC, "\n")
cat("Skalen-Deskription gespeichert:", PATH_SCALE_DESC, "\n")

###############################################################################
## 7) HISTOGRAMME
###############################################################################

cat("\n============================================================\n")
cat("Erstelle Histogramme...\n")

# Score-Konfiguration je Land
plot_config <- list(
  AUT_2017 = tibble(
    score_z = c("EXCL_score_z", "Anti_Elitist_score_z", "Minimal_PRG_score_z"),
    label   = c("Exklusionistische Demokratie (z)",
                "Anti-elitistische Demokratie (z)",
                "Minimal-pragmatische Demokratie (z)")
  ),
  DEU_2021 = tibble(
    score_z = c("EXCL_score_z", "POPU_score_z", "PRG_score_z"),
    label   = c("Exklusionistische Demokratie (z)",
                "Populistische Demokratie (z)",
                "Pragmatische Demokratie (z)")
  ),
  GRC_2019 = tibble(
    score_z = c("EXCL_score_z", "POPU_score_z", "PRG_score_z"),
    label   = c("Exklusionistische Demokratie (z)",
                "Populistische Demokratie (z)",
                "Pragmatische Demokratie (z)")
  )
)

# ----------------------------------------------------------
# 7a) Histogramme der standardisierten Skalenwerte
# ----------------------------------------------------------
plot_scores <- function(dat, config, study) {

  d_long <- dat %>%
    filter(election_study_id == study) %>%
    select(all_of(config$score_z)) %>%
    pivot_longer(everything(),
                 names_to  = "score",
                 values_to = "value") %>%
    drop_na(value) %>%                          # FIX: NAs entfernen
    left_join(config %>% rename(score = score_z), by = "score") %>%
    mutate(label = factor(label, levels = config$label))

  ggplot(d_long, aes(x = value)) +
    geom_histogram(bins = 40, fill = "grey30",
                   color = "white", linewidth = 0.2) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "grey60") +
    facet_wrap(~ label, ncol = 3, scales = "free_y") +
    labs(
      title    = paste0(study_labels[study],
                        " - Verteilung der standardisierten Skalenwerte"),
      subtitle = "z-standardisierte Faktorwerte",
      x        = "Standardisierter Skalenwert (z)",
      y        = "Anzahl der Befragten",
      caption  = "Quelle: CSES Modul 5; eigene Berechnung."
    ) +
    theme_minimal(base_size = 14) +
    theme(
      plot.title       = element_text(face = "bold", size = 14),
      plot.subtitle    = element_text(size = 12, color = "grey40"),
      strip.text       = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )
}

# ----------------------------------------------------------
# 7b) Item-Histogramme
# ----------------------------------------------------------
plot_items <- function(dat, model, study) {

  items_excl <- model$EXCL$items
  items_popu <- model$POPU$items
  items_prg  <- model$PRG$items

  all_item_vars <- c(items_excl, items_popu, items_prg)

  short_excl <- paste0("EXCL", seq_along(items_excl))
  short_popu <- paste0("POPU", seq_along(items_popu))
  short_prg  <- paste0("PRG",  seq_along(items_prg))
  all_shorts <- c(short_excl, short_popu, short_prg)

  item_short_map <- tibble(
    var   = all_item_vars,
    short = all_shorts,
    block = c(rep(model$EXCL$label, length(items_excl)),
              rep(model$POPU$label, length(items_popu)),
              rep(model$PRG$label,  length(items_prg)))
  )

  d_long <- dat %>%
    filter(election_study_id == study) %>%
    select(any_of(all_item_vars)) %>%
    pivot_longer(everything(),
                 names_to  = "var",
                 values_to = "value") %>%
    mutate(
      value = suppressWarnings(as.integer(as.character(value))),
      value = ifelse(value %in% 1:5, value, NA_integer_),
      value = factor(value, levels = 1:5)
    ) %>%
    left_join(item_short_map, by = "var") %>%
    mutate(
      short = factor(short, levels = all_shorts),
      block = factor(block, levels = c(model$EXCL$label,
                                       model$POPU$label,
                                       model$PRG$label))
    ) %>%
    filter(!is.na(short))

  ggplot(d_long, aes(x = value)) +
    geom_bar(na.rm = TRUE, fill = "grey30") +
    ggh4x::facet_nested(
      ~ block + short,
      scales    = "fixed",
      nest_line = element_line(linewidth = 0.5)
    ) +
    scale_x_discrete(drop = FALSE) +
    labs(
      title    = paste0(study_labels[study],
                        " - Itemverteilungen nach Konstrukt"),
      subtitle = paste0(model$EXCL$label, "  |  ",
                        model$POPU$label, "  |  ",
                        model$PRG$label),
      x = "Antwortskala (1-5)",
      y = "Anzahl der Antworten",
      caption = "Hinweis: Die Itemkürzel entsprechen der Reihenfolge im jeweiligen Messmodell. Quelle: CSES Modul 5; eigene Berechnung."
    ) +
    theme_minimal(base_size = 14) +
    theme(
      plot.title        = element_text(face = "bold"),
      plot.subtitle     = element_text(size = 12, color = "grey40"),
      strip.text        = element_text(face = "bold", size = 12),
      panel.grid.minor  = element_blank(),
      panel.spacing     = unit(0.3, "lines")
    )
}

# ----------------------------------------------------------
# 7c) Alle postulierten Items je Studie
# ----------------------------------------------------------
plot_all_postulated_items <- function(dat, study) {

  # Kurztexte beschreiben den hohen Skalenpol. Reihenfolge wie in Kapitel 7.
  items <- bind_rows(
    "Exklusionistische Perspektive" = tribble(
      ~var,                         ~item,                                  ~maximum,
      "majority_over_minority_rev","Mehrheitswille vor\nMinderheitenrechten",            5L,
      "minorities_adapt_rev",      "Minderheiten sollen\nsich anpassen",                 5L,
      "follow_customs_rev",        "Für Zugehörigkeit zählt,\nBräuche zu befolgen",      4L,
      "immig_harm_culture_rev",    "Zuwanderung\nschadet der Kultur",                    5L,
      "born_country_rev",          "Geburt im Land zählt\nfür die Zugehörigkeit",        4L
    ),
    "Populistische Perspektive" = tribble(
      ~var,                        ~item,                                   ~maximum,
      "people_make_policy_rev",    "Das Volk soll\nPolitik bestimmen",                   5L,
      "pol_no_care_rev",           "Politiker kümmern sich\nnicht um die Menschen",      5L,
      "pol_for_rich_rev",          "Politik nur für Reiche\nund Mächtige",               5L,
      "corruption_widespread_rev", "Politische Korruption\nist weit verbreitet",         4L,
      "pol_main_problem_rev",      "Politiker sind\ndas Hauptproblem",                   5L
    ),
    "Pragmatische Perspektive" = tribble(
      ~var,                      ~item,                                  ~maximum,
      "comp_sellout",              "Kompromisse sind\nkein Prinzipienverrat",            5L,
      "power_makes_difference",    "Es zählt,\nwer regiert",                             5L,
      "voting_makes_difference",   "Es zählt,\nwen man wählt",                           5L,
      "pol_trustworthy_rev",       "Die meisten Politiker\nsind vertrauenswürdig",       5L
    ),
    .id = "construct"
  ) %>%
    mutate(
      construct = factor(.data$construct, levels = unique(.data$construct)),
      item = factor(.data$item, levels = .data$item)
    )

  counts <- dat %>%
    filter(.data$election_study_id == .env$study) %>%
    select(all_of(items$var)) %>%
    pivot_longer(everything(), names_to = "var", values_to = "value") %>%
    mutate(value = as.integer(as.character(.data$value))) %>%
    count(var, value, name = "n")

  # Auch unbelegte Antwortstufen und fehlende Angaben werden ausgewiesen.
  bars <- expand_grid(items, value = c(1:5, NA_integer_)) %>%
    filter(is.na(.data$value) | .data$value <= .data$maximum) %>%
    left_join(counts, by = c("var", "value")) %>%
    mutate(
      n = replace_na(.data$n, 0L),
      answer = factor(replace_na(as.character(.data$value), "k. A."),
                      levels = c(as.character(1:5), "k. A."))
    )
  stopifnot(sum(bars$n) == sum(counts$n))

  ggplot(bars, aes(x = answer, y = n)) +
    geom_col(fill = "grey30") +
    ggh4x::facet_nested_wrap(
      vars(construct, item), ncol = 5, scales = "free_x",
      strip = ggh4x::strip_nested(
        by_layer_x = TRUE,
        text_x = list(element_text(face = "bold"), element_text(face = "plain")),
        background_x = list(element_rect(fill = "grey93", colour = NA), element_blank())
      )
    ) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.06))) +
    labs(
      title = unname(study_labels[study]),
      x = "Antwortwert", y = "Anzahl der Befragten",
      caption = paste(
        "Hohe Werte stehen für die jeweils genannte Haltung. k. A. = keine gültige Angabe.",
        "Quelle: CSES Modul 5, eigene Berechnung.", sep = "\n"
      )
    ) +
    theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(face = "bold", size = 20),
      axis.title = element_text(size = 15),
      axis.text = element_text(size = 12),
      strip.text.x = element_text(size = 12, lineheight = 0.95, margin = margin(3, 0, 3, 0)),
      plot.caption = element_text(size = 11, hjust = 0),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      panel.spacing.x = unit(0.45, "lines"),
      panel.spacing.y = unit(0.5, "lines"),
      plot.margin = margin(8, 12, 8, 8)
    )
}

# ----------------------------------------------------------
# 7d) Rohwerte und z-standardisierte Faktorwerte im Vergleich
# ----------------------------------------------------------
plot_raw_vs_z <- function(dat, model, study) {

  construct_map <- tibble(
    construct = c(model$EXCL$label, model$POPU$label, model$PRG$label),
    raw_score = c(model$EXCL$score_name,
                  model$POPU$score_name,
                  model$PRG$score_name),
    z_score   = paste0(raw_score, "_z")
  )

  score_map <- bind_rows(
    construct_map %>%
      transmute(score = raw_score,
                construct = construct,
                scaling = "Faktorisiert"),
    construct_map %>%
      transmute(score = z_score,
                construct = construct,
                scaling = "z-standardisiert")
  )

  d_long <- dat %>%
    filter(election_study_id == study) %>%
    select(all_of(score_map$score)) %>%
    pivot_longer(everything(),
                 names_to = "score",
                 values_to = "value") %>%
    drop_na(value) %>%
    left_join(score_map, by = "score") %>%
    mutate(
      construct = factor(construct, levels = construct_map$construct),
      scaling = factor(scaling, levels = c("Faktorisiert", "z-standardisiert"))
    )

  ggplot(d_long, aes(x = value)) +
    geom_histogram(bins = 40, fill = "grey30",
                   color = "white", linewidth = 0.2) +
    geom_vline(data = d_long %>% filter(scaling == "z-standardisiert"),
               xintercept = 0, linetype = "dashed", color = "grey60") +
    facet_grid(construct ~ scaling, scales = "free") +
    labs(
      title    = paste0(study_labels[study],
                        " - faktorisierte und standardisierte Skalenwerte im Vergleich"),
      subtitle = "Die z-Standardisierung verschiebt die Verteilung auf Mittelwert 0 und skaliert sie auf Standardabweichung 1; die Verteilungsform bleibt erhalten.",
      x        = "Wert",
      y        = "Anzahl der Befragten",
      caption  = "Quelle: CSES Modul 5; eigene Berechnung."
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title       = element_text(face = "bold", size = 13),
      plot.subtitle    = element_text(size = 9.5, color = "grey40"),
      strip.text       = element_text(face = "bold"),
      panel.grid.minor = element_blank(),
      panel.spacing    = unit(0.7, "lines")
    )
}

# ----------------------------------------------------------
# 7e) Plots speichern
# ----------------------------------------------------------

DIR_HIST_RAWZ <- file.path(DIR_HIST, "raw_vs_z_png")
dir.create(DIR_HIST_RAWZ, recursive = TRUE, showWarnings = FALSE)

pdf_scores <- file.path(DIR_HIST_PDF, "hist_scores_ALL_20262301.pdf")
pdf_items  <- file.path(DIR_HIST_PDF, "hist_items_ALL_20262301.pdf")
pdf_all_items <- file.path(DIR_HIST_PDF, "hist_all_postulated_items_ALL_20262301.pdf")
pdf_rawz   <- file.path(DIR_HIST_PDF, "hist_raw_vs_z_ALL_20262301.pdf")

# --- Score PNGs ---
score_plots <- list()
for (study in names(study_models)) {
  p <- plot_scores(CSES5_operationalised, plot_config[[study]], study)
  ggsave(
    file.path(DIR_HIST_SCORES, paste0("hist_scores_", study, ".png")),
    p, width = 12, height = 5, dpi = 300
  )
  score_plots[[study]] <- p
  cat("PNG gespeichert: hist_scores_", study, ".png\n", sep = "")
}

# --- Score PDF ---
pdf(pdf_scores, width = 12, height = 5)
for (study in names(study_models)) print(score_plots[[study]])
dev.off()
cat("PDF gespeichert:", pdf_scores, "\n")

# --- Item PNGs ohne ausformulierte Itemlegende ---
item_plots <- list()
for (study in names(study_models)) {
  p <- plot_items(CSES5_operationalised, study_models[[study]], study)
  ggsave(
    file.path(DIR_HIST_ITEMS, paste0("hist_items_", study, ".png")),
    p, width = 13.5, height = 5.8, dpi = 300
  )
  item_plots[[study]] <- p
  cat("PNG gespeichert: hist_items_", study, ".png\n", sep = "")
}

# --- Item PDF ---
pdf(pdf_items, width = 13.5, height = 5.8)
for (study in names(study_models)) print(item_plots[[study]])
dev.off()
cat("PDF gespeichert:", pdf_items, "\n")

# --- Alle postulierten Items PNGs ---
all_item_plots <- list()
for (study in names(study_models)) {
  p <- plot_all_postulated_items(CSES5, study)
  # Im Buch setzt Quarto die Anmerkung mit einem klickbaren Abschnittsverweis.
  standalone <- p + labs(caption = paste(
    "Die Kurztexte paraphrasieren die Items. Die englischen Originalformulierungen",
    "stehen in den Fußnoten zu Beginn von Abschnitt 5.2.",
    p$labels$caption, sep = "\n"
  ))
  ggsave(
    file.path(DIR_HIST_ALL_ITEMS, paste0("hist_all_postulated_items_", study, ".png")),
    standalone, width = 10.8, height = 7.4, dpi = 300, manuscript_plot = p
  )
  all_item_plots[[study]] <- standalone
  cat("PNG gespeichert: hist_all_postulated_items_", study, ".png\n", sep = "")
}

# --- Alle postulierten Items PDF ---
pdf(pdf_all_items, width = 10.8, height = 7.4)
for (study in names(study_models)) print(all_item_plots[[study]])
dev.off()
cat("PDF gespeichert:", pdf_all_items, "\n")

# --- Rohwert/z-Vergleich PNGs ---
rawz_plots <- list()
for (study in names(study_models)) {
  p <- plot_raw_vs_z(CSES5_operationalised, study_models[[study]], study)
  ggsave(
    file.path(DIR_HIST_RAWZ, paste0("hist_raw_vs_z_", study, ".png")),
    p, width = 12, height = 8, dpi = 300
  )
  rawz_plots[[study]] <- p
  cat("PNG gespeichert: hist_raw_vs_z_", study, ".png\n", sep = "")
}

# --- Rohwert/z-Vergleich PDF ---
pdf(pdf_rawz, width = 12, height = 8)
for (study in names(study_models)) print(rawz_plots[[study]])
dev.off()
cat("PDF gespeichert:", pdf_rawz, "\n")

###############################################################################
## 8) ZUSAMMENFASSUNG SPEICHERN UND ABSCHLUSS
###############################################################################

summary_table <- bind_rows(summary_list)
write_csv(summary_table, PATH_SUMMARY)

cat("\n============================================================\n")
cat("Fertig.\n\n")
cat("Datendatei:     nicht gespeichert; dieses Skript schreibt nur Tabellen und Plots\n")
cat("Summary CSV:    ", PATH_SUMMARY,     "\n")
cat("Items CSV:      ", PATH_ITEM_DESC,   "\n")
cat("Skalen CSV:     ", PATH_SCALE_DESC,  "\n\n")
cat("Scores PNG:     ", DIR_HIST_SCORES,  "\n")
cat("Items PNG:      ", DIR_HIST_ITEMS,   "\n")
cat("Alle Items PNG: ", DIR_HIST_ALL_ITEMS, "\n")
cat("Raw/z PNG:      ", DIR_HIST_RAWZ,    "\n")
cat("PDFs:           ", DIR_HIST_PDF,     "\n\n")
cat("Score-Variablen:\n")
cat("  AUT_2017: EXCL_score(_z), Anti_Elitist_score(_z), Minimal_PRG_score(_z)\n")
cat("  DEU_2021: EXCL_score(_z), POPU_score(_z), PRG_score(_z)\n")
cat("  GRC_2019: EXCL_score(_z), POPU_score(_z), PRG_score(_z)\n")
cat("============================================================\n")
# @ende

# 01.07  Vier Skalentransformationen vergleichen ----
# @schritt 01.07
source(if (file.exists("analysis/_activate_manuscript_exports.R")) "analysis/_activate_manuscript_exports.R" else "_activate_manuscript_exports.R")

###############################################################################
## DISS_2026 -- 02_B
## Vergleich verschiedener Score-Transformationen
##
## Zweck:
##   Dieses Skript prueft, wie sich unterschiedliche Transformationen der
##   validierten Demokratieperspektiven zueinander verhalten.
##
##   Wichtig: Die skalenmittige Hauptoperationalisierung wird NICHT in diesem
##   Skript neu berechnet, sondern aus der zentral erzeugten RDS-Datei gelesen.
##   Sie beruht damit auf der itemweisen Transformation unterschiedlicher
##   Itemskalen:
##      5-stufige Items: (x - 3) / 2
##      4-stufige Items: (x - 2.5) / 1.5
##
##   Verglichen werden je Land und Konstrukt:
##     A) EFA-basierter Faktorwert, nicht z-standardisiert (falls vorhanden)
##     B) Rohindex auf der urspruenglichen Antwortmetrik
##     C) z-standardisierter Rohindex, laender- und konstruktintern
##     D) skalenmittige Hauptoperationalisierung [-1, +1], itemweise gebildet
##
##   Zentrale Diagnose:
##     Wie viele Personen haben raw_index_z < 0, aber scaled_midpoint > 0?
##     Diese Faelle liegen relativ unter dem jeweiligen Landes-/Konstruktmittel,
##     aber weiterhin oberhalb der theoretischen Skalenmitte.
##
## Input:
##   data/processed/cses5/derived/CSES5_20262301_operationalised_scaled_midpoint.rds
##
## Output:
##   outputs/reli_vali_DE_v3_CFA_tables_wide/02_C_score_transformations/
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(gt)
  library(here)
})

###############################################################################
## 0) PFADE
###############################################################################

PATH_OP <- here(
  "data", "processed", "cses5", "derived",
  "CSES5_20262301_operationalised_scaled_midpoint.rds"
)

## Optional: alte factor-score-basierte Operationalisierung.
## Sie wird nur fuer den Vergleich als eigene Scorevariante genutzt.
## Die Hauptoperationalisierung bleibt die itemweise skalenmittige RDS-Datei oben.
PATH_FACTOR_OLD <- here(
  "data", "processed", "cses5", "derived",
  "CSES5_20262301_operationalised.rds"
)

DIR_BASE <- here(
  "outputs",
  "reli_vali_DE_v3_CFA_tables_wide",
  "02_C_score_transformations"
)

DIR_TABLES <- file.path(DIR_BASE, "tables")
DIR_PLOTS  <- file.path(DIR_BASE, "plots")

for (d in c(DIR_BASE, DIR_TABLES, DIR_PLOTS)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

if (!file.exists(PATH_OP)) {
  stop(
    "Operationalisierte RDS-Datei nicht gefunden: ", PATH_OP, "\n",
    "Bitte zuerst das zentrale itemweise Operationalisierungsskript ausfuehren."
  )
}

###############################################################################
## 1) DATEN UND MESSMODELLE
###############################################################################

CSES5_op <- readRDS(PATH_OP)

expected_studies <- c("AUT_2017", "DEU_2021", "GRC_2019")

factor_score_names <- c(
  "EXCL_score",
  "POPU_score",
  "PRG_score",
  "Anti_Elitist_score",
  "Minimal_PRG_score"
)

if (file.exists(PATH_FACTOR_OLD)) {
  message("Lese optionale alte Faktorwert-RDS fuer Vergleich: ", PATH_FACTOR_OLD)

  factor_old <- readRDS(PATH_FACTOR_OLD) %>%
    select(
      respondent_id,
      election_study_id,
      any_of(factor_score_names)
    ) %>%
    rename_with(
      ~ paste0(.x, "_factor_old"),
      .cols = any_of(factor_score_names)
    )

  CSES5_op <- CSES5_op %>%
    left_join(
      factor_old,
      by = c("respondent_id", "election_study_id")
    )
} else {
  message(
    "Keine alte Faktorwert-RDS gefunden. ",
    "Die Scorevariante 'EFA-Faktorwert' wird dann ausgelassen."
  )
}

study_labels_de <- c(
  AUT_2017 = "Österreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

all_items_excl <- c(
  "majority_over_minority_rev",
  "minorities_adapt_rev",
  "follow_customs_rev",
  "immig_harm_culture_rev",
  "born_country_rev"
)

all_items_popu <- c(
  "people_make_policy_rev",
  "pol_no_care_rev",
  "pol_for_rich_rev",
  "corruption_widespread_rev",
  "pol_main_problem_rev"
)

all_items_prg <- c(
  "comp_sellout",
  "voting_makes_difference",
  "power_makes_difference",
  "pol_trustworthy_rev"
)

study_models <- list(
  AUT_2017 = list(
    EXCL = list(
      items      = all_items_excl,
      label      = "Exklusionistische Demokratie",
      score_name = "EXCL_score"
    ),
    POPU = list(
      items      = all_items_popu[2:5],
      label      = "Anti-elitistische Demokratie",
      score_name = "Anti_Elitist_score"
    ),
    PRG = list(
      items      = c("voting_makes_difference",
                     "power_makes_difference"),
      label      = "Minimal-pragmatische Demokratie",
      score_name = "Minimal_PRG_score"
    )
  ),
  DEU_2021 = list(
    EXCL = list(
      items      = all_items_excl,
      label      = "Exklusionistische Demokratie",
      score_name = "EXCL_score"
    ),
    POPU = list(
      items      = all_items_popu,
      label      = "Populistische Demokratie",
      score_name = "POPU_score"
    ),
    PRG = list(
      items      = all_items_prg,
      label      = "Pragmatische Demokratie",
      score_name = "PRG_score"
    )
  ),
  GRC_2019 = list(
    EXCL = list(
      items      = all_items_excl,
      label      = "Exklusionistische Demokratie",
      score_name = "EXCL_score"
    ),
    POPU = list(
      items      = all_items_popu,
      label      = "Populistische Demokratie",
      score_name = "POPU_score"
    ),
    PRG = list(
      items      = all_items_prg,
      label      = "Pragmatische Demokratie",
      score_name = "PRG_score"
    )
  )
)

common_perspective_labels <- c(
  EXCL = "Exklusionistische Perspektive",
  POPU = "Populistische Perspektive",
  PRG  = "Pragmatische Perspektive"
)

get_optional_col <- function(dat, var) {
  if (var %in% names(dat)) {
    dat[[var]]
  } else {
    rep(NA_real_, nrow(dat))
  }
}

safe_cor <- function(x, y) {
  ok <- stats::complete.cases(x, y)
  if (sum(ok) < 2L) {
    return(NA_real_)
  }
  suppressWarnings(stats::cor(x[ok], y[ok]))
}

safe_z <- function(x) {
  if (sum(!is.na(x)) < 2L || isTRUE(all.equal(stats::sd(x, na.rm = TRUE), 0))) {
    return(rep(NA_real_, length(x)))
  }
  as.numeric(scale(x))
}

###############################################################################
## 2) SCORE-VARIANTEN BILDEN
###############################################################################

score_long_list <- list()

for (study_id in expected_studies) {
  sm <- study_models[[study_id]]

  dat_study <- CSES5_op %>%
    filter(election_study_id == .env$study_id)

  for (construct_key in c("EXCL", "POPU", "PRG")) {
    cfg <- sm[[construct_key]]

    scaled_var <- paste0(cfg$score_name, "_scaled_midpoint")

    required_vars <- c(cfg$items, scaled_var)

    missing_vars <- setdiff(required_vars, names(dat_study))
    if (length(missing_vars) > 0) {
      stop(
        "Fehlende Variablen fuer ", study_id, " / ", construct_key, ": ",
        paste(missing_vars, collapse = ", ")
      )
    }

    ## Faktorwert aus der alten EFA-basierten Operationalisierung, falls vorhanden.
    ## Nicht verwechseln mit den neuen itemweisen Scores.
    factor_vec <- get_optional_col(
      dat_study,
      paste0(cfg$score_name, "_factor_old")
    )

    score_long_list[[paste(study_id, construct_key, sep = "_")]] <-
      dat_study %>%
      transmute(
        study = study_id,
        study_label = study_labels_de[study_id],
        study_label_marked = if_else(study_id == "AUT_2017",
                                     paste0(study_labels_de[study_id], "*"),
                                     study_labels_de[study_id]),
        respondent_id,
        construct_key = construct_key,
        common_perspective = common_perspective_labels[construct_key],
        construct_label = cfg$label,
        factor_score = factor_vec,
        raw_index = rowMeans(across(all_of(cfg$items)), na.rm = FALSE),
        centered_raw = raw_index - 3,
        scaled_midpoint = .data[[scaled_var]]
      )
  }
}

score_long <- bind_rows(score_long_list) %>%
  group_by(study, construct_key) %>%
  mutate(
    raw_index_z = safe_z(raw_index),
    factor_score_z_for_diagnostics = safe_z(factor_score)
  ) %>%
  ungroup() %>%
  mutate(
    study_label = factor(
      study_label,
      levels = study_labels_de[expected_studies]
    ),
    study_label_marked = factor(
      study_label_marked,
      levels = c("Österreich 2017*",
                 "Deutschland 2021",
                 "Griechenland 2019")
    ),
    common_perspective = factor(
      common_perspective,
      levels = c("Exklusionistische Perspektive",
                 "Populistische Perspektive",
                 "Pragmatische Perspektive")
    )
  )

write_csv(
  score_long,
  file.path(DIR_TABLES, "score_transformations_long.csv")
)

###############################################################################
## 3) DIAGNOSE-TABELLEN
###############################################################################

diagnostics <- score_long %>%
  group_by(study, study_label, construct_key, common_perspective, construct_label) %>%
  summarise(
    n = sum(complete.cases(raw_index, raw_index_z, scaled_midpoint)),
    mean_raw = mean(raw_index, na.rm = TRUE),
    sd_raw = sd(raw_index, na.rm = TRUE),
    median_raw = median(raw_index, na.rm = TRUE),
    mean_scaled_midpoint = mean(scaled_midpoint, na.rm = TRUE),
    sd_scaled_midpoint = sd(scaled_midpoint, na.rm = TRUE),
    median_scaled_midpoint = median(scaled_midpoint, na.rm = TRUE),
    mean_raw_z = mean(raw_index_z, na.rm = TRUE),
    sd_raw_z = sd(raw_index_z, na.rm = TRUE),
    cor_raw_scaled_midpoint = safe_cor(raw_index, scaled_midpoint),
    cor_raw_z_scaled_midpoint = safe_cor(raw_index_z, scaled_midpoint),
    cor_factor_raw = safe_cor(factor_score, raw_index),
    cor_factor_scaled_midpoint = safe_cor(factor_score, scaled_midpoint),
    share_raw_above_midpoint = mean(raw_index > 3, na.rm = TRUE),
    share_scaled_midpoint_above_zero = mean(scaled_midpoint > 0, na.rm = TRUE),
    share_raw_z_below_zero = mean(raw_index_z < 0, na.rm = TRUE),
    share_raw_z_below_zero_but_scaled_above_zero =
      mean(raw_index_z < 0 & scaled_midpoint > 0, na.rm = TRUE),
    share_raw_z_above_zero_but_scaled_below_zero =
      mean(raw_index_z > 0 & scaled_midpoint < 0, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))

write_csv(
  diagnostics,
  file.path(DIR_TABLES, "score_transformation_diagnostics.csv")
)

diagnostics_pretty <- diagnostics %>%
  mutate(
    mean_raw = sprintf("%.2f", mean_raw),
    sd_raw = sprintf("%.2f", sd_raw),
    median_raw = sprintf("%.2f", median_raw),
    mean_scaled_midpoint = sprintf("%.2f", mean_scaled_midpoint),
    sd_scaled_midpoint = sprintf("%.2f", sd_scaled_midpoint),
    cor_raw_z_scaled_midpoint = sprintf("%.2f", cor_raw_z_scaled_midpoint),
    share_raw_above_midpoint = sprintf("%.1f%%", share_raw_above_midpoint * 100),
    share_scaled_midpoint_above_zero = sprintf("%.1f%%", share_scaled_midpoint_above_zero * 100),
    share_raw_z_below_zero_but_scaled_above_zero =
      sprintf("%.1f%%", share_raw_z_below_zero_but_scaled_above_zero * 100)
  ) %>%
  select(
    study_label,
    construct_label,
    n,
    mean_raw,
    sd_raw,
    median_raw,
    mean_scaled_midpoint,
    sd_scaled_midpoint,
    cor_raw_z_scaled_midpoint,
    share_raw_above_midpoint,
    share_scaled_midpoint_above_zero,
    share_raw_z_below_zero_but_scaled_above_zero
  )

tbl_diag <- diagnostics_pretty %>%
  gt(groupname_col = "study_label") %>%
  tab_header(
    title = "Vergleich der Score-Transformationen",
    subtitle = "Rohindex, z-standardisierter Rohindex und skalenmittige Hauptoperationalisierung"
  ) %>%
  cols_label(
    construct_label = "Konstrukt",
    n = "N",
    mean_raw = "M Roh",
    sd_raw = "SD Roh",
    median_raw = "Median Roh",
    mean_scaled_midpoint = "M skalenmittig",
    sd_scaled_midpoint = "SD skalenmittig",
    cor_raw_z_scaled_midpoint = "r(Roh-z, skalenmittig)",
    share_raw_above_midpoint = "Roh > 3",
    share_scaled_midpoint_above_zero = "Skalenmittig > 0",
    share_raw_z_below_zero_but_scaled_above_zero = "Roh-z < 0 & skalenmittig > 0"
  ) %>%
  tab_source_note(
    "Hinweis: Die letzte Spalte zeigt Faelle, die relativ unter dem Landes-/Konstruktmittel liegen, aber inhaltlich oberhalb der theoretischen Skalenmitte bleiben."
  ) %>%
  tab_options(table.width = px(1500))

if (!diss_manuscript_only_mode()) gt::gtsave(
  tbl_diag,
  filename = file.path(DIR_PLOTS, "score_transformation_diagnostics.png"),
  expand = 15,
  vwidth = 1700,
  vheight = 900
)

###############################################################################
## 4) PLOTS: KOMBINIERTE DIAGNOSTIK
###############################################################################

note_austria <- paste(
  "* Österreich: POPU wird als anti-elitistische Dimension,",
  "PRG als minimal-pragmatische Dimension operationalisiert."
)

p_scatter <- score_long %>%
  ggplot(aes(x = scaled_midpoint, y = raw_index_z, color = common_perspective)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey45") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey45") +
  geom_point(alpha = 0.18, size = 0.75, na.rm = TRUE) +
  facet_grid(common_perspective ~ study_label_marked) +
  guides(color = "none") +
  labs(
    title = "Skalenmittige Hauptoperationalisierung vs. z-standardisierter Rohindex",
    subtitle = "x = inhaltliche Lage zur theoretischen Skalenmitte; y = relative Lage zum Landes-/Konstruktmittel",
    caption = note_austria,
    x = "Skalenmittiger Konstruktwert [-1, +1]",
    y = "Rohindex z-standardisiert"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, color = "grey35"),
    plot.caption = element_text(size = 9, color = "grey35", hjust = 0),
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

ggsave(
  filename = file.path(DIR_PLOTS, "scatter_scaled_midpoint_vs_raw_z_common.png"),
  plot = p_scatter,
  width = 13,
  height = 7.5,
  dpi = 320
)

score_variants_long <- score_long %>%
  select(
    study,
    study_label_marked,
    respondent_id,
    construct_key,
    common_perspective,
    construct_label,
    factor_score,
    raw_index,
    raw_index_z,
    scaled_midpoint
  ) %>%
  pivot_longer(
    cols = c(factor_score, raw_index, raw_index_z, scaled_midpoint),
    names_to = "score_type",
    values_to = "value"
  ) %>%
  filter(!(score_type == "factor_score" & is.na(value))) %>%
  mutate(
    score_type = recode(
      score_type,
      factor_score = "EFA-Faktorwert",
      raw_index = "Rohindex",
      raw_index_z = "Rohindex z-standardisiert",
      scaled_midpoint = "Skalenmittige Hauptoperationalisierung [-1, +1]"
    ),
    score_type = factor(
      score_type,
      levels = c("Rohindex",
                 "Rohindex z-standardisiert",
                 "Skalenmittige Hauptoperationalisierung [-1, +1]",
                 "EFA-Faktorwert")
    )
  )

write_csv(
  score_variants_long,
  file.path(DIR_TABLES, "score_transformations_variants_long.csv")
)

p_density_variants <- ggplot(
  score_variants_long,
  aes(x = value, color = score_type, fill = score_type)
) +
  geom_density(alpha = 0.08, linewidth = 0.75, na.rm = TRUE) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey45") +
  facet_grid(common_perspective ~ study_label_marked, scales = "free_x") +
  labs(
    title = "Verteilungen unterschiedlicher Score-Transformationen",
    subtitle = "Vergleich von Rohindex, Rohindex-z, skalenmittiger Hauptoperationalisierung und EFA-Faktorwert",
    caption = note_austria,
    x = "Scorewert",
    y = "Dichte",
    color = NULL,
    fill = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, color = "grey35"),
    plot.caption = element_text(size = 9, color = "grey35", hjust = 0),
    strip.text = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

ggsave(
  filename = file.path(DIR_PLOTS, "density_score_transformations_common.png"),
  plot = p_density_variants,
  width = 14,
  height = 8.2,
  dpi = 320
)

###############################################################################
## 5) PLOTS JE LAND
###############################################################################

for (study_id in expected_studies) {
  study_caption <- if (study_id == "AUT_2017") note_austria else NULL
  study_title <- study_labels_de[study_id]

  dat_country <- score_long %>%
    filter(.data$study == .env$study_id) %>%
    mutate(
      construct_country = factor(
        as.character(construct_label),
        levels = c(study_models[[study_id]]$EXCL$label,
                   study_models[[study_id]]$POPU$label,
                   study_models[[study_id]]$PRG$label)
      )
    )

  p_scatter_country <- ggplot(
    dat_country,
    aes(x = scaled_midpoint, y = raw_index_z, color = construct_country)
  ) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey45") +
    geom_vline(xintercept = 0, linetype = "dashed", color = "grey45") +
    geom_point(alpha = 0.20, size = 0.8, na.rm = TRUE) +
    facet_wrap(~ construct_country, nrow = 1) +
    guides(color = "none") +
    labs(
      title = paste0(
        "Skalenmittige Hauptoperationalisierung vs. z-standardisierter Rohindex - ",
        study_title
      ),
      subtitle = "x = inhaltliche Lage zur theoretischen Skalenmitte; y = relative Lage zum Landes-/Konstruktmittel",
      caption = study_caption,
      x = "Skalenmittiger Konstruktwert [-1, +1]",
      y = "Rohindex z-standardisiert"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(size = 10, color = "grey35"),
      plot.caption = element_text(size = 9, color = "grey35", hjust = 0),
      strip.text = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )

  ggsave(
    filename = file.path(
      DIR_PLOTS,
      paste0("scatter_scaled_midpoint_vs_raw_z_", study_id, ".png")
    ),
    plot = p_scatter_country,
    width = 12,
    height = 4.8,
    dpi = 320
  )

  dat_variants_country <- score_variants_long %>%
    filter(.data$study == .env$study_id) %>%
    left_join(
      dat_country %>%
        distinct(respondent_id, construct_key, construct_country),
      by = c("respondent_id", "construct_key")
    )

  p_density_country <- ggplot(
    dat_variants_country,
    aes(x = value, color = score_type, fill = score_type)
  ) +
    geom_density(alpha = 0.08, linewidth = 0.75, na.rm = TRUE) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "grey45") +
    facet_wrap(~ construct_country, nrow = 1, scales = "free_x") +
    labs(
      title = paste0(
        "Verteilungen unterschiedlicher Score-Transformationen - ",
        study_title
      ),
      subtitle = "Vergleich von Rohindex, Rohindex-z, skalenmittiger Hauptoperationalisierung und EFA-Faktorwert",
      caption = study_caption,
      x = "Scorewert",
      y = "Dichte",
      color = NULL,
      fill = NULL
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(size = 10, color = "grey35"),
      plot.caption = element_text(size = 9, color = "grey35", hjust = 0),
      strip.text = element_text(face = "bold"),
      legend.position = "bottom",
      panel.grid.minor = element_blank()
    )

  ggsave(
    filename = file.path(
      DIR_PLOTS,
      paste0("density_score_transformations_", study_id, ".png")
    ),
    plot = p_density_country,
    width = 12,
    height = 5.4,
    dpi = 320
  )
}

###############################################################################
## 6) HAUPTOPERATIONALISIERUNG: SCALED MIDPOINT
###############################################################################

DIR_MAIN_OPERATIONALISATION <- file.path(DIR_PLOTS, "main_operationalisation_scaled_midpoint")
dir.create(DIR_MAIN_OPERATIONALISATION, recursive = TRUE, showWarnings = FALSE)

p_scaled_density_common <- ggplot(
  score_long,
  aes(x = scaled_midpoint, color = common_perspective, fill = common_perspective)
) +
  geom_density(alpha = 0.18, linewidth = 0.75, na.rm = TRUE) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey45") +
  facet_grid(common_perspective ~ study_label_marked) +
  scale_x_continuous(limits = c(-1, 1), breaks = seq(-1, 1, 0.5)) +
  guides(color = "none", fill = "none") +
  labs(
    title = "Verteilung der Hauptoperationalisierung",
    subtitle = "Itemweise skalenmittige Transformation; gestrichelte Linie = theoretische Skalenmitte",
    caption = note_austria,
    x = "Skalenmittiger Konstruktwert [-1, +1]",
    y = "Dichte"
  ) +
  theme_minimal(base_size = 16) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 14, color = "grey35"),
    plot.caption = element_text(size = 14, color = "grey35", hjust = 0),
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

ggsave(
  filename = file.path(
    DIR_MAIN_OPERATIONALISATION,
    "main_scaled_midpoint_density_common.png"
  ),
  plot = p_scaled_density_common,
  width = 13,
  height = 7.2,
  dpi = 320
)

p_scaled_hist_common <- ggplot(
  score_long,
  aes(x = scaled_midpoint, fill = common_perspective)
) +
  geom_histogram(
    bins = 25,
    color = "white",
    linewidth = 0.25,
    na.rm = TRUE
  ) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey45") +
  facet_grid(common_perspective ~ study_label_marked, scales = "free_y") +
  scale_x_continuous(limits = c(-1, 1), breaks = seq(-1, 1, 0.5)) +
  guides(fill = "none") +
  labs(
    title = "Histogramme der Hauptoperationalisierung",
    subtitle = "Itemweise skalenmittige Transformation; gestrichelte Linie = theoretische Skalenmitte",
    caption = note_austria,
    x = "Skalenmittiger Konstruktwert [-1, +1]",
    y = "Anzahl"
  ) +
  theme_minimal(base_size = 16) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 14, color = "grey35"),
    plot.caption = element_text(size = 14, color = "grey35", hjust = 0),
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

ggsave(
  filename = file.path(
    DIR_MAIN_OPERATIONALISATION,
    "main_scaled_midpoint_histogram_common.png"
  ),
  plot = p_scaled_hist_common,
  width = 13,
  height = 7.2,
  dpi = 320
)

for (study_id in expected_studies) {
  study_caption <- if (study_id == "AUT_2017") note_austria else NULL
  study_title <- study_labels_de[study_id]

  dat_country <- score_long %>%
    filter(.data$study == .env$study_id) %>%
    mutate(
      construct_country = factor(
        as.character(construct_label),
        levels = c(study_models[[study_id]]$EXCL$label,
                   study_models[[study_id]]$POPU$label,
                   study_models[[study_id]]$PRG$label)
      )
    )

  p_scaled_density_country <- ggplot(
    dat_country,
    aes(x = scaled_midpoint, color = construct_country, fill = construct_country)
  ) +
    geom_density(alpha = 0.18, linewidth = 0.75, na.rm = TRUE) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "grey45") +
    facet_wrap(~ construct_country, nrow = 1) +
    scale_x_continuous(limits = c(-1, 1), breaks = seq(-1, 1, 0.5)) +
    guides(color = "none", fill = "none") +
    labs(
      title = paste0(
        "Verteilung der Hauptoperationalisierung - ",
        study_title
      ),
      subtitle = "Itemweise skalenmittige Transformation; gestrichelte Linie = theoretische Skalenmitte",
      caption = study_caption,
      x = "Skalenmittiger Konstruktwert [-1, +1]",
      y = "Dichte"
    ) +
    theme_minimal(base_size = 16) +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      plot.subtitle = element_text(size = 14, color = "grey35"),
      plot.caption = element_text(size = 14, color = "grey35", hjust = 0),
      strip.text = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )

  ggsave(
    filename = file.path(
      DIR_MAIN_OPERATIONALISATION,
      paste0("main_scaled_midpoint_density_", study_id, ".png")
    ),
    plot = p_scaled_density_country,
    width = 12,
    height = 4.8,
    dpi = 320,
    manuscript_only_referenced = FALSE
  )

  p_scaled_hist_country <- ggplot(
    dat_country,
    aes(x = scaled_midpoint, fill = construct_country)
  ) +
    geom_histogram(
      bins = 25,
      color = "white",
      linewidth = 0.25,
      na.rm = TRUE
    ) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "grey45") +
    facet_wrap(~ construct_country, nrow = 1, scales = "free_y") +
    scale_x_continuous(limits = c(-1, 1), breaks = seq(-1, 1, 0.5)) +
    guides(fill = "none") +
    labs(
      title = paste0(
        "Histogramme der Hauptoperationalisierung - ",
        study_title
      ),
      subtitle = "Itemweise skalenmittige Transformation; gestrichelte Linie = theoretische Skalenmitte",
      caption = study_caption,
      x = "Skalenmittiger Konstruktwert [-1, +1]",
      y = "Anzahl"
    ) +
    theme_minimal(base_size = 16) +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      plot.subtitle = element_text(size = 14, color = "grey35"),
      plot.caption = element_text(size = 14, color = "grey35", hjust = 0),
      strip.text = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )

  ggsave(
    filename = file.path(
      DIR_MAIN_OPERATIONALISATION,
      paste0("main_scaled_midpoint_histogram_", study_id, ".png")
    ),
    plot = p_scaled_hist_country,
    width = 12,
    height = 4.8,
    dpi = 320,
    manuscript_only_referenced = FALSE
  )
}

###############################################################################
## 7) ABSCHLUSS
###############################################################################

cat("\n============================================================\n")
cat("02_B/02_C Score-Transformationen abgeschlossen.\n")
cat("Outputs:\n")
cat("  Tabellen:", DIR_TABLES, "\n")
cat("  Plots:   ", DIR_PLOTS, "\n")
cat("============================================================\n")
# @ende

# 01.08  Empirische Bedeutung und Robustheit der Dimensionen ----
# @schritt 01.08
source(if (file.exists("analysis/_activate_manuscript_exports.R")) "analysis/_activate_manuscript_exports.R" else "_activate_manuscript_exports.R")

###############################################################################
## DISS_2026 -- 02_B
## H1.2-Abbildungen und CFA-Robustheit
##
## Zweck:
##   1) Deskriptive Evidenz zu H1.2:
##      Die drei Demokratieperspektiven sollen keine statistischen Randphaenomene
##      sein. Dafuer werden die validierten Itemsets als Rohindizes auf der
##      urspruenglichen Antwortmetrik relativ zur konstruktspezifischen Rohwertmitte sowie als EFA-basierte Faktorwerte dargestellt.
##
##   2) CFA-Robustheit zur Differenzierungsthese:
##      Vergleich des differenzierten Drei-Faktoren-Modells mit einem
##      Zwei-Faktoren-Konkurrenzmodell, in dem EXCL und POPU/Anti-Elitismus
##      auf eine gemeinsame Dimension fallen.
##
## Input:
##   data/processed/cses5/derived/CSES5_20262301_prepared.rds
##   data/processed/cses5/derived/CSES5_20262301_operationalised_scaled_midpoint.rds
##
## Output:
##   outputs/reli_vali_DE_v3_CFA_tables_wide/02_B_robustness_h1/
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(psych)
  library(GPArotation)
  library(lavaan)
  library(gt)
  library(here)
})

###############################################################################
## 0) PFADE UND EINSTELLUNGEN
###############################################################################

PATH_IN <- here(
  "data", "processed", "cses5", "derived",
  "CSES5_20262301_prepared.rds"
)

PATH_IN_OPERATIONALISED <- here(
  "data", "processed", "cses5", "derived",
  "CSES5_20262301_operationalised_scaled_midpoint.rds"
)

DIR_BASE <- here(
  "outputs",
  "reli_vali_DE_v3_CFA_tables_wide",
  "02_B_robustness_h1"
)

DIR_H12        <- file.path(DIR_BASE, "h1_2_empirical_relevance")
DIR_H12_PLOTS  <- file.path(DIR_H12, "plots")
DIR_H12_TABLES <- file.path(DIR_H12, "tables")

DIR_CFA        <- file.path(DIR_BASE, "cfa_3f_vs_2f")
DIR_CFA_PLOTS  <- file.path(DIR_CFA, "plots")
DIR_CFA_TABLES <- file.path(DIR_CFA, "tables")

for (d in c(DIR_BASE,
            DIR_H12, DIR_H12_PLOTS, DIR_H12_TABLES,
            DIR_CFA, DIR_CFA_PLOTS, DIR_CFA_TABLES)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

expected_studies <- c("AUT_2017", "DEU_2021", "GRC_2019")
factor_names     <- c("EXCL", "POPU", "PRG")

study_labels <- c(
  AUT_2017 = "Oesterreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

study_labels_de <- c(
  AUT_2017 = "Österreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

###############################################################################
## 1) DATEN UND ITEMSETS
###############################################################################

if (!file.exists(PATH_IN)) {
  stop("Input RDS nicht gefunden: ", PATH_IN)
}
if (!file.exists(PATH_IN_OPERATIONALISED)) {
  stop("Operationalisierte RDS nicht gefunden: ", PATH_IN_OPERATIONALISED)
}

CSES5 <- readRDS(PATH_IN)
CSES5_op <- readRDS(PATH_IN_OPERATIONALISED)

stopifnot(
  "election_study_id" %in% names(CSES5),
  "respondent_id"     %in% names(CSES5),
  "election_study_id" %in% names(CSES5_op),
  "respondent_id"     %in% names(CSES5_op)
)

missing_studies <- setdiff(
  expected_studies,
  unique(CSES5$election_study_id)
)

if (length(missing_studies) > 0) {
  stop("Fehlende Studien: ", paste(missing_studies, collapse = ", "))
}

CSES5_sub <- CSES5 %>%
  filter(election_study_id %in% expected_studies)

CSES5_op_sub <- CSES5_op %>%
  filter(election_study_id %in% expected_studies)

cat("N je Studie:\n")
print(table(CSES5_sub$election_study_id))

all_items_excl <- c(
  "majority_over_minority_rev",
  "minorities_adapt_rev",
  "follow_customs_rev",
  "immig_harm_culture_rev",
  "born_country_rev"
)

all_items_popu <- c(
  "people_make_policy_rev",
  "pol_no_care_rev",
  "pol_for_rich_rev",
  "corruption_widespread_rev",
  "pol_main_problem_rev"
)

all_items_prg <- c(
  "comp_sellout",
  "voting_makes_difference",
  "power_makes_difference",
  "pol_trustworthy_rev"
)

study_models <- list(
  AUT_2017 = list(
    EXCL = list(
      items      = all_items_excl,
      label      = "Exklusionistische Demokratie",
      score_name = "EXCL_score"
    ),
    POPU = list(
      items      = all_items_popu[2:5],
      label      = "Anti-elitistische Demokratie",
      score_name = "Anti_Elitist_score"
    ),
    PRG = list(
      items      = c("voting_makes_difference",
                     "power_makes_difference"),
      label      = "Minimal-pragmatische Demokratie",
      score_name = "Minimal_PRG_score"
    )
  ),
  DEU_2021 = list(
    EXCL = list(
      items      = all_items_excl,
      label      = "Exklusionistische Demokratie",
      score_name = "EXCL_score"
    ),
    POPU = list(
      items      = all_items_popu,
      label      = "Populistische Demokratie",
      score_name = "POPU_score"
    ),
    PRG = list(
      items      = all_items_prg,
      label      = "Pragmatische Demokratie",
      score_name = "PRG_score"
    )
  ),
  GRC_2019 = list(
    EXCL = list(
      items      = all_items_excl,
      label      = "Exklusionistische Demokratie",
      score_name = "EXCL_score"
    ),
    POPU = list(
      items      = all_items_popu,
      label      = "Populistische Demokratie",
      score_name = "POPU_score"
    ),
    PRG = list(
      items      = all_items_prg,
      label      = "Pragmatische Demokratie",
      score_name = "PRG_score"
    )
  )
)


## Theoretische Skalenmitten der Rohitems.
## Fuenfstufige Items haben die Rohwertmitte 3.0; vierstufige Items die
## Rohwertmitte 2.5. Die Konstruktmitte ergibt sich als Mittelwert der
## Itemmitten des jeweiligen fallbezogenen Itemsets.
four_point_items <- c(
  "follow_customs_rev",
  "born_country_rev",
  "corruption_widespread_rev"
)

item_raw_midpoint <- function(items) {
  ifelse(items %in% four_point_items, 2.5, 3.0)
}

construct_raw_midpoints <- purrr::imap_dfr(
  study_models,
  function(sm, study) {
    purrr::map_dfr(
      factor_names,
      function(construct_key) {
        items <- sm[[construct_key]]$items
        tibble(
          study = study,
          construct_key = construct_key,
          raw_midpoint = mean(item_raw_midpoint(items)),
          n_items = length(items),
          n_items_4pt = sum(items %in% four_point_items),
          n_items_5pt = sum(!(items %in% four_point_items))
        )
      }
    )
  }
)

###############################################################################
## 2) HILFSFUNKTIONEN
###############################################################################

build_target <- function(model) {
  n_excl  <- length(model$EXCL$items)
  n_popu  <- length(model$POPU$items)
  n_prg   <- length(model$PRG$items)
  n_total <- n_excl + n_popu + n_prg

  target <- matrix(0, nrow = n_total, ncol = 3)
  target[seq_len(n_excl), 1] <- 1
  target[(n_excl + 1):(n_excl + n_popu), 2] <- 1
  target[(n_excl + n_popu + 1):n_total, 3] <- 1
  target
}

align_factors <- function(loadings_raw, target_matrix, factor_names) {
  cong <- psych::factor.congruence(loadings_raw, target_matrix)
  order_idx <- apply(abs(cong), 2, which.max)

  if (length(unique(order_idx)) < length(order_idx)) {
    warning("Faktor-Zuordnung nicht eindeutig.")
  }

  loadings_ordered <- loadings_raw[, order_idx, drop = FALSE]
  colnames(loadings_ordered) <- factor_names

  for (j in seq_along(factor_names)) {
    target_items <- which(target_matrix[, j] == 1)
    if (mean(loadings_ordered[target_items, j], na.rm = TRUE) < 0) {
      loadings_ordered[, j] <- loadings_ordered[, j] * -1
    }
  }

  list(loadings = loadings_ordered, order_idx = order_idx)
}

calc_factor_scores <- function(dat_items, target_matrix, factor_names) {
  fa_unrot <- psych::fa(
    dat_items,
    nfactors = length(factor_names),
    rotate   = "none",
    fm       = "minres"
  )

  rotated <- GPArotation::GPFoblq(
    A          = fa_unrot$loadings,
    method     = "targetQ",
    methodArgs = list(Target = target_matrix)
  )

  load_raw <- rotated$loadings
  rownames(load_raw) <- names(dat_items)

  aligned <- align_factors(
    load_raw,
    target_matrix,
    factor_names
  )

  load_aligned <- aligned$loadings

  fs <- psych::factor.scores(
    x      = dat_items,
    f      = load_aligned,
    method = "regression",
    rho    = cor(dat_items, use = "pairwise.complete.obs")
  )

  scores_raw <- as.data.frame(fs$scores)
  colnames(scores_raw) <- factor_names

  scores_z <- as.data.frame(scale(scores_raw))
  colnames(scores_z) <- paste0(factor_names, "_z")

  list(
    scores_raw = scores_raw,
    scores_z   = scores_z,
    loadings   = load_aligned
  )
}

build_cfa_3f <- function(study, add_residuals = TRUE) {
  sm <- study_models[[study]]

  base <- sprintf(
    "EXCL =~ %s\nPOPU =~ %s\nPRG  =~ %s",
    paste(sm$EXCL$items, collapse = " + "),
    paste(sm$POPU$items, collapse = " + "),
    paste(sm$PRG$items,  collapse = " + ")
  )

  if (!add_residuals) return(base)

  paste(
    base,
    build_residual_syntax(sm),
    sep = "\n"
  )
}

build_cfa_2f_excl_popu <- function(study, add_residuals = TRUE) {
  sm <- study_models[[study]]

  excl_popu_items <- c(sm$EXCL$items, sm$POPU$items)

  base <- sprintf(
    "EXCL_POPU =~ %s\nPRG =~ %s",
    paste(excl_popu_items, collapse = " + "),
    paste(sm$PRG$items, collapse = " + ")
  )

  if (!add_residuals) return(base)

  paste(
    base,
    build_residual_syntax(sm),
    sep = "\n"
  )
}

build_residual_syntax <- function(sm) {
  res <- c()

  excl <- sm$EXCL$items
  if (all(c("born_country_rev", "follow_customs_rev") %in% excl)) {
    res <- c(res, "born_country_rev ~~ follow_customs_rev")
  }
  if (all(c("born_country_rev", "minorities_adapt_rev") %in% excl)) {
    res <- c(res, "born_country_rev ~~ minorities_adapt_rev")
  }
  if (all(c("follow_customs_rev", "minorities_adapt_rev") %in% excl)) {
    res <- c(res, "follow_customs_rev ~~ minorities_adapt_rev")
  }

  popu <- sm$POPU$items
  if (all(c("pol_no_care_rev", "pol_for_rich_rev") %in% popu)) {
    res <- c(res, "pol_no_care_rev ~~ pol_for_rich_rev")
  }
  if (all(c("pol_no_care_rev", "pol_main_problem_rev") %in% popu)) {
    res <- c(res, "pol_no_care_rev ~~ pol_main_problem_rev")
  }

  prg <- sm$PRG$items
  if (all(c("voting_makes_difference", "power_makes_difference") %in% prg)) {
    res <- c(res, "voting_makes_difference ~~ power_makes_difference")
  }

  if (length(res) == 0) {
    return("")
  }

  paste(
    "# Theoretisch begruendete residuale Korrelationen",
    paste(res, collapse = "\n"),
    sep = "\n"
  )
}

extract_fit <- function(fit, study, model_label, n_obs) {
  idx_names <- c(
    "chisq", "df", "cfi", "tli",
    "rmsea", "rmsea.ci.lower",
    "rmsea.ci.upper", "srmr", "aic", "bic"
  )

  idx <- lavaan::fitMeasures(fit, idx_names)

  tibble(
    study       = study,
    study_label = study_labels_de[study],
    model       = model_label,
    n           = n_obs,
    chisq       = round(idx["chisq"], 2),
    df          = as.integer(idx["df"]),
    cfi         = round(idx["cfi"], 3),
    tli         = round(idx["tli"], 3),
    rmsea       = round(idx["rmsea"], 3),
    rmsea_lo    = round(idx["rmsea.ci.lower"], 3),
    rmsea_hi    = round(idx["rmsea.ci.upper"], 3),
    srmr        = round(idx["srmr"], 3),
    aic         = round(idx["aic"], 1),
    bic         = round(idx["bic"], 1)
  )
}

save_gt_png <- function(tbl, path, expand = 15) {
  if (diss_manuscript_only_mode()) {
    message("Migrationsmodus, GT-PNG unveraendert: ", path)
    return(invisible(path))
  }
  gt::gtsave(tbl, filename = path, expand = expand)
  cat("Gespeichert:", path, "\n")
}

###############################################################################
## 3) H1.2: ROHINDIZES, ZENTRALE HAUPTOPERATIONALISIERUNG UND FAKTORWERTE
###############################################################################

cat("\n============================================================\n")
cat("H1.2: Rohindizes, zentrale skalenmittige Scores und Faktorwerte\n")
cat("============================================================\n")

raw_index_list <- list()
factor_score_list <- list()
scaled_score_list <- list()

for (study in expected_studies) {
  cat("\n---", study, "---\n")

  sm <- study_models[[study]]

  items_study <- c(
    sm$EXCL$items,
    sm$POPU$items,
    sm$PRG$items
  )

  ## Rohindizes werden weiterhin deskriptiv aus den rekodierten Originalitems
  ## gebildet. Sie dienen der Kontrolle auf der urspruenglichen Antwortmetrik.
  dat_study <- CSES5_sub %>%
    filter(election_study_id == study) %>%
    select(respondent_id, all_of(items_study)) %>%
    drop_na()

  dat_items <- dat_study %>%
    select(all_of(items_study))

  raw_index_list[[study]] <- dat_study %>%
    transmute(
      study       = study,
      study_label = study_labels_de[study],
      respondent_id,
      EXCL = rowMeans(across(all_of(sm$EXCL$items)), na.rm = FALSE),
      POPU = rowMeans(across(all_of(sm$POPU$items)), na.rm = FALSE),
      PRG  = rowMeans(across(all_of(sm$PRG$items)),  na.rm = FALSE)
    ) %>%
    pivot_longer(
      cols      = all_of(factor_names),
      names_to  = "construct_key",
      values_to = "raw_index"
    ) %>%
    mutate(
      construct = recode(
        construct_key,
        EXCL = sm$EXCL$label,
        POPU = sm$POPU$label,
        PRG  = sm$PRG$label
      )
    )

  ## Die Hauptoperationalisierung wird NICHT mehr lokal rekonstruiert.
  ## Stattdessen werden die im zentralen Operationalisierungsskript erzeugten
  ## itemweise skalenmittig transformierten Scores eingelesen.
  score_cols <- c(
    EXCL = paste0(sm$EXCL$score_name, "_scaled_midpoint"),
    POPU = paste0(sm$POPU$score_name, "_scaled_midpoint"),
    PRG  = paste0(sm$PRG$score_name,  "_scaled_midpoint")
  )

  missing_score_cols <- setdiff(unname(score_cols), names(CSES5_op_sub))
  if (length(missing_score_cols) > 0) {
    stop(
      "Folgende zentral operationalisierte Score-Spalten fehlen fuer ", study, ": ",
      paste(missing_score_cols, collapse = ", ")
    )
  }

  scaled_score_list[[study]] <- CSES5_op_sub %>%
    filter(election_study_id == study) %>%
    select(
      respondent_id,
      EXCL = all_of(score_cols[["EXCL"]]),
      POPU = all_of(score_cols[["POPU"]]),
      PRG  = all_of(score_cols[["PRG"]])
    ) %>%
    mutate(
      study       = study,
      study_label = study_labels_de[study]
    ) %>%
    pivot_longer(
      cols      = all_of(factor_names),
      names_to  = "construct_key",
      values_to = "scaled_midpoint"
    ) %>%
    mutate(
      construct = recode(
        construct_key,
        EXCL = sm$EXCL$label,
        POPU = sm$POPU$label,
        PRG  = sm$PRG$label
      )
    )

  if (diss_manuscript_only_mode()) {
    # Für reine Grafikpflege vorhandene Faktorwerte lesen; keine EFA neu schätzen.
    factor_score_list[[study]] <- readr::read_csv(
      file.path(DIR_H12_TABLES, "h1_2_factor_scores_z_long.csv"),
      show_col_types=FALSE
    ) %>% filter(.data$study == .env$study)
  } else {
  target <- build_target(sm)
  fs <- calc_factor_scores(dat_items, target, factor_names)

  factor_score_list[[study]] <- bind_cols(
    dat_study %>% select(respondent_id),
    fs$scores_z
  ) %>%
    mutate(
      study       = study,
      study_label = study_labels_de[study]
    ) %>%
    pivot_longer(
      cols      = ends_with("_z"),
      names_to  = "construct_key",
      values_to = "score_z"
    ) %>%
    mutate(
      construct_key = str_remove(construct_key, "_z$"),
      construct = recode(
        construct_key,
        EXCL = sm$EXCL$label,
        POPU = sm$POPU$label,
        PRG  = sm$PRG$label
      )
    )
  }
}

add_plot_vars <- function(dat) {
  dat %>%
    mutate(
      study_label_marked = if_else(study == "AUT_2017",
                                   paste0(study_label, "*"),
                                   study_label),
      study_label_marked = factor(
        study_label_marked,
        levels = c("Österreich 2017*",
                   "Deutschland 2021",
                   "Griechenland 2019")
      ),
      perspective = recode(
        construct_key,
        EXCL = "Exklusionistische Perspektive",
        POPU = "Populistische Perspektive",
        PRG  = "Pragmatische Perspektive"
      ),
      perspective = factor(
        perspective,
        levels = c("Exklusionistische Perspektive",
                   "Populistische Perspektive",
                   "Pragmatische Perspektive")
      ),
      construct = factor(construct)
    )
}

raw_indices <- bind_rows(raw_index_list) %>%
  add_plot_vars()

scaled_scores <- bind_rows(scaled_score_list) %>%
  add_plot_vars()

factor_scores <- bind_rows(factor_score_list) %>%
  add_plot_vars()

raw_scaled_join <- raw_indices %>%
  select(study, study_label, study_label_marked, respondent_id,
         construct_key, construct, perspective, raw_index) %>%
  left_join(
    scaled_scores %>%
      select(study, respondent_id, construct_key, scaled_midpoint),
    by = c("study", "respondent_id", "construct_key")
  )

h12_summary <- raw_indices %>%
  left_join(
    construct_raw_midpoints,
    by = c("study", "construct_key")
  ) %>%
  group_by(study, study_label, construct_key, construct) %>%
  summarise(
    n                         = sum(!is.na(raw_index)),
    mean_raw                  = mean(raw_index, na.rm = TRUE),
    sd_raw                    = sd(raw_index, na.rm = TRUE),
    median_raw                = median(raw_index, na.rm = TRUE),
    raw_midpoint              = dplyr::first(raw_midpoint),
    n_items                   = dplyr::first(n_items),
    n_items_4pt               = dplyr::first(n_items_4pt),
    n_items_5pt               = dplyr::first(n_items_5pt),
    share_above_midpoint      = mean(raw_index > raw_midpoint, na.rm = TRUE),
    share_at_or_above_midpoint = mean(raw_index >= raw_midpoint, na.rm = TRUE),
    share_below_midpoint      = mean(raw_index < raw_midpoint, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    across(
      c(mean_raw, sd_raw, median_raw, raw_midpoint,
        share_above_midpoint,
        share_at_or_above_midpoint,
        share_below_midpoint),
      ~ round(.x, 3)
    )
  )

h12_scaled_summary <- scaled_scores %>%
  group_by(study, study_label, construct_key, construct) %>%
  summarise(
    n              = sum(!is.na(scaled_midpoint)),
    mean_scaled    = mean(scaled_midpoint, na.rm = TRUE),
    sd_scaled      = sd(scaled_midpoint, na.rm = TRUE),
    median_scaled  = median(scaled_midpoint, na.rm = TRUE),
    q10_scaled     = quantile(scaled_midpoint, 0.10, na.rm = TRUE),
    q25_scaled     = quantile(scaled_midpoint, 0.25, na.rm = TRUE),
    q75_scaled     = quantile(scaled_midpoint, 0.75, na.rm = TRUE),
    q90_scaled     = quantile(scaled_midpoint, 0.90, na.rm = TRUE),
    share_above_0  = mean(scaled_midpoint > 0, na.rm = TRUE),
    share_below_0  = mean(scaled_midpoint < 0, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    across(
      c(mean_scaled, sd_scaled, median_scaled,
        q10_scaled, q25_scaled, q75_scaled, q90_scaled,
        share_above_0, share_below_0),
      ~ round(.x, 3)
    )
  )

write_csv(
  h12_summary,
  file.path(DIR_H12_TABLES, "h1_2_raw_index_summary.csv")
)

write_csv(
  h12_scaled_summary,
  file.path(DIR_H12_TABLES, "h1_2_scaled_midpoint_summary.csv")
)

write_csv(
  raw_indices,
  file.path(DIR_H12_TABLES, "h1_2_raw_indices_long.csv")
)

write_csv(
  scaled_scores,
  file.path(DIR_H12_TABLES, "h1_2_scaled_midpoint_scores_long.csv")
)

write_csv(
  raw_scaled_join,
  file.path(DIR_H12_TABLES, "h1_2_raw_and_scaled_midpoint_long.csv")
)

write_csv(
  factor_scores,
  file.path(DIR_H12_TABLES, "h1_2_factor_scores_z_long.csv")
)

###############################################################################
## 3a) H1.2 PLOTS
###############################################################################

note_austria <- paste(
  "* Österreich: POPU wird als anti-elitistische Dimension,",
  "PRG als minimal-pragmatische Dimension operationalisiert."
)

make_interval_data <- function(dat, value_var) {
  dat %>%
    group_by(study, study_label, study_label_marked,
             construct_key, construct, perspective) %>%
    summarise(
      n      = sum(!is.na({{ value_var }})),
      mean   = mean({{ value_var }}, na.rm = TRUE),
      median = median({{ value_var }}, na.rm = TRUE),
      q10    = quantile({{ value_var }}, 0.10, na.rm = TRUE),
      q25    = quantile({{ value_var }}, 0.25, na.rm = TRUE),
      q75    = quantile({{ value_var }}, 0.75, na.rm = TRUE),
      q90    = quantile({{ value_var }}, 0.90, na.rm = TRUE),
      .groups = "drop"
    )
}

raw_intervals <- make_interval_data(raw_indices, raw_index)
scaled_intervals <- make_interval_data(scaled_scores, scaled_midpoint)

## Alternative Beschriftungslogik fuer den Hauptplot:
## Die oesterreichische Abweichung wird nicht mehr als Fussnote gefuehrt,
## sondern direkt in den Facettenlabels und mit Sternchen an den betroffenen
## Verteilungslinien markiert.
perspective_inline_levels <- c(
  "Exklusionistische Perspektive",
  "Populistische Perspektive\nanti-elitäre Perspektive*",
  "Pragmatische Perspektive\nminimal-pragmatische Perspektive*"
)

add_inline_austria_labels <- function(dat) {
  dat %>%
    mutate(
      study_label_plain = factor(
        study_label,
        levels = c("Österreich 2017",
                   "Deutschland 2021",
                   "Griechenland 2019")
      ),
      perspective_inline = case_when(
        construct_key == "POPU" ~ "Populistische Perspektive\nanti-elitäre Perspektive*",
        construct_key == "PRG"  ~ "Pragmatische Perspektive\nminimal-pragmatische Perspektive*",
        TRUE ~ "Exklusionistische Perspektive"
      ),
      perspective_inline = factor(
        perspective_inline,
        levels = perspective_inline_levels
      )
    )
}

scaled_intervals_inline <- scaled_intervals %>%
  add_inline_austria_labels()

scaled_star_inline <- scaled_intervals_inline %>%
  filter(study == "AUT_2017", construct_key %in% c("POPU", "PRG")) %>%
  mutate(
    star_y = pmax(q10, -0.98),
    star_label = "*"
  )

p_raw_density <- ggplot(
  raw_indices,
  aes(x = raw_index, fill = perspective, color = perspective)
) +
  geom_density(alpha = 0.20, linewidth = 0.7, na.rm = TRUE) +
  geom_vline(xintercept = 3, linetype = "dashed", color = "grey45") +
  facet_grid(perspective ~ study_label_marked) +
  scale_x_continuous(limits = c(1, 5), breaks = 1:5) +
  guides(fill = "none", color = "none") +
  labs(
    title = "Empirische Verteilung der validierten Demokratieperspektiven",
    subtitle = "Dichtekurven der Rohindizes auf der ursprünglichen Antwortskala; gestrichelte Linie = Skalenmitte",
    caption = note_austria,
    x = "Rohindex (1-5)",
    y = "Dichte"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, color = "grey35"),
    plot.caption = element_text(size = 9, color = "grey35", hjust = 0),
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

ggsave(
  filename = file.path(DIR_H12_PLOTS, "h1_2_raw_index_distributions_common_facets.png"),
  plot     = p_raw_density,
  width    = 13,
  height   = 7.2,
  dpi      = 320
)

p_raw_interval <- ggplot(
  raw_intervals,
  aes(x = study_label_marked, color = perspective)
) +
  geom_hline(yintercept = 3, linetype = "dashed", color = "grey45") +
  geom_linerange(aes(ymin = q10, ymax = q90), linewidth = 0.8, alpha = 0.55) +
  geom_linerange(aes(ymin = q25, ymax = q75), linewidth = 2.0, alpha = 0.90) +
  geom_point(aes(y = mean), color = "grey10", size = 2.8) +
  geom_point(aes(y = median), shape = 95, color = "grey10", size = 8) +
  facet_wrap(~ perspective, nrow = 1) +
  scale_y_continuous(limits = c(1, 5), breaks = 1:5) +
  guides(color = "none") +
  labs(
    title = "Verteilungsbreite der validierten Demokratieperspektiven",
    subtitle = "Punkt = Mittelwert; Querstrich = Median; dicke Linie = Interquartilsabstand; dünne Linie = 10.–90. Perzentil",
    caption = note_austria,
    x = NULL,
    y = "Rohindex (1-5)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, color = "grey35"),
    plot.caption = element_text(size = 9, color = "grey35", hjust = 0),
    axis.text.x = element_text(angle = 0, hjust = 0.5),
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )

ggsave(
  filename = file.path(DIR_H12_PLOTS, "h1_2_raw_index_intervalplot.png"),
  plot     = p_raw_interval,
  width    = 13,
  height   = 5.8,
  dpi      = 320
)
## Rueckwaertskompatibler Dateiname fuer bestehende Quarto-Referenzen.
ggsave(
  filename = file.path(DIR_H12_PLOTS, "h1_2_raw_index_dotplot.png"),
  plot     = p_raw_interval,
  width    = 13,
  height   = 5.8,
  dpi      = 320
)

p_scaled_density <- ggplot(
  scaled_scores,
  aes(x = scaled_midpoint, fill = perspective, color = perspective)
) +
  geom_density(alpha = 0.20, linewidth = 0.7, na.rm = TRUE) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey45") +
  facet_grid(perspective ~ study_label_marked) +
  scale_x_continuous(limits = c(-1, 1), breaks = seq(-1, 1, 0.5)) +
  guides(fill = "none", color = "none") +
  labs(
    title = "Verteilung der Hauptoperationalisierung",
    subtitle = "Zentrale itemweise skalenmittige Scores; 0 = theoretische Skalenmitte",
    caption = note_austria,
    x = "Konstruktreichweite [-1, +1]",
    y = "Dichte"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, color = "grey35"),
    plot.caption = element_text(size = 9, color = "grey35", hjust = 0),
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

ggsave(
  filename = file.path(DIR_H12_PLOTS, "h1_2_scaled_midpoint_distributions_common_facets.png"),
  plot     = p_scaled_density,
  width    = 13,
  height   = 7.2,
  dpi      = 320
)

p_scaled_interval <- ggplot(
  scaled_intervals,
  aes(x = study_label_marked, color = perspective)
) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey45") +
  geom_linerange(aes(ymin = q10, ymax = q90), linewidth = 0.8, alpha = 0.55) +
  geom_linerange(aes(ymin = q25, ymax = q75), linewidth = 2.0, alpha = 0.90) +
  geom_point(aes(y = mean), color = "grey10", size = 2.8) +
  geom_point(aes(y = median), shape = 95, color = "grey10", size = 8) +
  facet_wrap(~ perspective, nrow = 1) +
  scale_y_continuous(limits = c(-1, 1), breaks = seq(-1, 1, 0.5)) +
  guides(color = "none") +
  labs(
    title = "Verteilungsbreite der Hauptoperationalisierung",
    subtitle = "Punkt = Mittelwert; Querstrich = Median; dicke Linie = Interquartilsabstand; dünne Linie = 10.–90. Perzentil",
    caption = note_austria,
    x = NULL,
    y = "Konstruktreichweite [-1, +1]"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, color = "grey35"),
    plot.caption = element_text(size = 9, color = "grey35", hjust = 0),
    axis.text.x = element_text(angle = 0, hjust = 0.5),
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )

ggsave(
  filename = file.path(DIR_H12_PLOTS, "h1_2_scaled_midpoint_intervalplot.png"),
  plot     = p_scaled_interval,
  width    = 13,
  height   = 5.8,
  dpi      = 320
)
## Rueckwaertskompatibler Dateiname fuer bestehende Quarto-Referenzen.
ggsave(
  filename = file.path(DIR_H12_PLOTS, "h1_2_scaled_midpoint_dotplot.png"),
  plot     = p_scaled_interval,
  width    = 13,
  height   = 5.8,
  dpi      = 320
)

## Zusatzplot: gleiche Information, aber mit direkter Beschriftung der
## oesterreichischen Sonderoperationalisierung in den Facettenlabels.
p_scaled_interval_inline <- ggplot(
  scaled_intervals_inline,
  aes(x = study_label_plain, color = perspective_inline)
) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey45") +
  geom_linerange(aes(ymin = q10, ymax = q90), linewidth = 0.8, alpha = 0.55) +
  geom_linerange(aes(ymin = q25, ymax = q75), linewidth = 2.0, alpha = 0.90) +
  geom_point(aes(y = mean), color = "grey10", size = 2.8) +
  geom_point(aes(y = median), shape = 95, color = "grey10", size = 8) +
  geom_text(
    data = scaled_star_inline,
    aes(x = study_label_plain, y = star_y, label = star_label),
    inherit.aes = FALSE,
    nudge_x = 0.16,
    vjust = 0.5,
    size = 5,
    fontface = "bold",
    color = "grey10"
  ) +
  facet_wrap(~ perspective_inline, nrow = 1) +
  scale_x_discrete(
    labels = function(x) sub(" ([0-9]{4})$", "\n\\1", x)
  ) +
  scale_y_continuous(limits = c(-1, 1), breaks = seq(-1, 1, 0.5)) +
  guides(color = "none") +
  labs(
    title = "Verteilungsbreite der Hauptoperationalisierung",
    subtitle = "Punkt = Mittelwert; Querstrich = Median; dicke Linie = Interquartilsabstand; dünne Linie = 10.–90. Perzentil",
    x = NULL,
    y = "Konstruktreichweite [-1, +1]"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, color = "grey35"),
    axis.text.x = element_text(angle = 0, hjust = 0.5),
    strip.text = element_text(face = "bold", lineheight = 0.95),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )

ggsave(
  filename = file.path(
    DIR_H12_PLOTS,
    "h1_2_scaled_midpoint_intervalplot_inline_austria_labels.png"
  ),
  plot     = p_scaled_interval_inline,
  width    = 13,
  height   = 5.8,
  dpi      = 320
)

p_raw_scaled_relation <- ggplot(
  raw_scaled_join,
  aes(x = raw_index, y = scaled_midpoint, color = perspective)
) +
  geom_point(alpha = 0.18, size = 0.75, na.rm = TRUE) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey45") +
  geom_vline(xintercept = 3, linetype = "dashed", color = "grey45") +
  facet_grid(perspective ~ study_label_marked) +
  scale_x_continuous(limits = c(1, 5), breaks = 1:5) +
  scale_y_continuous(limits = c(-1, 1), breaks = seq(-1, 1, 0.5)) +
  guides(color = "none") +
  labs(
    title = "Rohindex und Hauptoperationalisierung im Verhältnis",
    subtitle = "Die Hauptoperationalisierung stammt aus der zentralen itemweisen skalenmittigen Transformation",
    caption = note_austria,
    x = "Rohindex (1-5)",
    y = "Konstruktreichweite [-1, +1]"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, color = "grey35"),
    plot.caption = element_text(size = 9, color = "grey35", hjust = 0),
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

ggsave(
  filename = file.path(DIR_H12_PLOTS, "h1_2_raw_index_vs_scaled_midpoint_common_facets.png"),
  plot     = p_raw_scaled_relation,
  width    = 13,
  height   = 7.2,
  dpi      = 320
)

for (study_id in expected_studies) {

  study_caption <- if (study_id == "AUT_2017") note_austria else NULL
  study_title   <- study_labels_de[study_id]

  construct_levels_country <- c(
    study_models[[study_id]]$EXCL$label,
    study_models[[study_id]]$POPU$label,
    study_models[[study_id]]$PRG$label
  )

  raw_country <- raw_indices %>%
    filter(.data$study == .env$study_id) %>%
    mutate(
      construct_country = factor(as.character(construct),
                                 levels = construct_levels_country)
    )

  scaled_country <- scaled_scores %>%
    filter(.data$study == .env$study_id) %>%
    mutate(
      construct_country = factor(as.character(construct),
                                 levels = construct_levels_country)
    )

  raw_scaled_country <- raw_scaled_join %>%
    filter(.data$study == .env$study_id) %>%
    mutate(
      construct_country = factor(as.character(construct),
                                 levels = construct_levels_country)
    )

  raw_intervals_country <- raw_intervals %>%
    filter(.data$study == .env$study_id) %>%
    mutate(
      construct_country = factor(as.character(construct),
                                 levels = construct_levels_country)
    )

  scaled_intervals_country <- scaled_intervals %>%
    filter(.data$study == .env$study_id) %>%
    mutate(
      construct_country = factor(as.character(construct),
                                 levels = construct_levels_country)
    )

  p_raw_density_country <- ggplot(
    raw_country,
    aes(x = raw_index, fill = construct_country, color = construct_country)
  ) +
    geom_density(alpha = 0.20, linewidth = 0.7, na.rm = TRUE) +
    geom_vline(xintercept = 3, linetype = "dashed", color = "grey45") +
    facet_wrap(~ construct_country, nrow = 1) +
    scale_x_continuous(limits = c(1, 5), breaks = 1:5) +
    guides(fill = "none", color = "none") +
    labs(
      title = paste0(
        "Empirische Verteilung der validierten Demokratieperspektiven - ",
        study_title
      ),
      subtitle = "Dichtekurven der Rohindizes auf der ursprünglichen Antwortskala; gestrichelte Linie = Skalenmitte",
      caption = study_caption,
      x = "Rohindex (1-5)",
      y = "Dichte"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(size = 10, color = "grey35"),
      plot.caption = element_text(size = 9, color = "grey35", hjust = 0),
      strip.text = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )

  ggsave(
    filename = file.path(
      DIR_H12_PLOTS,
      paste0("h1_2_raw_index_distributions_", study_id, ".png")
    ),
    plot   = p_raw_density_country,
    width  = 12,
    height = 4.8,
    dpi    = 320
  )

  p_raw_interval_country <- ggplot(
    raw_intervals_country,
    aes(x = construct_country, color = construct_country)
  ) +
    geom_hline(yintercept = 3, linetype = "dashed", color = "grey45") +
    geom_linerange(aes(ymin = q10, ymax = q90), linewidth = 0.8, alpha = 0.55) +
    geom_linerange(aes(ymin = q25, ymax = q75), linewidth = 2.0, alpha = 0.90) +
    geom_point(aes(y = mean), color = "grey10", size = 2.8) +
    geom_point(aes(y = median), shape = 95, color = "grey10", size = 8) +
    scale_y_continuous(limits = c(1, 5), breaks = 1:5) +
    guides(color = "none") +
    labs(
      title = paste0(
        "Verteilungsbreite der validierten Demokratieperspektiven - ",
        study_title
      ),
      subtitle = "Punkt = Mittelwert; Querstrich = Median; dicke Linie = Interquartilsabstand; dünne Linie = 10.–90. Perzentil",
      caption = study_caption,
      x = NULL,
      y = "Rohindex (1-5)"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(size = 10, color = "grey35"),
      plot.caption = element_text(size = 9, color = "grey35", hjust = 0),
      axis.text.x = element_text(angle = 0, hjust = 0.5),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank()
    )

  ggsave(
    filename = file.path(
      DIR_H12_PLOTS,
      paste0("h1_2_raw_index_intervalplot_", study_id, ".png")
    ),
    plot   = p_raw_interval_country,
    width  = 9,
    height = 5,
    dpi    = 320
  )
  ggsave(
    filename = file.path(
      DIR_H12_PLOTS,
      paste0("h1_2_raw_index_dotplot_", study_id, ".png")
    ),
    plot   = p_raw_interval_country,
    width  = 9,
    height = 5,
    dpi    = 320
  )

  p_scaled_density_country <- ggplot(
    scaled_country,
    aes(x = scaled_midpoint, fill = construct_country, color = construct_country)
  ) +
    geom_density(alpha = 0.20, linewidth = 0.7, na.rm = TRUE) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "grey45") +
    facet_wrap(~ construct_country, nrow = 1) +
    scale_x_continuous(limits = c(-1, 1), breaks = seq(-1, 1, 0.5)) +
    guides(fill = "none", color = "none") +
    labs(
      title = paste0(
        "Verteilung der Hauptoperationalisierung - ",
        study_title
      ),
      subtitle = "Zentrale itemweise skalenmittige Scores; 0 = theoretische Skalenmitte",
      caption = study_caption,
      x = "Konstruktreichweite [-1, +1]",
      y = "Dichte"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(size = 10, color = "grey35"),
      plot.caption = element_text(size = 9, color = "grey35", hjust = 0),
      strip.text = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )

  ggsave(
    filename = file.path(
      DIR_H12_PLOTS,
      paste0("h1_2_scaled_midpoint_distributions_", study_id, ".png")
    ),
    plot   = p_scaled_density_country,
    width  = 12,
    height = 4.8,
    dpi    = 320
  )

  p_scaled_interval_country <- ggplot(
    scaled_intervals_country,
    aes(x = construct_country, color = construct_country)
  ) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey45") +
    geom_linerange(aes(ymin = q10, ymax = q90), linewidth = 0.8, alpha = 0.55) +
    geom_linerange(aes(ymin = q25, ymax = q75), linewidth = 2.0, alpha = 0.90) +
    geom_point(aes(y = mean), color = "grey10", size = 2.8) +
    geom_point(aes(y = median), shape = 95, color = "grey10", size = 8) +
    scale_y_continuous(limits = c(-1, 1), breaks = seq(-1, 1, 0.5)) +
    guides(color = "none") +
    labs(
      title = paste0(
        "Verteilungsbreite der Hauptoperationalisierung - ",
        study_title
      ),
      subtitle = "Punkt = Mittelwert; Querstrich = Median; dicke Linie = Interquartilsabstand; dünne Linie = 10.–90. Perzentil",
      caption = study_caption,
      x = NULL,
      y = "Konstruktreichweite [-1, +1]"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(size = 10, color = "grey35"),
      plot.caption = element_text(size = 9, color = "grey35", hjust = 0),
      axis.text.x = element_text(angle = 0, hjust = 0.5),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank()
    )

  ggsave(
    filename = file.path(
      DIR_H12_PLOTS,
      paste0("h1_2_scaled_midpoint_intervalplot_", study_id, ".png")
    ),
    plot   = p_scaled_interval_country,
    width  = 9,
    height = 5,
    dpi    = 320
  )
  ggsave(
    filename = file.path(
      DIR_H12_PLOTS,
      paste0("h1_2_scaled_midpoint_dotplot_", study_id, ".png")
    ),
    plot   = p_scaled_interval_country,
    width  = 9,
    height = 5,
    dpi    = 320
  )

  p_raw_scaled_relation_country <- ggplot(
    raw_scaled_country,
    aes(x = raw_index, y = scaled_midpoint, color = construct_country)
  ) +
    geom_point(alpha = 0.20, size = 0.8, na.rm = TRUE) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey45") +
    geom_vline(xintercept = 3, linetype = "dashed", color = "grey45") +
    facet_wrap(~ construct_country, nrow = 1) +
    scale_x_continuous(limits = c(1, 5), breaks = 1:5) +
    scale_y_continuous(limits = c(-1, 1), breaks = seq(-1, 1, 0.5)) +
    guides(color = "none") +
    labs(
      title = paste0(
        "Rohindex und Hauptoperationalisierung im Verhältnis - ",
        study_title
      ),
      subtitle = "Die Hauptoperationalisierung stammt aus der zentralen itemweisen skalenmittigen Transformation",
      caption = study_caption,
      x = "Rohindex (1-5)",
      y = "Konstruktreichweite [-1, +1]"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(size = 10, color = "grey35"),
      plot.caption = element_text(size = 10, color = "grey35", hjust = 0),
      strip.text = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )

  ggsave(
    filename = file.path(
      DIR_H12_PLOTS,
      paste0("h1_2_raw_index_vs_scaled_midpoint_", study_id, ".png")
    ),
    plot   = p_raw_scaled_relation_country,
    width  = 12,
    height = 4.8,
    dpi    = 320
  )
}

tbl_h12 <- h12_summary %>%
  mutate(
    mean_raw = sprintf("%.2f", mean_raw),
    sd_raw = sprintf("%.2f", sd_raw),
    median_raw = sprintf("%.2f", median_raw),
    raw_midpoint = sprintf("%.2f", raw_midpoint),
    share_above_midpoint = sprintf("%.1f%%", share_above_midpoint * 100),
    share_at_or_above_midpoint = sprintf("%.1f%%", share_at_or_above_midpoint * 100)
  ) %>%
  select(
    study_label, construct, n,
    mean_raw, sd_raw, median_raw, raw_midpoint,
    share_above_midpoint, share_at_or_above_midpoint
  ) %>%
  gt(groupname_col = "study_label") %>%
  tab_header(
    title = "Überblick der Rohindizes relativ zur Konstruktmitte",
    subtitle = "Rohindizes auf der ursprünglichen Antwortskala; Mitte konstrukt- und fallbezogen berechnet"
  ) %>%
  cols_label(
    construct = "Konstrukt",
    n = "N",
    mean_raw = "M",
    sd_raw = "SD",
    median_raw = "Median",
    raw_midpoint = "Mitte",
    share_above_midpoint = "Anteil > Mitte",
    share_at_or_above_midpoint = "Anteil >= Mitte"
  ) %>%
  tab_source_note(
    "Hinweis: Fünfstufige Items gehen mit einer Itemmitte von 3.0 ein, vierstufige Items mit einer Itemmitte von 2.5. Die Konstruktmitte ist der Mittelwert der enthaltenen Itemmitten."
  ) %>%
  tab_options(table.width = px(920))

save_gt_png(
  tbl_h12,
  file.path(DIR_H12_PLOTS, "h1_2_raw_index_summary.png"),
  expand = 15
)

tbl_h12_scaled <- h12_scaled_summary %>%
  mutate(
    mean_scaled = sprintf("%.2f", mean_scaled),
    sd_scaled = sprintf("%.2f", sd_scaled),
    median_scaled = sprintf("%.2f", median_scaled),
    share_above_0 = sprintf("%.1f%%", share_above_0 * 100),
    share_below_0 = sprintf("%.1f%%", share_below_0 * 100)
  ) %>%
  select(
    study_label, construct, n,
    mean_scaled, sd_scaled, median_scaled,
    share_above_0, share_below_0
  ) %>%
  gt(groupname_col = "study_label") %>%
  tab_header(
    title = "Überblick der Hauptoperationalisierung",
    subtitle = "Itemweise skalenmittig transformierte Konstruktwerte"
  ) %>%
  cols_label(
    construct = "Konstrukt",
    n = "N",
    mean_scaled = "M",
    sd_scaled = "SD",
    median_scaled = "Median",
    share_above_0 = "Anteil > 0",
    share_below_0 = "Anteil < 0"
  ) %>%
  tab_source_note(
    ""
  ) %>%
  tab_options(table.width = px(860))

save_gt_png(
  tbl_h12_scaled,
  file.path(DIR_H12_PLOTS, "h1_2_scaled_midpoint_summary.png"),
  expand = 15
)

for (study_id in expected_studies) {
  tbl_h12_country <- h12_summary %>%
    filter(.data$study == .env$study_id) %>%
    mutate(
      mean_raw = sprintf("%.2f", mean_raw),
      sd_raw = sprintf("%.2f", sd_raw),
      median_raw = sprintf("%.2f", median_raw),
      raw_midpoint = sprintf("%.2f", raw_midpoint),
      share_above_midpoint = sprintf("%.1f%%", share_above_midpoint * 100),
      share_at_or_above_midpoint = sprintf("%.1f%%", share_at_or_above_midpoint * 100)
    ) %>%
    select(
      construct, n,
      mean_raw, sd_raw, median_raw, raw_midpoint,
      share_above_midpoint, share_at_or_above_midpoint
    ) %>%
    gt() %>%
    tab_header(
      title = "Überblick der Rohindizes relativ zur Konstruktmitte",
      subtitle = study_labels_de[study_id]
    ) %>%
    cols_label(
      construct = "Konstrukt",
      n = "N",
      mean_raw = "M",
      sd_raw = "SD",
      median_raw = "Median",
      raw_midpoint = "Mitte",
      share_above_midpoint = "Anteil > Mitte",
      share_at_or_above_midpoint = "Anteil >= Mitte"
    ) %>%
    tab_source_note(
      "Hinweis: Fünfstufige Items gehen mit einer Itemmitte von 3.0 ein, vierstufige Items mit einer Itemmitte von 2.5. Die Konstruktmitte ist der Mittelwert der enthaltenen Itemmitten."
    ) %>%
    tab_options(table.width = px(920))

  save_gt_png(
    tbl_h12_country,
    file.path(
      DIR_H12_PLOTS,
      paste0("h1_2_raw_index_summary_", study_id, ".png")
    ),
    expand = 15
  )

  tbl_h12_scaled_country <- h12_scaled_summary %>%
    filter(.data$study == .env$study_id) %>%
    mutate(
      mean_scaled = sprintf("%.2f", mean_scaled),
      sd_scaled = sprintf("%.2f", sd_scaled),
      median_scaled = sprintf("%.2f", median_scaled),
      share_above_0 = sprintf("%.1f%%", share_above_0 * 100),
      share_below_0 = sprintf("%.1f%%", share_below_0 * 100)
    ) %>%
    select(
      construct, n,
      mean_scaled, sd_scaled, median_scaled,
      share_above_0, share_below_0
    ) %>%
    gt() %>%
    tab_header(
      title = "Überblick der Hauptoperationalisierung",
      subtitle = study_labels_de[study_id]
    ) %>%
    cols_label(
      construct = "Konstrukt",
      n = "N",
      mean_scaled = "M",
      sd_scaled = "SD",
      median_scaled = "Median",
      share_above_0 = "Anteil > 0",
      share_below_0 = "Anteil < 0"
    ) %>%
    tab_source_note(
      ""
    ) %>%
    tab_options(table.width = px(840))

  save_gt_png(
    tbl_h12_scaled_country,
    file.path(
      DIR_H12_PLOTS,
      paste0("h1_2_scaled_midpoint_summary_", study_id, ".png")
    ),
    expand = 15
  )
}

###############################################################################
## 4) CFA-ROBUSTHEIT: 3 FAKTOREN VS. 2 FAKTOREN
###############################################################################

cat("\n============================================================\n")
cat("CFA-Robustheit: 3 Faktoren vs. 2 Faktoren\n")
cat("============================================================\n")

cfa_results <- list()
model_syntax <- list()

for (study in expected_studies) {
  cat("\n---", study, "---\n")

  sm <- study_models[[study]]
  items_study <- unique(c(
    sm$EXCL$items,
    sm$POPU$items,
    sm$PRG$items
  ))

  dat_cfa <- CSES5_sub %>%
    filter(election_study_id == study) %>%
    select(all_of(items_study)) %>%
    drop_na()

  model_3f <- build_cfa_3f(study, add_residuals = TRUE)
  model_2f <- build_cfa_2f_excl_popu(study, add_residuals = TRUE)
  model_2f_label <- if (study == "AUT_2017") {
    "Zwei-Faktoren-Modell: EXCL + AE"
  } else {
    "Zwei-Faktoren-Modell: EXCL + POPU"
  }

  model_syntax[[paste0(study, "_3f")]] <- model_3f
  model_syntax[[paste0(study, "_2f")]] <- model_2f

  cat("3-Faktoren-Modell:\n")
  cat(model_3f, "\n\n")
  cat("2-Faktoren-Modell:\n")
  cat(model_2f, "\n\n")

  fit_3f <- lavaan::cfa(
    model_3f,
    data      = dat_cfa,
    estimator = "MLR",
    std.lv    = TRUE
  )

  fit_2f <- lavaan::cfa(
    model_2f,
    data      = dat_cfa,
    estimator = "MLR",
    std.lv    = TRUE
  )

  cfa_results[[study]] <- bind_rows(
    extract_fit(
      fit_3f,
      study,
      "Drei-Faktoren-Modell",
      nrow(dat_cfa)
    ),
    extract_fit(
      fit_2f,
      study,
      model_2f_label,
      nrow(dat_cfa)
    )
  )
}

cfa_fit <- bind_rows(cfa_results) %>%
  group_by(study) %>%
  mutate(
    delta_cfi_vs_3f = cfi - cfi[model == "Drei-Faktoren-Modell"],
    delta_tli_vs_3f = tli - tli[model == "Drei-Faktoren-Modell"],
    delta_rmsea_vs_3f = rmsea - rmsea[model == "Drei-Faktoren-Modell"],
    delta_srmr_vs_3f = srmr - srmr[model == "Drei-Faktoren-Modell"]
  ) %>%
  ungroup() %>%
  mutate(
    across(
      starts_with("delta_"),
      ~ round(.x, 3)
    )
  )

write_csv(
  cfa_fit,
  file.path(DIR_CFA_TABLES, "cfa_3f_vs_2f_fit_indices.csv")
)

syntax_path <- file.path(DIR_CFA_TABLES, "cfa_3f_vs_2f_model_syntax.txt")
writeLines(
  unlist(
    imap(model_syntax, ~ c(
      paste0("### ", .y),
      .x,
      ""
    ))
  ),
  con = syntax_path
)

cat("Modellsyntax gespeichert:", syntax_path, "\n")

tbl_cfa <- cfa_fit %>%
  mutate(
    chisq = sprintf("%.2f", chisq),
    rmsea_str = sprintf("%.3f [%.3f, %.3f]", rmsea, rmsea_lo, rmsea_hi),
    delta_cfi_vs_3f = ifelse(
      model == "Drei-Faktoren-Modell",
      "",
      sprintf("%.3f", delta_cfi_vs_3f)
    ),
    delta_rmsea_vs_3f = ifelse(
      model == "Drei-Faktoren-Modell",
      "",
      sprintf("%.3f", delta_rmsea_vs_3f)
    )
  ) %>%
  select(
    study_label, model, n,
    chisq, df, cfi, tli, rmsea_str, srmr,
    delta_cfi_vs_3f, delta_rmsea_vs_3f
  ) %>%
  gt(groupname_col = "study_label") %>%
  tab_header(
    title = "CFA-Robustheit: Drei-Faktoren-Modell vs. Zwei-Faktoren-Modell",
    subtitle = "Konkurrenzmodell mit gemeinsamer EXCL- und POPU- beziehungsweise AE-Dimension"
  ) %>%
  cols_label(
    model = "Modell",
    n = "N",
    chisq = "χ²",
    df = "df",
    cfi = "CFI",
    tli = "TLI",
    rmsea_str = "RMSEA [90%-KI]",
    srmr = "SRMR",
    delta_cfi_vs_3f = "ΔCFI",
    delta_rmsea_vs_3f = "ΔRMSEA"
  ) %>%
  tab_source_note(
    "Hinweis: EXCL = Exklusionistische Demokratie; POPU = Populistische Demokratie; AE = Anti-elitistische Demokratie. In Österreich bezeichnet das Zwei-Faktoren-Modell EXCL + AE. Beide Modelle enthalten dieselben theoretisch begruendeten residualen Korrelationen innerhalb der Itemdimensionen. Δ-Werte beziehen sich auf das Drei-Faktoren-Modell."
  )

save_gt_png(
  tbl_cfa,
  file.path(DIR_CFA_PLOTS, "cfa_3f_vs_2f_fit_indices.png"),
  expand = 15
)

for (study_id in expected_studies) {
  tbl_country <- cfa_fit %>%
    filter(.data$study == .env$study_id) %>%
    mutate(
      chisq = sprintf("%.2f", chisq),
      rmsea_str = sprintf("%.3f [%.3f, %.3f]", rmsea, rmsea_lo, rmsea_hi),
      delta_cfi_vs_3f = ifelse(
        model == "Drei-Faktoren-Modell",
        "",
        sprintf("%.3f", delta_cfi_vs_3f)
      ),
      delta_rmsea_vs_3f = ifelse(
        model == "Drei-Faktoren-Modell",
        "",
        sprintf("%.3f", delta_rmsea_vs_3f)
      )
    ) %>%
    select(
      model, n, chisq, df, cfi, tli,
      rmsea_str, srmr,
      delta_cfi_vs_3f, delta_rmsea_vs_3f
    ) %>%
    gt() %>%
    tab_header(
      title = "CFA-Robustheit: Drei Faktoren vs. zwei Faktoren",
      subtitle = study_labels_de[study_id]
    ) %>%
    cols_label(
      model = "Modell",
      n = "N",
      chisq = "χ²",
      df = "df",
      cfi = "CFI",
      tli = "TLI",
      rmsea_str = "RMSEA [90%-KI]",
      srmr = "SRMR",
      delta_cfi_vs_3f = "ΔCFI",
      delta_rmsea_vs_3f = "ΔRMSEA"
    ) %>%
    tab_source_note(
      if (study_id == "AUT_2017") {
        "Hinweis: EXCL = Exklusionistische Demokratie; AE = Anti-elitistische Demokratie. Δ-Werte beziehen sich auf das Drei-Faktoren-Modell."
      } else {
        "Hinweis: EXCL = Exklusionistische Demokratie; POPU = Populistische Demokratie. Δ-Werte beziehen sich auf das Drei-Faktoren-Modell."
      }
    )

  save_gt_png(
    tbl_country,
    file.path(DIR_CFA_PLOTS, paste0("cfa_3f_vs_2f_fit_indices_", study_id, ".png")),
    expand = 15
  )
}

###############################################################################
## 5) ABSCHLUSS
###############################################################################

cat("\n============================================================\n")
cat("02_B abgeschlossen.\n")
cat("Outputs:\n")
cat("  ", DIR_H12_PLOTS, "\n")
cat("  ", DIR_H12_TABLES, "\n")
cat("  ", DIR_CFA_PLOTS, "\n")
cat("  ", DIR_CFA_TABLES, "\n")
cat("============================================================\n")
# @ende

# 01.09  Alternative Operationalisierungen der populistischen Dimension ----
# @schritt 01.09
###############################################################################
## DISS_2026 -- 02_D
## Alternative Operationalisierungen der populistischen Dimension
##
## Zweck:
##   Robustheitsanalyse zur Frage, ob sich eine vollstaendiger
##   operationalisierte populistische Dimension im CSES5 empirisch abbilden
##   laesst. Geprueft werden additive und nicht-kompensatorische Varianten.
##
## Output:
##   outputs/reli_vali_DE_v3_CFA_tables_wide/
##     02_D_populismus_alternative_operationalisierungen/
###############################################################################

rm(list = ls())

source(if (file.exists("analysis/_activate_manuscript_exports.R")) "analysis/_activate_manuscript_exports.R" else "_activate_manuscript_exports.R")

suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
  library(psych)
  library(lavaan)
  library(gt)
})

###############################################################################
## 0) PFADE
###############################################################################

DIR_DERIVED <- here("data", "processed", "cses5", "derived")

## Primaere Eingabe: korrigierte Operationalisierung mit itemweiser
## skalenmittiger Transformation. Falls sie noch nicht existiert, wird auf den
## vorbereiteten Datensatz zurueckgegriffen; die notwendigen Itemtransformationen
## werden in diesem Skript ohnehin erneut erzeugt.
PATH_OPERATIONALISED <- file.path(
  DIR_DERIVED,
  "CSES5_20262301_operationalised_scaled_midpoint.rds"
)

PATH_PREPARED <- file.path(
  DIR_DERIVED,
  "CSES5_20262301_prepared.rds"
)

DIR_BASE_OUT <- here(
  "outputs", "reli_vali_DE_v3_CFA_tables_wide"
)

DIR_OUT <- file.path(
  DIR_BASE_OUT,
  "02_D_populismus_alternative_operationalisierungen"
)

DIR_TAB <- file.path(DIR_OUT, "tables")
DIR_PNG <- file.path(DIR_OUT, "png")
DIR_PDF <- file.path(DIR_OUT, "pdf")

for (d in c(DIR_OUT, DIR_TAB, DIR_PNG, DIR_PDF)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

if (file.exists(PATH_OPERATIONALISED)) {
  dat <- readRDS(PATH_OPERATIONALISED)
  cat("Datensatz geladen:", PATH_OPERATIONALISED, "\n")
} else if (file.exists(PATH_PREPARED)) {
  dat <- readRDS(PATH_PREPARED)
  cat("Operationalisierter Datensatz nicht gefunden. Verwende vorbereitetes RDS:\n")
  cat(PATH_PREPARED, "\n")
} else {
  stop("Weder operationalisierte noch vorbereitete RDS-Datei gefunden.")
}

stopifnot(
  "election_study_id" %in% names(dat),
  "respondent_id" %in% names(dat)
)

studies_keep <- c("AUT_2017", "DEU_2021", "GRC_2019")

study_labels <- c(
  AUT_2017 = "Österreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

###############################################################################
## 1) ITEM-DEFINITIONEN UND SKALIERUNG
###############################################################################

## Bisheriger populistischer Itempool im CSES-nahen Modell
popu_items_A <- c(
  "people_make_policy_rev",
  "pol_no_care_rev",
  "pol_for_rich_rev",
  "corruption_widespread_rev",
  "pol_main_problem_rev"
)

## Anti-Elitismus als Subdimension
anti_elite_items <- c(
  "pol_no_care_rev",
  "pol_for_rich_rev",
  "corruption_widespread_rev",
  "pol_main_problem_rev"
)

## In der Hauptoperationalisierung pragmatisch rekodiertes Kompromissitem.
## Fuer die alternative Populismusoperationalisierung wird es in die
## anti-kompromisshafte Richtung zurueckgedreht: Zustimmung zu
## "Kompromiss bedeutet Verrat/Ausverkauf" = hoehere populistische Auspraegung.
comp_prag_item <- "comp_sellout"
comp_popu_item <- "comp_anti_compromise_popu"

required_items <- c(popu_items_A, comp_prag_item)
missing_items <- setdiff(required_items, names(dat))
if (length(missing_items) > 0) {
  stop("Folgende benoetigte Items fehlen im Datensatz: ",
       paste(missing_items, collapse = ", "))
}

item_meta <- tribble(
  ~var,                         ~short,       ~long,
  "people_make_policy_rev",     "POPU1",      "Das Volk sollte Politik unmittelbar bestimmen",
  "pol_no_care_rev",            "POPU2",      "Politiker kümmern sich nicht um die Menschen",
  "pol_for_rich_rev",           "POPU3",      "Politiker dienen den Reichen und Mächtigen",
  "corruption_widespread_rev",  "POPU4",      "Politische Korruption ist weit verbreitet",
  "pol_main_problem_rev",       "POPU5",      "Politiker sind das Hauptproblem",
  "comp_sellout",               "PRG1",       "Kompromiss bedeutet Ausverkauf / Verrat, pragmatisch rekodiert",
  "comp_anti_compromise_popu",  "MANI1",      "Kompromiss bedeutet Ausverkauf / Verrat, populistisch rekodiert"
)

item_scale_meta <- tribble(
  ~var,                         ~min_val, ~max_val,
  "people_make_policy_rev",           1,       5,
  "pol_no_care_rev",                  1,       5,
  "pol_for_rich_rev",                 1,       5,
  "corruption_widespread_rev",        1,       4,
  "pol_main_problem_rev",             1,       5,
  "comp_sellout",                     1,       5,
  "comp_anti_compromise_popu",        1,       5
)

scale_midpoint_item <- function(x, min_val, max_val) {
  midpoint   <- (min_val + max_val) / 2
  half_range <- (max_val - min_val) / 2
  (x - midpoint) / half_range
}

scale_one_item <- function(dat_in, var) {
  info <- item_scale_meta %>% filter(.data$var == !!var)
  if (nrow(info) != 1) {
    stop("Keine eindeutige Skaleninformation fuer Item: ", var)
  }
  scale_midpoint_item(
    dat_in[[var]],
    min_val = info$min_val,
    max_val = info$max_val
  )
}

## Populistische Rueckrekodierung des Kompromissitems.
## Annahme: comp_sellout ist in der Hauptoperationalisierung pragmatisch kodiert.
## Deshalb bedeutet ein hoher Wert dort weniger Anti-Kompromiss-Haltung.
## Die alternative populistische Richtung wird mit 6 - x erzeugt.
dat_alt <- dat %>%
  filter(.data$election_study_id %in% studies_keep) %>%
  mutate(
    comp_anti_compromise_popu = if_else(
      is.na(.data[[comp_prag_item]]),
      NA_real_,
      6 - as.numeric(.data[[comp_prag_item]])
    )
  )

## Itemweise skalenmittige Variablen erzeugen
items_to_scale <- c(popu_items_A, comp_prag_item, comp_popu_item)

for (v in items_to_scale) {
  dat_alt[[paste0(v, "_smp")]] <- scale_one_item(dat_alt, v)
}

item_scale_check <- dat_alt %>%
  select(election_study_id, all_of(items_to_scale)) %>%
  pivot_longer(
    cols = -election_study_id,
    names_to = "item",
    values_to = "value"
  ) %>%
  group_by(election_study_id, item) %>%
  summarise(
    min_observed = suppressWarnings(min(value, na.rm = TRUE)),
    max_observed = suppressWarnings(max(value, na.rm = TRUE)),
    unique_values = paste(sort(unique(na.omit(value))), collapse = ", "),
    n_values = n_distinct(value, na.rm = TRUE),
    n_valid = sum(!is.na(value)),
    .groups = "drop"
  ) %>%
  mutate(
    min_observed = if_else(is.infinite(min_observed), NA_real_, min_observed),
    max_observed = if_else(is.infinite(max_observed), NA_real_, max_observed)
  )

write_csv(
  item_scale_check,
  file.path(DIR_TAB, "01_item_scale_check_alternative_populism.csv")
)

###############################################################################
## 2) ALTERNATIVE OPERATIONALISIERUNGEN
###############################################################################

popu_items_A_smp <- paste0(popu_items_A, "_smp")
popu_items_B_smp <- paste0(c(popu_items_A, comp_popu_item), "_smp")
anti_elite_smp   <- paste0(anti_elite_items, "_smp")

## Variante A: CSES-nahe additive Populismusdimension
## Variante B: additive Populismusdimension inklusive Anti-Kompromiss-Item
## Variante C: Syndromlogik nach Komponenten
##   People-Centrism / Volkssouveraenitaet: POPU1
##   Anti-Elitismus: Mittelwert POPU2-POPU5
##   Manichaeisch/Anti-Kompromiss: PRG1 in populistischer Richtung
##   Bollen/additiv: Mittelwert der drei Komponenten
##   Goertz/nicht-kompensatorisch: Minimum der drei Komponenten

dat_alt <- dat_alt %>%
  rowwise() %>%
  mutate(
    POPU_A_additive = mean(c_across(all_of(popu_items_A_smp)), na.rm = FALSE),
    POPU_B_additive_full = mean(c_across(all_of(popu_items_B_smp)), na.rm = FALSE),
    POPU_C_people = .data$people_make_policy_rev_smp,
    POPU_C_anti_elite = mean(c_across(all_of(anti_elite_smp)), na.rm = FALSE),
    POPU_C_manichean = .data$comp_anti_compromise_popu_smp,
    POPU_C_bollen_components = mean(
      c(.data$POPU_C_people,
        .data$POPU_C_anti_elite,
        .data$POPU_C_manichean),
      na.rm = FALSE
    ),
    POPU_C_goertz_minimum = min(
      c(.data$POPU_C_people,
        .data$POPU_C_anti_elite,
        .data$POPU_C_manichean),
      na.rm = FALSE
    )
  ) %>%
  ungroup()

model_overview <- tribble(
  ~variant, ~score_var, ~label, ~aggregation, ~items_or_components,
  "A", "POPU_A_additive", "CSES-nahe Populismusdimension", "Mittelwert der skalenmittigen Items", "POPU1 + POPU2 + POPU3 + POPU4 + POPU5",
  "B", "POPU_B_additive_full", "Vollere additive Populismusdimension mit Anti-Kompromiss", "Mittelwert der skalenmittigen Items", "POPU1 + POPU2 + POPU3 + POPU4 + POPU5 + PRG1 in populistischer Richtung",
  "C1", "POPU_C_bollen_components", "Populismus als Syndrom, additive Komponentenlogik", "Mittelwert der Komponenten", "People-Centrism + Anti-Elitismus + Anti-Kompromiss",
  "C2", "POPU_C_goertz_minimum", "Populismus als Syndrom, nicht-kompensatorische Logik", "Minimum der Komponenten", "People-Centrism + Anti-Elitismus + Anti-Kompromiss"
)

write_csv(
  model_overview,
  file.path(DIR_TAB, "00_model_overview_alternative_populism.csv")
)

###############################################################################
## 3) RELIABILITAET
###############################################################################

safe_alpha_omega <- function(dat_in, vars) {
  dat_cc <- dat_in %>%
    select(all_of(vars)) %>%
    drop_na()

  if (nrow(dat_cc) < 30 || length(vars) < 2) {
    return(tibble(n = nrow(dat_cc), alpha = NA_real_, omega = NA_real_))
  }

  alpha_val <- tryCatch(
    psych::alpha(dat_cc, check.keys = FALSE, warnings = FALSE)$total$raw_alpha,
    error = function(e) NA_real_
  )

  omega_val <- tryCatch(
    psych::omega(dat_cc, nfactors = 1, plot = FALSE, warnings = FALSE)$omega.tot,
    error = function(e) NA_real_
  )

  tibble(
    n = nrow(dat_cc),
    alpha = round(alpha_val, 3),
    omega = round(omega_val, 3)
  )
}

reliability_specs <- list(
  POPU_A_additive = list(
    label = "Variante A: POPU1–POPU5, additiv",
    vars = popu_items_A_smp
  ),
  POPU_B_additive_full = list(
    label = "Variante B: POPU1–POPU5 plus Anti-Kompromiss, additiv",
    vars = popu_items_B_smp
  ),
  POPU_C_anti_elite = list(
    label = "Subdimension Anti-Elitismus: POPU2–POPU5",
    vars = anti_elite_smp
  )
)

reliability_tbl <- map_dfr(studies_keep, function(study_i) {
  dat_i <- dat_alt %>% filter(.data$election_study_id == study_i)

  map_dfr(names(reliability_specs), function(spec_name) {
    spec <- reliability_specs[[spec_name]]
    safe_alpha_omega(dat_i, spec$vars) %>%
      mutate(
        election_study_id = study_i,
        study_label = study_labels[[study_i]],
        scale = spec_name,
        label = spec$label,
        n_items = length(spec$vars),
        items = paste(str_remove(spec$vars, "_smp$"), collapse = ", "),
        .before = 1
      )
  })
})

write_csv(
  reliability_tbl,
  file.path(DIR_TAB, "02_reliability_alternative_populism_alpha_omega.csv")
)

###############################################################################
## 4) CFA-VALIDIERUNG FUER ADDITIVE VARIANTEN
###############################################################################

fit_cfa_one_factor <- function(dat_in, vars, factor_name = "POPU") {
  dat_cc <- dat_in %>%
    select(all_of(vars)) %>%
    drop_na()

  if (nrow(dat_cc) < 50 || length(vars) < 3) {
    return(tibble(
      n = nrow(dat_cc), converged = FALSE,
      chisq = NA_real_, df = NA_real_, pvalue = NA_real_,
      cfi = NA_real_, tli = NA_real_, rmsea = NA_real_, srmr = NA_real_,
      aic = NA_real_, bic = NA_real_
    ))
  }

  names(dat_cc) <- paste0("i", seq_along(vars))
  model_txt <- paste0(
    factor_name, " =~ ",
    paste(names(dat_cc), collapse = " + ")
  )

  fit <- tryCatch(
    lavaan::cfa(
      model = model_txt,
      data = dat_cc,
      estimator = "MLR",
      missing = "listwise",
      std.lv = TRUE
    ),
    error = function(e) NULL
  )

  if (is.null(fit)) {
    return(tibble(
      n = nrow(dat_cc), converged = FALSE,
      chisq = NA_real_, df = NA_real_, pvalue = NA_real_,
      cfi = NA_real_, tli = NA_real_, rmsea = NA_real_, srmr = NA_real_,
      aic = NA_real_, bic = NA_real_
    ))
  }

  fm <- lavaan::fitMeasures(
    fit,
    c("chisq.scaled", "df.scaled", "pvalue.scaled",
      "cfi.scaled", "tli.scaled", "rmsea.scaled", "srmr", "aic", "bic")
  )

  tibble(
    n = nrow(dat_cc),
    converged = lavaan::lavInspect(fit, "converged"),
    chisq = round(unname(fm["chisq.scaled"]), 3),
    df = round(unname(fm["df.scaled"]), 0),
    pvalue = round(unname(fm["pvalue.scaled"]), 3),
    cfi = round(unname(fm["cfi.scaled"]), 3),
    tli = round(unname(fm["tli.scaled"]), 3),
    rmsea = round(unname(fm["rmsea.scaled"]), 3),
    srmr = round(unname(fm["srmr"]), 3),
    aic = round(unname(fm["aic"]), 1),
    bic = round(unname(fm["bic"]), 1)
  )
}

cfa_specs <- list(
  POPU_A_one_factor = list(
    label = "Ein-Faktor-Modell: POPU1–POPU5",
    vars = popu_items_A_smp
  ),
  POPU_B_one_factor_full = list(
    label = "Ein-Faktor-Modell: POPU1–POPU5 plus Anti-Kompromiss",
    vars = popu_items_B_smp
  ),
  Anti_Elite_one_factor = list(
    label = "Ein-Faktor-Modell: Anti-Elitismus POPU2–POPU5",
    vars = anti_elite_smp
  )
)

cfa_fit_tbl <- map_dfr(studies_keep, function(study_i) {
  dat_i <- dat_alt %>% filter(.data$election_study_id == study_i)

  map_dfr(names(cfa_specs), function(spec_name) {
    spec <- cfa_specs[[spec_name]]
    fit_cfa_one_factor(dat_i, spec$vars, factor_name = "POPU") %>%
      mutate(
        election_study_id = study_i,
        study_label = study_labels[[study_i]],
        model = spec_name,
        label = spec$label,
        n_items = length(spec$vars),
        items = paste(str_remove(spec$vars, "_smp$"), collapse = ", "),
        .before = 1
      )
  })
})

write_csv(
  cfa_fit_tbl,
  file.path(DIR_TAB, "03_cfa_fit_alternative_populism.csv")
)

###############################################################################
## 5) DESKRIPTION UND KORRELATIONEN DER SCORES
###############################################################################

score_vars <- c(
  "POPU_A_additive",
  "POPU_B_additive_full",
  "POPU_C_people",
  "POPU_C_anti_elite",
  "POPU_C_manichean",
  "POPU_C_bollen_components",
  "POPU_C_goertz_minimum"
)

score_labels <- c(
  POPU_A_additive = "A: additiv POPU1–POPU5",
  POPU_B_additive_full = "B: additiv plus Anti-Kompromiss",
  POPU_C_people = "C: People-Centrism",
  POPU_C_anti_elite = "C: Anti-Elitismus",
  POPU_C_manichean = "C: Anti-Kompromiss",
  POPU_C_bollen_components = "C: Bollen / additiv Komponenten",
  POPU_C_goertz_minimum = "C: Goertz / Minimum"
)

scores_long <- dat_alt %>%
  select(respondent_id, election_study_id, all_of(score_vars)) %>%
  pivot_longer(
    cols = all_of(score_vars),
    names_to = "score",
    values_to = "value"
  ) %>%
  mutate(
    study_label = study_labels[election_study_id],
    score_label = score_labels[score]
  )

write_csv(
  scores_long,
  file.path(DIR_TAB, "06_scores_long_alternative_populism.csv")
)

score_descriptives <- scores_long %>%
  group_by(election_study_id, study_label, score, score_label) %>%
  summarise(
    n = sum(!is.na(value)),
    mean = round(mean(value, na.rm = TRUE), 3),
    sd = round(sd(value, na.rm = TRUE), 3),
    median = round(median(value, na.rm = TRUE), 3),
    min = round(min(value, na.rm = TRUE), 3),
    max = round(max(value, na.rm = TRUE), 3),
    share_gt_0 = round(mean(value > 0, na.rm = TRUE), 3),
    share_gt_0_5 = round(mean(value > 0.5, na.rm = TRUE), 3),
    .groups = "drop"
  )

write_csv(
  score_descriptives,
  file.path(DIR_TAB, "04_score_descriptives_alternative_populism.csv")
)

score_correlations <- map_dfr(studies_keep, function(study_i) {
  dat_i <- dat_alt %>%
    filter(.data$election_study_id == study_i) %>%
    select(all_of(score_vars))

  cor_mat <- suppressWarnings(cor(dat_i, use = "pairwise.complete.obs"))

  cor_long <- as.data.frame(as.table(cor_mat), stringsAsFactors = FALSE)
  names(cor_long) <- c("score_1", "score_2", "correlation")

  as_tibble(cor_long) %>%
    mutate(
      score_1 = as.character(score_1),
      score_2 = as.character(score_2),
      election_study_id = study_i,
      study_label = study_labels[[study_i]],
      score_1_label = unname(score_labels[score_1]),
      score_2_label = unname(score_labels[score_2]),
      correlation = round(as.numeric(correlation), 3),
      .before = 1
    )
})

write_csv(
  score_correlations,
  file.path(DIR_TAB, "05_score_correlations_alternative_populism.csv")
)

###############################################################################
## 6) TABELLEN ALS PNG
###############################################################################

save_gt_png <- function(gt_obj, filename, vwidth = 1500, vheight = 1000, expand = 10) {
  out <- file.path(DIR_PNG, filename)
  tryCatch(
    {
      gt::gtsave(
        gt_obj,
        out,
        vwidth  = vwidth,
        vheight = vheight,
        expand  = expand
      )
      cat("PNG gespeichert:", out, "\n")
    },
    error = function(e) {
      cat("PNG konnte nicht gespeichert werden:", out, "\n")
      cat("Grund:", conditionMessage(e), "\n")
    }
  )
}

reliability_gt <- reliability_tbl %>%
  select(study_label, label, n, n_items, alpha, omega) %>%
  arrange(study_label, label) %>%
  gt(groupname_col = "study_label") %>%
  tab_header(
    title = md("**Alternative Populismusoperationalisierungen: Reliabilität**"),
    subtitle = "Nur Cronbachs α und McDonalds ω"
  ) %>%
  cols_label(
    label = "Skala",
    n = "N",
    n_items = "Items",
    alpha = "Cronbachs α",
    omega = "McDonalds ω"
  ) %>%
  cols_width(
    label ~ px(650),
    n ~ px(95),
    n_items ~ px(90),
    alpha ~ px(150),
    omega ~ px(160)
  ) %>%
  tab_options(table.width = px(1250))

save_gt_png(
  reliability_gt,
  "table_02_D_reliability_alternative_populism.png",
  vwidth = 1450,
  vheight = 980
)

cfa_gt <- cfa_fit_tbl %>%
  select(study_label, label, n, n_items, cfi, tli, rmsea, srmr, aic, bic) %>%
  arrange(study_label, label) %>%
  gt(groupname_col = "study_label") %>%
  tab_header(
    title = md("**Alternative Populismusoperationalisierungen: CFA-Fit**"),
    subtitle = "Ein-Faktor-Modelle für additive Varianten und Anti-Elitismus"
  ) %>%
  cols_label(
    label = "Modell",
    n = "N",
    n_items = "Items",
    cfi = "CFI",
    tli = "TLI",
    rmsea = "RMSEA",
    srmr = "SRMR",
    aic = "AIC",
    bic = "BIC"
  ) %>%
  cols_width(
    label ~ px(600),
    n ~ px(90),
    n_items ~ px(80),
    cfi ~ px(85),
    tli ~ px(85),
    rmsea ~ px(95),
    srmr ~ px(95),
    aic ~ px(120),
    bic ~ px(120)
  ) %>%
  tab_options(table.width = px(1450))

save_gt_png(
  cfa_gt,
  "table_02_D_cfa_fit_alternative_populism.png",
  vwidth = 1700,
  vheight = 1050
)

###############################################################################
## 7) PLOTS
###############################################################################

plot_score_palette <- c(
  "A: additiv POPU1–POPU5" = "#1f77b4",
  "B: additiv plus Anti-Kompromiss" = "#d62728",
  "C: Bollen / additiv Komponenten" = "#2ca02c",
  "C: Goertz / Minimum" = "#9467bd"
)

plot_score_linetypes <- c(
  "A: additiv POPU1–POPU5" = "solid",
  "B: additiv plus Anti-Kompromiss" = "dotted",
  "C: Bollen / additiv Komponenten" = "longdash",
  "C: Goertz / Minimum" = "twodash"
)

plot_score_density <- function(study_i) {
  scores_long %>%
    filter(.data$election_study_id == study_i,
           .data$score %in% c("POPU_A_additive",
                              "POPU_B_additive_full",
                              "POPU_C_bollen_components",
                              "POPU_C_goertz_minimum")) %>%
    ggplot(aes(x = value, color = score_label, linetype = score_label)) +
    geom_density(linewidth = 0.95, na.rm = TRUE) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "grey55") +
    scale_color_manual(values = plot_score_palette) +
    scale_linetype_manual(values = plot_score_linetypes) +
    scale_x_continuous(limits = c(-1, 1), breaks = seq(-1, 1, 0.5)) +
    labs(
      title = paste0(study_labels[[study_i]], " — alternative Populismusscores"),
      subtitle = "Skalenmittige Werte; 0 = theoretische Skalenmitte",
      x = "Score",
      y = "Dichte",
      color = "Operationalisierung",
      linetype = "Operationalisierung"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      legend.position = "bottom",
      legend.title = element_text(face = "bold"),
      legend.text = element_text(size = 9),
      panel.grid.minor = element_blank()
    ) +
    guides(
      color = guide_legend(nrow = 2, byrow = TRUE),
      linetype = guide_legend(nrow = 2, byrow = TRUE)
    )
}

pdf_density <- file.path(DIR_PDF, "density_alternative_populism_scores_ALL.pdf")
pdf(pdf_density, width = 10, height = 6)
for (study_i in studies_keep) {
  p <- plot_score_density(study_i)
  print(p)
  ggsave(
    filename = file.path(DIR_PNG, paste0("density_alternative_populism_scores_", study_i, ".png")),
    plot = p,
    width = 11.5,
    height = 6.5,
    dpi = 300
  )
}
dev.off()
cat("PDF gespeichert:", pdf_density, "\n")

###############################################################################
## 8) ABSCHLUSS
###############################################################################

cat("\nFertig. Outputs gespeichert in:\n")
cat(DIR_OUT, "\n")
cat("\nZentrale Tabellen:\n")
cat("  00_model_overview_alternative_populism.csv\n")
cat("  01_item_scale_check_alternative_populism.csv\n")
cat("  02_reliability_alternative_populism_alpha_omega.csv\n")
cat("  03_cfa_fit_alternative_populism.csv\n")
cat("  04_score_descriptives_alternative_populism.csv\n")
cat("  05_score_correlations_alternative_populism.csv\n")
cat("  06_scores_long_alternative_populism.csv\n")
# @ende

# 01.10  Drei- und Zwei-Faktoren-Modelle vergleichen ----
# @schritt 01.10
###############################################################################
## DISS_2026 -- CFA-Sensitivitaetsanalyse fuer den Anhang
## Basismodell: 3 Faktoren vs. zwei unterschiedliche 2-Faktoren-CFAs
##
## Modelle je Land
##   1) Drei Faktoren: EXCL, POPU/AE, PRG/MPRG
##   2) Zwei Faktoren: EXCL und POPU/AE zusammengefuehrt
##   3) Zwei Faktoren: POPU/AE und PRG/MPRG zusammengefuehrt
##
## Alle Modelle sind klassische Independent-Clusters-CFAs:
##   - keine Kreuzladungen
##   - keine Residualkorrelationen
##   - MLR-Schaetzung
##   - identische vollstaendige Faelle innerhalb eines Landes
##
## Standard-Output
##   outputs/reli_vali_DE_v3_CFA_tables_wide/02_B_robustness_h1/
##     cfa_baseline_3f_vs_2f_appendix/{tables,plots}/
##
## Pro Land wird genau eine CSV-Tabelle fuer den spaeteren Anhang erzeugt.
## Zusaetzlich werden eine kombinierte Kontroll-CSV und die Modellsyntax
## gespeichert. Je Land und fuer alle Laender gemeinsam wird ausserdem eine
## visuell formatierte PNG-Tabelle ausgegeben.
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(lavaan)
  library(gt)
  library(here)
})

###############################################################################
## 0) PFADE UND GRUNDEINSTELLUNGEN
###############################################################################

PATH_IN <- here(
  "data", "processed", "cses5", "derived",
  "CSES5_20262301_prepared.rds"
)

default_output_dir <- here(
  "outputs",
  "reli_vali_DE_v3_CFA_tables_wide",
  "02_B_robustness_h1",
  "cfa_baseline_3f_vs_2f_appendix"
)

DIR_OUT <- Sys.getenv(
  "DISS_CFA_APPENDIX_OUTPUT_DIR",
  unset = default_output_dir
)
DIR_TABLES <- file.path(DIR_OUT, "tables")
DIR_PLOTS <- file.path(DIR_OUT, "plots")

for (d in c(DIR_TABLES, DIR_PLOTS)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

expected_studies <- c("AUT_2017", "DEU_2021", "GRC_2019")

study_labels_de <- c(
  AUT_2017 = "Österreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

###############################################################################
## 1) DATEN UND LAENDERSPEZIFISCHE ITEMSETS
###############################################################################

if (!file.exists(PATH_IN)) {
  stop("Input-RDS nicht gefunden: ", PATH_IN, call. = FALSE)
}

CSES5 <- readRDS(PATH_IN)

stopifnot(
  "election_study_id" %in% names(CSES5),
  "respondent_id" %in% names(CSES5)
)

missing_studies <- setdiff(
  expected_studies,
  unique(CSES5$election_study_id)
)

if (length(missing_studies) > 0) {
  stop(
    "Fehlende Studien: ",
    paste(missing_studies, collapse = ", "),
    call. = FALSE
  )
}

CSES5_sub <- CSES5 %>%
  dplyr::filter(election_study_id %in% expected_studies)

all_items_excl <- c(
  "majority_over_minority_rev",
  "minorities_adapt_rev",
  "follow_customs_rev",
  "immig_harm_culture_rev",
  "born_country_rev"
)

all_items_popu <- c(
  "people_make_policy_rev",
  "pol_no_care_rev",
  "pol_for_rich_rev",
  "corruption_widespread_rev",
  "pol_main_problem_rev"
)

all_items_prg <- c(
  "comp_sellout",
  "voting_makes_difference",
  "power_makes_difference",
  "pol_trustworthy_rev"
)

study_models <- list(
  AUT_2017 = list(
    EXCL = all_items_excl,
    POPU = all_items_popu[2:5],
    PRG = c(
      "voting_makes_difference",
      "power_makes_difference"
    )
  ),
  DEU_2021 = list(
    EXCL = all_items_excl,
    POPU = all_items_popu,
    PRG = all_items_prg
  ),
  GRC_2019 = list(
    EXCL = all_items_excl,
    POPU = all_items_popu,
    PRG = all_items_prg
  )
)

###############################################################################
## 2) MODELLSYNTAX
###############################################################################

build_model_syntax <- function(study, model_key) {
  sm <- study_models[[study]]

  if (model_key == "cfa_3f") {
    return(sprintf(
      "EXCL =~ %s\nPOPU =~ %s\nPRG =~ %s",
      paste(sm$EXCL, collapse = " + "),
      paste(sm$POPU, collapse = " + "),
      paste(sm$PRG, collapse = " + ")
    ))
  }

  if (model_key == "cfa_2f_excl_popu") {
    return(sprintf(
      "EXCL_POPU =~ %s\nPRG =~ %s",
      paste(c(sm$EXCL, sm$POPU), collapse = " + "),
      paste(sm$PRG, collapse = " + ")
    ))
  }

  if (model_key == "cfa_2f_popu_prg") {
    return(sprintf(
      "EXCL =~ %s\nPOPU_PRG =~ %s",
      paste(sm$EXCL, collapse = " + "),
      paste(c(sm$POPU, sm$PRG), collapse = " + ")
    ))
  }

  stop("Unbekanntes CFA-Modell: ", model_key, call. = FALSE)
}

get_model_label <- function(study, model_key) {
  if (model_key == "cfa_3f") {
    return("Drei-Faktoren-Basismodell")
  }

  if (model_key == "cfa_2f_excl_popu") {
    if (study == "AUT_2017") {
      return("Zwei Faktoren: EXCL und AE zusammengeführt")
    }
    return("Zwei Faktoren: EXCL und POPU zusammengeführt")
  }

  if (study == "AUT_2017") {
    return("Zwei Faktoren: AE und MPRG zusammengeführt")
  }
  "Zwei Faktoren: POPU und PRG zusammengeführt"
}

###############################################################################
## 3) SCHAETZUNG UND DIAGNOSTIK
###############################################################################

fit_cfa_checked <- function(model, data, study, model_key) {
  fit <- lavaan::cfa(
    model,
    data = data,
    estimator = "MLR",
    std.lv = TRUE
  )

  if (!isTRUE(lavaan::lavInspect(fit, "converged"))) {
    stop(
      "CFA konvergierte nicht: ",
      paste(study, model_key, sep = " / "),
      call. = FALSE
    )
  }

  if (!isTRUE(lavaan::lavInspect(fit, "post.check"))) {
    warning(
      "Nicht admissible CFA-Loesung: ",
      paste(study, model_key, sep = " / "),
      call. = FALSE
    )
  }

  fit
}

safe_fit_measure <- function(fit, name) {
  value <- tryCatch(
    lavaan::fitMeasures(fit, name),
    error = function(e) NA_real_
  )
  as.numeric(value[1])
}

extract_model_diagnostics <- function(fit, observed_items) {
  factor_correlations <- lavaan::lavInspect(fit, "cor.lv")
  off_diagonal <- factor_correlations[
    upper.tri(factor_correlations)
  ]

  residual_variances <- lavaan::parameterEstimates(fit) %>%
    tibble::as_tibble() %>%
    dplyr::filter(
      op == "~~",
      lhs == rhs,
      lhs %in% observed_items
    ) %>%
    dplyr::pull(est)

  list(
    max_abs_factor_correlation = ifelse(
      length(off_diagonal) > 0,
      max(abs(off_diagonal), na.rm = TRUE),
      NA_real_
    ),
    min_observed_residual_variance = min(
      residual_variances,
      na.rm = TRUE
    ),
    negative_observed_residual_variance = any(
      residual_variances < 0,
      na.rm = TRUE
    )
  )
}

extract_fit_row <- function(
  fit,
  study,
  model_key,
  model_label,
  n_obs,
  observed_items
) {
  diagnostics <- extract_model_diagnostics(fit, observed_items)

  tibble::tibble(
    study = study,
    study_label = unname(study_labels_de[study]),
    model_key = model_key,
    model = model_label,
    n = n_obs,
    converged = isTRUE(lavaan::lavInspect(fit, "converged")),
    admissible = isTRUE(lavaan::lavInspect(fit, "post.check")),
    chisq_scaled = safe_fit_measure(fit, "chisq.scaled"),
    df = safe_fit_measure(fit, "df"),
    pvalue_scaled = safe_fit_measure(fit, "pvalue.scaled"),
    cfi_robust = safe_fit_measure(fit, "cfi.robust"),
    tli_robust = safe_fit_measure(fit, "tli.robust"),
    rmsea_robust = safe_fit_measure(fit, "rmsea.robust"),
    rmsea_robust_lo = safe_fit_measure(
      fit,
      "rmsea.ci.lower.robust"
    ),
    rmsea_robust_hi = safe_fit_measure(
      fit,
      "rmsea.ci.upper.robust"
    ),
    srmr = safe_fit_measure(fit, "srmr"),
    aic = safe_fit_measure(fit, "aic"),
    bic = safe_fit_measure(fit, "bic"),
    max_abs_factor_correlation =
      diagnostics$max_abs_factor_correlation,
    min_observed_residual_variance =
      diagnostics$min_observed_residual_variance,
    negative_observed_residual_variance =
      diagnostics$negative_observed_residual_variance
  )
}

extract_robust_lrt <- function(fit_3f, fit_2f) {
  lrt <- tryCatch(
    suppressMessages(lavaan::lavTestLRT(
      fit_3f,
      fit_2f,
      method = "satorra.2000"
    )),
    error = function(e) e
  )

  if (inherits(lrt, "error")) {
    return(list(
      chisq_diff = NA_real_,
      df_diff = NA_real_,
      pvalue = NA_real_,
      status = conditionMessage(lrt)
    ))
  }

  lrt_df <- as.data.frame(lrt)
  comparison_row <- lrt_df[nrow(lrt_df), , drop = FALSE]

  list(
    chisq_diff = as.numeric(comparison_row[["Chisq diff"]]),
    df_diff = as.numeric(comparison_row[["Df diff"]]),
    pvalue = as.numeric(comparison_row[["Pr(>Chisq)"]]),
    status = "ok_satorra_2000"
  )
}

###############################################################################
## 4) MODELLE JE LAND SCHAETZEN UND CSV SCHREIBEN
###############################################################################

model_keys <- c(
  "cfa_3f",
  "cfa_2f_excl_popu",
  "cfa_2f_popu_prg"
)

all_country_tables <- list()
all_model_syntax <- list()

cat("\n============================================================\n")
cat("CFA-Anhang: 3F-Basismodell vs. zwei 2F-Modelle\n")
cat("============================================================\n")

for (study in expected_studies) {
  sm <- study_models[[study]]
  observed_items <- unique(c(sm$EXCL, sm$POPU, sm$PRG))

  missing_items <- setdiff(observed_items, names(CSES5_sub))
  if (length(missing_items) > 0) {
    stop(
      "Fehlende CFA-Variablen fuer ", study, ": ",
      paste(missing_items, collapse = ", "),
      call. = FALSE
    )
  }

  dat_cfa <- CSES5_sub %>%
    dplyr::filter(election_study_id == study) %>%
    dplyr::select(dplyr::all_of(observed_items)) %>%
    tidyr::drop_na()

  cat(
    "\n--- ", study_labels_de[study],
    " | N = ", nrow(dat_cfa), " ---\n",
    sep = ""
  )

  country_fits <- list()
  country_rows <- list()

  for (model_key in model_keys) {
    model_syntax <- build_model_syntax(study, model_key)
    model_label <- get_model_label(study, model_key)

    cat("Schaetze: ", model_label, "\n", sep = "")

    fit <- fit_cfa_checked(
      model = model_syntax,
      data = dat_cfa,
      study = study,
      model_key = model_key
    )

    country_fits[[model_key]] <- fit
    all_model_syntax[[paste(study, model_key, sep = "__")]] <-
      model_syntax

    country_rows[[model_key]] <- extract_fit_row(
      fit = fit,
      study = study,
      model_key = model_key,
      model_label = model_label,
      n_obs = nrow(dat_cfa),
      observed_items = observed_items
    )
  }

  country_table <- dplyr::bind_rows(country_rows)

  fit_3f <- country_fits[["cfa_3f"]]
  lrt_excl_popu <- extract_robust_lrt(
    fit_3f,
    country_fits[["cfa_2f_excl_popu"]]
  )
  lrt_popu_prg <- extract_robust_lrt(
    fit_3f,
    country_fits[["cfa_2f_popu_prg"]]
  )

  country_table <- country_table %>%
    dplyr::mutate(
      delta_cfi_vs_3f = cfi_robust -
        cfi_robust[model_key == "cfa_3f"],
      delta_rmsea_vs_3f = rmsea_robust -
        rmsea_robust[model_key == "cfa_3f"],
      delta_aic_vs_3f = aic - aic[model_key == "cfa_3f"],
      delta_bic_vs_3f = bic - bic[model_key == "cfa_3f"],
      lrt_chisq_diff_vs_3f = dplyr::case_when(
        model_key == "cfa_2f_excl_popu" ~
          lrt_excl_popu$chisq_diff,
        model_key == "cfa_2f_popu_prg" ~
          lrt_popu_prg$chisq_diff,
        TRUE ~ NA_real_
      ),
      lrt_df_diff_vs_3f = dplyr::case_when(
        model_key == "cfa_2f_excl_popu" ~
          lrt_excl_popu$df_diff,
        model_key == "cfa_2f_popu_prg" ~
          lrt_popu_prg$df_diff,
        TRUE ~ NA_real_
      ),
      lrt_pvalue_vs_3f = dplyr::case_when(
        model_key == "cfa_2f_excl_popu" ~
          lrt_excl_popu$pvalue,
        model_key == "cfa_2f_popu_prg" ~
          lrt_popu_prg$pvalue,
        TRUE ~ NA_real_
      ),
      lrt_status = dplyr::case_when(
        model_key == "cfa_2f_excl_popu" ~
          lrt_excl_popu$status,
        model_key == "cfa_2f_popu_prg" ~
          lrt_popu_prg$status,
        TRUE ~ "Referenzmodell"
      )
    ) %>%
    dplyr::mutate(
      dplyr::across(
        c(
          chisq_scaled, cfi_robust, tli_robust,
          rmsea_robust, rmsea_robust_lo, rmsea_robust_hi,
          srmr, max_abs_factor_correlation,
          min_observed_residual_variance,
          delta_cfi_vs_3f, delta_rmsea_vs_3f
        ),
        ~ round(.x, 3)
      ),
      dplyr::across(
        c(
          aic, bic, delta_aic_vs_3f, delta_bic_vs_3f,
          lrt_chisq_diff_vs_3f
        ),
        ~ round(.x, 1)
      )
    )

  country_path <- file.path(
    DIR_TABLES,
    paste0("cfa_baseline_3f_vs_2f_", study, ".csv")
  )
  readr::write_csv(country_table, country_path)
  cat("Gespeichert: ", country_path, "\n", sep = "")

  all_country_tables[[study]] <- country_table
}

combined_table <- dplyr::bind_rows(all_country_tables)

combined_path <- file.path(
  DIR_TABLES,
  "cfa_baseline_3f_vs_2f_all_cases_control.csv"
)
readr::write_csv(combined_table, combined_path)

syntax_path <- file.path(
  DIR_TABLES,
  "cfa_baseline_3f_vs_2f_model_syntax.txt"
)
syntax_lines <- unlist(
  purrr::imap(
    all_model_syntax,
    ~ c(paste0("### ", .y), .x, "")
  ),
  use.names = FALSE
)
writeLines(syntax_lines, syntax_path, useBytes = TRUE)

cat("Gespeichert: ", combined_path, "\n", sep = "")
cat("Gespeichert: ", syntax_path, "\n", sep = "")

###############################################################################
## 5) VISUELLE PNG-TABELLEN
###############################################################################

format_pvalue <- function(p) {
  dplyr::case_when(
    is.na(p) ~ "—",
    p < 0.001 ~ "< .001",
    TRUE ~ sub("^0", "", sprintf("%.3f", p))
  )
}

prepare_gt_data <- function(data) {
  data %>%
    dplyr::mutate(
      admissible_label = ifelse(admissible, "Ja", "Nein"),
      chisq_df = sprintf("%.1f (%d)", chisq_scaled, as.integer(df)),
      cfi_label = sprintf("%.3f", cfi_robust),
      tli_label = sprintf("%.3f", tli_robust),
      rmsea_label = sprintf(
        "%.3f [%.3f; %.3f]",
        rmsea_robust,
        rmsea_robust_lo,
        rmsea_robust_hi
      ),
      srmr_label = sprintf("%.3f", srmr),
      bic_label = sprintf("%.1f", bic),
      delta_bic_label = ifelse(
        model_key == "cfa_3f",
        "—",
        sprintf("%+.1f", delta_bic_vs_3f)
      ),
      lrt_label = ifelse(
        model_key == "cfa_3f",
        "—",
        sprintf(
          "%.1f (%d), p %s",
          lrt_chisq_diff_vs_3f,
          as.integer(lrt_df_diff_vs_3f),
          format_pvalue(lrt_pvalue_vs_3f)
        )
      )
    ) %>%
    dplyr::select(
      study_label,
      model_key,
      model,
      n,
      admissible_label,
      chisq_df,
      cfi_label,
      tli_label,
      rmsea_label,
      srmr_label,
      bic_label,
      delta_bic_label,
      lrt_label
    )
}

build_gt_table <- function(data, title, subtitle = NULL, grouped = FALSE) {
  gt_data <- prepare_gt_data(data)

  if (grouped) {
    tbl <- gt_data %>%
      dplyr::select(-model_key) %>%
      gt::gt(groupname_col = "study_label")
  } else {
    tbl <- gt_data %>%
      dplyr::select(-study_label, -model_key) %>%
      gt::gt()
  }

  tbl %>%
    gt::tab_header(title = title, subtitle = subtitle) %>%
    gt::cols_label(
      model = "Modell",
      n = "N",
      admissible_label = "Admissibel",
      chisq_df = "Robustes χ² (df)",
      cfi_label = "CFI",
      tli_label = "TLI",
      rmsea_label = "RMSEA [90%-KI]",
      srmr_label = "SRMR",
      bic_label = "BIC",
      delta_bic_label = "ΔBIC",
      lrt_label = "Robuster Δχ²-Test gegen 3F"
    ) %>%
    gt::tab_source_note(
      paste(
        "Hinweis: MLR-Schätzung ohne Kreuzladungen und ohne",
        "Residualkorrelationen. Positive ΔBIC-Werte sprechen für das",
        "Drei-Faktoren-Modell. Der robuste Satorra-2000-Differenztest",
        "vergleicht die jeweilige Zwei-Faktoren-CFA mit dem 3F-Modell."
      )
    ) %>%
    gt::tab_style(
      style = gt::cell_fill(color = "#EAF2F8"),
      locations = gt::cells_body(
        rows = grepl("Drei-Faktoren", model)
      )
    ) %>%
    gt::tab_style(
      style = gt::cell_fill(color = "#FDE2E2"),
      locations = gt::cells_body(
        columns = admissible_label,
        rows = admissible_label == "Nein"
      )
    ) %>%
    gt::cols_align(
      align = "left",
      columns = model
    ) %>%
    gt::cols_align(
      align = "center",
      columns = -model
    ) %>%
    gt::tab_options(
      table.width = gt::px(2450),
      table.font.size = gt::px(21),
      heading.title.font.size = gt::px(30),
      heading.subtitle.font.size = gt::px(23),
      source_notes.font.size = gt::px(17),
      data_row.padding = gt::px(8)
    )
}

save_gt_png <- function(table, path, vwidth = 2600) {
  gt::gtsave(
    table,
    filename = path,
    expand = 15,
    vwidth = vwidth,
    zoom = 1
  )
  cat("Gespeichert: ", path, "\n", sep = "")
}

for (study in expected_studies) {
  country_table <- all_country_tables[[study]]
  country_gt <- build_gt_table(
    data = country_table,
    title = "CFA-Sensitivitätsanalyse: Drei- vs. Zwei-Faktoren-Modelle",
    subtitle = unname(study_labels_de[study]),
    grouped = FALSE
  )

  country_png_path <- file.path(
    DIR_PLOTS,
    paste0("cfa_baseline_3f_vs_2f_", study, ".png")
  )
  save_gt_png(country_gt, country_png_path, vwidth = 2600)
}

combined_gt <- build_gt_table(
  data = combined_table,
  title = "CFA-Sensitivitätsanalyse: Drei- vs. Zwei-Faktoren-Modelle",
  subtitle = "Österreich 2017, Deutschland 2021 und Griechenland 2019",
  grouped = TRUE
)

combined_png_path <- file.path(
  DIR_PLOTS,
  "cfa_baseline_3f_vs_2f_all_cases.png"
)
save_gt_png(combined_gt, combined_png_path, vwidth = 2650)

cat("\n============================================================\n")
cat("CFA-Anhangstabellen abgeschlossen.\n")
cat("Output-Verzeichnis:\n  ", DIR_OUT, "\n", sep = "")
cat("============================================================\n")

print(
  combined_table %>%
    dplyr::select(
      study, model, n, admissible,
      cfi_robust, tli_robust, rmsea_robust, srmr,
      aic, bic, lrt_chisq_diff_vs_3f,
      lrt_df_diff_vs_3f, lrt_pvalue_vs_3f
    )
)
# @ende

# 01.11  Unterscheidbarkeit der Faktoren prüfen ----
# @schritt 01.11
###############################################################################
## DISS_2026 -- 02_F
## H1.1: Robustheit der faktoriellen Differenzierung
##
## Zweck
##   1) Empirisch vorgeschlagene Faktorenanzahl bestimmen (Parallelanalyse,
##      Velicer-MAP).
##   2) EFA-Fit von Ein- bis Sechs-Faktoren-Loesungen vergleichen.
##   3) Die Drei-Faktoren-Target-EFA diagnostisch auswerten (Primaerladungen,
##      Kreuzladungen, Faktorkorrelationen, Tucker-Kongruenz).
##   4) Theoriegeleitete Varianten der pragmatischen Operationalisierung
##      vergleichen.
##   5) Die Kernalternative prüfen, bei der das Kompromissitem aus PRG
##      entfernt und in anti-kompromisshafter Richtung POPU zugeordnet wird.
##   6) Den äquivalenten Zuordnungsvergleich für das Vertrauensitem prüfen.
##
## Wichtige Abgrenzung
##   Die Analysen ersetzen keine konfirmatorische Validierung. Sie untersuchen,
##   ob eine Drei-Faktoren-Interpretation unter Zulassung von Kreuzladungen
##   empirisch tragfaehig ist und wie stark sie von PRG1/PRG4 abhaengt.
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(psych)
  library(GPArotation)
  library(here)
})

set.seed(20260807)

###############################################################################
## 0) PFADE UND EINSTELLUNGEN
###############################################################################

PATH_IN <- here(
  "data", "processed", "cses5", "derived",
  "CSES5_20262301_prepared.rds"
)

DIR_OUT <- here(
  "outputs", "reli_vali_DE_v3_CFA_tables_wide",
  "02_F_h1_1_factor_discriminant_robustness"
)

DIR_TABLES <- file.path(DIR_OUT, "tables")
dir.create(DIR_TABLES, recursive = TRUE, showWarnings = FALSE)

PARALLEL_ITERATIONS <- 100L
MAX_FACTORS <- 6L
PRIMARY_CUTOFF <- 0.30

expected_studies <- c("AUT_2017", "DEU_2021", "GRC_2019")

study_labels <- c(
  AUT_2017 = "Österreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

factor_names <- c("EXCL", "POPU", "PRG")

###############################################################################
## 1) ITEMS UND THEORIEGELEITETE VARIANTEN
###############################################################################

all_items_excl <- c(
  "majority_over_minority_rev",
  "minorities_adapt_rev",
  "follow_customs_rev",
  "immig_harm_culture_rev",
  "born_country_rev"
)

all_items_popu <- c(
  "people_make_policy_rev",
  "pol_no_care_rev",
  "pol_for_rich_rev",
  "corruption_widespread_rev",
  "pol_main_problem_rev"
)

all_items_prg <- c(
  "comp_sellout",
  "voting_makes_difference",
  "power_makes_difference",
  "pol_trustworthy_rev"
)

compromise_popu_item <- "comp_anti_compromise_popu"
trust_popu_item <- "pol_untrustworthy_popu"

all_items <- c(all_items_excl, all_items_popu, all_items_prg)

item_meta <- tribble(
  ~item,                         ~item_short, ~expected_factor, ~min_val, ~max_val,
  "majority_over_minority_rev", "EXCL1",    "EXCL",                 1,        5,
  "minorities_adapt_rev",       "EXCL2",    "EXCL",                 1,        5,
  "follow_customs_rev",         "EXCL3",    "EXCL",                 1,        4,
  "immig_harm_culture_rev",     "EXCL4",    "EXCL",                 1,        5,
  "born_country_rev",           "EXCL5",    "EXCL",                 1,        5,
  "people_make_policy_rev",     "POPU1",    "POPU",                 1,        5,
  "pol_no_care_rev",            "POPU2",    "POPU",                 1,        5,
  "pol_for_rich_rev",           "POPU3",    "POPU",                 1,        5,
  "corruption_widespread_rev",  "POPU4",    "POPU",                 1,        4,
  "pol_main_problem_rev",       "POPU5",    "POPU",                 1,        5,
  "comp_sellout",               "PRG1",     "PRG",                  1,        5,
  "voting_makes_difference",    "PRG2",     "PRG",                  1,        5,
  "power_makes_difference",     "PRG3",     "PRG",                  1,        5,
  "pol_trustworthy_rev",        "PRG4",     "PRG",                  1,        5,
  "comp_anti_compromise_popu",  "POPU6",    "POPU",                 1,        5,
  "pol_untrustworthy_popu",     "POPU7",    "POPU",                 1,        5
)

compromise_assignment_variants <- list(
  compromise_in_prg = list(
    label = "Kompromissitem der pragmatischen Perspektive zugeordnet",
    popu_items = all_items_popu,
    prg_items = all_items_prg
  ),
  compromise_in_popu = list(
    label = "Kompromissitem der populistischen Perspektive zugeordnet",
    popu_items = c(all_items_popu, compromise_popu_item),
    prg_items = setdiff(all_items_prg, "comp_sellout")
  )
)

trust_assignment_variants <- list(
  trust_in_prg = list(
    label = "Vertrauensitem der pragmatischen Perspektive zugeordnet",
    popu_items = all_items_popu,
    prg_items = all_items_prg
  ),
  distrust_in_popu = list(
    label = "Invertiertes Vertrauensitem der populistischen Perspektive zugeordnet",
    popu_items = c(all_items_popu, trust_popu_item),
    prg_items = setdiff(all_items_prg, "pol_trustworthy_rev")
  )
)

prg_variants <- list(
  prg_full = list(
    label = "PRG1–PRG4 (vollständige Hauptspezifikation)",
    items = all_items_prg
  ),
  prg_without_compromise = list(
    label = "PRG2–PRG4 (ohne Kompromissitem)",
    items = c(
      "voting_makes_difference",
      "power_makes_difference",
      "pol_trustworthy_rev"
    )
  ),
  prg_without_trust = list(
    label = "PRG1–PRG3 (ohne Vertrauensitem)",
    items = c(
      "comp_sellout",
      "voting_makes_difference",
      "power_makes_difference"
    )
  ),
  prg_core = list(
    label = "PRG2–PRG3 (minimal-pragmatischer Kern)",
    items = c(
      "voting_makes_difference",
      "power_makes_difference"
    )
  )
)

###############################################################################
## 2) DATENPRUEFUNG
###############################################################################

if (!file.exists(PATH_IN)) {
  stop("Input-RDS nicht gefunden: ", PATH_IN, call. = FALSE)
}

CSES5 <- readRDS(PATH_IN)

required_columns <- c("election_study_id", "respondent_id", all_items)
missing_columns <- setdiff(required_columns, names(CSES5))

if (length(missing_columns) > 0) {
  stop(
    "Folgende Variablen fehlen im Input-RDS: ",
    paste(missing_columns, collapse = ", "),
    call. = FALSE
  )
}

missing_studies <- setdiff(
  expected_studies,
  unique(CSES5$election_study_id)
)

if (length(missing_studies) > 0) {
  stop(
    "Folgende Untersuchungsfälle fehlen: ",
    paste(missing_studies, collapse = ", "),
    call. = FALSE
  )
}

CSES5_sub <- CSES5 %>%
  dplyr::filter(.data$election_study_id %in% expected_studies) %>%
  dplyr::mutate(
    ## comp_sellout ist für die Hauptoperationalisierung pragmatisch kodiert.
    ## Für die POPU-Alternative wird die Richtung daher umgekehrt:
    ## Zustimmung zu "Kompromiss = Verrat/Ausverkauf" entspricht hohen Werten.
    comp_anti_compromise_popu = dplyr::if_else(
      is.na(.data$comp_sellout),
      NA_real_,
      6 - as.numeric(.data$comp_sellout)
    ),
    ## Entsprechend wird das pragmatisch kodierte Vertrauensitem für die
    ## POPU-Alternative in Richtung politischen Misstrauens umgepolt.
    pol_untrustworthy_popu = dplyr::if_else(
      is.na(.data$pol_trustworthy_rev),
      NA_real_,
      6 - as.numeric(.data$pol_trustworthy_rev)
    )
  )

###############################################################################
## 3) HILFSFUNKTIONEN
###############################################################################

num_or_na <- function(x, index = 1L) {
  if (is.null(x) || length(x) < index || !is.finite(x[index])) {
    return(NA_real_)
  }
  as.numeric(x[index])
}

scale_midpoint <- function(x, min_val, max_val) {
  midpoint <- (min_val + max_val) / 2
  half_range <- (max_val - min_val) / 2
  (as.numeric(x) - midpoint) / half_range
}

scale_item_frame <- function(dat_items) {
  out <- dat_items

  for (item_i in names(out)) {
    meta_i <- item_meta %>%
      dplyr::filter(.data$item == item_i)

    if (nrow(meta_i) != 1L) {
      stop("Keine eindeutige Skaleninformation für: ", item_i)
    }

    out[[item_i]] <- scale_midpoint(
      out[[item_i]],
      meta_i$min_val,
      meta_i$max_val
    )
  }

  out
}

build_target <- function(item_vars) {
  expected <- item_meta$expected_factor[match(item_vars, item_meta$item)]

  if (anyNA(expected)) {
    stop("Nicht zugeordnete Items in der Target-Matrix.")
  }

  target <- matrix(
    0,
    nrow = length(item_vars),
    ncol = length(factor_names),
    dimnames = list(item_vars, factor_names)
  )

  for (i in seq_along(item_vars)) {
    target[i, match(expected[i], factor_names)] <- 1
  }

  target
}

factor_permutations <- rbind(
  c(1, 2, 3),
  c(1, 3, 2),
  c(2, 1, 3),
  c(2, 3, 1),
  c(3, 1, 2),
  c(3, 2, 1)
)

align_target_solution <- function(loadings_raw, phi_raw, target) {
  loadings_raw <- as.matrix(loadings_raw)
  congruence_raw <- psych::factor.congruence(loadings_raw, target)

  permutation_scores <- apply(
    factor_permutations,
    1,
    function(p) {
      sum(abs(congruence_raw[cbind(p, seq_along(factor_names))]))
    }
  )

  permutation <- factor_permutations[which.max(permutation_scores), ]
  loadings_ordered <- loadings_raw[, permutation, drop = FALSE]
  colnames(loadings_ordered) <- factor_names

  signs <- vapply(
    seq_along(factor_names),
    function(j) {
      target_rows <- which(target[, j] == 1)
      if (mean(loadings_ordered[target_rows, j], na.rm = TRUE) < 0) -1 else 1
    },
    numeric(1)
  )

  loadings_aligned <- sweep(loadings_ordered, 2, signs, `*`)

  if (is.null(phi_raw)) {
    phi_aligned <- diag(length(factor_names))
  } else {
    phi_ordered <- as.matrix(phi_raw)[permutation, permutation, drop = FALSE]
    sign_matrix <- diag(signs)
    phi_aligned <- sign_matrix %*% phi_ordered %*% sign_matrix
  }

  dimnames(phi_aligned) <- list(factor_names, factor_names)

  list(
    loadings = loadings_aligned,
    phi = phi_aligned,
    congruence = diag(
      psych::factor.congruence(loadings_aligned, target)
    ),
    permutation = permutation,
    signs = signs
  )
}

make_correlation_matrix <- function(dat_items, correlation_type) {
  if (correlation_type == "pearson") {
    rho <- stats::cor(dat_items, use = "complete.obs")
  } else if (correlation_type == "polychoric") {
    rho <- suppressWarnings(
      psych::polychoric(
        dat_items,
        global = FALSE,
        progress = FALSE
      )$rho
    )
  } else {
    stop("Unbekannter Korrelationstyp: ", correlation_type)
  }

  min_eigenvalue <- min(eigen(rho, symmetric = TRUE, only.values = TRUE)$values)
  smoothed <- min_eigenvalue <= 1e-8

  if (smoothed) {
    rho <- psych::cor.smooth(rho)
  }

  list(
    rho = rho,
    smoothed = smoothed,
    min_eigenvalue_before_smoothing = min_eigenvalue
  )
}

fit_efa_once <- function(rho, n_obs, n_factors) {
  fit <- tryCatch(
    suppressWarnings(
      psych::fa(
        r = rho,
        nfactors = n_factors,
        n.obs = n_obs,
        rotate = "none",
        fm = "minres",
        warnings = FALSE
      )
    ),
    error = function(e) NULL
  )

  if (is.null(fit)) {
    return(tibble(
      nfactors = n_factors,
      converged = FALSE,
      tli = NA_real_,
      rmsea = NA_real_,
      rmsea_lo = NA_real_,
      rmsea_hi = NA_real_,
      rmsr = NA_real_,
      bic = NA_real_,
      chisq = NA_real_,
      df = NA_real_,
      pvalue = NA_real_
    ))
  }

  tibble(
    nfactors = n_factors,
    converged = TRUE,
    tli = num_or_na(fit$TLI),
    rmsea = num_or_na(fit$RMSEA, 1),
    rmsea_lo = num_or_na(fit$RMSEA, 2),
    rmsea_hi = num_or_na(fit$RMSEA, 3),
    rmsr = num_or_na(fit$rms),
    bic = num_or_na(fit$BIC),
    chisq = num_or_na(fit$STATISTIC),
    df = num_or_na(fit$dof),
    pvalue = num_or_na(fit$PVAL)
  )
}

safe_lavaan_measure <- function(fit, measure) {
  value <- tryCatch(
    lavaan::fitMeasures(fit, measure),
    error = function(e) NA_real_
  )
  num_or_na(value)
}

fit_assignment_cfa <- function(
  dat_items,
  popu_items,
  prg_items
) {
  model_syntax <- paste0(
    "EXCL =~ ", paste(all_items_excl, collapse = " + "), "\n",
    "POPU =~ ", paste(popu_items, collapse = " + "), "\n",
    "PRG =~ ", paste(prg_items, collapse = " + ")
  )

  fit <- tryCatch(
    suppressWarnings(
      lavaan::cfa(
        model = model_syntax,
        data = dat_items,
        estimator = "MLR",
        std.lv = TRUE
      )
    ),
    error = function(e) NULL
  )

  if (is.null(fit)) {
    return(tibble(
      cfa_converged = FALSE,
      cfa_admissible = FALSE,
      cfa_cfi_robust = NA_real_,
      cfa_tli_robust = NA_real_,
      cfa_rmsea_robust = NA_real_,
      cfa_srmr = NA_real_,
      cfa_aic = NA_real_,
      cfa_bic = NA_real_
    ))
  }

  tibble(
    cfa_converged = isTRUE(lavaan::lavInspect(fit, "converged")),
    cfa_admissible = isTRUE(suppressWarnings(
      lavaan::lavInspect(fit, "post.check")
    )),
    cfa_cfi_robust = safe_lavaan_measure(fit, "cfi.robust"),
    cfa_tli_robust = safe_lavaan_measure(fit, "tli.robust"),
    cfa_rmsea_robust = safe_lavaan_measure(fit, "rmsea.robust"),
    cfa_srmr = safe_lavaan_measure(fit, "srmr"),
    cfa_aic = safe_lavaan_measure(fit, "aic"),
    cfa_bic = safe_lavaan_measure(fit, "bic")
  )
}

run_factor_retention <- function(rho, n_obs) {
  parallel <- tryCatch(
    suppressWarnings(
      psych::fa.parallel(
        rho,
        n.obs = n_obs,
        fm = "minres",
        fa = "fa",
        n.iter = PARALLEL_ITERATIONS,
        quant = 0.95,
        plot = FALSE,
        error.bars = FALSE
      )
    ),
    error = function(e) NULL
  )

  vss <- tryCatch(
    suppressWarnings(
      psych::VSS(
        rho,
        n = MAX_FACTORS,
        rotate = "none",
        fm = "minres",
        n.obs = n_obs,
        plot = FALSE
      )
    ),
    error = function(e) NULL
  )

  map_values <- if (is.null(vss)) {
    rep(NA_real_, MAX_FACTORS)
  } else {
    as.numeric(vss$map)
  }

  map_n <- if (all(is.na(map_values))) {
    NA_integer_
  } else {
    which.min(map_values)
  }

  list(
    parallel_n = if (is.null(parallel)) NA_integer_ else as.integer(parallel$nfact),
    map_n = map_n,
    map_values = map_values
  )
}

run_target_efa <- function(rho, n_obs, item_vars) {
  target <- build_target(item_vars)

  unrotated <- suppressWarnings(
    psych::fa(
      r = rho,
      nfactors = 3,
      n.obs = n_obs,
      rotate = "none",
      fm = "minres",
      warnings = FALSE
    )
  )

  rotated <- suppressWarnings(
    GPArotation::GPFoblq(
      A = as.matrix(unrotated$loadings),
      method = "targetQ",
      methodArgs = list(Target = target),
      maxit = 5000
    )
  )

  target_converged <- isTRUE(rotated$convergence)

  aligned <- align_target_solution(
    rotated$loadings,
    rotated$Phi,
    target
  )

  expected <- item_meta$expected_factor[match(item_vars, item_meta$item)]
  short <- item_meta$item_short[match(item_vars, item_meta$item)]

  loadings_tbl <- as_tibble(aligned$loadings) %>%
    dplyr::mutate(
      target_converged = target_converged,
      item = item_vars,
      item_short = short,
      expected_factor = expected,
      .before = 1
    ) %>%
    dplyr::mutate(
      primary_loading = dplyr::case_when(
        .data$expected_factor == "EXCL" ~ .data$EXCL,
        .data$expected_factor == "POPU" ~ .data$POPU,
        .data$expected_factor == "PRG" ~ .data$PRG
      ),
      max_crossloading_abs = purrr::pmap_dbl(
        list(.data$EXCL, .data$POPU, .data$PRG, .data$expected_factor),
        function(EXCL, POPU, PRG, expected_factor) {
          loading_values <- c(EXCL = EXCL, POPU = POPU, PRG = PRG)
          max(abs(loading_values[names(loading_values) != expected_factor]))
        }
      ),
      primary_is_dominant = abs(.data$primary_loading) >= .data$max_crossloading_abs,
      primary_ge_030 = abs(.data$primary_loading) >= PRIMARY_CUTOFF
    )

  if (!target_converged) {
    loadings_tbl <- loadings_tbl %>%
      dplyr::mutate(
        dplyr::across(
          dplyr::all_of(c(
            factor_names,
            "primary_loading",
            "max_crossloading_abs"
          )),
          ~NA_real_
        ),
        primary_is_dominant = NA,
        primary_ge_030 = NA
      )
  }

  diagnostics_tbl <- map_dfr(
    factor_names,
    function(factor_i) {
      items_i <- loadings_tbl %>%
        dplyr::filter(.data$expected_factor == factor_i)

      tibble(
        target_converged = target_converged,
        factor = factor_i,
        n_items = nrow(items_i),
        primary_min = if (target_converged) min(items_i$primary_loading) else NA_real_,
        primary_median = if (target_converged) median(items_i$primary_loading) else NA_real_,
        primary_max = if (target_converged) max(items_i$primary_loading) else NA_real_,
        n_primary_ge_030 = if (target_converged) sum(items_i$primary_ge_030) else NA_integer_,
        n_primary_dominant = if (target_converged) sum(items_i$primary_is_dominant) else NA_integer_,
        n_crossloading_stronger = if (target_converged) sum(!items_i$primary_is_dominant) else NA_integer_,
        max_crossloading_abs = if (target_converged) max(items_i$max_crossloading_abs) else NA_real_,
        mean_crossloading_abs = if (target_converged) mean(items_i$max_crossloading_abs) else NA_real_,
        tucker_congruence = if (target_converged) {
          aligned$congruence[match(factor_i, factor_names)]
        } else {
          NA_real_
        }
      )
    }
  )

  factor_pairs <- tribble(
    ~factor_1, ~factor_2,
    "EXCL", "POPU",
    "EXCL", "PRG",
    "POPU", "PRG"
  )

  phi_tbl <- factor_pairs %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      target_converged = target_converged,
      correlation = if (target_converged) {
        aligned$phi[.data$factor_1, .data$factor_2]
      } else {
        NA_real_
      }
    ) %>%
    dplyr::ungroup()

  list(
    loadings = loadings_tbl,
    diagnostics = diagnostics_tbl,
    phi = phi_tbl,
    target_converged = target_converged,
    fit = fit_efa_once(rho, n_obs, 3)
  )
}

safe_reliability <- function(dat_items) {
  dat_cc <- dat_items %>% tidyr::drop_na()
  n_items <- ncol(dat_cc)
  correlation_matrix <- stats::cor(dat_cc)
  mean_interitem <- mean(correlation_matrix[lower.tri(correlation_matrix)])

  if (n_items == 2L) {
    r_two <- correlation_matrix[1, 2]
    return(tibble(
      n = nrow(dat_cc),
      n_items = n_items,
      alpha = NA_real_,
      omega = NA_real_,
      mean_interitem_correlation = mean_interitem,
      spearman_brown = 2 * r_two / (1 + r_two)
    ))
  }

  alpha_value <- tryCatch(
    suppressWarnings(
      psych::alpha(
        dat_cc,
        check.keys = FALSE,
        warnings = FALSE
      )$total$raw_alpha
    ),
    error = function(e) NA_real_
  )

  omega_value <- tryCatch({
    omega_result <- NULL
    invisible(capture.output(
      omega_result <- suppressMessages(suppressWarnings(
        psych::omega(
          dat_cc,
          nfactors = 1,
          plot = FALSE,
          warnings = FALSE
        )
      ))
    ))
    omega_result$omega.tot
  }, error = function(e) NA_real_)

  tibble(
    n = nrow(dat_cc),
    n_items = n_items,
    alpha = alpha_value,
    omega = omega_value,
    mean_interitem_correlation = mean_interitem,
    spearman_brown = NA_real_
  )
}

run_oblimin_solution <- function(rho, n_obs, item_vars, n_factors) {
  fit <- suppressWarnings(
    psych::fa(
      r = rho,
      nfactors = n_factors,
      n.obs = n_obs,
      rotate = "oblimin",
      fm = "minres",
      warnings = FALSE
    )
  )

  loadings_matrix <- matrix(
    as.numeric(fit$loadings),
    nrow = nrow(fit$loadings),
    ncol = ncol(fit$loadings),
    dimnames = dimnames(fit$loadings)
  )
  factor_labels <- paste0("F", seq_len(n_factors))
  colnames(loadings_matrix) <- factor_labels

  short <- item_meta$item_short[match(item_vars, item_meta$item)]
  expected <- item_meta$expected_factor[match(item_vars, item_meta$item)]

  strongest_index <- max.col(abs(loadings_matrix), ties.method = "first")
  strongest_loading <- loadings_matrix[
    cbind(seq_len(nrow(loadings_matrix)), strongest_index)
  ]

  loadings_wide <- dplyr::bind_cols(
    tibble(
      item = item_vars,
      item_short = short,
      expected_factor = expected,
      strongest_factor = factor_labels[strongest_index],
      strongest_loading = strongest_loading
    ),
    tibble::as_tibble(as.data.frame(loadings_matrix))
  )

  factor_summary <- purrr::map_dfr(
    factor_labels,
    function(factor_i) {
      loading_i <- loadings_matrix[, factor_i]
      salient_order <- order(abs(loading_i), decreasing = TRUE)
      salient_order <- salient_order[abs(loading_i[salient_order]) >= PRIMARY_CUTOFF]

      tibble(
        factor = factor_i,
        ss_loading = sum(loading_i^2),
        n_salient_items = length(salient_order),
        salient_items = if (length(salient_order) == 0L) {
          ""
        } else {
          paste(
            paste0(
              short[salient_order],
              " (",
              sprintf("%+.3f", loading_i[salient_order]),
              ")"
            ),
            collapse = "; "
          )
        }
      )
    }
  )

  list(
    loadings = loadings_wide,
    factor_summary = factor_summary
  )
}

###############################################################################
## 4) ERGEBNISLISTEN
###############################################################################

retention_results <- list()
efa_fit_results <- list()
target_loading_results <- list()
target_diagnostic_results <- list()
target_phi_results <- list()
variant_summary_results <- list()
prg_reliability_results <- list()
score_correlation_results <- list()
compromise_assignment_results <- list()
trust_assignment_results <- list()

###############################################################################
## 5) HAUPTSCHLEIFE
###############################################################################

for (study_i in expected_studies) {
  cat("\n============================================================\n")
  cat("H1.1-Robustheit: ", unname(study_labels[study_i]), "\n", sep = "")
  cat("============================================================\n")

  dat_study <- CSES5_sub %>%
    dplyr::filter(.data$election_study_id == study_i)

  dat_full <- dat_study %>%
    dplyr::select(dplyr::all_of(all_items)) %>%
    tidyr::drop_na()

  cat("Vollständiger 14-Item-Fall: N = ", nrow(dat_full), "\n", sep = "")

  ## 5a) Faktorenretention und vollständige Target-EFA mit zwei
  ##     Korrelationsmatrizen
  for (correlation_type_i in c("pearson", "polychoric")) {
    cat("  Korrelationsbasis: ", correlation_type_i, "\n", sep = "")

    corr_info <- make_correlation_matrix(dat_full, correlation_type_i)
    rho_i <- corr_info$rho

    retention_i <- run_factor_retention(rho_i, nrow(dat_full))

    retention_results[[paste(study_i, correlation_type_i, sep = "__")]] <-
      tibble(
        study = study_i,
        study_label = unname(study_labels[study_i]),
        correlation_type = correlation_type_i,
        n = nrow(dat_full),
        n_items = ncol(dat_full),
        parallel_n = retention_i$parallel_n,
        map_n = retention_i$map_n,
        matrix_smoothed = corr_info$smoothed,
        min_eigenvalue_before_smoothing =
          corr_info$min_eigenvalue_before_smoothing
      )

    efa_fit_results[[paste(study_i, correlation_type_i, sep = "__")]] <-
      map_dfr(
        seq_len(MAX_FACTORS),
        ~fit_efa_once(rho_i, nrow(dat_full), .x)
      ) %>%
      dplyr::mutate(
        study = study_i,
        study_label = unname(study_labels[study_i]),
        analysis_scope = "theoretical_full_14_items",
        prg_variant = "prg_full",
        correlation_type = correlation_type_i,
        n = nrow(dat_full),
        .before = 1
      )

    target_i <- run_target_efa(rho_i, nrow(dat_full), all_items)
    result_key <- paste(study_i, "full", correlation_type_i, sep = "__")

    target_loading_results[[result_key]] <- target_i$loadings %>%
      dplyr::mutate(
        study = study_i,
        study_label = unname(study_labels[study_i]),
        analysis_scope = "theoretical_full_14_items",
        prg_variant = "prg_full",
        correlation_type = correlation_type_i,
        n = nrow(dat_full),
        .before = 1
      )

    target_diagnostic_results[[result_key]] <- target_i$diagnostics %>%
      dplyr::mutate(
        study = study_i,
        study_label = unname(study_labels[study_i]),
        analysis_scope = "theoretical_full_14_items",
        prg_variant = "prg_full",
        correlation_type = correlation_type_i,
        n = nrow(dat_full),
        .before = 1
      )

    target_phi_results[[result_key]] <- target_i$phi %>%
      dplyr::mutate(
        study = study_i,
        study_label = unname(study_labels[study_i]),
        analysis_scope = "theoretical_full_14_items",
        prg_variant = "prg_full",
        correlation_type = correlation_type_i,
        n = nrow(dat_full),
        .before = 1
      )
  }

  ## 5b) Gezielte PRG-Sensitivität auf Pearson-Basis
  for (variant_i in names(prg_variants)) {
    spec_i <- prg_variants[[variant_i]]
    item_vars_i <- c(all_items_excl, all_items_popu, spec_i$items)

    dat_variant_i <- dat_study %>%
      dplyr::select(dplyr::all_of(item_vars_i)) %>%
      tidyr::drop_na()

    rho_variant_i <- stats::cor(dat_variant_i)
    target_variant_i <- run_target_efa(
      rho_variant_i,
      nrow(dat_variant_i),
      item_vars_i
    )

    variant_key <- paste(study_i, variant_i, sep = "__")

    if (variant_i != "prg_full") {
      target_loading_results[[variant_key]] <- target_variant_i$loadings %>%
        dplyr::mutate(
          study = study_i,
          study_label = unname(study_labels[study_i]),
          analysis_scope = "prg_sensitivity",
          prg_variant = variant_i,
          correlation_type = "pearson",
          n = nrow(dat_variant_i),
          .before = 1
        )

      target_diagnostic_results[[variant_key]] <-
        target_variant_i$diagnostics %>%
        dplyr::mutate(
          study = study_i,
          study_label = unname(study_labels[study_i]),
          analysis_scope = "prg_sensitivity",
          prg_variant = variant_i,
          correlation_type = "pearson",
          n = nrow(dat_variant_i),
          .before = 1
        )

      target_phi_results[[variant_key]] <- target_variant_i$phi %>%
        dplyr::mutate(
          study = study_i,
          study_label = unname(study_labels[study_i]),
          analysis_scope = "prg_sensitivity",
          prg_variant = variant_i,
          correlation_type = "pearson",
          n = nrow(dat_variant_i),
          .before = 1
        )
    }

    fit_2_i <- fit_efa_once(rho_variant_i, nrow(dat_variant_i), 2)
    fit_3_i <- fit_efa_once(rho_variant_i, nrow(dat_variant_i), 3)

    prg_diag_i <- target_variant_i$diagnostics %>%
      dplyr::filter(.data$factor == "PRG")

    popu_prg_phi_i <- target_variant_i$phi %>%
      dplyr::filter(.data$factor_1 == "POPU", .data$factor_2 == "PRG") %>%
      dplyr::pull(.data$correlation)

    variant_summary_results[[variant_key]] <- tibble(
      study = study_i,
      study_label = unname(study_labels[study_i]),
      prg_variant = variant_i,
      prg_variant_label = spec_i$label,
      prg_items = paste(
        item_meta$item_short[match(spec_i$items, item_meta$item)],
        collapse = ", "
      ),
      n_prg_items = length(spec_i$items),
      n = nrow(dat_variant_i),
      efa_2f_tli = fit_2_i$tli,
      efa_2f_rmsea = fit_2_i$rmsea,
      efa_2f_rmsr = fit_2_i$rmsr,
      efa_2f_bic = fit_2_i$bic,
      efa_3f_tli = fit_3_i$tli,
      efa_3f_rmsea = fit_3_i$rmsea,
      efa_3f_rmsr = fit_3_i$rmsr,
      efa_3f_bic = fit_3_i$bic,
      delta_bic_2f_minus_3f = fit_2_i$bic - fit_3_i$bic,
      prg_primary_min = prg_diag_i$primary_min,
      prg_primary_median = prg_diag_i$primary_median,
      prg_primary_max = prg_diag_i$primary_max,
      prg_n_primary_ge_030 = prg_diag_i$n_primary_ge_030,
      prg_n_primary_dominant = prg_diag_i$n_primary_dominant,
      prg_n_crossloading_stronger = prg_diag_i$n_crossloading_stronger,
      prg_max_crossloading_abs = prg_diag_i$max_crossloading_abs,
      prg_tucker_congruence = prg_diag_i$tucker_congruence,
      target_converged = target_variant_i$target_converged,
      factor_correlation_popu_prg = popu_prg_phi_i
    )

    prg_reliability_results[[variant_key]] <- safe_reliability(
      dat_study %>% dplyr::select(dplyr::all_of(spec_i$items))
    ) %>%
      dplyr::mutate(
        study = study_i,
        study_label = unname(study_labels[study_i]),
        prg_variant = variant_i,
        prg_variant_label = spec_i$label,
        .before = 1
      )
  }

  ## 5c) Korrelationen der theoriegeleiteten Kompositscores auf einem
  ##     gemeinsamen vollständigen Datensatz
  score_items <- unique(c(all_items_excl, all_items_popu, all_items_prg))
  dat_scores <- dat_study %>%
    dplyr::select(dplyr::all_of(score_items)) %>%
    tidyr::drop_na() %>%
    scale_item_frame()

  excl_score <- rowMeans(dat_scores[, all_items_excl, drop = FALSE])
  popu_score <- rowMeans(dat_scores[, all_items_popu, drop = FALSE])
  prg_full_score <- rowMeans(dat_scores[, all_items_prg, drop = FALSE])

  for (variant_i in names(prg_variants)) {
    spec_i <- prg_variants[[variant_i]]
    prg_variant_score <- rowMeans(
      dat_scores[, spec_i$items, drop = FALSE]
    )

    score_correlation_results[[paste(study_i, variant_i, sep = "__")]] <-
      tibble(
        study = study_i,
        study_label = unname(study_labels[study_i]),
        prg_variant = variant_i,
        prg_variant_label = spec_i$label,
        n = nrow(dat_scores),
        correlation_with_full_prg = stats::cor(
          prg_variant_score,
          prg_full_score
        ),
        correlation_with_popu = stats::cor(
          prg_variant_score,
          popu_score
        ),
        correlation_with_excl = stats::cor(
          prg_variant_score,
          excl_score
        )
      )
  }

  ## 5d) Kernvergleich der Zuordnung des Kompromissitems
  ##
  ## Beide Varianten enthalten dieselbe Information und dieselbe Itemzahl.
  ## Das Kompromissitem wird für die POPU-Variante lediglich umgepolt und
  ## einem anderen Zielfaktor zugeordnet. Der globale EFA-Fit muss deshalb
  ## bis auf numerische Rundungsabweichungen identisch sein. Aussagekräftig
  ## sind hier vor allem Target-Ladungen, Reliabilität und der ergänzende,
  ## restriktive CFA-Vergleich der beiden nicht verschachtelten Modelle.
  for (assignment_i in names(compromise_assignment_variants)) {
    assignment_spec_i <- compromise_assignment_variants[[assignment_i]]
    assignment_items_i <- c(
      all_items_excl,
      assignment_spec_i$popu_items,
      assignment_spec_i$prg_items
    )

    dat_assignment_i <- dat_study %>%
      dplyr::select(dplyr::all_of(assignment_items_i)) %>%
      tidyr::drop_na()

    rho_assignment_i <- stats::cor(dat_assignment_i)
    efa_assignment_i <- fit_efa_once(
      rho_assignment_i,
      nrow(dat_assignment_i),
      3
    )
    target_assignment_i <- run_target_efa(
      rho_assignment_i,
      nrow(dat_assignment_i),
      assignment_items_i
    )

    popu_diag_assignment_i <- target_assignment_i$diagnostics %>%
      dplyr::filter(.data$factor == "POPU")
    prg_diag_assignment_i <- target_assignment_i$diagnostics %>%
      dplyr::filter(.data$factor == "PRG")

    compromise_item_i <- if (assignment_i == "compromise_in_prg") {
      "comp_sellout"
    } else {
      compromise_popu_item
    }

    compromise_loading_i <- target_assignment_i$loadings %>%
      dplyr::filter(.data$item == compromise_item_i)

    scaled_assignment_i <- scale_item_frame(dat_assignment_i)
    popu_reliability_i <- safe_reliability(
      scaled_assignment_i %>%
        dplyr::select(dplyr::all_of(assignment_spec_i$popu_items))
    )
    prg_reliability_i <- safe_reliability(
      scaled_assignment_i %>%
        dplyr::select(dplyr::all_of(assignment_spec_i$prg_items))
    )

    cfa_assignment_i <- fit_assignment_cfa(
      dat_assignment_i,
      assignment_spec_i$popu_items,
      assignment_spec_i$prg_items
    )

    assignment_key <- paste(study_i, assignment_i, sep = "__")
    compromise_assignment_results[[assignment_key]] <- dplyr::bind_cols(
      tibble(
        study = study_i,
        study_label = unname(study_labels[study_i]),
        assignment = assignment_i,
        assignment_label = assignment_spec_i$label,
        n = nrow(dat_assignment_i),
        popu_items = paste(
          item_meta$item_short[
            match(assignment_spec_i$popu_items, item_meta$item)
          ],
          collapse = ", "
        ),
        prg_items = paste(
          item_meta$item_short[
            match(assignment_spec_i$prg_items, item_meta$item)
          ],
          collapse = ", "
        ),
        efa_3f_tli = efa_assignment_i$tli,
        efa_3f_rmsea = efa_assignment_i$rmsea,
        efa_3f_rmsr = efa_assignment_i$rmsr,
        efa_3f_bic = efa_assignment_i$bic,
        target_converged = target_assignment_i$target_converged,
        popu_primary_dominant =
          popu_diag_assignment_i$n_primary_dominant,
        popu_n_items = popu_diag_assignment_i$n_items,
        popu_tucker_congruence =
          popu_diag_assignment_i$tucker_congruence,
        prg_primary_dominant =
          prg_diag_assignment_i$n_primary_dominant,
        prg_n_items = prg_diag_assignment_i$n_items,
        prg_tucker_congruence =
          prg_diag_assignment_i$tucker_congruence,
        compromise_item = compromise_loading_i$item_short,
        compromise_loading_excl = compromise_loading_i$EXCL,
        compromise_loading_popu = compromise_loading_i$POPU,
        compromise_loading_prg = compromise_loading_i$PRG,
        compromise_primary_dominant =
          compromise_loading_i$primary_is_dominant,
        popu_alpha = popu_reliability_i$alpha,
        popu_omega = popu_reliability_i$omega,
        prg_alpha = prg_reliability_i$alpha,
        prg_omega = prg_reliability_i$omega
      ),
      cfa_assignment_i
    )
  }

  ## 5e) Äquivalenter Kernvergleich der Zuordnung des Vertrauensitems
  for (assignment_i in names(trust_assignment_variants)) {
    assignment_spec_i <- trust_assignment_variants[[assignment_i]]
    assignment_items_i <- c(
      all_items_excl,
      assignment_spec_i$popu_items,
      assignment_spec_i$prg_items
    )

    dat_assignment_i <- dat_study %>%
      dplyr::select(dplyr::all_of(assignment_items_i)) %>%
      tidyr::drop_na()

    rho_assignment_i <- stats::cor(dat_assignment_i)
    efa_assignment_i <- fit_efa_once(
      rho_assignment_i,
      nrow(dat_assignment_i),
      3
    )
    target_assignment_i <- run_target_efa(
      rho_assignment_i,
      nrow(dat_assignment_i),
      assignment_items_i
    )

    popu_diag_assignment_i <- target_assignment_i$diagnostics %>%
      dplyr::filter(.data$factor == "POPU")
    prg_diag_assignment_i <- target_assignment_i$diagnostics %>%
      dplyr::filter(.data$factor == "PRG")

    trust_item_i <- if (assignment_i == "trust_in_prg") {
      "pol_trustworthy_rev"
    } else {
      trust_popu_item
    }

    trust_loading_i <- target_assignment_i$loadings %>%
      dplyr::filter(.data$item == trust_item_i)

    scaled_assignment_i <- scale_item_frame(dat_assignment_i)
    popu_reliability_i <- safe_reliability(
      scaled_assignment_i %>%
        dplyr::select(dplyr::all_of(assignment_spec_i$popu_items))
    )
    prg_reliability_i <- safe_reliability(
      scaled_assignment_i %>%
        dplyr::select(dplyr::all_of(assignment_spec_i$prg_items))
    )

    cfa_assignment_i <- fit_assignment_cfa(
      dat_assignment_i,
      assignment_spec_i$popu_items,
      assignment_spec_i$prg_items
    )

    assignment_key <- paste(study_i, assignment_i, sep = "__")
    trust_assignment_results[[assignment_key]] <- dplyr::bind_cols(
      tibble(
        study = study_i,
        study_label = unname(study_labels[study_i]),
        assignment = assignment_i,
        assignment_label = assignment_spec_i$label,
        n = nrow(dat_assignment_i),
        popu_items = paste(
          item_meta$item_short[
            match(assignment_spec_i$popu_items, item_meta$item)
          ],
          collapse = ", "
        ),
        prg_items = paste(
          item_meta$item_short[
            match(assignment_spec_i$prg_items, item_meta$item)
          ],
          collapse = ", "
        ),
        efa_3f_tli = efa_assignment_i$tli,
        efa_3f_rmsea = efa_assignment_i$rmsea,
        efa_3f_rmsr = efa_assignment_i$rmsr,
        efa_3f_bic = efa_assignment_i$bic,
        target_converged = target_assignment_i$target_converged,
        popu_primary_dominant =
          popu_diag_assignment_i$n_primary_dominant,
        popu_n_items = popu_diag_assignment_i$n_items,
        popu_tucker_congruence =
          popu_diag_assignment_i$tucker_congruence,
        prg_primary_dominant =
          prg_diag_assignment_i$n_primary_dominant,
        prg_n_items = prg_diag_assignment_i$n_items,
        prg_tucker_congruence =
          prg_diag_assignment_i$tucker_congruence,
        trust_item = trust_loading_i$item_short,
        trust_loading_excl = trust_loading_i$EXCL,
        trust_loading_popu = trust_loading_i$POPU,
        trust_loading_prg = trust_loading_i$PRG,
        trust_primary_dominant = trust_loading_i$primary_is_dominant,
        popu_alpha = popu_reliability_i$alpha,
        popu_omega = popu_reliability_i$omega,
        prg_alpha = prg_reliability_i$alpha,
        prg_omega = prg_reliability_i$omega
      ),
      cfa_assignment_i
    )
  }
}

###############################################################################
## 6) TABELLEN ZUSAMMENFUEHREN
###############################################################################

retention_tbl <- bind_rows(retention_results)
efa_fit_tbl <- bind_rows(efa_fit_results)
target_loadings_tbl <- bind_rows(target_loading_results)
target_diagnostics_tbl <- bind_rows(target_diagnostic_results)
target_phi_tbl <- bind_rows(target_phi_results)
variant_summary_tbl <- bind_rows(variant_summary_results)
prg_reliability_tbl <- bind_rows(prg_reliability_results)
score_correlations_tbl <- bind_rows(score_correlation_results)
compromise_assignment_tbl <- bind_rows(compromise_assignment_results) %>%
  dplyr::group_by(.data$study) %>%
  dplyr::mutate(
    delta_cfa_aic_vs_compromise_in_prg = .data$cfa_aic -
      .data$cfa_aic[.data$assignment == "compromise_in_prg"][1],
    delta_cfa_bic_vs_compromise_in_prg = .data$cfa_bic -
      .data$cfa_bic[.data$assignment == "compromise_in_prg"][1],
    preferred_by_cfa_bic = .data$cfa_bic == min(.data$cfa_bic, na.rm = TRUE)
  ) %>%
  dplyr::ungroup() %>%
  dplyr::arrange(
    factor(.data$study, levels = expected_studies),
    factor(
      .data$assignment,
      levels = names(compromise_assignment_variants)
    )
  )

trust_assignment_tbl <- bind_rows(trust_assignment_results) %>%
  dplyr::group_by(.data$study) %>%
  dplyr::mutate(
    delta_cfa_aic_vs_trust_in_prg = .data$cfa_aic -
      .data$cfa_aic[.data$assignment == "trust_in_prg"][1],
    delta_cfa_bic_vs_trust_in_prg = .data$cfa_bic -
      .data$cfa_bic[.data$assignment == "trust_in_prg"][1],
    preferred_by_cfa_bic = .data$cfa_bic == min(.data$cfa_bic, na.rm = TRUE)
  ) %>%
  dplyr::ungroup() %>%
  dplyr::arrange(
    factor(.data$study, levels = expected_studies),
    factor(.data$assignment, levels = names(trust_assignment_variants))
  )

build_appendix_assignment_table <- function(
  comparison_tbl,
  baseline_key,
  alternative_key,
  loading_prefix,
  item_label,
  alternative_label
) {
  loading_popu_col <- paste0(loading_prefix, "_loading_popu")
  loading_prg_col <- paste0(loading_prefix, "_loading_prg")
  dominant_col <- paste0(loading_prefix, "_primary_dominant")

  baseline_tbl <- comparison_tbl %>%
    dplyr::filter(.data$assignment == baseline_key) %>%
    dplyr::transmute(
      study = .data$study,
      study_label = .data$study_label,
      loading_popu_baseline = .data[[loading_popu_col]],
      loading_prg_baseline = .data[[loading_prg_col]],
      popu_alpha_baseline = .data$popu_alpha
    )

  alternative_tbl <- comparison_tbl %>%
    dplyr::filter(.data$assignment == alternative_key) %>%
    dplyr::transmute(
      study = .data$study,
      loading_popu_alternative = .data[[loading_popu_col]],
      loading_prg_alternative = .data[[loading_prg_col]],
      alternative_primary_dominant = .data[[dominant_col]],
      popu_alpha_alternative = .data$popu_alpha
    )

  baseline_tbl %>%
    dplyr::left_join(alternative_tbl, by = "study") %>%
    dplyr::mutate(
      item = item_label,
      baseline_operationalisation = "PRG (pragmatisch kodiert)",
      alternative_operationalisation = alternative_label,
      strongest_alternative_loading = dplyr::if_else(
        abs(.data$loading_popu_alternative) >
          abs(.data$loading_prg_alternative),
        "POPU",
        "PRG (negativ)"
      ),
      delta_popu_alpha =
        .data$popu_alpha_alternative - .data$popu_alpha_baseline,
      .after = "study_label"
    ) %>%
    dplyr::select(
      "study",
      "study_label",
      "item",
      "baseline_operationalisation",
      "alternative_operationalisation",
      "loading_popu_baseline",
      "loading_prg_baseline",
      "loading_popu_alternative",
      "loading_prg_alternative",
      "strongest_alternative_loading",
      "alternative_primary_dominant",
      "popu_alpha_baseline",
      "popu_alpha_alternative",
      "delta_popu_alpha"
    )
}

appendix_assignment_loadings_tbl <- dplyr::bind_rows(
  build_appendix_assignment_table(
    compromise_assignment_tbl,
    baseline_key = "compromise_in_prg",
    alternative_key = "compromise_in_popu",
    loading_prefix = "compromise",
    item_label = "Kompromiss / Anti-Kompromiss",
    alternative_label = "POPU (invertiert: Anti-Kompromiss)"
  ),
  build_appendix_assignment_table(
    trust_assignment_tbl,
    baseline_key = "trust_in_prg",
    alternative_key = "distrust_in_popu",
    loading_prefix = "trust",
    item_label = "Vertrauen / politisches Misstrauen",
    alternative_label = "POPU (invertiert: politisches Misstrauen)"
  )
) %>%
  dplyr::arrange(
    factor(.data$study, levels = expected_studies),
    factor(
      .data$item,
      levels = c(
        "Kompromiss / Anti-Kompromiss",
        "Vertrauen / politisches Misstrauen"
      )
    )
  )

preferred_oblimin_loading_results <- list()
preferred_oblimin_summary_results <- list()

for (study_i in expected_studies) {
  dat_full_i <- CSES5_sub %>%
    dplyr::filter(.data$election_study_id == study_i) %>%
    dplyr::select(dplyr::all_of(all_items)) %>%
    tidyr::drop_na()

  rho_i <- stats::cor(dat_full_i)

  parallel_n_i <- retention_tbl %>%
    dplyr::filter(
      .data$study == study_i,
      .data$correlation_type == "pearson"
    ) %>%
    dplyr::pull(.data$parallel_n)

  fit_i <- efa_fit_tbl %>%
    dplyr::filter(
      .data$study == study_i,
      .data$correlation_type == "pearson"
    )

  bic_n_i <- fit_i$nfactors[which.min(fit_i$bic)]
  factors_to_inspect <- sort(unique(c(3L, parallel_n_i, bic_n_i)))

  for (n_factors_i in factors_to_inspect) {
    oblimin_i <- run_oblimin_solution(
      rho_i,
      nrow(dat_full_i),
      all_items,
      n_factors_i
    )

    oblimin_key <- paste(study_i, n_factors_i, sep = "__")

    preferred_oblimin_loading_results[[oblimin_key]] <-
      oblimin_i$loadings %>%
      dplyr::mutate(
        study = study_i,
        study_label = unname(study_labels[study_i]),
        n = nrow(dat_full_i),
        nfactors = n_factors_i,
        selected_by_parallel = n_factors_i == parallel_n_i,
        selected_by_bic = n_factors_i == bic_n_i,
        .before = 1
      )

    preferred_oblimin_summary_results[[oblimin_key]] <-
      oblimin_i$factor_summary %>%
      dplyr::mutate(
        study = study_i,
        study_label = unname(study_labels[study_i]),
        n = nrow(dat_full_i),
        nfactors = n_factors_i,
        selected_by_parallel = n_factors_i == parallel_n_i,
        selected_by_bic = n_factors_i == bic_n_i,
        .before = 1
      )
  }
}

preferred_oblimin_loadings_tbl <- bind_rows(
  preferred_oblimin_loading_results
)

preferred_oblimin_summary_tbl <- bind_rows(
  preferred_oblimin_summary_results
)

compact_summary_tbl <- variant_summary_tbl %>%
  dplyr::left_join(
    prg_reliability_tbl %>%
      dplyr::select(
        "study",
        "prg_variant",
        reliability_n = "n",
        "alpha",
        "omega",
        "mean_interitem_correlation",
        "spearman_brown"
      ),
    by = c("study", "prg_variant")
  ) %>%
  dplyr::left_join(
    score_correlations_tbl %>%
      dplyr::select(
        "study",
        "prg_variant",
        score_correlation_n = "n",
        "correlation_with_full_prg",
        "correlation_with_popu",
        "correlation_with_excl"
      ),
    by = c("study", "prg_variant")
  ) %>%
  dplyr::left_join(
    retention_tbl %>%
      dplyr::filter(.data$correlation_type == "pearson") %>%
      dplyr::select(
        "study",
        "parallel_n",
        "map_n"
      ),
    by = "study"
  ) %>%
  dplyr::arrange(
    factor(.data$study, levels = expected_studies),
    factor(.data$prg_variant, levels = names(prg_variants))
  )

country_overview_tbl <- purrr::map_dfr(
  expected_studies,
  function(study_i) {
    retention_pearson_i <- retention_tbl %>%
      dplyr::filter(
        .data$study == study_i,
        .data$correlation_type == "pearson"
      )

    retention_poly_i <- retention_tbl %>%
      dplyr::filter(
        .data$study == study_i,
        .data$correlation_type == "polychoric"
      )

    fit_pearson_i <- efa_fit_tbl %>%
      dplyr::filter(
        .data$study == study_i,
        .data$correlation_type == "pearson"
      )

    fit_poly_i <- efa_fit_tbl %>%
      dplyr::filter(
        .data$study == study_i,
        .data$correlation_type == "polychoric"
      )

    fit_2_i <- fit_pearson_i %>% dplyr::filter(.data$nfactors == 2)
    fit_3_i <- fit_pearson_i %>% dplyr::filter(.data$nfactors == 3)

    diag_i <- target_diagnostics_tbl %>%
      dplyr::filter(
        .data$study == study_i,
        .data$analysis_scope == "theoretical_full_14_items",
        .data$correlation_type == "pearson"
      )

    phi_i <- target_phi_tbl %>%
      dplyr::filter(
        .data$study == study_i,
        .data$analysis_scope == "theoretical_full_14_items",
        .data$correlation_type == "pearson"
      )

    prg_reliability_i <- prg_reliability_tbl %>%
      dplyr::filter(
        .data$study == study_i,
        .data$prg_variant == "prg_full"
      )

    score_i <- score_correlations_tbl %>%
      dplyr::filter(
        .data$study == study_i,
        .data$prg_variant == "prg_full"
      )

    get_diag <- function(factor_i, column_i) {
      diag_i %>%
        dplyr::filter(.data$factor == factor_i) %>%
        dplyr::pull(dplyr::all_of(column_i))
    }

    tibble(
      study = study_i,
      study_label = unname(study_labels[study_i]),
      n_full = retention_pearson_i$n,
      parallel_n_pearson = retention_pearson_i$parallel_n,
      map_n_pearson = retention_pearson_i$map_n,
      bic_preferred_n_pearson = fit_pearson_i$nfactors[
        which.min(fit_pearson_i$bic)
      ],
      parallel_n_polychoric = retention_poly_i$parallel_n,
      map_n_polychoric = retention_poly_i$map_n,
      bic_preferred_n_polychoric = fit_poly_i$nfactors[
        which.min(fit_poly_i$bic)
      ],
      efa_2f_tli = fit_2_i$tli,
      efa_2f_rmsea = fit_2_i$rmsea,
      efa_2f_rmsr = fit_2_i$rmsr,
      efa_3f_tli = fit_3_i$tli,
      efa_3f_rmsea = fit_3_i$rmsea,
      efa_3f_rmsr = fit_3_i$rmsr,
      delta_bic_2f_minus_3f = fit_2_i$bic - fit_3_i$bic,
      target_converged = all(diag_i$target_converged),
      excl_primary_dominant = get_diag("EXCL", "n_primary_dominant"),
      excl_n_items = get_diag("EXCL", "n_items"),
      popu_primary_dominant = get_diag("POPU", "n_primary_dominant"),
      popu_n_items = get_diag("POPU", "n_items"),
      prg_primary_dominant = get_diag("PRG", "n_primary_dominant"),
      prg_n_items = get_diag("PRG", "n_items"),
      max_abs_target_factor_correlation = max(abs(phi_i$correlation)),
      target_factor_correlation_popu_prg = phi_i %>%
        dplyr::filter(.data$factor_1 == "POPU", .data$factor_2 == "PRG") %>%
        dplyr::pull(.data$correlation),
      prg_alpha = prg_reliability_i$alpha,
      prg_omega = prg_reliability_i$omega,
      composite_correlation_popu_prg = score_i$correlation_with_popu
    )
  }
)

###############################################################################
## 7) EXPORT
###############################################################################

tables_to_write <- list(
  "01_factor_retention.csv" = retention_tbl,
  "02_efa_fit_1_to_6_factors.csv" = efa_fit_tbl,
  "03_target_loadings.csv" = target_loadings_tbl,
  "04_target_factor_diagnostics.csv" = target_diagnostics_tbl,
  "05_target_factor_correlations.csv" = target_phi_tbl,
  "06_prg_variant_efa_diagnostics.csv" = variant_summary_tbl,
  "07_prg_variant_reliability.csv" = prg_reliability_tbl,
  "08_prg_variant_score_correlations.csv" = score_correlations_tbl,
  "09_h1_1_compact_summary.csv" = compact_summary_tbl,
  "10_h1_1_country_overview.csv" = country_overview_tbl,
  "11_preferred_oblimin_loadings.csv" = preferred_oblimin_loadings_tbl,
  "12_preferred_oblimin_factor_summary.csv" = preferred_oblimin_summary_tbl,
  "13_compromise_assignment_comparison.csv" = compromise_assignment_tbl,
  "14_trust_assignment_comparison.csv" = trust_assignment_tbl,
  "15_appendix_ambiguous_item_assignment_loadings.csv" =
    appendix_assignment_loadings_tbl
)

purrr::iwalk(
  tables_to_write,
  function(tbl, file_name) {
    readr::write_csv(tbl, file.path(DIR_TABLES, file_name))
  }
)

method_note <- c(
  "H1.1 Robustheitsanalyse",
  "========================",
  "",
  "Faktorenretention: Horn-Parallelanalyse (95%-Quantil, 100 Iterationen)",
  "und Velicer-MAP auf dem theoretischen 14-Item-Pool.",
  "EFA: MINRES. Target-Rotation: oblique TargetQ.",
  "Die EFA-Fitwerte werden auf unrotierten Lösungen berechnet; Rotation",
  "ändert den Modellfit bei gleicher Faktorenanzahl nicht.",
  "Pearson ist mit der Hauptanalyse konsistent; polychorische Korrelationen",
  "dienen als zusätzliche Sensitivitätsanalyse.",
  "Reliabilität beschreibt interne Konsistenz, nicht diskriminante Validität.",
  "Für die Zwei-Item-Variante PRG2–PRG3 werden Inter-Item-Korrelation und",
  "Spearman-Brown-Koeffizient anstelle von Alpha/Omega ausgewiesen.",
  "Nicht konvergierte Target-Rotationen werden gekennzeichnet; ihre Ladungs-",
  "und Faktorkorrelationsdiagnostik wird nicht interpretiert.",
  "Die offenen Oblimin-Lösungen für drei Faktoren sowie die von Parallel-",
  "analyse und BIC bevorzugten Faktorenanzahlen dienen zur inhaltlichen",
  "Prüfung möglicher zusätzlicher, schmaler Itemfaktoren.",
  "Der Kompromiss-Zuordnungsvergleich hält Information und Itemzahl konstant:",
  "PRG-Zuordnung nutzt comp_sellout; POPU-Zuordnung nutzt die exakt invertierte",
  "Variable comp_anti_compromise_popu und entfernt comp_sellout aus PRG.",
  "Der globale EFA-Fit ist bei dieser bloßen Umpolung und Target-Neuzuordnung",
  "invariant. Unterschiede der Target-Ladungen und Reliabilitäten sind dagegen",
  "inhaltlich relevant. Ergänzend werden zwei restriktive, nicht verschachtelte",
  "Drei-Faktoren-CFAs mit MLR verglichen; kleineres AIC/BIC ist günstiger.",
  "Der Vertrauens-Zuordnungsvergleich folgt derselben Logik: Die alternative",
  "POPU-Zuordnung verwendet das exakt invertierte Misstrauensitem",
  "pol_untrustworthy_popu und entfernt pol_trustworthy_rev aus PRG.",
  "Tabelle 15 verdichtet beide Zuordnungsvergleiche für die spätere",
  "Darstellung im Robustheitsanhang; die Ladungen stammen aus der Target-EFA.",
  "Positive Werte von delta_bic_2f_minus_3f bevorzugen die Drei-Faktoren-EFA."
)

writeLines(
  method_note,
  file.path(DIR_TABLES, "README_method_note.txt"),
  useBytes = TRUE
)

cat("\n============================================================\n")
cat("H1.1-Robustheitsanalyse abgeschlossen.\n")
cat("Tabellen: ", DIR_TABLES, "\n", sep = "")
cat("============================================================\n")
# @ende

})
