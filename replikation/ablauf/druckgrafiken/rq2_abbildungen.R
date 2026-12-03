# Gemeinsame Druckabbildungen für die LPA-Diagnostik. Die Länderbezeichnungen
# und die Druckschriftgrößen entsprechen den übrigen Vergleichsabbildungen.
rq2_ergebnisse <- function(verzeichnis, datei) {
  readr::read_csv(
    here::here("outputs", "tables", "tidylpa_scaled_midpoint", verzeichnis, datei),
    show_col_types = FALSE, progress = FALSE
  )
}

rq2_modelle <- c(
  M1 = "Gleiche Varianzen / Keine Kovarianzen",
  M2 = "Freie Varianzen / Keine Kovarianzen",
  M3 = "Gleiche Varianzen / Gleiche Kovarianzen",
  M6 = "Freie Varianzen / Freie Kovarianzen"
)
rq2_modellfarben <- c(M1 = "#2166AC", M2 = "#D6604D", M3 = "#4DAC26", M6 = "#8B008B")

rq2_modellvergleich <- function() {
  # Die länderspezifischen CSVs enthalten die ungerundeten Schätzwerte.
  dat <- purrr::map_dfr(names(rq1_studien), function(studie) {
    rq2_ergebnisse("fit", paste0("fit_indices_", studie, ".csv"))
  })
  dat$Land <- rq1_land(dat$study)
  dat$Modell <- factor(dat$variance_structure, levels = rq2_modelle, labels = names(rq2_modelle))
  stopifnot(!anyNA(dat[c("Land", "Modell")]))
  dat$gewaehlt <- with(dat, (study == "AUT_2017" & Modell == "M3" & Classes == 4) |
                            (study %in% c("GRC_2019", "DEU_2021") & Modell == "M2" & Classes == 3))
  lang <- tidyr::pivot_longer(dat, cols = c("BIC", "AIC", "SABIC", "Entropy"),
                              names_to = "Kennwert", values_to = "Wert", values_drop_na = TRUE)
  lang$Kennwert <- factor(lang$Kennwert, levels = c("BIC", "AIC", "SABIC", "Entropy"),
                          labels = c("BIC", "AIC", "SABIC", "Entropie"))
  labels <- c("M1   Gleiche Varianzen,\n       keine Kovarianzen",
              "M2   Freie Varianzen,\n       keine Kovarianzen",
              "M3   Gleiche Varianzen,\n       gleiche Kovarianzen",
              "M6   Freie Varianzen,\n       freie Kovarianzen")
  ggplot2::ggplot(lang, ggplot2::aes(Classes, Wert, colour = Modell, linetype = Modell)) +
    ggplot2::geom_line(linewidth = 0.6) +
    ggplot2::geom_point(size = 1.45) +
    ggplot2::geom_point(data = lang[lang$gewaehlt, ], shape = 1, size = 3.4,
                        stroke = 0.65, colour = "black", show.legend = FALSE) +
    ggh4x::facet_nested_wrap(
      ggplot2::vars(Kennwert, Land), ncol = 3, scales = "free_y",
      strip = ggh4x::strip_nested(
        by_layer_x = TRUE,
        text_x = list(ggplot2::element_text(face = "bold"), ggplot2::element_text()),
        background_x = list(ggplot2::element_rect(fill = "grey91", colour = NA),
                            ggplot2::element_blank())
      )
    ) +
    ggh4x::facetted_pos_scales(y = list(
      Kennwert == "Entropie" ~ ggplot2::scale_y_continuous(
        limits = c(0.25, 1), breaks = c(0.25, 0.5, 0.75, 1),
        labels = scales::label_number(accuracy = 0.01, decimal.mark = ",")
      )
    )) +
    ggplot2::scale_y_continuous(breaks = scales::breaks_pretty(n = 4),
                                labels = scales::label_number(accuracy = 1, big.mark = ".", decimal.mark = ",")) +
    ggplot2::scale_x_continuous(breaks = 1:5) +
    ggplot2::scale_colour_manual(values = rq2_modellfarben, labels = labels) +
    ggplot2::scale_linetype_manual(values = c("solid", "longdash", "dotdash", "dotted"), labels = labels) +
    ggplot2::guides(colour = ggplot2::guide_legend(nrow = 2, byrow = TRUE),
                    linetype = ggplot2::guide_legend(nrow = 2, byrow = TRUE)) +
    ggplot2::labs(x = "Anzahl der Profile (G)", y = NULL) +
    rq1_plot_theme() +
    ggplot2::theme(panel.spacing.x = grid::unit(2, "mm"),
                   panel.spacing.y = grid::unit(3, "mm"),
                   legend.key.width = grid::unit(9, "mm"))
}

rq2_stabilitaetsgrafik <- function(dat, gruppe, farben) {
  # Punkte nur quer zur Wertachse versetzen. Auch bei vielen identischen
  # Lösungen bleiben ARI und Distanz jedes Laufs exakt ablesbar.
  dat$Gruppe <- gruppe
  dat$Pruefung <- factor(dat$scenario, levels = c("seed_only", "jitter"),
                         labels = c("Unterschiedliche Startwerte (Seed-Prüfung)",
                                    "Leicht veränderte Skalenwerte (Jitter-Prüfung)"))
  stopifnot(!anyNA(dat[c("Pruefung", "Gruppe", "ARI", "mean_class_distance")]))
  lang <- tidyr::pivot_longer(dat, cols = c("ARI", "mean_class_distance"),
                              names_to = "Kennwert", values_to = "Wert")
  lang$Kennwert <- factor(lang$Kennwert, levels = c("ARI", "mean_class_distance"),
                          labels = c("Adjusted Rand Index", "Mittlere Distanz der Profilmittelwerte"))
  max_distanz <- max(pretty(c(0, dat$mean_class_distance), n = 4))
  kennwert_labels <- scales::label_number(decimal.mark = ",", accuracy = 0.1)
  ggplot2::ggplot(lang, ggplot2::aes(Wert, Gruppe, colour = Gruppe)) +
    ggplot2::geom_point(position = ggplot2::position_jitter(width = 0, height = 0.13, seed = 42),
                        size = 1.4, alpha = 0.48) +
    ggplot2::geom_boxplot(orientation = "y", width = 0.42, outlier.shape = NA,
                          fill = NA, linewidth = 0.52) +
    ggh4x::facet_nested_wrap(
      ggplot2::vars(Pruefung, Kennwert), ncol = 2, scales = "free_x",
      strip = ggh4x::strip_nested(
        by_layer_x = TRUE,
        text_x = list(ggplot2::element_text(face = "bold"), ggplot2::element_text()),
        background_x = list(ggplot2::element_rect(fill = "grey91", colour = NA),
                            ggplot2::element_blank())
      )
    ) +
    ggh4x::facetted_pos_scales(x = list(
      Kennwert == "Adjusted Rand Index" ~ ggplot2::scale_x_continuous(
        limits = c(0, 1), breaks = seq(0, 1, 0.2), labels = kennwert_labels),
      Kennwert == "Mittlere Distanz der Profilmittelwerte" ~ ggplot2::scale_x_continuous(
        limits = c(0, max_distanz), n.breaks = 5, labels = kennwert_labels)
    )) +
    ggplot2::scale_colour_manual(values = farben, guide = "none") +
    ggplot2::labs(x = NULL, y = NULL) +
    rq1_plot_theme() +
    ggplot2::theme(panel.spacing.x = grid::unit(3, "mm"),
                   panel.spacing.y = grid::unit(5, "mm"),
                   strip.text = ggplot2::element_text(size = 9),
                   axis.text.y = ggplot2::element_text(size = 9))
}

rq2_kandidatenstabilitaet <- function() {
  dat <- rq2_ergebnisse("deu_solution_diagnostics", "deu_candidate_stability_runs.csv")
  dat <- dat[dat$converged, ]
  ids <- unique(dat[order(dat$classes_total, dat$model), "candidate_id", drop = TRUE])
  labels <- gsub("_", "/", ids)
  labels[ids == "M2_G3"] <- "M2/G3 (gewählt)"
  gruppe <- factor(dat$candidate_id, levels = rev(ids), labels = rev(labels))
  farben <- stats::setNames(unname(rq2_modellfarben[sub("_.*", "", ids)]), labels)
  rq2_stabilitaetsgrafik(dat, gruppe, farben)
}

rq2_stabilitaet <- function() {
  dat <- rq2_ergebnisse("stability", "lpa_stability_runs.csv")
  dat <- dat[dat$converged, ]
  kombi <- unique(dat[c("study", "model", "classes_total")])
  kombi <- kombi[match(names(rq1_studien), kombi$study), ]
  labels <- sprintf("%s\nM%s/G%s", rq1_studien[kombi$study], kombi$model, kombi$classes_total)
  gruppe <- factor(dat$study, levels = rev(kombi$study), labels = rev(labels))
  farben <- stats::setNames(unname(rq1_landfarben[rq1_studien[kombi$study]]), labels)
  rq2_stabilitaetsgrafik(dat, gruppe, farben)
}
