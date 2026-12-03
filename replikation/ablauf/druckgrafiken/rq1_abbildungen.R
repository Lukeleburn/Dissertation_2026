# Gemeinsame Druckabbildungen für den RQ1-Anhang.
# Die Funktionen lesen die bereits vorliegenden Daten und liefern je einen Plot.
library(ggplot2)

rq1_studien <- c(AUT_2017 = "Österreich (2017)", GRC_2019 = "Griechenland (2019)",
                 DEU_2021 = "Deutschland (2021)")
rq1_land <- function(studie) factor(studie, levels = names(rq1_studien), labels = rq1_studien)
# Länderfarben der V-Dem-Abbildungen in Kapitel 4.
rq1_landfarben <- c("Österreich (2017)" = "#ED2939", "Griechenland (2019)" = "#0066CC",
                    "Deutschland (2021)" = "#000000")
rq1_datentabellen <- function(...) {
  here::here("outputs", "reli_vali_DE_v3_CFA_tables_wide", ...)
}

rq1_plot_theme <- function() {
  theme_minimal(base_size = 10) +
    theme(
      text = element_text(colour = "grey12"),
      axis.text = element_text(size = 8.4, colour = "grey22"),
      axis.title = element_text(size = 10),
      panel.grid.major = element_line(colour = "grey88", linewidth = 0.28),
      panel.grid.minor = element_blank(),
      strip.text = element_text(size = 9, colour = "grey12"),
      legend.position = "bottom", legend.title = element_blank(),
      legend.text = element_text(size = 9),
      legend.key.width = grid::unit(7, "mm"),
      plot.margin = margin(2, 3, 2, 3)
    )
}

rq1_item_histogramme <- function() {
  # Gleiche Indikatoren, Polung und Kurztexte wie im Länderexport in Analyse 01_B.
  # Die Spalten folgen den drei Perspektiven, die Zeilen der Itemfolge in Kapitel 7.
  items <- tibble::tribble(
    ~var, ~titel, ~stufen,
    "majority_over_minority_rev", "Mehrheitswille vor\nMinderheitenrechten", 5,
    "people_make_policy_rev", "Das Volk soll\nPolitik bestimmen", 5,
    "comp_sellout", "Kompromisse sind\nkein Prinzipienverrat", 5,
    "minorities_adapt_rev", "Minderheiten sollen\nsich anpassen", 5,
    "pol_no_care_rev", "Politiker kümmern sich\nnicht um die Menschen", 5,
    "power_makes_difference", "Es zählt,\nwer regiert", 5,
    "follow_customs_rev", "Für Zugehörigkeit zählt,\nBräuche zu befolgen", 4,
    "pol_for_rich_rev", "Politik nur für Reiche\nund Mächtige", 5,
    "voting_makes_difference", "Es zählt,\nwen man wählt", 5,
    "immig_harm_culture_rev", "Zuwanderung\nschadet der Kultur", 5,
    "corruption_widespread_rev", "Politische Korruption\nist weit verbreitet", 4,
    "pol_trustworthy_rev", "Die meisten Politiker\nsind vertrauenswürdig", 5,
    "born_country_rev", "Geburt im Land zählt\nfür die Zugehörigkeit", 4,
    "pol_main_problem_rev", "Politiker sind\ndas Hauptproblem", 5
  )
  befragte <- readRDS(here::here("data", "processed", "cses5", "derived",
                                 "CSES5_20262301_prepared.rds"))
  befragte <- befragte[befragte$election_study_id %in% names(rq1_studien), ]
  land <- rq1_land(befragte$election_study_id)
  # table() erhält auch unbelegte Kategorien als Nullhäufigkeiten.
  haeufigkeiten <- lapply(seq_len(nrow(items)), function(i) {
    x <- as.integer(as.character(befragte[[items$var[i]]]))
    stufen <- seq_len(items$stufen[i])
    stopifnot(all(is.na(x) | x %in% stufen))
    antwort <- factor(ifelse(is.na(x), "k. A.", x), levels = c(stufen, "k. A."))
    as.data.frame(table(antwort, land), responseName = "n")
  })
  ticks <- pretty(c(0, max(vapply(haeufigkeiten, function(d) max(d$n), integer(1)))), n = 3)

  kopf <- function(titel) {
    grid::grobTree(
      grid::rectGrob(gp = grid::gpar(fill = "grey92", col = NA)),
      grid::textGrob(titel, gp = grid::gpar(fontface = "bold", fontsize = 9.4))
    )
  }
  titel <- lapply(c("Exklusionistisch", "Populistisch", "Pragmatisch"), kopf)
  panels <- lapply(seq_len(nrow(items)), function(i) {
    p <- ggplot(haeufigkeiten[[i]], aes(antwort, n, fill = land)) +
      geom_col(position = position_dodge(width = 0.88), width = 0.82) +
      scale_fill_manual(values = rq1_landfarben) +
      scale_y_continuous(breaks = ticks, limits = range(ticks),
                         expand = expansion(mult = c(0, 0.01))) +
      scale_x_discrete(expand = expansion(add = 0.48)) +
      labs(title = items$titel[i], x = NULL, y = NULL) +
      rq1_plot_theme() +
      theme(
        plot.title = element_text(size = 8.9, lineheight = 1.03, hjust = 0.5,
                                  margin = margin(b = 3)),
        axis.text.x = element_text(size = 8),
        axis.text.y = element_text(size = 7.8),
        panel.grid.major.x = element_blank(),
        plot.margin = margin(2, 2, 3, 2)
      )
    if ((i - 1) %% 3 != 0) p <- p + theme(axis.text.y = element_blank())
    p
  })
  # Gemeinsame Achsenerklärung und eine einzige Länderlegende für alle 14 Felder.
  legende <- cowplot::get_plot_component(panels[[1]], "guide-box-bottom")
  panels <- lapply(panels, function(p) p + theme(legend.position = "none"))
  raster <- cowplot::plot_grid(plotlist = c(titel, panels, list(NULL)), ncol = 3,
                               rel_heights = c(0.24, rep(1, 5)))
  achsen <- grid::textGrob("Anzahl der Befragten nach Antwortwert", x = 0,
                           hjust = 0, gp = grid::gpar(fontsize = 9.6))
  cowplot::plot_grid(achsen, raster, legende, ncol = 1,
                     rel_heights = c(0.036, 0.906, 0.058))
}

rq1_transformationsvergleich <- function() {
  dat <- readr::read_csv(rq1_datentabellen("02_C_score_transformations", "tables",
                                          "score_transformations_variants_long.csv"),
                         show_col_types = FALSE, progress = FALSE)
  dat$land <- rq1_land(dat$study)
  dat$konstrukt <- factor(dat$construct_label,
    levels = c("Exklusionistische Demokratie", "Anti-elitistische Demokratie",
               "Minimal-pragmatische Demokratie", "Populistische Demokratie",
               "Pragmatische Demokratie"),
    labels = c("Exklusionistisch", "Anti-elitär", "Minimal-pragmatisch",
               "Populistisch", "Pragmatisch")
  )
  dat$variante <- factor(dat$score_type,
    levels = c("Rohindex", "Rohindex z-standardisiert",
               "Skalenmittige Hauptoperationalisierung [-1, +1]", "EFA-Faktorwert"),
    labels = c("Rohindex", "Rohindex (z-standardisiert)", "Skalenmittiger Index", "EFA-Faktorwert")
  )
  stopifnot(!anyNA(dat[c("land", "konstrukt", "variante")]))
  # Innerhalb eines Landes haben die drei Perspektiven dieselbe y-Achse.
  # Die besonders hohe Spitze der österreichischen pragmatischen Skala
  # bestimmt so nicht auch die Darstellung der anderen beiden Länder.
  panels <- lapply(split(dat, dat$land), function(fall) {
    ggplot(fall, aes(value, colour = variante, linetype = variante)) +
      geom_vline(xintercept = 0, colour = "grey70", linewidth = 0.35) +
      geom_density(linewidth = 0.57, key_glyph = "path", na.rm = TRUE) +
      ggh4x::facet_nested_wrap(
        vars(land, konstrukt), ncol = 3, scales = "free_x",
        strip = ggh4x::strip_nested(
          by_layer_x = TRUE,
          background_x = list(element_rect(fill = "grey92", colour = NA), element_blank()),
          text_x = list(element_text(face = "bold"), element_text(face = "plain"))
        )
      ) +
      scale_colour_manual(values = c("#243843", "#905A24", "#196F70", "#71587D")) +
      scale_linetype_manual(values = c("solid", "longdash", "dotdash", "dotted")) +
      scale_x_continuous(breaks = seq(-4, 6, by = 2)) +
      scale_y_continuous(labels = scales::label_number(decimal.mark = ","),
                         expand = expansion(mult = c(0, 0.04))) +
      guides(colour = guide_legend(nrow = 2, byrow = TRUE),
             linetype = guide_legend(nrow = 2, byrow = TRUE)) +
      labs(x = NULL, y = "Dichte") + rq1_plot_theme() +
      theme(panel.spacing = grid::unit(2.4, "mm"), legend.key.width = grid::unit(12, "mm"))
  })
  legende <- cowplot::get_plot_component(panels[[1]], "guide-box-bottom")
  panels <- lapply(panels, function(p) p + theme(legend.position = "none"))
  panels[[length(panels)]] <- panels[[length(panels)]] + labs(x = "Skalenwert")
  cowplot::plot_grid(plotlist = c(panels, list(legende)), ncol = 1,
                     rel_heights = c(1, 1, 1.08, 0.24))
}

rq1_skalenverteilungen <- function() {
  # AT folgt 02_B, GR/DE folgen den skalenmittigen Ausgangsdaten von 02_C.
  # Beide Dateien enthalten die zentral gespeicherten itemweise transformierten Indizes.
  vergleich <- readr::read_csv(rq1_datentabellen("02_C_score_transformations", "tables",
                                                 "score_transformations_long.csv"),
                               show_col_types = FALSE, progress = FALSE)
  h12 <- readr::read_csv(rq1_datentabellen("02_B_robustness_h1", "h1_2_empirical_relevance",
                                           "tables", "h1_2_scaled_midpoint_scores_long.csv"),
                         show_col_types = FALSE, progress = FALSE)
  spalten <- c("study", "construct_key", "scaled_midpoint")
  dat <- rbind(vergleich[vergleich$study == "AUT_2017", spalten],
               h12[h12$study %in% c("GRC_2019", "DEU_2021"), spalten])
  dat$land <- rq1_land(dat$study)
  dat$perspektive <- factor(dat$construct_key, levels = c("EXCL", "POPU", "PRG"),
                            labels = c("Exklusionistische Perspektive", "Populistische Perspektive",
                                       "Pragmatische Perspektive"))
  ggplot(dat, aes(scaled_midpoint, colour = land, linetype = land)) +
    geom_vline(xintercept = 0, colour = "grey60", linewidth = 0.4) +
    geom_density(linewidth = 0.75, key_glyph = "path", na.rm = TRUE) +
    facet_wrap(vars(perspektive), ncol = 1, axes = "all_x", axis.labels = "all_x") +
    scale_colour_manual(values = c("#254454", "#4E7869", "#A36C2F")) +
    scale_linetype_manual(values = c("solid", "longdash", "dotdash")) +
    scale_x_continuous(limits = c(-1, 1), breaks = seq(-1, 1, 0.5),
                       labels = scales::label_number(accuracy = 0.1, decimal.mark = ","),
                       expand = expansion(mult = c(0.02, 0.02))) +
    scale_y_continuous(labels = scales::label_number(decimal.mark = ","),
                       expand = expansion(mult = c(0, 0.04))) +
    labs(x = "Skalenmittiger Index", y = "Dichte") + rq1_plot_theme() +
    theme(strip.background = element_rect(fill = "grey92", colour = NA),
          strip.text = element_text(size = 10, face = "bold", margin = margin(5, 0, 5, 0)),
          panel.spacing = grid::unit(3, "mm"), legend.key.width = grid::unit(12, "mm"))
}
