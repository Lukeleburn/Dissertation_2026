# Zusaetzliche balancierte Veraenderungsplots fuer populistische und radikale
# Parteien. Wird nach _mainstream_family_panel.R vom Hauptskript geladen.
# Populisten: drei PopuList-Kategorien 2018; nichtpopulistische Radikale:
# Links/rechts nach POPPA-Parteifamilie 2018. Keine wechselnden Gruppenzuordnungen.
# Die zentrale Projektzuordnung fuer SYRIZA ist bereits in poppa_crosswalk enthalten.

radical_populist_levels <- c(
  "Populistisch-radikal links", "Populistisch-radikal rechts", "Nur populistisch",
  "Radikal links, nicht populistisch", "Radikal rechts, nicht populistisch"
)
radical_populist_colors <- setNames(
  c("#7A5195", "#C43C39", "#5B4540", "#4575B4", "#CC9A45"),
  radical_populist_levels
)
radical_populist_legend_labels <- setNames(c(
  "Populistisch-\nradikal links", "Populistisch-\nradikal rechts", "Populistisch",
  "Radikal links", "Radikal rechts"
), radical_populist_levels)

build_radical_populist_panel <- function() {
  baseline <- poppa_crosswalk |>
    filter(wave_year == 2018L, populist_core | radical_family) |>
    transmute(
      country_short, poppa_id, party_short_2018 = party_short,
      populist_core_2018 = populist_core, family_2018 = family_label,
      populist_class_2018 = populist_class,
      farleft_core_2018 = farleft_core, farright_core_2018 = farright_core,
      panel_group = case_when(
        populist_core ~ as.character(populist_class),
        !populist_core & family_label == "Radical Left" ~ radical_populist_levels[[4]],
        !populist_core & family_label == "Radical Right" ~ radical_populist_levels[[5]],
        TRUE ~ NA_character_
      ),
      panel_group = factor(panel_group, levels = radical_populist_levels),
      lr_assignment = if_else(populist_core, "PopuList-Dreiteilung 2018", "POPPA-Parteifamilie 2018")
    )
  stopifnot(!anyNA(baseline$panel_group),
            !anyDuplicated(baseline[c("country_short", "poppa_id")]))
  values <- poppa_crosswalk |>
    semi_join(baseline, by = c("country_short", "poppa_id")) |>
    mutate(immigration_scepticism = 10 - immigration) |>
    select(country_short, poppa_id, wave_year, all_of(names(family_dimension_labels))) |>
    pivot_longer(cols = all_of(names(family_dimension_labels)), names_to = "dimension", values_to = "score") |>
    pivot_wider(names_from = wave_year, values_from = score, names_prefix = "score_") |>
    left_join(baseline, by = c("country_short", "poppa_id")) |>
    mutate(
      observed_2023 = paste(country_short, poppa_id) %in%
        with(filter(poppa_crosswalk, wave_year == 2023L), paste(country_short, poppa_id)),
      complete_pair = is.finite(score_2018) & is.finite(score_2023),
      context_dimension_label = factor(recode(dimension, !!!family_dimension_labels),
                                       levels = unname(family_dimension_labels))
    )
  paired <- values |>
    filter(complete_pair) |>
    mutate(change = score_2023 - score_2018)
  # Alle verfuegbaren Parteien der drei Untersuchungsfaelle in dieser Teilmenge.
  # Es werden keine 2023 neu hinzugekommenen Fallparteien nachtraeglich aufgenommen.
  labels <- paired |>
    filter(country_short %in% c("AUT", "DEU", "GRC")) |>
    mutate(party_label = paste0(country_short, ": ", party_short_2018))
  shares <- paired |>
    group_by(context_dimension_label) |>
    summarise(
      n = n(), pct_increase = 100 * mean(change > family_numeric_tolerance),
      pct_unchanged = 100 * mean(abs(change) <= family_numeric_tolerance),
      pct_decrease = 100 * mean(change < -family_numeric_tolerance), .groups = "drop"
    ) |>
    mutate(share_label = sprintf("n = %d\n+: %.0f%%  |  =: %.0f%%  |  −: %.0f%%",
                                n, pct_increase, pct_unchanged, pct_decrease))
  summary <- paired |>
    group_by(panel_group, dimension, context_dimension_label) |>
    summarise(
      n_parties = n(), n_countries = n_distinct(country_short),
      mean_2018 = mean(score_2018), mean_2023 = mean(score_2023),
      mean_change = mean(change), median_change = median(change),
      n_increase = sum(change > family_numeric_tolerance),
      n_unchanged = sum(abs(change) <= family_numeric_tolerance),
      n_decrease = sum(change < -family_numeric_tolerance), .groups = "drop"
    )
  list(baseline = baseline, eligibility = values, paired = paired, labels = labels,
       change_shares = shares, summary = summary)
}

make_radical_populist_change_plot <- function(
    dimensions = c("nativism", "immigration_scepticism")) {
  stopifnot(length(dimensions) %in% 1:2, !anyDuplicated(dimensions),
            all(dimensions %in% names(family_dimension_labels)))
  single <- length(dimensions) == 1L
  d <- radical_populist_results$paired |> filter(dimension %in% dimensions)
  d$context_dimension_label <- factor(d$context_dimension_label,
    levels = unname(family_dimension_labels[dimensions]))
  labels <- radical_populist_results$labels |> filter(dimension %in% dimensions)
  labels$context_dimension_label <- factor(labels$context_dimension_label,
    levels = unname(family_dimension_labels[dimensions]))
  stats <- radical_populist_results$change_shares |>
    filter(context_dimension_label %in% family_dimension_labels[dimensions])
  stats$context_dimension_label <- factor(stats$context_dimension_label,
    levels = unname(family_dimension_labels[dimensions]))
  caption <- c(
    party_classification_caption,
    "Populisten: PopuList-Dreiteilung; nichtpopulistische Radikale: POPPA-Parteifamilie. Stand jeweils 2018.",
    "Diagonale: unverändert (=); oberhalb Zunahme (+), unterhalb Abnahme (−).",
    if ("immigration_scepticism" %in% dimensions) "Einwanderungsskepsis = 10 − immigration; höhere Werte bedeuten stärkere Skepsis.",
    if ("laworder" %in% dimensions) "Hohe Werte: Vorrang von Law-and-Order gegenüber Bürgerrechten."
  )
  p <- ggplot(d, aes(score_2018, score_2023, color = panel_group)) +
    geom_abline(slope = 1, intercept = 0, linewidth = 0.55, color = "grey30") +
    geom_point(size = if (single) 2.1 else 1.8, alpha = 0.7) +
    geom_point(data = labels, shape = 21, fill = "white", size = if (single) 3.2 else 2.8,
               stroke = 0.65, show.legend = FALSE) +
    mainstream_label_layer(labels, "score_2018", label_size_pt = if (single) 6 else 5.2) +
    geom_text(data = stats, aes(x = 0.05, y = 11.1, label = share_label),
               inherit.aes = FALSE, hjust = 0, lineheight = 1.05, color = "grey15", size = 2.7) +
    scale_color_manual(values = radical_populist_colors, labels = radical_populist_legend_labels,
                        drop = TRUE) +
    scale_x_continuous(breaks = seq(0, 10, 2), expand = expansion(mult = 0)) +
    scale_y_continuous(breaks = seq(0, 10, 2), expand = expansion(mult = 0)) +
    coord_fixed(ratio = 1, xlim = c(-0.35, 10.35), ylim = c(-0.55, 12)) +
    guides(color = guide_legend(ncol = 3, byrow = TRUE)) +
    theme_party_populism() +
    theme(legend.spacing.x = grid::unit(3, "pt"), legend.key.height = grid::unit(3, "mm")) +
    labs(
      title = if (single) paste0(family_dimension_titles[[dimensions]], ": populistische und radikale Parteien")
        else "Nativismus und Einwanderungsskepsis: populistische und radikale Parteien",
      subtitle = "POPPA-Parteienpanel 2018–2023; ungewichtet, Gruppen von 2018",
      x = if (single) paste0(family_dimension_titles[[dimensions]], " 2018 [0–10]") else "Merkmalswert 2018 [0–10]",
      y = if (single) paste0(family_dimension_titles[[dimensions]], " 2023 [0–10]") else "Merkmalswert 2023 [0–10]",
      color = NULL, caption = diss_wrap_caption(caption, width = 118)
    )
  if (single) p else p + facet_wrap(~context_dimension_label, nrow = 1)
}

radical_populist_table_exports <- function() {
  list(
    `47_radical_populist_unweighted_changes.csv` = radical_populist_results$summary,
    `48_radical_populist_change_shares.csv` = radical_populist_results$change_shares,
    `49_radical_populist_panel_eligibility.csv` = radical_populist_results$eligibility
  )
}

save_radical_populist_plots <- function() {
  for (dimension in names(family_dimension_labels)) {
    save_analysis_plot(make_radical_populist_change_plot(dimension),
      paste0("22_poppa_radical_populist_position_changes_", dimension, ".png"), height_mm = 190)
  }
  save_analysis_plot(make_radical_populist_change_plot(),
    "22b_poppa_radical_populist_nativism_immigration_scepticism.png", height_mm = 140)
}
