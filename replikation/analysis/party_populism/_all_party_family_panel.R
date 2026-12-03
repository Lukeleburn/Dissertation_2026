# Gemeinsame Veraenderungsplots der fuenf Mainstream-Familien und fuenf
# populistischen/radikalen Gruppen. Keine neue Klassifikation.
# Die beiden bestehenden Teilanalysen und ihre Abbildungen bleiben erhalten.

all_party_family_levels <- c(family_levels, radical_populist_levels)
all_party_family_colors <- c(family_colors, radical_populist_colors)
all_party_family_labels <- c(family_legend_labels, radical_populist_legend_labels)
# Zusaetzliche Formkodierung trennt auch farblich benachbarte Gruppen:
# Kreise = Mainstream, Rauten = Populisten, Quadrate = nichtpopulistische Radikale.
all_party_family_shapes <- setNames(c(rep(16, length(family_levels)), 18, 18, 18, 15, 15),
                                    all_party_family_levels)

party_vote_size_levels <- c("<5 %", "5–<10 %", "10–<20 %", "≥20 %", "n. v.")
party_vote_plot_levels <- party_vote_size_levels[2:4]
party_vote_plot_minimum <- 5
classify_party_vote_size <- function(x) {
  factor(case_when(!is.finite(x) | x < 0 | x > 100 ~ "n. v.",
                   x < 5 ~ "<5 %", x < 10 ~ "5–<10 %", x < 20 ~ "10–<20 %", TRUE ~ "≥20 %"),
         levels = party_vote_size_levels)
}

build_party_panel_vote_sizes <- function() {
  # Nur zweifelsfreie Zuordnungen; anders als fuer Schaetzgewichte ist ein
  # tatsaechlich berichteter Stimmenanteil von null fuer die Groessenklasse erlaubt.
  source(file.path(PROJECT_ROOT, "analysis", "party_populism", "_panel_vote_sizes.R"), local = TRUE)
  votes <- resolve_panel_size_votes() |>
    select(country_short, poppa_id, wave_year, poppa_party_short = party_short, size_vote_share, election_date,
           election_id, parlgov_id, weight_status, vote_match_method, parlgov_party_short, vote_basis) |>
    pivot_wider(names_from = wave_year,
      values_from = c(poppa_party_short, size_vote_share, election_date, election_id, parlgov_id, weight_status,
                     vote_match_method, parlgov_party_short, vote_basis)) |>
    mutate(
      has_both_size_votes = is.finite(size_vote_share_2018) & is.finite(size_vote_share_2023),
      mean_reference_vote_share = if_else(has_both_size_votes,
        (size_vote_share_2018 + size_vote_share_2023) / 2, NA_real_),
      vote_size_class = classify_party_vote_size(mean_reference_vote_share),
      included_vote_plot = has_both_size_votes & mean_reference_vote_share >= party_vote_plot_minimum,
      vote_plot_status = case_when(!has_both_size_votes ~ "Keine zwei eindeutig zugeordneten Wahlergebnisse",
                                  !included_vote_plot ~ "Durchschnittlicher Stimmenanteil unter 5 %",
                                  TRUE ~ "Im Plot mit Wahlgroessen enthalten")
    )
  stopifnot(!anyDuplicated(votes[c("country_short", "poppa_id")]))
  votes
}

build_all_party_family_panel <- function() {
  fields <- c("country_short", "poppa_id", "party_short_2018", "family_2018",
              "panel_group", "dimension", "context_dimension_label",
              "score_2018", "score_2023", "change")
  mainstream <- mainstream_results$paired |>
    mutate(panel_group = as.character(family)) |>
    select(all_of(fields))
  radical_populist <- radical_populist_results$paired |>
    mutate(panel_group = as.character(panel_group)) |>
    select(all_of(fields))
  paired <- bind_rows(mainstream, radical_populist) |>
    mutate(panel_group = factor(panel_group, levels = all_party_family_levels))
  stopifnot(!anyNA(paired$panel_group),
            !anyDuplicated(paired[c("country_short", "poppa_id", "dimension")]))
  labels <- bind_rows(
    mainstream |>
      inner_join(mainstream_results$labels, by = c("country_short", "poppa_id")),
    radical_populist |>
      inner_join(radical_populist_results$labels |>
                   select(country_short, poppa_id, dimension, party_label),
                 by = c("country_short", "poppa_id", "dimension"))
  ) |>
    mutate(panel_group = factor(panel_group, levels = all_party_family_levels))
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
  vote_sizes <- build_party_panel_vote_sizes() |>
    semi_join(distinct(paired, country_short, poppa_id), by = c("country_short", "poppa_id"))
  paired <- paired |> left_join(vote_sizes, by = c("country_short", "poppa_id"), relationship = "many-to-one")
  labels <- labels |> left_join(vote_sizes, by = c("country_short", "poppa_id"), relationship = "many-to-one")
  mean_shifts <- summary |>
    transmute(parteigruppe = panel_group,
              merkmal = recode(dimension, !!!family_dimension_titles),
              n_parteien = n_parties, n_laender = n_countries,
              mittelwert_2018 = mean_2018, mittelwert_2023 = mean_2023,
              differenz_2023_minus_2018 = mean_change)
  list(paired = paired, labels = labels, change_shares = shares, summary = summary,
       mean_shifts = mean_shifts, vote_sizes = vote_sizes)
}

party_panel_plot_counts <- function(data) {
  data |> group_by(context_dimension_label) |>
    summarise(n = n(), pct_increase = 100 * mean(change > family_numeric_tolerance),
      pct_unchanged = 100 * mean(abs(change) <= family_numeric_tolerance),
      pct_decrease = 100 * mean(change < -family_numeric_tolerance), .groups = "drop") |>
    mutate(share_label = sprintf("n = %d\n+: %.0f%%  |  =: %.0f%%  |  −: %.0f%%",
                                n, pct_increase, pct_unchanged, pct_decrease))
}

make_all_party_family_change_plot <- function(
    dimensions = c("nativism", "immigration_scepticism"), vote_sized = FALSE) {
  stopifnot(length(dimensions) %in% 1:2, !anyDuplicated(dimensions),
            all(dimensions %in% names(family_dimension_labels)))
  single <- length(dimensions) == 1L
  d <- all_party_family_results$paired |> filter(dimension %in% dimensions)
  labels <- all_party_family_results$labels |> filter(dimension %in% dimensions)
  if (vote_sized) {
    d <- d |> filter(included_vote_plot)
    labels <- labels |> filter(included_vote_plot)
  }
  stats <- party_panel_plot_counts(d)
  selected_levels <- unname(family_dimension_labels[dimensions])
  d$context_dimension_label <- factor(d$context_dimension_label, levels = selected_levels)
  labels$context_dimension_label <- factor(labels$context_dimension_label, levels = selected_levels)
  stats$context_dimension_label <- factor(stats$context_dimension_label, levels = selected_levels)
  caption <- c(
    poppa_classification_note,
    "Jeder Punkt steht für eine Partei. Auf der Diagonalen ist ihr Wert in beiden Jahren gleich (=).",
    "Oberhalb der Diagonalen steigt der Wert (+), unterhalb sinkt er (−).",
    if ("immigration_scepticism" %in% dimensions) "Höhere Werte auf der umgekehrten Einwanderungsskala zeigen stärkere Skepsis an.",
    if ("laworder" %in% dimensions) "Hohe Werte: Vorrang von Law-and-Order gegenüber Bürgerrechten.",
    poppa_other_families_note,
    if (vote_sized) "Nur Parteien mit Ø ≥5 %.",
    if (vote_sized) "Größe: Ø der letzten nationalen Ergebnisse vor beiden POPPA-Wellen aufbauend auf ParlGov."
  )
  size_values <- setNames(if (single) c(1.8, 3.2, 4.8) else c(1.5, 2.7, 4.1),
                         party_vote_plot_levels)
  # Bei der Zusatzversion behalten auch beschriftete Parteien exakt die
  # Groesse ihrer Stimmenklasse. Unbekannte Anteile werden NICHT als klein kodiert.
  point_layers <- if (vote_sized) list(
    geom_point(aes(size = vote_size_class), shape = 16, alpha = 0.65),
    geom_point(data = labels, aes(size = vote_size_class), shape = 16, show.legend = FALSE)
  ) else list(
    geom_point(size = if (single) 2.1 else 1.8, alpha = 0.7),
    geom_point(data = labels, color = "white", size = if (single) 3.8 else 3.3, show.legend = FALSE),
    geom_point(data = labels, size = if (single) 2.6 else 2.25, show.legend = FALSE)
  )
  mapping <- if (vote_sized) aes(score_2018, score_2023, color = panel_group) else
    aes(score_2018, score_2023, color = panel_group, shape = panel_group)
  p <- ggplot(d, mapping) +
    geom_abline(slope = 1, intercept = 0, linewidth = 0.55, color = "grey30") +
    point_layers +
    mainstream_label_layer(labels, "score_2018", label_size_pt = if (single) 5.6 else 4.6) +
    geom_text(data = stats, aes(x = 0.05, y = 11.1, label = share_label),
               inherit.aes = FALSE, hjust = 0, lineheight = 1.05, color = "grey15", size = 2.7) +
    scale_color_manual(values = all_party_family_colors, labels = all_party_family_labels,
      limits = all_party_family_levels, drop = FALSE) +
    scale_x_continuous(breaks = seq(0, 10, 2), expand = expansion(mult = 0)) +
    scale_y_continuous(breaks = seq(0, 10, 2), expand = expansion(mult = 0)) +
    coord_fixed(ratio = 1, xlim = c(-0.35, 10.35), ylim = c(-0.55, 12)) +
    guides(color = guide_legend(ncol = 4, byrow = TRUE, order = 1),
           shape = guide_legend(ncol = 4, byrow = TRUE, order = 1)) +
    theme_party_populism() +
    theme(legend.spacing.x = grid::unit(3, "pt"), legend.key.height = grid::unit(3, "mm"),
          legend.box = "vertical") +
    labs(
      title = if (single) paste0(family_dimension_titles[[dimensions]], ": alle Parteigruppen")
        else "Nativismus und Einwanderungsskepsis: alle Parteigruppen",
      subtitle = if (vote_sized) "POPPA-Parteienpanel 2018–2023; Ø Stimmenanteil ≥5 %, Gruppen von 2018" else
        "POPPA-Parteienpanel 2018–2023; ungewichtet, Gruppen von 2018",
      x = if (single) paste0(family_dimension_titles[[dimensions]], " 2018 [0–10]") else "Merkmalswert 2018 [0–10]",
      y = if (single) paste0(family_dimension_titles[[dimensions]], " 2023 [0–10]") else "Merkmalswert 2023 [0–10]",
      color = NULL, shape = NULL, caption = diss_wrap_caption(caption, width = 118)
    )
  if (!vote_sized) p <- p + scale_shape_manual(
    values = all_party_family_shapes, labels = all_party_family_labels, drop = TRUE)
  if (vote_sized) p <- p +
    scale_size_manual(name = "Ø Stimmenanteil", values = size_values,
                      limits = party_vote_plot_levels, drop = FALSE) +
    guides(color = guide_legend(ncol = 4, byrow = TRUE, order = 1,
      override.aes = list(shape = 16, size = 2.3, alpha = 1))) +
    guides(size = guide_legend(nrow = 1, order = 2,
      override.aes = list(shape = c(16, 16, 16), color = "grey25", alpha = 1))) +
    theme(
      legend.title = element_text(face = "plain"),
      legend.spacing.y = grid::unit(1.5, "mm"),
      legend.box.spacing = grid::unit(1.5, "mm"),
      legend.margin = margin(0, 0, 0, 0)
    )
  if (single) p else p + facet_wrap(~context_dimension_label, nrow = 1)
}

all_party_family_table_exports <- function() {
  list(
    `50_all_party_families_unweighted_changes.csv` = all_party_family_results$summary,
    `51_all_party_families_change_shares.csv` = all_party_family_results$change_shares,
    `52_all_party_families_mean_shifts.csv` = all_party_family_results$mean_shifts,
    `53_all_party_families_reference_vote_sizes.csv` = all_party_family_results$vote_sizes
  )
}

save_all_party_family_plots <- function() {
  for (dimension in names(family_dimension_labels)) {
    save_analysis_plot(make_all_party_family_change_plot(dimension),
      paste0("23_poppa_all_party_families_position_changes_", dimension, ".png"), height_mm = 205)
    save_analysis_plot(make_all_party_family_change_plot(dimension, vote_sized = TRUE),
      paste0("24_poppa_all_party_families_vote_size_", dimension, ".png"), height_mm = 205)
  }
  save_analysis_plot(make_all_party_family_change_plot(),
    "23b_poppa_all_party_families_nativism_immigration_scepticism.png", height_mm = 160)
  save_analysis_plot(make_all_party_family_change_plot(vote_sized = TRUE),
    "24b_poppa_all_party_families_vote_size_nativism_immigration_scepticism.png", height_mm = 155)
}
