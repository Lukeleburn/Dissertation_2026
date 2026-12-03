# Ergaenzung zum Hauptskript: Mainstream-Familien, echte Parteienveraenderungen
# und zeitlich vorausgehende Wahlgewichte. Wird vom Hauptskript geladen.
# Keine QMD-Aenderungen; keine Imputation von Stimmen oder Merkmalswerten.

family_names_de <- c(
  `Social Democratic` = "Sozialdemokratisch", Liberal = "Liberal",
  Green = "Grün", Conservatives = "Konservativ/christdemokratisch",
  `Christian Democratic` = "Konservativ/christdemokratisch", Agrarian = "Andere",
  Regionalist = "Andere", Confessional = "Andere", `No family` = "Andere"
)
family_levels <- unique(unname(family_names_de))
family_legend_labels <- setNames(family_levels, family_levels)
family_legend_labels[["Konservativ/christdemokratisch"]] <- "Christlich/konservativ"
family_colors <- setNames(c(
  "#D55E00", "#E69F00", "#009E73", "#0072B2", "#888888"
), family_levels)
family_dimension_labels <- c(
  nativism = "Nativismus", immigration_scepticism = "Einwanderungs-\nskepsis",
  laworder = "Law-and-Order-\nOrientierung"
)
family_dimension_titles <- c(
  nativism = "Nativismus", immigration_scepticism = "Einwanderungsskepsis",
  laworder = "Law-and-Order-Orientierung"
)
# Toleranz ausschliesslich fuer numerisches Gleitkomma-Rauschen (z.B. 5 +/- 1e-8).
family_numeric_tolerance <- 1e-6
party_classification_caption <- poppa_classification_note[[1]]

midpoint_counts <- function(data, value_column) {
  data |>
    group_by(wave_year, context_dimension_label) |>
    summarise(
      n = n(),
      n_below = sum(.data[[value_column]] < 5 - family_numeric_tolerance),
      n_at = sum(abs(.data[[value_column]] - 5) <= family_numeric_tolerance),
      n_above = sum(.data[[value_column]] > 5 + family_numeric_tolerance),
      .groups = "drop"
    ) |>
    mutate(
      pct_below = 100 * n_below / n, pct_at = 100 * n_at / n,
      pct_above = 100 * n_above / n,
      midpoint_label = sprintf(
        "n = %d\n<5: %.0f%%  |  =5: %.0f%%  |  >5: %.0f%%",
        n, pct_below, pct_at, pct_above
      )
    )
}

resolve_pre_fieldwork_votes <- function() {
  # April 2018: genauer Tag nicht dokumentiert -> konservative Monatsgrenze.
  # Quellen: https://poppa-data.eu/index.php/data/ (April bis Juli 2018)
  # https://doi.org/10.1177/13540688251361813 (Start: 25.01.2023)
  cutoffs <- tibble::tribble(
    ~wave_year, ~fieldwork_start, ~date_precision,
    2018L, as.Date("2018-04-01"), "Monatsgrenze: Beginn im April 2018",
    2023L, as.Date("2023-01-25"), "Tag des Beginns der Haupterhebung"
  )
  refs <- parlgov_elections |>
    inner_join(
      distinct(poppa_crosswalk, country_short, wave_year) |>
        left_join(cutoffs, by = "wave_year"),
      by = c("country_name_short" = "country_short"), relationship = "many-to-many"
    ) |>
    filter(election_date < fieldwork_start) |>
    group_by(country_name_short, wave_year) |>
    filter(election_date == max(election_date)) |>
    ungroup() |>
    transmute(
      country_short = country_name_short, wave_year, election_id, election_date,
      fieldwork_start, date_precision, parlgov_id = as.numeric(party_id),
      vote_share = as.numeric(vote_share),
      key_short = normalize_party_name(party_name_short),
      key_english = normalize_party_name(party_name_english),
      key_original = normalize_party_name(party_name)
    ) |>
    distinct(country_short, wave_year, election_id, parlgov_id, .keep_all = TRUE)
  stopifnot(!anyDuplicated(refs[c("country_short", "wave_year", "parlgov_id")]))

  id_candidates <- bind_rows(candidate_wave1, candidate_partyfacts, candidate_populist) |>
    select(pp_row_id, country_short, wave_year, parlgov_id, vote_match_method, vote_match_rank)
  name_candidates <- purrr::map_dfr(c("key_short", "key_english", "key_original"), function(key) {
    lookup <- refs |>
      transmute(country_short, wave_year, party_key = .data[[key]], parlgov_id) |>
      filter(!is.na(party_key), nzchar(party_key)) |>
      distinct() |>
      add_count(country_short, wave_year, party_key, name = "n_key") |>
      filter(n_key == 1L) |>
      select(-n_key)
    poppa_parlgov_base |>
      transmute(pp_row_id, country_short, wave_year, party_key = .data[[key]]) |>
      inner_join(lookup, by = c("country_short", "wave_year", "party_key")) |>
      transmute(
        pp_row_id, country_short, wave_year, parlgov_id,
        vote_match_method = paste0("Eindeutiger Name: ", key),
        vote_match_rank = 2L
      )
  })
  candidates <- bind_rows(id_candidates, name_candidates) |>
    inner_join(refs, by = c("country_short", "wave_year", "parlgov_id")) |>
    distinct()
  # Im Unterschied zu einer Zuweisung nach Stimmenstaerke: gleichrangige
  # widerspruechliche Kandidaten bleiben unaufgeloest und werden dokumentiert.
  best <- candidates |>
    group_by(pp_row_id) |>
    filter(vote_match_rank == min(vote_match_rank)) |>
    mutate(n_best_ids = n_distinct(parlgov_id)) |>
    arrange(parlgov_id, vote_match_method) |>
    slice_head(n = 1L) |>
    ungroup()
  duplicates <- best |>
    filter(n_best_ids == 1L) |>
    count(country_short, wave_year, election_id, parlgov_id, name = "n_vote_users") |>
    filter(n_vote_users > 1L)
  weights <- poppa_crosswalk |>
    select(pp_row_id, country_short, poppa_id, party_short, wave_year) |>
    left_join(
      best |> select(-country_short, -wave_year, -starts_with("key_")),
      by = "pp_row_id", relationship = "one-to-one"
    ) |>
    left_join(duplicates, by = c("country_short", "wave_year", "election_id", "parlgov_id")) |>
    mutate(
      weight_status = case_when(
        is.na(parlgov_id) ~ "Kein Match zur vorausgehenden Referenzwahl",
        n_best_ids > 1L ~ "Mehrdeutiger Match: ausgeschlossen",
        !is.na(n_vote_users) ~ "Geteiltes Wahlergebnis: keine Doppelgewichtung",
        !is.finite(vote_share) | vote_share <= 0 ~ "Kein positives Wahlgewicht",
        TRUE ~ "Verwendbar"
      ),
      reported_vote_share = vote_share,
      vote_share = if_else(weight_status == "Verwendbar", vote_share, NA_real_)
    )
  list(weights = weights, candidates = candidates, reference_elections = refs |>
    distinct(country_short, wave_year, election_id, election_date, fieldwork_start, date_precision))
}

summarise_family_changes <- function(data) {
  data |>
    group_by(family, dimension, context_dimension_label) |>
    summarise(
      n_parties = n(), n_countries = n_distinct(country_short),
      mean_2018 = mean(score_2018), mean_2023 = mean(score_2023),
      mean_change = mean(change), median_change = median(change),
      n_increase = sum(change > family_numeric_tolerance),
      n_unchanged = sum(abs(change) <= family_numeric_tolerance),
      n_decrease = sum(change < -family_numeric_tolerance),
      .groups = "drop"
    ) |>
    mutate(pct_increase = 100 * n_increase / n_parties,
           pct_unchanged = 100 * n_unchanged / n_parties,
           pct_decrease = 100 * n_decrease / n_parties)
}

build_mainstream_family_panel <- function() {
  baseline <- poppa_crosswalk |>
    filter(wave_year == 2018L, !populist_core, !radical_family) |>
    transmute(
      country_short, poppa_id, party_short_2018 = party_short,
      family_2018 = family_label,
      # Originalfamilie bleibt erhalten; alle Kennwerte und Wahlgewichte werden
      # innerhalb der NEUEN zusammengefassten Gruppen berechnet.
      family = factor(recode(family_label, !!!family_names_de), levels = family_levels)
    )
  stopifnot(all(baseline$family_2018 %in% names(family_names_de)))
  paired <- poppa_crosswalk |>
    inner_join(baseline, by = c("country_short", "poppa_id"), relationship = "many-to-one") |>
    mutate(immigration_scepticism = 10 - immigration) |>
    select(country_short, poppa_id, wave_year, all_of(names(family_dimension_labels))) |>
    pivot_longer(cols = all_of(names(family_dimension_labels)), names_to = "dimension", values_to = "score") |>
    pivot_wider(names_from = wave_year, values_from = score, names_prefix = "score_") |>
    filter(is.finite(score_2018), is.finite(score_2023)) |>
    left_join(baseline, by = c("country_short", "poppa_id")) |>
    mutate(
      change = score_2023 - score_2018,
      context_dimension_label = factor(recode(dimension, !!!family_dimension_labels),
                                       levels = unname(family_dimension_labels))
    )
  # Links-rechts ist nur fuer die Ortsansicht erforderlich, nicht fuer die
  # Veraenderungsgrafik oder die unbedingten Positionsdifferenzen.
  lr <- poppa_crosswalk |>
    select(country_short, poppa_id, wave_year, lroverall) |>
    pivot_wider(names_from = wave_year, values_from = lroverall, names_prefix = "lr_")
  paired <- paired |> left_join(lr, by = c("country_short", "poppa_id"))
  long <- paired |>
    pivot_longer(cols = c(score_2018, score_2023), names_to = "wave_year", names_prefix = "score_", values_to = "score") |>
    mutate(wave_year = as.integer(wave_year),
           lroverall = if_else(wave_year == 2018L, lr_2018, lr_2023)) |>
    filter(is.finite(lr_2018), is.finite(lr_2023))

  # Eine Fallpartei je Familie/Land: staerkste verfuegbare Partei der CSES-Wahl.
  # Labelauswahl != Wahlgewichte fuer die analytische Verschiebung.
  labels <- baseline |>
    semi_join(distinct(paired, country_short, poppa_id), by = c("country_short", "poppa_id")) |>
    inner_join(case_party_election, by = c("country_short", "party_short_2018" = "party_short")) |>
    group_by(country_short, family) |>
    arrange(desc(case_vote_share), poppa_id) |>
    slice_head(n = 1L) |>
    ungroup() |>
    transmute(country_short, poppa_id, party_label = paste0(country_short, ": ", party_short_2018))

  pre_votes <- resolve_pre_fieldwork_votes()
  weights_wide <- pre_votes$weights |>
    select(country_short, poppa_id, wave_year, vote_share, election_date, weight_status) |>
    pivot_wider(names_from = wave_year, values_from = c(vote_share, election_date, weight_status))
  with_votes <- paired |>
    left_join(weights_wide, by = c("country_short", "poppa_id")) |>
    mutate(has_both_weights = is.finite(vote_share_2018) & is.finite(vote_share_2023) &
             vote_share_2018 > 0 & vote_share_2023 > 0)
  # Gewichtung INNERHALB Land/Familie/Merkmal, anschliessend gleiche Laendergewichte.
  # p_bar = (p_2018 + p_2023)/2; beide p normieren dieselbe vollstaendige Teilmenge.
  weighted_parties <- with_votes |>
    filter(has_both_weights) |>
    group_by(country_short, family, dimension, context_dimension_label) |>
    mutate(
      p_2018 = vote_share_2018 / sum(vote_share_2018),
      p_2023 = vote_share_2023 / sum(vote_share_2023),
      p_fixed_average = (p_2018 + p_2023) / 2
    ) |>
    ungroup()
  weighted_country <- weighted_parties |>
    group_by(country_short, family, dimension, context_dimension_label) |>
    summarise(
      n_parties = n(),
      unweighted_2018 = mean(score_2018), unweighted_2023 = mean(score_2023),
      unweighted_change = mean(change),
      fixed_average_2018 = sum(p_fixed_average * score_2018),
      fixed_average_2023 = sum(p_fixed_average * score_2023),
      fixed_average_change = sum(p_fixed_average * change),
      fixed_baseline_change = sum(p_2018 * change),
      changing_weights_2018 = sum(p_2018 * score_2018),
      changing_weights_2023 = sum(p_2023 * score_2023),
      electoral_reweighting = sum((p_2023 - p_2018) * (score_2018 + score_2023) / 2),
      .groups = "drop"
    ) |>
    mutate(changing_weights_change = changing_weights_2023 - changing_weights_2018)
  weighted_summary <- weighted_country |>
    group_by(family, dimension, context_dimension_label) |>
    summarise(
      n_parties = sum(n_parties), n_countries = n(),
      across(c(unweighted_2018, unweighted_2023, unweighted_change,
               fixed_average_2018, fixed_average_2023, fixed_average_change,
               fixed_baseline_change, changing_weights_2018, changing_weights_2023,
               changing_weights_change, electoral_reweighting), mean),
      .groups = "drop"
    )
  coverage <- with_votes |>
    group_by(family, dimension) |>
    summarise(n_panel = n(), n_both_weights = sum(has_both_weights),
              pct_parties_with_both_weights = 100 * mean(has_both_weights), .groups = "drop")
  change_shares <- paired |>
    group_by(context_dimension_label) |>
    summarise(
      n = n(), pct_increase = 100 * mean(change > family_numeric_tolerance),
      pct_unchanged = 100 * mean(abs(change) <= family_numeric_tolerance),
      pct_decrease = 100 * mean(change < -family_numeric_tolerance), .groups = "drop"
    ) |>
    mutate(share_label = sprintf("n = %d\n+: %.0f%%  |  =: %.0f%%  |  −: %.0f%%",
                                n, pct_increase, pct_unchanged, pct_decrease))
  list(baseline = baseline, paired = paired, long = long, labels = labels,
       midpoint = midpoint_counts(long, "score"), change_shares = change_shares,
       unweighted = summarise_family_changes(paired), weighted_parties = weighted_parties,
       weighted_country = weighted_country, weighted_summary = weighted_summary,
       weight_coverage = coverage, votes = pre_votes$weights,
       vote_candidates = pre_votes$candidates, reference_elections = pre_votes$reference_elections)
}

mainstream_label_layer <- function(data, x_column, label_size_pt = 4.6) {
  # Eng benachbarte Falllabels im Law-and-Order-Panel 2018 entzerren;
  # ausschliesslich die Textposition, niemals die Datenpunkte, wird verschoben.
  nudge_y <- rep(0, nrow(data))
  if ("wave_year" %in% names(data)) {
    nudge_y[data$wave_year == 2018L & data$dimension == "laworder" &
              data$party_label == "GRC: PASOK-KINAL"] <- 0.8
    nudge_y[data$wave_year == 2018L & data$dimension == "laworder" &
              data$party_label == "AUT: SPÖ"] <- -0.4
  }
  ggrepel::geom_label_repel(
    data = data, aes(label = party_label, size = I(label_size_pt / ggplot2::.pt)),
    nudge_x = ifelse(data[[x_column]] <= 5, -0.6, 0.6),
    nudge_y = nudge_y,
    ylim = c(-0.2, 10.25), box.padding = 0.32, point.padding = 0.20,
    force = 2, force_pull = 0.3, max.time = Inf, max.iter = 300000,
    max.overlaps = Inf, seed = 2026,
    min.segment.length = 0, segment.color = "grey40", segment.size = 0.35,
    fill = "white", show.legend = FALSE
  )
}
mainstream_family_scales <- function() {
  list(
    scale_color_manual(values = family_colors, labels = family_legend_labels, drop = FALSE),
    scale_x_continuous(breaks = seq(0, 10, 2), expand = expansion(mult = 0)),
    scale_y_continuous(breaks = seq(0, 10, 2), expand = expansion(mult = 0)),
    guides(color = guide_legend(nrow = 1, byrow = TRUE)),
    theme_party_populism(),
    theme(legend.spacing.x = grid::unit(3, "pt"), legend.key.height = grid::unit(3, "mm"))
  )
}
make_mainstream_family_scatter <- function(year = NULL) {
  years <- if (is.null(year)) c(2018L, 2023L) else year
  d <- mainstream_results$long |> filter(wave_year %in% years)
  labels <- d |> inner_join(mainstream_results$labels, by = c("country_short", "poppa_id"))
  stats <- mainstream_results$midpoint |> filter(wave_year %in% years)
  p <- ggplot(d, aes(lroverall, score, color = family)) +
    geom_hline(yintercept = 5, linetype = "dashed", color = "grey35", linewidth = 0.4) +
    annotate("segment", x = 5, xend = 5, y = 0, yend = 10,
             linetype = "dashed", color = "grey35", linewidth = 0.4) +
    geom_point(size = 1.45, alpha = 0.65) +
    geom_point(data = labels, shape = 21, fill = "white", size = 2.5, stroke = 0.65, show.legend = FALSE) +
    mainstream_label_layer(labels, "lroverall") +
    geom_text(data = stats, aes(x = 0.05, y = 11.1, label = midpoint_label),
              inherit.aes = FALSE, hjust = 0, lineheight = 1.05, color = "grey15", size = 2.7) +
    mainstream_family_scales() +
    coord_cartesian(xlim = c(-0.35, 10.35), ylim = c(-0.55, 12.0)) +
    labs(
      title = "Der Mainstream nach Parteifamilien",
      subtitle = if (is.null(year)) "POPPA-Parteienpanel: 2018 oben, 2023 unten; ungewichtet, Gruppen von 2018" else paste0("POPPA-Parteienpanel: ", year, "; ungewichtet, Gruppen von 2018"),
      x = "Allgemeine Links-rechts-Position [0 = links; 10 = rechts]", y = "Merkmalswert [0–10]", color = NULL,
      caption = diss_wrap_caption(c(
        party_classification_caption,
        "Kreuz: Skalenmitte 5, keine Zustimmungsgrenze. Anteile: unter, auf und über y = 5. Einwanderungsskepsis = 10 − immigration.",
        "„Andere“: agrarische, konfessionelle, regionalistische Parteien und Parteien ohne Familienzuordnung."
      ), width = 118)
    )
  if (is.null(year)) {
    p + facet_grid(rows = vars(wave_year), cols = vars(context_dimension_label), switch = "y", axes = "all_x") +
      theme(strip.text.y.left = element_text(angle = 0, face = "bold"), panel.spacing.y = grid::unit(6, "mm"))
  } else p + facet_wrap(~ context_dimension_label, nrow = 1)
}
make_mainstream_family_change_plot <- function(dimension = NULL) {
  stopifnot(is.null(dimension) || (length(dimension) == 1L &&
                                   dimension %in% names(family_dimension_labels)))
  single <- !is.null(dimension)
  d <- mainstream_results$paired
  stats <- mainstream_results$change_shares
  if (single) {
    d <- d |> filter(.data$dimension == .env$dimension)
    stats <- stats |> filter(context_dimension_label == family_dimension_labels[[dimension]])
  }
  labels <- d |> inner_join(mainstream_results$labels, by = c("country_short", "poppa_id"))
  caption <- c(
    party_classification_caption,
    "Diagonale: unverändert (=); oberhalb Zunahme (+), unterhalb Abnahme (−).",
    if (!single || dimension == "immigration_scepticism") "Einwanderungsskepsis = 10 − immigration; höhere Werte bedeuten stärkere Skepsis.",
    if (single && dimension == "laworder") "Hohe Werte: Vorrang von Law-and-Order gegenüber Bürgerrechten.",
    "„Andere“: agrarische, konfessionelle, regionalistische Parteien und Parteien ohne Familienzuordnung."
  )
  p <- ggplot(d, aes(score_2018, score_2023, color = family)) +
    geom_abline(slope = 1, intercept = 0, linewidth = 0.55, color = "grey30") +
    geom_point(size = if (single) 2.1 else 1.45, alpha = 0.65) +
    geom_point(data = labels, shape = 21, fill = "white", size = if (single) 3.2 else 2.5,
               stroke = 0.65, show.legend = FALSE) +
    mainstream_label_layer(labels, "score_2018", label_size_pt = if (single) 6 else 4.6) +
    geom_text(data = stats,
              aes(x = 0.05, y = 11.1, label = share_label), inherit.aes = FALSE,
              hjust = 0, lineheight = 1.05, color = "grey15", size = 2.7) +
    mainstream_family_scales() +
    coord_fixed(ratio = 1, xlim = c(-0.35, 10.35), ylim = c(-0.55, 12.0)) +
    labs(
      title = if (single) paste0(family_dimension_titles[[dimension]], ": Wandel im Mainstream") else "Positionsveränderungen im Mainstream",
      subtitle = "POPPA-Parteienpanel 2018–2023; ungewichtet, Gruppen von 2018",
      x = if (single) paste0(family_dimension_titles[[dimension]], " 2018 [0–10]") else "Merkmalswert 2018 [0–10]",
      y = if (single) paste0(family_dimension_titles[[dimension]], " 2023 [0–10]") else "Merkmalswert 2023 [0–10]",
      color = NULL, caption = diss_wrap_caption(caption, width = 118)
    )
  if (single) p else p + facet_wrap(~ context_dimension_label, nrow = 1)
}

mainstream_table_exports <- function() {
  list(
    `39_mainstream_family_unweighted_changes.csv` = mainstream_results$unweighted,
    `40_mainstream_family_fixed_vote_changes.csv` = mainstream_results$weighted_summary,
    `41_mainstream_family_weight_coverage.csv` = mainstream_results$weight_coverage,
    `42_poppa_pre_fieldwork_reference_elections.csv` = mainstream_results$reference_elections,
    `43_poppa_pre_fieldwork_vote_matches.csv` = mainstream_results$votes,
    `44_poppa_pre_fieldwork_vote_candidates.csv` = mainstream_results$vote_candidates,
    `45_mainstream_family_midpoint_shares.csv` = mainstream_results$midpoint,
    `46_mainstream_family_change_shares.csv` = mainstream_results$change_shares
  )
}

write_mainstream_family_report <- function(directory = OUT_LOGS) {
  fmt <- function(x) formatC(x, format = "f", digits = 2, decimal.mark = ",", flag = "+")
  report_labels <- c(nativism = "Nativismus", immigration_scepticism = "Einwanderungsskepsis",
                     laworder = "Law-and-Order-Orientierung")
  output <- c(
    "MAINSTREAM-PARTEIFAMILIEN: DESKRIPTIVE VERÄNDERUNGEN 2018–2023", "",
    "Alle Differenzen: 2023 minus 2018 auf Skalen von 0 bis 10.",
    "Einwanderungsskepsis = 10 − immigration; positiv bedeutet restriktiver.",
    "Verglichen werden dieselben Parteien; Gruppen und Familien sind auf 2018 fixiert.",
    "Konservativ/christdemokratisch ist zusammengefasst. Andere: agrarisch,",
    "konfessionell, regionalistisch und ohne Familienzuordnung.",
    "Keine Signifikanztests oder Kontrolle der Links-rechts-Position.", "",
    "1. UNGEWICHTET: VOLLSTÄNDIGES MERKMALSPANEL", ""
  )
  for (f in levels(mainstream_results$paired$family)) {
    d <- mainstream_results$unweighted |> filter(family == f)
    if (!nrow(d)) next
    output <- c(output, paste0(f, ":"))
    for (dim in names(family_dimension_labels)) {
      v <- d |> filter(dimension == dim)
      output <- c(output, sprintf("  %s: %s Punkte (N = %d Parteien).",
        report_labels[[dim]], fmt(v$mean_change), v$n_parties))
    }
  }
  output <- c(output, "", "2. KONSTANTE WAHLGEWICHTE: GEWICHTBARE TEILSTICHPROBE", "",
    "Pro Land/Familie: Mittel der normierten Wahlgewichte beider Referenzwahlen;",
    "dieses feste Gewicht gilt für beide Messzeitpunkte. Anschließend Länder gleich gewichtet.",
    "Der Vergleichswert daneben ist ungewichtet INNERHALB des Landes auf derselben",
    "Teilstichprobe, ebenfalls anschließend ländergleich aggregiert.", "")
  for (f in levels(mainstream_results$paired$family)) {
    d <- mainstream_results$weighted_summary |> filter(family == f)
    if (!nrow(d)) next
    output <- c(output, paste0(f, ":"))
    for (dim in names(family_dimension_labels)) {
      v <- d |> filter(dimension == dim)
      if (!nrow(v)) next
      output <- c(output, sprintf("  %s: gewichtet %s; Vergleich %s (N = %d; %d Länder).",
        report_labels[[dim]], fmt(v$fixed_average_change),
        fmt(v$unweighted_change), v$n_parties, v$n_countries))
    }
  }
  output <- c(output, "", "LESEHINWEISE", "",
    "Abschnitt 1 und 2 haben verschiedene Parteienmengen und Länderaggregation.",
    "Ihre Differenz darf nicht ausschließlich als Wirkung der Wahlgewichtung gedeutet werden.",
    "Kleine Familien und kleine Differenzen vorsichtig interpretieren. Fehlende Gewichte",
    "werden nicht imputiert; die Abdeckung und Einzelzuordnungen stehen in Tabellen 41–44.",
    "Tabelle 40 trennt zusätzlich Positionswandel und elektoral bedingte Umgewichtung.",
    "Der Vergleich ist kein Beleg für die Entwicklung nach 2023 und kein vollständiger",
    "Wandel des Parteienangebots: Neu entstandene und nicht nachbeobachtete Parteien fehlen.",
    "Ausführliche Definitionen: analysis/party_populism/Mainstream_Familien_Methodik.txt"
  )
  writeLines(output, file.path(directory, "mainstream_familien_ergebnisse.txt"), useBytes = TRUE)
}

save_mainstream_family_plots <- function() {
  for (year in c(2018L, 2023L)) {
    save_analysis_plot(make_mainstream_family_scatter(year),
                       paste0("20_poppa_mainstream_families_", year, ".png"), height_mm = 144)
  }
  save_analysis_plot(make_mainstream_family_scatter(),
                     "20b_poppa_mainstream_families_2018_2023_combined.png", height_mm = 235)
  save_analysis_plot(make_mainstream_family_change_plot(),
                     "21_poppa_mainstream_family_position_changes.png", height_mm = 128)
  for (dimension in names(family_dimension_labels)) {
    save_analysis_plot(make_mainstream_family_change_plot(dimension),
      paste0("21_poppa_mainstream_family_position_changes_", dimension, ".png"),
      height_mm = 190)
  }
}
