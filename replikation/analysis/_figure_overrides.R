# Selektive Layoutregeln fuer Manuskript-Abbildungen.
#
# Die Regeln werden der Reihe nach angewendet. Spaetere Treffer duerfen fruehere
# Werte ueberschreiben. `pattern` bezieht sich auf den gespiegelten Zielpfad
# unter figures/manuscript/ und verwendet regulaere Ausdruecke.

DISS_FIGURE_RULES <- list(
  list(
    name = "cses5 unveraendert lassen",
    pattern = "/plots/cses5/",
    font_pt = c(caption = 4.75)
  ),
  list(
    name = "tidylpa_scaled_midpoint unveraendert lassen",
    pattern = "/plots/tidylpa_scaled_midpoint/",
    font_pt = c(caption = 4.75)
  ),
  list(
    name = "explizite Alluvial-Labelgroessen erhalten",
    pattern = "/alluvial/",
    font_pt = c(annotation = 4.5),
    harmonize_text_geoms = TRUE,
    text_geom_reference_mm = 3,
    height_multiplier = 1.06
  ),
  list(
    name = "mehr Platz fuer AP-Legende und Caption",
    pattern = "/plots/07_01_affective_polarization_all_cases_v[0-9]+(?:_HC1)?/combined/",
    height_multiplier = 1.08
  ),
  list(
    name = "AP-Doppelplot fuer A4-Querformat",
    pattern = "/00_ap_double_landscape\\.png$",
    font_pt = c(
      title = 8.5,
      subtitle = 6.5,
      axis_title = 7,
      axis_text = 6.8,
      legend_title = 6.5,
      legend_text = 6.25,
      # Die Querseite verkleinert die 241-mm-Grafik im Druck auf rund 221 mm.
      # 7,6 pt entsprechen dort den rund 7 pt der Parteigrafik im Hochformat.
      caption = 7.6
    ),
    height_multiplier = 1
  ),
  list(
    name = "politische Einstellungen als A4-Ganzseitenplot",
    pattern = "/[^/]*_all_political_.*_full_page\\.png$",
    font_pt = c(
      title = 8.5,
      subtitle = 6.5,
      axis_title = 7.5,
      axis_text = 7.5,
      facet = 7.25,
      caption = 7
    ),
    height_multiplier = 1
  ),
  list(
    name = "Wahl und Parteiaffinitaet als A4-Ganzseitenplot",
    pattern = "/vote_affinity_full_page\\.png$",
    font_pt = c(
      title = 8.5,
      subtitle = 6.5,
      axis_title = 7.5,
      axis_text = 8,
      legend_text = 7.5,
      facet = 7.25,
      caption = 7
    ),
    height_multiplier = 1
  ),
  list(
    name = "Anhangs-Parteikontraste wie erwartete Wahrscheinlichkeiten",
    pattern = "/06_02_PLOT_NOMINAL_PARTY_RESULTS_ALL_CASES_v7/(AUT_2017|DEU_2021|GRC_2019)/demographic_weighted/P2/combined_plots/(closeness_best|vote_current_previous)_contrasts\\.png$",
    font_pt = c(
      title = 8.5,
      subtitle = 6.5,
      axis_title = 7.5,
      axis_text = 8,
      legend_title = 7.5,
      legend_text = 7.5,
      facet = 7.25,
      caption = 7
    ),
    height_multiplier = 1
  ),
  list(
    name = "mehr Platz fuer MARPOR-Lesehilfe",
    pattern = "/marpor/",
    height_multiplier = 1.08
  )
)
