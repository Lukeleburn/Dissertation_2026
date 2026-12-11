# Abbildung 18. Die Originaldaten für den Ländervergleich kommen aus
# Schritt 01.16 (lpa_summary_<Studie>_unweighted.csv). Der Einzellauf verwendet
# einen Auszug derselben drei Tabellen mit zehn aggregierten Profilzeilen.
# Aufruf aus der Paketwurzel: Rscript --vanilla ablauf/druckgrafiken/abb18_profilvergleich.R AUSGABEORDNER

suppressPackageStartupMessages({
  library(tidyverse)
  library(cowplot)
  library(scales)
})

studies <- c("AUT_2017", "DEU_2021", "GRC_2019")

study_name_map <- c(
  AUT_2017 = "Österreich 2017",
  DEU_2021 = "Deutschland 2021",
  GRC_2019 = "Griechenland 2019"
)

study_config <- list(
  AUT_2017 = list(
    short = c("AE", "MPRG", "EXCL"),
    top = c(
      "Anti-elitäre\nDemokratie",
      "Minimal-\npragmatische\nDemokratie",
      "Exklusionistische\nDemokratie"
    ),
    bottom = c(
      "Anti-anti-\nelitär",
      "Anti-minimal-\npragmatisch",
      "Anti-\nexklusionistisch"
    ),
    salient = 3,
    salient_fill = "#E69F00"
  ),
  DEU_2021 = list(
    short = c("POP", "PRG", "EXCL"),
    top = c(
      "Populistische\nDemokratie",
      "Pragmatische\nDemokratie",
      "Exklusionistische\nDemokratie"
    ),
    bottom = c(
      "Anti-\npopulistisch",
      "Anti-\npragmatisch",
      "Anti-\nexklusionistisch"
    ),
    salient = 2,
    salient_fill = "#009E73"
  ),
  GRC_2019 = list(
    short = c("POP", "PRG", "EXCL"),
    top = c(
      "Populistische\nDemokratie",
      "Pragmatische\nDemokratie",
      "Exklusionistische\nDemokratie"
    ),
    bottom = c(
      "Anti-\npopulistisch",
      "Anti-\npragmatisch",
      "Anti-\nexklusionistisch"
    ),
    salient = 1,
    salient_fill = "#CC79A7"
  )
)

class_colors <- c(
  "exklusionistisch und anti-elitär geneigte Grauzone" = "#999999",
  "anti-anti-elitäre Minimalpragmatiker" = "#56B4E9",
  "anti-exklusionistische Minimalpragmatiker" = "#0072B2",
  "anti-elitäre und exklusionistische Minimalpragmatiker" = "#E69F00",
  "anti-populistische Pragmatiker" = "#009E73",
  "exklusionistisch geneigte Populisten" = "#D55E00",
  "pragmatisch geneigte Grauzone" = "#999999",
  "Pragmatisten" = "#009E73",
  "populistisch geneigte Grauzone" = "#999999",
  "exklusionistisch geneigte und anti-pragmatische Populisten" = "#E69F00"
)

# Redaktionelle Bezeichnung nur für die Darstellung vereinheitlichen.
# Gespeicherte Tabellen, Modelle und Klassenzuordnungen bleiben unverändert.
display_profile_label <- function(x) {
  stringr::str_replace_all(
    x,
    fixed("exklusionistisch neigende Populisten"),
    "exklusionistisch geneigte Populisten"
  )
}

palette_for <- function(means) {
  labels <- means |> arrange(lpa_class) |> pull(class_label)
  setNames(unname(class_colors[labels]), labels)
}

profile_long <- function(study, means) {
  cfg <- study_config[[study]]

  means |>
    select(lpa_class, class_label, ends_with("_mean")) |>
    pivot_longer(
      cols = ends_with("_mean"),
      names_to = "dimension",
      values_to = "mean_value"
    ) |>
    mutate(
      dimension = str_remove(dimension, "_mean"),
      axis_id = match(dimension, cfg$short),
      axis_label = factor(axis_id, levels = 1:3, labels = cfg$bottom),
      class_label = factor(
        class_label,
        levels = means |> arrange(lpa_class) |> pull(class_label)
      )
    )
}

abb18_legendentext <- function(profil, anteil) {
  paste0(
    stringr::str_wrap(as.character(profil), width = 38), " (",
    formatC(anteil, format = "f", digits = 1, decimal.mark = ","), " %)"
  )
}

make_cross_case <- function(all_means, line_width, point_size) {

  make_panel <- function(study) {
    means <- all_means |> filter(.data$study == .env$study)
    cfg <- study_config[[study]]
    pal <- palette_for(means)

    dat <- profile_long(study, means) |>
      filter(!is.na(axis_id)) |>
      left_join(
        means |> select(lpa_class, pct),
        by = "lpa_class"
      ) |>
      mutate(profile_label_plot = abb18_legendentext(class_label, pct))

    pal_plot <- dat |>
      distinct(profile_label_plot, class_label) |>
      transmute(
        profile_label_plot,
        colour = unname(pal[as.character(class_label)])
      ) |>
      tibble::deframe()

    rect <- tibble(
      xmin = cfg$salient - 0.45,
      xmax = cfg$salient + 0.45,
      ymin = -1,
      ymax = 1
    )

    ggplot(dat, aes(x = axis_id, y = mean_value)) +
      geom_rect(
        data = rect,
        aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
        inherit.aes = FALSE,
        fill = cfg$salient_fill,
        alpha = 0.13
      ) +
      geom_hline(yintercept = 0, linewidth = 0.55, colour = "grey35") +
      geom_line(
        aes(group = lpa_class, colour = profile_label_plot),
        linewidth = line_width,
        lineend = "round"
      ) +
      geom_point(
        aes(colour = profile_label_plot, size = pct),
        alpha = 0.98
      ) +
      scale_colour_manual(values = pal_plot, drop = FALSE) +
      scale_size_continuous(range = c(point_size - 1.5, point_size + 2.5)) +
      scale_x_continuous(
        breaks = 1:3,
        labels = str_replace_all(cfg$top, "Demokratie", "Dimension"),
        expand = expansion(mult = 0)
      ) +
      scale_y_continuous(
        breaks = seq(-1, 1, 0.25),
        labels = label_number(decimal.mark = ",", accuracy = 0.01)
      ) +
      coord_cartesian(
        xlim = c(0.55, 3.45),
        ylim = c(-1, 1),
        clip = "off"
      ) +
      labs(
        title = study_name_map[[study]],
        x = NULL,
        y = if (study == studies[[1]]) "Profilmittelwert" else NULL,
        colour = NULL
      ) +
      theme_minimal(base_size = 18) +
      theme(
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        plot.title = element_text(face = "bold", hjust = 0.5, size = 16),
        axis.text.x = element_text(face = "bold", size = 12, lineheight = 0.9),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        legend.position = "bottom",
        legend.box = "vertical",
        legend.text = element_text(size = 10.5, lineheight = 0.9),
        plot.margin = margin(8, 22, 8, 22)
      ) +
      guides(
        colour = guide_legend(
          ncol = 1,
          override.aes = list(linewidth = line_width, size = point_size)
        ),
        size = "none"
      )
  }

  panels <- map(studies, make_panel)
  grid <- plot_grid(plotlist = panels, nrow = 1, align = "hv", axis = "tb")

  ggdraw() +
    draw_plot(grid, x = 0, y = 0, width = 1, height = 0.90) +
    draw_label(
      "Profilmittelwerte im Fallvergleich",
      x = 0.02,
      y = 0.992,
      hjust = 0,
      vjust = 1,
      fontface = "bold",
      size = 18
    ) +
    draw_label(
      paste(
        "Die Linien verbinden die drei Profilmittelwerte;",
        "die Hinterlegung markiert die jeweils hypothesenrelevante Dimension."
      ),
      x = 0.02,
      y = 0.952,
      hjust = 0,
      vjust = 1,
      size = 14
    )
}


abb18_schreiben <- function(mittelwerte, ausgabeordner) {
  stopifnot(!anyDuplicated(mittelwerte[c("study", "lpa_class")]),
            setequal(unique(mittelwerte$study), studies),
            all(mittelwerte$class_label %in% names(class_colors)),
            all(is.finite(mittelwerte$pct) & mittelwerte$pct > 0 & mittelwerte$pct <= 100))
  for (studie in studies) {
    werte <- mittelwerte[mittelwerte$study == studie, paste0(study_config[[studie]]$short, "_mean")]
    stopifnot(all(is.finite(as.matrix(werte))), all(abs(as.matrix(werte)) <= 1))
  }

  dir.create(ausgabeordner, recursive = TRUE, showWarnings = FALSE)
  datei <- file.path(ausgabeordner, "fig-profilmw-vgl.png")
  ragg::agg_png(datei, width = 16, height = 8.1, units = "in", res = 300, background = "white")
  on.exit(grDevices::dev.off(), add = TRUE)
  grafik <- make_cross_case(mittelwerte, line_width = 2.25, point_size = 6.4)
  g <- diss_editorial_grob(grafik)$grob

  # Die Buchfassung vergrößert ausschließlich die zehn fertig gesetzten
  # Legendentexte. So bleiben Umbrüche, Panelbreiten und Datenpositionen erhalten.
  legendentexte <- abb18_legendentext(mittelwerte$class_label, mittelwerte$pct)
  angepasst <- character()
  schriftgroesse <- function(g) {
    if (inherits(g, "text") && length(g$label) == 1L && g$label %in% legendentexte) {
      stopifnot(g$gp$fontsize == 10.5)
      angepasst <<- c(angepasst, g$label)
      g$gp$fontsize <- 12.5
    }
    if (!is.null(g$grobs)) g$grobs <- lapply(g$grobs, schriftgroesse)
    if (!is.null(g$children)) {
      for (i in seq_along(g$children)) g$children[[i]] <- schriftgroesse(g$children[[i]])
    }
    g
  }
  g <- schriftgroesse(g)
  stopifnot(length(angepasst) == nrow(mittelwerte), setequal(angepasst, legendentexte))
  grid::grid.newpage()
  grid::grid.draw(g)
  invisible(datei)
}

if (sys.nframe() == 0L && !interactive()) {
  argumente <- commandArgs(trailingOnly = TRUE)
  if (length(argumente) != 1L) stop("Bitte genau einen Ausgabeordner angeben.", call. = FALSE)
  source("analysis/_figure_labels.R")
  daten <- readr::read_tsv("referenz/ergebnisse/abb18_profilmittelwerte.tsv", show_col_types = FALSE)
  daten$class_label <- display_profile_label(daten$class_label)
  abb18_schreiben(daten, argumente[[1]])
}
