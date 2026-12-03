# Einheitliche Endgroessen fuer bestehende Dissertationsplots
#
# Dieses Hilfsskript veraendert bewusst KEIN Plotdesign. Farben, Skalen,
# Hintergruende, Rasterlinien, Ausrichtung, Schriftfamilien und Legendenpositionen
# stammen weiterhin aus dem jeweiligen Analyseskript. Redaktionelle Textregeln
# werden getrennt in _figure_labels.R auf die Manuskriptexporte angewendet.

stopifnot(requireNamespace("ggplot2", quietly = TRUE))

# Sprachliche Regeln sind von Größen-/Layoutregeln getrennt.
.label_file <- file.path(if (dir.exists("analysis")) "analysis" else ".", "_figure_labels.R")
source(.label_file)
rm(.label_file)

DISS_FIGURE <- list(
  width_mm = 155,
  dpi = 600,
  font_pt = c(
    title = 7.5,
    subtitle = 5.5,
    axis_title = 6,
    axis_text = 6,
    legend_title = 6,
    legend_text = 5.5,
    facet = 5.5,
    annotation = 5.5,
    panel_tag = 7,
    caption = 6.25
  )
)

.figure_override_candidates <- c(
  file.path(getwd(), "analysis", "_figure_overrides.R"),
  file.path(getwd(), "_figure_overrides.R")
)
.figure_override_file <- .figure_override_candidates[
  file.exists(.figure_override_candidates)
]
if (length(.figure_override_file)) {
  sys.source(.figure_override_file[[1]], envir = environment())
}
if (!exists("DISS_FIGURE_RULES", inherits = FALSE)) {
  DISS_FIGURE_RULES <- list()
}
rm(.figure_override_candidates, .figure_override_file)

diss_resolve_figure_style <- function(filename) {
  path <- gsub("\\\\", "/", normalizePath(filename, mustWork = FALSE))
  resolved <- list(
    font_pt = DISS_FIGURE$font_pt,
    harmonize_text_geoms = TRUE,
    text_geom_reference_mm = NULL,
    height_multiplier = 1,
    matched_rules = character(0)
  )

  for (rule in DISS_FIGURE_RULES) {
    if (!isTRUE(grepl(rule$pattern, path, perl = TRUE))) next
    if (!is.null(rule$font_pt)) {
      resolved$font_pt[names(rule$font_pt)] <- rule$font_pt
    }
    if (!is.null(rule$harmonize_text_geoms)) {
      resolved$harmonize_text_geoms <- isTRUE(rule$harmonize_text_geoms)
    }
    if (!is.null(rule$text_geom_reference_mm)) {
      resolved$text_geom_reference_mm <- rule$text_geom_reference_mm
    }
    if (!is.null(rule$height_multiplier)) {
      resolved$height_multiplier <- rule$height_multiplier
    }
    resolved$matched_rules <- c(resolved$matched_rules, rule$name)
  }
  resolved
}

# Einheitliche Absatzlogik fuer interne Plot-Captions. Jeder Eintrag ist ein
# semantischer Absatz; nur wirklich zu lange Absaetze werden automatisch
# umbrochen.
diss_wrap_caption <- function(paragraphs, width = 128) {
  paragraphs <- paragraphs[!is.na(paragraphs) & nzchar(paragraphs)]
  paste(
    vapply(
      paragraphs,
      function(x) stringr::str_wrap(x, width = width),
      character(1)
    ),
    collapse = "\n"
  )
}

diss_manuscript_only_mode <- function() {
  tolower(Sys.getenv("DISS_MANUSCRIPT_ONLY", "false")) %in% c("1", "true", "yes")
}

diss_is_project_output_path <- function(
    path,
    project_root = diss_project_root()) {
  if (!is.character(path) || length(path) != 1L || !nzchar(path)) return(FALSE)
  path_absolute <- normalizePath(path, mustWork = FALSE)
  outputs_root <- normalizePath(file.path(project_root, "outputs"), mustWork = FALSE)
  identical(path_absolute, outputs_root) ||
    startsWith(path_absolute, paste0(outputs_root, .Platform$file.sep))
}

# Im einmaligen Migrationsmodus werden analytische Tabellen, Modelle und Logs
# unter outputs/ nicht erneut geschrieben. Dateien ausserhalb von outputs/ –
# insbesondere temporaere Skripte – funktionieren weiterhin normal.
diss_write_csv <- function(x, file, ...) {
  if (diss_manuscript_only_mode() && diss_is_project_output_path(file)) {
    message("Migrationsmodus, CSV unveraendert: ", file)
    return(invisible(x))
  }
  readr::write_csv(x, file, ...)
}

diss_saveRDS <- function(object, file = "", ascii = FALSE, version = NULL,
                         compress = TRUE, refhook = NULL) {
  if (diss_manuscript_only_mode() && diss_is_project_output_path(file)) {
    message("Migrationsmodus, RDS unveraendert: ", file)
    return(invisible(NULL))
  }
  base::saveRDS(
    object = object,
    file = file,
    ascii = ascii,
    version = version,
    compress = compress,
    refhook = refhook
  )
}

diss_writeLines <- function(text, con = stdout(), sep = "\n", useBytes = FALSE) {
  if (
    diss_manuscript_only_mode() &&
    is.character(con) && length(con) == 1L &&
    diss_is_project_output_path(con)
  ) {
    message("Migrationsmodus, Textdatei unveraendert: ", con)
    return(invisible(NULL))
  }
  base::writeLines(text = text, con = con, sep = sep, useBytes = useBytes)
}

diss_write.csv <- function(x, file = "", ...) {
  if (diss_manuscript_only_mode() && diss_is_project_output_path(file)) {
    message("Migrationsmodus, CSV unveraendert: ", file)
    return(invisible(x))
  }
  utils::write.csv(x = x, file = file, ...)
}

# Auch direkte Mehrseiten-PDF-Geräte dürfen analytische Alt-Exporte im
# Manuskriptmodus nicht überschreiben. pdf(NULL) zeichnet ohne Ausgabedatei.
diss_pdf <- function(file = ifelse(onefile, "Rplots.pdf", "Rplot%03d.pdf"),
                     ..., onefile=TRUE) {
  if (diss_manuscript_only_mode() && diss_is_project_output_path(file)) {
    message("Migrationsmodus, PDF unveraendert: ", file)
    return(grDevices::pdf(file=NULL, ..., onefile=onefile))
  }
  grDevices::pdf(file=file, ..., onefile=onefile)
}

# Schuetzt im Migrationsmodus bestehende Projektoutputs auch vor Skripten, die
# bei OVERWRITE_OUTPUTS = TRUE ihre Zielordner vor dem Plotten leeren. Temporaere
# Dateien und Pfade ausserhalb von outputs/ koennen weiterhin geloescht werden.
diss_unlink <- function(x, recursive = FALSE, force = FALSE, expand = TRUE) {
  if (!diss_manuscript_only_mode() || !length(x)) {
    return(base::unlink(x, recursive = recursive, force = force, expand = expand))
  }

  protected <- vapply(
    x,
    diss_is_project_output_path,
    logical(1)
  )
  if (any(protected)) {
    message(
      "Migrationsmodus, bestehende Outputs nicht geloescht: ",
      paste(x[protected], collapse = ", ")
    )
  }
  if (any(!protected)) {
    return(base::unlink(
      x[!protected], recursive = recursive, force = force, expand = expand
    ))
  }
  invisible(0L)
}

# Incomplete ggplot2 theme: setzt ausschliesslich Schriftgroessen.
# Bereits definierte Eigenschaften wie face, colour, angle, hjust, family,
# margin und lineheight bleiben durch das Theme-Merging erhalten.
theme_dissertation_sizes <- function(
    title = DISS_FIGURE$font_pt[["title"]],
    subtitle = DISS_FIGURE$font_pt[["subtitle"]],
    axis_title = DISS_FIGURE$font_pt[["axis_title"]],
    axis_text = DISS_FIGURE$font_pt[["axis_text"]],
    legend_title = DISS_FIGURE$font_pt[["legend_title"]],
    legend_text = DISS_FIGURE$font_pt[["legend_text"]],
    facet = DISS_FIGURE$font_pt[["facet"]],
    panel_tag = DISS_FIGURE$font_pt[["panel_tag"]],
    caption = DISS_FIGURE$font_pt[["caption"]],
    multiplier = 1) {
  stopifnot(is.numeric(multiplier), length(multiplier) == 1L, multiplier > 0)
  ggplot2::theme(
    plot.title = ggplot2::element_text(size = title * multiplier),
    plot.subtitle = ggplot2::element_text(size = subtitle * multiplier),
    plot.caption = ggplot2::element_text(size = caption * multiplier),
    plot.tag = ggplot2::element_text(size = panel_tag * multiplier),
    axis.title = ggplot2::element_text(size = axis_title * multiplier),
    axis.title.x = ggplot2::element_text(size = axis_title * multiplier),
    axis.title.y = ggplot2::element_text(size = axis_title * multiplier),
    axis.text = ggplot2::element_text(size = axis_text * multiplier),
    axis.text.x = ggplot2::element_text(size = axis_text * multiplier),
    axis.text.y = ggplot2::element_text(size = axis_text * multiplier),
    legend.title = ggplot2::element_text(size = legend_title * multiplier),
    legend.text = ggplot2::element_text(size = legend_text * multiplier),
    strip.text = ggplot2::element_text(size = facet * multiplier),
    strip.text.x = ggplot2::element_text(size = facet * multiplier),
    strip.text.y = ggplot2::element_text(size = facet * multiplier)
  )
}

# Alias mit explizitem Namen fuer das Anwenden am Ende einer bestehenden
# ggplot-Kette: p <- p + dissertation_size_layer()
dissertation_size_layer <- theme_dissertation_sizes

# geom_text()/geom_label() erwarten die Textgroesse in mm statt pt.
# Beispiel: geom_text(..., size = dissertation_geom_text_size("annotation"))
dissertation_geom_text_size <- function(
    role = c("annotation", "axis_text", "facet", "panel_tag", "caption")) {
  role <- match.arg(role)
  unname(DISS_FIGURE$font_pt[[role]] / ggplot2::.pt)
}

height_mm_from_original <- function(
    original_width,
    original_height,
    width_mm = DISS_FIGURE$width_mm) {
  stopifnot(
    is.numeric(original_width), length(original_width) == 1L,
    is.numeric(original_height), length(original_height) == 1L,
    original_width > 0, original_height > 0,
    is.numeric(width_mm), length(width_mm) == 1L, width_mm > 0
  )
  width_mm * original_height / original_width
}

diss_project_root <- function(start = getwd()) {
  current <- normalizePath(start, mustWork = TRUE)
  repeat {
    if (file.exists(file.path(current, "DISS_2026.Rproj"))) return(current)
    parent <- dirname(current)
    if (identical(parent, current)) break
    current <- parent
  }
  stop("Projektwurzel mit 'DISS_2026.Rproj' nicht gefunden.")
}

manuscript_figure_path <- function(
    original_file,
    project_root = diss_project_root()) {
  original_absolute <- if (grepl("^/", original_file)) {
    normalizePath(original_file, mustWork = FALSE)
  } else {
    normalizePath(file.path(getwd(), original_file), mustWork = FALSE)
  }
  outputs_root <- normalizePath(file.path(project_root, "outputs"), mustWork = FALSE)
  prefix <- paste0(outputs_root, .Platform$file.sep)
  if (!startsWith(original_absolute, prefix)) return(NA_character_)

  relative <- substring(original_absolute, nchar(prefix) + 1L)
  file.path(project_root, "figures", "manuscript", relative)
}

.diss_figure_cache <- new.env(parent = emptyenv())

referenced_figure_paths <- function(
    project_root = diss_project_root(),
    refresh = FALSE) {
  editorial_inventory <- Sys.getenv("DISS_EDITORIAL_INVENTORY", "")
  if (nzchar(editorial_inventory)) {
    inv <- jsonlite::fromJSON(editorial_inventory)
    return(unique(c(inv$source, inv$target,
      sub("/figures/manuscript/", "/outputs/", inv$target, fixed=TRUE))))
  }
  if (!refresh && exists("paths", envir = .diss_figure_cache, inherits = FALSE)) {
    return(get("paths", envir = .diss_figure_cache, inherits = FALSE))
  }
  inventory <- utils::read.delim(
    file.path(project_root, "ablauf", "abbildungen.tsv"),
    stringsAsFactors = FALSE
  )
  # Nur paketrelative Pfade. Die Zielverzeichnisse existieren beim ersten Lauf noch nicht.
  targets <- file.path(project_root, inventory$manuskriptpfad)
  originals <- file.path(project_root, sub("^figures/manuscript/", "outputs/", inventory$manuskriptpfad))
  paths <- unique(c(targets, originals))
  assign("paths", paths, envir = .diss_figure_cache)
  paths
}

is_referenced_figure <- function(
    original_file,
    project_root = diss_project_root()) {
  original_absolute <- normalizePath(original_file, mustWork = FALSE)
  original_absolute %in% referenced_figure_paths(project_root)
}

.standardize_text_layers <- function(
    plot,
    multiplier = 1,
    font_pt = DISS_FIGURE$font_pt,
    text_geom_reference_mm = NULL) {
  text_classes <- c("GeomText", "GeomLabel", "GeomTextRepel", "GeomLabelRepel")
  if (inherits(plot, "ggplot")) {
    for (i in seq_along(plot$layers)) {
      layer <- plot$layers[[i]]
      is_text <- any(vapply(text_classes, function(class) inherits(layer$geom, class), logical(1)))
      if (!is_text) next

      layer_maps_size <- !is.null(layer$mapping$size) || !is.null(plot$mapping$size)
      if (!layer_maps_size) {
        relative_factor <- 1
        explicit_size <- layer$aes_params$size
        if (
          !is.null(text_geom_reference_mm) &&
          is.numeric(explicit_size) && length(explicit_size) == 1L &&
          is.finite(explicit_size) && explicit_size > 0
        ) {
          relative_factor <- explicit_size / text_geom_reference_mm
        }
        plot$layers[[i]]$aes_params$size <-
          unname(font_pt[["annotation"]] / ggplot2::.pt) *
          multiplier * relative_factor
      }
    }
  }

  if (inherits(plot, "patchwork") && length(plot$patches$plots)) {
    plot$patches$plots <- lapply(
      plot$patches$plots,
      .standardize_text_layers,
      multiplier = multiplier,
      font_pt = font_pt,
      text_geom_reference_mm = text_geom_reference_mm
    )
  }
  plot
}

apply_dissertation_sizes <- function(
    plot,
    harmonize_text_geoms = TRUE,
    multiplier = 1,
    font_pt = DISS_FIGURE$font_pt,
    text_geom_reference_mm = NULL) {
  if (isTRUE(harmonize_text_geoms)) {
    plot <- .standardize_text_layers(
      plot,
      multiplier = multiplier,
      font_pt = font_pt,
      text_geom_reference_mm = text_geom_reference_mm
    )
  }
  if (inherits(plot, "patchwork")) {
    apply_theme_to_plot_tree(
      plot,
      multiplier = multiplier,
      font_pt = font_pt
    )
  } else {
    plot + .size_theme_preserving_blanks(
      plot,
      multiplier = multiplier,
      font_pt = font_pt
    )
  }
}

# Entfernt Groessenvorgaben fuer Textelemente, die im bestehenden Plot bewusst
# mit element_blank() ausgeblendet sind. Damit kann der reine Groessen-Layer
# weder Achsen, Titel noch Legendentexte unbeabsichtigt wieder einblenden.
.size_theme_preserving_blanks <- function(
    plot,
    multiplier = 1,
    font_pt = DISS_FIGURE$font_pt) {
  size_theme <- theme_dissertation_sizes(
    title = font_pt[["title"]],
    subtitle = font_pt[["subtitle"]],
    axis_title = font_pt[["axis_title"]],
    axis_text = font_pt[["axis_text"]],
    legend_title = font_pt[["legend_title"]],
    legend_text = font_pt[["legend_text"]],
    facet = font_pt[["facet"]],
    panel_tag = font_pt[["panel_tag"]],
    caption = font_pt[["caption"]],
    multiplier = multiplier
  )
  text_elements <- names(size_theme)[
    vapply(size_theme, inherits, logical(1), what = "element_text")
  ]

  for (element_name in text_elements) {
    existing_element <- tryCatch(
      ggplot2::calc_element(element_name, plot$theme),
      error = function(e) plot$theme[[element_name]]
    )
    if (inherits(existing_element, "element_blank")) {
      size_theme[[element_name]] <- NULL
    }
  }
  size_theme
}

# Patchwork speichert die Teilplots rekursiv in patches$plots. Das direkte
# `patchwork & theme` ist nicht mit allen installierten Patchwork/S7-Versionen
# kompatibel; die rekursive Variante setzt denselben reinen Größen-Layer auf
# jeden Teilplot und erhält die bestehende Komposition.
apply_theme_to_plot_tree <- function(
    plot,
    multiplier = 1,
    font_pt = DISS_FIGURE$font_pt) {
  if (inherits(plot, "patchwork") && length(plot$patches$plots)) {
    plot$patches$plots <- lapply(
      plot$patches$plots,
      apply_theme_to_plot_tree,
      multiplier = multiplier,
      font_pt = font_pt
    )
  }
  if (inherits(plot, "patchwork")) {
    annotation_theme <- plot$patches$annotation$theme
    if (is.null(annotation_theme)) annotation_theme <- ggplot2::theme()
    plot$patches$annotation$theme <- annotation_theme +
      theme_dissertation_sizes(
        title = font_pt[["title"]],
        subtitle = font_pt[["subtitle"]],
        axis_title = font_pt[["axis_title"]],
        axis_text = font_pt[["axis_text"]],
        legend_title = font_pt[["legend_title"]],
        legend_text = font_pt[["legend_text"]],
        facet = font_pt[["facet"]],
        panel_tag = font_pt[["panel_tag"]],
        caption = font_pt[["caption"]],
        multiplier = multiplier
      )
  }
  plot + .size_theme_preserving_blanks(
    plot,
    multiplier = multiplier,
    font_pt = font_pt
  )
}

.dimension_to_inches <- function(value, units, dpi = 300) {
  switch(
    units,
    "in" = value,
    "cm" = value / 2.54,
    "mm" = value / 25.4,
    "px" = value / dpi,
    stop("Unbekannte Einheit: ", units)
  )
}

save_manuscript_layout_copy <- function(
    plot,
    filename,
    original_width,
    original_height,
    original_units = c("in", "cm", "mm", "px"),
    original_dpi = 300,
    target_width_mm = DISS_FIGURE$width_mm,
    target_dpi = DISS_FIGURE$dpi,
    harmonize_text_geoms = NULL,
    bg = NULL) {
  filename <- diss_editorial_target(filename)
  if (is.na(filename)) return(invisible(NULL))
  original_units <- match.arg(original_units)
  width_in <- .dimension_to_inches(original_width, original_units, original_dpi)
  height_in <- .dimension_to_inches(original_height, original_units, original_dpi)
  target_width_in <- target_width_mm / 25.4
  target_pixel_width <- round(target_width_in * target_dpi)
  render_dpi <- target_pixel_width / width_in
  size_multiplier <- width_in / target_width_in
  figure_style <- diss_resolve_figure_style(filename)
  if (is.null(harmonize_text_geoms)) {
    harmonize_text_geoms <- figure_style$harmonize_text_geoms
  }

  plot <- apply_dissertation_sizes(
    plot,
    harmonize_text_geoms = harmonize_text_geoms,
    multiplier = size_multiplier,
    font_pt = figure_style$font_pt,
    text_geom_reference_mm = figure_style$text_geom_reference_mm
  )

  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  target_pixel_height <- round(
    target_pixel_width * height_in / width_in * figure_style$height_multiplier
  )
  device_background <- bg
  if (is.null(device_background)) {
    device_background <- tryCatch(
      ggplot2::calc_element("plot.background", plot$theme)$fill,
      error = function(e) NULL
    )
    if (is.null(device_background) || is.na(device_background)) {
      device_background <- "transparent"
    }
  }

  # Direkter Pixel-Device-Aufruf statt ggsave(units = "px"). Letzteres kann
  # bei nicht-ganzzahliger Render-DPI je nach Device um einen Pixel abrunden.
  if (requireNamespace("ragg", quietly = TRUE)) {
    ragg::agg_png(
      filename = filename,
      width = target_pixel_width,
      height = target_pixel_height,
      units = "px",
      res = render_dpi,
      background = device_background
    )
  } else {
    grDevices::png(
      filename = filename,
      width = target_pixel_width,
      height = target_pixel_height,
      units = "px",
      res = render_dpi,
      bg = device_background,
      type = "cairo"
    )
  }
  tryCatch(
    diss_editorial_draw(plot, filename),
    finally = grDevices::dev.off()
  )

  invisible(normalizePath(filename))
}

save_dissertation_figure <- function(
    plot,
    filename,
    height_mm = NULL,
    original_width = NULL,
    original_height = NULL,
    width_mm = DISS_FIGURE$width_mm,
    dpi = DISS_FIGURE$dpi,
    harmonize_text_sizes = TRUE,
    harmonize_text_geoms = TRUE,
    also_pdf = FALSE,
    bg = NULL) {
  filename <- diss_editorial_target(filename)
  if (is.na(filename)) return(invisible(NULL))
  if (is.null(height_mm)) {
    if (is.null(original_width) || is.null(original_height)) {
      stop(
        "Bitte 'height_mm' oder 'original_width' und 'original_height' angeben. ",
        "Letztere erhalten das bisherige Seitenverhaeltnis."
      )
    }
    height_mm <- height_mm_from_original(
      original_width = original_width,
      original_height = original_height,
      width_mm = width_mm
    )
  }

  if (isTRUE(harmonize_text_sizes)) {
    plot <- apply_dissertation_sizes(
      plot,
      harmonize_text_geoms = harmonize_text_geoms
    )
  }

  extension <- tolower(tools::file_ext(filename))
  if (!nzchar(extension)) filename <- paste0(filename, ".png")
  if (tolower(tools::file_ext(filename)) != "png") {
    stop("'filename' muss auf .png enden.")
  }

  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  png_device <- if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png"

  diss_editorial_ggsave(
    filename = filename,
    plot = plot,
    width = width_mm,
    height = height_mm,
    units = "mm",
    dpi = dpi,
    bg = bg,
    limitsize = FALSE
  )

  pdf_file <- NA_character_
  if (isTRUE(also_pdf)) {
    pdf_file <- sub("\\.png$", ".pdf", filename, ignore.case = TRUE)
    pdf_device <- if (identical(Sys.info()[["sysname"]], "Darwin") && isTRUE(capabilities("aqua"))) {
      function(filename, width, height, ...) {
        grDevices::quartz(file = filename, type = "pdf", width = width, height = height, ...)
      }
    } else {
      grDevices::cairo_pdf
    }
    ggplot2::ggsave(
      filename = pdf_file,
      plot = plot,
      device = pdf_device,
      width = width_mm,
      height = height_mm,
      units = "mm",
      bg = bg,
      limitsize = FALSE
    )
  }

  invisible(c(
    png = normalizePath(filename),
    pdf = if (!is.na(pdf_file)) normalizePath(pdf_file) else NA_character_
  ))
}

# Drop-in-Ersatz fuer ggsave(): schreibt zunaechst den bisherigen Output mit
# unveraenderten Argumenten und erzeugt danach – nur fuer im Manuskript
# referenzierte PNGs – eine harmonisierte Kopie im gespiegelten Zielbaum.
ggsave_with_manuscript_copy <- function(
    filename,
    plot = ggplot2::get_last_plot(),
    device = NULL,
    path = NULL,
    scale = 1,
    width = NA,
    height = NA,
    units = c("in", "cm", "mm", "px"),
    dpi = 300,
    limitsize = TRUE,
    bg = NULL,
    create.dir = FALSE,
    ...,
    manuscript_only_referenced = TRUE,
    manuscript_enabled = TRUE,
    manuscript_plot = plot) {
  manuscript_only_mode <- diss_manuscript_only_mode()

  if (!manuscript_only_mode) {
    ggplot2::ggsave(
      filename = filename,
      plot = plot,
      device = device,
      path = path,
      scale = scale,
      width = width,
      height = height,
      units = units,
      dpi = dpi,
      limitsize = limitsize,
      bg = bg,
      create.dir = create.dir,
      ...
    )
  }

  if (!isTRUE(manuscript_enabled)) return(invisible(filename))
  original_file <- if (is.null(path)) filename else file.path(path, filename)
  if (tolower(tools::file_ext(original_file)) != "png") return(invisible(filename))

  project_root <- diss_project_root()
  original_absolute <- normalizePath(original_file, mustWork = FALSE)
  if (isTRUE(manuscript_only_referenced) && !is_referenced_figure(original_absolute, project_root)) {
    return(invisible(filename))
  }

  target_file <- manuscript_figure_path(original_absolute, project_root)
  if (is.na(target_file)) return(invisible(filename))

  ratio_width <- suppressWarnings(as.numeric(width))
  ratio_height <- suppressWarnings(as.numeric(height))
  used_pixel_fallback <- FALSE
  if (
    length(ratio_width) != 1L || length(ratio_height) != 1L ||
    !is.finite(ratio_width) || !is.finite(ratio_height) ||
    ratio_width <= 0 || ratio_height <= 0
  ) {
    if (!requireNamespace("magick", quietly = TRUE)) {
      stop("Fuer Exporte ohne explizite Breite/Hoehe wird das Paket 'magick' benoetigt.")
    }
    info <- magick::image_info(magick::image_read(original_absolute))
    ratio_width <- info$width[[1]]
    ratio_height <- info$height[[1]]
    used_pixel_fallback <- TRUE
  }

  selected_units <- if (used_pixel_fallback) "px" else match.arg(units)
  save_manuscript_layout_copy(
    plot = manuscript_plot,
    filename = target_file,
    original_width = ratio_width,
    original_height = ratio_height,
    original_units = selected_units,
    original_dpi = dpi,
    bg = bg
  )

  message("Manuskriptkopie: ", target_file)
  invisible(filename)
}
