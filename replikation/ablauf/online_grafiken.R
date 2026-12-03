# @schritt grafik-online
# Publikationslayout für neun ältere Rastergrafiken und fünf Parteikontraste.
# Die Modell- und Profiltabellen stammen aus dieser Replikation.
suppressPackageStartupMessages({
  library(tidyverse)
  library(cowplot)
  library(scales)
  library(here)
})
source("ablauf/baustein.R")

# Konstruktion, Farbzuordnung und Länderdefinitionen stammen aus denselben
# R-Abschnitten wie die entsprechenden Ergebnistabellen und Manuskriptgrafiken.
lade_definitionen <- function(abschnitt, namen) {
  umgebung <- new.env(parent = globalenv())
  for (ausdruck in abschnitt_ausdruecke(abschnitt)) {
    if (is.call(ausdruck) && identical(ausdruck[[1]], as.name("<-")) &&
        is.symbol(ausdruck[[2]]) && as.character(ausdruck[[2]]) %in% namen) {
      eval(ausdruck, umgebung)
    }
  }
  fehlt <- setdiff(namen, ls(umgebung))
  if (length(fehlt)) stop(abschnitt, " enthält nicht alle Plotdefinitionen: ", paste(fehlt, collapse = ", "))
  umgebung
}

plots <- lade_definitionen("kontext-02", c(
  "study_name_map", "model_labels_long", "study_config", "class_colors",
  "table_root", "theme_appendix", "read_summary", "read_assignment",
  "profile_palette", "make_posterior_all", "make_dimension_pairs", "save_png"
))
plots$ggsave <- ggplot2::ggsave
parteien <- lade_definitionen("rq3-05", c(
  "VERSION", "DIR_OUT", "country_labels", "weight_labels", "assignment_labels",
  "class_labels", "profile_colors", "make_party_like_plot"
))

# Der spätere redaktionelle Filter wird allein in dieser R-Sitzung für die
# drei Online-Parteigrafiken durch den ursprünglichen ggplot-Druck ersetzt.
stil <- new.env(parent = globalenv())
sys.source("analysis/_figure_style.R", envir = stil)
stil$diss_editorial_draw <- function(plot, filename) print(plot)

ordner <- file.path("outputs", "online_anhang", "grafiken")
dir.create(ordner, recursive = TRUE, showWarnings = FALSE)
bild <- function(n) file.path(ordner, sprintf("S%d.png", n))
laender <- c("GRC_2019", "DEU_2021", "AUT_2017")
parteibild <- c(GRC_2019 = 23L, DEU_2021 = 11L, AUT_2017 = 17L)

for (i in seq_along(laender)) {
  land <- laender[[i]]
  plots$save_png(plots$make_posterior_all(land), bild(2L * i - 1L), height = 8.4)
  plots$save_png(plots$make_dimension_pairs(land), bild(2L * i), height = 9.4)

  bewertungen <- read_csv(file.path(parteien$DIR_OUT, land, "demographic_weighted",
                                    "tables", "02_party_likes_posterior_weighted.csv"),
                           show_col_types = FALSE)
  p <- parteien$make_party_like_plot(bewertungen, land, "demographic_weighted", "posterior")
  stil$save_manuscript_layout_copy(
    p, bild(parteibild[[land]]), original_width = if (land == "AUT_2017") 15.5 else 14.5,
    original_height = 10.5, original_units = "in"
  )
}

# Fünf Kontrastgrafiken wurden mit dem gesonderten Anhangsexport gezeichnet.
# Dessen Ausgabepfad behält das Verzeichnisende für die Größenregeln bei.
# S25 entstand später mit der deutschen CSU-Korrektur im Standardexport rq3-10.
kontrast_dir <- tempfile("online-kontraste-")
dir.create(kontrast_dir)
rquelldatei <- tempfile(fileext = ".R")
writeLines(abschnitt_text("rq3-10"), rquelldatei)
Sys.setenv(DISS_MANUSCRIPT_ONLY = "true", DISS_APPENDIX_CONTRASTS_ONLY = "true",
           DISS_APPENDIX_CONTRASTS_DIR = kontrast_dir)
status <- system2("Rscript", c("--vanilla", shQuote(rquelldatei)))
if (status != 0L) stop("Der Anhangsexport der Parteikontraste ist fehlgeschlagen.")
laender_kontraste <- c("DEU_2021", "AUT_2017", "GRC_2019")
for (n in 26:30) {
  land <- laender_kontraste[[(n - 25L) %/% 2L + 1L]]
  datei <- if (n %% 2L == 0L) "vote_current_previous_contrasts.png" else "closeness_best_contrasts.png"
  quelle <- file.path(kontrast_dir, "06_02_PLOT_NOMINAL_PARTY_RESULTS_ALL_CASES_v7", land,
                      "demographic_weighted", "P2", "combined_plots", datei)
  if (!file.copy(quelle, bild(n), overwrite = TRUE)) stop("Konnte S", n, " nicht ausgeben.")
}
unlink(c(kontrast_dir, rquelldatei), recursive = TRUE)
# @ende
