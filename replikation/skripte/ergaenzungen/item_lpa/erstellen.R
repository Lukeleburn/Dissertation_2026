# Rscript --vanilla skripte/ergaenzungen/item_lpa/erstellen.R [Laufordner] [--stabilitaet]
# Rscript --vanilla skripte/ergaenzungen/item_lpa/erstellen.R --grafiken Aggregatordner Zielordner
skript <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
programme <- dirname(normalizePath(skript, mustWork = TRUE))
paket <- normalizePath(file.path(programme, "../../.."))
studies <- c("AUT_2017", "GRC_2019", "DEU_2021")
args <- commandArgs(trailingOnly = TRUE)

zeichne_abbildungen <- function(aggregate_dir, ausgabe) {
  dir.create(ausgabe, recursive = TRUE, showWarnings = FALSE)
  for (datei in c("fitvergleich.R", "profilplots.R", "alluvial.R")) {
    sys.source(file.path(programme, datei), envir = new.env(parent = environment()))
  }
}

repliziere <- function(lauf, stabilitaet) {
  lauf <- normalizePath(lauf, mustWork = TRUE)
  # Fallkennungen, Antwortmatrizen und Posteriore bleiben im temporären Verzeichnis.
  arbeit <- tempfile("item-lpa-")
  dir.create(arbeit)
  on.exit(unlink(arbeit, recursive = TRUE), add = TRUE)
  ausgabe <- file.path(arbeit, "aggregate")
  dir.create(ausgabe)
  sys.source(file.path(programme, "itemdaten.R"), envir = environment())
  for (phase in c("raster", "final", if (stabilitaet) "stabilitaet")) {
    befehl <- c("--vanilla", shQuote(file.path(programme, "modelle.R")), phase, shQuote(arbeit))
    status <- system2(file.path(R.home("bin"), "Rscript"), befehl)
    if (status != 0L) stop("Schätzung fehlgeschlagen: ", phase)
  }
  tabellen <- c("modellraster.csv", "deutschland_100_starts.csv", "raster_nach_starts.csv", "finale_auswahl.csv")
  stopifnot(all(file.copy(file.path(arbeit, tabellen), ausgabe)))
  if (stabilitaet) {
    tests <- list.files(file.path(arbeit, "DEU_2021"), "^stabilitaet_G3_M[1236]\\.csv$", full.names=TRUE)
    stopifnot(length(tests) == 4L, all(file.copy(tests, ausgabe)))
  }
  sys.source(file.path(programme, "profilvergleich.R"), envir = environment())
  sys.source(file.path(programme, "grc_diagnose.R"), envir = new.env(parent = environment()))
  zeichne_abbildungen(ausgabe, ausgabe)
  ziel <- file.path(lauf, "outputs", "anhang", "item_lpa")
  dir.create(ziel, recursive = TRUE, showWarnings = FALSE)
  stopifnot(all(file.copy(list.files(ausgabe, full.names = TRUE), ziel, overwrite = TRUE)))
  message("Ergebnisse: ", ziel)
}

if (length(args) && args[1] == "--grafiken") {
  if (length(args) != 3L) stop("--grafiken benötigt Aggregatordner und Zielordner.")
  zeichne_abbildungen(normalizePath(args[2], mustWork = TRUE), args[3])
} else {
  stabilitaet <- "--stabilitaet" %in% args
  pfade <- args[args != "--stabilitaet"]
  if (length(pfade) > 1L || any(startsWith(pfade, "--"))) stop("Erwartet: [Laufordner] [--stabilitaet]")
  repliziere(if (length(pfade)) pfade[1] else ".", stabilitaet)
}
