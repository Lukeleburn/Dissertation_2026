# Die Sammelskripte lassen sich aus der Wurzel der Laufkopie mit Rscript oder
# in RStudio starten. Jeder Abschnitt läuft in einer eigenen R-Sitzung.
baustein_starten <- function(name, abschnitte = NULL) {
  # Beim Start mit source() bleibt der Quellblock ein verzögertes Argument.
  # Der Ablaufplan wählt die Abschnitte für die separaten R-Sitzungen.
  status <- system2("python3", c("replikation.py", "baustein", shQuote(name)))
  if (status != 0L) stop("Baustein fehlgeschlagen: ", name, call. = FALSE)
  invisible(NULL)
}

# Einige Vergleichsmodelle übernehmen einzelne Funktionsdefinitionen aus der
# Hauptanalyse. Der Quelltext kommt aus demselben Abschnitt wie beim Modelllauf.
abschnitt_text <- function(id) {
  ausgabe <- tempfile(fileext = ".R")
  on.exit(base::unlink(ausgabe), add = TRUE)
  status <- system2("python3", c("replikation.py", "quelltext", shQuote(id)), stdout = ausgabe)
  if (status != 0L) stop("R-Abschnitt konnte nicht geladen werden: ", id, call. = FALSE)
  readLines(ausgabe, encoding = "UTF-8", warn = FALSE)
}

abschnitt_ausdruecke <- function(id) {
  parse(text = abschnitt_text(id), encoding = "UTF-8")
}
