# Die Originalfunktionen erhalten denselben Datenrahmen wie beim Buchsatz.
# Zusätzlich speichern wir die Zellen vor der Formatierung durch knitr/kableExtra.
druck_zellen <- function(x) {
  ordner <- Sys.getenv("DRUCKTABELLEN_CSV",
                       unset = here::here("outputs", "drucktabellen", "csv"))
  dir.create(ordner, recursive = TRUE, showWarnings = FALSE)
  id <- knitr::opts_current$get("label")
  stopifnot(length(id) == 1L, grepl("^tbl-[a-z0-9-]+$", id))
  utils::write.csv(x, file.path(ordner, paste0(id, ".csv")), row.names = FALSE,
                   fileEncoding = "UTF-8", na = "")
}

druck_kbl <- function(x, ...) {
  druck_zellen(x)
  kableExtra::kbl(x, ...)
}

druck_kable <- function(x, ...) {
  druck_zellen(x)
  knitr::kable(x, ...)
}
