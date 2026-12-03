# Optionaler Import aus dem Datenpaket, falls die archivierte RDS-Datei fehlt.
# Paketquelle: vdeminstitute/vdemdata, Version 16.0,
# Commit f4dd26922e658442524dfd954bf14f7ebe622d5d.
target <- here::here("data", "raw", "vdem_full.rds")
if (file.exists(target)) {
  message("Der archivierte V-Dem-Datensatz liegt vor: ", target)
} else {
  if (!requireNamespace("vdemdata", quietly = TRUE)) {
    stop("Für den optionalen Import wird das R-Paket vdemdata 16.0 benötigt.")
  }
  if (as.character(utils::packageVersion("vdemdata")) != "16.0") {
    stop("Der Datensatz der Arbeit stammt aus vdemdata 16.0.")
  }
  source_data <- new.env()
  utils::data("vdem", package = "vdemdata", envir = source_data)
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
  saveRDS(source_data$vdem, target)
}
