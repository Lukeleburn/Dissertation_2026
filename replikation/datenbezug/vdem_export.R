# Das V-Dem-Datenobjekt aus dem fixierten vdemdata-Commit als RDS speichern.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
archiv <- new.env(parent = emptyenv())
stopifnot(identical(load(args[1], envir = archiv), "vdem"))
saveRDS(archiv$vdem, args[2], version = 3, compress = "gzip")
