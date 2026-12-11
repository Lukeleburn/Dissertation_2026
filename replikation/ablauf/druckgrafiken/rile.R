# RILE-Druckgrafiken aus der Manifesto Data Collection 2025a.
# Lehmann et al. (2025), https://doi.org/10.25522/manifesto.mpds.2025a
# Aus der Paketwurzel: Rscript --vanilla ablauf/druckgrafiken/rile.R ZIEL [CSV_ODER_RDS]
# In kontext-08 übernimmt rile_druck_exportieren() die bereits harmonisierten Daten.

rile_einlesen <- function(datei, parteinamen) {
  if (!file.exists(datei)) {
    stop("Eingabedatei fehlt: ", datei, ". Hinweise zum Originaldownload in datenbezug/README.md.")
  }
  endung <- tolower(tools::file_ext(datei))
  if (endung == "csv") {
    daten <- utils::read.csv(datei, check.names = FALSE, fileEncoding = "UTF-8",
                             na.strings = c("", "NA"), stringsAsFactors = FALSE)
    if (!all(c("datasetversion", "party", "edate", "countryname", "partyabbrev", "rile") %in% names(daten)) ||
        !identical(unique(daten$datasetversion), "2025a")) {
      stop("Erwartet wird die Originaldatei MPDataset_MPDS2025a.csv (Dataset, Version 2025a).")
    }
    # Im Schnelllauf ersetzen ausschließlich die Kennungen der in kontext-07
    # ausgewählten Parteien die Verknüpfung mit den CSES-Parteien. Einschließlich
    # der dort ergänzten PASOK und ANEL. Alle RILE-Werte kommen aus der Original-CSV.
    kennungen <- c(
      42110L, 42120L, 42320L, 42420L, 42430L, 42520L, # Österreich
      41113L, 41223L, 41320L, 41420L, 41521L, 41953L, # Deutschland
      34210L, 34212L, 34215L, 34313L, 34315L, 34511L, 34711L, 34720L, 34730L # Griechenland
    )
    daten <- daten[daten$party %in% kennungen, ]
    daten$edate <- as.Date(daten$edate, format = "%d/%m/%Y")
    daten$election_year <- as.integer(format(daten$edate, "%Y"))
  } else if (endung == "rds") {
    daten <- as.data.frame(readRDS(datei))
    benoetigt <- c("election_study_id", "election_year", "edate", "countryname", "partyabbrev", "rile")
    if (!all(benoetigt %in% names(daten))) stop("Erwartet wird marpor_merged.rds aus kontext-07.")
    daten <- daten[daten$election_study_id %in% c("AUT_2017", "DEU_2021", "GRC_2019"), ]
  } else {
    stop("Als Eingabe eine Manifesto-2025a-CSV oder die zusammengeführte RDS angeben.")
  }
  gueltig <- daten$election_year >= 2000 & daten$election_year <= 2025 & daten$partyabbrev != "EK"
  daten <- daten[which(gueltig), ]
  harmonisiert <- unname(parteinamen[as.character(daten$partyabbrev)])
  daten$party_harm <- ifelse(is.na(harmonisiert), as.character(daten$partyabbrev), harmonisiert)
  daten
}

rile_druck_exportieren <- function(daten, laender, wahltermine, farben, ziel,
                                   quartz = identical(Sys.info()[["sysname"]], "Darwin") &&
                                     isTRUE(capabilities("aqua"))) {
  # Quartz/Helvetica entspricht der Druckfassung. Auf Systemen ohne Quartz
  # verwendet das PDF-Gerät Helvetica als PDF-Standardschrift.
  dateikuerzel <- c(AUT = "aut", GRC = "grc", DEU = "ger")
  daten <- as.data.frame(daten)
  daten$edate <- as.Date(daten$edate)
  if (!dir.exists(ziel) && !dir.create(ziel, recursive = TRUE)) stop("Zielordner nicht verfügbar: ", ziel)
  temporaer <- tempfile(pattern = ".rile-", tmpdir = ziel)
  if (!dir.create(temporaer)) stop("Temporärer Exportordner konnte nicht angelegt werden.")
  on.exit(unlink(temporaer, recursive = TRUE), add = TRUE)
  dateien <- paste0("fig-rile-", dateikuerzel, ".pdf")
  for (code in names(dateikuerzel)) {
    land <- daten[daten$countryname == laender[[code]], ]
    wahl <- as.Date(wahltermine[[code]], origin = "1970-01-01")
    name <- paste0("fig-rile-", dateikuerzel[[code]], ".pdf")
    rile_land_zeichnen(land, wahl, farben, file.path(temporaer, name), quartz)
  }
  for (name in dateien) {
    if (!file.rename(file.path(temporaer, name), file.path(ziel, name))) {
      stop("PDF konnte nicht an den Zielort geschrieben werden: ", file.path(ziel, name))
    }
  }
  invisible(file.path(ziel, dateien))
}

rile_land_zeichnen <- function(daten, wahl, farben, datei, quartz) {
  termine <- sort(unique(daten$edate))
  parteien <- sort(unique(as.character(daten$party_harm[!is.na(daten$rile)])))
  if (!(wahl %in% termine) || length(termine) < 2 || !length(parteien) ||
      !all(parteien %in% names(farben)) || anyDuplicated(daten[, c("party_harm", "edate")])) {
    stop("Wahltermine und Parteizuordnungen prüfen: ", basename(datei))
  }
  wahlwerte <- vapply(parteien, function(partei) {
    wert <- daten$rile[daten$party_harm == partei & daten$edate == wahl]
    if (length(wert)) wert[[1L]] else NA_real_
  }, numeric(1))
  parteien <- parteien[order(-wahlwerte, names(wahlwerte), na.last = TRUE)]
  formen <- setNames(rep(c(21, 22, 24, 23, 25), length.out = length(parteien)), parteien)

  breite <- 495
  hoehe <- 276
  if (quartz) {
    grDevices::quartz(type = "pdf", file = datei, width = breite / 72, height = hoehe / 72,
                      family = "Helvetica", bg = "white")
  } else {
    grDevices::pdf(file = datei, width = breite / 72, height = hoehe / 72,
                   family = "Helvetica", paper = "special", bg = "white",
                   encoding = "WinAnsi.enc", useDingbats = FALSE)
  }
  if (grDevices::dev.cur() == 1L) stop("PDF-Gerät konnte nicht geöffnet werden.")
  on.exit(grDevices::dev.off(), add = TRUE)
  grid::grid.newpage()

  # Satzmaße in PDF-Punkten, vertikale Koordinaten vom oberen Rand aus.
  punkt <- function(x) grid::unit(x, "bigpts")
  tinte <- "#202B32"
  grau <- "#465861"
  raster <- "#D8DFE1"
  text <- function(x, y, label, groesse = 9, farbe = tinte, ausrichtung = "left", schrift = 1) {
    grid::grid.text(label, punkt(x), punkt(hoehe - y), just = c(ausrichtung, "centre"),
                    gp = grid::gpar(fontfamily = "Helvetica", fontsize = groesse, col = farbe,
                                    fontface = schrift, lineheight = .94))
  }
  linie <- function(x1, y1, x2, y2, farbe = raster, staerke = .6, typ = 1) {
    grid::grid.segments(punkt(x1), punkt(hoehe - y1), punkt(x2), punkt(hoehe - y2),
                        gp = grid::gpar(col = farbe, lwd = staerke, lty = typ, lineend = "butt"))
  }
  symbol <- function(x, y, farbe, form, radius) {
    umriss <- if (farbe %in% c("#FFED00", "#62C3D0", "#88B626", "#71B244", "#4DC480")) "#687581" else farbe
    grid::grid.points(punkt(x), punkt(hoehe - y), pch = form, size = punkt(radius * 2),
                      gp = grid::gpar(col = umriss, fill = farbe, lwd = .9))
  }
  zahl <- function(z, stellen = 0) chartr(".", ",", formatC(z, digits = stellen, format = "f", decimal.mark = "."))
  links <- 27
  rechts <- 334
  oben <- 53
  unten <- 214
  x <- function(i) links + (rechts - links) * (i - 1) / (length(termine) - 1)
  y <- function(z) unten - (unten - oben) * (z + 75) / 150

  text(7, 11, "Programmatische Links-Rechts-Position", 11.5, schrift = 2)
  text(7, 27, "Negative RILE-Werte stehen für eine eher linke, positive für eine eher rechte Position.", 8.9, grau)
  wahl_x <- x(match(wahl, termine))
  grid::grid.rect(punkt(wahl_x), punkt(hoehe - (oben + unten) / 2), punkt(6), punkt(unten - oben),
                  gp = grid::gpar(fill = "#E7ECED", col = NA, lwd = .6))
  linie(wahl_x, oben, wahl_x, unten, "#849097", .7, "33")
  for (wert in seq(-75, 75, 25)) {
    linie(links, y(wert), rechts, y(wert), if (wert == 0) "#798B90" else raster, if (wert == 0) 1.5 else .6)
    text(links - 4, y(wert), zahl(wert), 8.1, grau, "right")
  }

  for (partei in parteien) {
    reihe <- daten[daten$party_harm == partei & !is.na(daten$rile), ]
    reihe <- reihe[order(reihe$edate), ]
    xx <- x(match(reihe$edate, termine))
    yy <- y(reihe$rile)
    farbe <- farben[[partei]]
    if (nrow(reihe) > 1L) {
      grid::grid.lines(punkt(xx), punkt(hoehe - yy),
                       gp = grid::gpar(col = farbe, lwd = 1.8, lty = 1,
                                       linejoin = "round", lineend = "round"))
    }
    symbol(xx, yy, farbe, formen[partei], 2.7)
  }

  jahre <- format(termine, "%Y")
  mehrfach <- jahre %in% jahre[duplicated(jahre)]
  monate <- c("Jan.", "Feb.", "März", "Apr.", "Mai", "Juni", "Juli", "Aug.", "Sept.", "Okt.", "Nov.", "Dez.")
  for (i in seq_along(termine)) {
    zielwahl <- termine[i] == wahl
    label <- if (mehrfach[i]) paste0("’", substr(jahre[i], 3, 4)) else jahre[i]
    text(x(i), unten + 11, label, 8, if (zielwahl) tinte else grau, "centre", if (zielwahl) 2 else 1)
    if (mehrfach[i]) text(x(i), unten + 20, monate[as.integer(format(termine[i], "%m"))], 7, grau, "centre")
  }

  linie(355, 42, 355, 231)
  text(365, 49, paste("RILE bei der Wahl", format(wahl, "%Y")), 9.6, schrift = 2)
  for (i in seq_along(parteien)) {
    partei <- parteien[[i]]
    hoehe_zeile <- 83 + (i - 1) * min(21, 132 / (length(parteien) - 1))
    farbe <- farben[[partei]]
    linie(365, hoehe_zeile, 380, hoehe_zeile, farbe, 1.8)
    symbol(372.5, hoehe_zeile, farbe, formen[partei], 2.8)
    text(385, hoehe_zeile, if (partei == "Die Grünen") "Grüne" else partei, 8.1)
    wert <- wahlwerte[[partei]]
    werttext <- if (is.na(wert)) "–" else paste0(if (wert > 0) "+" else "", zahl(wert, 1))
    text(488, hoehe_zeile, werttext, 8.5, if (is.na(wert)) grau else tinte, "right", if (is.na(wert)) 1 else 2)
  }
  linie(7, 245, breite - 7, 245)
  text(7, 255, "Zeitachse: aufeinanderfolgende Wahlen in gleichen Abständen. Das graue Band markiert die untersuchte Wahl.", 8.15, grau)
  text(7, 269, "Die Liste rechts zeigt die Werte dieser Wahl auf eine Nachkommastelle gerundet. Ein Strich steht für einen fehlenden Wert.", 8.15, grau)
}

if (!interactive() && sys.nframe() == 0L) {
  argumente <- commandArgs(trailingOnly = TRUE)
  if (!length(argumente) || length(argumente) > 2L) {
    stop("Aufruf aus der Paketwurzel: Rscript --vanilla ablauf/druckgrafiken/rile.R ZIEL [CSV_ODER_RDS]")
  }
  source(file.path("ablauf", "druckgrafiken", "manifesto_parteien.R"), local = TRUE)
  eingabe <- if (length(argumente) == 2L) argumente[[2L]] else {
    rds <- file.path("data", "processed", "marpor", "marpor_merged.rds")
    if (file.exists(rds)) rds else file.path("data", "raw", "CMP", "MPDataset_MPDS2025a.csv")
  }
  daten <- rile_einlesen(eingabe, party_harmonize)
  rile_druck_exportieren(daten, country_fullnames, cses_dates, party_colors, argumente[[1L]])
}
