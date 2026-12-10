library(grid)
daten <- read.csv(file.path(aggregate_dir, "zuordnungen.csv"), fileEncoding = "UTF-8")
titel <- c(AUT_2017 = "Österreich 2017", GRC_2019 = "Griechenland 2019", DEU_2021 = "Deutschland 2021")

mm <- function(x) unit(x, "mm")
oben <- function(y) unit(1, "npc") - mm(y)
tinte <- "#183039"
linie <- "#CED7D9"
zahl <- function(n) format(n, big.mark = ".", decimal.mark = ",", trim = TRUE, scientific = FALSE)
dez <- function(x, k = 1) formatC(x, digits = k, format = "f", decimal.mark = ",")
gross <- function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))
text <- function(x, y, s, pt = 10, fett = FALSE, farbe = tinte, ausrichtung = "left") {
  grid.text(s, mm(x), oben(y), just = c(ausrichtung, "centre"),
            gp = gpar(fontfamily = "Helvetica", fontsize = pt, lineheight = 1.07,
                      fontface = if (fett) "bold" else "plain", col = farbe))
}
feld <- function(x, y, b, h, farbe) {
  grid.rect(mm(x), oben(y), width = mm(b), height = mm(h), just = c("left", "top"),
            gp = gpar(fill = farbe, col = NA))
}
abgeblendet <- function(farbe, anteil) {
  rgb <- grDevices::col2rgb(farbe)[, 1] / 255
  do.call(grDevices::rgb, as.list((1 - anteil) + anteil * rgb))
}
blockanfang <- function(n, massstab, abstand) {
  # Beide Seiten haben denselben Maßstab, auch bei unterschiedlicher Profilzahl.
  gesamt <- sum(n) * massstab + (length(n) - 1) * abstand
  42 + (88 - gesamt) / 2 + c(0, head(cumsum(n * massstab + abstand), -1))
}
zeichne <- function(studie) {
  grid.newpage()
  dat <- subset(daten, study == studie)
  links <- unique(dat[c("main_id", "main_name", "main_color", "main_n")])
  links <- links[order(-links$main_n, links$main_id), ]
  rechts <- unique(dat[c("item_id", "item_n")])
  rechts <- rechts[order(rechts$item_id), ]
  anzahl <- xtabs(n ~ factor(main_id, levels = links$main_id) +
                    factor(item_id, levels = rechts$item_id), dat)
  stopifnot(all(rowSums(anzahl) == links$main_n), all(colSums(anzahl) == rechts$item_n))
  N <- sum(anzahl)
  zeilen <- seq_len(nrow(anzahl))
  spalten <- seq_len(ncol(anzahl))

  text(12, 12, titel[[studie]], 21, TRUE)
  text(285, 13, paste0("N = ", zahl(N)), 11, TRUE, ausrichtung = "right")
  text(12, 23, "Die Bänder verbinden die beiden Profilzuordnungen derselben Befragten. Ihre Breite entspricht der Personenzahl.", 11)
  feld(12, 29, 273, .3, linie)
  text(12, 36, "Konstruktprofile aus Kapitel 8", 11.5, TRUE)
  text(285, 36, "Einzelitemprofile", 11.5, TRUE, ausrichtung = "right")

  l <- 90; r <- 242; balken <- 2.4; abstand <- 3.3
  faktor <- (88 - (max(nrow(anzahl), ncol(anzahl)) - 1) * abstand) / N
  y_l <- blockanfang(links$main_n, faktor, abstand)
  y_r <- blockanfang(rechts$item_n, faktor, abstand)
  # Innerhalb jedes Balkens folgen die Bänder der Reihenfolge am anderen Ende.
  pos_l <- y_l; pos_r <- y_r
  t <- seq(0, 1, length.out = 90)
  kurve <- t^2 * (3 - 2*t)
  x <- mm(l + (r - l) * t)
  for (i in zeilen) {
    for (j in spalten) {
      h <- anzahl[i, j] * faktor
      if (h == 0) next
      rand <- pos_l[i] + (pos_r[j] - pos_l[i]) * kurve
      grid.polygon(x = unit.c(x, rev(x)), y = oben(c(rand, rev(rand + h))),
                   gp = gpar(fill = grDevices::adjustcolor(links$main_color[i], alpha.f = .61), col = NA))
      pos_l[i] <- pos_l[i] + h
      pos_r[j] <- pos_r[j] + h
    }
  }
  stopifnot(max(abs(pos_l - y_l - links$main_n * faktor)) < 1e-8,
            max(abs(pos_r - y_r - rechts$item_n * faktor)) < 1e-8)
  for (i in zeilen) {
    farbe <- links$main_color[i]
    h <- links$main_n[i] * faktor
    feld(l - balken, y_l[i], balken, h, farbe)
    name <- paste(strwrap(gross(links$main_name[i]), width = 39), collapse = "\n")
    text(12, y_l[i] + h/2, name, 10.1)
    text(l - 4.7, y_l[i] + h/2, zahl(links$main_n[i]), 9.5, ausrichtung = "right")
  }
  for (j in spalten) {
    h <- rechts$item_n[j] * faktor
    feld(r, y_r[j], balken, h, "#50646A")
    text(r + 5.2, y_r[j] + h/2, paste0("P", rechts$item_id[j]), 10.5, TRUE)
    text(285, y_r[j] + h/2, zahl(rechts$item_n[j]), 9.5, ausrichtung = "right")
  }
  feld(12, 136, 273, .3, linie)
  text(12, 143, "Wie verteilen sich die Personen eines Konstruktprofils?", 13, TRUE)
  text(12, 151, "Jede Zeile zeigt die Verteilung innerhalb eines Profils aus Kapitel 8 in Prozent. Der größte Anteil ist hervorgehoben.", 9.6)
  x0 <- 130; breite <- (285 - x0) / ncol(anzahl)
  text(12, 160, "Konstruktprofil", 9.7, TRUE)
  for (j in spalten) text(x0 + (j-.5)*breite, 160, paste0("P", rechts$item_id[j]), 9.7, TRUE, ausrichtung = "centre")
  feld(12, 163.5, 273, .25, linie)
  for (i in zeilen) {
    y <- 168 + (i-1)*8
    feld(12, y - 2, 1.6, 4, links$main_color[i])
    text(16, y, gross(links$main_name[i]), 9.6)
    anteile <- 100 * anzahl[i, ] / links$main_n[i]
    for (j in spalten) {
      if (anteile[j] == max(anteile)) feld(x0 + (j-1)*breite + .4, y - 3.6,
                                           breite - .8, 7.2, abgeblendet(links$main_color[i], .2))
      text(x0 + (j-.5)*breite, y, dez(anteile[j]), 10, anteile[j] == max(anteile), ausrichtung = "centre")
    }
    feld(12, y + 4, 273, .15, linie)
  }
  text(12, 203, "Quelle: CSES, Modul 5. Eigene Berechnungen. Ungewichtete modale Zuordnung in beiden Modellen.", 9, farbe = "#52676C")
}
for (studie in names(titel)) {
  # Eine Vektorseite je Land für die nummerierten Abbildungen im Anhangsblock.
  grDevices::pdf(file.path(ausgabe, paste0("alluvial_", studie, ".pdf")),
                 width = 297/25.4, height = 210/25.4, family = "Helvetica",
                 paper = "special", useDingbats = FALSE, encoding = "WinAnsi.enc")
  zeichne(studie)
  invisible(dev.off())
}
