library(grid)
daten <- read.csv(file.path(aggregate_dir, "auswahl_profilwerte.csv"))
wrap_titles <- c(
  "exklusionistisch und anti-elitär geneigte Grauzone" = "Exklusionistisch und\nanti-elitär geneigte\nGrauzone",
  "anti-anti-elitäre Minimalpragmatiker" = "Anti-anti-elitäre\nMinimalpragmatiker",
  "anti-exklusionistische Minimalpragmatiker" = "Anti-exklusionistische\nMinimalpragmatiker",
  "anti-elitäre und exklusionistische Minimalpragmatiker" = "Anti-elitäre und\nexklusionistische\nMinimalpragmatiker",
  "Pragmatisten" = "Pragmatisten",
  "populistisch geneigte Grauzone" = "Populistisch geneigte\nGrauzone",
  "exklusionistisch geneigte und anti-pragmatische Populisten" = "Exklusionistisch geneigte\nund anti-pragmatische\nPopulisten",
  "anti-populistische Pragmatiker" = "Anti-populistische\nPragmatiker",
  "exklusionistisch neigende Populisten" = "Exklusionistisch\nneigende Populisten",
  "pragmatisch geneigte Grauzone" = "Pragmatisch geneigte\nGrauzone"
)
width_mm <- 156
unit_mm <- function(x) unit(x, "mm")
yt <- function(y) unit(1, "npc")-unit_mm(y)
ink <- "#243136"
label <- function(x, y, s, size = 8, face = "plain", just = "centre", col = ink, angle = 0) {
  grid.text(s, unit_mm(x), yt(y), rot = angle, just = just,
            gp = gpar(fontfamily = "Helvetica", fontsize = size, col = col, fontface = face, lineheight = .95))
}
line <- function(x, y, col, width = .7) {
  grid.lines(unit_mm(x), yt(y), gp = gpar(col = col, lwd = width, linejoin = "round", lineend = "round"))
}
trace <- function(x, y, col) {
  rgb <- drop(grDevices::col2rgb(col)) * .88
  dark <- grDevices::rgb(rgb[1], rgb[2], rgb[3], maxColorValue = 255)
  line(x, y, dark, 1.4)
  grid.points(unit_mm(x), yt(y), pch = 16, size = unit_mm(1.45), gp = gpar(col = dark))
}
fmt_share <- function(x) paste0(formatC(100*x, digits=1, format="f", decimal.mark=","), " %")

# Im Druck stehen beide Panels in einer gemeinsamen Spaltenstruktur. Die
# Achsenskalierung ist innerhalb der Abbildung in beiden Panels identisch.
first_row <- c(A = 21.7, B = 9.0)
row_h <- c(A = 9.6, B = 8.5)
row_end <- 4.5
panel_height <- function(panel, n) first_row[[panel]] + (n-1)*row_h[[panel]] + row_end
panel_gap <- 2.8
amplitude <- 2.9

draw_panel <- function(data, at) {
  head <- data[1, ]
  n <- head$G
  is_main <- head$panel == "A"
  model_title <- sprintf("%d Profile, M%d", n, head$modell)
  title <- if (is_main) "A   Hauptanalyse mit drei Skalen" else "B   Ausgewählte Einzelitemlösung"
  label(.5, at + 2.2, paste(title, model_title, sep = "  ·  "), 10, "bold", "left")
  items <- data[data$ebene == "Item" & data$profil == 1, ]
  dims <- unique(items$dimension)
  item_left <- 74.4
  item_right <- 155
  gap <- 1.9
  step <- (item_right-item_left-gap*2) / nrow(items)
  xi <- item_left + step*(seq_len(nrow(items))-.5) + (match(items$dimension, dims)-1)*gap
  xd <- c(49, 59, 69)
  if (is_main) {
    label(.5, at+10, "Profil", 7.6, "bold", "left")
    label(41.8, at+10, "Anteil", 7.6, "bold", "right")
    label(mean(xd), at+8.8, "Dimensionsmittel", 7.6, "bold")
    label(mean(range(xi)), at+8.8, "Itemmittel", 7.6, "bold")
    label(xd, at+14.5, dims, 7.25)
    label(xi, at+14.2, items$kuerzel, 6.8, angle = 39)
  }
  profiles <- unique(data[c("profil", "n")])
  display_order <- profiles$profil[order(-profiles$n, profiles$profil)]
  for (j in seq_along(display_order)) {
    p <- data[data$profil == display_order[j], ]
    d <- p[p$ebene == "Dimension", ]
    it <- p[p$ebene == "Item", ]
    stopifnot(identical(it$kuerzel, items$kuerzel))
    center <- at + first_row[[head$panel]] + (j-1)*row_h[[head$panel]]
    y <- function(val) center-amplitude*val
    label(.5, center, if (is_main) wrap_titles[[p$bezeichnung[1]]] else p$bezeichnung[1],
          7.55, if (is_main) "plain" else "bold", "left")
    label(41.8, center, fmt_share(p$anteil[1]), 7.5, just = "right")
    for (tick in c(-1, 0, 1)) {
      shade <- if (tick == 0) "#A0ACAD" else "#DDE3E4"
      label(45.8, y(tick), c("-1", "0", "+1")[tick+2], 5.85, just="right", col="#586467")
      line(range(xd) + c(-1.3,1.3), rep(y(tick),2), shade, .52)
      for (g in dims) line(range(xi[it$dimension == g]) + c(-step*.30, step*.30),
                           rep(y(tick),2), shade, .52)
    }
    trace(xd, y(d$mittel), p$farbe[1])
    for (g in dims) trace(xi[it$dimension == g], y(it$mittel[it$dimension == g]), p$farbe[1])
  }
}

for (study in studies) {
  doc <- daten[daten$land == study, ]
  main <- doc[doc$panel == "A", ]
  items <- doc[doc$panel == "B", ]
  first_height <- panel_height("A", main$G[1])
  h <- first_height + panel_gap + panel_height("B", items$G[1])
  filename <- paste0("auswahl_", study, "_druck.pdf")
  pdf(file.path(ausgabe, filename), width = width_mm/25.4, height = h/25.4,
      family = "Helvetica", useDingbats = FALSE, encoding = "WinAnsi.enc", paper = "special")
  grid.newpage()
  draw_panel(main, 0)
  line(c(.5, 155.2), rep(first_height + 1, 2), "#BDC6C7")
  draw_panel(items, first_height + panel_gap)
  dev.off()
}
