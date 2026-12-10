source(file.path(paket, "ablauf/druckgrafiken/rq1_abbildungen.R"), local = TRUE)
source(file.path(paket, "ablauf/druckgrafiken/rq2_abbildungen.R"), local = TRUE)

raster <- read.csv(file.path(aggregate_dir, "raster_nach_starts.csv"))
stopifnot(nrow(raster) == 60L, !anyDuplicated(raster[c("study", "modell", "G")]))
gr_m2 <- subset(raster, study == "GRC_2019" & modell == "M2")
stopifnot(setequal(gr_m2$G[gr_m2$status == "keine konvergierte Schätzung"], 3:5),
          setequal(gr_m2$G[gr_m2$status == "zulässig"], 1:2))
gr_label <- as.character(rq1_land("GRC_2019"))
daten <- subset(raster, status == "zulässig")
daten$Land <- rq1_land(daten$study)
daten$Modell <- factor(daten$modell, levels = names(rq2_modelle))
kennwerte <- c("BIC", "AIC", "SABIC", "Entropie")
stopifnot(!anyNA(daten[c("Land", "Modell", kennwerte[1:3])]),
          all(is.na(daten$Entropie) == (daten$G == 1)))

daten$haupt <- with(daten, (study == "AUT_2017" & G == 4 & modell == "M3") |
                           (study %in% c("GRC_2019", "DEU_2021") & G == 3 & modell == "M2"))
daten$bic_min <- daten$BIC == ave(daten$BIC, daten$study, FUN = min)
lang <- tidyr::pivot_longer(daten, tidyselect::all_of(kennwerte),
                            names_to = "Kennwert", values_to = "Wert", values_drop_na = TRUE)
lang$Kennwert <- factor(lang$Kennwert, levels = kennwerte)
lang <- lang[order(lang$Land, lang$Kennwert, lang$Modell, lang$G), ]
# Zwischen zwei schätzbaren Punkten darf keine ausgelassene Profilzahl liegen.
kurve <- interaction(lang$Land, lang$Kennwert, lang$Modell, drop = TRUE)
abschnitt <- ave(lang$G, kurve, FUN = function(g) cumsum(c(1L, diff(g) != 1L)))
lang$linie <- interaction(kurve, abschnitt, drop = TRUE)
linien <- lang[ave(lang$G, lang$linie, FUN = length) > 1, ]

modelltexte <- sub(" / ", ",\n", unname(rq2_modelle))
modelltexte <- sub("\n(.)", "\n\\L\\1", modelltexte, perl = TRUE)
legende <- paste(names(rq2_modelle), modelltexte, sep = "   ")
entropie_min <- floor(10 * min(lang$Wert[lang$Kennwert == "Entropie"])) / 10
deutsch <- scales::label_number(accuracy = 1, big.mark = ".", decimal.mark = ",")

grafik <- ggplot(lang, aes(G, Wert, colour = Modell, linetype = Modell)) +
  geom_line(data = linien, aes(group = linie), linewidth = 0.6) +
  geom_point(size = 1.45) +
  geom_point(data = subset(lang, haupt), aes(shape = "Referenz"),
             colour = "black", size = 3.6, stroke = 0.65) +
  geom_point(data = subset(lang, bic_min), aes(shape = "BIC-Minimum"),
             colour = "black", size = 3.5, stroke = 0.65) +
  ggh4x::facet_nested_wrap(vars(Kennwert, Land), ncol = 3, scales = "free_y",
    labeller = labeller(Land = function(x) ifelse(x == gr_label, paste0(x, "*"), x)),
    strip = ggh4x::strip_nested(
      by_layer_x = TRUE, text_x = list(element_text(face = "bold"), element_text()),
      background_x = list(element_rect(fill = "grey91", colour = NA), element_blank()))) +
  ggh4x::facetted_pos_scales(y = list(
    Kennwert == "Entropie" ~ scale_y_continuous(
      limits = c(entropie_min, 1), breaks = seq(entropie_min, 1, by = 0.1),
      expand = expansion(mult = 0.065),
      labels = scales::label_number(accuracy = 0.01, decimal.mark = ",")))) +
  scale_y_continuous(breaks = scales::breaks_pretty(n = 4), labels = deutsch,
                     expand = expansion(mult = c(0.18, 0.085))) +
  scale_x_continuous(breaks = 1:5, expand = expansion(add = 0.22)) +
  scale_colour_manual(values = rq2_modellfarben, labels = legende) +
  scale_linetype_manual(values = c("solid", "longdash", "dotdash", "dotted"), labels = legende) +
  scale_shape_manual(values = c("Referenz" = 1, "BIC-Minimum" = 0),
    breaks = c("Referenz", "BIC-Minimum"),
    labels = c("G und M wie in Kapitel 8", "Itemlösung mit niedrigstem BIC")) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE, order = 1),
         linetype = guide_legend(nrow = 2, byrow = TRUE, order = 1),
         shape = guide_legend(nrow = 1, order = 2)) +
  labs(x = "Anzahl der Profile (G)", y = NULL,
       caption = "* In Griechenland konvergierte M2 im Standardverfahren bei drei, vier und fünf Profilen nicht.") +
  rq1_plot_theme() +
  theme(panel.spacing.x = grid::unit(2, "mm"), panel.spacing.y = grid::unit(2.5, "mm"),
        legend.key.width = grid::unit(9, "mm"), legend.box = "vertical",
        legend.box.just = "center", legend.spacing.y = grid::unit(1.5, "mm"),
        legend.margin = margin(1, 0, 0, 0), plot.caption.position = "plot",
        plot.caption = element_text(size = 7.8, hjust = 0, margin = margin(4, 0, 0, 0)))

datei <- file.path(ausgabe, "fitvergleich_einzelitems.pdf")
if (capabilities("aqua")) {
  grDevices::quartz(file = datei, type = "pdf", width = 6.1, height = 6.05, bg = "white")
} else {
  grDevices::pdf(datei, width = 6.1, height = 6.05, useDingbats = FALSE)
}
print(grafik)
invisible(grDevices::dev.off())
