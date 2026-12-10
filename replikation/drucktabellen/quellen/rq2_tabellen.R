# Gemeinsame Darstellung der ungewichteten und demografisch gewichteten
# Beschreibungen derselben, ungewichtet geschätzten Profile.
rq2_profildaten <- function() {
  verzeichnis <- here::here("outputs", "tables", "tidylpa_scaled_midpoint", "plots")
  landeskuerzel <- c(AUT_2017 = "AT", GRC_2019 = "GR", DEU_2021 = "DE")

  purrr::map_dfr(names(rq1_laender), function(studie) {
    lesen <- function(gewichtung) {
      datei <- sprintf("lpa_summary_%s_%s.csv", studie, gewichtung)
      dat <- readr::read_csv(file.path(verzeichnis, datei), show_col_types = FALSE)
      if (studie == "AUT_2017") {
        dat <- dplyr::rename(dat, POP_mean = AE_mean, POP_sd = AE_sd,
                             PRG_mean = MPRG_mean, PRG_sd = MPRG_sd)
      }
      dplyr::select(dat, lpa_class, class_label, n, pct,
                    POP_mean, POP_sd, PRG_mean, PRG_sd, EXCL_mean, EXCL_sd)
    }

    # Die Gewichtung wird nach der modalen Zuordnung angewandt. Daher müssen
    # dieselben Profile, Beschriftungen und Fallzahlen auf beiden Seiten vorliegen.
    dplyr::inner_join(
      lesen("unweighted"), lesen("weighted_demographic"),
      by = c("lpa_class", "class_label", "n"), suffix = c("_u", "_g"),
      relationship = "one-to-one", unmatched = "error"
    ) |>
      dplyr::arrange(lpa_class) |>
      dplyr::mutate(
        Land = unname(rq1_laender[[studie]]),
        Profil = paste0(landeskuerzel[[studie]], lpa_class)
      )
  })
}

render_rq2_profilanteile <- function(daten = rq2_profildaten()) {
  tab <- dplyr::transmute(
    daten, Land, Profil, N = as.integer(n),
    Ungewichtet = rq1_zahl(pct_u, 1), Gewichtet = rq1_zahl(pct_g, 1),
    Differenz = sub(".", ",", sprintf("%+.1f", pct_g - pct_u), fixed = TRUE)
  )
  rq1_vergleichstabelle(
    tab, titel = c("Land", "Profil", "N", "Ungewichtet", "Gewichtet", "in PP"),
    breite = c(3.35, 1.35, 1.55, 2.50, 2.53, 2.73), links = 1:2,
    gruppen = c(" " = 3, "Anteil (%)" = 2, "Differenz" = 1),
    absatz = rep(FALSE, nrow(tab)), landlinie = !duplicated(tab$Land, fromLast = TRUE),
    hinweis = c(profilzuordnung_je_land(daten$Land, daten$Profil, daten$class_label), paste(
      "N bezeichnet die Zahl der Befragten, die dem jeweiligen Profil in der ungewichteten",
      "LPA modal zugeordnet wurden. Die Anteile beziehen sich auf die Befragten des jeweiligen Landes.",
      "Die Differenz in Prozentpunkten (PP) ergibt sich aus dem demografisch gewichteten",
      "abzüglich des ungewichteten Anteils."
    ))
  )
}

render_rq2_profilwerte <- function(daten = rq2_profildaten()) {
  tab <- dplyr::select(daten, Land, Profil)
  for (dimension in c("POP", "PRG", "EXCL")) {
    for (gewichtung in c("u", "g")) {
      m <- daten[[paste(dimension, "mean", gewichtung, sep = "_")]]
      sd <- daten[[paste(dimension, "sd", gewichtung, sep = "_")]]
      tab[[paste(dimension, gewichtung, sep = "_")]] <- paste0(rq1_zahl(m), " (", rq1_zahl(sd), ")")
    }
  }
  rq1_vergleichstabelle(
    tab, titel = c("Land", "Profil", rep(c("Ungew.", "Gew."), 3)),
    breite = c(3.0, 1.02, rep(1.60, 6)), links = 1:2,
    gruppen = c(" " = 2, "POPU / AE" = 2, "PRG / MPRG" = 2, "EXCL" = 2),
    absatz = rep(FALSE, nrow(tab)), landlinie = !duplicated(tab$Land, fromLast = TRUE),
    hinweis = c(profilzuordnung_je_land(daten$Land, daten$Profil, daten$class_label), paste(
      "Angegeben sind Mittelwerte und in Klammern die Standardabweichungen",
      "der modalen Profilgruppen, jeweils ungewichtet und demografisch gewichtet.",
      "In Griechenland und Deutschland stehen POPU und PRG für die populistische und die",
      "pragmatische Dimension, in Österreich AE und MPRG für die anti-elitäre und die",
      "minimal-pragmatische Dimension. EXCL bezeichnet in allen drei Ländern die exklusionistische Dimension."
    ))
  )
}
