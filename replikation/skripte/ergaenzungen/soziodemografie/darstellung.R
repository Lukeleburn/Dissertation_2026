# Tabellenzellen in der Darstellung des Druckanhangs, nach Land gegliedert.
schreibe_tabelle <- function(pfad, ausgabe) {
  zahl <- function(x, stellen) formatC(x, format = "f", digits = stellen, decimal.mark = ",")
  werte <- readr::read_csv(pfad, show_col_types = FALSE)
  laender <- c(AUT_2017 = "AT", GRC_2019 = "GR", DEU_2021 = "DE")
  werte <- werte |>
    dplyr::mutate(code = paste0(unname(laender[study]), profil_id))
  profile <- werte |>
    dplyr::distinct(study, profil_id, code, profilname, n) |>
    dplyr::arrange(match(study, names(laender)), profil_id)

  zeilen <- tibble::tribble(
    ~merkmal, ~kategorie, ~beschriftung,
    "Geschlecht", "Männer", "Männer",
    "Geschlecht", "Frauen", "Frauen",
    "Bildung", "Niedrig", "Niedrige Bildung (ISCED 0–2)",
    "Bildung", "Mittel", "Mittlere Bildung (ISCED 3–4)",
    "Bildung", "Hoch", "Hohe Bildung (ISCED 5–8)",
    "Wohnort", "Dorf/Land", "Dorf oder Land",
    "Wohnort", "Vorort", "Vorort",
    "Wohnort", "Klein-/Mittelstadt", "Klein- oder Mittelstadt",
    "Wohnort", "Großstadt", "Großstadt",
    "Erwerbsstatus", "Erwerbstätig", "Erwerbstätig",
    "Erwerbsstatus", "Ausbildung/Studium", "Ausbildung oder Studium",
    "Erwerbsstatus", "Arbeitslos", "Arbeitslos",
    "Erwerbsstatus", "Außerhalb des Arbeitsmarkts", "Außerhalb des Arbeitsmarkts",
    "Alter", "Mittelwert", "Alter (Jahre)",
    "Einkommensposition", "Mittelwert", "Einkommensposition (0–1)"
  )
  stopifnot(nrow(profile) == 10L, !anyDuplicated(profile$code))
  tab <- data.frame(Merkmal = c("Personen im Profil", zeilen$beschriftung))
  for (i in seq_len(nrow(profile))) {
    gruppe <- dplyr::filter(werte, code == profile$code[i])
    daten <- dplyr::left_join(zeilen, gruppe, by = c("merkmal", "kategorie"),
                             relationship = "one-to-one", unmatched = "error")
    fehlt <- is.na(daten$wert)
    stopifnot(all(fehlt == (profile$study[i] == "AUT_2017" & zeilen$kategorie == "Arbeitslos")))
    anteil <- !fehlt & daten$einheit == "Prozent"
    zelle <- rep("–", nrow(daten))
    zelle[anteil] <- paste0(format(daten$n_kategorie[anteil], big.mark = ".", decimal.mark = ",", trim = TRUE),
                            " (", zahl(daten$wert[anteil], 1), " %)")
    alter <- daten$merkmal == "Alter"
    einkommen <- daten$merkmal == "Einkommensposition"
    stopifnot(all(is.finite(daten$median[alter | einkommen])))
    zelle[alter] <- paste0(zahl(daten$wert[alter], 1), " (", zahl(daten$median[alter], 0), ")")
    zelle[einkommen] <- paste0(zahl(daten$wert[einkommen], 2), " (", zahl(daten$median[einkommen], 2), ")")
    tab[[profile$code[i]]] <- c(format(profile$n[i], big.mark = ".", decimal.mark = ",", trim = TRUE), zelle)
  }
  landnamen <- c(AUT_2017 = "Österreich 2017", GRC_2019 = "Griechenland 2019", DEU_2021 = "Deutschland 2021")
  zeile <- function(x) paste0("| ", paste(x, collapse = " | "), " |")
  text <- "# Soziodemografische Zusammensetzung der Demokratieprofile"
  for (studie in names(laender)) {
    gruppe <- profile[profile$study == studie, ]
    zellen <- tab[c("Merkmal", gruppe$code)]
    text <- c(text, "", paste("##", landnamen[[studie]]), "", zeile(names(zellen)),
              zeile(c(":---", rep("---:", nrow(gruppe)))), apply(zellen, 1, zeile), "",
              paste(paste0("**", gruppe$code, "** ", gruppe$profilname), collapse = " · "))
  }
  text <- c(text, "", "Anzahl (gewichteter Anteil) bzw. gewichteter Mittelwert (gewichteter Median).",
            "Arbeitslosigkeit war in Österreich 2017 keine eigene Antwortkategorie (–).")
  writeLines(enc2utf8(text), ausgabe, useBytes = TRUE)
}
