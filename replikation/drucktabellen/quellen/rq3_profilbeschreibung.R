# Eine Spalte je modal zugeordnetem Profil. Die Fallbasis hängt vom Merkmal ab.
render_rq3_soziodemografie <- function(pfad) {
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
    zelle[anteil] <- paste0(format(daten$n_kategorie[anteil], big.mark = ".", trim = TRUE),
                            " (", rq1_zahl(daten$wert[anteil], 1), " %)")
    alter <- daten$merkmal == "Alter"
    einkommen <- daten$merkmal == "Einkommensposition"
    stopifnot(all(is.finite(daten$median[alter | einkommen])))
    zelle[alter] <- paste0(rq1_zahl(daten$wert[alter], 1), " (", rq1_zahl(daten$median[alter], 0), ")")
    zelle[einkommen] <- paste0(rq1_zahl(daten$wert[einkommen], 2), " (", rq1_zahl(daten$median[einkommen], 2), ")")
    tab[[profile$code[i]]] <- c(format(profile$n[i], big.mark = ".", trim = TRUE), zelle)
  }
  druck_zellen(tab)
  gruppenende <- !duplicated(c("Fallzahl", zeilen$merkmal), fromLast = TRUE)
  gruppenende[nrow(tab) - 1L] <- FALSE  # Beide Mittelwerte in einem Block.
  hinweis <- c(
    profilzuordnung_je_land(profile$study, profile$code, profile$profilname),
    paste("Anzahl (gewichteter Anteil) bzw. gewichteter Mittelwert (gewichteter Median).",
          "Arbeitslosigkeit war in Österreich 2017 keine eigene Antwortkategorie (–).")
  )
  if (knitr::is_latex_output()) {
    # Ein ungeteilter Länderblock je Longtable-Zeile. Der Seitenwechsel erfolgt
    # zwischen Ländern, die Tabellen-ID gilt für alle drei Blöcke.
    gruppenende[nrow(tab)] <- FALSE
    laenderblock <- function(studie) {
      p <- profile[profile$study == studie, ]
      landtab <- tab[c("Merkmal", p$code)]
      spalten <- paste0("l", strrep("r", nrow(p)))
      block <- knitr::kable(landtab, format = "latex", booktabs = TRUE,
                            align = strsplit(spalten, "")[[1]], row.names = FALSE,
                            linesep = ifelse(gruppenende, "\\addlinespace[2pt]", ""))
      block <- sub(paste0("\\begin{tabular}{", spalten, "}"),
                   paste0("\\begin{tabular*}{\\linewidth}{@{\\extracolsep{\\fill}}", spalten, "@{}}"),
                   as.character(block), fixed = TRUE)
      block <- sub("\\end{tabular}", "\\end{tabular*}", block, fixed = TRUE)
      fuss <- if (studie == tail(names(laender), 1)) {
        paste0("\\par\\vspace{3pt}{\\footnotesize ", tabellenhinweis_latex(hinweis), "\\par}")
      } else ""
      paste0("\\begin{minipage}{\\linewidth}\\raggedright\n",
             "\\textbf{", rq1_laender[[studie]], "}\\par\\vspace{2pt}\n",
             block, fuss,
             "\\end{minipage}\\\\")
    }
    return(knitr::asis_output(paste(c(
      "\\begingroup\\setstretch{1}\\small\\setlength{\\tabcolsep}{3pt}",
      "\\begin{longtable}{@{}p{\\linewidth}@{}}",
      "\\endfirsthead",
      "\\multicolumn{1}{@{}l}{\\small\\itshape Tabelle~\\thetable\\ (Fortsetzung)}\\\\[4pt]",
      "\\endhead",
      paste(vapply(names(laender), laenderblock, character(1)), collapse = "\n\\addlinespace[8pt]\n"),
      "\\end{longtable}\\endgroup"
    ), collapse = "\n")))
  }
  rq1_vergleichstabelle(
    tab, titel = names(tab), breite = c(3.2, rep(0.98, nrow(profile))), links = 1L,
    gruppen = c(" " = 1, "Österreich 2017" = 4, "Griechenland 2019" = 3, "Deutschland 2021" = 3),
    absatz = rep(FALSE, nrow(tab)), landlinie = gruppenende,
    hinweis = hinweis
  )
}
