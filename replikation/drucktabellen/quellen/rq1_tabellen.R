# Vergleichstabellen für den Druckanhang. Jede Zeile stammt aus den gespeicherten Länderergebnissen.
rq1_laender <- c(AUT_2017 = "Österreich 2017", GRC_2019 = "Griechenland 2019",
                 DEU_2021 = "Deutschland 2021")

rq1_lies_laender <- function(verzeichnis, dateimuster) {
  purrr::map_dfr(names(rq1_laender), function(id) {
    path <- file.path(verzeichnis, sprintf(dateimuster, id))
    dat <- readr::read_csv(path, show_col_types = FALSE)
    dplyr::mutate(dat, Land = unname(rq1_laender[[id]]), .before = 1)
  })
}

rq1_zahl <- function(x, stellen = 3L) {
  formatC(x, format = "f", digits = stellen, decimal.mark = ",")
}

profilzuordnung_je_land <- function(land, kuerzel, bezeichnung) {
  vapply(unique(land), function(id) {
    auswahl <- land == id
    eintraege <- paste(kuerzel[auswahl], bezeichnung[auswahl], sep = "\u00a0")
    paste0(paste(eintraege, collapse = " · "), ".")
  }, character(1), USE.NAMES = FALSE)
}

tabellenhinweis_latex <- function(absaetze) {
  paste(kableExtra::cell_spec(absaetze, format = "latex", escape = TRUE),
        collapse = "\\par\\vspace{2pt}\n")
}

# Über Seiten hinweg bleiben Land sowie Spalten- und Gruppenüberschriften lesbar.
rq1_vergleichstabelle <- function(dat, titel, breite, links, hinweis, absatz,
                                  gruppen = NULL, primaer = NULL, kreuz = NULL, landlinie = NULL) {
  numerisch <- setdiff(seq_along(dat), links)
  if (is_word_output()) {
    tab <- word_table(dat, widths = breite / 2.54, left_columns = links,
                      font_size = 9, note = paste(hinweis, collapse = "\n"))
    tab <- flextable::set_header_labels(tab, values = stats::setNames(titel, names(dat)))
    if (!is.null(gruppen)) {
      tab <- flextable::add_header_row(tab, values = names(gruppen), colwidths = unname(gruppen))
      tab <- flextable::align(tab, align = "center", part = "header")
    }
    for (name in names(primaer)) {
      tab <- flextable::bold(tab, i = which(primaer[[name]]), j = name, part = "body")
      tab <- flextable::italic(tab, i = which(kreuz[[name]]), j = name, part = "body")
    }
    return(word_table_output(tab))
  }

  latex <- knitr::is_latex_output()
  if (!is.null(primaer)) {
    for (name in names(primaer)) {
      p <- primaer[[name]]
      k <- kreuz[[name]]
      dat[[name]][p] <- sprintf(if (latex) "\\textbf{%s}" else "**%s**", dat[[name]][p])
      dat[[name]][k] <- sprintf(if (latex) "\\textit{%s}" else "*%s*", dat[[name]][k])
    }
  }

  align <- rep("l", length(dat))
  align[numerisch] <- "r"
  if (!latex) {
    if (!is.null(gruppen)) {
      prefix <- rep(names(gruppen), unname(gruppen))
      titel <- trimws(paste(prefix, titel))
    }
    return(knitr::asis_output(paste(c(
      druck_kable(dat, format = "pipe", col.names = titel, align = align, escape = FALSE),
      "", paste(hinweis, collapse = "\n\n")
    ), collapse = "\n")))
  }

  richtung <- ifelse(align == "l", "\\raggedright", "\\raggedleft")
  spaltentyp <- paste0(">{", richtung, "\\arraybackslash}p{", breite, "cm}")
  abstand <- ifelse(absatz, "\\addlinespace[3pt]", "")
  abstand[landlinie] <- "\\midrule[0.35pt]"
  abstand[length(abstand)] <- ""
  tab <- druck_kbl(
    dat, format = "latex", longtable = TRUE, booktabs = TRUE, row.names = FALSE,
    col.names = titel, align = align, escape = is.null(primaer), linesep = abstand
  )
  if (!is.null(gruppen)) {
    tab <- kableExtra::add_header_above(tab, gruppen)
  }
  tab <- kableExtra::kable_styling(
    tab, latex_options = "repeat_header", repeat_header_text = "Fortsetzung",
    font_size = 9, full_width = FALSE
  )
  # kableExtra zählt Spalten zuverlässig, solange der Standard-Spaltensatz noch vorliegt.
  tab <- sub(paste0("\\begin{longtable}[t]{", paste0(align, collapse = ""), "}"),
             paste0("\\begin{longtable}[t]{", paste0(spaltentyp, collapse = ""), "}"),
             as.character(tab), fixed = TRUE)
  # Der erläuternde Text steht nur am Tabellenende und bricht innerhalb des Satzspiegels um.
  fuss <- paste0(
    "\\multicolumn{", ncol(dat),
    "}{@{}p{\\linewidth}@{}}{\\raggedright\\footnotesize\\vspace{2pt}",
    tabellenhinweis_latex(hinweis), "}\\\\\n\\endlastfoot"
  )
  tab <- sub("\\endlastfoot", fuss, as.character(tab), fixed = TRUE)
  knitr::asis_output(paste0("\\begingroup\n\\setstretch{1}\\setlength{\\tabcolsep}{3pt}\n",
                            tab, "\n\\endgroup"))
}

render_rq1_rotations <- function() {
  faktoren <- c("EXCL", "POPU", "PRG")
  rotationen <- c("Oblimin", "Varimax")
  daten <- purrr::map_dfr(rotationen, function(rotation) {
    dat <- rq1_lies_laender(efa_csv_dir, paste0("efa_", tolower(rotation), "_%s.csv"))
    dat |>
      dplyr::filter(row_type %in% c("loading", "eigenvalue", "variance_pct")) |>
      dplyr::select(Land, row_type, item_short, primary_factor, dplyr::all_of(faktoren)) |>
      dplyr::mutate(Verfahren = rotation)
  }) |>
    tidyr::pivot_wider(names_from = Verfahren, values_from = dplyr::all_of(faktoren),
                       names_glue = "{Verfahren}_{.value}", names_vary = "slowest")

  tab <- dplyr::transmute(daten, Land, Item = item_short)
  primaer <- kreuz <- list()
  for (rotation in rotationen) {
    for (faktor in faktoren) {
      name <- paste(rotation, faktor, sep = "_")
      wert <- daten[[name]]
      ladung <- daten$row_type == "loading"
      ziel <- daten$primary_factor == faktor
      primaer[[name]] <- ladung & ziel & abs(wert) >= 0.30
      kreuz[[name]] <- ladung & !ziel & abs(wert) >= 0.40
      tab[[name]] <- ifelse(daten$row_type == "variance_pct", rq1_zahl(wert, 1), rq1_zahl(wert))
    }
  }
  # Die formatierten Ladungen enthalten bereits LaTeX, daher den Prozentwert hier schützen.
  if (knitr::is_latex_output()) {
    tab$Item <- gsub("%", "\\%", tab$Item, fixed = TRUE)
  }
  rq1_vergleichstabelle(
    tab, titel = c("Land", "Item / Kennwert", rep(faktoren, 2)),
    breite = c(2.8, 2.9, rep(1.32, 6)), links = 1:2,
    gruppen = c(" " = 2, "Oblimin" = 3, "Varimax" = 3),
    primaer = primaer, kreuz = kreuz, landlinie = !duplicated(tab$Land, fromLast = TRUE),
    absatz = tab$Item %in% c("EXCL5", "POPU5", "PRG4") | daten$row_type == "variance_pct",
    hinweis = paste("EXCL = exklusionistische, POPU = populistische und PRG = pragmatische Perspektive.",
                    "Fett stehen Ladungen auf dem vorgesehenen Faktor ab einem Betrag von 0,30,",
                    "kursiv Kreuzladungen ab einem Betrag von 0,40.")
  )
}

render_rq1_cfa <- function() {
  daten <- rq1_lies_laender(cfa_3f2f_tables_dir, "cfa_baseline_3f_vs_2f_%s.csv")
  if (!all(daten$converged & daten$admissible)) {
    stop("Mindestens eines der CFA-Vergleichsmodelle ist nicht konvergiert oder unzulässig.")
  }
  basis <- daten$model_key == "cfa_3f"
  oesterreich <- daten$study == "AUT_2017"
  tab <- dplyr::transmute(
    daten, Land = sub(" [0-9]{4}$", "", Land),
    Modell = dplyr::case_when(
      basis ~ "Drei Faktoren",
      model_key == "cfa_2f_excl_popu" ~ ifelse(oesterreich, "EXCL + AE", "EXCL + POPU"),
      model_key == "cfa_2f_popu_prg" ~ ifelse(oesterreich, "AE + MPRG", "POPU + PRG")
    ),
    Fit = paste(rq1_zahl(cfi_robust), rq1_zahl(tli_robust), sep = " / "),
    RMSEA = paste0(rq1_zahl(rmsea_robust), " [", rq1_zahl(rmsea_robust_lo), "–",
                   rq1_zahl(rmsea_robust_hi), "]"),
    SRMR = rq1_zahl(srmr),
    BIC = ifelse(basis, "–", sub("\\.", ",", sprintf("%+.1f", delta_bic_vs_3f))),
    Test = ifelse(basis, "–", paste0(rq1_zahl(lrt_chisq_diff_vs_3f, 1), " (", lrt_df_diff_vs_3f, ")")),
    p = dplyr::case_when(basis ~ "–", lrt_pvalue_vs_3f < 0.001 ~ "< 0,001",
                        TRUE ~ rq1_zahl(lrt_pvalue_vs_3f))
  )
  faelle <- paste0("N = ", daten$n[basis], " (", daten$Land[basis], ")")
  rq1_vergleichstabelle(
    tab, titel = c("Land", "Modell", "CFI / TLI", "RMSEA [90%-KI]", "SRMR", "ΔBIC", "Δχ² (df)", "p"),
    breite = c(2.05, 2.17, 1.88, 2.8, 0.94, 1.15, 1.55, 1.12), links = 1:2,
    absatz = daten$model_key == "cfa_2f_popu_prg",
    hinweis = paste0(
      "Die Fallzahlen betragen ", paste(faelle[-length(faelle)], collapse = ", "),
      " und ", tail(faelle, 1L), ". ",
      "Die Zwei-Faktoren-Modelle fassen jeweils die mit + verbundenen Perspektiven zusammen. ",
      "AE = anti-elitistische, MPRG = minimal-pragmatische Perspektive. ",
      "Alle MLR-Schätzungen konvergierten und ergaben zulässige Lösungen. ",
      "Höhere CFI- und TLI-Werte sowie niedrigere RMSEA- und SRMR-Werte sprechen für eine bessere Passung. ",
      "ΔBIC und der skalierte χ²-Differenztest nach Satorra und Bentler beziehen sich auf das ",
      "Drei-Faktoren-Modell. Ein positives ΔBIC spricht für das Drei-Faktoren-Modell."
    )
  )
}

render_rq1_reliability <- function() {
  tab <- rq1_lies_laender(reli_vali_csv_dir, "tableB_reliability_%s.csv") |>
    dplyr::mutate(dplyr::across(c(`Cronbachs α`, `McDonalds ω`), rq1_zahl))
  rq1_vergleichstabelle(
    tab, titel = names(tab), breite = c(3.0, 5.45, 1.0, 2.05, 2.05), links = 1:2,
    absatz = !duplicated(tab$Land, fromLast = TRUE),
    hinweis = paste("α = Cronbachs Alpha, ω = McDonalds Omega.",
                    "Als Orientierungswert für eine akzeptable Reliabilität gilt 0,60.",
                    "Für Österreich werden die nach der explorativen Faktorenanalyse angepassten Skalen ausgewiesen.")
  )
}

render_rq1_itemzuordnung <- function() {
  path <- file.path(dirname(efa_csv_dir), "02_F_h1_1_factor_discriminant_robustness",
                    "tables", "15_appendix_ambiguous_item_assignment_loadings.csv")
  tab <- readr::read_csv(path, show_col_types = FALSE) |>
    dplyr::arrange(match(study, names(rq1_laender)), item) |>
    dplyr::transmute(
      Land = study_label,
      Item = dplyr::recode(item, "Kompromiss / Anti-Kompromiss" = "Kompromiss",
                           "Vertrauen / politisches Misstrauen" = "Vertrauen"),
      Haupt_POPU = rq1_zahl(loading_popu_baseline), Haupt_PRG = rq1_zahl(loading_prg_baseline),
      Alternativ_POPU = rq1_zahl(loading_popu_alternative),
      Alternativ_PRG = rq1_zahl(loading_prg_alternative),
      Alpha_Haupt = rq1_zahl(popu_alpha_baseline), Alpha_Alternativ = rq1_zahl(popu_alpha_alternative)
    )
  rq1_vergleichstabelle(
    tab, titel = c("Land", "Item", "POPU", "PRG", "POPU", "PRG", "Haupt", "Alternativ"),
    gruppen = c(" " = 2, "Hauptzuordnung" = 2, "Alternative Zuordnung" = 2, "Cronbachs α (POPU)" = 2),
    breite = c(2.85, 2.0, 1.3, 1.35, 1.5, 1.5, 1.5, 1.6), links = 1:2,
    absatz = !duplicated(tab$Land, fromLast = TRUE),
    hinweis = paste(
      "Die Ladungen stammen aus der EFA mit obliquer Target-Rotation.",
      "In der Hauptzuordnung gehören Kompromissbereitschaft und politisches Vertrauen zu PRG.",
      "In der Alternative wird das jeweilige Item umgepolt und als Kompromissablehnung oder",
      "politisches Misstrauen POPU zugeordnet. Eine negative PRG-Ladung kennzeichnet den Gegenpol",
      "zur pragmatischen Perspektive. Bei gleichen Daten und gleicher Faktorenzahl bleibt",
      "die globale Modellpassung gleich."
    )
  )
}

render_rq1_popvarianten <- function() {
  path <- find_popalt_table("02_reliability_alternative_populism_alpha_omega.csv")
  tab <- readr::read_csv(path, show_col_types = FALSE) |>
    dplyr::arrange(match(election_study_id, names(rq1_laender)), scale) |>
    dplyr::transmute(
      Land = study_label,
      Skala = dplyr::recode(
        scale, POPU_A_additive = "A. POPU1–POPU5",
        POPU_B_additive_full = "B. POPU1–POPU5 + Kompromissitem",
        POPU_C_anti_elite = "Anti-Elitismus (POPU2–POPU5)", .default = label
      ),
      N = n, Items = n_items, Alpha = rq1_zahl(alpha), Omega = rq1_zahl(omega)
    )
  rq1_vergleichstabelle(
    tab, titel = c("Land", "Skala", "N", "Items", "α", "ω"),
    breite = c(3.05, 6.45, 1.35, 0.9, 1.0, 1.0), links = 1:2,
    absatz = !duplicated(tab$Land, fromLast = TRUE),
    hinweis = paste("Variante B ergänzt die additive Skala A um ein Item zur Ablehnung politischer Kompromisse.",
                    "Die anti-elitistische Subskala lässt das Item",
                    "zur Volkssouveränität (POPU1) aus. N gibt die Zahl der einbezogenen Personen an.",
                    "α = Cronbachs Alpha, ω = McDonalds Omega.")
  )
}
