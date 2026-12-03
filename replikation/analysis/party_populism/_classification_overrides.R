# Projektspezifische Klassifikation, vom Autor ausdruecklich festgelegt.
# SYRIZA wird durchgehend als populistisch-radikal links behandelt.
# Abweichung: PopuList 4.0 beendet die radikal-linke Kerneinstufung 2015.
# Unveraendert bleiben Rohdateien, Populismusstatus und alle POPPA-Messwerte.
# Identitaeten NICHT verwechseln: POPPA 1301, ParlGov 1592, PartyFacts 301.

poppa_classification_note <- c(
  "Parteiklassifikation nach Rooduijn et al. (2026) und Merkmalswerte nach Zaslove et al. (2024).",
  "Die Einteilung in Parteifamilien berücksichtigt zusätzlich die Angaben aus POPPA."
)

poppa_other_families_note <- "„Andere“ umfasst agrarische, konfessionelle und regionalistische Parteien sowie Parteien ohne Familienzuordnung."

project_syriza_override <- function(country, populist, farleft,
                                   poppa_id = NA_integer_, parlgov_id = NA_integer_) {
  country %in% c("GRC", "Greece") & (poppa_id %in% 1301L | parlgov_id %in% 1592L) &
    populist %in% TRUE & !(farleft %in% TRUE)
}

apply_project_poppa_classification <- function(data) {
  data |>
    dplyr::mutate(
      farleft_core_source = farleft_core,
      classification_override = project_syriza_override(
        country_short, populist_core, farleft_core, poppa_id = poppa_id),
      farleft_core = farleft_core | classification_override
    )
}

# Offizielle Zeitreihen schreiben die Klassifikation der letzten Wahl fort.
# Deshalb erfolgt die Umschichtung erst ab der ersten Wahl NACH 2015 (2019),
# nicht schon 2016: bis 2018 liegt SYRIZA ohnehin im linken Segment.
# Der nationale SYRIZA-Anteil wird von "nur populistisch" nach links verlagert.
# Jede Umschichtung muss mit einem vorhandenen ParlGov-Wahlergebnis belegbar sein.
apply_project_vote_classification <- function(country_year, elections) {
  syriza <- elections |>
    dplyr::filter(country_name_short == "GRC", party_id == 1592L, is.finite(vote_share)) |>
    dplyr::select(election_date, vote_share) |>
    dplyr::distinct() |>
    dplyr::arrange(election_date)
  stopifnot(nrow(syriza) > 0L, !anyDuplicated(syriza$election_date))
  adjusted <- country_year
  adjusted$project_syriza_transfer <- 0
  for (i in which(country_year$country_short == "GRC")) {
    prior <- which(syriza$election_date <= as.Date(paste0(country_year$year[[i]], "-12-31")))
    if (!length(prior)) next
    last <- syriza[tail(prior, 1L), ]
    if (last$election_date <= as.Date("2015-12-31")) next
    # In den aktuell vorliegenden Griechenland-Aggregaten entspricht das
    # gesamte Segment "nur populistisch" exakt SYRIZA. Bei neuen Daten stoppen
    # wir statt einer stillen Umbuchung weiterer/anders klassifizierter Parteien.
    if (abs(country_year$populist_votes[[i]] - last$vote_share) > 1e-6) {
      stop("SYRIZA-Umschichtung: Quellaggregat/Wahlergebnis stimmen nicht ueberein; Jahr ",
           country_year$year[[i]], ". Neue Daten bitte zuerst pruefen.")
    }
    adjusted$project_syriza_transfer[[i]] <- last$vote_share
  }
  adjusted$left_populist_votes <- country_year$left_populist_votes + adjusted$project_syriza_transfer
  adjusted$populist_votes <- country_year$populist_votes - adjusted$project_syriza_transfer
  adjusted$c2_left_votes <- country_year$c2_left_votes + adjusted$project_syriza_transfer
  adjusted
}

project_europe_vote_classification <- function(official, original, adjusted) {
  result <- official
  # Nur die zwei betroffenen Kategorien/Jahre neu berechnen. So bleiben alle
  # anderen Werte einschliesslich offizieller Rundungen exakt erhalten.
  for (yr in unique(adjusted$year[adjusted$project_syriza_transfer > 0])) {
    before <- original[original$year == yr, ]
    after <- adjusted[adjusted$year == yr, ]
    for (category in c("far-left populist", "populist")) {
      variable <- if (category == "populist") "populist_votes" else "left_populist_votes"
      index <- which(result$year == yr & result$party == category)
      stopifnot(length(index) == 1L)
      original_mean <- round(weighted.mean(before[[variable]], before$weight, na.rm = TRUE), 2)
      if (abs(original_mean - official$vote_share[[index]]) > 1e-8) {
        stop("Europaeisches Quellaggregat nicht reproduzierbar: ", yr, "/", category)
      }
      # Nur die exakte SYRIZA-Komponente umverteilen. Eine erneute separate
      # Rundung beider Segmente koennte den Gesamtanteil um 0,01 veraendern.
      delta <- weighted.mean(after[[variable]], after$weight, na.rm = TRUE) -
        weighted.mean(before[[variable]], before$weight, na.rm = TRUE)
      result$vote_share[[index]] <- official$vote_share[[index]] + delta
    }
  }
  result
}
