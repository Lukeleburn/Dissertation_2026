# ParlGov-Zuordnungen fuer die Punktgroessen, getrennt von den bestehenden
# Schaetzgewichten. Keine Aenderung der ungewichteten Positionsanalysen.
resolve_panel_size_votes <- function() {
  # Die einfache view_election enthaelt nicht alle Buendnismitglieder. Die
  # Originaltabelle election_result derselben Version macht diese sichtbar.
  metadata_file <- file.path(PROJECT_ROOT, "analysis/party_populism/metadata/parlgov_2024_reference_results.csv")
  metadata <- readr::read_csv(metadata_file, show_col_types = FALSE)
  refs <- metadata |>
    inner_join(mainstream_results$reference_elections,
      by = c("country_short", "election_id", "election_date"), relationship = "many-to-many") |>
    select(country_short, wave_year, election_id, election_date, result_id, alliance_id,
           parlgov_id, reported_vote_share, parlgov_party_short, parlgov_party_name,
           parlgov_party_english, description)
  stopifnot(!anyDuplicated(refs[c("country_short", "wave_year", "parlgov_id")]))

  # Eindeutige bestehende Zuordnung derselben POPPA-Partei zwischen den Wellen
  # weiterverwenden. Der ParlGov-Schluessel muss in der Zielwahl vorkommen.
  identities <- mainstream_results$votes |>
    filter(!is.na(parlgov_id), n_best_ids == 1L) |>
    distinct(country_short, poppa_id, parlgov_id) |>
    add_count(country_short, poppa_id, name = "n_identity_ids") |>
    filter(n_identity_ids == 1L) |>
    select(-n_identity_ids)
  baseline_identities <- mainstream_results$votes |>
    filter(wave_year == 2018L, !is.na(parlgov_id), n_best_ids == 1L) |>
    select(country_short, poppa_id, parlgov_id)
  identities <- bind_rows(baseline_identities, identities) |>
    distinct(country_short, poppa_id, .keep_all = TRUE)
  propagated <- poppa_crosswalk |>
    select(pp_row_id, country_short, poppa_id, wave_year) |>
    inner_join(identities, by = c("country_short", "poppa_id")) |>
    transmute(pp_row_id, country_short, wave_year, parlgov_id,
      vote_match_method = "ParlGov-ID derselben POPPA-Partei (Wellenabgleich)", vote_match_rank = 1L)

  # ParlGov speichert Namensvarianten teils mit | getrennt. Einzelne vollstaendige
  # Varianten werden exakt abgeglichen, nicht per unscharfer Aehnlichkeit.
  aliases <- bind_rows(parlgov_elections |>
    select(country_short = country_name_short, parlgov_id = party_id,
           party_name_short, party_name, party_name_english),
    metadata |> transmute(country_short, parlgov_id, party_name_short = parlgov_party_short,
      party_name = parlgov_party_name, party_name_english = parlgov_party_english)) |>
    distinct() |>
    pivot_longer(starts_with("party_name"), values_to = "alias") |>
    tidyr::separate_longer_delim(alias, delim = "|") |>
    mutate(party_key = normalize_party_name(alias)) |>
    filter(!is.na(party_key), nzchar(party_key)) |>
    distinct(country_short, parlgov_id, party_key)
  aliases <- refs |>
    select(country_short, wave_year, parlgov_id) |>
    inner_join(aliases, by = c("country_short", "parlgov_id"), relationship = "many-to-many") |>
    add_count(country_short, wave_year, party_key, name = "n_alias_ids") |>
    filter(n_alias_ids == 1L) |>
    select(-n_alias_ids)
  name_candidates <- poppa_parlgov_base |>
    select(pp_row_id, country_short, wave_year, key_short, key_english, key_original) |>
    pivot_longer(starts_with("key_"), names_to = "name_kind", values_to = "party_key") |>
    filter(!is.na(party_key), nzchar(party_key)) |>
    inner_join(aliases, by = c("country_short", "wave_year", "party_key")) |>
    transmute(pp_row_id, country_short, wave_year, parlgov_id,
      vote_match_method = paste0("Exakte ParlGov-Namensvariante: ", name_kind),
      # Eindeutiger Vollname geht alten IDs vor: der integrierte POPPA-Datensatz
      # korrigiert teilweise Namen/Einheiten gegenueber der alten Welle-1-Datei.
      vote_match_rank = case_when(name_kind == "key_original" ~ 0L,
                                  name_kind == "key_english" ~ 2L, TRUE ~ 4L))
  candidates <- bind_rows(propagated, name_candidates,
      bind_rows(candidate_wave1, candidate_partyfacts, candidate_populist)) |>
    inner_join(refs, by = c("country_short", "wave_year", "parlgov_id")) |>
    distinct()
  best <- candidates |>
    group_by(pp_row_id) |>
    filter(vote_match_rank == min(vote_match_rank)) |>
    mutate(n_best_ids = n_distinct(parlgov_id)) |>
    arrange(parlgov_id, vote_match_method) |>
    slice_head(n = 1L) |>
    ungroup()
  duplicates <- best |>
    filter(n_best_ids == 1L) |>
    count(country_short, wave_year, election_id, parlgov_id, name = "n_vote_users") |>
    filter(n_vote_users > 1L)
  joint_lists <- refs |>
    filter(!is.na(alliance_id), !is.finite(reported_vote_share)) |>
    distinct(wave_year, result_id = alliance_id) |>
    mutate(joint_list_total = TRUE)
  poppa_crosswalk |>
    select(pp_row_id, country_short, poppa_id, party_short, wave_year) |>
    left_join(best |> select(-country_short, -wave_year), by = "pp_row_id") |>
    left_join(duplicates, by = c("country_short", "wave_year", "election_id", "parlgov_id")) |>
    left_join(joint_lists, by = c("wave_year", "result_id")) |>
    mutate(
      # ParlGov berichtet einen gemeinsamen Listenanteil teils unter dem Kopf
      # der Liste. Diesen Quellenbezug offenlegen, niemals an Mitglieder kopieren.
      vote_basis = case_when(
        is.na(parlgov_id) ~ "Kein Ergebniseintrag zugeordnet",
        !is.finite(reported_vote_share) & !is.na(alliance_id) ~ "Buendnismitglied ohne separaten Stimmenanteil",
        !is.finite(reported_vote_share) ~ "Ergebniseintrag ohne Stimmenanteil",
        coalesce(joint_list_total, FALSE) ~ "Gemeinsame Liste, unter dieser ParlGov-Partei berichtet",
        TRUE ~ "Eigenstaendiger Ergebniseintrag"),
      identity_conflict = country_short == "CHE" & poppa_id == 2808
    ) |>
    mutate(size_vote_valid = !is.na(parlgov_id) & !is.na(n_best_ids) & n_best_ids == 1L &
      is.na(n_vote_users) & !identity_conflict & is.finite(reported_vote_share) &
      reported_vote_share >= 0 & reported_vote_share <= 100,
      size_vote_share = if_else(size_vote_valid, reported_vote_share, NA_real_),
      weight_status = case_when(
        identity_conflict ~ "POPPA-Einheitenkonflikt: alte ID EVP, integrierter Name EDU",
        is.na(parlgov_id) ~ "Kein Parteiergebnis in der Referenzwahl zugeordnet",
        n_best_ids > 1L ~ "Mehrdeutiger Match",
        !is.na(n_vote_users) ~ "Wahlergebnis mehreren POPPA-Einheiten zugeordnet",
        !is.finite(reported_vote_share) ~ "ParlGov-ID vorhanden, separater Stimmenanteil fehlt",
        !size_vote_valid ~ "Ungueltiger Stimmenanteil",
        TRUE ~ "Verwendbar"))
}
