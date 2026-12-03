# Einmalige, reproduzierbare Extraktion aus dem unveraenderten ParlGov-2024-Archiv.
# Rscript .../extract_parlgov_reference_metadata.R /pfad/parlgov-stable.db
# Quelle: https://doi.org/10.7910/DVN/2VZ5ZC, Datei 10437086 (V1).
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L, file.exists(args[[1]]))
root <- normalizePath(getwd())
while (!file.exists(file.path(root, "DISS_2026.Rproj"))) {
  parent <- dirname(root)
  if (identical(root, parent)) stop("Projektwurzel nicht gefunden.")
  root <- parent
}
refs <- readr::read_csv(file.path(root, "outputs/party_populism_zeitgeist/tables/42_poppa_pre_fieldwork_reference_elections.csv"), show_col_types = FALSE)
query <- paste0(
  "SELECT c.name_short AS country_short,e.id AS election_id,e.date AS election_date,",
  "r.id AS result_id,r.party_id AS parlgov_id,r.alliance_id,r.vote_share AS reported_vote_share,",
  "p.name_short AS parlgov_party_short,p.name AS parlgov_party_name,",
  "p.name_english AS parlgov_party_english,r.description,r.comment,r.data_source ",
  "FROM election_result r JOIN election e ON e.id=r.election_id ",
  "JOIN country c ON c.id=e.country_id JOIN party p ON p.id=r.party_id ",
  "WHERE r.election_id IN (", paste(sort(unique(refs$election_id)), collapse=","), ") ",
  "ORDER BY c.name_short,e.date,r.party_id;"
)
rows <- system2("sqlite3", c("-readonly", "-json", shQuote(normalizePath(args[[1]])), shQuote(query)), stdout=TRUE)
d <- jsonlite::fromJSON(paste(rows, collapse="\n"))
stopifnot(!anyDuplicated(d[c("election_id", "parlgov_id")]))
dest <- file.path(root, "analysis/party_populism/metadata")
dir.create(dest, showWarnings=FALSE)
readr::write_csv(d, file.path(dest, "parlgov_2024_reference_results.csv"))
cat(nrow(d), "ParlGov-Referenzergebnisse extrahiert.\n")
