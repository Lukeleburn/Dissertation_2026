# =============================================================================
# DISS_2026 — 08b_ECONOMIC_DATACLEANING.R
# Wirtschaftsdaten: World Bank API → processed
# =============================================================================
# Indikatoren:
#   GRUPPE A (Kernindikatoren):
#     - GDP pro Kopf (konstant 2015 USD)
#     - Inflationsrate (%)
#     - Arbeitslosenquote (%)
#     - Gini-Koeffizient
#
#   GRUPPE B (Krisenkontext):
#     - Jugendarbeitslosigkeit (%)
#     - Staatsverschuldung (% BIP)
#
# Länder: Österreich (AT), Deutschland (DE), Griechenland (GR)
# Jahre:  2000-2025
#
# Output:
#   - econ_processed.rds
#   - econ_processed.csv
#   - econ_codebook.rds
#   - econ_codebook.txt
# =============================================================================

library(dplyr)
library(WDI)

# =============================================================================
# PFADE
# =============================================================================

project_root       <- getwd()
data_processed_dir <- file.path(project_root, "data", "processed")
references_dir     <- file.path(project_root, "references")

if (!dir.exists(data_processed_dir)) {
  dir.create(data_processed_dir, recursive = TRUE, showWarnings = FALSE)
}
if (!dir.exists(references_dir)) {
  dir.create(references_dir, recursive = TRUE, showWarnings = FALSE)
}

# =============================================================================
# Step 1: Indikator-Definitionen
# =============================================================================

indicators <- c(
  # GRUPPE A
  "NY.GDP.PCAP.KD",    # GDP pro Kopf (konstant 2015 USD)
  "FP.CPI.TOTL.ZG",    # Inflationsrate (Verbraucherpreise, %)
  "SL.UEM.TOTL.ZS",    # Arbeitslosenquote (% Erwerbsbevölkerung)
  "SI.POV.GINI",       # Gini-Koeffizient (Einkommensungleichheit)

  # GRUPPE B
  "SL.UEM.1524.ZS",    # Jugendarbeitslosigkeit (15-24 Jahre, %)
  "GC.DOD.TOTL.GD.ZS"  # Staatsverschuldung (% BIP)
)

# Codebook-Metadaten je Indikator
indicator_meta <- list(

  NY.GDP.PCAP.KD = list(
    new_name    = "gdp_per_capita_const",
    description = "BIP pro Kopf (konstant 2015 USD)",
    gruppe      = "A",
    scale       = "USD (konstant 2015)",
    direction   = "Höher = größere Wirtschaftsleistung pro Person",
    meaning     = "Inflationsbereinigtes BIP pro Kopf. Geeignet für Ländervergleiche über Zeit.",
    source      = "World Bank National Accounts / OECD",
    wb_code     = "NY.GDP.PCAP.KD",
    years       = "2000-2025"
  ),

  FP.CPI.TOTL.ZG = list(
    new_name    = "inflation_rate",
    description = "Inflationsrate (Verbraucherpreise, %)",
    gruppe      = "A",
    scale       = "Prozent (jährliche Veränderungsrate)",
    direction   = "Höher = stärkere Preissteigerung",
    meaning     = "Jährliche Veränderung des Verbraucherpreisindex (CPI).",
    source      = "World Bank / IMF",
    wb_code     = "FP.CPI.TOTL.ZG",
    years       = "2000-2025"
  ),

  SL.UEM.TOTL.ZS = list(
    new_name    = "unemployment_rate",
    description = "Arbeitslosenquote (% der Erwerbsbevölkerung)",
    gruppe      = "A",
    scale       = "Prozent",
    direction   = "Höher = mehr Arbeitslosigkeit",
    meaning     = "Anteil der Arbeitslosen an der gesamten Erwerbsbevölkerung (ILO-Definition).",
    source      = "ILO / World Bank",
    wb_code     = "SL.UEM.TOTL.ZS",
    years       = "2000-2025"
  ),

  SI.POV.GINI = list(
    new_name    = "gini_coefficient",
    description = "Gini-Koeffizient (Einkommensungleichheit)",
    gruppe      = "A",
    scale       = "0-100 (0 = vollkommen gleich, 100 = vollkommen ungleich)",
    direction   = "Höher = größere Ungleichheit",
    meaning     = paste0(
      "Maß für die Einkommensungleichheit innerhalb eines Landes. ",
      "Achtung: Werte liegen nur sporadisch vor (nicht jedes Jahr)."
    ),
    source      = "World Bank / Luxembourg Income Study",
    wb_code     = "SI.POV.GINI",
    years       = "unregelmäßig, ca. alle 3-5 Jahre"
  ),

  SL.UEM.1524.ZS = list(
    new_name    = "youth_unemployment_rate",
    description = "Jugendarbeitslosenquote (15-24 Jahre, %)",
    gruppe      = "B",
    scale       = "Prozent",
    direction   = "Höher = mehr Jugendarbeitslosigkeit",
    meaning     = paste0(
      "Anteil der arbeitslosen 15-24-Jährigen an der Erwerbsbevölkerung dieser Altersgruppe. ",
      "Besonders relevant für Griechenland (Schuldenkrise 2010-2018)."
    ),
    source      = "ILO / World Bank",
    wb_code     = "SL.UEM.1524.ZS",
    years       = "2000-2025"
  ),

  GC.DOD.TOTL.GD.ZS = list(
    new_name    = "govt_debt_pct_gdp",
    description = "Staatsverschuldung (% des BIP)",
    gruppe      = "B",
    scale       = "Prozent des BIP",
    direction   = "Höher = höhere Staatsverschuldung",
    meaning     = paste0(
      "Gesamte Staatsschulden als Anteil am Bruttoinlandsprodukt. ",
      "Besonders relevant für Griechenland (Schuldenkrise)."
    ),
    source      = "World Bank / IMF",
    wb_code     = "GC.DOD.TOTL.GD.ZS",
    years       = "2000-2025"
  )
)

cat("✅ Indikator-Definitionen gesetzt | N =", length(indicators), "\n")

# =============================================================================
# Step 2: Daten laden via World Bank API
# =============================================================================

cat("\n Lade Wirtschaftsdaten von World Bank API...\n")
cat("   Länder: AT, DE, GR\n")
cat("   Jahre:  2000-2025\n")
cat("   Indikatoren:", length(indicators), "\n\n")

econ_raw <- WDI(
  country   = c("AT", "DE", "GR"),
  indicator = indicators,
  start     = 2000,
  end       = 2025,
  extra     = FALSE
)

cat("✅ Rohdaten geladen | N =", nrow(econ_raw), "\n")

# =============================================================================
# Step 3: Umbenennen + Bereinigen
# =============================================================================

cat("\n Bereinige und benenne Variablen um...\n")

# Rename-Vektor aus Metadaten bauen
econ_processed <- econ_raw %>%
  rename(
    country_iso2            = iso2c,
    country_name            = country,
    # Gruppe A
    gdp_per_capita_const    = NY.GDP.PCAP.KD,
    inflation_rate          = FP.CPI.TOTL.ZG,
    unemployment_rate       = SL.UEM.TOTL.ZS,
    gini_coefficient        = SI.POV.GINI,
    # Gruppe B
    youth_unemployment_rate = SL.UEM.1524.ZS,
    govt_debt_pct_gdp       = GC.DOD.TOTL.GD.ZS
  ) %>%
  mutate(
    country_name = recode(country_name,
                          "Austria" = "Österreich",
                          "Germany" = "Deutschland",
                          "Greece"  = "Griechenland"
    )
  ) %>%
  select(
    country_name,
    country_iso2,
    year,
    gdp_per_capita_const,
    inflation_rate,
    unemployment_rate,
    gini_coefficient,
    youth_unemployment_rate
    ) %>%
  arrange(country_name, year)

cat("✅ Bereinigt | N =", nrow(econ_processed), "\n")

# =============================================================================
# Step 4: Qualitätsprüfung
# =============================================================================

cat("\n============================================================\n")
cat("QUALITÄTSPRÜFUNG\n")
cat("============================================================\n")

cat("\nLänder im Datensatz:\n")
print(
  econ_processed %>%
    distinct(country_name, country_iso2) %>%
    arrange(country_iso2)
)

cat("\nJahresabdeckung:\n")
print(
  econ_processed %>%
    summarise(
      min_year = min(year),
      max_year = max(year),
      n_jahre  = n_distinct(year)
    )
)

cat("\nBeobachtungen je Land:\n")
print(
  econ_processed %>%
    group_by(country_name) %>%
    summarise(n = n(), .groups = "drop")
)

cat("\nFehlende Werte je Variable:\n")
missing_df <- data.frame(
  variable        = names(econ_processed),
  n_missing       = colSums(is.na(econ_processed)),
  pct_missing     = round(colMeans(is.na(econ_processed)) * 100, 1)
)
print(missing_df)

cat("\nDeskriptive Statistiken:\n")
print(summary(
  econ_processed %>%
    select(-country_name, -country_iso2, -year)
))

# =============================================================================
# Step 5: Codebook erstellen
# =============================================================================

cat("\n Erstelle Codebook...\n")

codebook_econ <- list(
  dataset_info = list(
    creation_date  = Sys.Date(),
    description    = "Wirtschaftsindikatoren für Österreich, Deutschland, Griechenland (2000-2025)",
    source         = "World Bank API via WDI R-Package",
    countries      = list(
      Oesterreich  = "AT",
      Deutschland  = "DE",
      Griechenland = "GR"
    ),
    year_range        = c(2000, 2025),
    n_observations    = nrow(econ_processed),
    n_variables       = ncol(econ_processed),
    gruppe_A          = c("gdp_per_capita_const", "inflation_rate",
                          "unemployment_rate", "gini_coefficient"),
    gruppe_B          = c("youth_unemployment_rate", "govt_debt_pct_gdp"),
    hinweis_gini      = paste0(
      "Gini-Werte liegen nur sporadisch vor (nicht jedes Jahr). ",
      "Für Visualisierungen ggf. interpolieren oder nur vorhandene Punkte zeigen."
    )
  ),
  variables = indicator_meta
)

# RDS speichern
saveRDS(
  codebook_econ,
  file.path(data_processed_dir, "econ_codebook.rds")
)
cat("✅ Gespeichert: econ_codebook.rds\n")

# =============================================================================
# Step 6: Codebook als TXT
# =============================================================================

txt_path <- file.path(references_dir, "econ_codebook.txt")
txt_file <- file(txt_path, "w", encoding = "UTF-8")

writeLines(c(
  "================================================================================",
  "WIRTSCHAFTSINDIKATOREN CODEBOOK",
  "Österreich, Deutschland, Griechenland — 2000-2025",
  "================================================================================",
  "",
  paste("Erstellt:",      Sys.Date()),
  paste("Quelle:",        "World Bank API (WDI R-Package)"),
  paste("Beobachtungen:", nrow(econ_processed)),
  paste("Variablen:",     ncol(econ_processed)),
  "",
  "GRUPPE A — Kernindikatoren:",
  "  gdp_per_capita_const, inflation_rate, unemployment_rate, gini_coefficient",
  "",
  "GRUPPE B — Krisenkontext:",
  "  youth_unemployment_rate, govt_debt_pct_gdp",
  "",
  "HINWEIS GINI:",
  "  Werte liegen nur sporadisch vor (nicht jährlich).",
  "",
  "================================================================================",
  "VARIABLEN",
  "================================================================================",
  ""
), txt_file)

for (wb_code in names(indicator_meta)) {
  m <- indicator_meta[[wb_code]]
  writeLines(c(
    paste0("\n", m$new_name),
    "─────────────────────────────────────────────────────────────",
    paste0("World Bank Code: ", wb_code),
    paste0("Beschreibung:    ", m$description),
    paste0("Gruppe:          ", m$gruppe),
    paste0("Skala:           ", m$scale),
    paste0("Richtung:        ", m$direction),
    paste0("Bedeutung:       ", m$meaning),
    paste0("Quelle:          ", m$source),
    paste0("Verfügbarkeit:   ", m$years),
    ""
  ), txt_file)
}

writeLines(c(
  "",
  "================================================================================",
  "FEHLENDE WERTE",
  "================================================================================",
  ""
), txt_file)

for (i in 1:nrow(missing_df)) {
  writeLines(
    paste0(
      sprintf("%-35s", missing_df$variable[i]),
      "fehlend: ", missing_df$n_missing[i],
      " (", missing_df$pct_missing[i], "%)"
    ),
    txt_file
  )
}

writeLines(c(
  "",
  "================================================================================",
  "VERWENDUNG IN R",
  "================================================================================",
  "",
  "  econ <- readRDS('data/processed/econ_processed.rds')",
  "  codebook_econ <- readRDS('data/processed/econ_codebook.rds')",
  "",
  "================================================================================",
  "END OF CODEBOOK",
  "================================================================================"
), txt_file)

close(txt_file)
cat("✅ Gespeichert: econ_codebook.txt\n")

# =============================================================================
# Step 7: Datensatz speichern
# =============================================================================

saveRDS(
  econ_processed,
  file.path(data_processed_dir, "econ_processed.rds")
)
cat("✅ Gespeichert: econ_processed.rds\n")

write.csv(
  econ_processed,
  file.path(data_processed_dir, "econ_processed.csv"),
  row.names = FALSE
)
cat("✅ Gespeichert: econ_processed.csv\n")

# =============================================================================
# FERTIG
# =============================================================================

cat("\n============================================================\n")
cat("FERTIG\n")
cat("============================================================\n")
cat("Outputs (data/processed/):\n")
cat("  - econ_processed.rds\n")
cat("  - econ_processed.csv\n")
cat("  - econ_codebook.rds\n")
cat("  - references/econ_codebook.txt\n\n")
cat("Variablen:\n")
for (wb_code in names(indicator_meta)) {
  m <- indicator_meta[[wb_code]]
  cat(sprintf(
    "  [Gruppe %s] %-30s %s\n",
    m$gruppe, m$new_name, m$description
  ))
}
cat("============================================================\n\n")
