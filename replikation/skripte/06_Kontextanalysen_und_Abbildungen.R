# Kontextanalysen und ergänzende Abbildungen
#
# Eingaben: Lokale Stände der Kontextdaten und die im Paket dokumentierten Parteienzuordnungen.
# Ergebnis: Kontexttabellen und Grafiken für Kapitel 4 und 11 sowie die Theoriegrafik für Kapitel 3.
#
# Abschnitte in Ausführungsreihenfolge
#   kontext-03            V-Dem aufbereiten (Archiv)
#   kontext-04            Demokratie- und Wirtschaftsindikatoren darstellen (Archiv)
#   kontext-05            ParlGov und CSES-Parteien zuordnen (Archiv)
#   kontext-06            Wahltabellen erstellen (Archiv)
#   kontext-07            Manifesto-Daten zuordnen (Archiv)
#   kontext-08            Programmschwerpunkte und Links-Rechts-Indizes (Archiv)
#   kontext-09            CHES-Daten zuordnen (Archiv)
#   kontext-10            Zeitreihen und Positionsveränderungen der Parteien (Archiv)
#   kontext-11            Stimmenanteile und Parteifamilien (Archiv)
#   kontext-12            Regelbindung und Kompromissbereitschaft (Archiv)
#   grafik-theorie        Theoriegrafik für Kapitel 3 (Archiv)
#   grafik-druckanhang    Druckabbildungen A.1 bis A.6 aus RQ1/RQ2 setzen (Archiv)
#   grafik-vdem-druck    V-Dem-Übersichten für den Druck exportieren (Archiv)
#   grafik-kontext        Kontextabbildungen für den Druck übernehmen (Archiv · Python)
#
# Gesamten Baustein in der Laufkopie starten: Rscript --vanilla skripte/06_Kontextanalysen_und_Abbildungen.R
# Einzelnen Abschnitt starten, z. B.: python3 replikation.py schritt kontext-03
# Jeder R-Abschnitt läuft in einer eigenen R-Sitzung.

source("ablauf/baustein.R", local = TRUE)

# Beim direkten Aufruf startet der Baustein sofort. Beim Sourcen in RStudio
# bleibt die Sitzung nach der Ausführung geöffnet.
if (!interactive() && sys.nframe() == 0L) {
  baustein_starten("kontext")
  quit(save = "no")
}

baustein_starten("kontext", {

# kontext-03  V-Dem aufbereiten ----
# @schritt kontext-03
# =============================================================================
# V-Dem Data Processing Script - Complete Pipeline
# =============================================================================
# This script:
# 1. Loads locally saved V-Dem data (from setup_vdem.R)
# 2. Filters for Austria (144), Germany (77), Greece (164) and years 2000-2025
# 3. Selects, renames, and structures key variables
# 4. Creates comprehensive codebook with interpretations
# 5. Saves processed data and metadata
#
# Prerequisite: Run analysis/setup_vdem.R first to download data locally
#
# Output:
#   - vdem_processed.rds (main analysis dataset with renamed variables)
#   - vdem_codebook.rds (complete metadata with interpretations)
#   - vdem_processed.csv (for reference/sharing)
# =============================================================================

library(dplyr)

# Set up project paths
project_root <- getwd()
data_raw_dir <- file.path(project_root, "data", "raw")
data_processed_dir <- file.path(project_root, "data", "processed")

# Create processed data directory if needed
if (!dir.exists(data_processed_dir)) {
  dir.create(data_processed_dir, recursive = TRUE, showWarnings = FALSE)
}

# =============================================================================
# Step 1: Load locally saved V-Dem data
# =============================================================================

cat("\n📥 Loading locally saved V-Dem data...\n")

vdem_path <- file.path(data_raw_dir, "vdem_full.rds")

if (!file.exists(vdem_path)) {
  stop("\n❌ Error: vdem_full.rds not found!\n",
       "Eingabedatei data/raw/vdem_full.rds bereitstellen (siehe ablauf/kontext_eingaben.tsv).\n",
       "to download the data first.")
}

vdem_full <- readRDS(vdem_path)
cat("✅ Data loaded! Dimensions:", nrow(vdem_full), "rows ×", ncol(vdem_full), "columns\n")

# =============================================================================
# Step 2: Check which variables exist
# =============================================================================

cat("\n🔍 Checking available variables...\n")

original_vars_list <- c(
  "country_id", "country_name", "country_text_id", "year",
  "v2x_polyarchy", "v2x_libdem", "v2x_partipdem", "v2x_delibdem", "v2x_egaldem",
  "v2xdd_dd", "v2xdl_delib", "v2x_egal", "v2xeg_eqdr", "v2x_cspart", "v2x_jucon", "v2x_suffr",
  "v2dlreason", "v2dlcountr", "v2dlconslt", "v2dlengage",
  "v2pepwrses", "v2pepwrsoc", "v2pepwrgen",
  "v2exl_legitideol", "v2cacamps", "v2cagenmob", "v2cademmob", "v2caautmob",
  "v2xpe_exlsocgr", "v2x_corr",
  "v2xpas_democracy", "v2xpas_exclusion", "v2xpas_economic",
  "v2xpas_economic_government", "v2xpas_economic_opposition",
  "e_gdp", "e_gdppc", "e_miinflat"
)

available <- original_vars_list[original_vars_list %in% colnames(vdem_full)]
missing <- original_vars_list[!original_vars_list %in% colnames(vdem_full)]

cat("✅ Available variables:", length(available), "\n")
if (length(missing) > 0) {
  cat("⚠️  Missing variables:", paste(missing, collapse = ", "), "\n")
}

original_vars <- available

# =============================================================================
# Step 3: Define variable mapping with comprehensive metadata
# =============================================================================

variable_mapping <- list(

  # IDENTIFICATION VARIABLES
  country_id = list(
    original_name = "country_id",
    new_name = "country_id",
    description = "V-Dem Country ID",
    type = "identifier"
  ),

  country_name = list(
    original_name = "country_name",
    new_name = "country_name",
    description = "Country Name",
    type = "identifier"
  ),

  year = list(
    original_name = "year",
    new_name = "year",
    description = "Calendar Year",
    type = "identifier"
  ),

  # MAIN DEMOCRACY INDICES

  v2x_polyarchy = list(
    original_name = "v2x_polyarchy",
    new_name = "electoral_democracy_index",
    description = "Electoral Democracy Index",
    type = "continuous_0_1",
    interpretation = list(
      scale = "0 to 1",
      direction = "Higher = more democratic",
      meaning = "Extent of electoral democracy: competitiveness of elections, suffrage, etc."
    )
  ),

  v2x_libdem = list(
    original_name = "v2x_libdem",
    new_name = "liberal_democracy_index",
    description = "Liberal Democracy Index",
    type = "continuous_0_1",
    interpretation = list(
      scale = "0 to 1",
      direction = "Higher = more democratic",
      meaning = "Extent of liberal democracy: rule of law, checks and balances, etc."
    )
  ),

  v2x_partipdem = list(
    original_name = "v2x_partipdem",
    new_name = "participatory_democracy_index",
    description = "Participatory Democracy Index",
    type = "continuous_0_1",
    interpretation = list(
      scale = "0 to 1",
      direction = "Higher = more democratic",
      meaning = "Extent of participatory democracy: citizen engagement, direct participation, etc."
    )
  ),

  v2x_delibdem = list(
    original_name = "v2x_delibdem",
    new_name = "deliberative_democracy_index",
    description = "Deliberative Democracy Index",
    type = "continuous_0_1",
    interpretation = list(
      scale = "0 to 1",
      direction = "Higher = more democratic",
      meaning = "Extent of deliberative democracy: reasoned discussion, consideration of arguments, etc."
    )
  ),

  v2x_egaldem = list(
    original_name = "v2x_egaldem",
    new_name = "egalitarian_democracy_index",
    description = "Egalitarian Democracy Index",
    type = "continuous_0_1",
    interpretation = list(
      scale = "0 to 1",
      direction = "Higher = more egalitarian",
      meaning = "Extent of egalitarian democracy: equal political power across groups, resource distribution, etc."
    )
  ),

  # COMPONENT INDICES

  v2xdd_dd = list(
    original_name = "v2xdd_dd",
    new_name = "direct_popular_vote_index",
    description = "Direct Popular Vote Index",
    type = "continuous_0_1",
    interpretation = list(
      scale = "0 to 1",
      direction = "Higher = more direct democracy",
      meaning = "Use of direct democratic mechanisms (referenda, initiatives, etc.)"
    )
  ),

  v2xdl_delib = list(
    original_name = "v2xdl_delib",
    new_name = "deliberative_component_index",
    description = "Deliberative Component Index",
    type = "continuous_0_1",
    interpretation = list(
      scale = "0 to 1",
      direction = "Higher = more deliberative",
      meaning = "Quality of deliberation in political decision-making"
    )
  ),

  v2x_egal = list(
    original_name = "v2x_egal",
    new_name = "egalitarian_component_index",
    description = "Egalitarian Component Index",
    type = "continuous_0_1",
    interpretation = list(
      scale = "0 to 1",
      direction = "Higher = more egalitarian",
      meaning = "Extent of equal political participation and representation"
    )
  ),

  v2xeg_eqdr = list(
    original_name = "v2xeg_eqdr",
    new_name = "equal_resource_distribution_index",
    description = "Equal Distribution of Resources Index",
    type = "continuous_0_1",
    interpretation = list(
      scale = "0 to 1",
      direction = "Higher = more equal",
      meaning = "Equality in distribution of economic resources across society"
    )
  ),

  v2x_cspart = list(
    original_name = "v2x_cspart",
    new_name = "civil_society_participation_index",
    description = "Civil Society Participation Index",
    type = "continuous_0_1",
    interpretation = list(
      scale = "0 to 1",
      direction = "Higher = more participation",
      meaning = "Extent of civil society participation in politics"
    )
  ),

  v2x_jucon = list(
    original_name = "v2x_jucon",
    new_name = "judicial_constraints_executive_index",
    description = "Judicial Constraints on the Executive Index",
    type = "continuous_0_1",
    interpretation = list(
      scale = "0 to 1",
      direction = "Higher = more constrained",
      meaning = "Degree to which judiciary constrains executive power"
    )
  ),

  v2x_suffr = list(
    original_name = "v2x_suffr",
    new_name = "suffrage_index",
    description = "Share of Population with Suffrage",
    type = "continuous_0_1",
    interpretation = list(
      scale = "0 to 1",
      direction = "Higher = more inclusive",
      meaning = "Proportion of population with voting rights"
    )
  ),

  # DELIBERATIVE QUALITY INDICATORS

  v2dlreason = list(
    original_name = "v2dlreason",
    new_name = "reasoned_justification",
    description = "Reasoned Justification",
    type = "ordinal_converted",
    interpretation = list(
      scale = "-3.61 to 3.79 (continuous)",
      direction = "Higher = more reasoned",
      levels = c(
        "0" = "No justification. Elites dictate without reasoning",
        "1" = "Inferior justification. Illogical or false reasons",
        "2" = "Qualified justification. Single simple reason given",
        "3" = "Sophisticated justification. Multiple complex, nuanced reasons"
      )
    )
  ),

  v2dlcountr = list(
    original_name = "v2dlcountr",
    new_name = "respect_counterarguments",
    description = "Respect for Counterarguments",
    type = "ordinal_converted",
    interpretation = list(
      scale = "-3.52 to 3.67 (continuous)",
      direction = "Higher = more respect",
      levels = c(
        "0" = "Counterarguments not allowed or punished",
        "1" = "Allowed from some parties but ignored",
        "2" = "Acknowledged but explicitly degraded",
        "3" = "Acknowledged without explicit judgment",
        "4" = "Acknowledged and explicitly valued",
        "5" = "Acknowledged, valued, and often accepted"
      )
    )
  ),

  v2dlconslt = list(
    original_name = "v2dlconslt",
    new_name = "range_of_consultation",
    description = "Range of Consultation at Elite Levels",
    type = "ordinal_converted",
    interpretation = list(
      scale = "-3.19 to 4.18 (continuous)",
      direction = "Higher = wider consultation",
      levels = c(
        "0" = "No consultation. Leader/small group decides alone",
        "1" = "Very little and narrow. Loyal party elites only",
        "2" = "Plus larger loyal group (local executives, women, youth)",
        "3" = "Plus leaders of other parties",
        "4" = "Plus select range of business/labor/society representatives",
        "5" = "Engages elites from all political spectrum and sectors"
      )
    )
  ),

  v2dlengage = list(
    original_name = "v2dlengage",
    new_name = "engaged_society",
    description = "Engaged Society - Public Deliberation",
    type = "ordinal_converted",
    interpretation = list(
      scale = "-3.24 to 3.78 (continuous)",
      direction = "Higher = more public deliberation",
      levels = c(
        "0" = "Never or almost never allowed",
        "1" = "Limited public deliberation; public mostly unaware",
        "2" = "Not repressed but infrequent; non-elites controlled",
        "3" = "Actively encouraged; some autonomous groups participate",
        "4" = "Actively encouraged; broad segment participates",
        "5" = "Large numbers discuss policies; grassroots deliberation common"
      )
    )
  ),

  # EQUALITY & POWER DISTRIBUTION

  v2pepwrses = list(
    original_name = "v2pepwrses",
    new_name = "power_distributed_socioeconomic",
    description = "Power Distributed by Socioeconomic Position",
    type = "ordinal_converted",
    interpretation = list(
      scale = "-3.36 to 3.52 (continuous)",
      direction = "Higher = more equal distribution",
      levels = c(
        "0" = "Wealthy monopolize power; average/poor have no influence",
        "1" = "Wealthy dominant; average income little say, poor none",
        "2" = "Wealthy strong hold; average/poor some influence on minor issues",
        "3" = "Wealthy have more; average have almost equal, poor have significant power",
        "4" = "Equally distributed across economic groups"
      )
    )
  ),

  v2pepwrsoc = list(
    original_name = "v2pepwrsoc",
    new_name = "power_distributed_social_group",
    description = "Power Distributed by Social Group",
    type = "ordinal_converted",
    interpretation = list(
      scale = "-2.84 to 3.3 (continuous)",
      direction = "Higher = more equal distribution",
      levels = c(
        "0" = "One minority group monopolizes power (institutionalized)",
        "1" = "Several minority groups monopolize power (institutionalized)",
        "2" = "Several majority groups monopolize power (institutionalized)",
        "3" = "All groups have some power with variation; or groups alternate",
        "4" = "All groups have roughly equal power or no significant group differences"
      )
    )
  ),

  v2pepwrgen = list(
    original_name = "v2pepwrgen",
    new_name = "power_distributed_gender",
    description = "Power Distributed by Gender",
    type = "ordinal_converted",
    interpretation = list(
      scale = "-2.89 to 3.96 (continuous)",
      direction = "Higher = more equal distribution",
      levels = c(
        "0" = "Men have near-monopoly on political power",
        "1" = "Men dominant; women have marginal influence",
        "2" = "Men much more power; women have some areas of influence",
        "3" = "Men somewhat more power than women",
        "4" = "Men and women have roughly equal power"
      )
    )
  ),

  # IDEOLOGY & POLARIZATION

  v2exl_legitideol = list(
    original_name = "v2exl_legitideol",
    new_name = "government_ideology_promotion",
    description = "Government Promotion of Specific Ideology",
    type = "ordinal",
    interpretation = list(
      scale = "0 to 4",
      direction = "Higher = more ideology promotion",
      levels = c(
        "0" = "Not at all",
        "1" = "To a small extent",
        "2" = "To some extent but not most important",
        "3" = "To a large extent but not exclusively",
        "4" = "Almost exclusively"
      ),
      note = "Examples: socialism, nationalism, religious traditionalism, etc."
    )
  ),

  v2cacamps = list(
    original_name = "v2cacamps",
    new_name = "political_polarization",
    description = "Political Polarization - Antagonistic Camps",
    type = "ordinal_converted",
    interpretation = list(
      scale = "-3.81 to 3.94 (continuous)",
      direction = "Higher = more polarized",
      levels = c(
        "0" = "Not at all. Supporters interact in friendly manner",
        "1" = "Mainly not. More friendly than hostile",
        "2" = "Somewhat. Equally likely friendly or hostile",
        "3" = "Yes, noticeable extent. More hostile than friendly",
        "4" = "Yes, large extent. Generally hostile interactions"
      )
    )
  ),

  v2cagenmob = list(
    original_name = "v2cagenmob",
    new_name = "mass_mobilization_general",
    description = "Mass Mobilization - General Frequency and Scale",
    type = "ordinal_converted",
    interpretation = list(
      scale = "-3.57 to 4.1 (continuous)",
      direction = "Higher = more mobilization",
      levels = c(
        "0" = "Virtually no events",
        "1" = "Several small-scale events",
        "2" = "Many small-scale events",
        "3" = "Several large-scale and small-scale events",
        "4" = "Many large-scale and small-scale events"
      )
    )
  ),

  v2cademmob = list(
    original_name = "v2cademmob",
    new_name = "mass_mobilization_democracy",
    description = "Mass Mobilization for Pro-Democratic Aims",
    type = "ordinal_converted",
    interpretation = list(
      scale = "-3.37 to 4.64 (continuous)",
      direction = "Higher = more pro-democratic mobilization",
      levels = c(
        "0" = "Virtually no events",
        "1" = "Several small-scale events",
        "2" = "Many small-scale events",
        "3" = "Several large-scale and small-scale events",
        "4" = "Many large-scale and small-scale events"
      )
    )
  ),

  v2caautmob = list(
    original_name = "v2caautmob",
    new_name = "mass_mobilization_autocracy",
    description = "Mass Mobilization for Pro-Autocratic Aims",
    type = "ordinal_converted",
    interpretation = list(
      scale = "-2.52 to 4.72 (continuous)",
      direction = "Higher = more pro-autocratic mobilization",
      levels = c(
        "0" = "Virtually no events",
        "1" = "Several small-scale events",
        "2" = "Many small-scale events",
        "3" = "Several large-scale and small-scale events",
        "4" = "Many large-scale and small-scale events"
      )
    )
  ),

  # CORRUPTION & EXCLUSION

  v2xpe_exlsocgr = list(
    original_name = "v2xpe_exlsocgr",
    new_name = "exclusion_social_groups_index",
    description = "Exclusion by Social Group Index",
    type = "continuous_0_1",
    interpretation = list(
      scale = "0 to 1",
      direction = "REVERSED: Lower = better (more democratic), Higher = worse",
      meaning = "Denial of access to services/participation based on social group identity",
      note = "Note: Directionality opposite to other V-Dem indices"
    )
  ),

  v2x_corr = list(
    original_name = "v2x_corr",
    new_name = "political_corruption_index",
    description = "Political Corruption Index",
    type = "continuous_0_1",
    interpretation = list(
      scale = "0 to 1",
      direction = "REVERSED: Lower = less corrupt (better), Higher = more corrupt (worse)",
      meaning = "Pervasiveness of political corruption across types and levels",
      types_covered = c(
        "Executive, legislative, judicial corruption",
        "Bribery vs embezzlement",
        "Petty vs grand corruption",
        "Corruption in law-making vs implementation"
      ),
      note = "Note: Directionality opposite to other V-Dem indices"
    )
  ),

  # PARTY SYSTEM INDICES

  v2xpas_democracy = list(
    original_name = "v2xpas_democracy",
    new_name = "party_system_democracy_index",
    description = "Party-System Democracy Index (PSDI)",
    type = "continuous_0_1",
    interpretation = list(
      scale = "0 to 1",
      direction = "Higher = more democratic party system",
      meaning = "Commitment of party system to democratic norms prior to elections",
      note = "Calculated for country-election-year; use caution for non-election years"
    )
  ),

  v2xpas_exclusion = list(
    original_name = "v2xpas_exclusion",
    new_name = "party_system_exclusion_index",
    description = "Party-System Exclusion Index (PSEXI)",
    type = "continuous_0_1",
    interpretation = list(
      scale = "0 to 1",
      direction = "REVERSED: Lower = more inclusive, Higher = more exclusive",
      meaning = "Party system rejection of cultural superiority, pro-immigration, gender equality in labor",
      note = "Calculated for country-election-year; use caution for non-election years"
    )
  ),

  v2xpas_economic = list(
    original_name = "v2xpas_economic",
    new_name = "party_system_leftright_index",
    description = "Party-System Left-Right Index (PSLRI)",
    type = "continuous_0_1",
    interpretation = list(
      scale = "0 to 1",
      direction = "Lower = more left-leaning, Higher = more right-leaning",
      meaning = "Overall ideological stance of party system on economic issues",
      note = "Calculated for country-election-year; use caution for non-election years"
    )
  ),

  v2xpas_economic_government = list(
    original_name = "v2xpas_economic_government",
    new_name = "government_coalition_leftright_index",
    description = "Government Coalition Left-Right Index (GCLRI)",
    type = "continuous",
    interpretation = list(
      scale = "approximately -4 to 4",
      direction = "Lower = more left-leaning, Higher = more right-leaning",
      meaning = "Ideological stance of governing coalition on economic issues",
      note = "Calculated for country-election-year; use caution for non-election years"
    )
  ),

  v2xpas_economic_opposition = list(
    original_name = "v2xpas_economic_opposition",
    new_name = "opposition_parties_leftright_index",
    description = "Opposition Parties' Left-Right Index (OPLRI)",
    type = "continuous",
    interpretation = list(
      scale = "approximately -4 to 4",
      direction = "Lower = more left-leaning, Higher = more right-leaning",
      meaning = "Ideological stance of opposition parties on economic issues",
      note = "Calculated for country-election-year; use caution for non-election years"
    ),

    # ECONOMIC VARIABLES

    e_gdp = list(
      original_name = "e_gdp",
      new_name      = "gdp",
      description   = "Bruttoinlandsprodukt (GDP)",
      type          = "continuous",
      interpretation = list(
        scale     = "Latente Schätzung (keine feste Einheit)",
        direction = "Höher = größere Wirtschaftsleistung",
        meaning   = "Punktschätzung aus latentem Variablenmodell des BIP basierend auf mehreren Quellen.",
        note      = "Verfügbar 1789-2019 | Quelle: Fariss et al. (2021)"
      )
    ),

    e_gdppc = list(
      original_name = "e_gdppc",
      new_name      = "gdp_per_capita",
      description   = "Bruttoinlandsprodukt pro Kopf (GDP per Capita)",
      type          = "continuous",
      interpretation = list(
        scale     = "Latente Schätzung (keine feste Einheit)",
        direction = "Höher = höheres Wohlstandsniveau",
        meaning   = "Punktschätzung aus latentem Variablenmodell des BIP pro Kopf basierend auf mehreren Quellen.",
        note      = "Verfügbar 1789-2019 | Quelle: Fariss et al. (2021)"
      )
    ),

    e_miinflat = list(
      original_name = "e_miinflat",
      new_name      = "inflation_rate",
      description   = "Jährliche Inflationsrate",
      type          = "continuous",
      interpretation = list(
        scale     = "Prozent (jährliche Veränderungsrate)",
        direction = "Höher = stärkere Preissteigerung",
        meaning   = "Jährliche Inflationsrate. Fehlende Werte innerhalb einer Zeitreihe werden durch lineare Interpolation ergänzt.",
        note      = "Verfügbar 1789-2010 | Quelle: Clio-Infra (2018)"
      )
    )
  )
)

# =============================================================================
# Step 4: Filter dataset for target countries and years
# =============================================================================

cat("\n🔍 Filtering dataset...\n")

vdem_subset <- vdem_full %>%
  filter(country_id %in% c(144, 77, 164),
         year >= 2000 & year <= 2025) %>%
  select(all_of(original_vars))

cat("✅ Filtering complete!\n")
cat("   Original dataset:", nrow(vdem_full), "rows\n")
cat("   Filtered dataset:", nrow(vdem_subset), "rows\n")

# =============================================================================
# Step 5: Rename variables
# =============================================================================

cat("\n🔄 Renaming variables...\n")

# Build rename vector with proper syntax: new_name = old_name
rename_spec <- list()

for (var_key in names(variable_mapping)) {
  var_info <- variable_mapping[[var_key]]
  original <- var_info$original_name
  new <- var_info$new_name

  # Only add if original variable exists in data
  if (original %in% colnames(vdem_subset)) {
    rename_spec[[new]] <- original
  }
}

# Convert list to named character vector
rename_vector <- unlist(rename_spec)

# Apply renaming
vdem_processed <- vdem_subset %>%
  rename(!!!rename_vector)

cat("✅ Variables renamed successfully!\n")
cat("   Total variables renamed:", length(rename_vector), "\n")

# =============================================================================
# Step 6: Create comprehensive codebook
# =============================================================================

cat("\n📚 Creating codebook with interpretations...\n")

codebook <- list(
  dataset_info = list(
    creation_date = Sys.Date(),
    description = "V-Dem dataset processed for dissertation analysis",
    countries = list(
      Austria = 144,
      Germany = 77,
      Greece = 164
    ),
    year_range = c(2000, 2025),
    n_observations = nrow(vdem_processed),
    n_variables = ncol(vdem_processed),
    variables_in_dataset = names(vdem_processed)
  ),
  variables = variable_mapping
)

cat("✅ Codebook created!\n")

# =============================================================================
# Step 7: Data quality checks
# =============================================================================

cat("\n🔍 DATA QUALITY CHECK\n")
cat("==========================================\n")

cat("\nCountries in dataset:\n")
country_check <- vdem_processed %>%
  distinct(country_id, country_name) %>%
  arrange(country_id)
print(country_check)

cat("\nYear coverage:\n")
year_check <- vdem_processed %>%
  summarise(
    min_year = min(year, na.rm = TRUE),
    max_year = max(year, na.rm = TRUE),
    n_years = n_distinct(year),
    expected_years = 26
  )
print(year_check)

cat("\nObservations per country:\n")
obs_check <- vdem_processed %>%
  group_by(country_name) %>%
  summarise(n_obs = n(), .groups = 'drop') %>%
  arrange(desc(n_obs))
print(obs_check)

cat("\nMissing values:\n")
missing_summary <- data.frame(
  variable = names(vdem_processed),
  n_missing = colSums(is.na(vdem_processed)),
  percent_missing = round(colMeans(is.na(vdem_processed)) * 100, 2)
)
print(missing_summary)

# =============================================================================
# Step 8: Save outputs
# =============================================================================

cat("\n💾 SAVING PROCESSED DATA\n")
cat("==========================================\n")

# Save main dataset (RDS format)
saveRDS(vdem_processed, file.path(data_processed_dir, "vdem_processed.rds"))
cat("✅ Saved: vdem_processed.rds\n")

# Save codebook (RDS format)
saveRDS(codebook, file.path(data_processed_dir, "vdem_codebook.rds"))
cat("✅ Saved: vdem_codebook.rds\n")

# Save as CSV for reference
write.csv(vdem_processed, file.path(data_processed_dir, "vdem_processed.csv"),
          row.names = FALSE)
cat("✅ Saved: vdem_processed.csv\n")

# =============================================================================
# Step 8b: Save codebook as readable TXT file
# =============================================================================

cat("\n📝 Creating human-readable codebook...\n")

# Set references directory
references_dir <- file.path(project_root, "references")
if (!dir.exists(references_dir)) {
  dir.create(references_dir, recursive = TRUE, showWarnings = FALSE)
}

# Create text file
codebook_txt_path <- file.path(references_dir, "vdem_codebook.txt")

# Open file connection
txt_file <- file(codebook_txt_path, "w", encoding = "UTF-8")

# Write header
writeLines(c(
  "================================================================================",
  "V-DEM CODEBOOK",
  "V-Dem Dataset for Dissertation Analysis (Austria, Germany, Greece 2000-2025)",
  "================================================================================",
  "",
  paste("Created:", Sys.Date()),
  paste("Countries: Austria (144), Germany (77), Greece (164)"),
  paste("Years: 2000-2025"),
  paste("Total Observations:", nrow(vdem_processed)),
  paste("Total Variables:", ncol(vdem_processed)),
  "",
  "================================================================================",
  "VARIABLES OVERVIEW",
  "================================================================================",
  ""
), txt_file)

# Write each variable's information
for (var_key in names(variable_mapping)) {
  var_info <- variable_mapping[[var_key]]

  writeLines(c(
    paste0("\n", var_info$new_name),
    paste0("─────────────────────────────────────────────────────────────"),
    paste0("Original Name: ", var_info$original_name),
    paste0("Description: ", var_info$description),
    paste0("Type: ", var_info$type)
  ), txt_file)

  # Add interpretation if available
  if (!is.null(var_info$interpretation)) {
    int <- var_info$interpretation

    if (!is.null(int$scale)) {
      writeLines(paste0("Scale: ", int$scale), txt_file)
    }
    if (!is.null(int$direction)) {
      writeLines(paste0("Direction: ", int$direction), txt_file)
    }
    if (!is.null(int$meaning)) {
      writeLines(paste0("Meaning: ", int$meaning), txt_file)
    }

    # Write levels if ordinal
    if (!is.null(int$levels)) {
      writeLines("\nLevels/Categories:", txt_file)
      for (level in names(int$levels)) {
        writeLines(paste0("  ", level, " = ", int$levels[[level]]), txt_file)
      }
    }

    # Write note if available
    if (!is.null(int$note)) {
      writeLines(paste0("\nNote: ", int$note), txt_file)
    }
  }

  writeLines("", txt_file)
}

# Write footer
writeLines(c(
  "",
  "================================================================================",
  "DATA QUALITY INFORMATION",
  "================================================================================",
  "",
  "Missing Values Summary:",
  paste0("Total cells: ", nrow(vdem_processed) * ncol(vdem_processed)),
  paste0("Missing cells: ", sum(is.na(vdem_processed))),
  paste0("Percent missing: ", round(sum(is.na(vdem_processed)) / (nrow(vdem_processed) * ncol(vdem_processed)) * 100, 2), "%"),
  "",
  "Observations by Country:",
  paste0("Austria (144): ", nrow(vdem_processed %>% filter(country_id == 144)), " obs"),
  paste0("Germany (77): ", nrow(vdem_processed %>% filter(country_id == 77)), " obs"),
  paste0("Greece (164): ", nrow(vdem_processed %>% filter(country_id == 164)), " obs"),
  "",
  "================================================================================",
  "HOW TO USE THIS CODEBOOK",
  "================================================================================",
  "",
  "1. Load the data in R:",
  "   vdem <- readRDS('data/processed/vdem_processed.rds')",
  "",
  "2. Load the RDS codebook for programmatic access:",
  "   codebook <- readRDS('data/processed/vdem_codebook.rds')",
  "",
  "3. Access specific variable information:",
  "   codebook$variables$v2x_polyarchy",
  "   codebook$dataset_info",
  "",
  "4. View variable descriptions:",
  "   names(vdem)  # See all variable names in dataset",
  "   summary(vdem)  # Get basic statistics",
  "",
  "================================================================================",
  "NOTES ON INTERPRETATION",
  "================================================================================",
  "",
  "- Most V-Dem indices range from 0 to 1, where HIGHER values indicate",
  "  MORE DEMOCRATIC characteristics.",
  "",
  "- EXCEPTIONS (reversed directionality):",
  "  * political_corruption_index: Lower = less corrupt (better)",
  "  * exclusion_social_groups_index: Lower = better (more inclusive)",
  "  * party_system_exclusion_index: Lower = more inclusive",
  "",
  "- Ordinal variables converted to interval scale using V-Dem's",
  "  measurement model. Ranges provided are typical estimate ranges.",
  "",
  "- Party-system indices calculated for country-election-year.",
  "  Use caution when interpreting for non-election years.",
  "",
  "- Some variables may have missing data due to data availability",
  "  or measurement limitations in certain years/countries.",
  "",
  "================================================================================",
  "SOURCE & CONTACT",
  "================================================================================",
  "",
  "V-Dem Institute: https://www.v-dem.net/",
  "R Package: https://github.com/vdeminstitute/vdemdata",
  "For data issues: contact@v-dem.net",
  "",
  "================================================================================",
  "END OF CODEBOOK",
  "================================================================================"
), txt_file)

# Close file
close(txt_file)

cat("✅ Saved: vdem_codebook.txt\n")
cat("   Location:", codebook_txt_path, "\n")

# =============================================================================
# Step 9: Summary
# =============================================================================

cat("\n✅ PROCESSING COMPLETE!\n")
cat("==========================================\n")
cat("Pipeline summary:\n")
cat("  1. ✓ Loaded raw data from:", vdem_path, "\n")
cat("  2. ✓ Filtered for 3 countries, 2000-2025\n")
cat("  3. ✓ Selected", length(rename_vector), "variables\n")
cat("  4. ✓ Renamed variables with descriptive names\n")
cat("  5. ✓ Created comprehensive codebook\n")
cat("  6. ✓ Generated quality checks\n")
cat("\nOutput files (in data/processed/):\n")
cat("  - vdem_processed.rds (main analysis dataset)\n")
cat("  - vdem_codebook.rds (metadata & interpretations)\n")
cat("  - vdem_processed.csv (reference/sharing)\n")
cat("\nNext steps:\n")
cat("  Load in analysis: vdem <- readRDS('data/processed/vdem_processed.rds')\n")
cat("  View codebook: codebook <- readRDS('data/processed/vdem_codebook.rds')\n")
cat("==========================================\n\n")
# @ende

# kontext-04  Demokratie- und Wirtschaftsindikatoren darstellen ----
# @schritt kontext-04
source(if (file.exists("analysis/_activate_manuscript_exports.R")) "analysis/_activate_manuscript_exports.R" else "_activate_manuscript_exports.R")

# =============================================================================
# V-Dem Data Visualization Script - VERSION 17
# Zentrale Steuerung + Deutsche Labels + Korrigierte Exportgrößen
# =============================================================================

library(dplyr)
library(ggplot2)
library(tidyr)

# =============================================================================
# GLOBALE KONSTANTEN
# =============================================================================

# --- Linien & Punkte ---
LINE_SIZE     <- 0.7
POINT_SIZE    <- 0.7
POINT_ALPHA   <- 0.5
CIRCLE_SIZE   <- 2
CIRCLE_STROKE <- 1

# --- Schriftgrößen ---
TITLE_SIZE      <- 9
SUBTITLE_SIZE   <- 8
AXIS_TITLE_SIZE <- 7
AXIS_TEXT_SIZE  <- 7
STRIP_SIZE      <- 6.0    # kompakter für mehrspaltige Facets
CAT_LABEL_SIZE  <- 1.5    # Kategorie-Labels rechts außen
CAPTION_SIZE    <- 6.0
LEGEND_TEXT_SIZE <- 5.5

# --- Export: getrennt nach Plot-Typ ---
EXPORT_DPI          <- 600
EXPORT_UNITS        <- "cm"
EXPORT_HEIGHT       <- 9.8
EXPORT_HEIGHT_2ROW  <- 11.0   # 2-zeilige Facets (Deliberativ, Mobilisierung)

EXPORT_WIDTH_STD    <- 15.5   # Standard ohne Kategorie-Labels
EXPORT_WIDTH_CAT2   <- 18.0   # 2-Spalten + Kategorie-Labels
EXPORT_WIDTH_CAT3   <- 22.0   # 3-Spalten + Kategorie-Labels

# --- Panel-Abstände ---
PANEL_SPACING_2COL <- unit(1.5, "cm")
PANEL_SPACING_3COL <- unit(0.8, "cm")

# --- Deutsche Achsen & Titel ---
LABEL_YEAR      <- "Jahr"
LABEL_INDEX_01  <- "Indexwert (0-1)"
LABEL_VALUE     <- "Wert"
LABEL_VALUE_EQ  <- "Wert (höher = gleicher)"
SUBTITLE_BASE   <- paste0(
  "Vergleich Österreich, Deutschland und Griechenland (2000-2025) | ",
  "Kreise markieren Ziel-Wahljahre"
)

# Deutsche Ländernamen
country_name_de <- c(
  "Austria" = "Österreich",
  "Germany" = "Deutschland",
  "Greece"  = "Griechenland"
)

# Deutsche Plot-Titel
TITLE_MAIN_INDICES <- "Demokratie-Hauptindizes im Zeitverlauf"
TITLE_COMPONENTS   <- "Komponenten-Indizes im Zeitverlauf"
TITLE_DELIBERATIVE <- "Deliberative Qualität im Zeitverlauf"
TITLE_POWER        <- "Machtverteilung im Zeitverlauf"
TITLE_MOBILIZATION <- "Mobilisierung & Polarisierung im Zeitverlauf"

# =============================================================================
# PFADE
# =============================================================================

project_root       <- getwd()
data_processed_dir <- file.path(project_root, "data", "processed")
figures_dir        <- file.path(project_root, "outputs", "vdem", "plots")

if (!dir.exists(figures_dir)) {
  dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)
}

# =============================================================================
# Step 1: Daten laden
# =============================================================================

cat("\n Lade V-Dem Daten...\n")

vdem     <- readRDS(file.path(data_processed_dir, "vdem_processed.rds"))
codebook <- readRDS(file.path(data_processed_dir, "vdem_codebook.rds"))

vdem <- vdem %>%
  mutate(country_name = recode(country_name, !!!country_name_de))

cat("✅ Daten geladen!\n")
cat("   Beobachtungen:", nrow(vdem), "\n")
cat("   Variablen:",     ncol(vdem), "\n")

# =============================================================================
# Step 2: Länderfarben
# =============================================================================

country_colors <- c(
  "Österreich"   = "#ED2939",
  "Deutschland"  = "#000000",
  "Griechenland" = "#0066CC"
)

country_palette <- scale_color_manual(
  values = country_colors,
  name   = NULL
)

# =============================================================================
# Step 3: Ziel-Wahljahre
# =============================================================================

election_years <- list(
  "Österreich"   = 2017,
  "Deutschland"  = 2021,
  "Griechenland" = 2019
)

# =============================================================================
# Step 4: Kategorie-Breakpoints
# =============================================================================

category_breakpoints <- list(

  reasoned_justification = list(
    breaks = c(-3.61, -1.26, 0.32, 1.91, 3.79),
    labels = c("0: Keine", "1: Mangelhaft", "2: Qualifiziert", "3: Anspruchsvoll")
  ),

  respect_counterarguments = list(
    breaks = c(-3.52, -1.44, -0.36, 0.97, 1.64, 2.98, 3.67),
    labels = c("0: Verboten", "1: Ignoriert", "2: Herabgesetzt",
               "3: Neutral", "4: Anerkannt", "5: Akzeptiert")
  ),

  range_of_consultation = list(
    breaks = c(-3.19, -1.52, 0.02, 0.83, 1.31, 2.61, 4.18),
    labels = c("0: Keine", "1: Eng", "2: Loyal", "3: Parteien",
               "4: Gesellschaft", "5: Alle")
  ),

  engaged_society = list(
    breaks = c(-3.24, -1.44, -0.26, 0.61, 1.54, 2.53, 3.78),
    labels = c("0: Nie", "1: Begrenzt", "2: Selten", "3: Gefördert",
               "4: Breit", "5: Üblich")
  ),

  power_distributed_socioeconomic = list(
    breaks = c(-3.36, -1.43, -0.27, 0.88, 2.38, 3.52),
    labels = c("0: Monopol", "1: Dominant", "2: Stark",
               "3: Ausgeglichener", "4: Gleich")
  ),

  power_distributed_social_group = list(
    breaks = c(-2.84, -1, 0.04, 1.01, 2.45, 3.3),
    labels = c("0: Eine Gruppe", "1: Wenige Minderheit",
               "2: Wenige Mehrheit", "3: Variierend", "4: Gleich")
  ),

  power_distributed_gender = list(
    breaks = c(-2.89, -1.01, 0.36, 1.79, 3.6, 3.96),
    labels = c("0: Männermonopol", "1: Männer dominant",
               "2: Männer deutlich mehr", "3: Männer etwas mehr", "4: Gleich")
  ),

  political_polarization = list(
    breaks = c(-3.81, -2.13, -0.83, 0.17, 1.34, 3.94),
    labels = c("0: Keine", "1: Kaum", "2: Etwas", "3: Merklich", "4: Stark")
  ),

  mass_mobilization_general = list(
    breaks = c(-3.57, -1.4, -0.23, 0.35, 1.56, 4.1),
    labels = c("0: Keine", "1: Klein", "2: Viele kleine", "3: Gemischt", "4: Viele")
  ),

  mass_mobilization_democracy = list(
    breaks = c(-3.37, -1.02, 0, 0.57, 1.68, 4.64),
    labels = c("0: Keine", "1: Klein", "2: Viele kleine", "3: Gemischt", "4: Viele")
  ),

  mass_mobilization_autocracy = list(
    breaks = c(-2.52, -0.33, 0.6, 1.1, 2.22, 4.72),
    labels = c("0: Keine", "1: Klein", "2: Viele kleine", "3: Gemischt", "4: Viele")
  )
)

# =============================================================================
# Step 5: Hilfsfunktion Kategorie-Layer
# =============================================================================

build_category_layer_data <- function(facet_var_map) {

  bands_list  <- list()
  hlines_list <- list()
  labels_list <- list()

  for (facet_label in names(facet_var_map)) {
    bp_key <- facet_var_map[[facet_label]]
    bp     <- category_breakpoints[[bp_key]]
    breaks <- bp$breaks
    labels <- bp$labels
    n      <- length(breaks) - 1

    for (i in 1:n) {
      if (i %% 2 == 0) {
        bands_list[[length(bands_list) + 1]] <- data.frame(
          variable = facet_label,
          ymin     = breaks[i],
          ymax     = breaks[i + 1],
          stringsAsFactors = FALSE
        )
      }
    }

    inner <- breaks[2:(length(breaks) - 1)]
    if (length(inner) > 0) {
      hlines_list[[length(hlines_list) + 1]] <- data.frame(
        variable   = facet_label,
        yintercept = inner,
        stringsAsFactors = FALSE
      )
    }

    for (i in 1:n) {
      labels_list[[length(labels_list) + 1]] <- data.frame(
        variable = facet_label,
        y_mid    = (breaks[i] + breaks[i + 1]) / 2,
        label    = labels[i],
        stringsAsFactors = FALSE
      )
    }
  }

  list(
    bands  = if (length(bands_list)  > 0) do.call(rbind, bands_list)  else NULL,
    hlines = if (length(hlines_list) > 0) do.call(rbind, hlines_list) else NULL,
    labels = if (length(labels_list) > 0) do.call(rbind, labels_list) else NULL
  )
}

# =============================================================================
# Step 6: Themes
# =============================================================================

theme_vdem <- function() {
  theme_minimal() +
    theme(
      plot.title       = element_text(size = TITLE_SIZE, face = "plain", hjust = 0),
      plot.subtitle    = element_text(size = SUBTITLE_SIZE, color = "grey35",
                                      hjust = 0, lineheight = 1.2),
      axis.title       = element_text(size = AXIS_TITLE_SIZE),
      axis.text        = element_text(size = AXIS_TEXT_SIZE),
      axis.text.x      = element_text(angle = 45, hjust = 1, size = AXIS_TEXT_SIZE),
      legend.position  = "bottom",
      legend.title     = element_blank(),
      legend.text      = element_text(size = LEGEND_TEXT_SIZE),
      legend.key.width = unit(1.2, "cm"),
      panel.grid.major = element_line(color = "grey90", linewidth = 0.3),
      panel.grid.minor = element_blank(),
      strip.text       = element_text(size = STRIP_SIZE, face = "bold"),
      plot.margin      = margin(5, 16, 5, 5)
    )
}

theme_vdem_categories <- function() {
  theme_minimal() +
    theme(
      plot.title       = element_text(size = TITLE_SIZE, face = "plain", hjust = 0),
      plot.subtitle    = element_text(size = SUBTITLE_SIZE, color = "grey35",
                                      hjust = 0, lineheight = 1.2),
      axis.title       = element_text(size = AXIS_TITLE_SIZE),
      axis.text        = element_text(size = AXIS_TEXT_SIZE),
      axis.text.x      = element_text(angle = 45, hjust = 1, size = AXIS_TEXT_SIZE),
      legend.position  = "bottom",
      legend.title     = element_blank(),
      legend.text      = element_text(size = LEGEND_TEXT_SIZE),
      legend.key.width = unit(1.2, "cm"),
      panel.grid.major = element_line(color = "grey90", linewidth = 0.3),
      panel.grid.minor = element_blank(),
      strip.text       = element_text(size = STRIP_SIZE, face = "bold"),
      plot.margin      = margin(5, 110, 5, 5)
    )
}

# =============================================================================
# Step 7: Wahljahr-Highlights Hilfsfunktion
# =============================================================================

add_election_point_highlights <- function(plot_obj, data, variable) {
  for (ctry in names(election_years)) {
    yr            <- election_years[[ctry]]
    election_data <- data %>%
      filter(country_name == !!ctry, year == !!yr)

    if (nrow(election_data) > 0) {
      plot_obj <- plot_obj +
        geom_point(
          data        = election_data,
          aes(x = year, y = .data[[variable]]),
          color       = country_colors[[ctry]],
          size        = CIRCLE_SIZE,
          shape       = 1,
          stroke      = CIRCLE_STROKE,
          inherit.aes = FALSE
        )
    }
  }
  return(plot_obj)
}

# =============================================================================
# Step 8: Variablentypen
# =============================================================================

cat("\n Identifiziere Variablen...\n")

numeric_vars <- vdem %>%
  select(-country_id, -country_name, -year) %>%
  select(where(is.numeric)) %>%
  names()

numeric_vars <- numeric_vars[numeric_vars != "suffrage_index"]

party_vars_to_remove <- c(
  "party_system_democracy_index",
  "party_system_exclusion_index",
  "party_system_leftright_index",
  "government_coalition_leftright_index",
  "opposition_parties_leftright_index"
)

# Nach den bestehenden party_vars_to_remove ergänzen:
econ_vdem_vars_to_remove <- c(
  "gdp",
  "gdp_per_capita",
  "inflation_rate"
)

numeric_vars <- numeric_vars[!numeric_vars %in% econ_vdem_vars_to_remove]

numeric_vars <- numeric_vars[!numeric_vars %in% party_vars_to_remove]

cat("✅", length(numeric_vars), "numerische Variablen gefunden\n")

zero_one_vars <- c(
  "electoral_democracy_index",
  "liberal_democracy_index",
  "participatory_democracy_index",
  "deliberative_democracy_index",
  "egalitarian_democracy_index",
  "direct_popular_vote_index",
  "deliberative_component_index",
  "egalitarian_component_index",
  "equal_resource_distribution_index",
  "civil_society_participation_index",
  "judicial_constraints_executive_index",
  "exclusion_social_groups_index",
  "political_corruption_index"
)

# =============================================================================
# Step 9: Einzelplots je Variable
# =============================================================================

cat("\n Erstelle Einzelplots...\n")

for (var in numeric_vars) {

  var_info <- NULL
  for (info in codebook$variables) {
    if (info$new_name == var) { var_info <- info; break }
  }

  has_01_range   <- var %in% zero_one_vars
  has_categories <- var %in% names(category_breakpoints)

  p <- vdem %>%
    ggplot(aes(x = year, y = .data[[var]], color = country_name))

  if (has_categories) {
    breakpoints    <- category_breakpoints[[var]]
    breaks         <- breakpoints$breaks
    labels         <- breakpoints$labels
    num_categories <- length(breaks) - 1

    for (i in 1:num_categories) {
      if (i %% 2 == 0) {
        p <- p + annotate(
          "rect",
          xmin = -Inf, xmax = Inf,
          ymin = breaks[i], ymax = breaks[i + 1],
          fill = "grey85", alpha = 0.4
        )
      }
    }

    for (b in breaks[2:(length(breaks) - 1)]) {
      p <- p + geom_hline(
        yintercept = b,
        linetype   = "dashed",
        color      = "grey55",
        linewidth  = 0.45,
        alpha      = 0.9
      )
    }

    for (i in 1:num_categories) {
      y_mid <- (breaks[i] + breaks[i + 1]) / 2
      p <- p + annotation_custom(
        grob = grid::textGrob(
          label = labels[i],
          x     = unit(1.02, "npc"),
          y     = unit(0.5,  "npc"),
          just  = c("left", "center"),
          gp    = grid::gpar(
            fontsize = CAT_LABEL_SIZE * 4,
            col      = "grey30",
            fontface = "italic"
          )
        ),
        ymin = y_mid, ymax = y_mid
      )
    }
  }

  p <- p +
    geom_line(linewidth = LINE_SIZE, na.rm = TRUE) +
    geom_point(size = POINT_SIZE, alpha = POINT_ALPHA) +
    country_palette +
    labs(
      title    = var_info$description,
      subtitle = paste0("Variable: ", var_info$original_name),
      x        = LABEL_YEAR,
      y        = LABEL_VALUE
    ) +
    scale_x_continuous(breaks = seq(2000, 2025, 5)) +
    coord_cartesian(clip = "off")

  if (has_categories) {
    p <- p + theme_vdem_categories()
  } else {
    p <- p + theme_vdem()
  }

  if (has_01_range) {
    p <- p + scale_y_continuous(limits = c(0, 1))
  } else if (has_categories) {
    y_min <- breakpoints$breaks[1]
    y_max <- breakpoints$breaks[length(breakpoints$breaks)]
    p <- p + scale_y_continuous(limits = c(y_min, y_max))
  } else {
    var_data <- vdem[[var]]
    min_val  <- min(var_data, na.rm = TRUE)
    max_val  <- max(var_data, na.rm = TRUE)
    padding  <- (max_val - min_val) * 0.05
    p <- p + scale_y_continuous(limits = c(min_val - padding, max_val + padding))
  }

  p <- add_election_point_highlights(p, vdem, var)

  caption_text <- ""
  if (!is.null(var_info$interpretation)) {
    int           <- var_info$interpretation
    caption_parts <- c()
    if (!is.null(int$direction)) caption_parts <- c(caption_parts, paste0("Richtung: ",  int$direction))
    if (!is.null(int$meaning))   caption_parts <- c(caption_parts, paste0("Bedeutung: ", int$meaning))
    if (!is.null(int$scale))     caption_parts <- c(caption_parts, paste0("Skala: ",     int$scale))
    if (!is.null(int$note))      caption_parts <- c(caption_parts, paste0("Hinweis: ",   int$note))
    caption_text <- paste(caption_parts, collapse = "\n")
  }

  p <- p +
    labs(caption = caption_text) +
    theme(
      plot.caption = element_text(
        size = CAPTION_SIZE, color = "grey40", hjust = 0,
        margin = margin(t = 8, b = 3), lineheight = 1.3
      ),
      plot.margin = if (has_categories) margin(5, 140, 20, 5) else margin(5, 16, 20, 5)
    )

  export_w <- if (has_categories) EXPORT_WIDTH_CAT2 else EXPORT_WIDTH_STD

  ggsave(
    file.path(figures_dir, paste0(var, ".png")),
    plot = p,
    width = export_w, height = EXPORT_HEIGHT,
    units = EXPORT_UNITS, dpi = EXPORT_DPI, bg = "white"
  )
  cat("✅ Gespeichert:", var, "\n")
}

# =============================================================================
# Step 10: Haupt-Demokratieindizes (0-1, 3 Spalten, kein Kategorie-Label)
# =============================================================================

cat("\n Erstelle Übersichtsplot: Haupt-Demokratieindizes...\n")

main_indices <- c(
  "electoral_democracy_index",
  "liberal_democracy_index",
  "participatory_democracy_index",
  "deliberative_democracy_index",
  "egalitarian_democracy_index"
)
main_indices_available <- main_indices[main_indices %in% numeric_vars]

main_index_labels_de <- c(
  "Electoral Democracy"     = "Elektorale Demokratie",
  "Liberal Democracy"       = "Liberale Demokratie",
  "Participatory Democracy" = "Partizipative Demokratie",
  "Deliberative Democracy"  = "Deliberative Demokratie",
  "Egalitarian Democracy"   = "Egalitäre Demokratie"
)

p_overview <- vdem %>%
  select(country_name, year, all_of(main_indices_available)) %>%
  pivot_longer(cols = -c(country_name, year), names_to = "index", values_to = "value") %>%
  mutate(
    index = gsub("_index", "", index) %>% gsub("_", " ", .) %>% tools::toTitleCase(),
    index = recode(index, !!!main_index_labels_de)
  ) %>%
  ggplot(aes(x = year, y = value, color = country_name)) +
  geom_line(linewidth = LINE_SIZE, na.rm = TRUE) +
  geom_point(size = POINT_SIZE, alpha = POINT_ALPHA) +
  country_palette +
  facet_wrap(~index, ncol = 3, scales = "free_y") +
  scale_y_continuous(limits = c(0, 1)) +
  scale_x_continuous(breaks = seq(2000, 2025, 10)) +
  labs(title = TITLE_MAIN_INDICES, subtitle = SUBTITLE_BASE,
       x = LABEL_YEAR, y = LABEL_INDEX_01) +
  theme_vdem() +
  theme(panel.spacing.x = PANEL_SPACING_3COL)

for (ctry in names(election_years)) {
  yr            <- election_years[[ctry]]
  overview_data <- vdem %>%
    select(country_name, year, all_of(main_indices_available)) %>%
    filter(country_name == !!ctry, year == !!yr)

  if (nrow(overview_data) > 0) {
    overview_data_long <- overview_data %>%
      pivot_longer(cols = -c(country_name, year), names_to = "index", values_to = "value") %>%
      mutate(
        index = gsub("_index", "", index) %>% gsub("_", " ", .) %>% tools::toTitleCase(),
        index = recode(index, !!!main_index_labels_de)
      )

    p_overview <- p_overview +
      geom_point(
        data = overview_data_long, aes(x = year, y = value),
        color = country_colors[[ctry]], size = CIRCLE_SIZE,
        shape = 1, stroke = CIRCLE_STROKE, inherit.aes = FALSE
      )
  }
}

ggsave(
  file.path(figures_dir, "00_overview_main_indices.png"),
  plot = p_overview,
  width = EXPORT_WIDTH_STD, height = EXPORT_HEIGHT,
  units = EXPORT_UNITS, dpi = EXPORT_DPI, bg = "white"
)
cat("✅ Gespeichert: 00_overview_main_indices.png\n")

# =============================================================================
# Step 11: Komponenten-Indizes (0-1, 3 Spalten)
# =============================================================================

cat("\n Erstelle Übersichtsplot: Komponenten-Indizes...\n")

component_indices <- c(
  "direct_popular_vote_index",
  "deliberative_component_index",
  "egalitarian_component_index",
  "equal_resource_distribution_index",
  "civil_society_participation_index",
  "judicial_constraints_executive_index"
)
component_indices_available <- component_indices[component_indices %in% numeric_vars]

comp_index_labels_de <- c(
  "Direct Popular Vote"            = "Direktes Volkswahlrecht",
  "Deliberative Component"         = "Deliberative Komponente",
  "Egalitarian Component"          = "Egalitäre Komponente",
  "Equal Resource Distribution"    = "Gleiche Ressourcenverteilung",
  "Civil Society Participation"    = "Zivilgesellschaft",
  "Judicial Constraints Executive" = "Justitielle Einschränkung der Exekutive"
)

if (length(component_indices_available) > 0) {

  p_components <- vdem %>%
    select(country_name, year, all_of(component_indices_available)) %>%
    pivot_longer(cols = -c(country_name, year), names_to = "index", values_to = "value") %>%
    mutate(
      index = gsub("_index", "", index) %>% gsub("_", " ", .) %>% tools::toTitleCase(),
      index = recode(index, !!!comp_index_labels_de)
    ) %>%
    ggplot(aes(x = year, y = value, color = country_name)) +
    geom_line(linewidth = LINE_SIZE, na.rm = TRUE) +
    geom_point(size = POINT_SIZE, alpha = POINT_ALPHA) +
    country_palette +
    facet_wrap(~index, ncol = 3, scales = "free_y") +
    scale_y_continuous(limits = c(0, 1)) +
    scale_x_continuous(breaks = seq(2000, 2025, 10)) +
    labs(title = TITLE_COMPONENTS, subtitle = SUBTITLE_BASE,
         x = LABEL_YEAR, y = LABEL_INDEX_01) +
    theme_vdem() +
    theme(panel.spacing.x = PANEL_SPACING_3COL)

  for (ctry in names(election_years)) {
    yr        <- election_years[[ctry]]
    comp_data <- vdem %>%
      select(country_name, year, all_of(component_indices_available)) %>%
      filter(country_name == !!ctry, year == !!yr)

    if (nrow(comp_data) > 0) {
      comp_data_long <- comp_data %>%
        pivot_longer(cols = -c(country_name, year), names_to = "index", values_to = "value") %>%
        mutate(
          index = gsub("_index", "", index) %>% gsub("_", " ", .) %>% tools::toTitleCase(),
          index = recode(index, !!!comp_index_labels_de)
        )

      p_components <- p_components +
        geom_point(
          data = comp_data_long, aes(x = year, y = value),
          color = country_colors[[ctry]], size = CIRCLE_SIZE,
          shape = 1, stroke = CIRCLE_STROKE, inherit.aes = FALSE
        )
    }
  }

  ggsave(
    file.path(figures_dir, "01_overview_component_indices.png"),
    plot = p_components,
    width = EXPORT_WIDTH_CAT3, height = EXPORT_HEIGHT,
    units = EXPORT_UNITS, dpi = EXPORT_DPI, bg = "white"
  )
  cat("✅ Gespeichert: 01_overview_component_indices.png\n")
}

# =============================================================================
# Step 12: Deliberative Qualität (Kategorielogik, 2 Spalten, 2 Zeilen)
# =============================================================================

cat("\n Erstelle Übersichtsplot: Deliberative Qualität...\n")

deliberative_vars           <- c("reasoned_justification", "respect_counterarguments",
                                 "range_of_consultation", "engaged_society")
deliberative_vars_available <- deliberative_vars[deliberative_vars %in% numeric_vars]

if (length(deliberative_vars_available) > 0) {

  delib_facet_map <- list(
    "Begründete Rechtfertigung\n(-3.61 bis 3.79)"      = "reasoned_justification",
    "Gesellschaftliches Engagement\n(-3.24 bis 3.78)"  = "engaged_society",
    "Konsultationsbreite\n(-3.19 bis 4.18)"            = "range_of_consultation",
    "Respekt für Gegenargumente\n(-3.52 bis 3.67)"     = "respect_counterarguments"
  )

  delib_facet_map <- delib_facet_map[
    sapply(delib_facet_map, function(x) x %in% deliberative_vars_available)
  ]

  delib_layers   <- build_category_layer_data(delib_facet_map)
  delib_name_map <- setNames(names(delib_facet_map), unlist(delib_facet_map))

  delib_data_prep <- vdem %>%
    select(country_name, year, all_of(deliberative_vars_available)) %>%
    pivot_longer(cols = -c(country_name, year), names_to = "variable", values_to = "value") %>%
    mutate(variable = delib_name_map[variable])

  p_deliberative <- delib_data_prep %>%
    ggplot(aes(x = year, y = value, color = country_name))

  if (!is.null(delib_layers$bands)) {
    p_deliberative <- p_deliberative +
      geom_rect(
        data = delib_layers$bands,
        aes(xmin = -Inf, xmax = Inf, ymin = ymin, ymax = ymax),
        fill = "grey85", alpha = 0.4, color = NA, inherit.aes = FALSE
      )
  }

  if (!is.null(delib_layers$hlines)) {
    p_deliberative <- p_deliberative +
      geom_hline(
        data = delib_layers$hlines, aes(yintercept = yintercept),
        linetype = "dashed", color = "grey55", linewidth = 0.45, alpha = 0.9
      )
  }

  p_deliberative <- p_deliberative +
    geom_line(linewidth = LINE_SIZE, na.rm = TRUE) +
    geom_point(size = POINT_SIZE, alpha = POINT_ALPHA) +
    country_palette +
    facet_wrap(~variable, ncol = 2, scales = "free_y") +
    scale_x_continuous(breaks = seq(2000, 2025, 10)) +
    labs(title = TITLE_DELIBERATIVE, subtitle = SUBTITLE_BASE,
         x = LABEL_YEAR, y = LABEL_VALUE) +
    theme_vdem_categories() +
    theme(panel.spacing.x = PANEL_SPACING_2COL) +
    coord_cartesian(clip = "off")

  if (!is.null(delib_layers$labels)) {
    p_deliberative <- p_deliberative +
      geom_text(
        data = delib_layers$labels, aes(x = Inf, y = y_mid, label = label),
        hjust = -0.08, size = CAT_LABEL_SIZE,
        color = "grey30", fontface = "italic", inherit.aes = FALSE
      )
  }

  for (ctry in names(election_years)) {
    yr         <- election_years[[ctry]]
    delib_data <- delib_data_prep %>% filter(country_name == !!ctry, year == !!yr)

    if (nrow(delib_data) > 0) {
      p_deliberative <- p_deliberative +
        geom_point(
          data = delib_data, aes(x = year, y = value),
          color = country_colors[[ctry]], size = CIRCLE_SIZE,
          shape = 1, stroke = CIRCLE_STROKE, inherit.aes = FALSE
        )
    }
  }

  ggsave(
    file.path(figures_dir, "02_overview_deliberative_quality.png"),
    plot = p_deliberative,
    width = EXPORT_WIDTH_CAT2, height = EXPORT_HEIGHT_2ROW,
    units = EXPORT_UNITS, dpi = EXPORT_DPI, bg = "white"
  )
  cat("✅ Gespeichert: 02_overview_deliberative_quality.png\n")
}

# =============================================================================
# Step 13: Machtverteilung (Kategorielogik, 3 Spalten)
# =============================================================================

cat("\n Erstelle Übersichtsplot: Machtverteilung...\n")

power_vars           <- c("power_distributed_socioeconomic",
                          "power_distributed_social_group",
                          "power_distributed_gender")
power_vars_available <- power_vars[power_vars %in% numeric_vars]

if (length(power_vars_available) > 0) {

  power_facet_map <- list(
    "Geschlecht\n(-2.89 bis 3.96)"       = "power_distributed_gender",
    "Soziale Gruppen\n(-2.84 bis 3.3)"   = "power_distributed_social_group",
    "Sozioökonomisch\n(-3.36 bis 3.52)"  = "power_distributed_socioeconomic"
  )

  power_facet_map <- power_facet_map[
    sapply(power_facet_map, function(x) x %in% power_vars_available)
  ]

  power_layers   <- build_category_layer_data(power_facet_map)
  power_name_map <- setNames(names(power_facet_map), unlist(power_facet_map))

  power_data_prep <- vdem %>%
    select(country_name, year, all_of(power_vars_available)) %>%
    pivot_longer(cols = -c(country_name, year), names_to = "variable", values_to = "value") %>%
    mutate(variable = power_name_map[variable])

  p_power <- power_data_prep %>%
    ggplot(aes(x = year, y = value, color = country_name))

  if (!is.null(power_layers$bands)) {
    p_power <- p_power +
      geom_rect(
        data = power_layers$bands,
        aes(xmin = -Inf, xmax = Inf, ymin = ymin, ymax = ymax),
        fill = "grey85", alpha = 0.4, color = NA, inherit.aes = FALSE
      )
  }

  if (!is.null(power_layers$hlines)) {
    p_power <- p_power +
      geom_hline(
        data = power_layers$hlines, aes(yintercept = yintercept),
        linetype = "dashed", color = "grey55", linewidth = 0.45, alpha = 0.9
      )
  }

  p_power <- p_power +
    geom_line(linewidth = LINE_SIZE, na.rm = TRUE) +
    geom_point(size = POINT_SIZE, alpha = POINT_ALPHA) +
    country_palette +
    facet_wrap(~variable, ncol = 3, scales = "free_y") +
    scale_x_continuous(breaks = seq(2000, 2025, 10)) +
    labs(title = TITLE_POWER, subtitle = SUBTITLE_BASE,
         x = LABEL_YEAR, y = LABEL_VALUE_EQ) +
    theme_vdem_categories() +
    theme(panel.spacing.x = PANEL_SPACING_3COL) +
    coord_cartesian(clip = "off")

  if (!is.null(power_layers$labels)) {
    p_power <- p_power +
      geom_text(
        data = power_layers$labels, aes(x = Inf, y = y_mid, label = label),
        hjust = -0.08, size = CAT_LABEL_SIZE,
        color = "grey30", fontface = "italic", inherit.aes = FALSE
      )
  }

  for (ctry in names(election_years)) {
    yr         <- election_years[[ctry]]
    power_data <- power_data_prep %>% filter(country_name == !!ctry, year == !!yr)

    if (nrow(power_data) > 0) {
      p_power <- p_power +
        geom_point(
          data = power_data, aes(x = year, y = value),
          color = country_colors[[ctry]], size = CIRCLE_SIZE,
          shape = 1, stroke = CIRCLE_STROKE, inherit.aes = FALSE
        )
    }
  }

  ggsave(
    file.path(figures_dir, "03_overview_power_distribution.png"),
    plot = p_power,
    width = EXPORT_WIDTH_CAT3, height = EXPORT_HEIGHT,
    units = EXPORT_UNITS, dpi = EXPORT_DPI, bg = "white"
  )
  cat("✅ Gespeichert: 03_overview_power_distribution.png\n")
}

# =============================================================================
# Step 14: Mobilisierung & Polarisierung (Kategorielogik, 2 Spalten, 2 Zeilen)
# =============================================================================

cat("\n Erstelle Übersichtsplot: Mobilisierung & Polarisierung...\n")

mobilization_vars           <- c("mass_mobilization_general", "mass_mobilization_democracy",
                                 "mass_mobilization_autocracy", "political_polarization")
mobilization_vars_available <- mobilization_vars[mobilization_vars %in% numeric_vars]

if (length(mobilization_vars_available) > 0) {

  mob_facet_map <- list(
    "Allgemeine Mobilisierung\n(-3.57 bis 4.1)"          = "mass_mobilization_general",
    "Politische Polarisierung\n(-3.81 bis 3.94)"         = "political_polarization",
    "Pro-autokratische Mobilisierung\n(-2.52 bis 4.72)"  = "mass_mobilization_autocracy",
    "Pro-demokratische Mobilisierung\n(-3.37 bis 4.64)"  = "mass_mobilization_democracy"
  )

  mob_facet_map <- mob_facet_map[
    sapply(mob_facet_map, function(x) x %in% mobilization_vars_available)
  ]

  mob_layers   <- build_category_layer_data(mob_facet_map)
  mob_name_map <- setNames(names(mob_facet_map), unlist(mob_facet_map))

  mob_data_prep <- vdem %>%
    select(country_name, year, all_of(mobilization_vars_available)) %>%
    pivot_longer(cols = -c(country_name, year), names_to = "variable", values_to = "value") %>%
    mutate(variable = mob_name_map[variable])

  p_mobilization <- mob_data_prep %>%
    ggplot(aes(x = year, y = value, color = country_name))

  if (!is.null(mob_layers$bands)) {
    p_mobilization <- p_mobilization +
      geom_rect(
        data = mob_layers$bands,
        aes(xmin = -Inf, xmax = Inf, ymin = ymin, ymax = ymax),
        fill = "grey85", alpha = 0.4, color = NA, inherit.aes = FALSE
      )
  }

  if (!is.null(mob_layers$hlines)) {
    p_mobilization <- p_mobilization +
      geom_hline(
        data = mob_layers$hlines, aes(yintercept = yintercept),
        linetype = "dashed", color = "grey55", linewidth = 0.45, alpha = 0.9
      )
  }

  p_mobilization <- p_mobilization +
    geom_line(linewidth = LINE_SIZE, na.rm = TRUE) +
    geom_point(size = POINT_SIZE, alpha = POINT_ALPHA) +
    country_palette +
    facet_wrap(~variable, ncol = 2, scales = "free_y") +
    scale_x_continuous(breaks = seq(2000, 2025, 10)) +
    labs(title = TITLE_MOBILIZATION, subtitle = SUBTITLE_BASE,
         x = LABEL_YEAR, y = LABEL_VALUE) +
    theme_vdem_categories() +
    theme(panel.spacing.x = PANEL_SPACING_2COL) +
    coord_cartesian(clip = "off")

  if (!is.null(mob_layers$labels)) {
    p_mobilization <- p_mobilization +
      geom_text(
        data = mob_layers$labels, aes(x = Inf, y = y_mid, label = label),
        hjust = -0.08, size = CAT_LABEL_SIZE,
        color = "grey30", fontface = "italic", inherit.aes = FALSE
      )
  }

  for (ctry in names(election_years)) {
    yr       <- election_years[[ctry]]
    mob_data <- mob_data_prep %>% filter(country_name == !!ctry, year == !!yr)

    if (nrow(mob_data) > 0) {
      p_mobilization <- p_mobilization +
        geom_point(
          data = mob_data, aes(x = year, y = value),
          color = country_colors[[ctry]], size = CIRCLE_SIZE,
          shape = 1, stroke = CIRCLE_STROKE, inherit.aes = FALSE
        )
    }
  }

  ggsave(
    file.path(figures_dir, "04_overview_mobilization_polarization.png"),
    plot = p_mobilization,
    width = EXPORT_WIDTH_CAT2, height = EXPORT_HEIGHT_2ROW,
    units = EXPORT_UNITS, dpi = EXPORT_DPI, bg = "white"
  )
  cat("✅ Gespeichert: 04_overview_mobilization_polarization.png\n")
}

# =============================================================================
# Step 15: Wirtschaftsindikatoren (World Bank)
# =============================================================================

cat("\n Lade Wirtschaftsdaten (World Bank)...\n")

econ <- readRDS(file.path(data_processed_dir, "econ_processed.rds"))

if (!requireNamespace("patchwork", quietly = TRUE)) stop("Das R-Paket patchwork fehlt.")
library(patchwork)

cat("✅ Geladen | N =", nrow(econ), "\n")

# --- Variablen-Definitionen ---
econ_plot_vars <- c(
  "gdp_per_capita_const",
  "inflation_rate",
  "unemployment_rate",
  "gini_coefficient",
  "youth_unemployment_rate"
)

econ_single_labels <- c(
  "gdp_per_capita_const"    = "BIP pro Kopf (konstant 2015 USD)",
  "inflation_rate"          = "Inflationsrate (%)",
  "unemployment_rate"       = "Arbeitslosenquote (%)",
  "gini_coefficient"        = "Gini-Koeffizient (Einkommensungleichheit)",
  "youth_unemployment_rate" = "Jugendarbeitslosigkeit, 15-24 Jahre (%)"
)

econ_single_subtitles <- c(
  "gdp_per_capita_const"    = "Quelle: World Bank | Konstante USD, Basisjahr 2015",
  "inflation_rate"          = "Quelle: World Bank / IMF",
  "unemployment_rate"       = "Quelle: ILO / World Bank",
  "gini_coefficient"        = "Quelle: World Bank | Nicht jährlich verfügbar",
  "youth_unemployment_rate" = "Quelle: ILO / World Bank"
)

# Verfügbare Variablen ermitteln
econ_available <- econ_plot_vars[
  econ_plot_vars %in% names(econ) &
    sapply(econ_plot_vars, function(v) {
      if (!v %in% names(econ)) return(FALSE)
      !all(is.na(econ[[v]]))
    })
]

cat("✅ Verfügbare Wirtschaftsvariablen:", length(econ_available), "\n")
cat("  ", paste(econ_available, collapse = ", "), "\n")

# Hellere Farben für Jugendarbeitslosigkeit
country_colors_light <- setNames(
  sapply(country_colors, function(col) adjustcolor(col, alpha.f = 0.45)),
  names(country_colors)
)

# =============================================================================
# Step 15a: Übersichtsplot — 2x2 Panel (ohne Jugendarbeitslosigkeit)
# =============================================================================

cat("\n Erstelle Übersichtsplot: Wirtschaftsindikatoren (2x2)...\n")

# --- Panel 1: BIP pro Kopf ---
p_bip <- econ %>%
  ggplot(aes(x = year, y = gdp_per_capita_const, color = country_name)) +
  geom_line(linewidth = LINE_SIZE, na.rm = TRUE) +
  geom_point(size = POINT_SIZE, alpha = POINT_ALPHA, na.rm = TRUE) +
  country_palette +
  scale_x_continuous(breaks = seq(2000, 2025, 10)) +
  labs(
    title = "BIP pro Kopf\n(konstant 2015 USD)",
    x     = NULL,
    y     = LABEL_VALUE
  ) +
  theme_vdem() +
  theme(
    legend.position = "bottom",
    legend.title    = element_blank(),
    plot.title      = element_text(size = STRIP_SIZE, face = "bold", hjust = 0.5)
  )

# --- Panel 2: Inflationsrate ---
p_inflation <- econ %>%
  ggplot(aes(x = year, y = inflation_rate, color = country_name)) +
  geom_line(linewidth = LINE_SIZE, na.rm = TRUE) +
  geom_point(size = POINT_SIZE, alpha = POINT_ALPHA, na.rm = TRUE) +
  country_palette +
  scale_x_continuous(breaks = seq(2000, 2025, 10)) +
  labs(
    title = "Inflationsrate\n(%)",
    x     = NULL,
    y     = NULL
  ) +
  theme_vdem() +
  theme(
    legend.position = "bottom",
    legend.title    = element_blank(),
    plot.title      = element_text(size = STRIP_SIZE, face = "bold", hjust = 0.5)
  )

# --- Panel 3: Arbeitslosenquote (gesamt) ---
p_unemp <- econ %>%
  ggplot(aes(x = year, y = unemployment_rate, color = country_name)) +
  geom_line(linewidth = LINE_SIZE, na.rm = TRUE) +
  geom_point(size = POINT_SIZE, alpha = POINT_ALPHA, na.rm = TRUE) +
  country_palette +
  scale_x_continuous(breaks = seq(2000, 2025, 10)) +
  labs(
    title = "Arbeitslosenquote\n(%)",
    x     = LABEL_YEAR,
    y     = LABEL_VALUE
  ) +
  theme_vdem() +
  theme(
    legend.position = "bottom",
    legend.text     = element_text(size = LEGEND_TEXT_SIZE),
    plot.title      = element_text(size = STRIP_SIZE, face = "bold", hjust = 0.5)
  )

# --- Panel 4: Gini-Koeffizient ---
p_gini <- econ %>%
  ggplot(aes(x = year, y = gini_coefficient, color = country_name)) +
  geom_line(linewidth = LINE_SIZE, na.rm = TRUE) +
  geom_point(size = POINT_SIZE, alpha = POINT_ALPHA, na.rm = TRUE) +
  country_palette +
  scale_x_continuous(breaks = seq(2000, 2025, 10)) +
  labs(
    title = "Gini-Koeffizient\n(Einkommensungleichheit)",
    x     = LABEL_YEAR,
    y     = NULL
  ) +
  theme_vdem() +
  theme(
    legend.position = "bottom",
    legend.text     = element_text(size = LEGEND_TEXT_SIZE),
    plot.title      = element_text(size = STRIP_SIZE, face = "bold", hjust = 0.5)
  )

# --- Wahljahr-Kreise je Panel ---
for (ctry in names(election_years)) {
  yr <- election_years[[ctry]]
  d  <- econ %>% filter(country_name == !!ctry, year == !!yr)

  if (nrow(d) > 0) {

    if (!is.na(d$gdp_per_capita_const)) {
      p_bip <- p_bip +
        geom_point(
          data        = d,
          aes(x = year, y = gdp_per_capita_const),
          color       = country_colors[[ctry]],
          size        = CIRCLE_SIZE, shape = 1, stroke = CIRCLE_STROKE,
          inherit.aes = FALSE
        )
    }

    if (!is.na(d$inflation_rate)) {
      p_inflation <- p_inflation +
        geom_point(
          data        = d,
          aes(x = year, y = inflation_rate),
          color       = country_colors[[ctry]],
          size        = CIRCLE_SIZE, shape = 1, stroke = CIRCLE_STROKE,
          inherit.aes = FALSE
        )
    }

    if (!is.na(d$unemployment_rate)) {
      p_unemp <- p_unemp +
        geom_point(
          data        = d,
          aes(x = year, y = unemployment_rate),
          color       = country_colors[[ctry]],
          size        = CIRCLE_SIZE, shape = 1, stroke = CIRCLE_STROKE,
          inherit.aes = FALSE
        )
    }

    if (!is.na(d$gini_coefficient)) {
      p_gini <- p_gini +
        geom_point(
          data        = d,
          aes(x = year, y = gini_coefficient),
          color       = country_colors[[ctry]],
          size        = CIRCLE_SIZE, shape = 1, stroke = CIRCLE_STROKE,
          inherit.aes = FALSE
        )
    }
  }
}

# --- 2x2 zusammensetzen ---
p_econ_overview <- (
  (p_bip | p_inflation) /
    (p_unemp | p_gini) /
    guide_area()
) +
  plot_layout(guides = "collect", heights = c(1, 1, 0.14)) +
  plot_annotation(
    title    = "Wirtschaftliche Indikatoren im Zeitverlauf",
    subtitle = paste0(
      SUBTITLE_BASE, "\n",
      "Quelle: World Bank | BIP pro Kopf in konstanten USD (Basisjahr 2015)"
    ),
    theme = theme(
      plot.title    = element_text(size = TITLE_SIZE,    face = "plain"),
      plot.subtitle = element_text(size = SUBTITLE_SIZE, color = "grey35",
                                   lineheight = 1.2)
    )
  )

suppressWarnings(
  ggsave(
    file.path(figures_dir, "05_overview_econ_indicators.png"),
    plot   = p_econ_overview,
    width  = EXPORT_WIDTH_CAT2,
    height = EXPORT_HEIGHT_2ROW,
    units  = EXPORT_UNITS,
    dpi    = EXPORT_DPI,
    bg     = "white"
  )
)
cat("✅ Gespeichert: 05_overview_econ_indicators.png\n")

# =============================================================================
# Step 15b: Separater Plot — Arbeitslosigkeit & Jugendarbeitslosigkeit
# =============================================================================

cat("\n Erstelle Plot: Arbeitslosigkeit & Jugendarbeitslosigkeit...\n")

unemp_long <- econ %>%
  select(country_name, year, unemployment_rate, youth_unemployment_rate) %>%
  tidyr::pivot_longer(
    cols      = c(unemployment_rate, youth_unemployment_rate),
    names_to  = "type",
    values_to = "value"
  ) %>%
  mutate(
    type      = recode(type,
                       "unemployment_rate"       = "Gesamt",
                       "youth_unemployment_rate" = "Jugend (15-24)"
    ),
    color_key = paste0(country_name, "_", type)
  )

unemp_color_vec <- setNames(
  c(
    country_colors[["Österreich"]],
    country_colors[["Deutschland"]],
    country_colors[["Griechenland"]],
    country_colors_light[["Österreich"]],
    country_colors_light[["Deutschland"]],
    country_colors_light[["Griechenland"]]
  ),
  c(
    "Österreich_Gesamt",
    "Deutschland_Gesamt",
    "Griechenland_Gesamt",
    "Österreich_Jugend (15-24)",
    "Deutschland_Jugend (15-24)",
    "Griechenland_Jugend (15-24)"
  )
)

p_unemp_combined <- unemp_long %>%
  ggplot(aes(
    x        = year,
    y        = value,
    color    = color_key,
    linetype = type,
    group    = interaction(country_name, type)
  )) +
  geom_line(linewidth = LINE_SIZE, na.rm = TRUE) +
  geom_point(size = POINT_SIZE, alpha = POINT_ALPHA, na.rm = TRUE) +
  scale_color_manual(values = unemp_color_vec, guide = "none") +
  scale_linetype_manual(
    values = c("Gesamt" = "solid", "Jugend (15-24)" = "dashed"),
    name   = NULL
  ) +
  scale_x_continuous(breaks = seq(2000, 2025, 5)) +
  labs(
    title    = "Arbeitslosenquote im Zeitverlauf",
    subtitle = paste0(SUBTITLE_BASE, "\nQuelle: ILO / World Bank"),
    x        = LABEL_YEAR,
    y        = LABEL_VALUE
  ) +
  theme_vdem() +
  theme(
    legend.position = "bottom",
    legend.text     = element_text(size = LEGEND_TEXT_SIZE)
  )

# Wahljahr-Kreise
for (ctry in names(election_years)) {
  yr      <- election_years[[ctry]]
  d_unemp <- unemp_long %>%
    filter(country_name == !!ctry, year == !!yr, !is.na(value))

  if (nrow(d_unemp) > 0) {
    p_unemp_combined <- p_unemp_combined +
      geom_point(
        data        = d_unemp,
        aes(x = year, y = value),
        color       = country_colors[[ctry]],
        size        = CIRCLE_SIZE, shape = 1, stroke = CIRCLE_STROKE,
        inherit.aes = FALSE, na.rm = TRUE
      )
  }
}

suppressWarnings(
  ggsave(
    file.path(figures_dir, "06_unemployment_combined.png"),
    plot   = p_unemp_combined,
    width  = EXPORT_WIDTH_STD,
    height = EXPORT_HEIGHT,
    units  = EXPORT_UNITS,
    dpi    = EXPORT_DPI,
    bg     = "white"
  )
)
cat("✅ Gespeichert: 06_unemployment_combined.png\n")

# =============================================================================
# Step 15c: Einzelplots je Wirtschaftsvariable
# =============================================================================

cat("\n Erstelle Einzelplots: Wirtschaftsvariablen...\n")

for (var in econ_available) {

  p_econ_single <- econ %>%
    ggplot(aes(x = year, y = .data[[var]], color = country_name)) +
    geom_line(linewidth = LINE_SIZE, na.rm = TRUE) +
    geom_point(size = POINT_SIZE, alpha = POINT_ALPHA, na.rm = TRUE) +
    country_palette +
    scale_x_continuous(breaks = seq(2000, 2025, 5)) +
    labs(
      title    = econ_single_labels[[var]],
      subtitle = econ_single_subtitles[[var]],
      x        = LABEL_YEAR,
      y        = LABEL_VALUE
    ) +
    theme_vdem()

  for (ctry in names(election_years)) {
    yr       <- election_years[[ctry]]
    econ_dot <- econ %>% filter(country_name == !!ctry, year == !!yr)

    if (nrow(econ_dot) > 0 && !is.na(econ_dot[[var]])) {
      p_econ_single <- p_econ_single +
        geom_point(
          data        = econ_dot,
          aes(x = year, y = .data[[var]]),
          color       = country_colors[[ctry]],
          size        = CIRCLE_SIZE, shape = 1, stroke = CIRCLE_STROKE,
          inherit.aes = FALSE
        )
    }
  }

  suppressWarnings(
    ggsave(
      file.path(figures_dir, paste0("econ_", var, ".png")),
      plot   = p_econ_single,
      width  = EXPORT_WIDTH_STD,
      height = EXPORT_HEIGHT,
      units  = EXPORT_UNITS,
      dpi    = EXPORT_DPI,
      bg     = "white"
    )
  )
  cat("✅ Gespeichert: econ_", var, ".png\n", sep = "")
}

# =============================================================================
# FERTIG
# =============================================================================

cat("\n✅ VISUALISIERUNG ABGESCHLOSSEN - VERSION 18\n")
cat("=============================================\n")
cat("  -", length(numeric_vars), "V-Dem Einzelplots\n")
cat("  -", length(econ_available), "Wirtschafts-Einzelplots\n")
cat("  - 7 thematische Übersichtsplots:\n")
cat("    00: Haupt-Demokratieindizes\n")
cat("    01: Komponenten-Indizes\n")
cat("    02: Deliberative Qualität\n")
cat("    03: Machtverteilung\n")
cat("    04: Mobilisierung & Polarisierung\n")
cat("    05: Wirtschaftliche Indikatoren (2x2)\n")
cat("    06: Arbeitslosigkeit & Jugendarbeitslosigkeit\n")
cat("  - Exportbreiten: STD =", EXPORT_WIDTH_STD,
    "| CAT2 =", EXPORT_WIDTH_CAT2,
    "| CAT3 =", EXPORT_WIDTH_CAT3, EXPORT_UNITS, "\n")
cat("\nAusgabe:\n  ", figures_dir, "\n")
cat("=============================================\n\n")
# @ende

# kontext-05  ParlGov und CSES-Parteien zuordnen ----
# @schritt kontext-05
###############################################################################
## DISS_2026 — 02_A_ParlGov_Merge.R
## ParlGov Merge: Elections + Cabinets
## Input:  df_all (CSES5_v3_input_20262301.rds)
##         ParlGov view_election.csv
##         ParlGov view_cabinet.csv
## Output: data/processed/parlgov/
##         parlgov_elections_merged.rds
##         parlgov_cabinets_merged.rds
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
})

###############################################################################
## 0) PFADE
###############################################################################

PATH_CSES <- here(
  "data", "processed", "cses5",
  "CSES5_v3_input_20262301.rds"
)
PATH_ELEC <- here("data", "raw", "ParlGov", "view_election.csv")
PATH_CAB  <- here("data", "raw", "ParlGov", "view_cabinet.csv")

DIR_OUT <- here(
  "data", "processed", "parlgov"
)
dir.create(
  DIR_OUT,
  recursive    = TRUE,
  showWarnings = FALSE
)

###############################################################################
## 1) DATEN LADEN
###############################################################################

df_all <- readRDS(PATH_CSES)
cat("✓ CSES geladen | N =",
    nrow(df_all), "\n")

elec <- read_csv(
  PATH_ELEC,
  show_col_types = FALSE
)
cat("✓ Elections geladen | N =",
    nrow(elec), "\n")

cab <- read_csv(
  PATH_CAB,
  show_col_types = FALSE
)
cat("✓ Cabinets geladen | N =",
    nrow(cab), "\n")

###############################################################################
## 2) PARTY IDs EXTRAHIEREN
###############################################################################

# Alle party_parlgov_* Slots in Long Format
party_id_map <- df_all %>%
  select(
    election_study_id,
    starts_with("party_parlgov")
  ) %>%
  distinct() %>%
  pivot_longer(
    cols      = starts_with("party_parlgov"),
    names_to  = "slot",
    values_to = "party_id"
  ) %>%
  filter(
    !is.na(party_id),
    party_id != 9999        # kein Match
  ) %>%
  distinct(
    election_study_id,
    slot,
    party_id
  )

# Unique party_ids für Filter
party_ids_clean <- party_id_map %>%
  distinct(party_id) %>%
  pull(party_id)

cat(sprintf(
  "\n✓ Unique party_ids (ohne 9999): %d\n",
  length(party_ids_clean)
))
cat("IDs:", party_ids_clean, "\n")

###############################################################################
## 3) ELECTIONS FILTERN + AUFBEREITEN
###############################################################################

elec_merged <- elec %>%
  filter(party_id %in% party_ids_clean) %>%
  # Relevante Variablen behalten
  select(
    party_id,
    country_name_short,
    country_name,
    election_type,
    election_date,
    election_id,
    previous_parliament_election_id,
    previous_cabinet_id,
    party_name_short,
    party_name,
    party_name_english,
    left_right,
    vote_share,
    seats,
    seats_total
  ) %>%
  # Sitzanteil berechnen
  mutate(
    seat_share = round(
      100 * seats / seats_total, 2
    ),
    election_year = lubridate::year(
      election_date
    )
  ) %>%
  # Slot-Info dazujoinen
  left_join(
    party_id_map %>%
      select(party_id,
             election_study_id,
             slot),
    by = "party_id"
  ) %>%
  arrange(
    election_study_id,
    party_id,
    election_date
  )

cat(sprintf(
  "\n✓ Elections gefiltert | N = %d\n",
  nrow(elec_merged)
))
cat(sprintf(
  "  Parteien: %d\n",
  n_distinct(elec_merged$party_id)
))

###############################################################################
## 4) CABINETS FILTERN + AUFBEREITEN
###############################################################################

cab_merged <- cab %>%
  filter(party_id %in% party_ids_clean) %>%
  # Relevante Variablen behalten
  select(
    party_id,
    country_name_short,
    country_name,
    election_date,
    start_date,
    election_id,
    cabinet_id,
    previous_cabinet_id,
    cabinet_name,
    caretaker,
    cabinet_party,
    prime_minister,
    party_name_short,
    party_name,
    party_name_english,
    left_right,
    seats,
    election_seats_total
  ) %>%
  mutate(
    seat_share = round(
      100 * seats / election_seats_total, 2
    ),
    cabinet_year = lubridate::year(
      start_date
    ),
    election_year = lubridate::year(
      election_date
    )
  ) %>%
  # Slot-Info dazujoinen
  left_join(
    party_id_map %>%
      select(party_id,
             election_study_id,
             slot),
    by = "party_id"
  ) %>%
  arrange(
    election_study_id,
    party_id,
    start_date
  )

cat(sprintf(
  "\n✓ Cabinets gefiltert | N = %d\n",
  nrow(cab_merged)
))
cat(sprintf(
  "  Parteien: %d\n",
  n_distinct(cab_merged$party_id)
))

###############################################################################
## 5) ÜBERBLICK
###############################################################################

cat("\n============================================================\n")
cat("Überblick Elections je Studie:\n")
elec_merged %>%
  group_by(election_study_id) %>%
  summarise(
    n_parties   = n_distinct(party_id),
    n_elections = n_distinct(election_id),
    year_min    = min(election_year,
                      na.rm = TRUE),
    year_max    = max(election_year,
                      na.rm = TRUE),
    .groups = "drop"
  ) %>%
  print()

cat("\nÜberblick Cabinets je Studie:\n")
cab_merged %>%
  group_by(election_study_id) %>%
  summarise(
    n_parties  = n_distinct(party_id),
    n_cabinets = n_distinct(cabinet_id),
    year_min   = min(cabinet_year,
                     na.rm = TRUE),
    year_max   = max(cabinet_year,
                     na.rm = TRUE),
    .groups = "drop"
  ) %>%
  print()

cat("\nParteien ohne Elections Match:\n")
no_elec <- setdiff(
  party_ids_clean,
  unique(elec_merged$party_id)
)
if (length(no_elec) == 0) {
  cat("  Keine\n")
} else {
  cat(" ", no_elec, "\n")
}

cat("\nParteien ohne Cabinets Match:\n")
no_cab <- setdiff(
  party_ids_clean,
  unique(cab_merged$party_id)
)
if (length(no_cab) == 0) {
  cat("  Keine\n")
} else {
  cat(" ", no_cab, "\n")
}

###############################################################################
## 6) SPEICHERN
###############################################################################

path_elec_out <- file.path(
  DIR_OUT,
  "parlgov_elections_merged.rds"
)
path_cab_out <- file.path(
  DIR_OUT,
  "parlgov_cabinets_merged.rds"
)

saveRDS(elec_merged, path_elec_out)
saveRDS(cab_merged,  path_cab_out)

cat("\n============================================================\n")
cat("✓ Gespeichert:\n")
cat(sprintf("  %s\n", path_elec_out))
cat(sprintf("  %s\n", path_cab_out))
cat("============================================================\n")
# @ende

# kontext-06  Wahltabellen erstellen ----
# @schritt kontext-06
###############################################################################
## DISS_2026 — 09_ParlGov_DATAANALYSIS.R
## ParlGov Plots und Tabellen: Vote Shares nach Wahlterminen
## Input:  parlgov_elections_merged.rds
##         parlgov_cabinets_merged.rds
## Output: outputs/parlgov/{AUT,DEU,GRC}/
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(ggrepel)
  library(here)
})

###############################################################################
## 0) PFADE
###############################################################################

PATH_ELEC <- here(
  "data", "processed", "parlgov",
  "parlgov_elections_merged.rds"
)
PATH_CAB <- here(
  "data", "processed", "parlgov",
  "parlgov_cabinets_merged.rds"
)

DIR_OUT <- here("outputs", "parlgov")

countries <- c("AUT", "DEU", "GRC")

# Standardmäßig werden hier nur die neuen CSV-Tabellen erzeugt.
# Die bestehenden PNGs werden dadurch nicht überschrieben.
# Zum erneuten Erstellen der Plots RUN_PLOTS auf TRUE setzen.
RUN_PLOTS  <- FALSE
RUN_TABLES <- TRUE

country_labels <- c(
  AUT = "Österreich",
  DEU = "Deutschland",
  GRC = "Griechenland"
)

cses_dates <- c(
  AUT = as.Date("2017-10-15"),
  DEU = as.Date("2021-09-26"),
  GRC = as.Date("2019-07-07")
)

for (ctry in countries) {
  dir.create(
    file.path(DIR_OUT, ctry),
    recursive    = TRUE,
    showWarnings = FALSE
  )
}
cat("✓ Ordnerstruktur erstellt\n")

###############################################################################
## 1) MANUELLE ERGÄNZUNGEN
###############################################################################

manual_results <- tribble(
  ~country_name_short, ~party_name_short,
  ~election_date,      ~vote_share,
  ~election_type,      ~data_source,

  # AUSTRIA — Nationalratswahl 29.09.2024
  "AUT", "FPO",
  as.Date("2024-09-29"), 28.85,
  "parliament", "BMI Austria 2024",

  "AUT", "OVP",
  as.Date("2024-09-29"), 26.30,
  "parliament", "BMI Austria 2024",

  "AUT", "SPO",
  as.Date("2024-09-29"), 21.05,
  "parliament", "BMI Austria 2024",

  "AUT", "NEOS",
  as.Date("2024-09-29"), 9.15,
  "parliament", "BMI Austria 2024",

  "AUT", "Gruene",
  as.Date("2024-09-29"), 8.21,
  "parliament", "BMI Austria 2024",

  # AUSTRIA — BZÖ, falls in den verarbeiteten ParlGov-RDS-Dateien nicht enthalten.
  # Die Zeilen werden unten nur dann ergänzt, wenn für denselben Wahltermin
  # noch kein BZÖ-Eintrag vorhanden ist.
  "AUT", "BZO",
  as.Date("2006-10-01"), 4.11,
  "parliament", "BMI Austria",

  "AUT", "BZO",
  as.Date("2008-09-28"), 10.70,
  "parliament", "BMI Austria",

  "AUT", "BZO",
  as.Date("2013-09-29"), 3.53,
  "parliament", "BMI Austria",

  # GERMANY — Bundestagswahl 23.02.2025
  "DEU", "CDU",
  as.Date("2025-02-23"), 22.60,
  "parliament", "Bundeswahlleiter 2025",

  "DEU", "CSU",
  as.Date("2025-02-23"), 6.03,
  "parliament", "Bundeswahlleiter 2025",

  "DEU", "AfD",
  as.Date("2025-02-23"), 20.80,
  "parliament", "Bundeswahlleiter 2025",

  "DEU", "SPD",
  as.Date("2025-02-23"), 16.42,
  "parliament", "Bundeswahlleiter 2025",

  "DEU", "B90/Gru",
  as.Date("2025-02-23"), 11.60,
  "parliament", "Bundeswahlleiter 2025",

  "DEU", "PDS|Li",
  as.Date("2025-02-23"), 8.77,
  "parliament", "Bundeswahlleiter 2025",

  "DEU", "FDP",
  as.Date("2025-02-23"), 4.31,
  "parliament", "Bundeswahlleiter 2025",

  # GREECE — Parlamentswahl 25.06.2023
  "GRC", "ND",
  as.Date("2023-06-25"), 40.56,
  "parliament", "GRC Ministry of Interior 2023",

  "GRC", "SYRIZA",
  as.Date("2023-06-25"), 17.83,
  "parliament", "GRC Ministry of Interior 2023",

  "GRC", "PASOK",
  as.Date("2023-06-25"), 11.84,
  "parliament", "GRC Ministry of Interior 2023",

  "GRC", "KKE",
  as.Date("2023-06-25"), 7.69,
  "parliament", "GRC Ministry of Interior 2023",

  "GRC", "EL",
  as.Date("2023-06-25"), 4.44,
  "parliament", "GRC Ministry of Interior 2023",

  "GRC", "MeRA25",
  as.Date("2023-06-25"), 2.50,
  "parliament", "GRC Ministry of Interior 2023"
)

cat("✓ Manuelle Wahlergebnisse | N =",
    nrow(manual_results), "\n")

###############################################################################
## 2) MANUELLE CABINETS
###############################################################################

manual_cabinets <- tribble(
  ~country_name_short,
  ~cabinet_name,
  ~start_date,
  ~caretaker,

  "AUT",
  "Stocker I",
  as.Date("2025-03-03"),
  0L,

  "DEU",
  "Merz I",
  as.Date("2025-03-18"),
  0L,

  "GRC",
  "Mitsotakis Kyr III",
  as.Date("2023-06-27"),
  0L
)

cat("✓ Manuelle Cabinets | N =",
    nrow(manual_cabinets), "\n")

###############################################################################
## 3) DATEN LADEN + FILTERN
##    AUT: ab 1995 | DEU: Freie Wähler ausgeschlossen
###############################################################################

elec_raw <- readRDS(PATH_ELEC) %>%
  filter(
    country_name_short %in% countries,
    election_type      == "parliament",
    (country_name_short == "AUT" & election_year >= 1995) |
      (country_name_short != "AUT" & election_year >= 2000),
    election_year      <= 2025,
    !is.na(vote_share),
    !(country_name_short == "DEU" & party_name_short == "Tier"),
    !(country_name_short == "DEU" & party_name_short == "FW")
  )

cab_raw <- readRDS(PATH_CAB) %>%
  filter(
    country_name_short %in% countries,
    (country_name_short == "AUT" & cabinet_year >= 1995) |
      (country_name_short != "AUT" & cabinet_year >= 1999),
    cabinet_year       <= 2025
  )

cat("✓ Elections ParlGov | N =",
    nrow(elec_raw), "\n")
cat("✓ Cabinets ParlGov  | N =",
    nrow(cab_raw), "\n")

aut_pre_1999_elections <- elec_raw %>%
  filter(country_name_short == "AUT", election_year < 1999) %>%
  nrow()
aut_pre_1999_cabinets <- cab_raw %>%
  filter(country_name_short == "AUT", cabinet_year < 1999) %>%
  nrow()

if (aut_pre_1999_elections == 0 || aut_pre_1999_cabinets == 0) {
  warning(
    "Die verarbeiteten ParlGov-RDS-Dateien enthalten keine vollständigen österreichischen Daten vor 1999. ",
    "Falls der erweiterte Zeitraum leer bleibt, müssen die RDS-Dateien aus den ParlGov-Rohdaten neu erzeugt werden.",
    call. = FALSE
  )
} else {
  cat(sprintf(
    "✓ Österreich vor 1999 verfügbar | Wahlzeilen=%d | Kabinette=%d\n",
    aut_pre_1999_elections,
    aut_pre_1999_cabinets
  ))
}

###############################################################################
## 4) MANUELLE WAHLERGEBNISSE INTEGRIEREN
###############################################################################

party_id_lookup <- elec_raw %>%
  distinct(
    country_name_short,
    party_name_short,
    party_id
  )

manual_with_id <- manual_results %>%
  left_join(
    party_id_lookup,
    by = c("country_name_short",
           "party_name_short")
  ) %>%
  mutate(
    election_year = year(election_date)
  )

missing_ids <- manual_with_id %>%
  filter(is.na(party_id))
if (nrow(missing_ids) > 0) {
  cat("⚠ Fehlende party_ids:\n")
  print(missing_ids %>%
          select(country_name_short,
                 party_name_short))
}

elec <- bind_rows(
  elec_raw %>%
    mutate(data_source = "ParlGov"),
  manual_with_id %>%
    anti_join(
      elec_raw,
      by = c("country_name_short", "party_name_short", "election_date")
    )
) %>%
  arrange(
    country_name_short,
    party_name_short,
    election_date
  )

cat(sprintf(
  "✓ Elections gesamt  | N = %d\n",
  nrow(elec)
))

###############################################################################
## 5) CABINET ZEITRÄUME AUFBAUEN
###############################################################################

cab_periods <- cab_raw %>%
  distinct(
    country_name_short,
    cabinet_id,
    cabinet_name,
    start_date,
    caretaker
  ) %>%
  bind_rows(
    manual_cabinets %>%
      mutate(cabinet_id = NA_real_)
  ) %>%
  arrange(
    country_name_short,
    start_date
  ) %>%
  group_by(country_name_short) %>%
  mutate(
    end_date = lead(
      start_date,
      default = as.Date("2026-01-01")
    )
  ) %>%
  ungroup() %>%
  mutate(
    duration_days = as.numeric(
      end_date - start_date
    ),
    cabinet_label = ifelse(
      caretaker == 1,
      paste0(cabinet_name, "*"),
      cabinet_name
    ),
    label_date = start_date +
      (end_date - start_date) / 2
  )

cat(sprintf(
  "✓ Cabinet Perioden  | N = %d\n",
  nrow(cab_periods)
))

###############################################################################
## 6) PARTEIFARBEN
###############################################################################

party_colors <- c(
  # AUSTRIA
  "FPO"     = "#0056A2",
  "OVP"     = "#62C3D0",
  "SPO"     = "#E3000F",
  "Gruene"  = "#88B626",
  "NEOS"    = "#E84188",
  "PILZ"    = "#71B244",
  "BZO"     = "#F58220",
  "BZOE"    = "#F58220",
  "BZÖ"     = "#F58220",

  # GERMANY — FW entfernt
  "CDU"     = "#000000",
  "CSU"     = "#0087CF",
  "SPD"     = "#E3000F",
  "AfD"     = "#009EE0",
  "B90/Gru" = "#64A12D",
  "FDP"     = "#FFED00",
  "PDS|Li"  = "#BE3075",

  # GREECE
  "ND"      = "#1E3A8A",
  "SYRIZA"  = "#EE2020",
  "PASOK"   = "#00A651",
  "KKE"     = "#CC0000",
  "ANEL"    = "#003087",
  "EL"      = "#1B3F6E",
  "LE|PE"   = "#8B0000",
  "LS-CA"   = "#000000",
  "MeRA25"  = "#00A86B",
  "TP"      = "#4169E1",
  "EK"      = "#FFD700"
)

###############################################################################
## 6B) PARTY LABELS
###############################################################################

party_labels <- c(
  # AUSTRIA
  "FPO"     = "FPÖ",
  "OVP"     = "ÖVP",
  "SPO"     = "SPÖ",
  "Gruene"  = "Die Grünen",
  "NEOS"    = "NEOS",
  "PILZ"    = "Liste Pilz",
  "BZO"     = "BZÖ",
  "BZOE"    = "BZÖ",
  "BZÖ"     = "BZÖ",
  # GERMANY
  "CDU"     = "CDU",
  "CSU"     = "CSU",
  "SPD"     = "SPD",
  "AfD"     = "AfD",
  "B90/Gru" = "B90/Grüne",
  "FDP"     = "FDP",
  "PDS|Li"  = "Die Linke/PDS",
  # GREECE
  "ND"      = "ND",
  "SYRIZA"  = "SYRIZA",
  "PASOK"   = "PASOK",
  "KKE"     = "KKE",
  "ANEL"    = "ANEL",
  "EL"      = "Greek Solution",
  "LE|PE"   = "Popular Unity",
  "LS-CA"   = "Golden Dawn",
  "MeRA25"  = "MeRA25",
  "TP"      = "To Potami",
  "EK"      = "EK"
)

###############################################################################
## 6C) CHRONOLOGIETABELLEN: WAHLERGEBNISSE + KABINETTE
###############################################################################

make_chronology_table <- function(ctry) {

  cat(sprintf("\n--- Chronologietabelle %s ---\n", ctry))

  out_dir <- file.path(DIR_OUT, ctry)

  # Wahldaten: eine Zeile pro Wahltermin, Parteien als Spalten.
  d_votes <- elec %>%
    filter(country_name_short == ctry) %>%
    mutate(
      election_date = as.Date(election_date),
      Jahr          = year(election_date),
      Wahltermin    = format(election_date, "%d.%m.%Y"),
      party_label   = recode(
        party_name_short,
        !!!party_labels,
        .default = party_name_short
      ),
      vote_share = round(vote_share, 2)
    ) %>%
    select(
      Jahr,
      Wahltermin,
      party_label,
      vote_share
    ) %>%
    pivot_wider(
      names_from  = party_label,
      values_from = vote_share
    ) %>%
    arrange(Jahr, Wahltermin)

  # Jahresraster: reicht vom ersten relevanten Wahl-/Kabinettsjahr bis zum
  # letzten im Datensatz dokumentierten Wahl- oder Kabinettsbeginn.
  # Offene Kabinette mit technischem end_date = 2026-01-01 erzeugen dadurch
  # keine zusätzliche leere 2026-Zeile.
  year_min <- min(
    year(as.Date(elec$election_date[elec$country_name_short == ctry])),
    year(as.Date(cab_periods$start_date[cab_periods$country_name_short == ctry])),
    na.rm = TRUE
  )

  year_max <- max(
    year(as.Date(elec$election_date[elec$country_name_short == ctry])),
    year(as.Date(cab_periods$start_date[cab_periods$country_name_short == ctry])),
    na.rm = TRUE
  )

  d_years <- tibble(Jahr = seq(year_min, year_max))

  # Kabinette auf Jahresraster legen. Ein Kabinett wird einem Jahr zugeordnet,
  # wenn es mindestens einen Tag in diesem Jahr im Amt war. Bei mehreren
  # Kabinetten in einem Jahr werden die Namen zusammengeführt.
  d_cabinets_year <- cab_periods %>%
    filter(country_name_short == ctry) %>%
    mutate(
      start_date = as.Date(start_date),
      end_date   = as.Date(end_date),
      caretaker_flag = coalesce(as.integer(caretaker), 0L),
      start_year = year(start_date),
      end_year   = year(end_date - days(1)),
      cabinet_chrono_label = if_else(
        caretaker_flag == 1L,
        paste0(cabinet_name, " (Caretaker)"),
        cabinet_name
      )
    ) %>%
    rowwise() %>%
    mutate(Jahr = list(seq(start_year, end_year))) %>%
    unnest(Jahr) %>%
    ungroup() %>%
    filter(Jahr >= year_min, Jahr <= year_max) %>%
    group_by(Jahr) %>%
    summarise(
      Kabinett = paste(unique(cabinet_chrono_label), collapse = " / "),
      .groups = "drop"
    )

  d_table <- d_years %>%
    left_join(d_cabinets_year, by = "Jahr") %>%
    left_join(d_votes, by = "Jahr") %>%
    relocate(Jahr, Kabinett, Wahltermin) %>%
    arrange(Jahr, Wahltermin)

  out_file <- file.path(
    out_dir,
    sprintf("PARLGOV_%s_chronology_votes_cabinets.csv", ctry)
  )

  write_csv(d_table, out_file, na = "")

  cat(sprintf("  ✓ %s\n", basename(out_file)))

  invisible(d_table)
}

###############################################################################
## 6D) WAHLTERMINTABELLEN: WAHLERGEBNISSE + AMTIERENDES KABINETT
###############################################################################

make_election_table <- function(ctry) {

  cat(sprintf("\n--- Wahltermintabelle ohne Kabinette %s ---\n", ctry))

  out_dir <- file.path(DIR_OUT, ctry)

  # Wahldaten: eine Zeile pro Wahltermin, Parteien als Spalten.
  # Kabinette werden bewusst nicht mehr in diese Tabelle aufgenommen.
  # Wichtig: In den gemergten ParlGov-Daten können für dieselbe Partei und
  # denselben Wahltermin mehrere Zeilen vorkommen. Diese werden vor dem
  # Pivotieren zusammengeführt, damit pivot_wider() keine list-columns erzeugt.
  d_table <- elec %>%
    filter(country_name_short == ctry) %>%
    mutate(
      election_date = as.Date(election_date),
      Jahr          = year(election_date),
      Wahltermin    = format(election_date, "%d.%m.%Y"),
      party_label   = recode(
        party_name_short,
        !!!party_labels,
        .default = party_name_short
      ),
      vote_share = as.numeric(vote_share)
    ) %>%
    group_by(
      election_date,
      Jahr,
      Wahltermin,
      party_label
    ) %>%
    summarise(
      vote_share = round(first(na.omit(vote_share)), 2),
      .groups = "drop"
    ) %>%
    select(
      election_date,
      Jahr,
      Wahltermin,
      party_label,
      vote_share
    ) %>%
    pivot_wider(
      names_from  = party_label,
      values_from = vote_share
    ) %>%
    arrange(election_date) %>%
    select(-election_date)

  # Sicherheitscheck: Nach dem Pivotieren dürfen keine list-columns mehr existieren.
  list_cols <- names(d_table)[vapply(d_table, is.list, logical(1))]
  if (length(list_cols) > 0) {
    stop(
      "Die Wahltabelle enthält noch list-columns: ",
      paste(list_cols, collapse = ", "),
      call. = FALSE
    )
  }

  out_file <- file.path(
    out_dir,
    sprintf("PARLGOV_%s_elections.csv", ctry)
  )

  write_csv(d_table, out_file, na = "")

  cat(sprintf("  ✓ %s\n", basename(out_file)))

  invisible(d_table)
}

###############################################################################
## 7) PLOT FUNKTION
###############################################################################

make_plots <- function(ctry) {

  cat(sprintf("\n--- %s ---\n", ctry))

  ctry_label <- country_labels[ctry]
  cses_date  <- cses_dates[ctry]

  d_elec <- elec %>%
    filter(country_name_short == ctry)

  d_cab <- cab_periods %>%
    filter(country_name_short == ctry) %>%
    arrange(start_date) %>%
    mutate(
      caretaker_flag = dplyr::coalesce(as.integer(caretaker), 0L),
      caretaker_index = cumsum(caretaker_flag == 1L),
      # Caretaker-Kabinette erhalten im Panel nur einen kompakten Verweis. Die
      # vollständigen Namen werden automatisch in der Plot-Fußzeile aufgelöst.
      cabinet_display = if_else(
        caretaker_flag == 1L,
        paste0("*", caretaker_index),
        cabinet_name
      ),
      label_orientation = case_when(
        caretaker_flag == 1L ~ "horizontal",
        duration_days >= 620 ~ "horizontal",
        TRUE                 ~ "vertical"
      ),
      label_angle = if_else(label_orientation == "horizontal", 0, 90),
      short_label_index = cumsum(label_orientation == "vertical"),
      short_label_row = short_label_index %% 2L
    )

  caretaker_note <- d_cab %>%
    filter(caretaker_flag == 1L) %>%
    transmute(note = paste0("*", caretaker_index, " = ", cabinet_name)) %>%
    pull(note) %>%
    paste(collapse = "; ")

  caretaker_caption <- if (nzchar(caretaker_note)) {
    stringr::str_wrap(
      paste0("Caretaker-Kabinette: ", caretaker_note),
      width = 150
    )
  } else {
    NULL
  }

  if (nrow(d_elec) == 0) {
    cat("  ⚠ Keine Election Daten\n")
    return(NULL)
  }

  d_labels <- d_elec %>%
    group_by(party_name_short) %>%
    filter(election_date == max(election_date)) %>%
    ungroup() %>%
    distinct(
      party_name_short,
      election_date,
      vote_share,
      .keep_all = TRUE
    ) %>%
    mutate(
      party_label = recode(
        party_name_short,
        !!!party_labels,
        .default = party_name_short
      )
    )

  election_breaks <- d_elec %>%
    distinct(election_date) %>%
    pull(election_date) %>%
    sort()

  election_years <- year(election_breaks)
  has_duplicates <- any(duplicated(election_years))
  date_labels_fn <- if (has_duplicates) {
    function(x) format(x, "%b\n%Y")
  } else {
    function(x) format(x, "%Y")
  }

  x_min <- if (ctry == "AUT") {
    as.Date("1995-01-01")
  } else {
    as.Date("2000-01-01")
  }
  x_max  <- as.Date("2029-06-01")
  x_data <- as.Date("2025-12-31")

  parties_ctry <- unique(d_elec$party_name_short)
  colors_ctry  <- party_colors[parties_ctry]

  missing_col <- is.na(colors_ctry)
  if (any(missing_col)) {
    fallback <- scales::hue_pal()(sum(missing_col))
    colors_ctry[missing_col] <- fallback
    cat(sprintf(
      "  ⚠ Fallback-Farben für: %s\n",
      paste(parties_ctry[missing_col], collapse = ", ")
    ))
  }

  # Eigenes Beschriftungsband für Kabinettnamen oberhalb der Stimmenanteile.
  vote_max <- max(d_elec$vote_share, na.rm = TRUE)
  vote_panel_top <- max(45, ceiling((vote_max + 3) / 5) * 5)
  cabinet_band_height <- max(18, vote_panel_top * 0.38)
  y_upper <- vote_panel_top + cabinet_band_height

  d_cab <- d_cab %>%
    mutate(
      cabinet_label_y = case_when(
        label_orientation == "horizontal" ~ vote_panel_top + 0.68 * cabinet_band_height,
        short_label_row == 0L              ~ vote_panel_top + 0.32 * cabinet_band_height,
        TRUE                               ~ vote_panel_top + 0.72 * cabinet_band_height
      )
    )

  # Die beiden unmittelbar aufeinanderfolgenden Bezeichnungen werden für die
  # Darstellung zu einem Label zusammengeführt. Die Kabinettsintervalle selbst
  # bleiben als getrennte Schattierungen in d_cab erhalten.
  d_cab_labels <- d_cab
  if (ctry == "GRC") {
    mitsotakis_names <- c("Mitsotakis Kyr II", "Mitsotakis Kyr III")
    mitsotakis_rows <- d_cab %>%
      filter(cabinet_name %in% mitsotakis_names)

    if (nrow(mitsotakis_rows) >= 2) {
      combined_mitsotakis <- mitsotakis_rows %>%
        arrange(start_date) %>%
        slice(1) %>%
        mutate(
          start_date = min(mitsotakis_rows$start_date, na.rm = TRUE),
          end_date = max(mitsotakis_rows$end_date, na.rm = TRUE),
          duration_days = as.numeric(end_date - start_date),
          label_date = start_date + (end_date - start_date) / 2,
          cabinet_display = "Mitsotakis Kyr II/III",
          label_orientation = "horizontal",
          label_angle = 0,
          cabinet_label_y = vote_panel_top + 0.68 * cabinet_band_height
        )

      d_cab_labels <- d_cab %>%
        filter(!cabinet_name %in% mitsotakis_names) %>%
        bind_rows(combined_mitsotakis) %>%
        arrange(start_date)
    }
  }

  # --------------------------------------------------
  # Plot 1: Vote Shares only
  # --------------------------------------------------
  p1 <- ggplot() +
    geom_vline(
      xintercept = as.numeric(cses_date),
      linetype   = "dashed",
      color      = "black",
      linewidth  = 0.8,
      alpha      = 0.7
    ) +
    annotate(
      "text",
      x        = cses_date,
      y        = Inf,
      label    = "CSES Studie",
      vjust    = 1.4,
      hjust    = -0.1,
      size     = 4.5,           # ← groß
      fontface = "bold",
      color    = "black"
    ) +
    geom_line(
      data = d_elec,
      aes(
        x     = election_date,
        y     = vote_share,
        color = party_name_short,
        group = party_name_short
      ),
      linewidth = 1.2
    ) +
    geom_point(
      data = d_elec,
      aes(
        x     = election_date,
        y     = vote_share,
        color = party_name_short
      ),
      size = 3.0
    ) +
    geom_text_repel(
      data = d_labels,
      aes(
        x     = election_date,
        y     = vote_share,
        label = party_label,
        color = party_name_short
      ),
      direction          = "y",
      hjust              = 0,
      nudge_x            = 100,
      segment.size       = 0.3,
      segment.color      = "grey60",
      box.padding        = 0.3,
      point.padding      = 0.3,
      min.segment.length = 0,
      show.legend        = FALSE,
      size               = 5.0,           # ← groß
      fontface           = "bold",
      xlim               = c(x_data, x_max)
    ) +
    scale_color_manual(values = colors_ctry, guide = "none") +
    scale_x_date(
      limits = c(x_min, x_max),
      breaks = election_breaks,
      labels = date_labels_fn,
      expand = expansion(mult = c(0.01, 0)),
      guide  = guide_axis(n.dodge = 2)
    ) +
    scale_y_continuous(
      labels = function(x) paste0(x, "%"),
      limits = c(0, NA),
      expand = expansion(mult = c(0.02, 0.08))
    ) +
    labs(
      title = paste0(
        "Stimmenanteile — ",
        ctry_label,
        " (Nationale Parlamentswahlen)"
      ),
      subtitle = paste0(
        "Nationale Parlamentswahlen | ",
        "gestrichelte Linie = CSES Studie | ",
        "Ergebnisse nach 2022 aus offiziellen Wahlstatistiken."
      ),
      x = NULL,
      y = "Stimmenanteil (%)"
    ) +
    theme_minimal(base_size = 14) +       # ← Basis
    theme(
      plot.title         = element_text(face = "bold",  size = 16),
      plot.subtitle      = element_text(size = 13, color = "grey40",
                                        lineheight = 1.2),
      axis.title.y       = element_text(size = 14),
      axis.text          = element_text(size = 13),     # ← X + Y Achse
      axis.text.x        = element_text(size = 13,
                                        angle = 45,
                                        hjust = 1),
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_blank(),
      plot.margin        = margin(10, 160, 10, 10)
    )

  # --------------------------------------------------
  # Plot 2: Vote Shares + Cabinets
  # --------------------------------------------------
  p2 <- ggplot() +
    # Cabinet Flächen
    geom_rect(
      data = d_cab,
      aes(
        xmin = start_date,
        xmax = end_date,
        ymin = -Inf,
        ymax = Inf
      ),
      fill  = rep(
        c("#f5f5f5", "#e8e8e8"),
        length.out = nrow(d_cab)
      ),
      alpha = 1
    ) +
    # Trennlinie zwischen Datenbereich und Kabinettsband
    geom_hline(
      yintercept = vote_panel_top,
      linewidth = 0.35,
      color = "grey65"
    ) +
    # Gemeinsamer Repel-Layer: horizontale und vertikale Namen weichen einander
    # aus. Verbindungslinien erhalten die Zuordnung zum Kabinettszeitraum.
    geom_text_repel(
      data = d_cab_labels,
      aes(
        x     = label_date,
        y     = cabinet_label_y,
        label = cabinet_display,
        angle = label_angle
      ),
      direction          = "both",
      xlim               = c(x_min, as.Date("2026-01-01")),
      ylim               = c(vote_panel_top + 0.8, y_upper - 0.8),
      size               = 5.4,
      fontface           = "italic",
      color              = "grey20",
      box.padding        = 0.45,
      point.padding      = 0.15,
      force              = 4,
      force_pull         = 0.8,
      max.time           = 3,
      max.iter           = 20000,
      max.overlaps       = Inf,
      min.segment.length = 0,
      segment.size       = 0.35,
      segment.color      = "grey55",
      segment.alpha      = 0.75,
      seed               = 20260622,
      show.legend        = FALSE
    ) +
    # CSES Linie
    geom_vline(
      xintercept = as.numeric(cses_date),
      linetype   = "dashed",
      color      = "black",
      linewidth  = 1.0,
      alpha      = 0.9
    ) +
    # Vote Share Linien
    geom_line(
      data = d_elec,
      aes(
        x     = election_date,
        y     = vote_share,
        color = party_name_short,
        group = party_name_short
      ),
      linewidth = 1.2
    ) +
    geom_point(
      data = d_elec,
      aes(
        x     = election_date,
        y     = vote_share,
        color = party_name_short
      ),
      size = 3.0
    ) +
    geom_text_repel(
      data = d_labels,
      aes(
        x     = election_date,
        y     = vote_share,
        label = party_label,
        color = party_name_short
      ),
      direction          = "y",
      hjust              = 0,
      nudge_x            = 100,
      segment.size       = 0.3,
      segment.color      = "grey60",
      box.padding        = 0.3,
      point.padding      = 0.3,
      min.segment.length = 0,
      show.legend        = FALSE,
      size               = 6.0,
      fontface           = "bold",
      ylim               = c(0, vote_panel_top - 1),
      xlim               = c(x_data, x_max)
    ) +
    scale_color_manual(values = colors_ctry, guide = "none") +
    scale_x_date(
      limits = c(x_min, x_max),
      breaks = election_breaks,
      labels = date_labels_fn,
      expand = expansion(mult = c(0.01, 0)),
      guide  = guide_axis(n.dodge = 2)
    ) +
    scale_y_continuous(
      labels = function(x) paste0(x, "%"),
      limits = c(0, y_upper),
      breaks = function(x) {
        candidate_breaks <- pretty(c(0, vote_panel_top), n = 6)
        candidate_breaks[candidate_breaks <= vote_panel_top]
      },
      expand = expansion(mult = c(0.02, 0.01))
    ) +
    labs(
      title    = paste0(
        "Stimmenanteile & Kabinettperioden — ", ctry_label
      ),
      subtitle = paste0(
        "Schattierte Flächen = Kabinettperioden | ",
        "kurze Amtszeiten vertikal beschriftet | ",
        "gestrichelte Linie = CSES Studie"
      ),
      x = NULL,
      y = "Stimmenanteil (%)",
      caption = caretaker_caption
    ) +
    theme_minimal(base_size = 17) +
    theme(
      plot.title         = element_text(face = "bold", size = 22),
      plot.subtitle      = element_text(size = 16, color = "grey35",
                                        lineheight = 1.2),
      axis.title.y       = element_text(size = 17),
      axis.text          = element_text(size = 16),
      axis.text.x        = element_text(size = 15,
                                        angle = 45,
                                        hjust = 1),
      plot.caption       = element_text(
        size = 14,
        color = "grey25",
        hjust = 0,
        lineheight = 1.15,
        margin = margin(t = 10)
      ),
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_blank(),
      plot.margin        = margin(10, 160, 10, 10)
    )

  # --------------------------------------------------
  # Speichern
  # --------------------------------------------------
  path1 <- file.path(
    DIR_OUT, ctry,
    sprintf("PARLGOV_%s_voteshares.png", ctry)
  )
  path2 <- file.path(
    DIR_OUT, ctry,
    sprintf("PARLGOV_%s_voteshares_cabinets.png", ctry)
  )

  ggsave(
    path1,
    plot   = p1,
    width  = 14,
    height = 7,
    dpi    = 300,
    bg     = "white"
  )
  cat(sprintf("  ✓ %s\n", basename(path1)))

  ggsave(
    path2,
    plot   = p2,
    width  = 18,
    height = 9,
    dpi    = 360,
    bg     = "white"
  )
  cat(sprintf("  ✓ %s\n", basename(path2)))
}

###############################################################################
## 8) OUTPUTS ERSTELLEN
###############################################################################

if (isTRUE(RUN_PLOTS)) {
  cat("\n============================================================\n")
  cat("Erstelle Plots\n")
  cat("============================================================\n")

  for (ctry in countries) {
    make_plots(ctry)
  }
} else {
  cat("\n============================================================\n")
  cat("Plots werden nicht neu erstellt; bestehende PNGs bleiben unverändert.\n")
  cat("Zum erneuten Erstellen RUN_PLOTS <- TRUE setzen.\n")
  cat("============================================================\n")
}

if (isTRUE(RUN_TABLES)) {
  cat("\n============================================================\n")
  cat("Erstelle Chronologietabellen\n")
  cat("============================================================\n")

  for (ctry in countries) {
    make_election_table(ctry)
  }
}

###############################################################################
## 9) FERTIG
###############################################################################

cat("\n============================================================\n")
cat("Fertig.\n\n")
cat("Outputs:\n")
for (ctry in countries) {
  cat(sprintf(
    "  outputs/parlgov/%s/\n    PARLGOV_%s_chronology_votes_cabinets.csv\n    PARLGOV_%s_elections_cabinets.csv\n",
    ctry, ctry, ctry
  ))
  if (isTRUE(RUN_PLOTS)) {
    cat(sprintf(
      "    PARLGOV_%s_voteshares.png\n    PARLGOV_%s_voteshares_cabinets.png\n",
      ctry, ctry
    ))
  }
}
cat("============================================================\n")
# @ende

# kontext-07  Manifesto-Daten zuordnen ----
# @schritt kontext-07
###############################################################################
## DISS_2026 — 03_A_MARPOR_Merge.R
## MARPOR Merge: Comparative Manifesto Project
## Input:  df_all (CSES5_v3_input_20262301.rds)
##         MPDataset_MPDS2025a.csv
## Output: data/processed/marpor/
##         marpor_merged.rds
##
## ÄNDERUNGEN:
##   - Step 3b: GRC Extra-Parteien direkt aus MARPOR geladen
##     (PASOK standalone + ANEL nicht in CSES kodiert)
##   - Step 4: bind_rows() ergänzt
##   - Step 6: Erweiterte Diagnosetabellen am Ende
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(here)
})

###############################################################################
## 0) PFADE
###############################################################################

PATH_CSES   <- here(
  "data", "processed", "cses5",
  "CSES5_v3_input_20262301.rds"
)
PATH_MARPOR <- here("data", "raw", "CMP", "MPDataset_MPDS2025a.csv")

DIR_OUT <- here(
  "data", "processed", "marpor"
)
dir.create(
  DIR_OUT,
  recursive    = TRUE,
  showWarnings = FALSE
)

###############################################################################
## 1) DATEN LADEN
###############################################################################

df_all <- readRDS(PATH_CSES)
cat("✓ CSES geladen     | N =",
    nrow(df_all), "\n")

marpor <- read_csv(
  PATH_MARPOR,
  show_col_types = FALSE
) %>%
  mutate(party = as.integer(party))

cat("✓ MARPOR geladen   | N =",
    nrow(marpor), "\n")
cat("  Länder:", n_distinct(marpor$countryname), "\n")
cat("  Parteien:", n_distinct(marpor$party), "\n")

###############################################################################
## 2) PARTY IDs EXTRAHIEREN
##    999999 = kein Match (nicht 9999!)
###############################################################################

party_id_map <- df_all %>%
  select(
    election_study_id,
    starts_with("party_marpor")
  ) %>%
  distinct() %>%
  pivot_longer(
    cols      = starts_with("party_marpor"),
    names_to  = "slot",
    values_to = "party"
  ) %>%
  mutate(party = as.integer(party)) %>%
  filter(
    !is.na(party),
    party != 999999L
  ) %>%
  distinct(
    election_study_id,
    slot,
    party
  )

party_ids_clean <- party_id_map %>%
  distinct(party) %>%
  pull(party)

cat(sprintf(
  "\n✓ Unique party IDs (ohne 999999): %d\n",
  length(party_ids_clean)
))

###############################################################################
## 3) VARIABLEN DEFINIEREN
###############################################################################

core_vars <- c(
  # Identifikation
  "country", "countryname",
  "edate", "date",
  "party", "partyname", "partyabbrev",
  "parfam",
  # Wahlergebnis
  "pervote", "voteest",
  "absseat", "totseats",
  # Aggregierte Scores
  "rile",
  "planeco", "markeco",
  "welfare", "intpeace",
  # Qualitätsindikatoren
  "total", "peruncod",
  "progtype", "datasetversion",
  "id_perm",
  # ------------------------------------------
  # DEMOKRATIE & INSTITUTIONEN
  # ------------------------------------------
  "per201",
  "per201_1",
  "per201_2",
  "per202",
  "per202_1",
  "per202_2",
  "per202_3",
  "per202_4",
  "per203",
  "per204",
  "per301",
  "per302",
  "per303",
  "per304",
  "per305",
  "per305_1",
  "per305_2",
  "per305_3",
  "per305_4",
  "per305_5",
  "per305_6",
  # ------------------------------------------
  # WIRTSCHAFT
  # ------------------------------------------
  "per401",
  "per402",
  "per403",
  "per404",
  "per405",
  "per406",
  "per407",
  "per408",
  "per409",
  "per410",
  "per411",
  "per412",
  "per413",
  "per414",
  "per415",
  "per416",
  # ------------------------------------------
  # WOHLFAHRT & GESELLSCHAFT
  # ------------------------------------------
  "per501",
  "per502",
  "per503",
  "per504",
  "per505",
  "per506",
  "per507",
  # ------------------------------------------
  # GESELLSCHAFT & WERTE
  # ------------------------------------------
  "per601",
  "per601_1",
  "per601_2",
  "per602",
  "per602_1",
  "per602_2",
  "per603",
  "per604",
  "per605",
  "per605_1",
  "per605_2",
  "per606",
  "per606_1",
  "per606_2",
  "per607",
  "per607_1",
  "per607_2",
  "per607_3",
  "per608",
  "per608_1",
  "per608_2",
  "per608_3",
  # ------------------------------------------
  # SOZIALE GRUPPEN
  # ------------------------------------------
  "per701",
  "per702",
  "per703",
  "per703_1",
  "per703_2",
  "per704",
  "per705",
  "per706"
)

# Nur vorhandene Variablen auswählen
core_vars_exist <- intersect(core_vars, names(marpor))
cat(sprintf(
  "\n✓ Kernvariablen: %d/%d verfügbar\n",
  length(core_vars_exist),
  length(core_vars)
))

missing_vars <- setdiff(core_vars, names(marpor))
if (length(missing_vars) > 0) {
  cat("⚠ Nicht im Datensatz:\n")
  cat(" ", paste(missing_vars, collapse = ", "), "\n")
}

###############################################################################
## 3a) MARPOR FILTERN — via CSES Party IDs
###############################################################################

marpor_filtered <- marpor %>%
  filter(party %in% party_ids_clean) %>%
  select(all_of(core_vars_exist)) %>%
  mutate(
    election_year = as.integer(floor(date / 100)),
    seat_share    = round(100 * absseat / totseats, 2),
    edate         = as.Date(edate, format = "%d/%m/%Y")
  ) %>%
  arrange(party, date)

cat(sprintf(
  "✓ MARPOR gefiltert (CSES) | N = %d\n",
  nrow(marpor_filtered)
))
cat(sprintf(
  "  Parteien: %d\n",
  n_distinct(marpor_filtered$party)
))

###############################################################################
## 3b) GRC EXTRA — Parteien direkt aus MARPOR laden
##
## PASOK standalone und ANEL sind nicht in CSES kodiert und fallen
## deshalb durch den party_ids_clean Filter in Step 3a.
## Wir laden sie hier direkt aus dem MARPOR-Rohdatensatz.
##
## GRC_PARTIES_EXTRA:
##   PASOK  — Panhellenische Sozialistische Bewegung (vor KINAL-Umbenennung)
##   ANEL   — Unabhängige Griechen (Koalitionspartner SYRIZA 2015-2019)
###############################################################################

GRC_PARTIES_EXTRA <- c("PASOK", "ANEL")

marpor_grc_extra <- marpor %>%
  filter(
    countryname == "Greece",
    partyabbrev %in% GRC_PARTIES_EXTRA,
    as.integer(floor(date / 100)) >= 2000,
    as.integer(floor(date / 100)) <= 2025
  ) %>%
  select(all_of(core_vars_exist)) %>%
  mutate(
    election_year     = as.integer(floor(date / 100)),
    seat_share        = round(100 * absseat / totseats, 2),
    edate             = as.Date(edate, format = "%d/%m/%Y"),
    election_study_id = "GRC_2019",
    slot              = NA_character_
  ) %>%
  arrange(party, date)

cat(sprintf(
  "\n✓ GRC Extra-Parteien geladen | N = %d\n",
  nrow(marpor_grc_extra)
))

if (nrow(marpor_grc_extra) > 0) {
  cat("  Gefunden:", paste(
    unique(marpor_grc_extra$partyabbrev),
    collapse = ", "
  ), "\n")
} else {
  cat("  ⚠ Keine Extra-Parteien gefunden!\n")
  cat("    Prüfe ob 'PASOK' und 'ANEL' in marpor$partyabbrev existieren:\n")
  marpor %>%
    filter(countryname == "Greece") %>%
    distinct(partyabbrev, partyname) %>%
    arrange(partyabbrev) %>%
    as.data.frame() %>%
    print()
}

cat("\nJahresabdeckung GRC Extra:\n")
marpor_grc_extra %>%
  distinct(partyabbrev, partyname, edate, pervote) %>%
  arrange(partyabbrev, edate) %>%
  as.data.frame() %>%
  print()

###############################################################################
## 4) SLOT-INFO + ELECTION_STUDY_ID JOINEN + GRC EXTRA ZUSAMMENFÜHREN
###############################################################################

marpor_merged <- marpor_filtered %>%
  left_join(
    party_id_map %>%
      select(party, election_study_id, slot) %>%
      distinct(party, election_study_id, .keep_all = TRUE), # ← fix
    by        = "party",
    relationship = "many-to-many"   # ← warning unterdrücken
  ) %>%
  bind_rows(marpor_grc_extra) %>%
  arrange(election_study_id, party, date)

cat(sprintf(
  "\n✓ Merger abgeschlossen | N = %d\n",
  nrow(marpor_merged)
))

###############################################################################
## 5) ÜBERBLICK
###############################################################################

cat("\n============================================================\n")
cat("Überblick je Studie:\n\n")

marpor_merged %>%
  group_by(election_study_id) %>%
  summarise(
    n_parteien = n_distinct(party),
    n_wahlen   = n_distinct(date),
    year_min   = min(election_year, na.rm = TRUE),
    year_max   = max(election_year, na.rm = TRUE),
    rile_mean  = round(mean(rile, na.rm = TRUE), 2),
    .groups    = "drop"
  ) %>%
  print()

cat("\nParteien ohne MARPOR Match:\n")
no_match <- setdiff(
  party_ids_clean,
  unique(marpor_filtered$party)
)
if (length(no_match) == 0) {
  cat("  Keine ✓\n")
} else {
  cat(sprintf(
    "  %d Parteien ohne Match: %s\n",
    length(no_match),
    paste(no_match, collapse = ", ")
  ))
}

###############################################################################
## 6) SPEICHERN
###############################################################################

path_out <- file.path(DIR_OUT, "marpor_merged.rds")
saveRDS(marpor_merged, path_out)

write_csv(
  marpor_merged,
  file.path(DIR_OUT, "marpor_merged.csv")
)

cat("\n✓ Gespeichert:\n")
cat(sprintf("  %s\n", path_out))
cat(sprintf("  %s\n", file.path(DIR_OUT, "marpor_merged.csv")))

###############################################################################
## 7) DIAGNOSE
###############################################################################

cat("\n============================================================\n")
cat("DIAGNOSE\n")
cat("============================================================\n")

# --- 7a) Alle Parteien je Studie ---
cat("\nAlle Parteien je Studie (AUT/DEU/GRC):\n\n")
marpor_merged %>%
  filter(
    election_study_id %in% c("AUT_2017", "DEU_2021", "GRC_2019")
  ) %>%
  distinct(election_study_id, party, partyabbrev, partyname) %>%
  arrange(election_study_id, party) %>%
  as.data.frame() %>%
  print()

# --- 7b) GRC vollständig ---
cat("\n------------------------------------------------------------\n")
cat("GRC: Alle Parteicodes + Wahljahre (nach Merge)\n\n")
marpor_merged %>%
  filter(countryname == "Greece") %>%
  distinct(partyabbrev, partyname, edate) %>%
  arrange(partyabbrev, edate) %>%
  as.data.frame() %>%
  print()

# --- 7c) PASOK + ANEL Detailcheck ---
cat("\n------------------------------------------------------------\n")
cat("GRC Extra: PASOK + ANEL Detailcheck\n\n")

pasok_anel <- marpor_merged %>%
  filter(
    countryname == "Greece",
    partyabbrev %in% c("PASOK", "ANEL")
  ) %>%
  select(
    partyabbrev, partyname, edate,
    election_year, pervote, seat_share,
    election_study_id
  ) %>%
  arrange(partyabbrev, edate)

if (nrow(pasok_anel) > 0) {
  cat("✓ PASOK und/oder ANEL gefunden:\n\n")
  pasok_anel %>%
    as.data.frame() %>%
    print()
} else {
  cat("⚠ PASOK und ANEL NICHT im Datensatz!\n")
  cat("  Mögliche Ursache: partyabbrev-Codes in MARPOR-Rohdatei\n")
  cat("  abweichend. Prüfe:\n\n")
  marpor %>%
    filter(countryname == "Greece") %>%
    distinct(partyabbrev, partyname) %>%
    arrange(partyabbrev) %>%
    as.data.frame() %>%
    print()
}

# --- 7d) Fehlende Variablen ---
cat("\n------------------------------------------------------------\n")
cat("Fehlende Kernvariablen:\n")
if (length(missing_vars) == 0) {
  cat("  Alle Kernvariablen vorhanden ✓\n")
} else {
  cat(paste0("  ", missing_vars, collapse = "\n"), "\n")
}

# --- 7e) NA-Übersicht für GRC per-Variablen ---
cat("\n------------------------------------------------------------\n")
cat("NA-Anteil relevanter Variablen für GRC:\n\n")

per_vars_check <- c(
  "per202", "per303", "per601", "per605",
  "per608", "per504", "per505", "rile"
)

marpor_merged %>%
  filter(countryname == "Greece") %>%
  select(partyabbrev, all_of(
    intersect(per_vars_check, names(marpor_merged))
  )) %>%
  group_by(partyabbrev) %>%
  summarise(
    across(
      everything(),
      ~ paste0(sum(is.na(.)), "/", n())
    ),
    .groups = "drop"
  ) %>%
  as.data.frame() %>%
  print()

cat("\n============================================================\n")
cat("Fertig.\n")
cat("============================================================\n")
# @ende

# kontext-08  Programmschwerpunkte und Links-Rechts-Indizes ----
# @schritt kontext-08
source(if (file.exists("analysis/_activate_manuscript_exports.R")) "analysis/_activate_manuscript_exports.R" else "_activate_manuscript_exports.R")

###############################################################################
## DISS_2026 — 03_B_MARPOR_Analysis.R
## MARPOR Analyse: Themenbetonung im Zeitverlauf
## Input:  marpor_merged.rds
## Output: outputs/marpor/{AUT,DEU,GRC}/
##           raw/   <- Rohwert Plots
##           index/ <- Index Plots
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(ggrepel)
  library(here)
  library(patchwork)
})

###############################################################################
## 0) PFADE
###############################################################################

PATH_MARPOR <- here(
  "data", "processed", "marpor",
  "marpor_merged.rds"
)

DIR_OUT <- here("outputs", "marpor")

countries <- c("AUT", "DEU", "GRC")

country_labels <- c(
  AUT = "Österreich",
  DEU = "Deutschland",
  GRC = "Griechenland"
)

country_fullnames <- c(
  AUT = "Austria",
  DEU = "Germany",
  GRC = "Greece"
)

cses_dates <- c(
  AUT = as.Date("2017-10-15"),
  DEU = as.Date("2021-09-26"),
  GRC = as.Date("2019-07-07")
)

# Gemeinsame Ausgabegroessen fuer alle in Kapitel 04 verwendeten MARPOR-Plots.
MARPOR_EXPORT_WIDTH_CM        <- 15.5
MARPOR_EXPORT_HEIGHT_SINGLE_CM <- 9.8
MARPOR_EXPORT_HEIGHT_2X2_CM    <- 11.0
MARPOR_EXPORT_DPI              <- 600

for (ctry in countries) {
  dir.create(
    file.path(DIR_OUT, ctry, "raw"),
    recursive    = TRUE,
    showWarnings = FALSE
  )
  dir.create(
    file.path(DIR_OUT, ctry, "index"),
    recursive    = TRUE,
    showWarnings = FALSE
  )
}
cat("✓ Ordnerstruktur erstellt\n")
cat("DIR_OUT:", DIR_OUT, "\n")

###############################################################################
## 1) DATEN LADEN
###############################################################################

df_raw <- readRDS(PATH_MARPOR) %>%
  filter(
    election_study_id %in%
      c("AUT_2017", "DEU_2021", "GRC_2019"),
    election_year >= 2000,
    election_year <= 2025
  )

cat("✓ MARPOR geladen | N =",
    nrow(df_raw), "\n")

###############################################################################
## 2) PARTY HARMONISIERUNG
###############################################################################

party_harmonize <- c(
  # AUSTRIA
  "GRÜNE"       = "Die Grünen",
  "PILZ"        = "Liste Pilz",
  "SPÖ"         = "SPÖ",
  "FPÖ"         = "FPÖ",
  "NEOS"        = "NEOS",
  "ÖVP"         = "ÖVP",

  # GERMANY
  "90/Greens"   = "B90/Grüne",
  "LINKE"       = "Die Linke",
  "SPD"         = "SPD",
  "FDP"         = "FDP",
  "CDU/CSU"     = "CDU/CSU",
  "AfD"         = "AfD",
  "FW"          = "Freie Wähler",

  # GREECE
  "PASOK"       = "PASOK",
  "KINAL"       = "KINAL",
  "PASOK-KINAL" = "PASOK/KINAL",
  "ANEL"        = "ANEL",
  "AE"          = "ANEL",
  "SYRIZA-EKN"  = "SYRIZA",
  "SYRIZA"      = "SYRIZA",
  "KKE"         = "KKE",
  "MeRA25"      = "MeRA25",
  "ND"          = "ND",
  "EL"          = "Greek Solution",
  "XA"          = "Golden Dawn"
)

df <- df_raw %>%
  mutate(
    party_harm = recode(
      partyabbrev,
      !!!party_harmonize,
      .default = partyabbrev
    )
  )

cat("\nHarmonisierung:\n")
df %>%
  distinct(partyabbrev, party_harm) %>%
  arrange(party_harm) %>%
  as.data.frame() %>%
  print()

###############################################################################
## 2B) PARTEIEN AUSSCHLIESSEN
###############################################################################

parties_exclude <- c("EK")

df <- df %>%
  filter(
    !partyabbrev %in% parties_exclude,
    !party_harm  %in% parties_exclude
  )

cat(sprintf(
  "✓ Parteien ausgeschlossen: %s\n",
  paste(parties_exclude, collapse = ", ")
))

###############################################################################
## 3) PARTEIFARBEN
###############################################################################

party_colors <- c(
  # AUSTRIA
  "Die Grünen"        = "#88B626",
  "Liste Pilz"        = "#71B244",
  "SPÖ"               = "#E3000F",
  "FPÖ"               = "#0056A2",
  "NEOS"              = "#E84188",
  "ÖVP"               = "#62C3D0",

  # GERMANY
  "CDU/CSU"           = "#000000",
  "SPD"               = "#E3000F",
  "AfD"               = "#009EE0",
  "Die Linke"         = "#BE3075",
  "FDP"               = "#FFED00",
  "B90/Grüne"         = "#64A12D",
  "Freie Wähler"      = "#FF6600",

  # GREECE
  "ND"                = "#1E3A8A",
  "SYRIZA"            = "#EE2020",
  "PASOK"             = "#005C2E",
  "KINAL"             = "#00A651",
  "PASOK/KINAL"       = "#4DC480",
  "KKE"               = "#8B0000",
  "Greek Solution"    = "#6B9FD4",
  "Golden Dawn"       = "#2F2F2F",
  "MeRA25"            = "#00A86B",
  "ANEL"              = "#4169E1",
  "To Potami"         = "#003087",
  "Popular Unity"     = "#7B0000"
)

###############################################################################
## 4) VARIABLENLABELS — AUT/DEU auf Deutsch, GRC unverändert
###############################################################################

var_labels <- c(
  "per202"   = "Demokratie: Positiv",
  "per202_1" = "Demokratie Allgemein: Positiv",
  "per202_2" = "Demokratie Allgemein: Negativ",
  "per203"   = "Konstitutionalismus: Positiv",
  "per303"   = "Regierungs- & Verwaltungseffizienz",
  "per304"   = "Politische Korruption",
  "per305"   = "Politische Autorität",
  "per501"   = "Umweltschutz",
  "per503"   = "Gleichheit: Positiv",
  "per504"   = "Wohlfahrtsstaat: Ausbau",
  "per505"   = "Wohlfahrtsstaat: Einschränkung",
  "per601"   = "Nationale Lebensweise: Positiv",
  "per602"   = "Nationale Lebensweise: Negativ",
  "per603"   = "Traditionelle Moral: Positiv",
  "per604"   = "Traditionelle Moral: Negativ",
  "per605"   = "Law & Order: Positiv",
  "per606"   = "Bürgergesinnung: Positiv",
  "per607"   = "Multikulturalismus: Positiv",
  "per608"   = "Multikulturalismus: Negativ",
  "per701"   = "Arbeitnehmergruppen: Positiv",
  "per702"   = "Arbeitnehmergruppen: Negativ",
  "per703"   = "Landwirtschaft: Positiv",
  "per704"   = "Mittelschicht",
  "per705"   = "Benachteiligte Minderheiten",
  "per706"   = "Nicht-wirtschaftliche demografische Gruppen",
  "per201_1" = "Freiheit",
  "per201_2" = "Menschenrechte",
  "rile"     = "Links-Rechts Position (RILE)"
)

###############################################################################
## 5) INDEX DEFINITIONEN
###############################################################################

index_definitions <- list(
  pragmatic_democracy = list(
    vars      = c("+per203", "+per303", "+per305"),
    label     = "Pragmatische Demokratiedimension",
    normalize = FALSE
  ),
  exclusionist_democracy = list(
    vars      = c("+per202_1", "+per601", "+per608"),
    label     = "Exklusionistische Demokratiedimension",
    normalize = FALSE
  ),
  populist_democracy = list(
    vars      = c("+per603", "+per705", "+per304"),
    label     = "Populistische Demokratiedimension",
    normalize = FALSE
  )
)

###############################################################################
## 6) INDIZES BERECHNEN
###############################################################################

compute_indices <- function(df, index_defs) {
  result <- df
  for (idx_name in names(index_defs)) {
    idx      <- index_defs[[idx_name]]
    vars     <- idx$vars
    signs    <- ifelse(str_starts(vars, "\\+"), 1, -1)
    varnames <- str_remove(vars, "^[+-]")

    missing_v <- setdiff(varnames, names(df))
    if (length(missing_v) > 0) {
      warning(sprintf(
        "Index '%s': fehlende Vars: %s",
        idx_name, paste(missing_v, collapse = ", ")
      ))
      keep_idx <- !varnames %in% missing_v
      varnames <- varnames[keep_idx]
      signs    <- signs[keep_idx]
    }
    if (length(varnames) == 0) {
      result[[idx_name]] <- NA_real_
      next
    }

    mat        <- as.matrix(df[, varnames, drop = FALSE])
    mat[is.na(mat)] <- 0
    signed_mat <- sweep(mat, 2, signs, `*`)
    raw_score  <- rowSums(signed_mat, na.rm = TRUE)

    s_min <- min(raw_score, na.rm = TRUE)
    s_max <- max(raw_score, na.rm = TRUE)

    if (s_max == s_min) {
      normalized <- rep(0, length(raw_score))
    } else {
      normalized <- raw_score
      pos_mask   <- raw_score >= 0
      neg_mask   <- raw_score < 0
      if (any(pos_mask, na.rm = TRUE) && s_max > 0) {
        normalized[pos_mask] <- (raw_score[pos_mask] / s_max) * 100
      }
      if (any(neg_mask, na.rm = TRUE) && s_min < 0) {
        normalized[neg_mask] <- (raw_score[neg_mask] / abs(s_min)) * 100
      }
    }
    result[[idx_name]] <- normalized
  }
  result
}

df <- compute_indices(df, index_definitions)
cat("✓ Indizes berechnet + normalisiert [-100, +100]\n")

###############################################################################
## 7) CAPTION HELPER
###############################################################################

make_index_caption <- function(idx_def, varlabels) {
  vars      <- idx_def$vars
  signs     <- ifelse(str_starts(vars, "\\+"), "+", "-")
  varnames  <- str_remove(vars, "^[+-]")
  labels    <- ifelse(varnames %in% names(varlabels),
                      varlabels[varnames], varnames)
  has_mixed <- any(signs == "+") && any(signs == "-")
  components <- if (has_mixed) {
    paste0("(", signs, ") ", labels)
  } else {
    labels
  }
  paste0("Indexkomponenten: ",
         paste(components, collapse = " | "))
}

###############################################################################
## 8) HILFSFUNKTIONEN
###############################################################################

month_abbreviations_de <- c(
  "Jan", "Feb", "Mär", "Apr", "Mai", "Jun",
  "Jul", "Aug", "Sep", "Okt", "Nov", "Dez"
)

format_election_date_de <- function(x) {
  x <- as.Date(x, origin = "1970-01-01")
  paste0(
    month_abbreviations_de[lubridate::month(x)],
    "\n",
    lubridate::year(x)
  )
}

make_date_axis <- function(dates) {
  breaks    <- sort(unique(dates))
  years     <- year(breaks)
  labels_fn <- if (any(duplicated(years))) {
    format_election_date_de
  } else {
    function(x) format(x, "%Y")
  }
  list(breaks = breaks, labels_fn = labels_fn)
}

make_labels <- function(d, date_var, value_var, party_var) {
  d %>%
    group_by(.data[[party_var]]) %>%
    filter(.data[[date_var]] == max(.data[[date_var]])) %>%
    ungroup() %>%
    distinct(
      .data[[party_var]],
      .data[[date_var]],
      .data[[value_var]],
      .keep_all = TRUE
    )
}

get_colors <- function(parties, color_map) {
  cols    <- color_map[parties]
  missing <- is.na(cols)
  if (any(missing)) {
    cols[missing] <- scales::hue_pal()(sum(missing))
    cat(sprintf(
      "  ⚠ Fallback-Farben für: %s\n",
      paste(parties[missing], collapse = ", ")
    ))
  }
  cols
}

marpor_raw_caption <- function(var) {
  if (identical(var, "rile")) {
    return(diss_wrap_caption(c(
      paste0(
        "Lesehilfe: Positive RILE-Werte kennzeichnen eine eher rechte, ",
        "negative Werte eine eher linke programmatische Position."
      ),
      "Die gestrichelte Linie markiert den untersuchten Wahlkontext."
    )))
  }
  diss_wrap_caption(c(
    paste0(
      "Lesehilfe: Die Linien zeigen den Anteil der Manifestosätze, die der ",
      "jeweiligen Kategorie zugeordnet wurden."
    ),
    "Die gestrichelte Linie markiert den untersuchten Wahlkontext."
  ))
}

marpor_four_panel_caption <- diss_wrap_caption(c(
  paste0(
    "Lesehilfe: Die Linien zeigen den Anteil der Manifestosätze, die der ",
    "jeweiligen Kategorie zugeordnet wurden."
  ),
  "Die gestrichelte Linie markiert den untersuchten Wahlkontext."
))

###############################################################################
## 8B) PANEL-PLOT FUNKTION
##     Identisch zum Original — nur scale_y_continuous nutzt row_ylim
##     (nötig damit DEU per503 bis 25% geht)
###############################################################################

plot_raw_panel <- function(df, ctry, var, var_label, cses_date,
                           colors, show_x = TRUE, show_y = TRUE,
                           x_max    = as.Date("2029-12-31"),
                           row_ylim = c(0, 15)) {

  fullname <- country_fullnames[ctry]

  d <- df %>%
    filter(
      countryname == fullname,
      !is.na(.data[[var]])
    )

  if (nrow(d) == 0) return(NULL)

  parties <- unique(d$party_harm)
  cols    <- get_colors(parties, colors)
  ax      <- make_date_axis(d$edate)
  d_lbl   <- make_labels(d, "edate", var, "party_harm")

  d_lbl <- d_lbl %>% mutate(lbl_y = .data[[var]])

  if (var == "per505") {
    d_lbl <- d_lbl %>%
      arrange(.data[[var]]) %>%
      mutate(
        lbl_y = .data[[var]] + scales::rescale(
          row_number(), to = c(-0.35, 0.35)
        )
      ) %>%
      mutate(
        lbl_y = case_when(
          party_harm %in% c("SPÖ", "Die Grünen") ~ lbl_y + 0.45,
          TRUE ~ lbl_y
        )
      )
  } else {
    d_lbl <- d_lbl %>%
      arrange(desc(.data[[var]])) %>%
      mutate(
        lbl_y = .data[[var]] + scales::rescale(
          row_number(), to = c(0.25, -0.25)
        )
      )
  }

  d_lbl <- d_lbl %>%
    mutate(
      lbl_y = pmin(pmax(lbl_y, row_ylim[1] + 0.2),
                   row_ylim[2] - 0.2)
    )

  # Griechenland weist in mehreren Panels viele Parteien mit sehr aehnlichen
  # Endwerten auf. Gleichmaessige Zielpositionen garantieren lesbare Labels;
  # Verbindungslinien erhalten die eindeutige Zuordnung zum Datenpunkt.
  if (ctry == "GRC") {
    d_lbl <- d_lbl %>%
      arrange(desc(.data[[var]]), party_harm) %>%
      mutate(
        lbl_y = seq(
          row_ylim[2] - 0.55,
          row_ylim[1] + 0.55,
          length.out = dplyr::n()
        ),
        label_x = as.Date("2024-01-01")
      )
  }

  label_geometry <- if (ctry == "GRC") {
    list(
      geom_segment(
        data = d_lbl,
        aes(
          x = edate,
          xend = label_x,
          y = .data[[var]],
          yend = lbl_y
        ),
        inherit.aes = FALSE,
        linewidth = 0.22,
        color = "grey65"
      ),
      geom_text(
        data = d_lbl,
        aes(
          x = label_x,
          y = lbl_y,
          label = party_harm,
          color = party_harm
        ),
        inherit.aes = FALSE,
        hjust = 0,
        size = 1.75,
        lineheight = 0.9,
        show.legend = FALSE
      )
    )
  } else {
    list(
      geom_text_repel(
        data = d_lbl,
        aes(
          x = edate,
          y = lbl_y,
          label = party_harm,
          color = party_harm
        ),
        direction          = "y",
        hjust              = 0,
        nudge_x            = 45,
        segment.size       = 0.22,
        segment.color      = "grey65",
        box.padding        = 0.10,
        point.padding      = 0.06,
        min.segment.length = 0,
        max.overlaps       = Inf,
        force              = 0.55,
        force_pull         = 0.12,
        show.legend        = FALSE,
        size               = 1.75,
        fontface           = "plain",
        lineheight         = 0.9,
        seed               = 123,
        xlim               = c(as.Date("2025-12-31"), x_max)
      )
    )
  }

  p <- ggplot() +
    geom_vline(
      xintercept = as.numeric(cses_date),
      linetype   = "dashed",
      color      = "black",
      linewidth  = 0.75,
      alpha      = 0.5
    ) +
    geom_line(
      data = d,
      aes(
        x     = edate,
        y     = .data[[var]],
        color = party_harm,
        group = party_harm
      ),
      linewidth = 0.75
    ) +
    geom_point(
      data = d,
      aes(
        x     = edate,
        y     = .data[[var]],
        color = party_harm
      ),
      size = 1.0
    ) +
    label_geometry +
    scale_color_manual(values = cols, guide = "none") +
    scale_x_date(
      limits = c(as.Date("2000-01-01"), x_max),
      breaks = ax$breaks,
      labels = ax$labels_fn,
      expand = expansion(mult = c(0.01, 0)),
      guide  = guide_axis(n.dodge = 2)
    ) +
    scale_y_continuous(
      limits = row_ylim,                                  # ← dynamisch
      breaks = seq(row_ylim[1], row_ylim[2], by = 5),    # ← dynamisch
      labels = function(x) paste0(x, "%")
    ) +
    labs(
      title = var_label,
      x     = if (show_x) NULL else "",
      y     = if (show_y) "% Manifesto-Sätze" else ""
    ) +
    theme_minimal(base_size = 9) +
    theme(
      plot.title         = element_text(face = "plain", size = 10.5),
      axis.title.y       = element_text(size = 9.5),
      axis.text          = element_text(size = 8.5),
      axis.text.x        = element_text(angle = 45, hjust = 1, size = 8.5),
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_blank(),
      plot.margin        = margin(5, 16, 5, 5)
    )

  if (!show_x) {
    p <- p + theme(
      axis.text.x  = element_blank(),
      axis.ticks.x = element_blank()
    )
  }

  if (!show_y) {
    p <- p + theme(
      axis.text.y  = element_blank(),
      axis.ticks.y = element_blank(),
      axis.title.y = element_blank()
    )
  }

  p
}

###############################################################################
## 8C) 2x2 VIERERPLOT — AUT
###############################################################################

make_four_panel_raw_aut <- function(df, cses_date, colors,
                                    x_max = as.Date("2029-12-31")) {
  ctry     <- "AUT"
  row_ylim <- c(0, 15)

  p11 <- plot_raw_panel(
    df, ctry, "per601", "Nationale Lebensweise: Positiv",
    cses_date, colors, show_x = FALSE, show_y = TRUE,
    x_max = x_max, row_ylim = row_ylim
  )
  p12 <- plot_raw_panel(
    df, ctry, "per608", "Multikulturalismus: Negativ",
    cses_date, colors, show_x = FALSE, show_y = FALSE,
    x_max = x_max, row_ylim = row_ylim
  )
  p21 <- plot_raw_panel(
    df, ctry, "per605", "Law & Order: Positiv",
    cses_date, colors, show_x = TRUE, show_y = TRUE,
    x_max = x_max, row_ylim = row_ylim
  )
  p22 <- plot_raw_panel(
    df, ctry, "per505", "Wohlfahrtsstaat: Einschränkung",
    cses_date, colors, show_x = TRUE, show_y = FALSE,
    x_max = x_max, row_ylim = row_ylim
  )

  ((p11 | p12) / (p21 | p22)) +
    plot_annotation(
      subtitle = paste0(
        "Gestrichelte Linie = Ziel Wahlkontext\n",
        "Y-Achsen: % codierter Manifesto Sätze"
      ),
      caption = marpor_four_panel_caption,
      theme = theme(
        plot.subtitle = element_text(
          size = 9.5, color = "grey35",
          hjust = 0, lineheight = 1.2
        ),
        plot.caption = element_text(
          hjust = 0, color = "grey35", lineheight = 1.15,
          margin = margin(t = 8)
        )
      )
    )
}

###############################################################################
## 8D) 2x2 VIERERPLOT — DEU
###############################################################################

make_four_panel_raw_deu <- function(df, cses_date, colors,
                                    x_max = as.Date("2029-12-31")) {
  ctry <- "DEU"

  p11 <- plot_raw_panel(
    df, ctry, "per303", "Regierungs- & Verwaltungseffizienz",
    cses_date, colors, show_x = FALSE, show_y = TRUE,
    x_max = x_max, row_ylim = c(0, 15)
  )
  p12 <- plot_raw_panel(
    df, ctry, "per201_1", "Freiheit",         # ← war Umweltschutz
    cses_date, colors, show_x = FALSE, show_y = FALSE,
    x_max = x_max, row_ylim = c(0, 15)
  )
  p21 <- plot_raw_panel(
    df, ctry, "per503", "Gleichheit: Positiv",
    cses_date, colors, show_x = TRUE, show_y = TRUE,
    x_max = x_max, row_ylim = c(0, 25)
  )
  p22 <- plot_raw_panel(
    df, ctry, "per501", "Umweltschutz",       # ← war Freiheit
    cses_date, colors, show_x = TRUE, show_y = FALSE,
    x_max = x_max, row_ylim = c(0, 15)
  )

  ((p11 | p12) / (p21 | p22)) +
    plot_annotation(
      subtitle = paste0(
        "Gestrichelte Linie = Ziel Wahlkontext\n",
        "Y-Achsen: % codierter Manifesto Sätze"
      ),
      caption = marpor_four_panel_caption,
      theme = theme(
        plot.subtitle = element_text(
          size = 9.5, color = "grey35",
          hjust = 0, lineheight = 1.2
        ),
        plot.caption = element_text(
          hjust = 0, color = "grey35", lineheight = 1.15,
          margin = margin(t = 8)
        )
      )
    )
}

###############################################################################
## 8E) 2x2 VIERERPLOT — GRC
###############################################################################

make_four_panel_raw_grc <- function(df, cses_date, colors,
                                    x_max = as.Date("2029-12-31")) {
  ctry     <- "GRC"
  row_ylim <- c(0, 15)

  p11 <- plot_raw_panel(
    df, ctry, "per202", "Demokratie: Positiv",              # ← war English
    cses_date, colors, show_x = FALSE, show_y = TRUE,
    x_max = x_max, row_ylim = row_ylim
  )
  p12 <- plot_raw_panel(
    df, ctry, "per303", "Regierungs- & Verwaltungseffizienz", # ← war English
    cses_date, colors, show_x = FALSE, show_y = FALSE,
    x_max = x_max, row_ylim = row_ylim
  )
  p21 <- plot_raw_panel(
    df, ctry, "per605", "Law & Order: Positiv",             # ← bleibt
    cses_date, colors, show_x = TRUE, show_y = TRUE,
    x_max = x_max, row_ylim = row_ylim
  )
  p22 <- plot_raw_panel(
    df, ctry, "per608", "Multikulturalismus: Negativ",      # ← bereits korrekt
    cses_date, colors, show_x = TRUE, show_y = FALSE,
    x_max = x_max, row_ylim = row_ylim
  )

  ((p11 | p12) / (p21 | p22)) +
    plot_annotation(
      subtitle = paste0(
        "Gestrichelte Linie = Ziel Wahlkontext\n",
        "Y-Achsen: % codierter Manifesto Sätze"
      ),
      caption = marpor_four_panel_caption,
      theme = theme(
        plot.subtitle = element_text(
          size = 9.5, color = "grey35",
          hjust = 0, lineheight = 1.2
        ),
        plot.caption = element_text(
          hjust = 0, color = "grey35", lineheight = 1.15,
          margin = margin(t = 8)
        )
      )
    )
}

###############################################################################
## 9) PLOT FUNKTION: ROHWERT — UNVERÄNDERT zum Original
###############################################################################

plot_raw <- function(df, ctry, var, var_label, cses_date, colors,
                     x_max = as.Date("2029-12-31")) {

  fullname <- country_fullnames[ctry]

  d <- df %>%
    filter(
      countryname == fullname,
      !is.na(.data[[var]])
    )

  if (nrow(d) == 0) return(NULL)

  parties <- unique(d$party_harm)
  cols    <- get_colors(parties, colors)
  ax      <- make_date_axis(d$edate)
  d_lbl   <- make_labels(d, "edate", var, "party_harm")

  if (var == "rile") {
    y_limits <- c(-75, 75)
    y_breaks <- c(-75, -50, -25, 0, 25, 50, 75)
    y_labels <- function(x) paste0(x, "%")
    d_lbl <- d_lbl %>%
      arrange(desc(.data[[var]])) %>%
      mutate(
        lbl_y = .data[[var]] + scales::rescale(
          row_number(), to = c(3.0, -3.0)
        ),
        lbl_y = pmin(pmax(lbl_y, -74), 74)
      )
  } else {
    y_limits <- c(0, 15)
    y_breaks <- c(0, 5, 10, 15)
    y_labels <- function(x) paste0(x, "%")
    d_lbl <- d_lbl %>%
      arrange(desc(.data[[var]])) %>%
      mutate(
        lbl_y = .data[[var]] + scales::rescale(
          row_number(), to = c(0.25, -0.25)
        ),
        lbl_y = pmin(pmax(lbl_y, 0.2), 14.8)
      )
  }

  ggplot() +
    geom_vline(
      xintercept = as.numeric(cses_date),
      linetype   = "dashed",
      color      = "black",
      linewidth  = 0.75,
      alpha      = 0.5
    ) +
    annotate(
      "text",
      x        = cses_date,
      y        = Inf,
      label    = "Ziel Wahlkontext",
      vjust    = 1.2,
      hjust    = -0.05,
      size     = 3.0,
      fontface = "plain",
      color    = "black"
    ) +
    geom_line(
      data = d,
      aes(
        x     = edate,
        y     = .data[[var]],
        color = party_harm,
        group = party_harm
      ),
      linewidth = 0.75
    ) +
    geom_point(
      data = d,
      aes(
        x     = edate,
        y     = .data[[var]],
        color = party_harm
      ),
      size = 1.0
    ) +
    geom_text_repel(
      data = d_lbl,
      aes(
        x     = edate,
        y     = lbl_y,
        label = party_harm,
        color = party_harm
      ),
      direction          = "y",
      hjust              = 0,
      nudge_x            = 45,
      segment.size       = 0.22,
      segment.color      = "grey65",
      box.padding        = 0.10,
      point.padding      = 0.06,
      min.segment.length = 0,
      max.overlaps       = Inf,
      force              = 0.55,
      force_pull         = 0.12,
      show.legend        = FALSE,
      size               = 1.75,
      fontface           = "plain",
      lineheight         = 0.9,
      seed               = 123,
      xlim               = c(as.Date("2025-12-31"), x_max)
    ) +
    scale_color_manual(values = cols, guide = "none") +
    scale_x_date(
      limits  = c(as.Date("2000-01-01"), x_max),
      breaks  = ax$breaks,
      labels  = ax$labels_fn,
      expand  = expansion(mult = c(0.01, 0)),
      guide   = guide_axis(n.dodge = 2)
    ) +
    scale_y_continuous(
      limits = y_limits,
      breaks = y_breaks,
      labels = y_labels
    ) +
    labs(
      title    = var_label,
      subtitle = paste0(
        "Gestrichelte Linie = Ziel Wahlkontext\n",
        ifelse(var == "rile",
               "Y-Achse: RILE-Score (links negativ, rechts positiv)",
               "Y-Achse: % codierter Manifesto Sätze")
      ),
      x = NULL,
      y = ifelse(var == "rile",
                 "RILE (Ausschnitt in %)",
                 "% Manifesto-Sätze"),
      caption = marpor_raw_caption(var)
    ) +
    theme_minimal(base_size = 9) +
    theme(
      plot.title         = element_text(face = "plain", size = 10.5),
      plot.subtitle      = element_text(size = 9.5, color = "grey35",
                                        lineheight = 1.2),
      plot.caption.position = "plot",
      plot.caption       = element_text(hjust = 0, color = "grey35",
                                        lineheight = 1.15,
                                        margin = margin(t = 8)),
      axis.title         = element_text(size = 9.5),
      axis.text          = element_text(size = 8.5),
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_blank(),
      axis.text.x        = element_text(angle = 45, hjust = 1, size = 8.5),
      plot.margin        = margin(5, 80, 5, 5)
    )
}

###############################################################################
## 10) PLOT FUNKTION: INDEX — UNVERÄNDERT zum Original
###############################################################################

plot_index <- function(df, ctry, idx_name, idx_def, cses_date,
                       colors, varlabels,
                       x_max = as.Date("2028-06-01")) {

  fullname  <- country_fullnames[ctry]
  idx_label <- idx_def$label

  d <- df %>%
    filter(countryname == fullname, !is.na(.data[[idx_name]]))
  if (nrow(d) == 0) return(NULL)

  parties     <- unique(d$party_harm)
  cols        <- get_colors(parties, colors)
  ax          <- make_date_axis(d$edate)
  d_lbl       <- make_labels(d, "edate", idx_name, "party_harm")
  has_zero    <- any(d[[idx_name]] < 0, na.rm = TRUE)
  caption_txt <- make_index_caption(idx_def, varlabels)

  p <- ggplot() +
    geom_vline(
      xintercept = as.numeric(cses_date),
      linetype   = "dashed",
      color      = "black",
      linewidth  = 0.7,
      alpha      = 0.6
    ) +
    annotate(
      "text",
      x        = cses_date,
      y        = Inf,
      label    = "Ziel Wahlkontext",
      vjust    = 1.4,
      hjust    = -0.1,
      size     = 3.0,
      fontface = "plain",
      color    = "black"
    )

  if (has_zero) {
    p <- p +
      geom_hline(
        yintercept = 0,
        color      = "grey50",
        linewidth  = 0.5,
        linetype   = "solid"
      )
  }

  p +
    geom_line(
      data = d,
      aes(x = edate, y = .data[[idx_name]],
          color = party_harm, group = party_harm),
      linewidth = 0.9
    ) +
    geom_point(
      data = d,
      aes(x = edate, y = .data[[idx_name]], color = party_harm),
      size = 2.5
    ) +
    geom_text_repel(
      data = d_lbl,
      aes(x = edate, y = .data[[idx_name]],
          label = party_harm, color = party_harm),
      direction          = "y",
      hjust              = 0,
      nudge_x            = 100,
      segment.size       = 0.3,
      segment.color      = "grey60",
      box.padding        = 0.4,
      point.padding      = 0.4,
      min.segment.length = 0,
      show.legend        = FALSE,
      size               = 3.5,
      fontface           = "plain",
      xlim               = c(as.Date("2025-12-31"), x_max)
    ) +
    scale_color_manual(values = cols, guide = "none") +
    scale_x_date(
      limits  = c(as.Date("2000-01-01"), x_max),
      breaks  = ax$breaks,
      labels  = ax$labels_fn,
      expand  = expansion(mult = c(0.01, 0)),
      guide   = guide_axis(n.dodge = 2)
    ) +
    labs(
      title    = paste0(idx_label, " — ", country_labels[ctry], " (2000–2025)"),
      subtitle = paste0(
        "Zusammengesetzter Index (Summe gewichteter Manifesto-%-Anteile). ",
        "Gestrichelte Linie = Ziel Wahlkontext."
      ),
      caption  = caption_txt,
      x        = NULL,
      y        = "Indexwert"
    ) +
    theme_minimal(base_size = 9) +
    theme(
      plot.title         = element_text(face = "plain", size = 10.5),
      plot.subtitle      = element_text(size = 9.5, color = "grey35",
                                        lineheight = 1.2),
      plot.caption       = element_text(size = 8.0, color = "grey40",
                                        hjust = 0, face = "italic"),
      axis.title         = element_text(size = 9.5),
      axis.text          = element_text(size = 8.5),
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_blank(),
      axis.text.x        = element_text(angle = 45, hjust = 1, size = 8.5),
      plot.margin        = margin(5, 120, 5, 5)
    )
}

###############################################################################
## 11) ROHWERT-PLOTS DEFINIEREN — Labels auf Deutsch (Law & Order bleibt)
###############################################################################

raw_plots <- list(
  list(var = "per202",   label = "Demokratie: Positiv"),
  list(var = "per202_1", label = "Demokratie Allgemein: Positiv"),
  list(var = "per202_2", label = "Demokratie Allgemein: Negativ"),
  list(var = "per203",   label = "Konstitutionalismus: Positiv"),
  list(var = "per303",   label = "Regierungs- & Verwaltungseffizienz"),
  list(var = "per304",   label = "Politische Korruption"),
  list(var = "per305",   label = "Politische Autorität"),
  list(var = "per503",   label = "Gleichheit: Positiv"),
  list(var = "per601",   label = "Nationale Lebensweise: Positiv"),
  list(var = "per602",   label = "Nationale Lebensweise: Negativ"),
  list(var = "per603",   label = "Traditionelle Moral: Positiv"),
  list(var = "per604",   label = "Traditionelle Moral: Negativ"),
  list(var = "per605",   label = "Law & Order: Positiv"),
  list(var = "per606",   label = "Bürgergesinnung: Positiv"),
  list(var = "per607",   label = "Multikulturalismus: Positiv"),
  list(var = "per608",   label = "Multikulturalismus: Negativ"),
  list(var = "per501",   label = "Umweltschutz"),
  list(var = "per504",   label = "Wohlfahrtsstaat: Ausbau"),
  list(var = "per505",   label = "Wohlfahrtsstaat: Einschränkung"),
  list(var = "per701",   label = "Arbeitnehmergruppen: Positiv"),
  list(var = "per702",   label = "Arbeitnehmergruppen: Negativ"),
  list(var = "per705",   label = "Benachteiligte Minderheiten"),
  list(var = "per706",   label = "Nicht-wirtschaftliche demografische Gruppen"),
  list(var = "per201_1", label = "Freiheit"),
  list(var = "per201_2", label = "Menschenrechte"),
  list(var = "rile",     label = "Links-Rechts Position (RILE)")
)

###############################################################################
## 12) ALLE PLOTS ERSTELLEN
###############################################################################

cat("\n============================================================\n")
cat("Erstelle Plots\n")
cat("============================================================\n")

for (ctry in countries) {

  cat(sprintf("\n--- %s ---\n", ctry))
  cses_date <- cses_dates[ctry]

  # --- Rohwert Einzelplots ---
  cat(sprintf("  Rohwert Plots (%d):\n", length(raw_plots)))
  raw_plot_list <- list()

  for (rp in raw_plots) {

    p <- plot_raw(
      df        = df,
      ctry      = ctry,
      var       = rp$var,
      var_label = rp$label,
      cses_date = cses_date,
      colors    = party_colors
    )

    if (is.null(p)) {
      cat(sprintf("    ⚠ Kein Plot: %s\n", rp$var))
      next
    }

    path <- file.path(
      DIR_OUT, ctry, "raw",
      sprintf("MARPOR_%s_RAW_%s.png", ctry, rp$var)
    )
    ggsave(
      filename = path,
      plot     = p,
      width    = MARPOR_EXPORT_WIDTH_CM,
      height   = MARPOR_EXPORT_HEIGHT_SINGLE_CM,
      units    = "cm",
      dpi      = MARPOR_EXPORT_DPI,
      bg       = "white"
    )
    cat(sprintf("    ✓ %s\n", basename(path)))
    raw_plot_list[[rp$var]] <- p
  }

  # --- 2x2 AUT ---
  if (ctry == "AUT") {
    cat("  2x2 Viererplot (AUT):\n")
    p_2x2_aut <- make_four_panel_raw_aut(
      df        = df,
      cses_date = cses_date,
      colors    = party_colors
    )
    if (!is.null(p_2x2_aut)) {
      path_2x2_aut <- file.path(
        DIR_OUT, ctry, "raw",
        "MARPOR_AUT_RAW_2x2_per505_per601_per605_per608.png"
      )
      ggsave(
        filename = path_2x2_aut,
        plot     = p_2x2_aut,
        width    = MARPOR_EXPORT_WIDTH_CM,
        height   = MARPOR_EXPORT_HEIGHT_2X2_CM,
        units    = "cm",
        dpi      = MARPOR_EXPORT_DPI,
        bg       = "white"
      )
      cat(sprintf("    ✓ %s\n", basename(path_2x2_aut)))
    } else {
      cat("    ⚠ 2x2 AUT ist NULL\n")
    }
  }

  # --- 2x2 DEU ---
  if (ctry == "DEU") {
    cat("  2x2 Viererplot (DEU):\n")
    p_2x2_deu <- make_four_panel_raw_deu(
      df        = df,
      cses_date = cses_date,
      colors    = party_colors
    )
    if (!is.null(p_2x2_deu)) {
      path_2x2_deu <- file.path(
        DIR_OUT, ctry, "raw",
        "MARPOR_DEU_RAW_2x2_per201_1_per303_per501_per503.png"
      )
      ggsave(
        filename = path_2x2_deu,
        plot     = p_2x2_deu,
        width    = MARPOR_EXPORT_WIDTH_CM,
        height   = MARPOR_EXPORT_HEIGHT_2X2_CM,
        units    = "cm",
        dpi      = MARPOR_EXPORT_DPI,
        bg       = "white"
      )
      cat(sprintf("    ✓ %s\n", basename(path_2x2_deu)))
    } else {
      cat("    ⚠ 2x2 DEU ist NULL\n")
    }
  }

  # --- 2x2 GRC ---
  if (ctry == "GRC") {
    cat("  2x2 Viererplot (GRC):\n")
    p_2x2_grc <- make_four_panel_raw_grc(
      df        = df,
      cses_date = cses_date,
      colors    = party_colors
    )
    if (!is.null(p_2x2_grc)) {
      path_2x2_grc <- file.path(
        DIR_OUT, ctry, "raw",
        "MARPOR_GRC_RAW_2x2_per202_per303_per605_per608.png"
      )
      ggsave(
        filename = path_2x2_grc,
        plot     = p_2x2_grc,
        width    = MARPOR_EXPORT_WIDTH_CM,
        height   = MARPOR_EXPORT_HEIGHT_2X2_CM,
        units    = "cm",
        dpi      = MARPOR_EXPORT_DPI,
        bg       = "white"
      )
      cat(sprintf("    ✓ %s\n", basename(path_2x2_grc)))
    } else {
      cat("    ⚠ 2x2 GRC ist NULL\n")
    }
  }

  # --- Raw PDF ---
  if (!diss_manuscript_only_mode()) {
    cat("  PDF Raw Plots:\n")
    pdf_path <- file.path(
      DIR_OUT, ctry,
      sprintf("MARPOR_%s_RAW_all.pdf", ctry)
    )
    pdf(pdf_path, width = 16, height = 7, paper = "special")
    for (p_pdf in raw_plot_list) print(p_pdf)
    dev.off()
    cat(sprintf("    ✓ %s\n", basename(pdf_path)))
  }

  # --- Index Plots ---
  cat(sprintf("  Index Plots (%d):\n", length(index_definitions)))
  for (idx_name in names(index_definitions)) {

    p <- plot_index(
      df        = df,
      ctry      = ctry,
      idx_name  = idx_name,
      idx_def   = index_definitions[[idx_name]],
      cses_date = cses_date,
      colors    = party_colors,
      varlabels = var_labels
    )

    if (is.null(p)) {
      cat(sprintf("    ⚠ Kein Plot: %s\n", idx_name))
      next
    }

    path <- file.path(
      DIR_OUT, ctry, "index",
      sprintf("MARPOR_%s_IDX_%s.png", ctry, idx_name)
    )
    ggsave(
      filename = path,
      plot     = p,
      width    = MARPOR_EXPORT_WIDTH_CM,
      height   = MARPOR_EXPORT_HEIGHT_SINGLE_CM,
      units    = "cm",
      dpi      = MARPOR_EXPORT_DPI,
      bg       = "white"
    )
    cat(sprintf("    ✓ %s\n", basename(path)))
  }
}

###############################################################################
## 13) FERTIG
###############################################################################

cat("\n============================================================\n")
cat("Fertig.\n\n")
cat("Änderungen gegenüber Original:\n")
cat("  - Labels auf Deutsch (Law & Order bleibt)\n")
cat("  - 2x2 DEU ergänzt: per303, per501, per503 (bis 25%), per201_1\n")
cat("  - GRC: Wahlmonate explizit mit deutschen Kürzeln beschriftet\n\n")
cat("Ordnerstruktur:\n")
for (ctry in countries) {
  cat(sprintf(
    "  %s/%s/\n    raw/\n    index/\n",
    DIR_OUT, ctry
  ))
}
cat("============================================================\n")
# @ende

# kontext-09  CHES-Daten zuordnen ----
# @schritt kontext-09
###############################################################################
## DISS_2026 — 04_A_CHES_MERGE.R
## Chapel Hill Expert Survey (CHES)
## Merge + Processing
## Input:  CHES Rohdaten (.csv/.rds)
##         CSES5_v3_input_20262301.rds
## Output: data/processed/ches/
##           ches_merged.rds
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(here)
})

###############################################################################
## 0) PFADE
###############################################################################

PATH_CHES_RAW <- here(
  "data", "raw", "ches",
  # Passe Dateinamen an!
  "1999-2024_CHES_dataset_meansV2.csv"
)

PATH_CSES <- here(
  "data", "processed", "cses5",
  "CSES5_v3_input_20262301.rds"
)

DIR_OUT <- here(
  "data", "processed", "ches"
)

dir.create(
  DIR_OUT,
  recursive    = TRUE,
  showWarnings = FALSE
)

cat("✓ Pfade definiert\n")

###############################################################################
## 1) CHES ROHDATEN LADEN
###############################################################################

# CHES kommt meist als .csv
# Falls .rds: readRDS() verwenden
if (str_ends(PATH_CHES_RAW, ".csv")) {
  ches_raw <- read_csv(
    PATH_CHES_RAW,
    show_col_types = FALSE
  )
} else {
  ches_raw <- readRDS(PATH_CHES_RAW)
}

# Spaltennamen normalisieren
# -> alles lowercase
names(ches_raw) <- tolower(
  names(ches_raw)
)

cat("✓ CHES geladen | N =",
    nrow(ches_raw), "\n")
cat("  Spalten:",
    paste(names(ches_raw)[1:10],
          collapse = ", "),
    "...\n")
cat("  Jahre:",
    paste(sort(unique(ches_raw$year)),
          collapse = ", "), "\n")
cat("  Länder:",
    paste(sort(unique(ches_raw$country)),
          collapse = ", "), "\n")

###############################################################################
## 2) CHES VARIABLEN AUSWÄHLEN
##
##    Aus CHES_Variables_of_interest:
##    - party_id, year, party, country
##    - family, govt
##    - lrgen, lrecon, lrecon_salience
##      lrecon_dissent
##    - galtan, galtan_salience
##      galtan_dissent, galtan_blur
##    - eu_position, eu_salience
##      eu_dissent, eu_blur
##    - civlib_laworder
##    - sociallifestyle
##    - immigrate_policy
##    - multiculturalism
##    - nationalism
##    - ethnic_minorities
##    - urban_rural
###############################################################################

ches_vars <- c(
  # Identifikatoren
  "party_id",
  "year",
  "party",
  "country",
  "family",
  "govt",

  # Links-Rechts
  "lrgen",
  "lrecon",
  "lrecon_salience",
  "lrecon_dissent",

  # GAL-TAN
  "galtan",
  "galtan_salience",
  "galtan_dissent",
  "galtan_blur",

  # EU
  "eu_position",
  "eu_salience",
  "eu_dissent",
  "eu_blur",

  # Gesellschaft & Werte
  "civlib_laworder",
  "sociallifestyle",
  "immigrate_policy",
  "multiculturalism",
  "nationalism",
  "ethnic_minorities",
  "urban_rural"
)

# Nur Vars nehmen die existieren
# (nicht alle Wellen haben alle Vars)
ches_vars_exist <- intersect(
  ches_vars,
  names(ches_raw)
)
ches_vars_missing <- setdiff(
  ches_vars,
  names(ches_raw)
)

if (length(ches_vars_missing) > 0) {
  cat(sprintf(
    "⚠ Fehlende CHES Variablen: %s\n",
    paste(ches_vars_missing,
          collapse = ", ")
  ))
}

ches_sel <- ches_raw %>%
  select(all_of(ches_vars_exist))

cat(sprintf(
  "✓ Variablen ausgewählt: %d/%d\n",
  length(ches_vars_exist),
  length(ches_vars)
))

###############################################################################
## 3) LÄNDER FILTERN
##    AUT, DEU, GRC ab 2002
##
##    CHES Ländercodes:
##    Austria  = 13
##    Germany  = 3
##    Greece   = 4
###############################################################################

# Ländercodes prüfen
cat("\nCHES Ländercodes im Datensatz:\n")
ches_raw %>%
  distinct(country) %>%
  arrange(country) %>%
  print()

# CHES Ländercodes für AUT/DEU/GRC
# -> anpassen falls abweichend!
ches_country_codes <- c(
  AUT = 13,
  DEU = 3,
  GRC = 4
)

ches_filtered <- ches_sel %>%
  filter(
    country %in% ches_country_codes,
    year    >= 2002
  ) %>%
  mutate(
    country_short = case_when(
      country == ches_country_codes["AUT"]
      ~ "AUT",
      country == ches_country_codes["DEU"]
      ~ "DEU",
      country == ches_country_codes["GRC"]
      ~ "GRC",
      TRUE ~ NA_character_
    )
  )

cat(sprintf(
  "\n✓ CHES gefiltert | N = %d\n",
  nrow(ches_filtered)
))
cat("  Länder + Jahre:\n")
ches_filtered %>%
  count(country_short, year) %>%
  arrange(country_short, year) %>%
  as.data.frame() %>%
  print()

###############################################################################
## 4) CSES LADEN
##    party_ches_a bis party_ches_i
##    = CHES party_id Verknüpfungen
###############################################################################

cses <- readRDS(PATH_CSES)

# Spaltennamen prüfen
ches_link_vars <- names(cses)[
  str_detect(names(cses),
             "party_ches_[a-i]")
]
cat(sprintf(
  "\n✓ CSES geladen | N = %d\n",
  nrow(cses)
))
cat(sprintf(
  "  CHES Link-Variablen: %s\n",
  paste(ches_link_vars, collapse = ", ")
))

###############################################################################
## 5) CSES -> CHES MERGE
##
##    party_ches_a bis i sind
##    alternative CHES party_ids
##    je Partei (verschiedene Wellen)
##
##    Strategie:
##    Long format: eine Zeile
##    pro CSES Partei x CHES_ID
##    -> dann join auf CHES
###############################################################################

# CSES relevante Spalten extrahieren
# Wir brauchen die Identifikatoren
# + alle party_ches_* Verknüpfungen
cses_keys <- cses %>%
  select(
    any_of(c(
      "party_id",
      "party_name",
      "party_name_english",
      "election_year",
      "election_date"
    )),
    all_of(ches_link_vars)
  ) %>%
  distinct()

cat(sprintf(
  "✓ CSES Keys | N = %d\n",
  nrow(cses_keys)
))

# Wide -> Long:
# eine Zeile pro party_ches_* Wert
cses_long <- cses_keys %>%
  pivot_longer(
    cols      = all_of(ches_link_vars),
    names_to  = "ches_link_var",
    values_to = "party_id_ches"
  ) %>%
  filter(
    !is.na(party_id_ches),
    party_id_ches > 0
  ) %>%
  # Duplikate entfernen
  # (gleiche party_id_ches mehrfach)
  distinct(
    party_id_ches,
    .keep_all = TRUE
  )

cat(sprintf(
  "✓ CSES Long  | N = %d\n",
  nrow(cses_long)
))

###############################################################################
## 6) CHES + CSES VERKNÜPFEN
##
##    Join: ches_filtered$party_id
##          == cses_long$party_id_ches
###############################################################################

ches_merged <- ches_filtered %>%
  left_join(
    cses_long %>%
      select(
        party_id_ches,
        party_name_cses    =
          any_of("party_name"),
        party_name_english =
          any_of("party_name_english")
      ),
    by = c("party_id" = "party_id_ches")
  )

cat(sprintf(
  "\n✓ CHES merged | N = %d\n",
  nrow(ches_merged)
))


###############################################################################
## 7) PARTY HARMONISIERUNG
##    Konsistente Namen wie
##    MARPOR + ParlGov
###############################################################################

###############################################################################
## PARTY HARMONISIERUNG (korrigiert)
## Ersetze Abschnitt 7 in 04_A_CHES_MERGE.R
###############################################################################

party_harmonize_ches <- c(
  # ------------------------------------------
  # AUSTRIA
  # ------------------------------------------
  "FPO"          = "FPÖ",
  "OVP"          = "ÖVP",
  "SPO"          = "SPÖ",
  "Grune"        = "Die Grünen",
  "NEOS"         = "NEOS",
  "PILZ"         = "Liste Pilz",
  "LIF"          = "LIF",
  "BZO"          = "BZÖ",
  "MARTIN"       = "Martin",
  "TeamStronach" = "Team Stronach",

  # ------------------------------------------
  # GERMANY
  # ------------------------------------------
  "CDU"             = "CDU",
  "CSU"             = "CSU",
  "SPD"             = "SPD",
  "Grunen"          = "B90/Grüne",
  "FDP"             = "FDP",
  "PDS"             = "Die Linke",
  "Linkspartei/PDS" = "Die Linke",
  "LINKE"           = "Die Linke",
  "AfD"             = "AfD",
  "FW"              = "Freie Wähler",
  "DieTier"         = "Tierschutzpartei",
  "NPD"             = "NPD",
  "Piraten"         = "Piraten",
  "BSW"             = "BSW",

  # ------------------------------------------
  # GREECE
  # ------------------------------------------
  "ND"       = "ND",
  "PASOK"    = "PASOK/KINAL",
  "SYRIZA"   = "SYRIZA",
  "KKE"      = "KKE",
  "SYN"      = "SYN",
  "LAOS"     = "LAOS",
  "DIKKI"    = "DIKKI",
  "OP"       = "OP",
  "ANEL"     = "ANEL",
  "XA"       = "Golden Dawn",
  "DIMAR"    = "DIMAR",
  "Potami"   = "To Potami",
  "EL"       = "Greek Solution",
  "MR25"     = "MeRA25",
  "KIDISO"   = "KIDISO",
  "FL"       = "FL",
  "Niki"     = "Niki",
  "Spartans" = "Spartans",
  "PE"       = "Popular Unity"
)

ches_merged <- ches_merged %>%
  mutate(
    party_harm = recode(
      party,
      !!!party_harmonize_ches,
      .default = party
    ),
    party_harm = str_remove_all(
      party_harm, "\\+"
    ),
    party_harm = str_trim(party_harm)
  )

###############################################################################
## 8) FAMILY LABELS
##    Numerische Codes -> Labels
###############################################################################

family_labels <- c(
  "1"  = "Radical Right",
  "2"  = "Conservatives",
  "3"  = "Liberal",
  "4"  = "Christian-Democratic",
  "5"  = "Socialist",
  "6"  = "Radical Left",
  "7"  = "Green",
  "8"  = "Regionalist",
  "9"  = "No Family",
  "10" = "Confessional",
  "11" = "Agrarian"
)

ches_merged <- ches_merged %>%
  mutate(
    family_label = recode(
      as.character(family),
      !!!family_labels,
      .default = as.character(family)
    )
  )

###############################################################################
## 9) ÜBERBLICK + QUALITÄTSPRÜFUNG
###############################################################################

cat("\n============================================================\n")
cat("CHES Überblick nach Merge:\n")
cat("============================================================\n")

cat("\nParteien je Land:\n")
ches_merged %>%
  group_by(country_short) %>%
  summarise(
    n_parteien = n_distinct(party_harm),
    n_obs      = n(),
    jahre      = paste(
      sort(unique(year)),
      collapse = ", "
    ),
    .groups = "drop"
  ) %>%
  as.data.frame() %>%
  print()

cat("\nParteien AUT:\n")
ches_merged %>%
  filter(country_short == "AUT") %>%
  distinct(party, party_harm,
           family_label) %>%
  arrange(party_harm) %>%
  as.data.frame() %>%
  print()

cat("\nParteien DEU:\n")
ches_merged %>%
  filter(country_short == "DEU") %>%
  distinct(party, party_harm,
           family_label) %>%
  arrange(party_harm) %>%
  as.data.frame() %>%
  print()

cat("\nParteien GRC:\n")
ches_merged %>%
  filter(country_short == "GRC") %>%
  distinct(party, party_harm,
           family_label) %>%
  arrange(party_harm) %>%
  as.data.frame() %>%
  print()

cat("\nFehlende Werte je Variable:\n")
ches_merged %>%
  select(all_of(
    intersect(
      ches_vars,
      names(ches_merged)
    )
  )) %>%
  summarise(
    across(
      everything(),
      ~ sum(is.na(.))
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to  = "variable",
    values_to = "n_missing"
  ) %>%
  filter(n_missing > 0) %>%
  arrange(desc(n_missing)) %>%
  as.data.frame() %>%
  print()

###############################################################################
## 10) SPEICHERN
###############################################################################

out_path <- file.path(
  DIR_OUT,
  "ches_merged.rds"
)

saveRDS(
  ches_merged,
  out_path
)

cat(sprintf(
  "\n✓ Gespeichert: %s\n",
  out_path
))
cat(sprintf(
  "  N = %d Beobachtungen\n",
  nrow(ches_merged)
))
cat(sprintf(
  "  %d Variablen\n",
  ncol(ches_merged)
))

###############################################################################
## 11) FERTIG
###############################################################################

cat("\n============================================================\n")
cat("Fertig.\n\n")
cat("Nächste Schritte:\n")
cat("  -> 04_B_CHES_Analysis.R\n")
cat("     Zeitreihenplots je Variable\n")
cat("     und Land\n")
cat("============================================================\n")
# @ende

# kontext-10  Zeitreihen und Positionsveränderungen der Parteien ----
# @schritt kontext-10
###############################################################################
## DISS_2026 — 04_B_CHES_Analysis.R
## CHES Analyse:
##   A) 2D Scatter: lrgen x galtan
##      + eu_salience x eu_dissent
##      je Wahljahr + Land
##   B) Drift Plots: Verschiebungen
##      zwischen Jahren mit Pfeilen
##   C) Zeitreihen: alle Variablen
##      je Land
## Input:  ches_merged.rds
## Output: outputs/ches/{AUT,DEU,GRC}/
##           scatter/
##           timeseries/
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(ggrepel)
  library(here)
})

# Einheitliche Manuskriptgroessen und Caption-Umbrueche.
source(here("analysis", "_figure_style.R"), local = TRUE)

###############################################################################
## 0) PFADE + SETUP
###############################################################################

PATH_CHES <- here(
  "data", "processed", "ches",
  "ches_merged.rds"
)

DIR_OUT <- here("outputs", "ches")

countries <- c("AUT", "DEU", "GRC")

country_fullnames <- c(
  AUT = "Österreich",
  DEU = "Deutschland",
  GRC = "Griechenland"
)

# Die PNGs bleiben im bisherigen Seitenverhaeltnis (11 x 10 Zoll), werden im
# Manuskript aber auf 155 mm Breite gesetzt. Der Multiplikator sorgt dafuer,
# dass die Schriften nach dieser Skalierung exakt den Dissertationsnormen
# entsprechen. Parteibeschriftungen erhalten die Caption-Groesse.
CHES_DRIFT_WIDTH_IN <- 11
CHES_DRIFT_HEIGHT_IN <- 10
CHES_DRIFT_SIZE_MULTIPLIER <-
  CHES_DRIFT_WIDTH_IN / (DISS_FIGURE$width_mm / 25.4)
CHES_DRIFT_FONT_PT <- DISS_FIGURE$font_pt
CHES_DRIFT_FONT_PT[["annotation"]] <- DISS_FIGURE$font_pt[["caption"]]
CHES_DRIFT_LABEL_SIZE_MM <-
  CHES_DRIFT_FONT_PT[["annotation"]] *
  CHES_DRIFT_SIZE_MULTIPLIER /
  ggplot2::.pt

country_codes <- c(
  AUT = 13,
  DEU = 3,
  GRC = 4
)

scatter_years <- list(
  DEU = c(2019, 2024),
  AUT = c(2014, 2019, 2024),
  GRC = c(2014, 2019, 2024)
)

for (ctry in countries) {
  dir.create(
    file.path(DIR_OUT, ctry, "scatter"),
    recursive    = TRUE,
    showWarnings = FALSE
  )
  dir.create(
    file.path(DIR_OUT, ctry, "timeseries"),
    recursive    = TRUE,
    showWarnings = FALSE
  )
}
cat("✓ Ordnerstruktur erstellt\n")

###############################################################################
## 1) DATEN LADEN
###############################################################################

ches <- readRDS(PATH_CHES)

cat("✓ CHES geladen | N =",
    nrow(ches), "\n")

###############################################################################
## 2) PARTEIFARBEN
###############################################################################

party_colors <- c(
  # AUSTRIA
  "FPÖ"               = "#0056A2",
  "ÖVP"               = "#62C3D0",
  "SPÖ"               = "#E3000F",
  "Die Grünen"        = "#88B626",
  "NEOS"              = "#E84188",
  "Liste Pilz"        = "#71B244",
  "LIF"               = "#FF8C00",
  "BZÖ"               = "#FF6600",
  "Hans-Peter Martin" = "#999999",
  "Team Stronach"     = "#666666",
  # GERMANY
  "CDU"               = "#000000",
  "CSU"               = "#0087CF",
  "SPD"               = "#E3000F",
  "AfD"               = "#009EE0",
  "Die Linke"         = "#BE3075",
  "FDP"               = "#FFED00",
  "B90/Grüne"         = "#64A12D",
  "Freie Wähler"      = "#FF6600",
  "BSW"               = "#8B008B",
  "NPD"               = "#8B0000",
  "Piraten"           = "#FF6600",
  "Tierschutzpartei"  = "#228B22",
  # GREECE
  "ND"                = "#1E3A8A",
  "SYRIZA"            = "#EE2020",
  "PASOK/KINAL"       = "#00A651",
  "KKE"               = "#8B0000",
  "Greek Solution"    = "#1B3F6E",
  "Golden Dawn"       = "#2F2F2F",
  "MeRA25"            = "#00A86B",
  "ANEL"              = "#003087",
  "To Potami"         = "#4169E1",
  "Popular Unity"     = "#7B0000",
  "LAOS"              = "#8B4513",
  "DIMAR"             = "#4682B4",
  "SYN"               = "#DC143C",
  "DIKKI"             = "#B8860B",
  "OP"                = "#708090",
  "KIDISO"            = "#556B2F",
  "FL"                = "#8FBC8F",
  "Niki"              = "#DAA520",
  "Spartans"          = "#A0522D"
)

get_colors <- function(parties,
                       color_map) {
  cols    <- color_map[parties]
  missing <- is.na(cols)
  if (any(missing)) {
    cols[missing] <- scales::hue_pal()(
      sum(missing)
    )
    cat(sprintf(
      "  ⚠ Fallback-Farben: %s\n",
      paste(parties[missing],
            collapse = ", ")
    ))
  }
  cols
}

###############################################################################
## 3) PARTEIEN AUSSCHLIESSEN
###############################################################################

parties_exclude <- c(
  "DieTier",
  "Tierschutzpartei",
  "NPD",
  "Piraten",
  "Hans-Peter Martin",
  "Team Stronach",
  "MARTIN",
  "TeamStronach"
)

ches <- ches %>%
  filter(
    !party      %in% parties_exclude,
    !party_harm %in% parties_exclude
  )

cat(sprintf(
  "✓ Parteien gefiltert | N = %d\n",
  nrow(ches)
))

###############################################################################
## 4) VARIABLEN OPERATIONALISIERUNGEN
###############################################################################

var_descriptions <- list(

  lrgen = list(
    label   = "Links-Rechts (Allgemein)",
    caption = paste0(
      "LRGEN: Allgemeine ideologische ",
      "Links-Rechts-Position der Partei. ",
      "0 = Äußerst links, ",
      "5 = Mitte, ",
      "10 = Äußerst rechts."
    )
  ),

  lrecon = list(
    label   = "Links-Rechts (Wirtschaft)",
    caption = paste0(
      "LRECON: Ideologische Position zu ",
      "wirtschaftspolitischen Fragen. ",
      "0 = Äußerst links (aktiver Staat), ",
      "10 = Äußerst rechts (reduzierter Staat)."
    )
  ),

  lrecon_salience = list(
    label   = "Wirtschaftsthemen Salienz",
    caption = paste0(
      "LRECON_SALIENCE: Relative Bedeutung ",
      "wirtschaftlicher Themen. ",
      "0 = Keine Bedeutung, ",
      "10 = Sehr hohe Bedeutung. ",
      "(Nur ab CHES-Welle 2014 erhoben.)"
    )
  ),

  galtan = list(
    label   = "GAL-TAN",
    caption = paste0(
      "GALTAN: Position zu demokratischen ",
      "Freiheiten und Rechten. ",
      "0 = Libertär/Postmaterialistisch, ",
      "10 = Traditionell/Autoritär."
    )
  ),

  galtan_salience = list(
    label   = "GAL-TAN Salienz",
    caption = paste0(
      "GALTAN_SALIENCE: Relative Bedeutung ",
      "libertärer/traditioneller Themen. ",
      "0 = Keine Bedeutung, ",
      "10 = Sehr hohe Bedeutung. ",
      "(Nur ab CHES-Welle 2014 erhoben.)"
    )
  ),

  eu_position = list(
    label   = "EU-Position",
    caption = paste0(
      "EU_POSITION: Grundhaltung gegenüber ",
      "europäischer Integration. ",
      "1 = Stark dagegen, ",
      "4 = Neutral, ",
      "7 = Stark dafür."
    )
  ),

  eu_salience = list(
    label   = "EU-Salienz",
    caption = paste0(
      "EU_SALIENCE: Relative Bedeutung ",
      "europäischer Integration. ",
      "0 = Keine Bedeutung / nie erwähnt, ",
      "10 = Wichtigstes Thema."
    )
  ),

  eu_dissent = list(
    label   = "EU-interner Dissens",
    caption = paste0(
      "EU_DISSENT: Grad des innerparteilichen ",
      "Dissenses zur europäischen Integration. ",
      "0 = Partei völlig geschlossen, ",
      "10 = Partei extrem gespalten."
    )
  ),

  civlib_laworder = list(
    label   = "Bürgerrechte vs. Innere Sicherheit",
    caption = paste0(
      "CIVLIB_LAWORDER: Position zu ",
      "Bürgerrechten vs. innerer Sicherheit. ",
      "0 = Stark für Bürgerrechte, ",
      "10 = Stark für harte Maßnahmen ",
      "zur Verbrechensbekämpfung."
    )
  ),

  sociallifestyle = list(
    label   = "Sozialer Lebensstil",
    caption = paste0(
      "SOCIALLIFESTYLE: Position zum ",
      "sozialen Lebensstil. ",
      "0 = Stark für liberale Politik, ",
      "10 = Stark gegen liberale Politik."
    )
  ),

  immigrate_policy = list(
    label   = "Einwanderungspolitik",
    caption = paste0(
      "IMMIGRATE_POLICY: Position zur ",
      "Einwanderungspolitik. ",
      "0 = Stark für liberale Politik, ",
      "10 = Stark für restriktive Politik."
    )
  ),

  multiculturalism = list(
    label   = "Multikulturalismus",
    caption = paste0(
      "MULTICULTURALISM: Multikulturalismus ",
      "vs. Assimilation. ",
      "0 = Stark für Multikulturalismus, ",
      "10 = Stark für Assimilation."
    )
  ),

  nationalism = list(
    label   = "Nationalismus",
    caption = paste0(
      "NATIONALISM: Kosmopolitismus vs. ",
      "Nationalismus. ",
      "0 = Stark für Kosmopolitismus, ",
      "10 = Stark für Nationalismus. ",
      "(In CHES-Welle 2010 nicht erhoben.)"
    )
  ),

  urban_rural = list(
    label   = "Stadt vs. Land",
    caption = paste0(
      "URBAN_RURAL: Städtische vs. ",
      "ländliche Interessen. ",
      "0 = Stark für städtische Interessen, ",
      "10 = Stark für ländliche Interessen."
    )
  )
)

###############################################################################
## 5) SCATTER PLOT FUNKTION
##    FIX: Titel mit \n Zeilenumbruch
##    damit nichts abgeschnitten wird
###############################################################################

make_scatter <- function(df,
                         ctry,
                         yr,
                         var_x,
                         var_y,
                         var_x_desc,
                         var_y_desc) {

  fullname <- country_fullnames[ctry]

  d <- df %>%
    filter(
      country_short == ctry,
      year          == yr,
      !is.na(.data[[var_x]]),
      !is.na(.data[[var_y]])
    )

  if (nrow(d) == 0) {
    cat(sprintf(
      "  ⚠ Keine Daten: %s %d\n",
      ctry, yr
    ))
    return(NULL)
  }

  parties <- unique(d$party_harm)
  cols    <- get_colors(parties,
                        party_colors)

  ax_lim_x <- if (var_x == "eu_position") {
    c(1, 7) } else { c(0, 10) }
  ax_lim_y <- if (var_y == "eu_position") {
    c(1, 7) } else { c(0, 10) }
  ax_brk_x <- if (var_x == "eu_position") {
    seq(1, 7, 1) } else { seq(0, 10, 2) }
  ax_brk_y <- if (var_y == "eu_position") {
    seq(1, 7, 1) } else { seq(0, 10, 2) }

  ggplot(
    data = d,
    aes(
      x     = .data[[var_x]],
      y     = .data[[var_y]],
      color = party_harm,
      label = party_harm
    )
  ) +
    geom_point(
      size  = 4,
      alpha = 0.85
    ) +
    geom_text_repel(
      size               = 3.8,
      fontface           = "bold",
      box.padding        = 0.5,
      point.padding      = 0.4,
      segment.size       = 0.3,
      segment.color      = "grey50",
      min.segment.length = 0,
      show.legend        = FALSE,
      max.overlaps       = 20
    ) +
    scale_color_manual(
      values = cols,
      guide  = "none"
    ) +
    scale_x_continuous(
      limits = ax_lim_x,
      breaks = ax_brk_x
    ) +
    scale_y_continuous(
      limits = ax_lim_y,
      breaks = ax_brk_y
    ) +
    labs(
      # ------------------------------------------
      # FIX: Titel auf zwei Zeilen
      # var_x Label | var_y Label
      # Land (Jahr) auf zweiter Zeile
      # -> kein Abschneiden mehr
      # ------------------------------------------
      title    = paste0(
        var_x_desc$label,
        " \u00d7 ",
        var_y_desc$label,
        "\n",
        fullname,
        " (", yr, ")"
      ),
      subtitle = paste0(
        "Chapel Hill Expert Survey (CHES). ",
        "Expertenbasierte Schätzungen ",
        "der Parteipositionen."
      ),
      caption  = paste0(
        var_x_desc$caption,
        "\n",
        var_y_desc$caption
      ),
      x = paste0(
        var_x_desc$label,
        " [", ax_lim_x[1],
        "–", ax_lim_x[2], "]"
      ),
      y = paste0(
        var_y_desc$label,
        " [", ax_lim_y[1],
        "–", ax_lim_y[2], "]"
      )
    ) +
    theme_minimal(base_size = 14) +
    theme(
      plot.title    = element_text(
        face       = "bold",
        size       = 15,
        lineheight = 1.3
      ),
      plot.subtitle = element_text(
        size  = 11,
        color = "grey40"
      ),
      plot.caption  = element_text(
        size       = 8,
        color      = "grey50",
        hjust      = 0,
        face       = "italic",
        lineheight = 1.4
      ),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(
        color     = "grey90",
        linewidth = 0.3
      ),
      plot.margin = margin(
        10, 20, 10, 10
      )
    )
}

###############################################################################
## 6) DRIFT PLOT FUNKTION
##    FIX: Titel auf zwei Zeilen
###############################################################################

make_scatter_drift <- function(df,
                               ctry,
                               years,
                               var_x,
                               var_y,
                               var_x_desc,
                               var_y_desc) {

  fullname <- country_fullnames[ctry]

  d <- df %>%
    filter(
      country_short == ctry,
      year          %in% years,
      !is.na(.data[[var_x]]),
      !is.na(.data[[var_y]])
    ) %>%
    arrange(party_harm, year) %>%
    group_by(party_harm) %>%
    filter(n() >= 2) %>%
    ungroup()

  if (nrow(d) == 0) {
    cat(sprintf(
      "  ⚠ Keine Drift-Daten: %s\n",
      ctry
    ))
    return(NULL)
  }

  d_arrows <- d %>%
    group_by(party_harm) %>%
    arrange(year) %>%
    mutate(
      x_end     = lead(.data[[var_x]]),
      y_end     = lead(.data[[var_y]]),
      year_from = year,
      year_to   = lead(year)
    ) %>%
    ungroup() %>%
    filter(
      !is.na(x_end),
      !is.na(y_end)
    ) %>%
    rename(
      x_start = !!sym(var_x),
      y_start = !!sym(var_y)
    ) %>%
    mutate(
      arrow_dx = x_end - x_start,
      arrow_dy = y_end - y_start,
      arrow_distance = sqrt(arrow_dx^2 + arrow_dy^2)
    ) %>%
    filter(arrow_distance > 0.01) %>%
    mutate(
      # Pfeile beginnen und enden knapp ausserhalb der Punktzentren. Dadurch
      # bleiben sowohl die Kreisflaechen als auch die angrenzenden Labels frei.
      arrow_gap_start = pmin(0.05, arrow_distance * 0.15),
      arrow_gap_end = pmin(0.13, arrow_distance * 0.28),
      x_plot_start = x_start + arrow_dx / arrow_distance * arrow_gap_start,
      y_plot_start = y_start + arrow_dy / arrow_distance * arrow_gap_start,
      x_plot_end = x_end - arrow_dx / arrow_distance * arrow_gap_end,
      y_plot_end = y_end - arrow_dy / arrow_distance * arrow_gap_end
    )

  d_labels <- d %>%
    group_by(party_harm) %>%
    filter(
      year == min(year) |
        year == max(year)
    ) %>%
    ungroup() %>%
    mutate(
      label_txt = paste0(
        party_harm,
        "\n(", year, ")"
      )
    )

  parties <- unique(d$party_harm)
  cols    <- get_colors(parties,
                        party_colors)

  yr_range <- paste0(
    min(years), "–", max(years)
  )

  ax_lim_x <- if (var_x == "eu_position") {
    c(1, 7) } else { c(0, 10) }
  ax_lim_y <- if (var_y == "eu_position") {
    c(1, 7) } else { c(0, 10) }
  ax_brk_x <- if (var_x == "eu_position") {
    seq(1, 7, 1) } else { seq(0, 10, 2) }
  ax_brk_y <- if (var_y == "eu_position") {
    seq(1, 7, 1) } else { seq(0, 10, 2) }

  ggplot() +

    geom_segment(
      data = d_arrows,
      aes(
        x     = x_plot_start,
        y     = y_plot_start,
        xend  = x_plot_end,
        yend  = y_plot_end,
        color = party_harm
      ),
      arrow = arrow(
        length = grid::unit(0.22, "cm"),
        type   = "closed"
      ),
      linewidth = 0.9,
      alpha     = 0.85
    ) +

    geom_point(
      data = d,
      aes(
        x     = .data[[var_x]],
        y     = .data[[var_y]],
        color = party_harm,
        size  = year
      ),
      alpha = 0.35,
      shape = 16
    ) +

    geom_point(
      data = d,
      aes(
        x     = .data[[var_x]],
        y     = .data[[var_y]],
        color = party_harm,
        size  = year
      ),
      shape  = 1,
      stroke = 1.2,
      alpha  = 0.9
    ) +

    geom_label_repel(
      data = d_labels,
      aes(
        x     = .data[[var_x]],
        y     = .data[[var_y]],
        label = label_txt,
        color = party_harm
      ),
      size               = CHES_DRIFT_LABEL_SIZE_MM,
      fontface           = "bold",
      fill               = scales::alpha("white", 0.92),
      label.size         = 0,
      label.padding      = grid::unit(0.10, "lines"),
      label.r            = grid::unit(0.04, "lines"),
      box.padding        = 0.65,
      point.padding      = 0.55,
      segment.size       = 0.3,
      segment.color      = "grey50",
      segment.alpha      = 0.75,
      min.segment.length = 0,
      show.legend        = FALSE,
      max.overlaps       = Inf,
      max.time           = 2,
      force              = 1.25,
      force_pull         = 0.35,
      seed               = 20260825,
      lineheight         = 0.92
    ) +

    scale_color_manual(
      values = cols,
      guide  = "none"
    ) +
    scale_size_continuous(
      name   = "Jahr",
      range  = c(2, 5),
      breaks = years,
      labels = as.character(years)
    ) +
    scale_x_continuous(
      limits = ax_lim_x,
      breaks = ax_brk_x
    ) +
    scale_y_continuous(
      limits = ax_lim_y,
      breaks = ax_brk_y
    ) +

    labs(
      # FIX: Titel auf zwei Zeilen
      title    = paste0(
        var_x_desc$label,
        " \u00d7 ",
        var_y_desc$label,
        "\n",
        fullname,
        " (", yr_range, ")"
      ),
      subtitle = paste0(
        "Die Pfeile zeigen die Verschiebung der Parteipositionen zwischen ",
        "den CHES-Wellen ", yr_range, ".\n",
        "Die Punktgröße kennzeichnet das Erhebungsjahr ",
        "(größer = aktueller)."
      ),
      caption  = diss_wrap_caption(
        c(var_x_desc$caption, var_y_desc$caption),
        width = 118
      ),
      x = paste0(
        var_x_desc$label,
        " [", ax_lim_x[1],
        "–", ax_lim_x[2], "]"
      ),
      y = paste0(
        var_y_desc$label,
        " [", ax_lim_y[1],
        "–", ax_lim_y[2], "]"
      )
    ) +

    theme_minimal(base_size = 14) +
    theme(
      plot.title    = element_text(
        face       = "bold",
        lineheight = 1.18
      ),
      plot.subtitle = element_text(
        color      = "grey40",
        lineheight = 1.25,
        margin     = margin(b = 7)
      ),
      plot.caption  = element_text(
        color      = "grey50",
        hjust      = 0,
        face       = "italic",
        lineheight = 1.25,
        margin     = margin(t = 7)
      ),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(
        color     = "grey90",
        linewidth = 0.3
      ),
      legend.position = "right",
      legend.title    = element_text(
        face = "plain"
      ),
      legend.key.height = grid::unit(0.55, "cm"),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.margin = margin(
        12, 22, 12, 12
      )
    ) +
    theme_dissertation_sizes(
      title = CHES_DRIFT_FONT_PT[["title"]],
      subtitle = CHES_DRIFT_FONT_PT[["subtitle"]],
      axis_title = CHES_DRIFT_FONT_PT[["axis_title"]],
      axis_text = CHES_DRIFT_FONT_PT[["axis_text"]],
      legend_title = CHES_DRIFT_FONT_PT[["legend_title"]],
      legend_text = CHES_DRIFT_FONT_PT[["legend_text"]],
      facet = CHES_DRIFT_FONT_PT[["facet"]],
      panel_tag = CHES_DRIFT_FONT_PT[["panel_tag"]],
      caption = CHES_DRIFT_FONT_PT[["caption"]],
      multiplier = CHES_DRIFT_SIZE_MULTIPLIER
    )
}

###############################################################################
## 7) ZEITREIHEN PLOT FUNKTION
##    FIX: Alle Labels in einer
##    gemeinsamen geom_text_repel()
##    Instanz -> kein Überlappen
##    zwischen prominent + minor
###############################################################################

make_timeseries <- function(df,
                            ctry,
                            var,
                            var_desc) {

  fullname <- country_fullnames[ctry]

  d <- df %>%
    filter(
      country_short == ctry,
      !is.na(.data[[var]])
    ) %>%
    arrange(party_harm, year) %>%
    group_by(party_harm) %>%
    mutate(
      n_obs     = n(),
      prominent = n_obs >= 3
    ) %>%
    ungroup()

  if (nrow(d) == 0) return(NULL)

  # ------------------------------------------
  # Labels: letztes Jahr je Partei
  # ALLE gemeinsam in einem df
  # damit geom_text_repel() alle
  # Labels zusammen platziert
  # -> kein Überlappen mehr!
  # ------------------------------------------
  d_labels <- d %>%
    group_by(party_harm) %>%
    filter(year == max(year)) %>%
    slice(1) %>%
    ungroup()

  parties <- unique(d$party_harm)
  cols    <- get_colors(parties,
                        party_colors)

  y_limits <- if (var == "eu_position") {
    c(1, 7) } else { c(0, 10) }
  y_breaks <- if (var == "eu_position") {
    seq(1, 7, by = 1)
  } else { seq(0, 10, by = 2) }

  x_min <- min(d$year, na.rm = TRUE)
  x_max <- max(d$year, na.rm = TRUE) + 3

  d_prominent <- d %>% filter(prominent)
  d_minor     <- d %>% filter(!prominent)

  ggplot() +

    # Kleine Parteien: dünn + verblasst
    geom_line(
      data = d_minor,
      aes(
        x     = year,
        y     = .data[[var]],
        color = party_harm,
        group = party_harm
      ),
      linewidth = 0.4,
      alpha     = 0.25,
      linetype  = "dashed"
    ) +
    geom_point(
      data = d_minor,
      aes(
        x     = year,
        y     = .data[[var]],
        color = party_harm
      ),
      size  = 1.5,
      alpha = 0.25
    ) +

    # Prominente Parteien: fett + klar
    geom_line(
      data = d_prominent,
      aes(
        x     = year,
        y     = .data[[var]],
        color = party_harm,
        group = party_harm
      ),
      linewidth = 1.1,
      alpha     = 1.0
    ) +
    geom_point(
      data = d_prominent,
      aes(
        x     = year,
        y     = .data[[var]],
        color = party_harm
      ),
      size  = 2.8,
      alpha = 1.0
    ) +

    # ------------------------------------------
  # ALLE Labels in EINER geom_text_repel()
  # Instanz damit prominent + minor
  # gemeinsam platziert werden
  # -> kein Überlappen zwischen
  #    den Gruppen ✓
  # fontface über aes() gesteuert:
  # prominent = bold, minor = plain
  # ------------------------------------------
  geom_text_repel(
    data = d_labels,
    aes(
      x        = year,
      y        = .data[[var]],
      label    = party_harm,
      color    = party_harm,
      fontface = ifelse(
        prominent, "bold", "plain"
      ),
      alpha    = ifelse(
        prominent, 1.0, 0.5
      ),
      size     = ifelse(
        prominent, 3.5, 2.8
      )
    ),
    direction          = "y",
    hjust              = 0,
    nudge_x            = 0.3,
    segment.size       = 0.3,
    segment.color      = "grey60",
    box.padding        = 0.35,
    point.padding      = 0.3,
    min.segment.length = 0,
    show.legend        = FALSE,
    max.overlaps       = 30,
    xlim               = c(
      max(d$year) + 0.5,
      x_max
    )
  ) +

    scale_color_manual(
      values = cols,
      guide  = "none"
    ) +
    scale_alpha_identity() +
    scale_size_identity() +
    scale_x_continuous(
      limits = c(x_min, x_max),
      breaks = sort(unique(d$year))
    ) +
    scale_y_continuous(
      limits = y_limits,
      breaks = y_breaks
    ) +

    labs(
      title    = paste0(
        var_desc$label,
        " — ",
        fullname,
        " (alle CHES-Wellen)"
      ),
      subtitle = paste0(
        "Chapel Hill Expert Survey (CHES). ",
        "Expertenbasierte Schätzungen ",
        "der Parteipositionen."
      ),
      caption  = paste0(
        var_desc$caption,
        "\nJahre entsprechen den CHES-",
        "Erhebungswellen ",
        "(1999, 2002, 2006, 2010, ",
        "2014, 2019, 2024). ",
        "Durchgezogene Linien = Parteien ",
        "mit \u2265 3 Datenpunkten. ",
        "Gestrichelte Linien = Parteien ",
        "mit < 3 Datenpunkten."
      ),
      x = NULL,
      y = paste0(
        var_desc$label,
        " [",
        paste(y_limits,
              collapse = "–"),
        "]"
      )
    ) +

    theme_minimal(base_size = 14) +
    theme(
      plot.title    = element_text(
        face = "bold", size = 15
      ),
      plot.subtitle = element_text(
        size  = 11,
        color = "grey40"
      ),
      plot.caption  = element_text(
        size       = 8,
        color      = "grey50",
        hjust      = 0,
        face       = "italic",
        lineheight = 1.4
      ),
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_blank(),
      axis.text.x        = element_text(
        angle = 45, hjust = 1
      ),
      plot.margin = margin(
        10, 120, 10, 10
      )
    )
}

###############################################################################
## 8) SCATTER + DRIFT PLOTS ERSTELLEN
###############################################################################

cat("\n============================================================\n")
cat("Scatter + Drift Plots\n")
cat("============================================================\n")

scatter_pairs <- list(
  list(
    var_x = "lrgen",
    var_y = "galtan",
    tag   = "lrgen_galtan"
  ),
  list(
    var_x = "eu_salience",
    var_y = "eu_dissent",
    tag   = "eu_salience_dissent"
  )
)

# Wird sowohl fuer die Einzeloutputs als auch fuer die spaeteren Sammel-PDFs
# benoetigt und muss deshalb vor der ersten Laenderschleife definiert sein.
timeseries_vars <- c(
  "lrgen",
  "lrecon",
  "galtan",
  "galtan_salience",
  "eu_position",
  "eu_dissent",
  "civlib_laworder",
  "sociallifestyle",
  "immigrate_policy",
  "multiculturalism",
  "nationalism"
)

for (ctry in countries) {

  cat(sprintf("\n--- %s Scatter ---\n",
              ctry))
  years_ctry <- scatter_years[[ctry]]

  # Einzelne Jahresplots
  for (yr in years_ctry) {
    for (sp in scatter_pairs) {

      if (!sp$var_x %in% names(ches) ||
          !sp$var_y %in% names(ches)) {
        cat(sprintf(
          "  ⚠ Variable fehlt: %s/%s\n",
          sp$var_x, sp$var_y
        ))
        next
      }

      p <- make_scatter(
        df         = ches,
        ctry       = ctry,
        yr         = yr,
        var_x      = sp$var_x,
        var_y      = sp$var_y,
        var_x_desc = var_descriptions[[
          sp$var_x
        ]],
        var_y_desc = var_descriptions[[
          sp$var_y
        ]]
      )

      if (is.null(p)) next

      path <- file.path(
        DIR_OUT, ctry, "scatter",
        sprintf(
          "CHES_%s_%d_%s.png",
          ctry, yr, sp$tag
        )
      )
      ggsave(
        path,
        plot   = p,
        width  = 10,
        height = 9,
        dpi    = 300,
        bg     = "white"
      )
      cat(sprintf(
        "  ✓ %s\n", basename(path)
      ))
    }
  }

  ###############################################################################
  ## 8B) PDF: SCATTER + DRIFT
  ##     je Land alle Plots gesammelt
  ##     -> direkt nach der
  ##        for(ctry) Schleife
  ##        in Abschnitt 8
  ###############################################################################

  cat("\n============================================================\n")
  cat("PDF Scatter + Drift\n")
  cat("============================================================\n")

  for (ctry in countries) {

    cat(sprintf("\n--- %s ---\n", ctry))

    years_ctry <- scatter_years[[ctry]]

    # Alle Scatter + Drift Plots
    # neu rendern für PDF
    plot_list_scatter <- list()

    # Einzelne Jahresplots
    for (yr in years_ctry) {
      for (sp in scatter_pairs) {

        if (!sp$var_x %in% names(ches) ||
            !sp$var_y %in% names(ches)) next

        p <- make_scatter(
          df         = ches,
          ctry       = ctry,
          yr         = yr,
          var_x      = sp$var_x,
          var_y      = sp$var_y,
          var_x_desc = var_descriptions[[
            sp$var_x
          ]],
          var_y_desc = var_descriptions[[
            sp$var_y
          ]]
        )

        if (!is.null(p)) {
          key <- sprintf(
            "%d_%s", yr, sp$tag
          )
          plot_list_scatter[[key]] <- p
        }
      }
    }

    # Drift Plots
    for (sp in scatter_pairs) {

      if (!sp$var_x %in% names(ches) ||
          !sp$var_y %in% names(ches)) next

      p <- make_scatter_drift(
        df         = ches,
        ctry       = ctry,
        years      = years_ctry,
        var_x      = sp$var_x,
        var_y      = sp$var_y,
        var_x_desc = var_descriptions[[
          sp$var_x
        ]],
        var_y_desc = var_descriptions[[
          sp$var_y
        ]]
      )

      if (!is.null(p)) {
        key <- sprintf(
          "DRIFT_%s", sp$tag
        )
        plot_list_scatter[[key]] <- p
      }
    }

    # PDF speichern
    pdf_path <- file.path(
      DIR_OUT, ctry,
      sprintf(
        "CHES_%s_scatter_all.pdf",
        ctry
      )
    )

    pdf(
      pdf_path,
      width  = 11,
      height = 10,
      paper  = "special"
    )
    for (p_pdf in plot_list_scatter) {
      print(p_pdf)
    }
    dev.off()

    cat(sprintf(
      "  ✓ %s (%d Plots)\n",
      basename(pdf_path),
      length(plot_list_scatter)
    ))
  }

  ###############################################################################
  ## 9B) PDF: ZEITREIHEN
  ##     je Land alle Plots gesammelt
  ##     -> direkt nach der
  ##        for(ctry) Schleife
  ##        in Abschnitt 9
  ###############################################################################

  cat("\n============================================================\n")
  cat("PDF Zeitreihen\n")
  cat("============================================================\n")

  for (ctry in countries) {

    cat(sprintf("\n--- %s ---\n", ctry))

    plot_list_ts <- list()

    for (var in timeseries_vars) {

      if (!var %in% names(ches)) next

      p <- make_timeseries(
        df       = ches,
        ctry     = ctry,
        var      = var,
        var_desc = var_descriptions[[var]]
      )

      if (!is.null(p)) {
        plot_list_ts[[var]] <- p
      }
    }

    pdf_path <- file.path(
      DIR_OUT, ctry,
      sprintf(
        "CHES_%s_timeseries_all.pdf",
        ctry
      )
    )

    pdf(
      pdf_path,
      width  = 14,
      height = 7,
      paper  = "special"
    )
    for (p_pdf in plot_list_ts) {
      print(p_pdf)
    }
    dev.off()

    cat(sprintf(
      "  ✓ %s (%d Plots)\n",
      basename(pdf_path),
      length(plot_list_ts)
    ))
  }

  # Drift Plots
  cat(sprintf(
    "\n--- %s Drift ---\n", ctry
  ))

  for (sp in scatter_pairs) {

    if (!sp$var_x %in% names(ches) ||
        !sp$var_y %in% names(ches)) next

    p <- make_scatter_drift(
      df         = ches,
      ctry       = ctry,
      years      = years_ctry,
      var_x      = sp$var_x,
      var_y      = sp$var_y,
      var_x_desc = var_descriptions[[
        sp$var_x
      ]],
      var_y_desc = var_descriptions[[
        sp$var_y
      ]]
    )

    if (is.null(p)) next

    yr_tag <- paste(
      range(years_ctry),
      collapse = "_"
    )

    path <- file.path(
      DIR_OUT, ctry, "scatter",
      sprintf(
        "CHES_%s_DRIFT_%s_%s.png",
        ctry, sp$tag, yr_tag
      )
    )
    ggsave(
      path,
      plot   = p,
      width  = CHES_DRIFT_WIDTH_IN,
      height = CHES_DRIFT_HEIGHT_IN,
      dpi    = DISS_FIGURE$dpi,
      bg     = "white"
    )
    cat(sprintf(
      "  ✓ %s\n", basename(path)
    ))
  }
}

###############################################################################
## 9) ZEITREIHEN PLOTS ERSTELLEN
###############################################################################

cat("\n============================================================\n")
cat("Zeitreihen Plots\n")
cat("============================================================\n")

for (ctry in countries) {

  cat(sprintf(
    "\n--- %s Zeitreihen ---\n", ctry
  ))

  for (var in timeseries_vars) {

    if (!var %in% names(ches)) {
      cat(sprintf(
        "  ⚠ Variable fehlt: %s\n", var
      ))
      next
    }

    p <- make_timeseries(
      df       = ches,
      ctry     = ctry,
      var      = var,
      var_desc = var_descriptions[[var]]
    )

    if (is.null(p)) {
      cat(sprintf(
        "  ⚠ Kein Plot: %s\n", var
      ))
      next
    }

    path <- file.path(
      DIR_OUT, ctry, "timeseries",
      sprintf(
        "CHES_%s_TS_%s.png",
        ctry, var
      )
    )
    ggsave(
      path,
      plot   = p,
      width  = 14,
      height = 7,
      dpi    = 300,
      bg     = "white"
    )
    cat(sprintf(
      "  ✓ %s\n", basename(path)
    ))
  }
}

###############################################################################
## 8B) PDF: SCATTER + DRIFT
##     je Land alle Plots gesammelt
##     -> direkt nach der
##        for(ctry) Schleife
##        in Abschnitt 8
###############################################################################

cat("\n============================================================\n")
cat("PDF Scatter + Drift\n")
cat("============================================================\n")

for (ctry in countries) {

  cat(sprintf("\n--- %s ---\n", ctry))

  years_ctry <- scatter_years[[ctry]]

  # Alle Scatter + Drift Plots
  # neu rendern für PDF
  plot_list_scatter <- list()

  # Einzelne Jahresplots
  for (yr in years_ctry) {
    for (sp in scatter_pairs) {

      if (!sp$var_x %in% names(ches) ||
          !sp$var_y %in% names(ches)) next

      p <- make_scatter(
        df         = ches,
        ctry       = ctry,
        yr         = yr,
        var_x      = sp$var_x,
        var_y      = sp$var_y,
        var_x_desc = var_descriptions[[
          sp$var_x
        ]],
        var_y_desc = var_descriptions[[
          sp$var_y
        ]]
      )

      if (!is.null(p)) {
        key <- sprintf(
          "%d_%s", yr, sp$tag
        )
        plot_list_scatter[[key]] <- p
      }
    }
  }

  # Drift Plots
  for (sp in scatter_pairs) {

    if (!sp$var_x %in% names(ches) ||
        !sp$var_y %in% names(ches)) next

    p <- make_scatter_drift(
      df         = ches,
      ctry       = ctry,
      years      = years_ctry,
      var_x      = sp$var_x,
      var_y      = sp$var_y,
      var_x_desc = var_descriptions[[
        sp$var_x
      ]],
      var_y_desc = var_descriptions[[
        sp$var_y
      ]]
    )

    if (!is.null(p)) {
      key <- sprintf(
        "DRIFT_%s", sp$tag
      )
      plot_list_scatter[[key]] <- p
    }
  }

  # PDF speichern
  pdf_path <- file.path(
    DIR_OUT, ctry,
    sprintf(
      "CHES_%s_scatter_all.pdf",
      ctry
    )
  )

  pdf(
    pdf_path,
    width  = 11,
    height = 10,
    paper  = "special"
  )
  for (p_pdf in plot_list_scatter) {
    print(p_pdf)
  }
  dev.off()

  cat(sprintf(
    "  ✓ %s (%d Plots)\n",
    basename(pdf_path),
    length(plot_list_scatter)
  ))
}

###############################################################################
## 9B) PDF: ZEITREIHEN
##     je Land alle Plots gesammelt
##     -> direkt nach der
##        for(ctry) Schleife
##        in Abschnitt 9
###############################################################################

cat("\n============================================================\n")
cat("PDF Zeitreihen\n")
cat("============================================================\n")

for (ctry in countries) {

  cat(sprintf("\n--- %s ---\n", ctry))

  plot_list_ts <- list()

  for (var in timeseries_vars) {

    if (!var %in% names(ches)) next

    p <- make_timeseries(
      df       = ches,
      ctry     = ctry,
      var      = var,
      var_desc = var_descriptions[[var]]
    )

    if (!is.null(p)) {
      plot_list_ts[[var]] <- p
    }
  }

  pdf_path <- file.path(
    DIR_OUT, ctry,
    sprintf(
      "CHES_%s_timeseries_all.pdf",
      ctry
    )
  )

  pdf(
    pdf_path,
    width  = 14,
    height = 7,
    paper  = "special"
  )
  for (p_pdf in plot_list_ts) {
    print(p_pdf)
  }
  dev.off()

  cat(sprintf(
    "  ✓ %s (%d Plots)\n",
    basename(pdf_path),
    length(plot_list_ts)
  ))
}
###############################################################################
## 10) FERTIG
###############################################################################

cat("\n============================================================\n")
cat("Fertig.\n\n")
cat("Outputs:\n")
for (ctry in countries) {
  n_scatter <- length(scatter_years[[ctry]]) *
    length(scatter_pairs)
  n_drift   <- length(scatter_pairs)
  cat(sprintf(
    "  outputs/ches/%s/\n", ctry
  ))
  cat(sprintf(
    "    scatter/     (%d Einzel + %d Drift)\n",
    n_scatter, n_drift
  ))
  cat(sprintf(
    "    timeseries/  (%d Plots)\n",
    length(timeseries_vars)
  ))
}
cat("============================================================\n")
# @ende

# kontext-11  Stimmenanteile und Parteifamilien ----
# @schritt kontext-11
# ==============================================================================
# Populistischer Zeitgeist auf der Parteienebene
# The PopuList 4.0 + POPPA 2018/2023
# ==============================================================================
#
# Ziel
# ----
# Das Skript operationalisiert vier voneinander zu trennende Aspekte eines
# parteipolitischen "populistischen Zeitgeists":
#
#   1. elektorale Reichweite populistischer Parteien (The PopuList),
#   2. Intensitaet populistischer Merkmale bei Parteien (POPPA),
#   3. Diffusion populistischer Merkmale ausserhalb der von der PopuList als
#      populistisch klassifizierten Parteien (Verknuepfung beider Datensaetze).
#   4. Stimmengewichtete Verschiebung des gesamten Parteienangebots und der
#      nichtpopulistischen, nicht-radikalen Mainstreamparteien (ParlGov).
#   5. Differenzierung von Positionsintensitaet, elektoraler Reichweite und
#      Zusammensetzung in drei Segmenten des Parteienangebots.
#
# Es handelt sich um deskriptive Kontextanalysen des parteipolitischen Angebots.
# Aus ihnen werden keine Aussagen ueber individuelle Einstellungen oder
# kausale Wirkungen von Parteien auf Waehlerinnen und Waehler abgeleitet.
#
# Outputs
# -------
# outputs/party_populism_zeitgeist/
#   data/    aufbereitete Analysedaten
#   tables/  Ergebnistabellen und Matching-Diagnostik
#   plots/   harmonisierte PNG-Abbildungen
#   logs/    kompakter Lauf- und Plausibilitaetsbericht
#
# Das Skript veraendert keine QMD-Dateien.


# 0. Projektwurzel und Pakete ---------------------------------------------------

find_project_root <- function(start = getwd()) {
  current <- normalizePath(start, mustWork = TRUE)
  repeat {
    if (file.exists(file.path(current, "DISS_2026.Rproj"))) return(current)
    parent <- dirname(current)
    if (identical(parent, current)) break
    current <- parent
  }
  stop("Projektwurzel mit DISS_2026.Rproj nicht gefunden.", call. = FALSE)
}

PROJECT_ROOT <- find_project_root()

required_packages <- c(
  "dplyr", "tidyr", "readr", "stringr", "forcats", "purrr",
  "ggplot2", "ggrepel", "scales", "ragg"
)
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages)) {
  stop(
    "Folgende Pakete fehlen: ", paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
  library(forcats)
  library(purrr)
  library(ggplot2)
})

source(file.path(PROJECT_ROOT, "analysis", "_figure_style.R"))
source(file.path(PROJECT_ROOT, "analysis", "party_populism", "_classification_overrides.R"))
options(readr.show_col_types = FALSE, scipen = 999)


# 1. Pfade und Konstanten -------------------------------------------------------

RAW_ROOT <- file.path(PROJECT_ROOT, "data", "raw", "party_populism")
POPULIST_ROOT <- file.path(RAW_ROOT, "populist_v4", "data")
POPPA_ROOT <- file.path(RAW_ROOT, "poppa_2023_dataverse_v3", "data")

OUT_ROOT <- file.path(PROJECT_ROOT, "outputs", "party_populism_zeitgeist")
OUT_DATA <- file.path(OUT_ROOT, "data")
OUT_TABLES <- file.path(OUT_ROOT, "tables")
OUT_PLOTS <- file.path(OUT_ROOT, "plots")
OUT_LOGS <- file.path(OUT_ROOT, "logs")

invisible(lapply(
  c(OUT_ROOT, OUT_DATA, OUT_TABLES, OUT_PLOTS, OUT_LOGS),
  dir.create,
  recursive = TRUE,
  showWarnings = FALSE
))

input_files <- c(
  populist_classification = file.path(POPULIST_ROOT, "The_PopuList_4.0.csv"),
  populist_country_year = file.path(POPULIST_ROOT, "P.csv"),
  populist_europe = file.path(POPULIST_ROOT, "G_long.csv"),
  poppa_integrated = file.path(POPPA_ROOT, "poppa_integrated_v2.rds"),
  poppa_wave1 = file.path(POPPA_ROOT, "poppa1_v2.rds"),
  poppa_wave2 = file.path(POPPA_ROOT, "poppa2_v2.rds"),
  partyfacts_mapping = file.path(
    RAW_ROOT, "partyfacts", "partyfacts-mapping.csv"
  ),
  parlgov_elections = file.path(
    PROJECT_ROOT, "data", "raw", "ParlGov", "view_election.csv"
  )
)
missing_inputs <- input_files[!file.exists(input_files)]
if (length(missing_inputs)) {
  stop(
    "Eingabedateien fehlen:\n", paste(missing_inputs, collapse = "\n"),
    call. = FALSE
  )
}

case_context <- tibble::tribble(
  ~country_short, ~case_year, ~case_label,
  "AUT",          2017L,      "Österreich 2017",
  "DEU",          2021L,      "Deutschland 2021",
  "GRC",          2019L,      "Griechenland 2019"
)
case_order <- case_context$case_label
case_vline_data <- case_context |>
  mutate(case_label = factor(case_label, levels = case_order))
case_country_labels <- c(
  AUT = "Österreich",
  DEU = "Deutschland",
  GRC = "Griechenland"
)

populist_type_levels <- c(
  "Populistisch-radikal links",
  "Nur populistisch",
  "Populistisch-radikal rechts"
)
populist_type_colors <- c(
  "Populistisch-radikal links" = "#2B6CB0",
  "Nur populistisch" = "#767676",
  "Populistisch-radikal rechts" = "#C43C39"
)

comparison_levels <- c(
  "PopuList: populistisch",
  "Nicht populistisch klassifiziert:\nradikale Parteifamilie",
  "Nicht populistisch klassifiziert:\nübrige Parteifamilie"
)
comparison_colors <- c(
  "PopuList: populistisch" = "#C43C39",
  "Nicht populistisch klassifiziert:\nradikale Parteifamilie" = "#8064A2",
  "Nicht populistisch klassifiziert:\nübrige Parteifamilie" = "#5B8E7D"
)
comparison_legend_labels <- c(
  "PopuList: populistisch" = "Populistisch",
  "Nicht populistisch klassifiziert:\nradikale Parteifamilie" =
    "Radikal, nicht populistisch",
  "Nicht populistisch klassifiziert:\nübrige Parteifamilie" =
    "Übrige nichtpopulistische Parteien"
)

# Dreiteilung fuer die Zeitgeist-Diagnose. Die dritte Gruppe ist zunaechst ein
# vollstaendiger Residualbereich; der engere Mainstream wird weiterhin separat
# ueber die Fuenf-Prozent-Schwelle operationalisiert.
party_group_levels <- c(
  "Populistische Parteien",
  "Radikale, nicht populistische Parteien",
  "Übrige nichtpopulistische Parteien"
)
party_group_colors <- c(
  "Populistische Parteien" = "#C43C39",
  "Radikale, nicht populistische Parteien" = "#8064A2",
  "Übrige nichtpopulistische Parteien" = "#5B8E7D"
)

wave_labels <- c(`2018` = "2018", `2023` = "2023")

# Parteien, die an den drei Untersuchungswahlen teilnahmen. Die Stimmenanteile
# dienen ausschließlich dazu, in dichten POPPA-Abbildungen die wichtigsten
# Parteien reproduzierbar auszuwählen; sie werden nicht mit POPPA verrechnet.
case_party_election <- tibble::tribble(
  ~country_short, ~party_short,  ~case_vote_share,
  "AUT",          "ÖVP",                  31.47,
  "AUT",          "SPÖ",                  26.86,
  "AUT",          "FPÖ",                  25.97,
  "AUT",          "NEOS",                  5.30,
  "AUT",          "PILZ",                  4.41,
  "AUT",          "Grüne",                 3.80,
  "DEU",          "SPD",                  25.74,
  "DEU",          "CDU",                  18.90,
  "DEU",          "B90/Grüne",            14.75,
  "DEU",          "FDP",                  11.45,
  "DEU",          "AfD",                  10.34,
  "DEU",          "CSU",                   5.17,
  "DEU",          "Linke",                 4.89,
  "GRC",          "ND",                   39.85,
  "GRC",          "SYRIZA",               31.53,
  "GRC",          "PASOK-KINAL",           8.10,
  "GRC",          "KKE",                   5.30,
  "GRC",          "EL",                    3.70,
  "GRC",          "MeRA25",                3.44,
  "GRC",          "XA",                    2.93
)

classification_axis_labels <- c(
  "PopuList: populistisch" = "PopuList:\npopulistisch",
  "Nicht populistisch klassifiziert:\nradikale Parteifamilie" =
    "Nicht populistisch:\nradikale Parteifamilie",
  "Nicht populistisch klassifiziert:\nübrige Parteifamilie" =
    "Nicht populistisch:\nübrige Parteifamilie"
)

full_party_type_levels <- c("Andere Parteien", populist_type_levels)
full_party_type_colors <- c(
  "Andere Parteien" = "#D9D9D9",
  populist_type_colors
)


# 2. Hilfsfunktionen ------------------------------------------------------------

normalize_party_name <- function(x) {
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT")
  x[is.na(x)] <- ""
  x |>
    tolower() |>
    stringr::str_replace_all("[^a-z0-9]", "")
}

classification_at_year <- function(flag, start, end, year) {
  !is.na(flag) & flag == 1 &
    !is.na(start) & !is.na(end) &
    year >= start & year <= end
}

safe_mean <- function(x) {
  if (all(is.na(x))) return(NA_real_)
  mean(x, na.rm = TRUE)
}

safe_median <- function(x) {
  if (all(is.na(x))) return(NA_real_)
  median(x, na.rm = TRUE)
}

safe_quantile <- function(x, probability) {
  if (all(is.na(x))) return(NA_real_)
  unname(stats::quantile(x, probs = probability, na.rm = TRUE))
}

safe_weighted_mean <- function(x, weights) {
  valid <- !is.na(x) & !is.na(weights) & weights > 0
  if (!any(valid)) return(NA_real_)
  stats::weighted.mean(x[valid], weights[valid])
}

theme_party_populism <- function() {
  theme_minimal(base_size = 14) +
    theme(
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.title = element_text(face = "bold", hjust = 0),
      plot.subtitle = element_text(hjust = 0, color = "grey30"),
      plot.caption = element_text(hjust = 0, lineheight = 1.08, color = "grey30"),
      strip.text = element_text(face = "bold", hjust = 0),
      strip.placement = "outside",
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      legend.position = "top",
      legend.title = element_blank(),
      legend.justification = "left",
      plot.margin = margin(8, 10, 8, 8)
    )
}

save_analysis_plot <- function(plot, filename, height_mm) {
  save_dissertation_figure(
    plot = plot,
    filename = file.path(OUT_PLOTS, filename),
    width_mm = 155,
    height_mm = height_mm,
    dpi = 600,
    harmonize_text_sizes = TRUE,
    harmonize_text_geoms = TRUE,
    also_pdf = FALSE,
    bg = "white"
  )
}

round_numeric <- function(data, digits = 3L) {
  data |>
    mutate(across(where(is.numeric), ~ round(.x, digits)))
}


# 3. Daten einlesen -------------------------------------------------------------

populist_classification <- readr::read_delim(
  input_files[["populist_classification"]],
  delim = ";",
  locale = locale(encoding = "UTF-8"),
  trim_ws = TRUE,
  show_col_types = FALSE
) |>
  mutate(pl_row_id = row_number())

populist_country_year <- readr::read_csv(
  input_files[["populist_country_year"]],
  show_col_types = FALSE
) |>
  rename(country_short = country_code)

populist_europe_official <- readr::read_csv(
  input_files[["populist_europe"]],
  show_col_types = FALSE
)

poppa <- readRDS(input_files[["poppa_integrated"]]) |>
  as_tibble() |>
  mutate(
    wave_year = if_else(str_detect(wave, "2018"), 2018L, 2023L),
    pp_row_id = row_number(),
    country = as.character(country),
    country_short = as.character(country_short),
    party_short = as.character(party_short),
    party_name_english = as.character(party_name_english),
    key_short = normalize_party_name(party_short),
    key_english = normalize_party_name(party_name_english),
    key_original = normalize_party_name(party_name_original)
  )

poppa_wave1 <- readRDS(input_files[["poppa_wave1"]]) |>
  as_tibble()

poppa_wave2 <- readRDS(input_files[["poppa_wave2"]]) |>
  as_tibble()

partyfacts_mapping <- readr::read_csv(
  input_files[["partyfacts_mapping"]],
  show_col_types = FALSE,
  guess_max = 50000
)

parlgov_elections <- readr::read_csv(
  input_files[["parlgov_elections"]],
  show_col_types = FALSE
) |>
  filter(election_type == "parliament") |>
  mutate(election_date = as.Date(election_date))


# 4. PopuList: europaeische und fallbezogene Zeitreihen -------------------------

populist_country_year_source <- populist_country_year
populist_country_year <- apply_project_vote_classification(populist_country_year, parlgov_elections)
populist_europe_project <- project_europe_vote_classification(
  populist_europe_official, populist_country_year_source, populist_country_year)

populist_europe_population <- populist_europe_project |>
  filter(party %in% c(
    "far-left populist", "populist", "far-right populist"
  )) |>
  transmute(
    year = as.integer(year),
    weighting = "Bevölkerungsgewichtet",
    populist_type = recode(
      party,
      `far-left populist` = "Populistisch-radikal links",
      populist = "Nur populistisch",
      `far-right populist` = "Populistisch-radikal rechts"
    ),
    vote_share = as.numeric(vote_share)
  )

populist_europe_equal <- populist_country_year |>
  group_by(year) |>
  summarise(
    `Populistisch-radikal links` = safe_mean(left_populist_votes),
    `Nur populistisch` = safe_mean(populist_votes),
    `Populistisch-radikal rechts` = safe_mean(right_populist_votes),
    n_countries = sum(!is.na(c2_populist_votes)),
    .groups = "drop"
  ) |>
  pivot_longer(
    cols = all_of(populist_type_levels),
    names_to = "populist_type",
    values_to = "vote_share"
  ) |>
  mutate(weighting = "Länder gleich gewichtet") |>
  select(year, weighting, populist_type, vote_share, n_countries)

country_coverage <- populist_europe_equal |>
  distinct(year, n_countries)

populist_europe_population <- populist_europe_population |>
  left_join(country_coverage, by = "year")

populist_europe_annual <- bind_rows(
  populist_europe_population,
  populist_europe_equal
) |>
  mutate(
    vote_share = coalesce(vote_share, 0),
    weighting = factor(
      weighting,
      levels = c("Bevölkerungsgewichtet", "Länder gleich gewichtet")
    ),
    populist_type = factor(populist_type, levels = populist_type_levels)
  ) |>
  group_by(year, weighting) |>
  mutate(total_populist_vote_share = sum(vote_share, na.rm = TRUE)) |>
  ungroup()

populist_europe_full <- bind_rows(
  populist_europe_annual |>
    transmute(year, weighting, party_type = as.character(populist_type), vote_share),
  populist_europe_annual |>
    distinct(year, weighting, total_populist_vote_share) |>
    transmute(
      year,
      weighting,
      party_type = "Andere Parteien",
      vote_share = pmax(0, 100 - total_populist_vote_share)
    )
) |>
  mutate(party_type = factor(party_type, levels = full_party_type_levels))

period_breaks <- c(1993, 2000, 2010, 2020, 2027)
period_labels <- c("1993-1999", "2000-2009", "2010-2019", "2020-2026")

populist_europe_periods <- populist_europe_annual |>
  mutate(
    period = cut(
      year,
      breaks = period_breaks,
      labels = period_labels,
      right = FALSE
    )
  ) |>
  filter(!is.na(period)) |>
  group_by(weighting, period, populist_type) |>
  summarise(
    mean_annual_vote_share = mean(vote_share, na.rm = TRUE),
    .groups = "drop"
  ) |>
  group_by(weighting, period) |>
  mutate(
    mean_annual_total_populist_vote_share = sum(mean_annual_vote_share)
  ) |>
  ungroup()

populist_cases_annual <- populist_country_year |>
  semi_join(case_context, by = "country_short") |>
  left_join(case_context, by = "country_short") |>
  transmute(
    country_short,
    case_label,
    case_year,
    year = as.integer(year),
    `Populistisch-radikal links` = left_populist_votes,
    `Nur populistisch` = populist_votes,
    `Populistisch-radikal rechts` = right_populist_votes,
    total_populist_vote_share = c2_populist_votes
  ) |>
  pivot_longer(
    cols = all_of(populist_type_levels),
    names_to = "populist_type",
    values_to = "vote_share"
  ) |>
  mutate(
    vote_share = coalesce(vote_share, 0),
    case_label = factor(case_label, levels = case_order),
    populist_type = factor(populist_type, levels = populist_type_levels)
  )

populist_cases_full <- bind_rows(
  populist_cases_annual |>
    transmute(
      country_short, case_label, case_year, year,
      party_type = as.character(populist_type), vote_share
    ),
  populist_cases_annual |>
    distinct(
      country_short, case_label, case_year, year,
      total_populist_vote_share
    ) |>
    transmute(
      country_short, case_label, case_year, year,
      party_type = "Andere Parteien",
      vote_share = pmax(0, 100 - total_populist_vote_share)
    )
) |>
  mutate(
    case_label = factor(case_label, levels = case_order),
    party_type = factor(party_type, levels = full_party_type_levels)
  )

case_election_context <- populist_country_year |>
  inner_join(case_context, by = "country_short") |>
  filter(year == case_year) |>
  transmute(
    country_short,
    case_label,
    case_year,
    populist_radical_left = left_populist_votes,
    populist_only = populist_votes,
    populist_radical_right = right_populist_votes,
    total_populist = c2_populist_votes,
    far_left_not_populist = left_votes,
    far_right_not_populist = right_votes
  )


# 5. POPPA mit der PopuList verknuepfen ----------------------------------------
#
# Matching-Hierarchie:
#   1. Land + PartyFacts-ID,
#   2. Land + normalisiertes Parteikuerzel,
#   3. Land + normalisierter englischer Parteiname.
#
# Namensmatches werden nur verwendet, wenn der jeweilige Schluessel innerhalb
# eines Landes in der PopuList eindeutig ist. Dadurch bleiben die automatisch
# erzeugten Matches konservativ und nachpruefbar.

pl_ranked <- populist_classification |>
  mutate(
    key_short = normalize_party_name(party_name_short),
    key_english = normalize_party_name(party_name_english),
    in_parliament_rank = if_else(is.na(in_parliament), -1, in_parliament),
    populist_rank = if_else(is.na(populist), -1, populist)
  ) |>
  arrange(country_name, desc(in_parliament_rank), desc(populist_rank), pl_row_id)

id_lookup <- pl_ranked |>
  filter(!is.na(partyfacts_id)) |>
  distinct(country_name, partyfacts_id, .keep_all = TRUE) |>
  transmute(
    country = country_name,
    partyfacts_id,
    pl_row_id_by_id = pl_row_id
  )

short_lookup <- pl_ranked |>
  filter(nzchar(key_short)) |>
  add_count(country_name, key_short, name = "key_n") |>
  filter(key_n == 1L) |>
  distinct(country_name, key_short, .keep_all = TRUE) |>
  transmute(
    country = country_name,
    key_short,
    pl_row_id_by_short = pl_row_id
  )

english_lookup <- pl_ranked |>
  filter(nzchar(key_english)) |>
  add_count(country_name, key_english, name = "key_n") |>
  filter(key_n == 1L) |>
  distinct(country_name, key_english, .keep_all = TRUE) |>
  transmute(
    country = country_name,
    key_english,
    pl_row_id_by_english = pl_row_id
  )

poppa_matches <- poppa |>
  left_join(
    id_lookup,
    by = c("country", "partyfacts_id"),
    na_matches = "never"
  ) |>
  left_join(short_lookup, by = c("country", "key_short")) |>
  left_join(english_lookup, by = c("country", "key_english")) |>
  mutate(
    pl_row_id_match = coalesce(
      pl_row_id_by_id,
      pl_row_id_by_short,
      pl_row_id_by_english
    ),
    match_method = case_when(
      !is.na(pl_row_id_by_id) ~ "PartyFacts-ID",
      !is.na(pl_row_id_by_short) ~ "Parteikürzel",
      !is.na(pl_row_id_by_english) ~ "Englischer Parteiname",
      TRUE ~ "Kein PopuList-Match"
    )
  )

pl_details <- populist_classification |>
  select(
    pl_row_id,
    pl_party_name = party_name,
    pl_party_name_english = party_name_english,
    pl_party_name_short = party_name_short,
    pl_country_name = country_name,
    pl_parlgov_id = parlgov_id,
    pl_populist = populist,
    pl_populist_start = populist_start,
    pl_populist_end = populist_end,
    pl_populist_start_core = populist_startnobl,
    pl_populist_end_core = populist_endnobl,
    pl_populist_borderline = populist_bl,
    pl_farright = farright,
    pl_farright_start = farright_start,
    pl_farright_end = farright_end,
    pl_farright_start_core = farright_startnobl,
    pl_farright_end_core = farright_endnobl,
    pl_farleft = farleft,
    pl_farleft_start = farleft_start,
    pl_farleft_end = farleft_end,
    pl_farleft_start_core = farleft_startnobl,
    pl_farleft_end_core = farleft_endnobl
  )

poppa_crosswalk <- poppa_matches |>
  left_join(pl_details, by = c("pl_row_id_match" = "pl_row_id")) |>
  mutate(
    populist_broad = classification_at_year(
      pl_populist,
      pl_populist_start,
      pl_populist_end,
      wave_year
    ),
    populist_core = classification_at_year(
      pl_populist,
      pl_populist_start_core,
      pl_populist_end_core,
      wave_year
    ),
    farright_core = classification_at_year(
      pl_farright,
      pl_farright_start_core,
      pl_farright_end_core,
      wave_year
    ),
    farleft_core = classification_at_year(
      pl_farleft,
      pl_farleft_start_core,
      pl_farleft_end_core,
      wave_year
    )
  ) |>
  apply_project_poppa_classification() |>
  mutate(
    populist_class = case_when(
      populist_core & farright_core ~ "Populistisch-radikal rechts",
      populist_core & farleft_core ~ "Populistisch-radikal links",
      populist_core ~ "Nur populistisch",
      TRUE ~ "Nicht als populistisch klassifiziert"
    ),
    radical_family = family_label %in% c("Radical Right", "Radical Left"),
    comparison_group = case_when(
      populist_core ~ "PopuList: populistisch",
      radical_family ~ paste0(
        "Nicht populistisch klassifiziert:\nradikale Parteifamilie"
      ),
      TRUE ~ paste0(
        "Nicht populistisch klassifiziert:\nübrige Parteifamilie"
      )
    ),
    comparison_group = factor(comparison_group, levels = comparison_levels)
  )


# 6. POPPA: Tabellen und Zusatzanalysen ----------------------------------------

poppa_wave_summary <- poppa_crosswalk |>
  group_by(wave_year) |>
  summarise(
    n_parties = n(),
    n_countries = n_distinct(country_short),
    mean_populism = safe_mean(populism_mean),
    median_populism = safe_median(populism_mean),
    q25_populism = safe_quantile(populism_mean, 0.25),
    q75_populism = safe_quantile(populism_mean, 0.75),
    .groups = "drop"
  )

poppa_family_summary <- poppa_crosswalk |>
  group_by(wave_year, family_label) |>
  summarise(
    n_parties = sum(!is.na(populism_mean)),
    mean_populism = safe_mean(populism_mean),
    median_populism = safe_median(populism_mean),
    q25_populism = safe_quantile(populism_mean, 0.25),
    q75_populism = safe_quantile(populism_mean, 0.75),
    .groups = "drop"
  ) |>
  arrange(wave_year, desc(mean_populism))

poppa_classification_summary <- poppa_crosswalk |>
  group_by(wave_year, comparison_group) |>
  summarise(
    n_parties = sum(!is.na(populism_mean)),
    mean_populism = safe_mean(populism_mean),
    median_populism = safe_median(populism_mean),
    q25_populism = safe_quantile(populism_mean, 0.25),
    q75_populism = safe_quantile(populism_mean, 0.75),
    .groups = "drop"
  )

poppa_matched_changes <- poppa_crosswalk |>
  select(
    country, country_short, poppa_id, party_short, party_name_english,
    family_label, wave_year, populism_mean, comparison_group
  ) |>
  distinct(country_short, poppa_id, wave_year, .keep_all = TRUE) |>
  group_by(country_short, poppa_id) |>
  filter(n_distinct(wave_year) == 2L) |>
  ungroup() |>
  select(-comparison_group) |>
  pivot_wider(
    names_from = wave_year,
    values_from = populism_mean,
    names_prefix = "populism_"
  ) |>
  mutate(change_2018_2023 = populism_2023 - populism_2018) |>
  arrange(desc(change_2018_2023))

dimension_labels <- c(
  manichean = "Manichäisches\nPolitikverständnis",
  indivisible = "Homogenes\nVolk",
  generalwill = "Einheitlicher\nVolkswille",
  peoplecentrism = "Volkssouveränität",
  antielitism = "Anti-Elitismus"
)

poppa_dimension_case_summary <- poppa_crosswalk |>
  semi_join(case_context, by = "country_short") |>
  pivot_longer(
    cols = all_of(names(dimension_labels)),
    names_to = "dimension",
    values_to = "score"
  ) |>
  group_by(country_short, country, wave_year, dimension) |>
  summarise(
    n_parties = sum(!is.na(score)),
    mean_party_score = safe_mean(score),
    median_party_score = safe_median(score),
    .groups = "drop"
  ) |>
  mutate(
    country_short = factor(country_short, levels = case_context$country_short),
    dimension_label = factor(
      recode(dimension, !!!dimension_labels),
      levels = unname(dimension_labels)
    )
  )

poppa_case_parties <- poppa_crosswalk |>
  semi_join(case_context, by = "country_short") |>
  left_join(case_context, by = "country_short") |>
  select(
    country_short, case_label, wave_year, poppa_id, party_short,
    party_name_english, family_label, n_experts, populism_mean,
    all_of(names(dimension_labels)), match_method, populist_core,
    populist_class, comparison_group
  ) |>
  arrange(country_short, party_short, wave_year)

# POPPA-Welle 2 enthaelt zusaetzliche Merkmale, die nicht in der integrierten
# Zwei-Wellen-Datei stehen. Der Populismuswert ist mit populism_mean identisch.
poppa_2023_context <- poppa_wave2 |>
  select(
    country, country_short, poppa_id, party_short,
    democracy, compromise, positionchange, nativism,
    peoplecentrism, peopleimm
  ) |>
  left_join(
    poppa_crosswalk |>
      filter(wave_year == 2023L) |>
      select(
        country_short, poppa_id, party_name_english, family_label,
        populism_mean, comparison_group, populist_core, populist_class
      ),
    by = c("country_short", "poppa_id")
  )

context_dimension_labels <- c(
  democracy = "Bindung an demokratische\nRegeln und Normen",
  compromise = "Kompromissbereitschaft",
  nativism = "Nativismus"
)

poppa_2023_context_long <- poppa_2023_context |>
  pivot_longer(
    cols = all_of(names(context_dimension_labels)),
    names_to = "context_dimension",
    values_to = "context_score"
  ) |>
  mutate(
    context_dimension_label = factor(
      recode(context_dimension, !!!context_dimension_labels),
      levels = unname(context_dimension_labels)
    )
  ) |>
  filter(!is.na(populism_mean))

# Fallparteien für die beschrifteten Europa-Abbildungen: alle zum jeweiligen
# POPPA-Zeitpunkt von der PopuList als populistisch klassifizierten Parteien
# sowie die beiden stimmenstärksten POPPA-erfassten Parteien der jeweiligen
# Untersuchungswahl.
important_case_parties_all_waves <- poppa_crosswalk |>
  inner_join(case_party_election, by = c("country_short", "party_short")) |>
  group_by(country_short, wave_year) |>
  mutate(top_two_case_election = min_rank(desc(case_vote_share)) <= 2L) |>
  ungroup() |>
  filter(populist_core | top_two_case_election) |>
  distinct(country_short, wave_year, poppa_id, party_short) |>
  mutate(party_label = paste0(country_short, ": ", party_short))

important_case_parties <- important_case_parties_all_waves |>
  filter(wave_year == 2023L)

context_important_labels <- poppa_2023_context_long |>
  inner_join(
    important_case_parties,
    by = c("country_short", "poppa_id", "party_short")
  ) |>
  filter(!is.na(context_score))

# Je ein unmittelbar einschlaegiger Indikator fuer die drei in der
# Dissertation unterschiedenen Perspektiven. Fuer den Exklusionsindikator wird
# peopleimm umgepolt: Hohe Werte bedeuten den Ausschluss von Buergerinnen und
# Buergern mit Migrationshintergrund aus der parteilichen Vorstellung des Volkes.
perspective_indicator_labels <- c(
  peoplecentrism = "Populistisch:\nVolkssouveränität",
  exclusion_peopleimm = "Exklusionistisch:\nAusschluss aus dem Volk",
  compromise = "Pragmatisch:\nKompromissbereitschaft"
)

poppa_2023_perspective_long <- poppa_2023_context |>
  transmute(
    country,
    country_short,
    poppa_id,
    party_short,
    party_name_english,
    family_label,
    populism_mean,
    comparison_group,
    populist_core,
    peoplecentrism,
    exclusion_peopleimm = 10 - peopleimm,
    compromise
  ) |>
  pivot_longer(
    cols = all_of(names(perspective_indicator_labels)),
    names_to = "perspective_indicator",
    values_to = "indicator_score"
  ) |>
  mutate(
    perspective_indicator_label = factor(
      recode(perspective_indicator, !!!perspective_indicator_labels),
      levels = unname(perspective_indicator_labels)
    )
  ) |>
  filter(!is.na(populism_mean), !is.na(indicator_score))

perspective_important_labels <- poppa_2023_perspective_long |>
  inner_join(
    important_case_parties,
    by = c("country_short", "poppa_id", "party_short")
  )

# Für die zusätzliche Verteilungsabbildung wird je Welle, Land und
# Klassifikationsgruppe die bei der Untersuchungswahl stimmenstärkste verfügbare
# Partei beschriftet.
classification_case_labels <- poppa_crosswalk |>
  semi_join(case_context, by = "country_short") |>
  inner_join(case_party_election, by = c("country_short", "party_short")) |>
  filter(!is.na(populism_mean)) |>
  group_by(wave_year, country_short, comparison_group) |>
  slice_max(case_vote_share, n = 1L, with_ties = FALSE) |>
  ungroup() |>
  mutate(party_label = paste0(country_short, ": ", party_short))

spearman_summary <- function(data, group_label) {
  data |>
    group_by(context_dimension, context_dimension_label) |>
    summarise(
      scope = group_label,
      n_complete = sum(complete.cases(populism_mean, context_score)),
      spearman_rho = if_else(
        n_complete >= 3L,
        cor(populism_mean, context_score, method = "spearman", use = "complete.obs"),
        NA_real_
      ),
      .groups = "drop"
    )
}

poppa_2023_correlations <- bind_rows(
  spearman_summary(poppa_2023_context_long, "Alle 31 Länder"),
  poppa_2023_context_long |>
    semi_join(case_context, by = "country_short") |>
    group_split(country_short) |>
    map_dfr(function(x) {
      spearman_summary(x, unique(x$country_short))
    })
) |>
  select(scope, context_dimension, n_complete, spearman_rho)


# 6.1 Vergleichbare Angebotsmerkmale 2018 und 2023 ----------------------------
#
# democracy, compromise und saliencecult wurden erst in Welle 2 erhoben. Ein
# direkter Wellenvergleich der Abbildung 06 ist deshalb nur fuer nativism
# moeglich. Fuer die zeitliche Analyse werden hier ausschliesslich Variablen
# verwendet, die in beiden Wellen mit gleicher Richtung vorliegen. Immigration
# und Lifestyle werden so umgepolt, dass hoehere Werte bei allen Merkmalen eine
# staerker exklusionistische, autoritaere oder rechte Angebotsposition anzeigen.
# Die Merkmale werden nicht zu einem Index zusammengefasst.

exclusion_shift_labels <- c(
  nativism = "Nativismus",
  immigration_restrictive = "Restriktive\nImmigrationsposition",
  traditionalism = "Gesellschaftspolitischer\nTraditionalismus",
  laworder = "Law-and-Order-\nOrientierung",
  lroverall = "Allgemeine\nRechtsposition"
)

poppa_exclusion_supply_long <- poppa_crosswalk |>
  transmute(
    country,
    country_short,
    poppa_id,
    party_short,
    party_name_english,
    wave_year,
    comparison_group,
    nativism,
    immigration_restrictive = 10 - immigration,
    traditionalism = 10 - lifestyle,
    laworder,
    lroverall
  ) |>
  pivot_longer(
    cols = all_of(names(exclusion_shift_labels)),
    names_to = "dimension",
    values_to = "score"
  ) |>
  mutate(
    dimension_label = factor(
      recode(dimension, !!!exclusion_shift_labels),
      levels = unname(exclusion_shift_labels)
    )
  ) |>
  distinct(country_short, poppa_id, wave_year, dimension, .keep_all = TRUE)

# Fuer den Vergleich des gesamten Angebots wird die Laenderabdeckung konstant
# gehalten. Zunaechst werden Parteimittel je Land gebildet, anschliessend gehen
# die 28 in beiden Wellen enthaltenen Laender gleichgewichtet in das
# Europa-Aggregat ein.
common_poppa_countries <- poppa_exclusion_supply_long |>
  distinct(country_short, wave_year) |>
  count(country_short, name = "n_waves") |>
  filter(n_waves == 2L) |>
  pull(country_short)

poppa_exclusion_country_wave <- poppa_exclusion_supply_long |>
  filter(country_short %in% common_poppa_countries, !is.na(score)) |>
  group_by(country_short, wave_year, dimension, dimension_label) |>
  summarise(
    country_mean = safe_mean(score),
    n_parties = n(),
    .groups = "drop"
  )

poppa_exclusion_common_country_summary <- poppa_exclusion_country_wave |>
  group_by(wave_year, dimension, dimension_label) |>
  summarise(
    mean_country_score = safe_mean(country_mean),
    n_countries = n_distinct(country_short),
    n_party_observations = sum(n_parties),
    .groups = "drop"
  )

# Der Panelvergleich enthaelt pro Merkmal nur Parteien mit gueltigen Werten in
# beiden Wellen. Seine Differenzen zeigen innerhalb derselben Parteien erfolgte
# Verschiebungen; neue oder ausgeschiedene Parteien werden bewusst ausgeblendet.
poppa_exclusion_matched_changes <- poppa_exclusion_supply_long |>
  filter(!is.na(score)) |>
  select(
    country, country_short, poppa_id, party_short, party_name_english,
    dimension, dimension_label, wave_year, score
  ) |>
  pivot_wider(
    names_from = wave_year,
    values_from = score,
    names_prefix = "score_"
  ) |>
  filter(!is.na(score_2018), !is.na(score_2023)) |>
  mutate(change_2018_2023 = score_2023 - score_2018)

poppa_exclusion_matched_summary <- poppa_exclusion_matched_changes |>
  group_by(dimension, dimension_label) |>
  summarise(
    n_matched_parties = n(),
    mean_2018 = safe_mean(score_2018),
    mean_2023 = safe_mean(score_2023),
    mean_change = safe_mean(change_2018_2023),
    median_change = safe_median(change_2018_2023),
    q25_change = safe_quantile(change_2018_2023, 0.25),
    q75_change = safe_quantile(change_2018_2023, 0.75),
    .groups = "drop"
  )

poppa_nativism_wave_correlations <- poppa_crosswalk |>
  group_by(wave_year) |>
  summarise(
    n_complete = sum(complete.cases(populism_mean, nativism)),
    pearson_r = cor(
      populism_mean,
      nativism,
      use = "complete.obs",
      method = "pearson"
    ),
    spearman_rho = cor(
      populism_mean,
      nativism,
      use = "complete.obs",
      method = "spearman"
    ),
    .groups = "drop"
  )

# Dokumentiert, welche POPPA-Merkmale fuer die Exklusions- und Rechtsruckfrage
# besonders einschlaegig sind und welche davon zeitlich verglichen werden
# koennen. Die Einordnung verhindert, dass 2023-only-Variablen irrtuemlich als
# Positionsveraenderung interpretiert werden.
poppa_exclusion_variable_inventory <- tibble::tribble(
  ~variable, ~deutsche_bezeichnung, ~wellen, ~analytische_rolle,
  "nativism", "Nativismus", "2018 und 2023", "Direkter Kernindikator exklusionistischer Angebotspositionen",
  "immigration", "Unterstützung von Immigration", "2018 und 2023", "Umgepolt als Immigrationsrestriktion vergleichbar",
  "lifestyle", "Liberale versus traditionelle Lebensführung", "2018 und 2023", "Umgepolt als gesellschaftspolitischer Traditionalismus vergleichbar",
  "laworder", "Bürgerrechte versus Law-and-Order", "2018 und 2023", "Autoritär-restriktive Flankierung exklusionistischer Positionen",
  "lroverall", "Allgemeine Links-rechts-Position", "2018 und 2023", "Direkter Indikator einer allgemeinen Rechtsverschiebung",
  "eu", "Unterstützung der europäischen Integration", "2018 und 2023", "Nur ergänzend; EU-Skepsis ist nicht mit Exklusionismus gleichzusetzen",
  "indivisible", "Vorstellung eines homogenen Volkes", "2018 und 2023", "Brücke zwischen Populismus und Exklusion; keine ethnische Grenzziehung an sich",
  "generalwill", "Vorstellung eines einheitlichen Volkswillens", "2018 und 2023", "Brücke zwischen Populismus und Mehrheitsverständnis",
  "peopleimm", "Einbezug von Bürgern mit Migrationshintergrund in das Volk", "nur 2023", "Besonders direkter Indikator der symbolischen Grenze des Demos",
  "saliencecult", "Salienz kultureller Themen", "nur 2023", "Zeigt die Betonung, nicht die Richtung kultureller Positionen",
  "democracy", "Bindung an demokratische Regeln und Normen", "nur 2023", "Ergänzende Grenze zwischen exklusionistischer Position und Regelbruch",
  "compromise", "Kompromissbereitschaft", "nur 2023", "Ergänzende institutionelle Einbettung der Angebotsposition",
  "personalised", "Personalisierte Führung", "nur 2018", "Nicht fuer einen Wellenvergleich geeignet"
)


# 6.1a Links-rechts-Position und drei Angebotsmerkmale, beide POPPA-Wellen -----
# Originalvariablen gemaess poppa_codebook_v2.html:
# lroverall: 0 = links, 10 = rechts;
# nativism: 0 = nicht nativistisch, 10 = sehr nativistisch;
# immigration: 0 = gegen Immigration, 10 = fuer Immigration;
# laworder: 0 = Vorrang von Buergerrechten, 10 = Vorrang von Law-and-Order.
# Anders als immigration_restrictive in den Verschiebungsanalysen bleibt
# immigration hier ausdruecklich UNVERAENDERT. Die Auswertung ist wie in 06b
# ungewichtet; je Panel werden nur Faelle mit beiden gueltigen Werten genutzt.
# Ein fehlender Populismuswert ist kein Ausschlussgrund fuer diese Abbildungen.

lr_context_dimension_labels <- c(
  nativism = "Nativismus",
  immigration = "Unterstützung von\nEinwanderung",
  laworder = "Law-and-Order-\nOrientierung"
)

lr_context_variables <- c("lroverall", names(lr_context_dimension_labels))
stopifnot(all(lr_context_variables %in% names(poppa_crosswalk)))
stopifnot(all(vapply(
  poppa_crosswalk[lr_context_variables],
  function(x) all(is.na(x) | (is.finite(x) & x >= 0 & x <= 10)),
  logical(1)
)))

poppa_lr_context_long <- poppa_crosswalk |>
  select(
    country, country_short, poppa_id, party_short, wave_year,
    comparison_group, all_of(lr_context_variables)
  ) |>
  pivot_longer(
    cols = all_of(names(lr_context_dimension_labels)),
    names_to = "context_dimension",
    values_to = "context_score"
  ) |>
  mutate(
    context_dimension_label = factor(
      recode(context_dimension, !!!lr_context_dimension_labels),
      levels = unname(lr_context_dimension_labels)
    ),
    complete_pair = is.finite(lroverall) & is.finite(context_score)
  )

poppa_lr_context_important_labels <- poppa_lr_context_long |>
  filter(complete_pair) |>
  inner_join(
    important_case_parties_all_waves,
    by = c("country_short", "wave_year", "poppa_id", "party_short")
  )

poppa_lr_context_diagnostics <- poppa_lr_context_long |>
  group_by(wave_year, context_dimension) |>
  summarise(
    n_parties_in_wave = n(),
    n_countries_in_wave = n_distinct(country_short),
    n_complete_pairs = sum(complete_pair),
    n_missing_pairs = sum(!complete_pair),
    n_countries_plotted = n_distinct(country_short[complete_pair]),
    pearson_r = cor(lroverall, context_score, use = "complete.obs"),
    spearman_rho = cor(
      lroverall, context_score, use = "complete.obs", method = "spearman"
    ),
    .groups = "drop"
  )

# Balanciertes Parteienpanel: Verknuepfung ausschliesslich ueber Land und
# POPPA-ID (keine unscharfen Namensmatches, keine Nachfolger-Imputation).
# Je Merkmal muessen X UND Y in BEIDEN Wellen vorliegen. Somit vergleichen
# die zwei Jahrespanels exakt dieselben Parteien; zwischen Merkmalen kann n
# aufgrund fehlender Einzelwerte variieren. Die Farben und die Auswahl der
# beschrifteten Fallparteien bleiben auf dem Stand von 2018 konstant.
stopifnot(!anyDuplicated(
  poppa_crosswalk[c("country_short", "poppa_id", "wave_year")]
))
lr_context_roster_wave <- function(year) {
  poppa_crosswalk |>
    filter(wave_year == year) |>
    select(country_short, poppa_id, party_short, comparison_group) |>
    mutate(observed = TRUE) |>
    rename_with(~ paste0(.x, "_", year), -c(country_short, poppa_id))
}

poppa_lr_panel_roster <- full_join(
  lr_context_roster_wave(2018L), lr_context_roster_wave(2023L),
  by = c("country_short", "poppa_id"), relationship = "one-to-one"
) |>
  mutate(
    across(starts_with("observed_"), ~ replace_na(.x, FALSE)),
    panel_status = case_when(
      observed_2018 & observed_2023 ~ "In beiden Wellen",
      observed_2018 ~ "Nur 2018: nicht nachbeobachtet",
      TRUE ~ "Nur 2023: nicht Teil der Ausgangskohorte"
    )
  )

lr_context_panel_ids <- poppa_lr_panel_roster |>
  filter(observed_2018, observed_2023) |>
  select(country_short, poppa_id, comparison_group_2018)

poppa_lr_panel_eligibility <- poppa_lr_context_long |>
  semi_join(lr_context_panel_ids, by = c("country_short", "poppa_id")) |>
  group_by(country_short, poppa_id, context_dimension) |>
  summarise(
    valid_both_waves = n() == 2L && n_distinct(wave_year) == 2L && all(complete_pair),
    .groups = "drop"
  )

poppa_lr_panel_long <- poppa_lr_context_long |>
  inner_join(
    filter(poppa_lr_panel_eligibility, valid_both_waves),
    by = c("country_short", "poppa_id", "context_dimension"),
    relationship = "many-to-one"
  ) |>
  left_join(
    lr_context_panel_ids, by = c("country_short", "poppa_id"),
    relationship = "many-to-one"
  ) |>
  rename(comparison_group_wave = comparison_group) |>
  mutate(comparison_group = comparison_group_2018)

lr_context_panel_label_ids <- important_case_parties_all_waves |>
  filter(wave_year == 2018L) |>
  select(country_short, poppa_id, party_label)
poppa_lr_panel_important_labels <- poppa_lr_panel_long |>
  inner_join(
    lr_context_panel_label_ids, by = c("country_short", "poppa_id"),
    relationship = "many-to-one"
  )

poppa_lr_panel_diagnostics <- poppa_lr_panel_long |>
  group_by(wave_year, context_dimension) |>
  summarise(
    n_parties_baseline = sum(poppa_lr_panel_roster$observed_2018),
    n_matched_parties = nrow(lr_context_panel_ids),
    n_complete_pairs = n(),
    n_matched_excluded_missing = n_matched_parties - n_complete_pairs,
    n_countries_plotted = n_distinct(country_short),
    mean_lroverall = mean(lroverall),
    mean_context_score = mean(context_score),
    pearson_r = cor(lroverall, context_score),
    spearman_rho = cor(lroverall, context_score, method = "spearman"),
    .groups = "drop"
  )

# Direkte Veraenderungen derselben Parteien, getrennt von den Korrelationen
# innerhalb einer Welle. Positive immigration-Differenzen bedeuten weiterhin
# mehr Unterstuetzung von Einwanderung (Originalskala, nicht umgepolt).
poppa_lr_panel_changes <- poppa_lr_panel_long |>
  select(country_short, poppa_id, context_dimension, wave_year, lroverall, context_score) |>
  pivot_wider(names_from = wave_year, values_from = c(lroverall, context_score)) |>
  mutate(
    change_lroverall = lroverall_2023 - lroverall_2018,
    change_context_score = context_score_2023 - context_score_2018
  ) |>
  left_join(poppa_lr_panel_roster, by = c("country_short", "poppa_id"))

poppa_lr_panel_change_summary <- poppa_lr_panel_changes |>
  group_by(context_dimension) |>
  summarise(
    n_parties = n(),
    mean_lroverall_2018 = mean(lroverall_2018),
    mean_lroverall_2023 = mean(lroverall_2023),
    mean_change_lroverall = mean(change_lroverall),
    mean_score_2018 = mean(context_score_2018),
    mean_score_2023 = mean(context_score_2023),
    mean_change_score = mean(change_context_score),
    median_change_score = median(change_context_score),
    .groups = "drop"
  )


# 6.2 Stimmengewichtetes Parteienangebot und nichtpopulistischer Mainstream ---
#
# Die POPPA-Werte werden mit dem Stimmenanteil der jeweils letzten nationalen
# Parlamentswahl gewichtet, die bis zum Ende des Wellenjahres stattgefunden
# hatte. Dadurch beschreibt der Kennwert nicht die durchschnittliche Partei,
# sondern das wahlwirksame Angebot. Innerhalb jedes Landes werden die
# Stimmenanteile normalisiert; im Europa-Aggregat gehen die Laender anschliessend
# gleichgewichtet ein. Laender-Merkmal-Wellen mit weniger als 75 Prozent
# abgedeckten Stimmen werden in der Hauptspezifikation ausgeschlossen.
#
# "Nichtpopulistischer Mainstream" bezeichnet in der Hauptspezifikation
# Parteien, die (a) zum Wellenjahr nicht von der PopuList als populistisch
# klassifiziert sind, (b) in POPPA keiner radikalen Parteifamilie angehoeren und
# (c) bei der Referenzwahl mindestens fuenf Prozent der Stimmen erhielten. Eine
# Drei-Prozent-Spezifikation wird als Sensitivitaetsanalyse ausgegeben.

MIN_VOTE_COVERAGE <- 0.75
MAINSTREAM_VOTE_THRESHOLD <- 5

poppa_reference_dates <- tibble::tribble(
  ~wave_year, ~reference_date,
  2018L,      as.Date("2018-12-31"),
  2023L,      as.Date("2023-12-31")
)

poppa_country_waves <- poppa_crosswalk |>
  distinct(country_short, wave_year) |>
  left_join(poppa_reference_dates, by = "wave_year")

# Pro Land und Welle wird genau eine Referenzwahl festgelegt. Falls ParlGov an
# einem Wahltag mehrere Parteienzeilen enthaelt, teilen sie dieselbe election_id.
parlgov_reference_results <- parlgov_elections |>
  inner_join(
    poppa_country_waves,
    by = c("country_name_short" = "country_short"),
    relationship = "many-to-many"
  ) |>
  filter(election_date <= reference_date) |>
  group_by(country_name_short, wave_year) |>
  filter(election_date == max(election_date, na.rm = TRUE)) |>
  ungroup() |>
  transmute(
    country_short = country_name_short,
    wave_year,
    election_id,
    election_date,
    parlgov_id = as.numeric(party_id),
    parlgov_party_short = party_name_short,
    parlgov_party_name = party_name,
    parlgov_party_name_english = party_name_english,
    parlgov_left_right = left_right,
    vote_share = as.numeric(vote_share),
    seats = as.numeric(seats),
    seats_total = as.numeric(seats_total),
    key_short = normalize_party_name(party_name_short),
    key_original = normalize_party_name(party_name),
    key_english = normalize_party_name(party_name_english)
  ) |>
  distinct(country_short, wave_year, election_id, parlgov_id, .keep_all = TRUE)

poppa_wave1_parlgov_lookup <- poppa_wave1 |>
  transmute(
    country_short = as.character(country_short),
    poppa_id,
    parlgov_id_wave1 = as.numeric(parlgov_id)
  ) |>
  distinct(country_short, poppa_id, .keep_all = TRUE)

# Party Facts ist der primaere offizielle Schluessel fuer Welle 2. Eine
# Party-Facts-ID kann in ParlGov historisch mehr als einer Einheit zugeordnet
# sein; zugelassen werden deshalb nur Kandidaten, die an der Referenzwahl des
# jeweiligen Landes tatsaechlich vorkommen.
partyfacts_parlgov_candidates <- partyfacts_mapping |>
  filter(dataset_key == "parlgov", !is.na(partyfacts_id)) |>
  transmute(
    country_short = country,
    partyfacts_id,
    parlgov_id = suppressWarnings(as.numeric(dataset_party_id))
  ) |>
  filter(!is.na(parlgov_id)) |>
  distinct()

poppa_parlgov_base <- poppa_crosswalk |>
  left_join(
    poppa_wave1_parlgov_lookup,
    by = c("country_short", "poppa_id")
  )

candidate_wave1 <- poppa_parlgov_base |>
  filter(wave_year == 2018L, !is.na(parlgov_id_wave1)) |>
  transmute(
    pp_row_id, country_short, wave_year,
    parlgov_id = parlgov_id_wave1,
    vote_match_method = "POPPA-2018-ParlGov-ID",
    vote_match_rank = 1L
  )

candidate_partyfacts <- poppa_parlgov_base |>
  filter(!is.na(partyfacts_id)) |>
  select(pp_row_id, country_short, wave_year, partyfacts_id) |>
  inner_join(
    partyfacts_parlgov_candidates,
    by = c("country_short", "partyfacts_id"),
    relationship = "many-to-many"
  ) |>
  transmute(
    pp_row_id, country_short, wave_year, parlgov_id,
    vote_match_method = "Party-Facts-ID",
    vote_match_rank = 5L
  )

candidate_populist <- poppa_parlgov_base |>
  filter(!is.na(pl_parlgov_id)) |>
  transmute(
    pp_row_id, country_short, wave_year,
    parlgov_id = as.numeric(pl_parlgov_id),
    vote_match_method = "PopuList-ParlGov-ID",
    vote_match_rank = 6L
  )

# Konservative Rueckfalloption: Namensschluessel werden nur verwendet, wenn sie
# innerhalb der betreffenden Referenzwahl genau einer ParlGov-Partei entsprechen.
make_reference_name_lookup <- function(key_variable, id_name) {
  parlgov_reference_results |>
    transmute(
      country_short,
      wave_year,
      party_key = .data[[key_variable]],
      parlgov_id
    ) |>
    filter(nzchar(party_key)) |>
    distinct() |>
    add_count(country_short, wave_year, party_key, name = "key_n") |>
    filter(key_n == 1L) |>
    select(-key_n) |>
    rename(!!id_name := parlgov_id)
}

reference_short_lookup <- make_reference_name_lookup(
  "key_short", "parlgov_id_by_short"
)
reference_english_lookup <- make_reference_name_lookup(
  "key_english", "parlgov_id_by_english"
)
reference_original_lookup <- make_reference_name_lookup(
  "key_original", "parlgov_id_by_original"
)

candidate_names <- poppa_parlgov_base |>
  left_join(
    reference_short_lookup,
    by = c("country_short", "wave_year", "key_short" = "party_key")
  ) |>
  left_join(
    reference_english_lookup,
    by = c("country_short", "wave_year", "key_english" = "party_key")
  ) |>
  left_join(
    reference_original_lookup,
    by = c("country_short", "wave_year", "key_original" = "party_key")
  ) |>
  transmute(
    pp_row_id,
    country_short,
    wave_year,
    short_id = parlgov_id_by_short,
    english_id = parlgov_id_by_english,
    original_id = parlgov_id_by_original
  ) |>
  pivot_longer(
    cols = c(short_id, english_id, original_id),
    names_to = "name_match_type",
    values_to = "parlgov_id"
  ) |>
  filter(!is.na(parlgov_id)) |>
  mutate(
    vote_match_method = recode(
      name_match_type,
      short_id = "Eindeutiges Parteikürzel",
      english_id = "Eindeutiger englischer Parteiname",
      original_id = "Eindeutiger Originalname"
    ),
    vote_match_rank = recode(
      name_match_type,
      english_id = 2L,
      original_id = 3L,
      short_id = 4L
    )
  ) |>
  select(
    pp_row_id, country_short, wave_year, parlgov_id,
    vote_match_method, vote_match_rank
  )

# Kandidaten, die nicht in der Referenzwahl vorkommen, erhalten kein Gewicht.
# Bei mehreren gueltigen Kandidaten entscheidet zuerst die Quellenhierarchie,
# dann der hoehere Stimmenanteil. Konflikte werden in der Diagnostik ausgewiesen.
poppa_parlgov_candidates <- bind_rows(
  candidate_wave1,
  candidate_partyfacts,
  candidate_populist,
  candidate_names
) |>
  distinct() |>
  inner_join(
    parlgov_reference_results,
    by = c("country_short", "wave_year", "parlgov_id")
  )

poppa_vote_match_conflicts <- poppa_parlgov_candidates |>
  group_by(pp_row_id) |>
  summarise(
    n_candidate_ids = n_distinct(parlgov_id),
    candidate_ids = paste(sort(unique(parlgov_id)), collapse = "; "),
    .groups = "drop"
  ) |>
  filter(n_candidate_ids > 1L)

poppa_parlgov_best_match <- poppa_parlgov_candidates |>
  arrange(
    pp_row_id,
    is.na(vote_share) | vote_share <= 0,
    vote_match_rank,
    desc(vote_share),
    parlgov_id
  ) |>
  group_by(pp_row_id) |>
  slice_head(n = 1L) |>
  ungroup()

# Falls zwei POPPA-Zeilen auf dieselbe Partei derselben Referenzwahl verweisen,
# wird ihr Stimmenanteil nicht doppelt vergeben. Solche Mehrfachzuordnungen
# werden ausgeschlossen und bleiben im Export sichtbar.
duplicate_vote_matches <- poppa_parlgov_best_match |>
  count(
    country_short, wave_year, election_id, parlgov_id,
    name = "n_poppa_rows_for_vote"
  ) |>
  filter(n_poppa_rows_for_vote > 1L)

poppa_party_vote_weights <- poppa_parlgov_base |>
  left_join(
    poppa_parlgov_best_match |>
      select(
        pp_row_id, parlgov_id, vote_match_method, election_id,
        election_date, parlgov_party_short, parlgov_party_name_english,
        vote_share, seats, seats_total
      ),
    by = "pp_row_id"
  ) |>
  left_join(
    duplicate_vote_matches,
    by = c("country_short", "wave_year", "election_id", "parlgov_id")
  ) |>
  mutate(
    duplicate_vote_match = coalesce(n_poppa_rows_for_vote > 1L, FALSE),
    vote_share = if_else(duplicate_vote_match, NA_real_, vote_share),
    mainstream_5pct = !populist_core & !radical_family &
      !is.na(vote_share) & vote_share >= MAINSTREAM_VOTE_THRESHOLD,
    mainstream_3pct = !populist_core & !radical_family &
      !is.na(vote_share) & vote_share >= 3
  )

reference_vote_totals <- parlgov_reference_results |>
  group_by(country_short, wave_year, election_id, election_date) |>
  summarise(
    reference_vote_total = sum(vote_share, na.rm = TRUE),
    n_election_parties = n(),
    .groups = "drop"
  )

poppa_vote_coverage <- poppa_party_vote_weights |>
  filter(!is.na(vote_share)) |>
  group_by(country_short, wave_year, election_id, election_date) |>
  summarise(
    covered_vote_share = sum(vote_share, na.rm = TRUE),
    n_poppa_parties_with_vote = n(),
    .groups = "drop"
  ) |>
  right_join(
    reference_vote_totals,
    by = c("country_short", "wave_year", "election_id", "election_date")
  ) |>
  mutate(
    covered_vote_share = coalesce(covered_vote_share, 0),
    n_poppa_parties_with_vote = coalesce(n_poppa_parties_with_vote, 0L),
    vote_coverage = covered_vote_share / reference_vote_total,
    included_at_75pct = vote_coverage >= MIN_VOTE_COVERAGE
  ) |>
  arrange(wave_year, vote_coverage)

poppa_vote_supply_long <- poppa_party_vote_weights |>
  transmute(
    country,
    country_short,
    wave_year,
    poppa_id,
    partyfacts_id,
    parlgov_id,
    party_short,
    party_name_english,
    vote_match_method,
    election_id,
    election_date,
    vote_share,
    populist_core,
    radical_family,
    mainstream_5pct,
    mainstream_3pct,
    nativism,
    immigration_restrictive = 10 - immigration,
    traditionalism = 10 - lifestyle,
    laworder,
    lroverall
  ) |>
  pivot_longer(
    cols = all_of(names(exclusion_shift_labels)),
    names_to = "dimension",
    values_to = "score"
  ) |>
  mutate(
    dimension_label = factor(
      recode(dimension, !!!exclusion_shift_labels),
      levels = unname(exclusion_shift_labels)
    )
  )

# Stimmengewichtete Position je Land, Welle und Merkmal. Die fuer einen
# konkreten Kennwert abgedeckte Stimmenmasse wird separat berechnet, weil
# einzelne POPPA-Merkmale fehlende Werte enthalten koennen.
poppa_vote_weighted_country <- poppa_vote_supply_long |>
  left_join(
    reference_vote_totals,
    by = c("country_short", "wave_year", "election_id", "election_date")
  ) |>
  group_by(
    country_short, wave_year, dimension, dimension_label,
    election_id, election_date, reference_vote_total
  ) |>
  summarise(
    n_parties_with_score_and_vote = sum(
      !is.na(score) & !is.na(vote_share) & vote_share > 0
    ),
    score_covered_vote_share = sum(
      vote_share[!is.na(score) & !is.na(vote_share)],
      na.rm = TRUE
    ),
    score_vote_coverage = score_covered_vote_share / first(reference_vote_total),
    vote_weighted_score = safe_weighted_mean(score, vote_share),
    .groups = "drop"
  )

common_vote_weighted_country_dimensions <- poppa_vote_weighted_country |>
  filter(score_vote_coverage >= MIN_VOTE_COVERAGE) |>
  distinct(country_short, wave_year, dimension) |>
  count(country_short, dimension, name = "n_waves") |>
  filter(n_waves == 2L)

poppa_vote_weighted_summary <- poppa_vote_weighted_country |>
  inner_join(
    common_vote_weighted_country_dimensions,
    by = c("country_short", "dimension")
  ) |>
  filter(score_vote_coverage >= MIN_VOTE_COVERAGE) |>
  group_by(wave_year, dimension, dimension_label) |>
  summarise(
    mean_country_score = safe_mean(vote_weighted_score),
    n_countries = n_distinct(country_short),
    .groups = "drop"
  )

poppa_vote_weighted_change <- poppa_vote_weighted_summary |>
  select(dimension, dimension_label, wave_year, mean_country_score, n_countries) |>
  pivot_wider(
    names_from = wave_year,
    values_from = c(mean_country_score, n_countries),
    names_sep = "_"
  ) |>
  mutate(change_2018_2023 = mean_country_score_2023 - mean_country_score_2018)

make_vote_coverage_sensitivity <- function(minimum_coverage) {
  eligible <- poppa_vote_weighted_country |>
    filter(score_vote_coverage >= minimum_coverage) |>
    distinct(country_short, wave_year, dimension) |>
    count(country_short, dimension, name = "n_waves") |>
    filter(n_waves == 2L)

  poppa_vote_weighted_country |>
    inner_join(eligible, by = c("country_short", "dimension")) |>
    filter(score_vote_coverage >= minimum_coverage) |>
    group_by(wave_year, dimension, dimension_label) |>
    summarise(
      minimum_vote_coverage = minimum_coverage,
      mean_country_score = safe_mean(vote_weighted_score),
      n_countries = n_distinct(country_short),
      .groups = "drop"
    )
}

poppa_vote_coverage_sensitivity <- map_dfr(
  c(0.75, 0.80, 0.90),
  make_vote_coverage_sensitivity
)

# Hauptanalyse des nichtpopulistischen Mainstreams. Mindestens zwei relevante
# Mainstreamparteien muessen je Land und Welle beobachtet werden, damit ein
# Laenderkennwert nicht lediglich die Position einer Einzelpartei wiedergibt.
poppa_mainstream_supply_long <- poppa_vote_supply_long |>
  filter(mainstream_5pct, !is.na(score), !is.na(vote_share))

poppa_mainstream_country <- poppa_mainstream_supply_long |>
  group_by(country_short, wave_year, dimension, dimension_label) |>
  summarise(
    n_mainstream_parties = n_distinct(parlgov_id),
    mainstream_vote_share = sum(vote_share, na.rm = TRUE),
    vote_weighted_score = safe_weighted_mean(score, vote_share),
    .groups = "drop"
  ) |>
  filter(n_mainstream_parties >= 2L)

common_mainstream_country_dimensions <- poppa_mainstream_country |>
  distinct(country_short, wave_year, dimension) |>
  count(country_short, dimension, name = "n_waves") |>
  filter(n_waves == 2L)

poppa_mainstream_summary <- poppa_mainstream_country |>
  inner_join(
    common_mainstream_country_dimensions,
    by = c("country_short", "dimension")
  ) |>
  group_by(wave_year, dimension, dimension_label) |>
  summarise(
    mean_country_score = safe_mean(vote_weighted_score),
    n_countries = n_distinct(country_short),
    n_mainstream_party_observations = sum(n_mainstream_parties),
    .groups = "drop"
  )

poppa_mainstream_change <- poppa_mainstream_summary |>
  select(dimension, dimension_label, wave_year, mean_country_score, n_countries) |>
  pivot_wider(
    names_from = wave_year,
    values_from = c(mean_country_score, n_countries),
    names_sep = "_"
  ) |>
  mutate(change_2018_2023 = mean_country_score_2023 - mean_country_score_2018)

# Reiner Panelvergleich: dieselbe nichtpopulistische, nicht-radikale Partei
# erreicht in beiden Referenzwahlen mindestens fuenf Prozent. Die gewichtete
# mittlere Veraenderung nutzt den durchschnittlichen Stimmenanteil beider Wellen.
poppa_mainstream_matched_changes <- poppa_mainstream_supply_long |>
  select(
    country, country_short, parlgov_id, party_short, party_name_english,
    dimension, dimension_label, wave_year, score, vote_share
  ) |>
  distinct(country_short, parlgov_id, wave_year, dimension, .keep_all = TRUE) |>
  pivot_wider(
    names_from = wave_year,
    values_from = c(score, vote_share),
    names_sep = "_"
  ) |>
  filter(
    !is.na(score_2018), !is.na(score_2023),
    !is.na(vote_share_2018), !is.na(vote_share_2023)
  ) |>
  mutate(
    change_2018_2023 = score_2023 - score_2018,
    mean_vote_share = (vote_share_2018 + vote_share_2023) / 2
  )

poppa_mainstream_matched_summary <- poppa_mainstream_matched_changes |>
  group_by(dimension, dimension_label) |>
  summarise(
    n_matched_mainstream_parties = n(),
    n_countries = n_distinct(country_short),
    mean_change = safe_mean(change_2018_2023),
    vote_weighted_mean_change = safe_weighted_mean(
      change_2018_2023, mean_vote_share
    ),
    median_change = safe_median(change_2018_2023),
    q25_change = safe_quantile(change_2018_2023, 0.25),
    q75_change = safe_quantile(change_2018_2023, 0.75),
    .groups = "drop"
  )

make_mainstream_threshold_summary <- function(vote_threshold) {
  country_values <- poppa_vote_supply_long |>
    filter(
      !populist_core,
      !radical_family,
      !is.na(score),
      !is.na(vote_share),
      vote_share >= vote_threshold
    ) |>
    group_by(country_short, wave_year, dimension, dimension_label) |>
    summarise(
      n_mainstream_parties = n_distinct(parlgov_id),
      vote_weighted_score = safe_weighted_mean(score, vote_share),
      .groups = "drop"
    ) |>
    filter(n_mainstream_parties >= 2L)

  common <- country_values |>
    distinct(country_short, wave_year, dimension) |>
    count(country_short, dimension, name = "n_waves") |>
    filter(n_waves == 2L)

  country_values |>
    inner_join(common, by = c("country_short", "dimension")) |>
    group_by(wave_year, dimension, dimension_label) |>
    summarise(
      minimum_party_vote_share = vote_threshold,
      mean_country_score = safe_mean(vote_weighted_score),
      n_countries = n_distinct(country_short),
      .groups = "drop"
    )
}

poppa_mainstream_threshold_sensitivity <- map_dfr(
  c(3, 5),
  make_mainstream_threshold_summary
)


# 6.3 Drei Segmente des Parteienangebots --------------------------------------
#
# Die folgende Analyse trennt (1) von der PopuList klassifizierte populistische
# Parteien, (2) radikale POPPA-Parteifamilien ohne PopuList-Klassifikation und
# (3) alle uebrigen nichtpopulistischen Parteien. Fuer jedes Segment werden
# vier unterschiedliche Prozesse ausgewiesen: Positionsintensitaet,
# elektorales Gewicht, innerparteiliche Positionsveraenderung und Veraenderung
# der Zusammensetzung. Damit wird verhindert, dass ein groesseres Gewicht
# exklusionistischer Parteien vorschnell als Rechtsverschiebung jeder einzelnen
# Partei interpretiert wird.

zeitgeist_dimension_labels <- c(
  populism_mean = "Populismus",
  exclusion_shift_labels
)

party_subgroup_levels <- c(
  "Populistisch-radikal rechts",
  "Populistisch-radikal links",
  "Nur populistisch",
  "Radikal rechts, nicht populistisch",
  "Radikal links, nicht populistisch",
  "Übrige nichtpopulistische Parteien"
)

poppa_group_supply_long <- poppa_party_vote_weights |>
  transmute(
    country,
    country_short,
    wave_year,
    poppa_id,
    parlgov_id,
    party_short,
    party_name_english,
    family_label,
    election_id,
    election_date,
    vote_share,
    party_group = case_when(
      populist_core ~ "Populistische Parteien",
      radical_family ~ "Radikale, nicht populistische Parteien",
      TRUE ~ "Übrige nichtpopulistische Parteien"
    ),
    party_subgroup = case_when(
      populist_core & farright_core ~ "Populistisch-radikal rechts",
      populist_core & farleft_core ~ "Populistisch-radikal links",
      populist_core ~ "Nur populistisch",
      !populist_core & family_label == "Radical Right" ~
        "Radikal rechts, nicht populistisch",
      !populist_core & family_label == "Radical Left" ~
        "Radikal links, nicht populistisch",
      TRUE ~ "Übrige nichtpopulistische Parteien"
    ),
    populism_mean,
    nativism,
    immigration_restrictive = 10 - immigration,
    traditionalism = 10 - lifestyle,
    laworder,
    lroverall
  ) |>
  mutate(
    party_group = factor(party_group, levels = party_group_levels),
    party_subgroup = factor(party_subgroup, levels = party_subgroup_levels)
  ) |>
  pivot_longer(
    cols = all_of(names(zeitgeist_dimension_labels)),
    names_to = "dimension",
    values_to = "score"
  ) |>
  mutate(
    dimension_label = factor(
      recode(dimension, !!!zeitgeist_dimension_labels),
      levels = unname(zeitgeist_dimension_labels)
    )
  )

# Positionen der drei Segmente: Innerhalb jedes Landes und Segments werden die
# Parteipositionen nach Stimmenanteil gewichtet; die Laender gehen danach gleich
# gewichtet in das Aggregat ein. Die Messabdeckung wird innerhalb des Segments
# geprueft, weil kleinere Gruppen nicht 75 Prozent des gesamten Parteiensystems
# abdecken koennen.
poppa_group_country_positions <- poppa_group_supply_long |>
  group_by(
    country_short, wave_year, party_group, dimension, dimension_label,
    election_id, election_date
  ) |>
  summarise(
    group_vote_share = sum(vote_share[!is.na(vote_share)], na.rm = TRUE),
    score_covered_vote_share = sum(
      vote_share[!is.na(score) & !is.na(vote_share)],
      na.rm = TRUE
    ),
    score_group_coverage = if_else(
      group_vote_share > 0,
      score_covered_vote_share / group_vote_share,
      NA_real_
    ),
    n_parties_with_score_and_vote = sum(
      !is.na(score) & !is.na(vote_share) & vote_share > 0
    ),
    vote_weighted_score = safe_weighted_mean(score, vote_share),
    .groups = "drop"
  )

common_group_country_dimensions <- poppa_group_country_positions |>
  filter(
    score_group_coverage >= MIN_VOTE_COVERAGE,
    n_parties_with_score_and_vote >= 1L
  ) |>
  distinct(country_short, wave_year, party_group, dimension) |>
  count(country_short, party_group, dimension, name = "n_waves") |>
  filter(n_waves == 2L)

poppa_group_position_summary <- poppa_group_country_positions |>
  inner_join(
    common_group_country_dimensions,
    by = c("country_short", "party_group", "dimension")
  ) |>
  filter(score_group_coverage >= MIN_VOTE_COVERAGE) |>
  group_by(wave_year, party_group, dimension, dimension_label) |>
  summarise(
    mean_country_score = safe_mean(vote_weighted_score),
    median_country_score = safe_median(vote_weighted_score),
    n_countries = n_distinct(country_short),
    n_party_observations = sum(n_parties_with_score_and_vote),
    .groups = "drop"
  )

poppa_group_position_change <- poppa_group_position_summary |>
  select(
    party_group, dimension, dimension_label, wave_year,
    mean_country_score, n_countries
  ) |>
  pivot_wider(
    names_from = wave_year,
    values_from = c(mean_country_score, n_countries),
    names_sep = "_"
  ) |>
  mutate(
    change_2018_2023 = mean_country_score_2023 - mean_country_score_2018
  )

# Elektorale Reichweite der drei Segmente. Fuer eine echte 100-Prozent-
# Darstellung werden die Stimmenanteile innerhalb der durch POPPA abgedeckten
# Parteien normalisiert. Zugelassen werden nur Laender mit mindestens 75 Prozent
# gesamter Stimmenabdeckung in beiden Wellen.
common_electoral_countries <- poppa_vote_coverage |>
  filter(included_at_75pct) |>
  distinct(country_short, wave_year) |>
  count(country_short, name = "n_waves") |>
  filter(n_waves == 2L) |>
  pull(country_short)

poppa_group_electoral_country <- poppa_group_supply_long |>
  filter(
    dimension == "populism_mean",
    country_short %in% common_electoral_countries,
    !is.na(vote_share),
    vote_share > 0
  ) |>
  distinct(
    country_short, wave_year, election_id, party_group,
    parlgov_id, .keep_all = TRUE
  ) |>
  group_by(country_short, wave_year, election_id, party_group) |>
  summarise(group_vote_share = sum(vote_share), .groups = "drop") |>
  complete(
    country_short,
    wave_year = c(2018L, 2023L),
    party_group = factor(party_group_levels, levels = party_group_levels),
    fill = list(group_vote_share = 0)
  ) |>
  group_by(country_short, wave_year) |>
  mutate(
    covered_vote_share = sum(group_vote_share),
    normalized_group_vote_share = 100 * group_vote_share / covered_vote_share
  ) |>
  ungroup()

poppa_group_electoral_summary <- poppa_group_electoral_country |>
  group_by(wave_year, party_group) |>
  summarise(
    mean_normalized_vote_share = safe_mean(normalized_group_vote_share),
    median_normalized_vote_share = safe_median(normalized_group_vote_share),
    n_countries = n_distinct(country_short),
    .groups = "drop"
  )

poppa_group_electoral_change <- poppa_group_electoral_summary |>
  select(
    party_group, wave_year, mean_normalized_vote_share,
    median_normalized_vote_share, n_countries
  ) |>
  pivot_wider(
    names_from = wave_year,
    values_from = c(
      mean_normalized_vote_share,
      median_normalized_vote_share,
      n_countries
    ),
    names_sep = "_"
  ) |>
  mutate(
    change_mean_percentage_points =
      mean_normalized_vote_share_2023 - mean_normalized_vote_share_2018,
    change_median_percentage_points =
      median_normalized_vote_share_2023 - median_normalized_vote_share_2018
  )

# Exakte Zwei-Komponenten-Zerlegung der stimmgewichteten Gruppenmittel. Fuer
# jede Land-Gruppe-Dimension wird die Veraenderung als Summe aus einem
# Positionseffekt und einem Zusammensetzungs-/Gewichtungseffekt geschrieben:
#
#   Delta(w*x) = Mittel(w) * Delta(x) + Mittel(x) * Delta(w).
#
# Bei Ein- oder Austritten wird die beobachtete Position in die fehlende Welle
# fortgeschrieben. Dadurch erzeugen Ein- und Austritte keinen kuenstlichen
# Positionseffekt, sondern werden vollstaendig der Zusammensetzung zugerechnet.
poppa_group_decomposition_country <- poppa_group_supply_long |>
  filter(!is.na(score), !is.na(vote_share), vote_share > 0) |>
  select(
    country_short, party_group, dimension, dimension_label,
    parlgov_id, wave_year, score, vote_share
  ) |>
  distinct(
    country_short, party_group, dimension, parlgov_id, wave_year,
    .keep_all = TRUE
  ) |>
  pivot_wider(
    names_from = wave_year,
    values_from = c(score, vote_share),
    names_sep = "_"
  ) |>
  inner_join(
    common_group_country_dimensions,
    by = c("country_short", "party_group", "dimension")
  ) |>
  mutate(
    vote_share_2018 = coalesce(vote_share_2018, 0),
    vote_share_2023 = coalesce(vote_share_2023, 0),
    score_2018_filled = coalesce(score_2018, score_2023),
    score_2023_filled = coalesce(score_2023, score_2018)
  ) |>
  group_by(country_short, party_group, dimension, dimension_label) |>
  filter(sum(vote_share_2018) > 0, sum(vote_share_2023) > 0) |>
  mutate(
    weight_2018 = vote_share_2018 / sum(vote_share_2018),
    weight_2023 = vote_share_2023 / sum(vote_share_2023)
  ) |>
  summarise(
    mean_2018 = sum(weight_2018 * score_2018_filled),
    mean_2023 = sum(weight_2023 * score_2023_filled),
    position_effect = sum(
      ((weight_2018 + weight_2023) / 2) *
        (score_2023_filled - score_2018_filled)
    ),
    composition_effect = sum(
      ((score_2018_filled + score_2023_filled) / 2) *
        (weight_2023 - weight_2018)
    ),
    n_parties_union = n_distinct(parlgov_id),
    n_parties_both_waves = sum(
      vote_share_2018 > 0 & vote_share_2023 > 0
    ),
    n_entries = sum(vote_share_2018 == 0 & vote_share_2023 > 0),
    n_exits = sum(vote_share_2018 > 0 & vote_share_2023 == 0),
    .groups = "drop"
  ) |>
  mutate(
    total_change = mean_2023 - mean_2018,
    decomposition_residual =
      total_change - position_effect - composition_effect
  )

poppa_group_decomposition_summary <- poppa_group_decomposition_country |>
  group_by(party_group, dimension, dimension_label) |>
  summarise(
    n_countries = n_distinct(country_short),
    mean_total_change = safe_mean(total_change),
    mean_position_effect = safe_mean(position_effect),
    mean_composition_effect = safe_mean(composition_effect),
    maximum_absolute_residual = max(abs(decomposition_residual), na.rm = TRUE),
    total_entries = sum(n_entries),
    total_exits = sum(n_exits),
    .groups = "drop"
  )

# Direkte Gegenueberstellung der drei inhaltlichen Angebotsdimensionen 2023.
# Demokratiebindung und Kompromissbereitschaft liegen in POPPA nur fuer diese
# Welle vor. Sie duerfen daher als pragmatisch-institutioneller Gegenpol, aber
# nicht als zeitliche Veraenderung seit 2018 interpretiert werden.
context_zeitgeist_labels <- c(
  populism_mean = "Populismus",
  nativism = "Nativismus",
  democracy = "Demokratische\nRegelbindung",
  compromise = "Kompromissbereitschaft"
)

poppa_group_context_2023_long <- poppa_2023_context |>
  left_join(
    poppa_party_vote_weights |>
      filter(wave_year == 2023L) |>
      select(country_short, poppa_id, vote_share) |>
      distinct(country_short, poppa_id, .keep_all = TRUE),
    by = c("country_short", "poppa_id")
  ) |>
  mutate(
    party_group = case_when(
      populist_core ~ "Populistische Parteien",
      family_label %in% c("Radical Right", "Radical Left") ~
        "Radikale, nicht populistische Parteien",
      TRUE ~ "Übrige nichtpopulistische Parteien"
    ),
    party_group = factor(party_group, levels = party_group_levels)
  ) |>
  pivot_longer(
    cols = all_of(names(context_zeitgeist_labels)),
    names_to = "dimension",
    values_to = "score"
  ) |>
  mutate(
    dimension_label = factor(
      recode(dimension, !!!context_zeitgeist_labels),
      levels = unname(context_zeitgeist_labels)
    )
  )

poppa_group_context_2023_country <- poppa_group_context_2023_long |>
  group_by(country_short, party_group, dimension, dimension_label) |>
  summarise(
    group_vote_share = sum(vote_share[!is.na(vote_share)], na.rm = TRUE),
    score_covered_vote_share = sum(
      vote_share[!is.na(score) & !is.na(vote_share)],
      na.rm = TRUE
    ),
    score_group_coverage = if_else(
      group_vote_share > 0,
      score_covered_vote_share / group_vote_share,
      NA_real_
    ),
    vote_weighted_score = safe_weighted_mean(score, vote_share),
    .groups = "drop"
  ) |>
  filter(score_group_coverage >= MIN_VOTE_COVERAGE)

common_context_2023_countries <- poppa_group_context_2023_country |>
  distinct(country_short, dimension, party_group) |>
  count(country_short, dimension, name = "n_groups") |>
  filter(n_groups == length(party_group_levels))

poppa_group_context_2023_summary <- poppa_group_context_2023_country |>
  inner_join(
    common_context_2023_countries,
    by = c("country_short", "dimension")
  ) |>
  group_by(party_group, dimension, dimension_label) |>
  summarise(
    mean_country_score = safe_mean(vote_weighted_score),
    median_country_score = safe_median(vote_weighted_score),
    n_countries = n_distinct(country_short),
    .groups = "drop"
  )

# Binnenstruktur der ersten beiden Gruppen als Sensitivitaetsauswertung. Diese
# Tabelle verhindert insbesondere, dass radikal linke und radikal rechte
# Parteien auf der Links-rechts- oder Exklusionsachse zu einem schwer
# interpretierbaren Durchschnitt verschmelzen.
poppa_subgroup_country_positions <- poppa_group_supply_long |>
  group_by(
    country_short, wave_year, party_subgroup, dimension, dimension_label
  ) |>
  summarise(
    vote_weighted_score = safe_weighted_mean(score, vote_share),
    n_parties = sum(!is.na(score) & !is.na(vote_share) & vote_share > 0),
    .groups = "drop"
  ) |>
  filter(n_parties >= 1L)

common_subgroup_country_dimensions <- poppa_subgroup_country_positions |>
  distinct(country_short, wave_year, party_subgroup, dimension) |>
  count(country_short, party_subgroup, dimension, name = "n_waves") |>
  filter(n_waves == 2L)

poppa_subgroup_position_summary <- poppa_subgroup_country_positions |>
  inner_join(
    common_subgroup_country_dimensions,
    by = c("country_short", "party_subgroup", "dimension")
  ) |>
  group_by(wave_year, party_subgroup, dimension, dimension_label) |>
  summarise(
    mean_country_score = safe_mean(vote_weighted_score),
    n_countries = n_distinct(country_short),
    .groups = "drop"
  )

poppa_subgroup_position_change <- poppa_subgroup_position_summary |>
  select(
    party_subgroup, dimension, dimension_label, wave_year,
    mean_country_score, n_countries
  ) |>
  pivot_wider(
    names_from = wave_year,
    values_from = c(mean_country_score, n_countries),
    names_sep = "_"
  ) |>
  mutate(
    change_2018_2023 = mean_country_score_2023 - mean_country_score_2018
  )


# 6.4 Mainstream-Familien: gleichbleibende Parteien und feste Wahlgewichte ------
source(file.path(PROJECT_ROOT, "analysis", "party_populism", "_mainstream_family_panel.R"),
       local = TRUE)
mainstream_results <- build_mainstream_family_panel()

# 6.5 Populistische und radikale Parteien: festes Links-rechts-Panel -----------
source(file.path(PROJECT_ROOT, "analysis", "party_populism", "_radical_populist_panel.R"),
       local = TRUE)
radical_populist_results <- build_radical_populist_panel()

# 6.6 Gemeinsames Panel aller zehn Parteigruppen -------------------------------
source(file.path(PROJECT_ROOT, "analysis", "party_populism", "_all_party_family_panel.R"),
       local = TRUE)
all_party_family_results <- build_all_party_family_panel()

# 7. Matching- und Plausibilitaetsdiagnostik -----------------------------------

matching_summary <- poppa_crosswalk |>
  count(wave_year, match_method, name = "n_party_rows") |>
  group_by(wave_year) |>
  mutate(share_of_wave = n_party_rows / sum(n_party_rows)) |>
  ungroup()

matched_populist_summary <- poppa_crosswalk |>
  group_by(wave_year) |>
  summarise(
    n_party_rows = n(),
    n_any_populistlist_match = sum(match_method != "Kein PopuList-Match"),
    n_populist_core = sum(populist_core),
    n_populist_broad = sum(populist_broad),
    .groups = "drop"
  )

# Diese Liste ist eine QA-Hilfe, keine alternative Schwellenklassifikation.
# Hohe POPPA-Werte ausserhalb der PopuList koennen inhaltlich echt sein und sind
# gerade fuer die Diffusionsfrage von Interesse; sie muessen aber vor einer
# Publikation einzeln auf Namens- oder ID-Probleme geprueft werden.
qa_high_populism_not_classified <- poppa_crosswalk |>
  filter(!populist_core, !is.na(populism_mean), populism_mean >= 7) |>
  select(
    country, country_short, party_short, party_name_english, wave_year,
    family_label, partyfacts_id, populism_mean, match_method,
    pl_party_name_english
  ) |>
  arrange(wave_year, desc(populism_mean))


# 8. Tabellen und Analysedaten speichern --------------------------------------

write_csv(
  poppa_crosswalk |> filter(classification_override) |>
    select(country_short, poppa_id, party_short, wave_year, farleft_core_source,
           farleft_core, populist_class, classification_override),
  file.path(OUT_TABLES, "00_project_classification_overrides.csv")
)
write_csv(
  populist_country_year |> filter(project_syriza_transfer > 0) |>
    select(country_short, year, project_syriza_transfer, left_populist_votes, populist_votes),
  file.path(OUT_TABLES, "00_project_vote_reallocation.csv")
)

write_csv(
  round_numeric(populist_europe_annual),
  file.path(OUT_DATA, "01_populist_europe_annual.csv")
)
write_csv(
  round_numeric(populist_cases_annual),
  file.path(OUT_DATA, "02_populist_cases_annual.csv")
)
write_csv(
  round_numeric(populist_europe_full),
  file.path(OUT_DATA, "01b_populist_europe_full_composition.csv")
)
write_csv(
  round_numeric(populist_cases_full),
  file.path(OUT_DATA, "02b_populist_cases_full_composition.csv")
)
write_csv(
  round_numeric(poppa_crosswalk),
  file.path(OUT_DATA, "03_poppa_populist_crosswalk.csv")
)
saveRDS(
  poppa_crosswalk,
  file.path(OUT_DATA, "03_poppa_populist_crosswalk.rds")
)
write_csv(
  round_numeric(poppa_2023_context),
  file.path(OUT_DATA, "04_poppa_2023_context_dimensions.csv")
)
write_csv(
  round_numeric(
    poppa_2023_context_long |>
      inner_join(case_party_election, by = c("country_short", "party_short"))
  ),
  file.path(OUT_DATA, "05_poppa_context_parties_at_case_elections.csv")
)
write_csv(
  round_numeric(poppa_exclusion_supply_long),
  file.path(OUT_DATA, "06_poppa_exclusionary_supply_2018_2023.csv")
)
write_csv(
  round_numeric(poppa_exclusion_matched_changes),
  file.path(OUT_DATA, "07_poppa_exclusionary_matched_party_changes.csv")
)
write_csv(
  round_numeric(poppa_party_vote_weights),
  file.path(OUT_DATA, "08_poppa_parlgov_vote_weights.csv")
)
write_csv(
  round_numeric(poppa_vote_weighted_country),
  file.path(OUT_DATA, "09_poppa_vote_weighted_country_scores.csv")
)
write_csv(
  round_numeric(poppa_mainstream_country),
  file.path(OUT_DATA, "10_poppa_nonpopulist_mainstream_country_scores.csv")
)
write_csv(
  round_numeric(poppa_mainstream_matched_changes),
  file.path(OUT_DATA, "11_poppa_nonpopulist_mainstream_matched_changes.csv")
)
write_csv(
  round_numeric(poppa_group_supply_long),
  file.path(OUT_DATA, "12_poppa_three_party_groups_supply_long.csv")
)
write_csv(
  round_numeric(poppa_group_country_positions),
  file.path(OUT_DATA, "13_poppa_three_party_groups_country_positions.csv")
)
write_csv(
  round_numeric(poppa_group_electoral_country),
  file.path(OUT_DATA, "14_poppa_three_party_groups_electoral_shares.csv")
)
write_csv(
  round_numeric(poppa_group_decomposition_country),
  file.path(OUT_DATA, "15_poppa_three_party_groups_decomposition.csv")
)
write_csv(
  round_numeric(poppa_group_context_2023_country),
  file.path(OUT_DATA, "16_poppa_three_party_groups_context_2023.csv")
)
write_csv(
  round_numeric(poppa_2023_perspective_long),
  file.path(OUT_DATA, "17_poppa_three_perspective_indicators_2023.csv")
)
write_csv(
  poppa_lr_context_long,
  file.path(OUT_DATA, "18_poppa_left_right_context_2018_2023.csv")
)
write_csv(
  poppa_lr_panel_long,
  file.path(OUT_DATA, "19_poppa_left_right_balanced_panel_2018_2023.csv")
)
write_csv(
  poppa_lr_panel_changes,
  file.path(OUT_DATA, "20_poppa_left_right_balanced_panel_party_changes.csv")
)

write_csv(mainstream_results$paired,
          file.path(OUT_DATA, "21_mainstream_family_paired_changes.csv"))
write_csv(mainstream_results$weighted_parties,
          file.path(OUT_DATA, "22_mainstream_family_fixed_vote_party_weights.csv"))
write_csv(mainstream_results$weighted_country,
          file.path(OUT_DATA, "23_mainstream_family_country_changes.csv"))
write_csv(radical_populist_results$paired,
          file.path(OUT_DATA, "24_radical_populist_paired_changes.csv"))
write_csv(all_party_family_results$paired,
          file.path(OUT_DATA, "25_all_party_families_paired_changes.csv"))

tables_to_write <- list(
  `01_europe_period_summary.csv` = populist_europe_periods,
  `02_case_election_context.csv` = case_election_context,
  `03_poppa_wave_summary.csv` = poppa_wave_summary,
  `04_poppa_family_summary.csv` = poppa_family_summary,
  `05_poppa_classification_summary.csv` = poppa_classification_summary,
  `06_poppa_matched_party_changes.csv` = poppa_matched_changes,
  `07_poppa_case_parties.csv` = poppa_case_parties,
  `08_poppa_case_dimension_summary.csv` = poppa_dimension_case_summary,
  `09_poppa_2023_context_correlations.csv` = poppa_2023_correlations,
  `10_matching_summary.csv` = matching_summary,
  `11_matched_populist_summary.csv` = matched_populist_summary,
  `12_qa_high_populism_not_classified.csv` = qa_high_populism_not_classified,
  `13_poppa_exclusionary_common_country_summary.csv` =
    poppa_exclusion_common_country_summary,
  `14_poppa_exclusionary_matched_summary.csv` =
    poppa_exclusion_matched_summary,
  `15_poppa_exclusionary_variable_inventory.csv` =
    poppa_exclusion_variable_inventory,
  `16_poppa_populism_nativism_wave_correlations.csv` =
    poppa_nativism_wave_correlations,
  `17_poppa_parlgov_vote_coverage.csv` = poppa_vote_coverage,
  `18_poppa_vote_weighted_supply_summary.csv` =
    poppa_vote_weighted_summary,
  `19_poppa_vote_weighted_supply_change.csv` =
    poppa_vote_weighted_change,
  `20_poppa_vote_coverage_sensitivity.csv` =
    poppa_vote_coverage_sensitivity,
  `21_poppa_nonpopulist_mainstream_summary.csv` =
    poppa_mainstream_summary,
  `22_poppa_nonpopulist_mainstream_change.csv` =
    poppa_mainstream_change,
  `23_poppa_nonpopulist_mainstream_matched_summary.csv` =
    poppa_mainstream_matched_summary,
  `24_poppa_nonpopulist_mainstream_threshold_sensitivity.csv` =
    poppa_mainstream_threshold_sensitivity,
  `25_poppa_parlgov_candidate_conflicts.csv` = poppa_vote_match_conflicts,
  `26_poppa_parlgov_duplicate_vote_matches.csv` = duplicate_vote_matches,
  `27_poppa_three_party_groups_position_summary.csv` =
    poppa_group_position_summary,
  `28_poppa_three_party_groups_position_change.csv` =
    poppa_group_position_change,
  `29_poppa_three_party_groups_electoral_summary.csv` =
    poppa_group_electoral_summary,
  `30_poppa_three_party_groups_electoral_change.csv` =
    poppa_group_electoral_change,
  `31_poppa_three_party_groups_decomposition_summary.csv` =
    poppa_group_decomposition_summary,
  `32_poppa_three_party_groups_context_2023_summary.csv` =
    poppa_group_context_2023_summary,
  `33_poppa_nested_party_groups_position_change.csv` =
    poppa_subgroup_position_change,
  `34_poppa_left_right_context_diagnostics.csv` =
    poppa_lr_context_diagnostics,
  `35_poppa_left_right_panel_roster.csv` = poppa_lr_panel_roster,
  `36_poppa_left_right_panel_eligibility.csv` = poppa_lr_panel_eligibility,
  `37_poppa_left_right_panel_diagnostics.csv` = poppa_lr_panel_diagnostics,
  `38_poppa_left_right_panel_change_summary.csv` = poppa_lr_panel_change_summary
)

tables_to_write <- c(tables_to_write, mainstream_table_exports(),
                     radical_populist_table_exports(), all_party_family_table_exports())
iwalk(tables_to_write, function(data, filename) {
  write_csv(round_numeric(data), file.path(OUT_TABLES, filename))
})
write_mainstream_family_report()


# 9. Abbildungen ---------------------------------------------------------------

# 9.1 Europa: Gewichtungslogiken getrennt und als 100-Prozent-Komposition
make_europe_plot <- function(weighting_label, show_other_parties = FALSE) {
  if (show_other_parties) {
    plot_data <- populist_europe_full |>
      filter(as.character(weighting) == weighting_label)
    fill_variable <- "party_type"
    fill_values <- full_party_type_colors
    fill_breaks <- c(populist_type_levels, "Andere Parteien")
    y_limits <- c(0, 100)
    y_breaks <- seq(0, 100, 20)
    title <- "Parteipolitische Stimmenanteile in Europa"
    subtitle_prefix <- "Populistische Parteitypen und übrige Parteien"
  } else {
    plot_data <- populist_europe_annual |>
      filter(as.character(weighting) == weighting_label)
    fill_variable <- "populist_type"
    fill_values <- populist_type_colors
    fill_breaks <- populist_type_levels
    y_limits <- c(0, 40)
    y_breaks <- seq(0, 40, 10)
    title <- "Stimmenanteile populistischer Parteien in Europa"
    subtitle_prefix <- "Zusammensetzung nach PopuList-Parteityp"
  }

  weighting_explanation <- if (weighting_label == "Bevölkerungsgewichtet") {
    "bevölkerungsgewichtete Berechnung auf Basis der PopuList"
  } else {
    "jedes verfügbare Land erhält das gleiche Gewicht"
  }

  ggplot(
    plot_data,
    aes(x = year, y = vote_share, fill = .data[[fill_variable]])
  ) +
    geom_area(position = "stack", alpha = 0.94, linewidth = 0.15, color = "white") +
    geom_vline(
      xintercept = case_context$case_year,
      linetype = "dashed",
      linewidth = 0.35,
      color = "grey30"
    ) +
    scale_fill_manual(
      values = fill_values,
      breaks = fill_breaks,
      drop = FALSE
    ) +
    scale_x_continuous(
      breaks = c(1993, 2000, 2010, 2017, 2019, 2021, 2026),
      expand = expansion(mult = c(0, 0.01))
    ) +
    scale_y_continuous(
      labels = scales::label_percent(scale = 1, accuracy = 1),
      breaks = y_breaks,
      expand = expansion(mult = c(0, 0.01))
    ) +
    coord_cartesian(ylim = y_limits, expand = FALSE) +
    labs(
      title = title,
      subtitle = paste0(subtitle_prefix, "; ", weighting_explanation),
      x = NULL,
      y = "Stimmenanteil",
      fill = NULL,
      caption = diss_wrap_caption(c(
        paste0(
          "Lesehilfe: Die gestrichelten Linien markieren die Untersuchungsjahre ",
          "2017, 2019 und 2021. Zwischen Wahlen wird das letzte nationale ",
          "Wahlergebnis fortgeschrieben."
        ),
        paste0(
          if (weighting_label == "Bevölkerungsgewichtet") {
            "Die Länderwerte werden nach Bevölkerungsgröße gewichtet. "
          } else {
            "Die Reihe wurde aus den Länderwerten berechnet und gewichtet jedes verfügbare Land gleich. "
          },
          "1993–1999 fehlt Kroatien. Datenbasis: PopuList 4.0."
        )
      ), width = 118)
    ) +
    guides(fill = guide_legend(nrow = ifelse(show_other_parties, 2, 1), byrow = TRUE)) +
    theme_party_populism()
}

p_europe_population <- make_europe_plot("Bevölkerungsgewichtet")
p_europe_equal <- make_europe_plot("Länder gleich gewichtet")
p_europe_population_full <- make_europe_plot(
  "Bevölkerungsgewichtet",
  show_other_parties = TRUE
)
p_europe_equal_full <- make_europe_plot(
  "Länder gleich gewichtet",
  show_other_parties = TRUE
)

save_analysis_plot(
  p_europe_population,
  "01a_europe_populist_vote_share_population_weighted.png",
  height_mm = 105
)
save_analysis_plot(
  p_europe_equal,
  "01b_europe_populist_vote_share_equal_country_weighted.png",
  height_mm = 105
)
save_analysis_plot(
  p_europe_population_full,
  "01c_europe_all_parties_population_weighted.png",
  height_mm = 110
)
save_analysis_plot(
  p_europe_equal_full,
  "01d_europe_all_parties_equal_country_weighted.png",
  height_mm = 110
)

# 9.2 Drei Untersuchungsfaelle
p_cases <- ggplot(
  populist_cases_annual,
  aes(x = year, y = vote_share, fill = populist_type)
) +
  geom_area(position = "stack", alpha = 0.94, linewidth = 0.15, color = "white") +
  geom_vline(
    data = case_vline_data,
    aes(xintercept = case_year),
    inherit.aes = FALSE,
    linetype = "dashed",
    linewidth = 0.45,
    color = "grey20"
  ) +
  facet_wrap(~ case_label, ncol = 1) +
  scale_fill_manual(values = populist_type_colors, drop = FALSE) +
  scale_x_continuous(
    breaks = c(1993, 2000, 2010, 2017, 2019, 2021, 2026),
    expand = expansion(mult = c(0, 0.01))
  ) +
  scale_y_continuous(
    labels = scales::label_percent(scale = 1, accuracy = 1),
    limits = c(0, 55),
    breaks = seq(0, 50, 10),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    title = "Populistische Parteien in den drei Untersuchungsfällen",
    subtitle = "Zusammensetzung der Stimmenanteile nach PopuList-Parteityp",
    x = NULL,
    y = "Stimmenanteil",
    fill = NULL,
    caption = diss_wrap_caption(c(
      paste0(
        "Lesehilfe: Die gestrichelte Linie kennzeichnet jeweils die in der ",
        "Dissertation untersuchte Wahl. Zwischen Wahlen wird das letzte ",
        "Wahlergebnis fortgeschrieben."
      ),
      paste0(
        "Die Werte sind approximative PopuList-Angaben und nicht ",
        "bevölkerungsgewichtet."
      )
    ), width = 118)
  ) +
  guides(fill = guide_legend(nrow = 1, byrow = TRUE)) +
  theme_party_populism()

save_analysis_plot(
  p_cases,
  "02_cases_populist_vote_share_composition.png",
  height_mm = 150
)

p_cases_full <- ggplot(
  populist_cases_full,
  aes(x = year, y = vote_share, fill = party_type)
) +
  geom_area(position = "stack", alpha = 0.94, linewidth = 0.15, color = "white") +
  geom_vline(
    data = case_vline_data,
    aes(xintercept = case_year),
    inherit.aes = FALSE,
    linetype = "dashed",
    linewidth = 0.45,
    color = "grey20"
  ) +
  facet_wrap(~ case_label, ncol = 1) +
  scale_fill_manual(
    values = full_party_type_colors,
    breaks = c(populist_type_levels, "Andere Parteien"),
    drop = FALSE
  ) +
  scale_x_continuous(
    breaks = c(1993, 2000, 2010, 2017, 2019, 2021, 2026),
    expand = expansion(mult = c(0, 0.01))
  ) +
  scale_y_continuous(
    labels = scales::label_percent(scale = 1, accuracy = 1),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.01))
  ) +
  coord_cartesian(ylim = c(0, 100), expand = FALSE) +
  labs(
    title = "Parteipolitische Stimmenanteile in den Untersuchungsfällen",
    subtitle = "Populistische Parteitypen und übrige Parteien",
    x = NULL,
    y = "Stimmenanteil",
    fill = NULL,
    caption = diss_wrap_caption(c(
      paste0(
        "Lesehilfe: Die gestrichelte Linie kennzeichnet jeweils die in der ",
        "Dissertation untersuchte Wahl. Zwischen Wahlen wird das letzte ",
        "Wahlergebnis fortgeschrieben."
      ),
      "Die Werte sind approximative PopuList-Angaben und ergeben je Land und Jahr 100 %."
    ), width = 118)
  ) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  theme_party_populism()

save_analysis_plot(
  p_cases_full,
  "02b_cases_all_parties_composition.png",
  height_mm = 155
)

# 9.3 POPPA-Verteilungen nach PopuList-Klassifikation
classification_medians <- poppa_classification_summary |>
  mutate(
    median_label = paste0(
      "Median: ",
      stringr::str_replace(
        sprintf("%.2f", median_populism),
        stringr::fixed("."),
        ","
      )
    )
  )

p_poppa_groups <- ggplot(
  filter(poppa_crosswalk, !is.na(populism_mean)),
  aes(x = comparison_group, y = populism_mean, fill = comparison_group)
) +
  geom_violin(
    width = 0.88,
    alpha = 0.35,
    color = NA,
    trim = TRUE
  ) +
  geom_boxplot(
    width = 0.22,
    outlier.shape = NA,
    alpha = 0.75,
    linewidth = 0.35
  ) +
  geom_jitter(
    aes(color = comparison_group),
    width = 0.12,
    height = 0,
    size = 0.8,
    alpha = 0.42,
    show.legend = FALSE
  ) +
  geom_label(
    data = classification_medians,
    aes(x = comparison_group, y = 9.55, label = median_label),
    inherit.aes = FALSE,
    size = 3.0,
    fontface = "bold",
    linewidth = 0.18,
    label.padding = grid::unit(0.12, "lines"),
    fill = "white"
  ) +
  facet_wrap(~ wave_year, labeller = as_labeller(wave_labels)) +
  scale_fill_manual(values = comparison_colors, drop = FALSE) +
  scale_color_manual(
    values = comparison_colors,
    labels = comparison_legend_labels,
    drop = FALSE
  ) +
  scale_x_discrete(labels = classification_axis_labels) +
  scale_y_continuous(
    limits = c(0, 10),
    breaks = seq(0, 10, 2),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  labs(
    title = "Populismuswerte im breiteren Parteiensystem",
    subtitle = paste0(
      "POPPA-Parteibewertungen innerhalb und außerhalb der kategorialen ",
      "PopuList-Klassifikation"
    ),
    x = NULL,
    y = "POPPA-Populismuswert [0-10]",
    caption = diss_wrap_caption(c(
      paste0(
        "Jeder Punkt bezeichnet eine Partei. Die mittlere Box zeigt Median ",
        "und Interquartilsabstand."
      ),
      paste0(
        "„Übrige Parteifamilie“ bedeutet nicht automatisch Mainstreampartei; ",
        "die Kategorie umfasst alle nicht als radikal links oder radikal ",
        "rechts codierten Familien."
      )
    ), width = 118)
  ) +
  theme_party_populism() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 0, hjust = 0.5, lineheight = 0.95)
  )

save_analysis_plot(
  p_poppa_groups,
  "03_poppa_distribution_by_populist_classification.png",
  height_mm = 112
)

# 03b nutzt dieselbe Familienlogik und dasselbe Layout wie die neueren
# democracy-/compromise-Verteilungen. Nur Definitionen laden, keine 26er-Exporte.
nested_plot_tools <- new.env(parent = environment())
local({
  previous <- options(poppa_distribution_definitions_only = TRUE)
  source("ablauf/baustein.R", local = TRUE)
  tryCatch(eval(abschnitt_ausdruecke("kontext-12"), envir = nested_plot_tools),
           finally = options(previous))
})
p_poppa_groups_labeled <- nested_plot_tools$make_populism_distribution_comparison(
  poppa_crosswalk, classification_case_labels)

save_dissertation_figure(
  plot = p_poppa_groups_labeled,
  filename = file.path(OUT_PLOTS, "03b_poppa_distribution_selected_case_parties.png"),
  width_mm = 155, height_mm = 137, dpi = 600,
  harmonize_text_sizes = TRUE, harmonize_text_geoms = FALSE,
  also_pdf = FALSE, bg = "white"
)

# 9.4 Parteiveraenderungen in AUT, DEU und GRC
case_plot_data <- poppa_crosswalk |>
  semi_join(case_context, by = "country_short") |>
  left_join(case_context, by = "country_short") |>
  mutate(case_label = factor(case_label, levels = case_order))

case_label_data <- case_plot_data |>
  group_by(country_short, poppa_id) |>
  filter(wave_year == max(wave_year)) |>
  slice(1L) |>
  ungroup()

p_poppa_cases <- ggplot(
  case_plot_data,
  aes(x = wave_year, y = populism_mean, group = poppa_id)
) +
  geom_line(color = "grey65", linewidth = 0.5, na.rm = TRUE) +
  geom_point(
    aes(color = comparison_group),
    size = 2.0,
    alpha = 0.92,
    na.rm = TRUE
  ) +
  ggrepel::geom_text_repel(
    data = case_label_data,
    aes(label = party_short, color = comparison_group),
    direction = "y",
    nudge_x = 0.35,
    hjust = 0,
    min.segment.length = 0,
    segment.color = "grey55",
    box.padding = 0.18,
    point.padding = 0.12,
    max.overlaps = Inf,
    seed = 2026,
    show.legend = FALSE
  ) +
  facet_wrap(~ case_label, ncol = 1) +
  scale_color_manual(values = comparison_colors, drop = FALSE) +
  scale_x_continuous(
    breaks = c(2018, 2023),
    limits = c(2017.6, 2025.0),
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  scale_y_continuous(
    limits = c(0, 10),
    breaks = seq(0, 10, 2),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  labs(
    title = "Populismuswerte der Parteien in den Untersuchungsfällen",
    subtitle = "POPPA 2018 und 2023; Linien verbinden in beiden Wellen enthaltene Parteien",
    x = NULL,
    y = "POPPA-Populismuswert [0-10]",
    color = NULL,
    caption = diss_wrap_caption(c(
      paste0(
        "Die Farbcodierung beruht auf der PopuList-Klassifikation zum ",
        "jeweiligen Wellenjahr."
      ),
      paste0(
        "Ein einzelner Punkt bezeichnet eine nur in einer der beiden ",
        "POPPA-Wellen enthaltene Partei."
      )
    ), width = 118)
  ) +
  guides(color = guide_legend(nrow = 2, byrow = TRUE)) +
  theme_party_populism() +
  theme(plot.margin = margin(8, 28, 8, 8))

save_analysis_plot(
  p_poppa_cases,
  "04_poppa_case_party_changes_2018_2023.png",
  height_mm = 145
)

# 9.5 Fuenf Populismuskomponenten in den Untersuchungsfaellen
p_dimensions <- ggplot(
  poppa_dimension_case_summary,
  aes(
    x = dimension_label,
    y = mean_party_score,
    group = factor(wave_year),
    color = factor(wave_year)
  )
) +
  geom_line(linewidth = 0.7) +
  geom_point(size = 2.1) +
  facet_wrap(
    ~ country_short,
    ncol = 1,
    labeller = as_labeller(case_country_labels)
  ) +
  scale_color_manual(
    values = c(`2018` = "#7A7A7A", `2023` = "#C43C39"),
    labels = wave_labels
  ) +
  scale_y_continuous(
    limits = c(0, 10),
    breaks = seq(0, 10, 2),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  labs(
    title = "Komponenten des parteipolitischen Populismus",
    subtitle = "Ungewichteter Mittelwert der in POPPA erfassten Parteien je Land und Welle",
    x = NULL,
    y = "Mittlerer Parteiwert [0-10]",
    color = NULL,
    caption = diss_wrap_caption(c(
      paste0(
        "Die Abbildung beschreibt die durchschnittliche Angebotsstruktur der ",
        "erfassten Parteien."
      ),
      paste0(
        "Parteien und Länder werden nicht nach Stimmenanteilen oder ",
        "Bevölkerung gewichtet."
      )
    ), width = 118)
  ) +
  guides(color = guide_legend(nrow = 1)) +
  theme_party_populism() +
  theme(axis.text.x = element_text(hjust = 0.5))

save_analysis_plot(
  p_dimensions,
  "05_poppa_case_dimension_means.png",
  height_mm = 145
)

# 9.6 POPPA 2023: demokratische Regeln, Kompromiss und Nativismus
p_context <- ggplot(
  poppa_2023_context_long,
  aes(x = populism_mean, y = context_score, color = comparison_group)
) +
  geom_point(size = 1.2, alpha = 0.5, na.rm = TRUE) +
  geom_smooth(
    aes(group = 1),
    method = "lm",
    formula = y ~ x,
    se = FALSE,
    linewidth = 0.55,
    color = "grey20",
    na.rm = TRUE,
    show.legend = FALSE
  ) +
  facet_wrap(~ context_dimension_label, nrow = 1) +
  scale_color_manual(
    values = comparison_colors,
    labels = comparison_legend_labels,
    drop = FALSE
  ) +
  scale_x_continuous(
    limits = c(0, 10),
    breaks = seq(0, 10, 2),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  scale_y_continuous(
    limits = c(0, 10),
    breaks = seq(0, 10, 2),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  labs(
    title = "Populismus und weitere Merkmale des Parteienangebots",
    subtitle = "POPPA 2023, alle erfassten Parteien in 31 europäischen Ländern",
    x = "POPPA-Populismuswert [0-10]",
    y = "Merkmalswert [0-10]",
    color = NULL,
    caption = diss_wrap_caption(c(
      paste0(
        "Die schwarze Linie zeigt lediglich den deskriptiven linearen ",
        "Zusammenhang. Sie ist kein Kausalmodell."
      ),
      paste0(
        "Hohe Demokratie-Werte stehen für eine stärkere Priorisierung ",
        "demokratischer Regeln; hohe Kompromisswerte für größere ",
        "Kompromissbereitschaft."
      )
    ), width = 118)
  ) +
  guides(color = guide_legend(nrow = 1, byrow = TRUE)) +
  theme_party_populism() +
  theme(
    legend.text = element_text(size = 9.3),
    legend.spacing.x = grid::unit(5, "pt")
  )

save_analysis_plot(
  p_context,
  "06_poppa_2023_democracy_compromise_nativism.png",
  height_mm = 103
)

p_context_labeled <- p_context +
  geom_point(
    data = context_important_labels,
    shape = 21,
    fill = "white",
    size = 3.0,
    stroke = 0.65,
    alpha = 1,
    show.legend = FALSE,
    na.rm = TRUE
  ) +
  geom_point(
    data = context_important_labels,
    size = 1.45,
    alpha = 0.98,
    show.legend = FALSE,
    na.rm = TRUE
  ) +
  ggrepel::geom_label_repel(
    data = context_important_labels,
    aes(label = party_label),
    min.segment.length = 0,
    segment.color = "grey35",
    segment.size = 0.42,
    segment.alpha = 0.92,
    arrow = grid::arrow(
      angle = 20,
      length = grid::unit(0.045, "inches"),
      type = "open"
    ),
    nudge_x = ifelse(
      context_important_labels$populism_mean <= 5,
      -0.42,
      0.42
    ),
    box.padding = 0.16,
    point.padding = 0.22,
    force = 2.2,
    force_pull = 0.55,
    max.overlaps = Inf,
    seed = 2026,
    size = 2.7,
    fill = scales::alpha("white", 0.84),
    show.legend = FALSE,
    na.rm = TRUE
  ) +
  labs(
    title = "Populismus und weitere Merkmale: wichtige Fallparteien",
    caption = diss_wrap_caption(c(
      paste0(
        "Beschriftet sind für Österreich, Deutschland und Griechenland alle ",
        "zum POPPA-Zeitpunkt von der PopuList als populistisch klassifizierten ",
        "Parteien sowie die beiden stimmenstärksten Parteien der jeweiligen ",
        "Untersuchungswahl."
      ),
      paste0(
        "Die schwarze Linie zeigt den deskriptiven linearen Zusammenhang ",
        "unter allen in POPPA erfassten Parteien und ist kein Kausalmodell."
      )
    ), width = 118)
  )

save_analysis_plot(
  p_context_labeled,
  "06b_poppa_2023_context_selected_case_parties.png",
  height_mm = 110
)

# Alternative, unmittelbar an den drei Demokratieperspektiven orientierte
# Auswahl: Volkssouveraenitaet, Exklusion aus dem Volk und Kompromissbereitschaft.
p_perspectives_labeled <- ggplot(
  poppa_2023_perspective_long,
  aes(x = populism_mean, y = indicator_score, color = comparison_group)
) +
  geom_point(size = 1.2, alpha = 0.48, na.rm = TRUE) +
  geom_smooth(
    aes(group = 1),
    method = "lm",
    formula = y ~ x,
    se = FALSE,
    linewidth = 0.55,
    color = "grey20",
    na.rm = TRUE,
    show.legend = FALSE
  ) +
  geom_point(
    data = perspective_important_labels,
    shape = 21,
    fill = "white",
    size = 3.0,
    stroke = 0.65,
    alpha = 1,
    show.legend = FALSE,
    na.rm = TRUE
  ) +
  geom_point(
    data = perspective_important_labels,
    size = 1.45,
    alpha = 0.98,
    show.legend = FALSE,
    na.rm = TRUE
  ) +
  ggrepel::geom_label_repel(
    data = perspective_important_labels,
    aes(label = party_label),
    min.segment.length = 0,
    segment.color = "grey35",
    segment.size = 0.42,
    segment.alpha = 0.92,
    arrow = grid::arrow(
      angle = 20,
      length = grid::unit(0.045, "inches"),
      type = "open"
    ),
    nudge_x = ifelse(
      perspective_important_labels$populism_mean <= 5,
      0.50,
      -0.50
    ),
    direction = "y",
    box.padding = 0.20,
    point.padding = 0.22,
    force = 3.2,
    force_pull = 0.35,
    max.time = 3,
    max.iter = 20000,
    max.overlaps = Inf,
    seed = 2026,
    size = 2.7,
    fill = scales::alpha("white", 0.84),
    show.legend = FALSE,
    na.rm = TRUE
  ) +
  facet_wrap(~ perspective_indicator_label, nrow = 1) +
  scale_color_manual(
    values = comparison_colors,
    labels = comparison_legend_labels,
    drop = FALSE
  ) +
  scale_x_continuous(
    limits = c(0, 10),
    breaks = seq(0, 10, 2),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  scale_y_continuous(
    limits = c(-0.5, 10.5),
    breaks = seq(0, 10, 2),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  labs(
    title = "Drei Demokratieperspektiven im Parteienangebot",
    subtitle = "Ausgewählte POPPA-Indikatoren 2023 und wichtige Fallparteien",
    x = "POPPA-Populismuswert [0-10]",
    y = "Merkmalswert [0-10]",
    color = NULL,
    caption = diss_wrap_caption(c(
      paste0(
        "Die drei Panels zeigen jeweils einen besonders einschlägigen ",
        "Indikator: Volkssouveränität, den Ausschluss von Bürgerinnen und ",
        "Bürgern mit Migrationshintergrund aus dem Volk sowie ",
        "Kompromissbereitschaft."
      ),
      paste0(
        "Der Ausschlussindikator ist aus peopleimm umgepolt; hohe Werte ",
        "bedeuten stärkere Exklusion. Volkssouveränität ist Bestandteil des ",
        "POPPA-Populismuswerts, weshalb ihr Zusammenhang teilweise ",
        "konstruktionsbedingt ist."
      ),
      paste0(
        "Beschriftet sind die populistisch klassifizierten sowie die beiden ",
        "stimmenstärksten verfügbaren Parteien der drei Untersuchungsfälle. ",
        "Die schwarzen Linien sind ausschließlich deskriptiv."
      )
    ), width = 118)
  ) +
  guides(color = guide_legend(nrow = 1, byrow = TRUE)) +
  theme_party_populism() +
  theme(
    legend.text = element_text(size = 9.3),
    legend.spacing.x = grid::unit(5, "pt")
  )

save_analysis_plot(
  p_perspectives_labeled,
  "06c_poppa_2023_three_perspectives_selected_case_parties.png",
  height_mm = 116
)

context_case_data <- poppa_2023_context_long |>
  inner_join(case_party_election, by = c("country_short", "party_short")) |>
  mutate(
    country_label = factor(
      recode(country_short, !!!case_country_labels),
      levels = unname(case_country_labels)
    )
  )

make_context_case_plot <- function(country_code) {
  country_name <- unname(case_country_labels[[country_code]])
  plot_data <- context_case_data |>
    filter(country_short == country_code)

  ggplot(
    plot_data,
    aes(x = populism_mean, y = context_score, color = comparison_group)
  ) +
    geom_point(size = 2.0, alpha = 0.92, na.rm = TRUE) +
    ggrepel::geom_text_repel(
      aes(label = party_short),
      min.segment.length = 0,
      segment.color = "grey60",
      box.padding = 0.16,
      point.padding = 0.12,
      max.overlaps = Inf,
      seed = 2026,
      show.legend = FALSE,
      na.rm = TRUE
    ) +
    facet_wrap(~ context_dimension_label, nrow = 1) +
    scale_color_manual(
      values = comparison_colors,
      labels = comparison_legend_labels,
      drop = FALSE
    ) +
    scale_x_continuous(
      limits = c(0, 10),
      breaks = seq(0, 10, 2),
      expand = expansion(mult = c(0.02, 0.03))
    ) +
    scale_y_continuous(
      limits = c(0, 10),
      breaks = seq(0, 10, 2),
      expand = expansion(mult = c(0.02, 0.03))
    ) +
    labs(
      title = paste("Zusatzmerkmale der Parteien in", country_name),
      subtitle = paste0(
        "Demokratische Regelbindung, Kompromissbereitschaft und Nativismus; ",
        "nur Parteien der Untersuchungswahl"
      ),
      x = "POPPA-Populismuswert [0-10]",
      y = "Merkmalswert [0-10]",
      color = NULL,
      caption = diss_wrap_caption(c(
        paste0(
          "Abgebildet sind ausschließlich in POPPA enthaltene Parteien, die ",
          "an der Untersuchungswahl teilnahmen."
        ),
        paste0(
          "Die POPPA-Werte dienen der Kontextualisierung des ",
          "parteipolitischen Angebots und beziehen sich nicht exakt auf den ",
          "CSES-Erhebungszeitpunkt."
        )
      ), width = 118)
    ) +
    guides(color = guide_legend(nrow = 1, byrow = TRUE)) +
    theme_party_populism() +
    theme(
      legend.text = element_text(size = 9.3),
      legend.spacing.x = grid::unit(5, "pt")
    )
}

iwalk(
  c(AUT = "aut", DEU = "deu", GRC = "grc"),
  function(file_code, country_code) {
    save_analysis_plot(
      make_context_case_plot(country_code),
      paste0("07_", file_code, "_poppa_context_case_parties.png"),
      height_mm = 105
    )
  }
)


# 9.8 POPPA-Wellenvergleich: Populismus und Nativismus
poppa_nativism_wave_plot <- poppa_crosswalk |>
  filter(!is.na(populism_mean), !is.na(nativism)) |>
  mutate(
    wave_label = factor(
      wave_year,
      levels = c(2018L, 2023L),
      labels = c("2018", "2023")
    )
  )

nativism_important_labels <- poppa_nativism_wave_plot |>
  inner_join(
    important_case_parties_all_waves |>
      select(country_short, wave_year, poppa_id, party_short, party_label),
    by = c("country_short", "wave_year", "poppa_id", "party_short")
  )

p_poppa_nativism_waves <- ggplot(
  poppa_nativism_wave_plot,
  aes(x = populism_mean, y = nativism, color = comparison_group)
) +
  geom_point(size = 1.2, alpha = 0.5, na.rm = TRUE) +
  geom_smooth(
    aes(group = 1),
    method = "lm",
    formula = y ~ x,
    se = FALSE,
    linewidth = 0.55,
    color = "grey20",
    na.rm = TRUE,
    show.legend = FALSE
  ) +
  geom_point(
    data = nativism_important_labels,
    shape = 21,
    fill = "white",
    size = 3.0,
    stroke = 0.65,
    alpha = 1,
    show.legend = FALSE,
    na.rm = TRUE
  ) +
  geom_point(
    data = nativism_important_labels,
    size = 1.45,
    alpha = 0.98,
    show.legend = FALSE,
    na.rm = TRUE
  ) +
  ggrepel::geom_label_repel(
    data = nativism_important_labels,
    aes(label = party_label),
    min.segment.length = 0,
    segment.color = "grey35",
    segment.size = 0.40,
    segment.alpha = 0.92,
    arrow = grid::arrow(
      angle = 20,
      length = grid::unit(0.043, "inches"),
      type = "open"
    ),
    nudge_x = ifelse(
      nativism_important_labels$populism_mean <= 5,
      -0.40,
      0.40
    ),
    box.padding = 0.14,
    point.padding = 0.20,
    force = 2.3,
    force_pull = 0.55,
    max.overlaps = Inf,
    seed = 2026,
    size = 2.55,
    fill = scales::alpha("white", 0.86),
    show.legend = FALSE,
    na.rm = TRUE
  ) +
  facet_wrap(~ wave_label, nrow = 1) +
  scale_color_manual(
    values = comparison_colors,
    labels = comparison_legend_labels,
    drop = FALSE
  ) +
  scale_x_continuous(
    limits = c(0, 10),
    breaks = seq(0, 10, 2),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  scale_y_continuous(
    limits = c(0, 10),
    breaks = seq(0, 10, 2),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  labs(
    title = "Populismus und Nativismus im Parteienangebot",
    subtitle = "Direkt vergleichbare POPPA-Messungen von 2018 und 2023",
    x = "POPPA-Populismuswert [0-10]",
    y = "Nativismus [0-10]",
    color = NULL,
    caption = diss_wrap_caption(c(
      paste0(
        "Jeder Punkt bezeichnet eine Partei; die schwarze Linie zeigt nur ",
        "den deskriptiven linearen Zusammenhang."
      ),
      paste0(
        "Die Wellen enthalten nicht vollständig dieselben Parteien und ",
        "Länder. Die Abbildung ist daher kein reiner Panelvergleich."
      ),
      paste0(
        "Beschriftet sind je Welle die populistisch klassifizierten sowie die ",
        "beiden stimmenstärksten verfügbaren Parteien der drei ",
        "Untersuchungsfälle."
      )
    ), width = 118)
  ) +
  guides(color = guide_legend(nrow = 1, byrow = TRUE)) +
  theme_party_populism() +
  theme(
    legend.text = element_text(size = 9.3),
    legend.spacing.x = grid::unit(5, "pt")
  )

save_analysis_plot(
  p_poppa_nativism_waves,
  "08_poppa_populism_nativism_2018_2023.png",
  height_mm = 116
)


# 9.9 Vergleich des Angebots bei konstanter Laenderabdeckung
poppa_exclusion_common_country_wide <-
  poppa_exclusion_common_country_summary |>
  select(dimension, dimension_label, wave_year, mean_country_score) |>
  pivot_wider(
    names_from = wave_year,
    values_from = mean_country_score,
    names_prefix = "mean_"
  )

poppa_exclusion_common_country_points <-
  poppa_exclusion_common_country_summary |>
  mutate(
    wave_label = factor(
      wave_year,
      levels = c(2018L, 2023L),
      labels = c("2018", "2023")
    )
  )

p_poppa_exclusion_country_means <- ggplot() +
  geom_segment(
    data = poppa_exclusion_common_country_wide,
    aes(
      x = mean_2018,
      xend = mean_2023,
      y = dimension_label,
      yend = dimension_label
    ),
    color = "grey65",
    linewidth = 0.75
  ) +
  geom_point(
    data = poppa_exclusion_common_country_points,
    aes(
      x = mean_country_score,
      y = dimension_label,
      color = wave_label
    ),
    size = 2.5
  ) +
  scale_color_manual(
    values = c(`2018` = "#7A7A7A", `2023` = "#C43C39")
  ) +
  scale_x_continuous(
    limits = c(0, 10),
    breaks = seq(0, 10, 1),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  labs(
    title = "Exklusionistische und rechte Merkmale des Parteienangebots",
    subtitle = "Ländermittel bei konstanter Abdeckung von bis zu 28 Ländern",
    x = "Mittlerer Parteiwert [0-10]",
    y = NULL,
    color = NULL,
    caption = diss_wrap_caption(c(
      paste0(
        "Zunächst wurde je Land der ungewichtete Mittelwert der erfassten ",
        "Parteien berechnet; anschließend wurden die Länder gleich gewichtet."
      ),
      paste0(
        "Alle Skalen sind so ausgerichtet, dass höhere Werte eine stärker ",
        "exklusionistische, autoritäre oder rechte Position anzeigen. Die ",
        "Merkmale bilden keinen gemeinsamen Index."
      ),
      paste0(
        "Der Vergleich erfasst sowohl Positionsänderungen als auch Ein- und ",
        "Austritte von Parteien; Stimmenanteile werden nicht berücksichtigt."
      )
    ), width = 118)
  ) +
  guides(color = guide_legend(nrow = 1)) +
  theme_party_populism()

save_analysis_plot(
  p_poppa_exclusion_country_means,
  "09_poppa_exclusionary_supply_common_countries_2018_2023.png",
  height_mm = 100
)


# 9.10 Innerparteiliche Verschiebungen identischer Parteien
p_poppa_exclusion_matched_changes <- ggplot(
  poppa_exclusion_matched_changes,
  aes(x = change_2018_2023, y = dimension_label)
) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "grey45",
    linewidth = 0.5
  ) +
  geom_violin(
    orientation = "y",
    fill = "grey82",
    color = "grey55",
    linewidth = 0.45,
    width = 0.8,
    trim = TRUE
  ) +
  geom_boxplot(
    orientation = "y",
    width = 0.15,
    outlier.shape = NA,
    fill = "white",
    color = "grey25",
    linewidth = 0.45
  ) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 18,
    size = 2.6,
    color = "#C43C39"
  ) +
  scale_x_continuous(
    breaks = seq(-4, 4, 1),
    limits = c(-4, 4)
  ) +
  labs(
    title = "Positionsverschiebungen identischer Parteien",
    subtitle = "Veränderung von 2018 bis 2023 in den beiden POPPA-Wellen",
    x = "Differenz 2023 minus 2018",
    y = NULL,
    caption = diss_wrap_caption(c(
      paste0(
        "Die Verteilungen enthalten je Merkmal nur Parteien mit gültigen ",
        "Werten in beiden Wellen; die rote Raute kennzeichnet den Mittelwert."
      ),
      paste0(
        "Positive Werte stehen für eine Verschiebung in eine stärker ",
        "exklusionistische, autoritäre oder rechte Richtung."
      ),
      paste0(
        "Der Panelvergleich erfasst keine Veränderung des Angebots durch neu ",
        "hinzugekommene oder ausgeschiedene Parteien und ist nicht nach ",
        "Stimmenanteilen gewichtet."
      )
    ), width = 118)
  ) +
  theme_party_populism()

save_analysis_plot(
  p_poppa_exclusion_matched_changes,
  "10_poppa_exclusionary_matched_party_changes_2018_2023.png",
  height_mm = 108
)


# 9.11 Stimmengewichtetes Parteienangebot
make_vote_weighted_wave_plot <- function(
    summary_data,
    change_data,
    plot_title,
    plot_subtitle,
    caption_lines) {
  point_data <- summary_data |>
    mutate(
      wave_label = factor(
        wave_year,
        levels = c(2018L, 2023L),
        labels = c("2018", "2023")
      )
    )

  ggplot() +
    geom_segment(
      data = change_data,
      aes(
        x = mean_country_score_2018,
        xend = mean_country_score_2023,
        y = dimension_label,
        yend = dimension_label
      ),
      color = "grey62",
      linewidth = 0.8
    ) +
    geom_point(
      data = point_data,
      aes(
        x = mean_country_score,
        y = dimension_label,
        color = wave_label
      ),
      size = 2.8
    ) +
    geom_text(
      data = change_data,
      aes(
        x = pmax(mean_country_score_2018, mean_country_score_2023) + 0.12,
        y = dimension_label,
        label = paste0(
          "Δ ",
          if_else(change_2018_2023 >= 0, "+", ""),
          scales::number(change_2018_2023, accuracy = 0.01, decimal.mark = ",")
        )
      ),
      hjust = 0,
      size = 3.2,
      color = "grey25"
    ) +
    scale_color_manual(values = c(`2018` = "#707070", `2023` = "#C43C39")) +
    scale_x_continuous(
      limits = c(0, 10),
      breaks = seq(0, 10, 1),
      expand = expansion(mult = c(0.01, 0.08))
    ) +
    labs(
      title = plot_title,
      subtitle = plot_subtitle,
      x = "Stimmengewichteter mittlerer Parteiwert [0-10]",
      y = NULL,
      color = NULL,
      caption = diss_wrap_caption(caption_lines, width = 118)
    ) +
    guides(color = guide_legend(nrow = 1)) +
    theme_party_populism()
}

p_poppa_vote_weighted_supply <- make_vote_weighted_wave_plot(
  poppa_vote_weighted_summary,
  poppa_vote_weighted_change,
  "Das wahlwirksame Parteienangebot 2018 und 2023",
  "POPPA-Positionen innerhalb der Länder nach Stimmenanteilen gewichtet",
  c(
    paste0(
      "Je Land wird die jeweils letzte nationale Parlamentswahl bis zum Ende ",
      "des POPPA-Wellenjahres verwendet; die Stimmenanteile werden innerhalb ",
      "der erfassten Parteien normalisiert."
    ),
    paste0(
      "Einbezogen werden nur Land-Merkmal-Kombinationen mit mindestens 75 % ",
      "abgedeckter Stimmenmasse in beiden Wellen. Die verbleibenden Länder ",
      "gehen gleichgewichtet in das Europa-Aggregat ein."
    ),
    paste0(
      "Positive Differenzen stehen für eine Verschiebung in eine stärker ",
      "exklusionistische, autoritäre oder rechte Richtung. Die Merkmale bilden ",
      "keinen gemeinsamen Index. Daten: POPPA 2018/2023, ParlGov 2024."
    )
  )
)

save_analysis_plot(
  p_poppa_vote_weighted_supply,
  "11_poppa_vote_weighted_party_supply_2018_2023.png",
  height_mm = 108
)


# 9.12 Stimmengewichtete Position des nichtpopulistischen Mainstreams
p_poppa_mainstream_supply <- make_vote_weighted_wave_plot(
  poppa_mainstream_summary,
  poppa_mainstream_change,
  "Nichtpopulistische Mainstreamparteien 2018 und 2023",
  "Wahlwirksame Positionen außerhalb populistischer und radikaler Parteifamilien",
  c(
    paste0(
      "Als nichtpopulistischer Mainstream gelten Parteien, die nicht von der ",
      "PopuList als populistisch klassifiziert sind, keiner radikalen ",
      "POPPA-Parteifamilie angehören und mindestens 5 % der Stimmen erhielten."
    ),
    paste0(
      "Je Land müssen in beiden Wellen mindestens zwei solche Parteien ",
      "vorliegen. Innerhalb der Länder wird nach Stimmenanteil gewichtet; die ",
      "Länder gehen anschließend gleichgewichtet ein."
    ),
    paste0(
      "Positive Differenzen sprechen für eine Diffusion stärker ",
      "exklusionistischer, autoritärer oder rechter Positionen in den ",
      "nichtpopulistischen Mainstream. Daten: POPPA, PopuList 4.0, ParlGov."
    )
  )
)

save_analysis_plot(
  p_poppa_mainstream_supply,
  "12_poppa_nonpopulist_mainstream_supply_2018_2023.png",
  height_mm = 112
)


# 9.13 Veraenderung derselben nichtpopulistischen Mainstreamparteien
p_poppa_mainstream_matched <- ggplot(
  poppa_mainstream_matched_changes,
  aes(x = change_2018_2023, y = dimension_label)
) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "grey45",
    linewidth = 0.5
  ) +
  geom_violin(
    orientation = "y",
    fill = "#DDE9E5",
    color = "#5B8E7D",
    linewidth = 0.45,
    width = 0.82,
    trim = TRUE
  ) +
  geom_boxplot(
    orientation = "y",
    width = 0.15,
    outlier.shape = NA,
    fill = "white",
    color = "grey25",
    linewidth = 0.45
  ) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 18,
    size = 2.8,
    color = "#C43C39"
  ) +
  scale_x_continuous(breaks = seq(-4, 4, 1)) +
  coord_cartesian(xlim = c(-4, 4)) +
  labs(
    title = "Verschiebungen derselben Mainstreamparteien",
    subtitle = "Nichtpopulistische und nicht-radikale Parteien mit mindestens 5 % in beiden Wellen",
    x = "Differenz 2023 minus 2018",
    y = NULL,
    caption = diss_wrap_caption(c(
      paste0(
        "Jede Verteilung enthält dieselben Parteien in beiden POPPA-Wellen; ",
        "die rote Raute kennzeichnet den ungewichteten Mittelwert der ",
        "innerparteilichen Veränderungen."
      ),
      paste0(
        "Positive Werte stehen für eine Verschiebung in eine stärker ",
        "exklusionistische, autoritäre oder rechte Richtung. Die zugehörige ",
        "Tabelle weist zusätzlich ein nach mittlerem Stimmenanteil gewichtetes ",
        "Veränderungsmaß aus."
      )
    ), width = 118)
  ) +
  theme_party_populism()

save_analysis_plot(
  p_poppa_mainstream_matched,
  "13_poppa_nonpopulist_mainstream_matched_changes_2018_2023.png",
  height_mm = 108
)


# 9.14 Stimmgewichtete Verschiebungen der drei Angebotssegmente
group_position_points <- poppa_group_position_summary |>
  mutate(
    wave_label = factor(
      wave_year,
      levels = c(2018L, 2023L),
      labels = c("2018", "2023")
    )
  )

p_poppa_three_groups_positions <- ggplot() +
  geom_segment(
    data = poppa_group_position_change,
    aes(
      x = mean_country_score_2018,
      xend = mean_country_score_2023,
      y = dimension_label,
      yend = dimension_label
    ),
    color = "grey65",
    linewidth = 0.75
  ) +
  geom_point(
    data = group_position_points,
    aes(
      x = mean_country_score,
      y = dimension_label,
      color = wave_label
    ),
    size = 2.7
  ) +
  geom_text(
    data = poppa_group_position_change,
    aes(
      x = pmax(mean_country_score_2018, mean_country_score_2023) + 0.14,
      y = dimension_label,
      label = paste0(
        "Δ ",
        if_else(change_2018_2023 >= 0, "+", ""),
        scales::number(
          change_2018_2023,
          accuracy = 0.01,
          decimal.mark = ","
        )
      )
    ),
    hjust = 0,
    size = 3.0,
    color = "grey25"
  ) +
  facet_wrap(~ party_group, ncol = 1) +
  scale_color_manual(values = c(`2018` = "#707070", `2023` = "#C43C39")) +
  scale_x_continuous(
    limits = c(0, 10),
    breaks = seq(0, 10, 1),
    expand = expansion(mult = c(0.01, 0.08))
  ) +
  labs(
    title = "Verschiebungen in drei Segmenten des Parteienangebots",
    subtitle = "Stimmgewichtete POPPA-Positionen 2018 und 2023",
    x = "Stimmgewichteter mittlerer Parteiwert [0-10]",
    y = NULL,
    color = NULL,
    caption = diss_wrap_caption(c(
      paste0(
        "Innerhalb jedes Landes und Segments werden die Parteipositionen nach ",
        "Stimmenanteilen gewichtet; die Länder gehen anschließend gleichgewichtet ein."
      ),
      paste0(
        "Die drei Segmente unterscheiden von der PopuList klassifizierte ",
        "populistische Parteien, radikale POPPA-Parteifamilien ohne ",
        "PopuList-Klassifikation und alle übrigen nichtpopulistischen Parteien."
      ),
      paste0(
        "Positive Differenzen bedeuten bei den fünf Richtungsmerkmalen eine ",
        "stärker exklusionistische, autoritäre oder rechte Position. Die ",
        "Merkmale werden nicht zu einem Index zusammengefasst."
      )
    ), width = 118)
  ) +
  guides(color = guide_legend(nrow = 1)) +
  theme_party_populism() +
  theme(strip.text = element_text(face = "bold", hjust = 0, size = 11))

save_analysis_plot(
  p_poppa_three_groups_positions,
  "14_poppa_three_party_groups_vote_weighted_changes_2018_2023.png",
  height_mm = 174
)


# 9.15 Elektorales Gewicht der drei Segmente
p_poppa_three_groups_electoral <- ggplot(
  poppa_group_electoral_summary,
  aes(
    x = factor(wave_year, levels = c(2018L, 2023L)),
    y = mean_normalized_vote_share,
    fill = party_group
  )
) +
  geom_col(width = 0.68, color = "white", linewidth = 0.45) +
  geom_text(
    aes(
      label = if_else(
        mean_normalized_vote_share >= 3,
        paste0(
          scales::number(
            mean_normalized_vote_share,
            accuracy = 0.1,
            decimal.mark = ","
          ),
          " %"
        ),
        ""
      )
    ),
    position = position_stack(vjust = 0.5),
    color = "white",
    fontface = "bold",
    size = 3.5
  ) +
  scale_fill_manual(values = party_group_colors, drop = FALSE) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    labels = scales::label_percent(scale = 1, accuracy = 1),
    expand = expansion(mult = c(0, 0))
  ) +
  labs(
    title = "Elektorales Gewicht der drei Segmente",
    subtitle = "Mittlere Zusammensetzung des durch POPPA abgedeckten Parteienangebots",
    x = NULL,
    y = "Mittlerer Stimmenanteil",
    fill = NULL,
    caption = diss_wrap_caption(c(
      paste0(
        "Die Stimmenanteile werden je Land innerhalb der von POPPA erfassten ",
        "Parteien auf 100 Prozent normiert; berücksichtigt werden nur Länder ",
        "mit mindestens 75 Prozent gesamter Stimmenabdeckung in beiden Wellen."
      ),
      paste0(
        "Die Länder gehen gleichgewichtet in die Balken ein. Die Abbildung ",
        "beschreibt damit die durchschnittliche nationale Zusammensetzung und ",
        "nicht einen gesamteuropäischen Wählerpool."
      )
    ), width = 118)
  ) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  theme_party_populism() +
  theme(panel.grid.major.y = element_line(color = "grey88"))

save_analysis_plot(
  p_poppa_three_groups_electoral,
  "15_poppa_three_party_groups_electoral_composition_2018_2023.png",
  height_mm = 112
)


# 9.16 Zerlegung in Positions- und Zusammensetzungseffekt
group_decomposition_plot_data <- poppa_group_decomposition_summary |>
  select(
    party_group, dimension, dimension_label,
    mean_total_change, mean_position_effect, mean_composition_effect
  ) |>
  pivot_longer(
    cols = c(mean_position_effect, mean_composition_effect),
    names_to = "component",
    values_to = "effect"
  ) |>
  mutate(
    component = factor(
      recode(
        component,
        mean_position_effect = "Positionsänderung derselben Parteien",
        mean_composition_effect = "Stimmengewicht und Zusammensetzung"
      ),
      levels = c(
        "Positionsänderung derselben Parteien",
        "Stimmengewicht und Zusammensetzung"
      )
    )
  )

p_poppa_three_groups_decomposition <- ggplot(
  group_decomposition_plot_data,
  aes(x = effect, y = dimension_label, fill = component)
) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "grey45",
    linewidth = 0.45
  ) +
  geom_col(
    position = position_dodge(width = 0.72),
    width = 0.62,
    alpha = 0.9
  ) +
  geom_point(
    data = poppa_group_decomposition_summary,
    aes(
      x = mean_total_change,
      y = dimension_label
    ),
    inherit.aes = FALSE,
    shape = 18,
    size = 3.0,
    color = "black",
    show.legend = FALSE
  ) +
  facet_wrap(~ party_group, ncol = 1) +
  scale_fill_manual(
    values = c(
      "Positionsänderung derselben Parteien" = "#4472C4",
      "Stimmengewicht und Zusammensetzung" = "#ED7D31"
    )
  ) +
  scale_x_continuous(
    breaks = seq(-2, 2, 0.5),
    labels = scales::label_number(
      accuracy = 0.1,
      decimal.mark = ",",
      style_positive = "plus"
    )
  ) +
  labs(
    title = "Woher stammen die Verschiebungen der Gruppenpositionen?",
    subtitle = "Zerlegung der stimmgewichteten Veränderung von 2018 bis 2023",
    x = "Beitrag zur Veränderung des Gruppenmittels",
    y = NULL,
    fill = NULL,
    caption = diss_wrap_caption(c(
      paste0(
        "Balken zerlegen die Veränderung rechnerisch in Positionsänderungen ",
        "und Veränderungen der Stimmengewichte beziehungsweise der ",
        "Parteienzusammensetzung; die schwarze Raute zeigt deren Summe."
      ),
      paste0(
        "Ein- und Austritte sowie Gruppenwechsel werden der Zusammensetzung ",
        "zugerechnet. Für diese Parteien wird keine unbeobachtete ",
        "Positionsänderung unterstellt."
      ),
      paste0(
        "Die Zerlegung erfolgt zunächst innerhalb der Länder und wird danach ",
        "ländergleich gemittelt. Sie beschreibt Mechanismen der beobachteten ",
        "Veränderung, aber keine kausalen Effekte."
      )
    ), width = 118)
  ) +
  guides(fill = guide_legend(nrow = 1)) +
  theme_party_populism() +
  theme(strip.text = element_text(face = "bold", hjust = 0, size = 11))

save_analysis_plot(
  p_poppa_three_groups_decomposition,
  "16_poppa_three_party_groups_change_decomposition_2018_2023.png",
  height_mm = 174
)


# 9.17 Populistischer, exklusionistischer und pragmatischer Pol 2023
p_poppa_three_groups_context_2023 <- ggplot(
  poppa_group_context_2023_summary,
  aes(
    x = mean_country_score,
    y = party_group,
    color = party_group
  )
) +
  geom_vline(
    xintercept = 5,
    linetype = "dotted",
    color = "grey60",
    linewidth = 0.45
  ) +
  geom_segment(
    aes(x = 0, xend = mean_country_score, yend = party_group),
    linewidth = 0.65,
    alpha = 0.45
  ) +
  geom_point(size = 3.2) +
  geom_text(
    aes(
      x = mean_country_score + 0.22,
      label = scales::number(
        mean_country_score,
        accuracy = 0.01,
        decimal.mark = ","
      )
    ),
    hjust = 0,
    size = 3.1,
    show.legend = FALSE
  ) +
  facet_wrap(~ dimension_label, ncol = 2) +
  scale_color_manual(values = party_group_colors, drop = FALSE) +
  scale_y_discrete(limits = rev(party_group_levels)) +
  scale_x_continuous(
    limits = c(0, 10),
    breaks = seq(0, 10, 2),
    expand = expansion(mult = c(0.01, 0.08))
  ) +
  labs(
    title = "Populistische, exklusionistische und pragmatische Angebotsmerkmale 2023",
    subtitle = "Populismus, Nativismus und pragmatisch-institutionelle Gegenmerkmale",
    x = "Stimmgewichteter mittlerer Parteiwert [0-10]",
    y = NULL,
    color = NULL,
    caption = diss_wrap_caption(c(
      paste0(
        "Gezeigt werden ländergleiche Mittelwerte stimmgewichteter ",
        "Gruppenpositionen. Je Merkmal werden nur Länder berücksichtigt, in ",
        "denen alle drei Segmente mit hinreichender Messabdeckung vorliegen."
      ),
      paste0(
        "Demokratische Regelbindung und Kompromissbereitschaft wurden in POPPA ",
        "nur 2023 erhoben. Sie erlauben einen Querschnittsvergleich, aber keine ",
        "Aussage über eine pragmatische Veränderung seit 2018."
      ),
      paste0(
        "Die vier Merkmale bleiben getrennt: geringe populistische oder ",
        "nativistische Werte werden nicht automatisch als Pragmatismus ",
        "interpretiert."
      )
    ), width = 118)
  ) +
  guides(color = "none") +
  theme_party_populism() +
  theme(
    strip.text = element_text(face = "bold", hjust = 0),
    axis.text.y = element_text(size = 10.5)
  )

save_analysis_plot(
  p_poppa_three_groups_context_2023,
  "17_poppa_three_party_groups_zeitgeist_profile_2023.png",
  height_mm = 126
)


# 9.18 Links-rechts-Position: Nativismus, Immigration und Law-and-Order --------
# Querschnitte (18) und zusaetzliches balanciertes Parteienpanel (19), jeweils
# einzeln und als gemeinsamer Sechs-Panel-Plot. Das Mittelkreuz ersetzt r und
# Trendlinien; die Korrelationsdiagnostik bleibt als CSV erhalten.
# year = NULL ordnet 2018 oben und 2023 unten an. Eine Diagonale waere hier
# keine Veraenderungslinie: x und y messen unterschiedliche Konstrukte.

make_poppa_lr_context_plot <- function(year = NULL, balanced_panel = FALSE) {
  stopifnot(is.null(year) || (length(year) == 1L && year %in% c(2018L, 2023L)))
  years <- if (is.null(year)) c(2018L, 2023L) else year
  source_data <- if (balanced_panel) poppa_lr_panel_long else poppa_lr_context_long
  source_labels <- if (balanced_panel) {
    poppa_lr_panel_important_labels
  } else {
    poppa_lr_context_important_labels
  }
  plot_data <- source_data |>
    filter(wave_year %in% years, complete_pair)
  label_data <- source_labels |>
    filter(wave_year %in% years)
  midpoint_data <- midpoint_counts(plot_data, "context_score")

  time_label <- if (is.null(year)) "2018 und 2023" else as.character(year)
  title <- paste0("Links-rechts-Position und Parteimerkmale: ", time_label)
  subtitle <- if (balanced_panel) {
    paste0(
      "POPPA-Parteienpanel: Ausgangskohorte 2018; je Merkmal identische Parteien in beiden Wellen"
    )
  } else if (is.null(year)) {
    "POPPA-Wellen im Vergleich: 2018 oben, 2023 unten; wechselnde Parteienabdeckung"
  } else {
    n_wave_countries <- poppa_crosswalk |>
      filter(wave_year == year) |>
      summarise(n = n_distinct(country_short)) |>
      pull(n)
    paste0(
      "POPPA ", year, ", Parteienangebot in ", n_wave_countries,
      " europäischen Ländern; wichtige Fallparteien beschriftet"
    )
  }
  caption <- c(
    paste0(
      "Jeder Punkt: eine Partei; Angaben ungewichtet. Farben: PopuList-Populismusklassifikation und POPPA-Parteifamilien.",
      if (balanced_panel) " Dieselben Parteien je Merkmal; Gruppen auf 2018 fixiert." else " Wechselnde Parteienabdeckung."
    ),
    paste0(
      "10 = starker Nativismus, starke Unterstützung von Einwanderung bzw. Vorrang von Law-and-Order gegenüber Bürgerrechten."
    ),
    "Kreuz: Skalenmitte 5, keine Zustimmungsgrenze. Prozentangaben: Parteien unter, auf und über y = 5."
  )

  plot <- ggplot(
    plot_data,
    aes(x = lroverall, y = context_score, color = comparison_group)
  ) +
    geom_hline(yintercept = 5, linetype = "dashed", color = "grey45", linewidth = 0.4) +
    annotate("segment", x = 5, xend = 5, y = 0, yend = 10,
             linetype = "dashed", color = "grey45", linewidth = 0.4) +
    geom_point(size = 1.2, alpha = 0.48) +
    geom_point(
      data = label_data, shape = 21, fill = "white", size = 3.0,
      stroke = 0.65, alpha = 1, show.legend = FALSE
    ) +
    geom_point(
      data = label_data, size = 1.45, alpha = 0.98, show.legend = FALSE
    ) +
    ggrepel::geom_label_repel(
      data = label_data,
      aes(label = party_label),
      min.segment.length = 0,
      segment.color = "grey35", segment.size = 0.42, segment.alpha = 0.92,
      arrow = grid::arrow(
        angle = 20, length = grid::unit(0.045, "inches"), type = "open"
      ),
      nudge_x = ifelse(label_data$lroverall <= 5, -0.7, 0.7),
      ylim = c(-0.2, 10.25),
      direction = "both",
      box.padding = 0.45, point.padding = 0.25,
      force = 6, force_pull = 0.05,
      max.time = Inf, max.iter = 300000, max.overlaps = Inf,
      seed = 2026, size = 2.7,
      fill = scales::alpha("white", 0.90), show.legend = FALSE
    ) +
    geom_text(
      data = midpoint_data,
      aes(x = 0.05, y = 11.1, label = midpoint_label), inherit.aes = FALSE,
      hjust = 0, vjust = 0.5, fontface = "bold", color = "grey15", size = 2.7
    ) +
    scale_color_manual(
      values = comparison_colors, labels = comparison_legend_labels,
      drop = FALSE
    ) +
    scale_x_continuous(breaks = seq(0, 10, 2), expand = expansion(mult = 0)) +
    scale_y_continuous(breaks = seq(0, 10, 2), expand = expansion(mult = 0)) +
    coord_cartesian(xlim = c(-0.35, 10.35), ylim = c(-0.55, 12)) +
    labs(
      title = title,
      subtitle = subtitle,
      x = "Allgemeine Links-rechts-Position [0 = links; 10 = rechts]",
      y = "Merkmalswert [0–10]",
      color = NULL,
      caption = diss_wrap_caption(caption, width = 118)
    ) +
    guides(color = guide_legend(nrow = 1, byrow = TRUE)) +
    theme_party_populism() +
    theme(
      legend.text = element_text(size = 9.3),
      legend.spacing.x = grid::unit(5, "pt")
    )

  if (is.null(year)) {
    plot +
      facet_grid(
        rows = vars(wave_year), cols = vars(context_dimension_label),
        switch = "y", axes = "all_x"
      ) +
      theme(
        strip.text.y.left = element_text(angle = 0, face = "bold"),
        strip.placement = "outside",
        panel.spacing.y = grid::unit(6, "mm")
      )
  } else {
    plot + facet_wrap(~ context_dimension_label, nrow = 1)
  }
}

for (lr_context_year in c(2018L, 2023L)) {
  save_analysis_plot(
    make_poppa_lr_context_plot(lr_context_year),
    paste0(
      "18_poppa_", lr_context_year,
      "_lroverall_nativism_immigration_laworder_selected_case_parties.png"
    ),
    height_mm = 126
  )
  save_analysis_plot(
    make_poppa_lr_context_plot(lr_context_year, balanced_panel = TRUE),
    paste0(
      "19_poppa_", lr_context_year,
      "_lroverall_balanced_panel_selected_case_parties.png"
    ),
    height_mm = 140
  )
}

save_analysis_plot(
  make_poppa_lr_context_plot(),
  "18b_poppa_lroverall_context_2018_2023_combined.png",
  height_mm = 215
)
save_analysis_plot(
  make_poppa_lr_context_plot(balanced_panel = TRUE),
  "19b_poppa_lroverall_balanced_panel_2018_2023_combined.png",
  height_mm = 225
)


# 9.19 Mainstream-Parteifamilien und echte Positionsveraenderungen -------------
save_mainstream_family_plots()

# 9.20 Populistische und radikale Parteien: Einzel- und Zweierplots -----------
save_radical_populist_plots()

# 9.21 Gemeinsame Einzel- und Zweierplots aller Parteigruppen ------------------
save_all_party_family_plots()

# 10. Laufbericht ---------------------------------------------------------------

official_1993 <- populist_europe_annual |>
  filter(weighting == "Bevölkerungsgewichtet", year == 1993L) |>
  distinct(total_populist_vote_share) |>
  pull(total_populist_vote_share)

official_2017 <- populist_europe_annual |>
  filter(weighting == "Bevölkerungsgewichtet", year == 2017L) |>
  distinct(total_populist_vote_share) |>
  pull(total_populist_vote_share)

official_2026 <- populist_europe_annual |>
  filter(weighting == "Bevölkerungsgewichtet", year == 2026L) |>
  distinct(total_populist_vote_share) |>
  pull(total_populist_vote_share)

log_lines <- c(
  "PARTEIPOPULISMUS: LAUF- UND PLAUSIBILITAETSBERICHT",
  paste0("Erstellt: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
  "",
  paste0(
    "PopuList: ", nrow(populist_classification), " Parteien in ",
    n_distinct(populist_classification$country_name), " Ländern."
  ),
  paste0(
    "POPPA integriert: ", nrow(poppa), " Partei-Wellen-Beobachtungen; ",
    sum(poppa$wave_year == 2018L), " im Jahr 2018 und ",
    sum(poppa$wave_year == 2023L), " im Jahr 2023."
  ),
  paste0(
    "POPPA-Parteien mit automatischem PopuList-Match: ",
    sum(poppa_crosswalk$match_method != "Kein PopuList-Match"), " von ",
    nrow(poppa_crosswalk), " Partei-Wellen-Beobachtungen."
  ),
  paste0(
    "Davon zum Wellenjahr als populistisch klassifiziert (Kernklassifikation): ",
    sum(poppa_crosswalk$populist_core), "."
  ),
  paste0(
    "Stimmengewichtung: ",
    sum(poppa_vote_coverage$included_at_75pct & poppa_vote_coverage$wave_year == 2018L),
    " Länder-Wellen 2018 und ",
    sum(poppa_vote_coverage$included_at_75pct & poppa_vote_coverage$wave_year == 2023L),
    " Länder-Wellen 2023 erreichen mindestens 75 % Wahlstimmenabdeckung."
  ),
  paste0(
    "Stimmengewichteter Wellenvergleich des Gesamtangebots: je nach Merkmal ",
    paste(range(poppa_vote_weighted_summary$n_countries), collapse = " bis "),
    " in beiden Wellen beobachtete Länder."
  ),
  paste0(
    "Nichtpopulistischer Mainstream (nicht radikal, mindestens 5 %): je nach ",
    "Merkmal ",
    paste(range(poppa_mainstream_summary$n_countries), collapse = " bis "),
    " in beiden Wellen beobachtete Länder."
  ),
  paste0(
    "Drei Angebotssegmente: je nach Gruppe und Merkmal ",
    paste(range(poppa_group_position_summary$n_countries), collapse = " bis "),
    " in beiden Wellen beobachtete Länder."
  ),
  paste0(
    "Elektorale Drei-Gruppen-Komposition: ",
    n_distinct(poppa_group_electoral_country$country_short),
    " Länder mit mindestens 75 % gesamter Stimmenabdeckung in beiden Wellen."
  ),
  paste0(
    "Maximaler absoluter Rechenrest der Zwei-Komponenten-Zerlegung: ",
    format(
      max(
        poppa_group_decomposition_summary$maximum_absolute_residual,
        na.rm = TRUE
      ),
      scientific = TRUE
    ),
    "."
  ),
  "",
  paste0(
    "Offizielles bevölkerungsgewichtetes Europa-Aggregat, gesamter ",
    "populistischer Stimmenanteil: ",
    sprintf("%.2f", official_1993), "% (1993), ",
    sprintf("%.2f", official_2017), "% (2017), ",
    sprintf("%.2f", official_2026), "% (2026)."
  ),
  "",
  "Wichtige Interpretationsgrenzen:",
  "- Die PopuList-Stimmenanteile sind approximative, zwischen Wahlen fortgeschriebene Werte.",
  "- POPPA misst Parteimerkmale 2018 und 2023, nicht zu allen CSES-Wahlzeitpunkten.",
  "- Kein PopuList-Match wird als 'nicht von der PopuList als populistisch klassifiziert' behandelt; mögliche Matchingfehler bleiben eine Interpretationsgrenze.",
  "- Stimmengewichte beziehen sich auf die letzte nationale Parlamentswahl bis zum Ende des jeweiligen POPPA-Wellenjahres.",
  "- Mainstream ist hier transparent als nichtpopulistisch, nicht-radikal und mindestens fünf Prozent Stimmenanteil operationalisiert.",
  "- Die 'übrigen nichtpopulistischen Parteien' der Drei-Gruppen-Analyse sind ein Residualbereich und nicht automatisch mit dem engeren Mainstream gleichzusetzen.",
  "- Populistische und radikale Segmente enthalten linke und rechte Parteifamilien; ihre Binnenstruktur wird deshalb zusätzlich separat exportiert.",
  "- Demokratiebindung und Kompromissbereitschaft wurden nur 2023 erhoben und erlauben keinen Wellenvergleich pragmatischer Angebotsmerkmale.",
  "- Die Analysen beschreiben das Parteienangebot und erlauben keine Individual- oder Kausalaussagen.",
  "",
  paste0("Outputs: ", OUT_ROOT)
)

writeLines(
  log_lines,
  con = file.path(OUT_LOGS, "run_summary.txt"),
  useBytes = TRUE
)

message("Fertig. Outputs: ", OUT_ROOT)
# @ende

# kontext-12  Regelbindung und Kompromissbereitschaft ----
# @schritt kontext-12
# POPPA: drei PopuList-Vergleichsgruppen, Punktfarben nach Parteifamilie.
# Eigenstaendige Ergaenzung. Bestehende Plots, Modelle und QMDs bleiben erhalten.
# Aus dem Projekt: python3 replikation.py schritt kontext-12
# Farbwahl: POPPA_DISTRIBUTION_COLORS=ten (bisherige zehn Gruppen) oder poppa.
# personalised existiert NUR 2018; dieser Zusatzplot ist entsprechend beschriftet.
# Optional auslassen: Sys.setenv(POPPA_PERSONALISED_2018 = "false")
# Standard: unbeschriftete und beschriftete Varianten.
# Nur neue Beschriftungen: Sys.setenv(POPPA_DISTRIBUTION_VARIANTS = "labeled")

suppressPackageStartupMessages({library(dplyr); library(tidyr); library(ggplot2); library(readr)})
find_distribution_root <- function(start = getwd()) {
  current <- normalizePath(start, mustWork = TRUE)
  repeat {
    if (file.exists(file.path(current, "DISS_2026.Rproj"))) return(current)
    parent <- dirname(current)
    if (identical(parent, current)) stop("Bitte innerhalb des Dissertationsprojekts starten.")
    current <- parent
  }
}
DIST_ROOT <- find_distribution_root()
DIST_RAW <- file.path(DIST_ROOT, "data/raw/party_populism/poppa_2023_dataverse_v3")
DIST_OUT <- file.path(DIST_ROOT, "outputs/party_populism_zeitgeist")
DIST_INPUT <- file.path(DIST_ROOT, "outputs/party_populism_zeitgeist")
source(file.path(DIST_ROOT, "analysis/_figure_style.R"))
source(file.path(DIST_ROOT, "analysis/party_populism/_classification_overrides.R"), local = TRUE)

DIST_GROUPS <- c("PopuList: populistisch", "Nicht populistisch klassifiziert:\nradikale Parteifamilie",
                 "Nicht populistisch klassifiziert:\nübrige Parteifamilie")
DIST_GROUP_LABELS <- setNames(c("Populistisch", "Nicht populistisch,\naber radikal",
                                "Weder populistisch\nnoch radikal"), DIST_GROUPS)
DIST_GROUP_COLORS <- setNames(c("#C43C39", "#8064A2", "#5B8E7D"), DIST_GROUPS)
DIST_FAMILY_LEVELS <- c("Sozialdemokratisch", "Liberal", "Grün", "Christlich/konservativ", "Andere",
                        "Populistisch-radikal links", "Populistisch-radikal rechts", "Populistisch",
                        "Radikal links", "Radikal rechts")
DIST_FAMILY_COLORS <- setNames(c("#D55E00", "#E69F00", "#009E73", "#0072B2", "#888888",
                                "#7A5195", "#C43C39", "#5B4540", "#4575B4", "#CC9A45"), DIST_FAMILY_LEVELS)
DIST_FAMILY_LABELS <- setNames(DIST_FAMILY_LEVELS, DIST_FAMILY_LEVELS)
DIST_FAMILY_LABELS[6:7] <- c("Populistisch-\nradikal links", "Populistisch-\nradikal rechts")

distribution_reading_note <- c(
  "Jeder Punkt steht für eine Partei. Alle zählen gleich. Die Box zeigt die mittleren 50 %, der Strich den Median.",
  "Beschriftet ist je Untersuchungsland und Gruppe die stimmenstärkste erfasste Partei der Untersuchungswahl."
)

# Definitionen und Skalenanker: lokales POPPA Integrated Codebook V2.
# Originalrichtungen bleiben erhalten. Insbesondere peopleimm NICHT umpolen.
distribution_dictionary <- function() tibble::tribble(
  ~variable, ~data_variable, ~title, ~panel_title, ~year, ~definition,
  "democracy", "democracy", "Bindung an demokratische Regeln und Normen", "Demokratische Regelbindung", 2023L,
  "democracy: Vorrang eigener politischer Vorteile (0) oder demokratischer Regeln und Normen (10).",
  "compromise", "compromise", "Kompromissbereitschaft", "Kompromissbereitschaft", 2023L,
  "compromise: Bereitschaft, politische Kompromisse zu akzeptieren (0 = niemals; 10 = fast immer).",
  "saliencecult", "saliencecult", "Bedeutung kultureller Themen", "Bedeutung kultureller Themen", 2023L,
  "saliencecult: Wichtigkeit von Einwanderung, Nativismus, Lebensstil und Bürgerrechten/Law-and-Order (0 = überhaupt nicht wichtig; 10 = sehr wichtig). Keine Aussage über die Positionsrichtung.",
  "peopleimm", "peopleimm", "Einbeziehung von Menschen mit Migrationshintergrund", "Einbeziehung in das Volk", 2023L,
  "peopleimm: Einbeziehung von Bürgerinnen und Bürgern mit Migrationshintergrund in das Volk (0 = vollständiger Ausschluss; 5 = weder Ein- noch Ausschluss; 10 = vollständige Einbeziehung).",
  "indivisible", "indivisible", "Vorstellung eines homogenen Volkes", "Homogenität des Volkes", 2023L,
  "indivisible: Ausmaß, in dem die Partei die gewöhnlichen Bürgerinnen und Bürger als unteilbar bzw. homogen betrachtet (0 = überhaupt nicht; 10 = sehr unteilbar/homogen).",
  "personalized", "personalised", "Personalisierung der Parteiführung", "Personalisierte Führung", 2018L,
  "personalized (Datenspalte: personalised): Personalisierung der Parteiführung (0 = überhaupt nicht; 10 = sehr stark personalisiert). Nur 2018 erhoben."
)

assign_distribution_families <- function(d, scheme = "ten") {
  stopifnot(scheme %in% c("ten", "poppa"))
  base_family <- case_when(
    d$family_label == "Social Democratic" ~ "Sozialdemokratisch",
    d$family_label == "Liberal" ~ "Liberal", d$family_label == "Green" ~ "Grün",
    d$family_label %in% c("Christian Democratic", "Conservatives") ~ "Christlich/konservativ",
    d$family_label == "Radical Left" ~ "Radikal links",
    d$family_label == "Radical Right" ~ "Radikal rechts", TRUE ~ "Andere")
  color_family <- if (scheme == "ten") case_when(
    d$populist_core & as.character(d$populist_class) == "Populistisch-radikal links" ~ "Populistisch-radikal links",
    d$populist_core & as.character(d$populist_class) == "Populistisch-radikal rechts" ~ "Populistisch-radikal rechts",
    d$populist_core ~ "Populistisch", TRUE ~ base_family) else base_family
  d |> mutate(color_family = factor(color_family, levels = DIST_FAMILY_LEVELS),
              comparison_group = factor(comparison_group, levels = DIST_GROUPS))
}

load_distribution_data <- function(scheme = "ten") {
  crosswalk_file <- file.path(DIST_INPUT, "data/03_poppa_populist_crosswalk.rds")
  if (!file.exists(crosswalk_file)) stop("Zuerst Abschnitt kontext-11 ausfuehren: die POPPA-Klassifikation fehlt.")
  crosswalk <- as_tibble(readRDS(crosswalk_file))
  integrated <- as_tibble(readRDS(file.path(DIST_RAW, "data/poppa_integrated_v2.rds"))) |>
    mutate(wave_year = if_else(grepl("2018", wave), 2018L, 2023L))
  keys <- c("country_short", "poppa_id", "wave_year")
  stopifnot(!anyDuplicated(crosswalk[keys]), !anyDuplicated(integrated[keys]),
            nrow(anti_join(integrated, crosswalk, by = keys)) == 0L,
            nrow(anti_join(crosswalk, integrated, by = keys)) == 0L)
  # Klassifikation unveraendert wie Abbildung 03, Messwerte frisch aus Rohdaten.
  base <- integrated |> select(country_short, poppa_id, wave_year, party_short,
    family_label, personalised) |>
    left_join(crosswalk |> select(all_of(keys), populist_core, populist_class, comparison_group), by = keys)
  stopifnot(!anyNA(base$comparison_group), !anyNA(base$populist_core))
  w2_raw <- as_tibble(readRDS(file.path(DIST_RAW, "data/poppa2_v2.rds"))) |>
    mutate(wave_year = 2023L)
  excluded_parties <- w2_raw |> anti_join(base, by = keys) |>
    select(all_of(keys), party_short, party_name_english) |>
    mutate(reason = "Keine Parteifamilienzuordnung in der integrierten POPPA-Datei; nicht nachtraeglich imputiert.")
  w2 <- w2_raw |>
    select(all_of(keys), democracy, compromise, saliencecult, peopleimm, indivisible)
  stopifnot(!anyDuplicated(w2[keys]),
            nrow(anti_join(filter(base, wave_year == 2023L), w2, by = keys)) == 0L)
  d <- base |> left_join(w2, by = keys) |> assign_distribution_families(scheme)
  dictionary <- distribution_dictionary()
  long <- d |> pivot_longer(all_of(dictionary$data_variable), names_to = "data_variable", values_to = "value") |>
    left_join(dictionary, by = "data_variable") |>
    filter(wave_year == year) |> arrange(variable, comparison_group, country_short, poppa_id)
  invalid <- long |> filter(is.finite(value), value < 0 | value > 10)
  if (nrow(invalid)) stop("Wert ausserhalb der POPPA-Skala 0–10: Quelldaten pruefen.")
  stopifnot(!anyNA(long$color_family), !anyDuplicated(long[c(keys, "variable")]),
            all(is.na(d$personalised[d$wave_year == 2023L])))
  # Alle Parteien haben dieselbe Darstellungsgroesse; kein Stimmenfilter.
  # Jitter verschiebt ausschliesslich X, nicht die gemessenen Merkmalswerte.
  set.seed(260909L)
  long <- long |> mutate(point_x = as.integer(comparison_group) + runif(n(), -0.29, 0.29))
  list(all = long, observed = filter(long, is.finite(value)), dictionary = dictionary,
       color_scheme = scheme, excluded_parties = excluded_parties)
}

distribution_summary <- function(d) {
  d$all |> group_by(variable, wave_year, comparison_group) |>
    summarise(n_total = n(), n_observed = sum(is.finite(value)), n_missing = sum(!is.finite(value)),
      mean = if (n_observed > 0) mean(value[is.finite(value)]) else NA_real_,
      median = if (n_observed > 0) median(value[is.finite(value)]) else NA_real_,
      q25 = if (n_observed > 0) unname(quantile(value[is.finite(value)], 0.25)) else NA_real_,
      q75 = if (n_observed > 0) unname(quantile(value[is.finite(value)], 0.75)) else NA_real_, .groups = "drop")
}

select_distribution_case_parties <- function(d) {
  # Gleiche Auswahlregel wie im bisherigen Violinplot 03b. Die vorhandene
  # Fallwahltabelle liefert NUR die Auswahlprioritaet, keine Plotgewichte.
  roster_file <- file.path(DIST_INPUT, "data/05_poppa_context_parties_at_case_elections.csv")
  if (!file.exists(roster_file)) stop("Fallwahltabelle aus Abschnitt kontext-11 fehlt.")
  votes <- read_csv(roster_file, show_col_types = FALSE) |>
    distinct(country_short, party_short, case_vote_share)
  stopifnot(!anyDuplicated(votes[c("country_short", "party_short")]))
  eligible <- d$all |>
    distinct(country_short, wave_year, poppa_id, party_short, comparison_group) |>
    inner_join(votes, by = c("country_short", "party_short")) |>
    arrange(wave_year, country_short, comparison_group, desc(case_vote_share), poppa_id) |>
    group_by(wave_year, country_short, comparison_group) |> slice_head(n = 1L) |> ungroup()
  # Auswahl vor Ausschluss fehlender Einzelwerte: keine wechselnden Ersatzparteien
  # je Indikator. Nicht verfuegbare Messwerte bleiben in der Auditdatei sichtbar.
  d$all |> inner_join(eligible |> select(country_short, wave_year, poppa_id, case_vote_share),
    by = c("country_short", "wave_year", "poppa_id")) |>
    mutate(party_label = paste0(country_short, ": ", party_short))
}

spread_distribution_labels <- function(y, gap = 0.45, lower = 0.22, upper = 9.78) {
  # Geordnete, deterministische Labelhoehen; die gemessenen Y-Werte bleiben
  # unberuehrt. Isotone Regression minimiert die notwendigen Verschiebungen.
  if (!length(y)) return(numeric())
  stopifnot(all(is.finite(y)), (length(y) - 1L) * gap <= upper - lower)
  ord <- order(y)
  offset <- seq_along(y) * gap - gap
  fit <- if (length(y) == 1L) y else stats::isoreg(seq_along(y), y[ord] - offset)$yf
  fit <- pmax(lower, pmin(upper - max(offset), fit)) + offset
  result <- numeric(length(y)); result[ord] <- fit
  result
}

make_nested_distribution_plot <- function(d, variables = c("democracy", "compromise"),
                                          label_cases = FALSE, compare_waves = FALSE,
                                          selected_cases = NULL) {
  stopifnot(length(variables) %in% 1:2, !anyDuplicated(variables), all(variables %in% d$dictionary$variable))
  info <- d$dictionary[match(variables, d$dictionary$variable), ]
  if (compare_waves) {
    # Ausdruecklicher Wellenvergleich desselben Messwerts (Abbildung 03b).
    stopifnot(n_distinct(info$data_variable) == 1L, n_distinct(info$year) == length(variables))
  } else if (n_distinct(info$year) != 1L) stop("Keine Mischung von 2018 und 2023 im selben Plot.")
  data <- d$observed |> filter(variable %in% variables) |>
    mutate(panel = factor(variable, levels = variables, labels = info$panel_title))
  summaries <- distribution_summary(d) |> filter(variable %in% variables) |>
    mutate(panel = factor(variable, levels = variables, labels = info$panel_title),
      median_label = paste0("Median: ", chartr(".", ",", sprintf("%.2f", median)), "\nn = ", n_observed))
  if (any(summaries$n_observed < 2L)) stop("Weniger als zwei gueltige Beobachtungen in einer Gruppe.")
  single <- length(variables) == 1L
  # Beschriftete Varianten erhalten feste Seitenstreifen je Kategorie. So liegen
  # Labels nicht in der Violine; Linien enden am tatsaechlich gezeichneten Punkt.
  centers <- if (label_cases) c(1, 2.7, 4.4) else 1:3
  violin_centers <- centers + if (label_cases) 0.25 else 0
  data <- data |> mutate(violin_x = violin_centers[as.integer(comparison_group)],
    draw_x = violin_x + (point_x - as.integer(comparison_group)) * if (label_cases) 0.22 / 0.29 else 1)
  summaries <- summaries |> mutate(violin_x = violin_centers[as.integer(comparison_group)])
  legend_levels <- if (d$color_scheme == "ten") DIST_FAMILY_LEVELS else DIST_FAMILY_LEVELS[c(1:5, 9, 10)]
  caption <- c(
    "Klassifizierbare Parteien, ungewichtet. Violine: Verteilung; Box: Median und mittlere 50 %. n: gültige Parteien.",
    if (d$color_scheme == "ten") "Gruppen und Farben: PopuList-/POPPA-Zuordnung der jeweiligen Welle." else
      "X-Achse: bisherige PopuList-/POPPA-Dreiteilung. Punktfarben: eigenständige POPPA-Parteifamilie der jeweiligen Welle.",
    "„Andere“: agrarische, konfessionelle, regionalistische Parteien und Parteien ohne Familienzuordnung.",
    if (label_cases) paste0("Beschriftet: je Land (AUT, DEU, GRC) und Hauptgruppe die stimmenstärkste verfügbare Partei ",
      "der Untersuchungswahl."),
    paste0(c("POPPA-Definition (gekürzt übersetzt): ", rep("", length(variables) - 1L)), info$definition)
  )
  if (label_cases && d$color_scheme == "ten" && identical(variables, c("democracy", "compromise"))) {
    caption <- c(poppa_classification_note, distribution_reading_note, poppa_other_families_note,
      "Links reicht die Skala vom Vorrang eigener politischer Vorteile (0) bis zum Vorrang demokratischer Regeln (10).",
      "Rechts reicht die Bereitschaft zu Kompromissen von „niemals“ (0) bis „fast immer“ (10).")
  }
  p <- ggplot(data, aes(violin_x, value)) +
    geom_violin(aes(group = comparison_group, fill = comparison_group), width = if (label_cases) 0.78 else 0.9,
                alpha = 0.14, color = NA, trim = TRUE, show.legend = FALSE) +
    geom_boxplot(aes(group = comparison_group), width = 0.19, outlier.shape = NA,
                 fill = "white", alpha = 0.65, color = "grey30", linewidth = 0.3) +
    geom_point(aes(x = draw_x, color = color_family), size = if (single) 1.25 else 1.05, alpha = 0.82) +
    geom_label(data = summaries, aes(x = violin_x, y = 10.72, label = median_label),
      inherit.aes = FALSE, size = if (label_cases) dissertation_geom_text_size() else 2.6, fontface = "bold", lineheight = 1.05,
      linewidth = 0.16, label.padding = grid::unit(0.12, "lines"), fill = "white") +
    scale_fill_manual(values = DIST_GROUP_COLORS, guide = "none") +
    scale_color_manual(values = DIST_FAMILY_COLORS, breaks = legend_levels,
                       limits = legend_levels, labels = DIST_FAMILY_LABELS, drop = FALSE) +
    scale_x_continuous(breaks = violin_centers, labels = unname(DIST_GROUP_LABELS),
                       limits = if (label_cases) c(-0.22, 5.22) else c(0.48, 3.52),
                       expand = expansion(mult = 0)) +
    scale_y_continuous(breaks = seq(0, 10, 2), expand = expansion(mult = 0)) +
    coord_cartesian(ylim = c(-0.12, 11.25)) +
    guides(color = guide_legend(ncol = if (length(legend_levels) == 10) 5 else 4, byrow = TRUE,
                               override.aes = list(size = 1.5, alpha = 1))) +
    theme_minimal(base_size = 14) +
    theme(plot.title.position = "plot", plot.caption.position = "plot",
      plot.title = element_text(face = "bold", hjust = 0), plot.subtitle = element_text(color = "grey30"),
      plot.caption = element_text(hjust = 0, lineheight = 1.08, color = "grey30"),
      strip.text = element_text(face = "bold", hjust = 0), strip.placement = "outside",
      panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
      legend.position = "top", legend.title = element_blank(), legend.justification = "left",
      legend.box.spacing = grid::unit(2, "mm"), legend.key.height = grid::unit(2.5, "mm"),
      legend.margin = margin(0, 0, 0, 0), legend.spacing.x = grid::unit(1.5, "mm"),
      axis.text.x = element_text(angle = 0, hjust = 0.5, lineheight = 1.05),
      plot.margin = margin(8, 10, 8, 8)) +
    labs(title = if (single) info$title else "Demokratische Regelbindung und Kompromissbereitschaft",
      subtitle = paste0("POPPA ", unique(info$year), ": drei Vergleichsgruppen, Punkte nach Parteifamilie"),
      x = NULL, y = "POPPA-Merkmalswert [0–10]", color = NULL,
      caption = diss_wrap_caption(caption, width = 114))
  if (!single) p <- p + facet_wrap(~panel, nrow = 1)
  if (label_cases) {
    selected <- if (is.null(selected_cases)) select_distribution_case_parties(d) else selected_cases
    selected <- selected |> filter(variable %in% variables, is.finite(value))
    labels <- data |> semi_join(selected, by = c("country_short", "wave_year", "poppa_id", "variable")) |>
      arrange(variable, comparison_group, value, country_short, poppa_id) |>
      mutate(label_x = centers[as.integer(comparison_group)] - 0.20,
        party_label = paste0(country_short, if (single) ": " else ":\n", party_short)) |>
      group_by(variable, comparison_group) |>
      mutate(label_y = spread_distribution_labels(value, gap = if (single) 0.45 else 0.72)) |> ungroup()
    p <- p +
      geom_segment(data = labels, aes(x = label_x + 0.035, y = label_y, xend = draw_x, yend = value),
        inherit.aes = FALSE, linewidth = 0.25, color = "grey40", show.legend = FALSE) +
      geom_point(data = labels, aes(x = draw_x, y = value, color = color_family), inherit.aes = FALSE,
        shape = 21, fill = "white", size = 2.35, stroke = 0.45, show.legend = FALSE) +
      geom_point(data = labels, aes(x = draw_x, y = value, color = color_family), inherit.aes = FALSE,
        size = 1.25, show.legend = FALSE) +
      geom_label(data = labels, aes(x = label_x, y = label_y, label = party_label, color = color_family),
        inherit.aes = FALSE, hjust = 1, size = 5.3 / ggplot2::.pt, lineheight = 0.95,
        label.padding = grid::unit(0.10, "lines"), label.r = grid::unit(0.06, "lines"),
        linewidth = 0.18, fill = "white", show.legend = FALSE)
    attr(p, "case_label_positions") <- labels
  }
  p
}

make_populism_distribution_comparison <- function(crosswalk, case_labels) {
  # Gleicher Plotbaukasten wie democracy/compromise: drei Verteilungen, Farben
  # nach zehn Familien, seitliche Beschriftungsstreifen und eine gemeinsame Legende.
  # Die zwei Panels zeigen weiterhin unabhaengige Wellen, kein balanciertes Panel.
  years <- c(2018L, 2023L)
  variables <- paste0("populism_", years)
  data <- crosswalk |> filter(wave_year %in% years) |>
    assign_distribution_families("ten") |>
    mutate(variable = paste0("populism_", wave_year), value = populism_mean) |>
    arrange(variable, comparison_group, country_short, poppa_id)
  stopifnot(!anyDuplicated(data[c("country_short", "poppa_id", "wave_year")]),
            !anyNA(data$color_family), !anyNA(data$comparison_group),
            all(data$value[is.finite(data$value)] >= 0 & data$value[is.finite(data$value)] <= 10))
  set.seed(260909L)
  data <- data |> mutate(point_x = as.integer(comparison_group) + runif(n(), -0.29, 0.29))
  dictionary <- tibble::tibble(variable = variables, data_variable = "populism_mean",
    title = "Populismuswerte im breiteren Parteiensystem", panel_title = as.character(years),
    year = years, definition = "POPPA-Populismuswert: 0 = niedrig; 10 = hoch.")
  plot_data <- list(all = data, observed = filter(data, is.finite(value)),
                    dictionary = dictionary, color_scheme = "ten")
  # Die Auswahl kommt unveraendert aus dem Hauptskript, nicht aus den Farben.
  selected <- case_labels |>
    transmute(country_short, wave_year, poppa_id,
              variable = paste0("populism_", wave_year), value = populism_mean)
  stopifnot(!anyDuplicated(selected[c("country_short", "poppa_id", "wave_year")]))
  p <- make_nested_distribution_plot(plot_data, variables, label_cases = TRUE,
                                    compare_waves = TRUE, selected_cases = selected) +
    labs(title = "Populismuswerte im breiteren Parteiensystem: Fallparteien",
      subtitle = "POPPA 2018 und 2023: drei Vergleichsgruppen, Punkte nach Parteifamilie",
      y = "POPPA-Populismuswert [0–10]",
      caption = diss_wrap_caption(c(
        poppa_classification_note, distribution_reading_note, poppa_other_families_note,
        "2018 und 2023 wurden teilweise unterschiedliche Parteien bewertet."
      ), width = 114))
  attr(p, "distribution_summary") <- distribution_summary(plot_data)
  p
}

run_nested_distributions <- function() {
  scheme <- Sys.getenv("POPPA_DISTRIBUTION_COLORS", "ten")
  include_2018 <- tolower(Sys.getenv("POPPA_PERSONALISED_2018", "true")) %in% c("true", "1", "yes")
  variants <- Sys.getenv("POPPA_DISTRIBUTION_VARIANTS", "both")
  stopifnot(variants %in% c("both", "plain", "labeled"))
  data <- load_distribution_data(scheme)
  for (folder in c("plots", "data", "tables", "logs")) dir.create(file.path(DIST_OUT, folder), recursive = TRUE, showWarnings = FALSE)
  specifications <- list(
    `26a_poppa_2023_democracy_compromise_nested_families.png` = c("democracy", "compromise"),
    `26b_poppa_2023_saliencecult_nested_families.png` = "saliencecult",
    `26c_poppa_2023_peopleimm_nested_families.png` = "peopleimm",
    `26d_poppa_2023_indivisible_nested_families.png` = "indivisible")
  if (include_2018) specifications[["26e_poppa_2018_personalised_nested_families.png"]] <- "personalized"
  saved <- character()
  label_positions <- list()
  for (filename in names(specifications)) {
    for (labeled in if (variants == "both") c(FALSE, TRUE) else variants == "labeled") {
      plot <- make_nested_distribution_plot(data, specifications[[filename]], label_cases = labeled)
      output_name <- if (labeled) sub("\\.png$", "_selected_case_parties.png", filename) else filename
      save_dissertation_figure(plot, filename = file.path(DIST_OUT, "plots", output_name),
        width_mm = 155, height_mm = (if (length(specifications[[filename]]) == 2L) 137 else 124) + if (labeled) 8 else 0,
        dpi = 600, harmonize_text_sizes = TRUE, harmonize_text_geoms = !labeled, also_pdf = FALSE, bg = "white")
      saved <- c(saved, output_name)
      if (labeled) label_positions[[filename]] <- attr(plot, "case_label_positions") |> mutate(plot_file = output_name)
    }
  }
  if (length(label_positions)) {
    write_csv(bind_rows(label_positions), file.path(DIST_OUT, "data/26_poppa_nested_case_label_positions.csv"))
    write_csv(select_distribution_case_parties(data), file.path(DIST_OUT, "tables/26_poppa_nested_selected_case_parties.csv"))
  }
  if (variants != "labeled") {
  write_csv(data$all, file.path(DIST_OUT, "data/26_poppa_nested_distribution_values.csv"))
  write_csv(distribution_summary(data), file.path(DIST_OUT, "tables/26_poppa_nested_distribution_summary.csv"))
  write_csv(data$dictionary, file.path(DIST_OUT, "tables/26_poppa_variable_definitions.csv"))
  write_csv(data$excluded_parties, file.path(DIST_OUT, "tables/26_poppa_missing_family_assignment.csv"))
  }
  writeLines(c(paste("Farbklassifikation:", scheme), paste("Erstellte PNGs:", length(saved)),
    paste("Ausgabevarianten:", variants),
    if (length(label_positions)) paste0("Labels: identische Fallparteien wie im bisherigen Violinplot 03b; ",
      "je Land, Welle und Hauptgruppe die stimmenstaerkste verfuegbare Partei der Untersuchungswahl."),
    if (length(label_positions)) "Beschriftung aendert ausschliesslich die Darstellung. Messwerte und Kennwerte unveraendert.",
    "Personalized/personalised: ausschliesslich 2018. Kein 2023-Plot und keine Imputation.",
    paste("Zusaetzlicher 2018-Plot:", include_2018),
    "Indivisible: in beiden Wellen erhoben; hier ausschliesslich 2023 dargestellt.",
    "Peopleimm unveraendert: hohe Werte = Inklusion. Saliencecult = Wichtigkeit, nicht Positionsrichtung.",
    "Fehlende Werte: je Variable ausgeschlossen; democracy und compromise werden NICHT paarweise auf vollstaendige Faelle beschraenkt.",
    "Ungewichtete Parteienverteilungen. Keine Wahlanteilsfilter oder neuen Modelle.",
    paste("Parteien ohne Zuordnung in der integrierten Datei ausgeschlossen:", nrow(data$excluded_parties)),
    "Quelle: data/raw/party_populism/poppa_2023_dataverse_v3/documentation/poppa_codebook_v2.html"),
    file.path(DIST_OUT, if (variants == "labeled") "logs/26_poppa_nested_labeled_validation.txt" else
      "logs/26_poppa_nested_distribution_validation.txt"))
  message(length(saved), " PNGs gespeichert unter ", file.path(DIST_OUT, "plots"))
  invisible(data)
}
if (!isTRUE(getOption("poppa_distribution_definitions_only"))) nested_distribution_data <- run_nested_distributions()
# @ende

# grafik-theorie  Theoriegrafik für Kapitel 3 ----
# @schritt grafik-theorie
# Rekonstruktion der einfachen Theorieabbildung als Vektorgrafik, anschliessend
# Rasterung in der einheitlichen Manuskriptbreite. Die inhaltliche und visuelle
# Struktur der vorhandenen PNG wird beibehalten.

suppressPackageStartupMessages({
  library(ggplot2)
  library(grid)
})

source(if (file.exists("analysis/_figure_style.R")) {
  "analysis/_figure_style.R"
} else {
  "../_figure_style.R"
})

project_root <- diss_project_root()
target <- file.path(project_root, "figures", "manuscript", "TR_1.png")

# Koordinaten wurden aus der bestehenden 1715 x 1256 px-Abbildung uebernommen.
top_x <- c(0.17, 0.50, 0.83)
top_label <- c(
  "Populistische\nPerspektive auf\nDemokratie",
  "Pragmatische\nPerspektive auf\nDemokratie",
  "Exklusionistische\nPerspektive auf\nDemokratie"
)
bottom_label <- c(
  "Anti-\npopulistisch", "Anti-\npragmatisch", "Anti-\nexklusionistisch"
)

p <- ggplot() +
  annotation_custom(
    grid::roundrectGrob(
      x = 0.5, y = 0.45, width = 0.82, height = 0.26,
      r = unit(0.025, "snpc"),
      gp = gpar(fill = NA, col = "grey55", lwd = 3.2, lty = "dotted")
    ),
    xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf
  ) +
  annotate(
    "segment", x = top_x, xend = top_x, y = 0.15, yend = 0.79,
    linewidth = 1.35,
    arrow = arrow(ends = "both", type = "closed", length = unit(0.020, "npc"))
  ) +
  annotate(
    "segment",
    x = c(0.17, 0.50), xend = c(0.50, 0.83),
    y = c(0.76, 0.15), yend = c(0.15, 0.76),
    color = "#FF1010", linewidth = 1.1, linetype = "dashed"
  ) +
  annotate(
    "segment",
    x = c(0.17, 0.50), xend = c(0.50, 0.83),
    y = c(0.17, 0.76), yend = c(0.76, 0.17),
    color = "#10A8E8", linewidth = 1.1, linetype = "dashed"
  ) +
  annotate(
    "text", x = top_x, y = 0.91, label = top_label,
    family = "Times", size = 7.5 / ggplot2::.pt, lineheight = 0.94
  ) +
  annotate(
    "text", x = top_x, y = 0.065, label = bottom_label,
    family = "Times", size = 6 / ggplot2::.pt, lineheight = 0.94
  ) +
  annotate(
    "text", x = c(0.37, 0.63), y = 0.45,
    label = "Grauzone", family = "Times",
    size = 5.5 / ggplot2::.pt, color = "black"
  ) +
  coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), clip = "off") +
  theme_void() +
  theme(
    plot.margin = margin(t = 8, r = 8, b = 8, l = 8),
    plot.background = element_rect(fill = "transparent", color = NA),
    panel.background = element_rect(fill = "transparent", color = NA)
  )

# 1715:1256 entspricht exakt dem bisherigen Seitenverhaeltnis.
save_manuscript_layout_copy(
  plot = p,
  filename = target,
  original_width = 1715,
  original_height = 1256,
  original_units = "px",
  original_dpi = 281,
  harmonize_text_geoms = FALSE,
  bg = "transparent"
)

message("Manuskriptkopie: ", target)
# @ende


# grafik-druckanhang  RQ1- und RQ2-Abbildungen A.1 bis A.6 setzen ----
# @schritt grafik-druckanhang
source("ablauf/druckgrafiken/rq1_abbildungen.R", local = TRUE)
source("ablauf/druckgrafiken/rq2_abbildungen.R", local = TRUE)

# Wie beim Quarto-Buchrender mit knitr zeichnen und mit pdfcrop zuschneiden.
if (!nzchar(Sys.which("pdfcrop")) && dir.exists("/Library/TeX/texbin")) {
  Sys.setenv(PATH = paste("/Library/TeX/texbin", Sys.getenv("PATH"), sep = .Platform$path.sep))
}
if (!nzchar(Sys.which("pdfcrop")) || !nzchar(Sys.which("gs"))) {
  stop("Für die Druckabbildungen werden pdfcrop und Ghostscript (gs) benötigt.")
}
ziel <- file.path(getwd(), "figures", "manuscript", "druckanhang")
dir.create(ziel, recursive = TRUE, showWarnings = FALSE)
knitr::opts_knit$set(root.dir = getwd())
knitr::opts_chunk$set(dev = "pdf", fig.path = paste0(ziel, "/"), fig.width = 6.1,
                      fig.process = knitr::plot_crop)
knitr::knit("ablauf/druckgrafiken/plots.Rmd", output = tempfile(fileext = ".md"),
            quiet = TRUE, envir = environment())
# @ende


# grafik-vdem-druck  V-Dem-Übersichten im Layout der Druckfassung exportieren ----
# @schritt grafik-vdem-druck
# Der Druckexport zeichnet die drei Buchgrafiken in einer eigenen R-Sitzung.
# Die Arbeitsfassungen und Einzelgrafiken entstehen bereits in kontext-04.
source("ablauf/baustein.R", local = TRUE)
Sys.setenv(DISS_MANUSCRIPT_ONLY = "true")
options(device = function(...) grDevices::pdf(file = NULL, ...))
eval(abschnitt_ausdruecke("kontext-04"), envir = environment())
# @ende

})
