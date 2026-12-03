# CSES-Daten importieren und bereinigen
#
# Eingaben: CSES-Modul 5 und die historische Zuordnung der Parteicodes.
# Ergebnis: Bereinigte Befragungsdaten für die nachfolgende Operationalisierung.
#
# Abschnitte in Ausführungsreihenfolge
#   01.01                 CSES5 importieren und Parteicodes zuordnen (beide Wege)
#   01.02                 Befragungsdaten bereinigen (beide Wege)
#
# Gesamten Baustein in der Laufkopie starten: Rscript --vanilla skripte/01_Datenbereinigung.R
# Einzelnen Abschnitt starten, z. B.: python3 replikation.py schritt 01.01
# Jeder R-Abschnitt läuft in einer eigenen R-Sitzung.

source("ablauf/baustein.R", local = TRUE)

# Beim direkten Aufruf startet der Baustein sofort. Beim Sourcen in RStudio
# bleibt die Sitzung nach der Ausführung geöffnet.
if (!interactive() && sys.nframe() == 0L) {
  baustein_starten("daten")
  quit(save = "no")
}

baustein_starten("daten", {

# 01.01  CSES5 importieren und Parteicodes zuordnen ----
# @schritt 01.01
# COMPARATIVE ELECTION STUDIES 5

library(dplyr)
library(ggplot2)
library(tidyr)
library(purrr)


# Datensatz laden
load(here::here("data", "raw", "cses5", "cses5.rdata"))

# Liste der enthaltenen Objekte anzeigen
ls()


df_cses <- cses5  # Falls das geladene Objekt `cses5` heißt
str(df_cses)  # Überblick über die Struktur
glimpse(df_cses)  # Falls es ein DataFrame ist



df_all <- df_cses %>%
  filter(E1003 %in% c(04002017, 20802019, 24602019, 25002017, 30002015, 30002019,
                      37202016, 38002018, 52802017, 52802021, 57802017, 75202018,
                      82602017, 82602019, 84002016, 84002020, 27602017, 27602021,
                      61602019, 34802018, 20302017, 20302021, 75602019, 62002019))


df_all <- df_all %>%
  select(
    E2022, # RURAL OR URBAN
    E2006, # CURRENT EMPLOYMENT STATUS
    E2003, # EDUCATION
    E2002, # GENDER
    E2008, # SOCIO ECONOMIC STATUS
    E2009, # EMPLOYMENT TYPE - PUBLIC OR PRIVATE
    E2011, # HOUSEHOLD INCOME
    E2001_Y, # DATE OF BIRTH
    E2001_A, # AGE IN YEARS
    E1006_VDEM, # V-DEM IDENTIFIER
    E1004, # ID ELECTION STUDY
    E1009, # ID REPSONDENT
    E1006, # ID POLITY CSES CODE
    E1008,  # ELECTION YEAR
    E1012_1, # POLITY WEIGHT: SAMPLE
    E1012_2, # POLITY WEIGHT: DEMOGRAPHIC
    E1012_3,  # POLITY WEIGHT: POLITICAL
    E3001, E3002, E3003, # POLITISCHES INTERESSE
    E3004_1, E3004_1_PT, E3004_2, E3004_3, E3004_4, E3004_5, E3004_6, E3004_7, E3004_8_PT, # CSES 5 ATTITUDES ABOUT ELITES
    E3005_1, E3005_2, E3005_3, E3005_4, E3005_5, # OUT GROUP ATTITUDES
    E3006_1, E3006_2, E3006_3, E3006_4, E3006_5_PT, E3006_6_PT, E3006_7_PT, E3006_8_PT, # CSES NATIONAL IDENTITY
    E3007, # HOW WIDESPREED IS CORRUPTION
    E3008, # SHOULD GOVERNMENT DECREASE INCOME DIFFERENCES
    E3009, # GOVERNMENT PERFORMANCE: GENERAL
    E3016_1, E3016_2, # POWER AND VOTING MAKES A DIFFERENCE
    E3020, # LEFT-RIGHT SELF ASSESMENT
    E3010_1, # IS THERE A PARTY THAT REPRESENTS RESPONDENT'S VIEWS
    E3010_2, # PARTY THAT REPRESENTS RESPONDENT'S VIEWS BEST
    E3011, # STATE OF THE ECONOMY
    E3012, # TURNOUT MAIN ELECTION
    E3012_TS, # TURNOUT SWITCHER BETWEEN CURRENT ELECTION AND PREVIOUS ELECTION
    E3013_PR_1, # VOTE CHOICE CURRENT PRESIDENTIAL ELECTION
    E3014_PR_1, # PREVIOUS PRESIDENTIAL ELECTION: DID RESPONDENT CAST A BALLOT - 1ST ROUND
    E3015_PR_1, # PREVIOUS PRESIDENTIAL ELECTION: VOTE CHOICE - 1ST ROUND
    E3013_LH_PL, # CURRENT LOWER HOUSE ELECTION (PARLIAMENT): VOTE CHOICE - PARTY LIST
    E3014_LH, # PREVIOUS LOWER HOUSE ELECTION: DID RESPONDENT CAST A BALLOT
    E3015_LH_PL, # PREVIOUS LOWER HOUSE ELECTION: VOTE CHOICE - PARTY LIST
    E3013_VS_1, # Whether or not the respondent reports voting for the same party/coalition in the current and previous election.
    E3024_1, # ARE YOU CLOSE TO ANY POLITICAL PARTY
    E3024_2, # DO YOU FEEL CLOSER TO ONE PARTY
    E3024_3, # WHICH PARTY DO YOU FEEL CLOSEST TO
    E3024_4, # DEGREE OF CLOSENESS TO THIS PARTY
    E3023, # SATISFACTION WITH DEMOCRACY
    E5000_A, E5000_B, E5000_C, E5000_D, E5000_E, E5000_E, E5000_F, E5000_G, E5000_H, E5000_I, # Partei-Codes für Makrodaten: Parteien A-I
    E5006_1, # ELECTION TURNOUT REGISTERED VOTERS
    E5010, # Partei des Premierministers vor der Nachwahlbefragung
    E5014, # Partei des Premierministers nach der Nachwahlbefragung
    E5017_A, E5017_B, E5017_C,E5017_D, E5017_E, E5017_E, E5017_F, E5017_G, E5017_H, E5017_I, # Experteneinschätzung Partei nach Parteifamilie: Parteien A-I
    E5018_A, E5018_B, E5018_C,E5018_D, E5018_E, E5018_E, E5018_F, E5018_G, E5018_H, E5018_I, # Experteneinschätzung Partei nach Links-Rechts: Parteien A-I
    E5020, E5020_A, E5020_B, E5020_C,E5020_D, E5020_E, E5020_E, E5020_F, E5020_G, E5020_H, E5020_I, # Experteneinschätzung Partei nach Populismusskala: Parteien A-I
    E5021_1, E5021_2, E5021_3, E5021_4,E5021_5, # Most Salient Factor in Election
    E5050, # AGE OF POLITY (z. B BRD seit 1949 etc.)
    E2001_GG, # BIRTH GENERATION: GREATEST GENERATION (BORN 1927 OR BEFORE)
    E2001_GS, # BIRTH GENERATION: SILENT GENERATION  (BORN FROM 1928 TO 1945)
    E2001_GBB, # BIRTH GENERATION: BABY BOOMERS (BORN FROM 1946 TO 1964)
    E2001_GX, # BIRTH GENERATION: GENERATION X (BORN FROM 1965 TO 1980)
    E2001_GY, # BIRTH GENERATION: GENERATION Y (BORN FROM 1981 TO 1996)
    E2001_GZ, # BIRTH GENERATION: GENERATION Z  (BORN FROM 1997 ONWARDS)
    E5075, # PERCENTAGE OF WOMAN IN PARLIAMENT
    E5078, # EFFECTIVE NUMBER OF PARTIES
    E5082_1, # DIRECT DEMOCRACY: REFERENDUM MANDATORY
    E5082_2, # DIRECT DEMOCRACY: REFERENDUM OPTIONAL
    E5082_3, # DIRECT DEMOCRACY: REFERENDUMS BY CITIZEN INITIATIVE
    E5082_4, # DIRECT DEMOCRACY: REFERENDUM RESULT BINDING OR CONSULTATIVE
    E5092, # GINI COEFFICIENT OF EQUALIZED DISPOSABLE  INCOME - (YEAR CLOSEST TO ELECTION YEAR AVAILABLE)
    E5095_1, # INFLATION, GDP DEFLATOR (ANNUAL %) (WORLD BANK) - TIME T
    E5095_2, # INFLATION, GDP DEFLATOR (ANNUAL %) (WORLD BANK) - TIME T - 1
    E5095_3, # INFLATION, GDP DEFLATOR (ANNUAL %) (WORLD BANK) - TIME T - 2
    E5099_1, # UNEMPLOYMENT, TOTAL (WORLD BANK) - TIME T
    E5099_2, # UNEMPLOYMENT, TOTAL (WORLD BANK) - TIME T - 1
    E5099_3, # UNEMPLOYMENT, TOTAL (WORLD BANK) - TIME T - 2
    E5100_1, # UNEMPLOYMENT, TOTAL FOR PEOPLE AGED 15-24 YEARS (WORLD BANK) - TIME T
    E5100_2, # UNEMPLOYMENT, TOTAL FOR PEOPLE AGED 15-24 YEARS (WORLD BANK) - TIME T -1
    E5100_3, # UNEMPLOYMENT, TOTAL FOR PEOPLE AGED 15-24 YEARS (WORLD BANK) - TIME T - 2
    E5102, # Corruptio Perception Index (CPI)
    E5105_1, # NET MIGRATION RATE 2000-2005
    E5105_2, # NET MIGRATION RATE 2005-2010
    E5105_3, # NET MIGRATION RATE 2010-2015
    E5105_4, # NET MIGRATION RATE 2015-2020
    E5106_1, # POPULATION BY CITIZENSHIP: PERCENTAGE OF POPULATION WHO ARE CITIZENS
    E5106_2, # POPULATION BY CITIZENSHIP: PERCENTAGE OF POPULATION FOREIGN BORN/NOT CITIZEN
    E5106_3, # POPULATION BY CITIZENSHIP: PERCENTAGE OF POPULATION UNKNOWN CITIZENSHIP STATUS
    E5200_A, E5200_B, E5200_C, E5200_D, E5200_E, E5200_E, E5200_F, E5200_G, E5200_H, E5200_I, # MANIFESTO RESEARCH ON POLITICAL REPRESENTATION (MARPOR/CMP) IDENTIFIER: Parteien A-I
    E5201_A, E5201_B, E5201_C, E5201_D, E5201_E, E5201_F, E5201_G, E5201_H, E5201_I, # PARLIAMENTS AND GOVERNMENT DATABASE (ParlGov) IDENTIFIER: Parteien A–I
    E5202_A, E5202_B, E5202_C, E5202_D, E5202_E, E5202_F, E5202_G, E5202_H, E5202_I, # CHAPEL HILL EXPERT SURVEY (CHES) IDENTIFIER: Parteien A–I
    E3019_A, E3019_B, E3019_C, E3019_D, E3019_E, E3019_E, E3019_F, E3019_G, E3019_H, E3019_I, # RESPONDENTS LEFT RIGHT PLACEMENT OF PARTY: Parteien A-I
    E3017_A, E3017_B, E3017_C, E3017_D, E3017_E, E3017_E, E3017_F, E3017_G, E3017_H, E3017_I, # RESPONDENTS LIKEABILITY OF PARTY: Parteien A-I
    E3018_A, E3018_B, E3018_C, E3018_D, E3018_E, E3018_E, E3018_F, E3018_G, E3018_H, E3018_I, # RESPONDENTS LIKEABILITY OF LEADER: Leader A-I
    E5001_A, E5001_B, E5001_C, E5001_D, E5001_E, E5001_E, E5001_F, E5001_G, E5001_H, E5001_I # PARTY ELECTION VOTE SHARE: Parteien A-I
  )


df_all <- df_all %>%
  rename(
    rural_urban              = E2022,          # RURAL OR URBAN
    employment_status        = E2006,          # CURRENT EMPLOYMENT STATUS
    education                = E2003,          # EDUCATION
    gender                   = E2002,          # GENDER
    ses_subjective           = E2008,          # SOCIO ECONOMIC STATUS
    employment_sector        = E2009,          # EMPLOYMENT TYPE - PUBLIC OR PRIVATE
    hh_income_code           = E2011,          # HOUSEHOLD INCOME (code)
    birth_year               = E2001_Y,        # DATE OF BIRTH (year)
    age                      = E2001_A,        # AGE IN YEARS
    vdem_id                  = E1006_VDEM,     # V-DEM IDENTIFIER
    election_study_id        = E1004,          # ID ELECTION STUDY
    respondent_id            = E1009,          # ID RESPONDENT
    polity_id_cses           = E1006,          # ID POLITY CSES CODE
    election_year            = E1008,          # ELECTION YEAR
    weight_polity_SAMPLE     = E1012_1,        #  POLITY WEIGHT: SAMPLE
    weight_polity_DEMOGRAPHIC= E1012_2,        #  POLITY WEIGHT: DEMOGRAPHIC
    weight_polity_POLITICAL  = E1012_3,        #  POLITY WEIGHT: POLITCIAL



    # Einzelvariablen (nicht die Gruppenzeilen)
    corruption_widespread    = E3007,          # HOW WIDESPREAD IS CORRUPTION
    gov_decrease_income_diff = E3008,          # GOV ACTION: DECREASE INCOME DIFFERENCES
    gov_performance_overall  = E3009,          # GOVERNMENT PERFORMANCE: GENERAL
    left_right_self          = E3020,          # LEFT-RIGHT SELF ASSESSMENT
    economy_state            = E3011,          # STATE OF THE ECONOMY
    turnout_main             = E3012,          # TURNOUT MAIN ELECTION
    turnout_switcher         = E3012_TS,       # TURNOUT SWITCHER BETWEEN CURRENT & PREVIOUS
    vote_same_party          = E3013_VS_1,     # Voted same party/coalition current vs previous

    close_to_any_party       = E3024_1,        # ARE YOU CLOSE TO ANY POLITICAL PARTY
    close_to_one_party       = E3024_2,        # DO YOU FEEL CLOSER TO ONE PARTY
    close_party_party_id     = E3024_3,        # WHICH PARTY DO YOU FEEL CLOSEST TO
    close_party_strength     = E3024_4,        # DEGREE OF CLOSENESS TO THIS PARTY
    best_party_binary        = E3010_1,        # IS THERE A PARTY THAT REPRESENTS RESPONDENT'S VIEWS
    best_party_id            = E3010_2,        # PARTY THAT REPRESENTS RESPONDENT'S VIEWS BEST

    satisfaction_democracy   = E3023,          # SATISFACTION WITH DEMOCRACY

    turnout_registered_pct   = E5006_1,        # ELECTION TURNOUT REGISTERED VOTERS
    pm_party_pre             = E5010,          # PM's party before post-election survey
    pm_party_post            = E5014,          # PM's party after post-election survey

    # Präsidenten-/Parlamentswahl (stehen je alleine in Zeilen)
    vote_pres_current        = E3013_PR_1,     # VOTE CHOICE CURRENT PRESIDENTIAL ELECTION
    voted_prev_pres_1st      = E3014_PR_1,     # PREVIOUS PRESIDENTIAL: CAST BALLOT (1st round)
    vote_prev_pres_1st       = E3015_PR_1,     # PREVIOUS PRESIDENTIAL: VOTE CHOICE (1st round)
    vote_lh_current_list     = E3013_LH_PL,    # CURRENT LOWER HOUSE: VOTE CHOICE - PARTY LIST
    voted_prev_lh            = E3014_LH,       # PREVIOUS LOWER HOUSE: CAST BALLOT
    vote_prev_lh_list        = E3015_LH_PL,    # PREVIOUS LOWER HOUSE: VOTE CHOICE - PARTY LIST

    polity_age               = E5050,          # AGE OF POLITY

    # Geburtskohorten (jede in eigener Zeile)
    gen_greatest             = E2001_GG,       # Greatest Generation (≤1927)
    gen_silent               = E2001_GS,       # Silent Generation (1928–1945)
    gen_baby_boomers         = E2001_GBB,      # Baby Boomers (1946–1964)
    gen_x                    = E2001_GX,       # Generation X (1965–1980)
    gen_y                    = E2001_GY,       # Generation Y (1981–1996)
    gen_z                    = E2001_GZ,       # Generation Z (≥1997)

    women_parl_pct           = E5075,          # PERCENTAGE OF WOMEN IN PARLIAMENT
    effective_num_parties    = E5078,          # EFFECTIVE NUMBER OF PARTIES

    # Direkte Demokratie (jede Variable steht einzeln in deiner Liste)
    dd_ref_mandatory         = E5082_1,        # REFERENDUM MANDATORY
    dd_ref_optional          = E5082_2,        # REFERENDUM OPTIONAL
    dd_citizen_initiative    = E5082_3,        # REFERENDUMS BY CITIZEN INITIATIVE
    dd_binding_or_consult    = E5082_4,        # RESULT BINDING OR CONSULTATIVE

    gini_eq_disp_income      = E5092,          # GINI (equalized disposable income)
    infl_t                   = E5095_1,        # INFLATION (GDP deflator) - T
    infl_t_1                 = E5095_2,        # INFLATION - T-1
    infl_t_2                 = E5095_3,        # INFLATION - T-2

    unemp_total_t            = E5099_1,        # UNEMPLOYMENT TOTAL - T
    unemp_total_t_1          = E5099_2,        # UNEMPLOYMENT TOTAL - T-1
    unemp_total_t_2          = E5099_3,        # UNEMPLOYMENT TOTAL - T-2

    unemp_youth_t            = E5100_1,        # UNEMPLOYMENT (15–24) - T
    unemp_youth_t_1          = E5100_2,        # UNEMPLOYMENT (15–24) - T-1
    unemp_youth_t_2          = E5100_3,        # UNEMPLOYMENT (15–24) - T-2

    cpi_corruption           = E5102,          # Corruption Perception Index (CPI)

    net_migration_2000_05    = E5105_1,        # NET MIGRATION RATE 2000–2005
    net_migration_2005_10    = E5105_2,        # NET MIGRATION RATE 2005–2010
    net_migration_2010_15    = E5105_3,        # NET MIGRATION RATE 2010–2015
    net_migration_2015_20    = E5105_4,        # NET MIGRATION RATE 2015–2020

    pop_citizens_pct         = E5106_1,        # POPULATION: % CITIZENS
    pop_foreign_pct          = E5106_2,        # POPULATION: % FOREIGN BORN/NOT CITIZEN
    pop_unknown_cit_pct      = E5106_3         # POPULATION: % UNKNOWN CITIZENSHIP STATUS
  )

df_all <- df_all %>%
  rename(
    # Politisches Interesse
    pol_interest            = E3001,      # POLITICAL INTEREST
    pol_media_follow        = E3002,      # FOLLOWS POLITICS IN THE MEDIA
    internal_efficacy       = E3003,      # INTERNAL EFFICACY

    #Power of Voting
    power_makes_difference  = E3016_1,    # HOW IS IN POWER CAN MAKE DIFFERENCE
    voting_makes_difference = E3016_2,    # WHO PEOPLE VOTE FOR MAKES A DIFFERENCE

    # CSES 5 Attitudes about Elites
    comp_sellout            = E3004_1,    # COMPROMISE IS SELLING OUT
    comp_important          = E3004_1_PT, # IMPORTANT TO SEEK COMPROMISE
    pol_no_care             = E3004_2,    # POLITICIANS DO NOT CARE
    pol_trustworthy         = E3004_3,    # POLITICIANS ARE TRUSTWORTHY
    pol_main_problem        = E3004_4,    # POLITICIANS ARE THE MAIN PROBLEM
    strong_leader_rules     = E3004_5,    # STRONG LEADER BENDS RULES
    people_make_policy      = E3004_6,    # PEOPLE SHOULD MAKE POLICY
    pol_for_rich            = E3004_7,    # POLITICIANS CARE ONLY ABOUT RICH
    poor_voice              = E3004_8_PT, # POOR PEOPLE SHOULD HAVE GREATER VOICE

    # Outgroup Attitudes
    minorities_adapt        = E3005_1,    # MINORITIES SHOULD ADAPT CUSTOMS
    majority_over_minority  = E3005_2,    # WILL OF MAJORITY OVER MINORITY
    immig_good_econ         = E3005_3,    # IMMIGRANTS GOOD FOR ECONOMY
    immig_harm_culture      = E3005_4,    # CULTURE HARMED BY IMMIGRANTS
    immig_increase_crime    = E3005_5,    # IMMIGRANTS INCREASE CRIME

    # Nationale Identität
    born_country            = E3006_1,    # IMPORTANT TO HAVE BEEN BORN IN COUNTRY
    grandparents_born       = E3006_2,    # GRANDPARENTS BORN IN COUNTRY
    speak_lang              = E3006_3,    # ABLE TO SPEAK COUNTRY LANGUAGE
    follow_customs          = E3006_4,    # FOLLOW COUNTRY CUSTOMS & TRADITIONS
    lived_most_life         = E3006_5_PT, # LIVED IN COUNTRY MOST OF LIFE (pretest)
    dominant_religion       = E3006_6_PT, # PART OF DOMINANT RELIGION (pretest)
    respect_institutions    = E3006_7_PT, # RESPECT POLITICAL INSTITUTIONS & LAWS (pretest)
    feel_nationality        = E3006_8_PT  # FEEL COUNTRY NATIONALITY (pretest)
  )

df_all <- df_all %>%
  rename(
    # Partei-Codes Makrodaten
    party_code_a    = E5000_A,
    party_code_b    = E5000_B,
    party_code_c    = E5000_C,
    party_code_d    = E5000_D,
    party_code_e    = E5000_E,
    party_code_f    = E5000_F,
    party_code_g    = E5000_G,
    party_code_h    = E5000_H,
    party_code_i    = E5000_I,

    # Experteneinschätzung Parteifamilie
    party_family_a  = E5017_A,
    party_family_b  = E5017_B,
    party_family_c  = E5017_C,
    party_family_d  = E5017_D,
    party_family_e  = E5017_E,
    party_family_f  = E5017_F,
    party_family_g  = E5017_G,
    party_family_h  = E5017_H,
    party_family_i  = E5017_I,

    # Experteneinschätzung Links-Rechts
    party_lr_a      = E5018_A,
    party_lr_b      = E5018_B,
    party_lr_c      = E5018_C,
    party_lr_d      = E5018_D,
    party_lr_e      = E5018_E,
    party_lr_f      = E5018_F,
    party_lr_g      = E5018_G,
    party_lr_h      = E5018_H,
    party_lr_i      = E5018_I,

    # Experteneinschätzung Populismus
    party_pop_main  = E5020,    # die Gesamtvariable ohne Buchstabe
    party_pop_a     = E5020_A,
    party_pop_b     = E5020_B,
    party_pop_c     = E5020_C,
    party_pop_d     = E5020_D,
    party_pop_e     = E5020_E,
    party_pop_f     = E5020_F,
    party_pop_g     = E5020_G,
    party_pop_h     = E5020_H,
    party_pop_i     = E5020_I,

    # Most salient factors
    salient_1       = E5021_1,
    salient_2       = E5021_2,
    salient_3       = E5021_3,
    salient_4       = E5021_4,
    salient_5       = E5021_5,

    # MARPOR Identifiers
    party_marpor_a  = E5200_A,
    party_marpor_b  = E5200_B,
    party_marpor_c  = E5200_C,
    party_marpor_d  = E5200_D,
    party_marpor_e  = E5200_E,
    party_marpor_f  = E5200_F,
    party_marpor_g  = E5200_G,
    party_marpor_h  = E5200_H,
    party_marpor_i  = E5200_I,

    # ParlGov Identifiers
    party_parlgov_a = E5201_A,
    party_parlgov_b = E5201_B,
    party_parlgov_c = E5201_C,
    party_parlgov_d = E5201_D,
    party_parlgov_e = E5201_E,
    party_parlgov_f = E5201_F,
    party_parlgov_g = E5201_G,
    party_parlgov_h = E5201_H,
    party_parlgov_i = E5201_I,

    # CHES Identifiers
    party_ches_a = E5202_A,
    party_ches_b = E5202_B,
    party_ches_c = E5202_C,
    party_ches_d = E5202_D,
    party_ches_e = E5202_E,
    party_ches_f = E5202_F,
    party_ches_g = E5202_G,
    party_ches_h = E5202_H,
    party_ches_i = E5202_I,

    # Respondents left-right placement
    party_place_lr_a = E3019_A,
    party_place_lr_b = E3019_B,
    party_place_lr_c = E3019_C,
    party_place_lr_d = E3019_D,
    party_place_lr_e = E3019_E,
    party_place_lr_f = E3019_F,
    party_place_lr_g = E3019_G,
    party_place_lr_h = E3019_H,
    party_place_lr_i = E3019_I,

    # Respondents likeability
    party_like_a    = E3017_A,
    party_like_b    = E3017_B,
    party_like_c    = E3017_C,
    party_like_d    = E3017_D,
    party_like_e    = E3017_E,
    party_like_f    = E3017_F,
    party_like_g    = E3017_G,
    party_like_h    = E3017_H,
    party_like_i    = E3017_I,

    # Leader likeability
    leader_like_a   = E3018_A,
    leader_like_b   = E3018_B,
    leader_like_c   = E3018_C,
    leader_like_d   = E3018_D,
    leader_like_e   = E3018_E,
    leader_like_f   = E3018_F,
    leader_like_g   = E3018_G,
    leader_like_h   = E3018_H,
    leader_like_i   = E3018_I,


    # Party election vote share
    party_votes_a   = E5001_A,
    party_votes_b   = E5001_B,
    party_votes_c   = E5001_C,
    party_votes_d   = E5001_D,
    party_votes_e   = E5001_E,
    party_votes_f   = E5001_F,
    party_votes_g   = E5001_G,
    party_votes_h   = E5001_H,
    party_votes_i   = E5001_I
  )


##### RECODING OF VARIABLES #####

#EDUCATION: CODING VARIABLE

df_all <- df_all %>%
  mutate(
    education = case_when(
      education == 1 ~ "Early Childhood Education (ISCED 0)",
      education == 2 ~ "Primary Education (ISCED 1)",
      education == 3 ~ "Lower Secondary (ISCED 2)",
      education == 4 ~ "Upper Secondary (ISCED 3)",
      education == 5 ~ "Post-Secondary Non-Tertiary (ISCED 4)",
      education == 6 ~ "Short-Cycle Tertiary (ISCED 5)",
      education == 7 ~ "Bachelor or Equivalent (ISCED 6)",
      education == 8 ~ "Master or Equivalent (ISCED 7)",
      education == 9 ~ "Doctoral or Equivalent (ISCED 8)",
      TRUE ~ NA_character_  # Setzt alle anderen Werte auf NA
    )
  )

#GENDER: CODING VARIABLE

df_all <- df_all %>%
  mutate(
    gender = case_when(
      gender == 1 ~ "Male",
      gender == 2 ~ "Female",
      gender == 3 ~ "Other/Study Notes",  # Falls es studienspezifische Angaben gibt
      gender == 7 ~ "Refused",
      gender == 8 ~ "Don't Know",
      gender == 9 ~ NA_character_  # Fehlende Werte als NA setzen
    )
  )

#EMPLOYMENT: CODING VARIABLE

df_all <- df_all %>%
  mutate(
    employment_status = case_when(
      employment_status == 1 ~ "Full-Time Employed (32+ hours)",
      employment_status == 2 ~ "Part-Time Employed (15-32 hours)",
      employment_status == 3 ~ "Employed - Less than 15 hours",
      employment_status == 4 ~ "Helping Family Member",
      employment_status == 5 ~ "Unemployed",
      employment_status == 6 ~ "Student / Vocational Training",
      employment_status == 7 ~ "Retired",
      employment_status == 8 ~ "Housewife / Home Duties",
      employment_status == 9 ~ "Permanently Disabled",
      employment_status == 10 ~ "Other (Not in Labor Force)",
      employment_status == 11 ~ "Temporary Job Leave (Maternity, Sick Leave, etc.)",
      employment_status == 12 ~ "Civil / Military Service",
      employment_status == 13 ~ "Election Study Notes",
      employment_status == 14 ~ "Election Study Notes",
      employment_status == 97 ~ "Refused",
      employment_status == 98 ~ "Don't Know",
      employment_status == 99 ~ NA_character_  # Fehlende Werte als NA
    )
  )

df_all <- df_all %>%
  mutate(
    rural_urban = case_when(
      rural_urban == 1 ~ "Rural Area / Village",
      rural_urban == 2 ~ "Small or Middle-Sized Town",
      rural_urban == 3 ~ "Suburbs of Large Town or City",
      rural_urban == 4 ~ "Large Town or City",
      rural_urban == 7 ~ "Refused",
      rural_urban == 8 ~ "Don't Know",
      rural_urban == 9 ~ NA_character_
    )
  )

df_all <- df_all %>%
  mutate(
    ses_subjective = case_when(
      ses_subjective == 1 ~ "White Collar",
      ses_subjective == 2 ~ "Worker",
      ses_subjective == 3 ~ "Farmer",
      ses_subjective == 4 ~ "Self-Employed",
      ses_subjective == 5 ~ "Study Notes",
      ses_subjective == 7 ~ "Refused",
      ses_subjective == 8 ~ "Don't Know",
      ses_subjective == 9 ~ NA_character_
    )
  )

df_all <- df_all %>%
  mutate(
    # Employment Sector (Label-Variable)
    employment_sector = case_when(
      employment_sector == 1 ~ "Public Sector",
      employment_sector == 2 ~ "Private Sector",
      employment_sector == 3 ~ "Mixed",
      employment_sector == 4 ~ "Third Sector / Non-Profit",
      employment_sector %in% c(5, 6) ~ "Study Notes",
      employment_sector == 7 ~ "Refused",
      employment_sector == 8 ~ "Don't Know",
      employment_sector == 9 ~ NA_character_
    ),

    # Economy State (Label-Variable)
    economy_state_label = case_when(
      economy_state == 1 ~ "Much Better",
      economy_state == 2 ~ "Somewhat Better",
      economy_state == 3 ~ "Stayed the Same",
      economy_state == 4 ~ "Somewhat Worse",
      economy_state == 5 ~ "Much Worse",
      economy_state == 7 ~ "Refused",
      economy_state == 8 ~ "Don't Know",
      economy_state == 9 ~ NA_character_
    ),

    # Satisfaction Democracy (label-Variable)
    satisfaction_democracy_label = case_when(
      satisfaction_democracy == 1 ~ "very satisfied",
      satisfaction_democracy == 2 ~ "farily satisfied",
      satisfaction_democracy == 4 ~ "not very satisfied",
      satisfaction_democracy == 5 ~ "not at all satisfied",
      satisfaction_democracy == 6 ~ "[SEE ELECTION STUDY NOTES]",
      satisfaction_democracy == 7 ~ "Refused",
      satisfaction_democracy == 8 ~ "Don't know",
      satisfaction_democracy == 9 ~ NA_character_
    ),

    # Turnout Main Election (Label-Variable)
    turnout_main_label = case_when(
      turnout_main == 0 ~ "Did Not Vote",
      turnout_main == 1 ~ "Voted",
      turnout_main == 93 ~ "Not Registered",
      turnout_main == 97 ~ "Refused",
      turnout_main == 98 ~ "Don't Know",
      turnout_main == 99 ~ NA_character_
    ),

    # Turnout Switcher Between Current & Previous (Label-Variable)
    turnout_switcher_label = case_when(
      turnout_switcher == 0 ~ "Abstained Both Elections",
      turnout_switcher == 1 ~ "Voted Previous Only",
      turnout_switcher == 2 ~ "Voted Current Only",
      turnout_switcher == 3 ~ "Voted Both Elections",
      turnout_switcher == 5 ~ "Abstained Current / Ineligible Previous",
      turnout_switcher == 6 ~ "Voted Current / Ineligible Previous",
      turnout_switcher == 9 ~ NA_character_
    ),

    # Vote Same Party (Label-Variable)
    vote_same_party_label = case_when(
      vote_same_party == 0 ~ "Same Party (No Switch)",
      vote_same_party == 1 ~ "Switched Party",
      vote_same_party == 9 ~ NA_character_
    )
  ) %>%
  relocate(economy_state_label, .after = economy_state) %>%
  relocate(turnout_main_label, .after = turnout_main) %>%
  relocate(turnout_switcher_label, .after = turnout_switcher) %>%
  relocate(vote_same_party_label, .after = vote_same_party)

df_all <- df_all %>%
  mutate(
    effective_num_parties_clean = case_when(
      effective_num_parties %in% c(997, 999) ~ NA_real_,
      TRUE ~ as.numeric(effective_num_parties)
    )
  ) %>%
  relocate(effective_num_parties_clean, .after = effective_num_parties)

# RECODING SALIENT TOPICS OF ELECTION FOR EVERY COUNTRY 1-5

salient_map <- tibble::tribble(
  ~code, ~label,
  # Austria 2017
  20, "Fight unemployment",
  21, "Fight crime",
  22, "Protect against terrorism",
  23, "Control immigration",
  24, "Asylum rules",

  # Germany 2017
  30, "Immigration debate/limiting immigration",
  31, "AfD popularity/media coverage",
  32, "SPD decline/Schulz candidacy",
  33, "Societal polarization",
  34, "Fear of endless grand coalition",

  # Germany 2021
  233, "CDU/CSU candidate controversy (Laschet)",
  234, "Climate change",
  235, "COVID-19 containment measures",
  236, "Post-election government uncertainty",
  237, "Social justice",

  # France 2017
  85,  "Corruption of elites/politicians",
  86,  "Euro/EU relationship",
  87,  "Public service importance",
  88,  "Immigration/refugee crisis",
  89,  "Terrorism/social unrest",

  # Great Britain 2017
  145, "Brexit",
  146, "Party leader popularity",
  147, "Social care",
  148, "Terrorism/Security",
  149, "Scottish independence",

  # Great Britain 2019
  218, "Brexit",
  219, "Party leader popularity",
  220, "Health",
  221, "Regional inequality",
  222, "Scottish independence",

  # Netherlands 2017
  140, "Austerity",
  141, "Migration/integration",
  142, "Healthcare",
  143, "Pensions/retirement age",
  144, "Environment/global warming",

  # Netherlands 2021
  228, "COVID-19: crisis management",
  229, "COVID-19: economic & healthcare consequences",
  230, "Leadership images",
  231, "Migration",
  232, "Economy",

  # Denmark 2019
  160, "Climate change",
  161, "Early retirement for workers",
  162, "Welfare",
  163, "Immigration & integration",

  # Finland 2019
  136, "Failed social/health reform; gov resignation",
  137, "Nursing home neglect scandal; elderly care debate",
  138, "IPCC report; climate discussion",
  139, "Sexual violence scandal (Oulu); migration",

  # Greece 2015
  55, "Austerity policies (MoUs)",
  56, "Economic recession & unemployment",
  57, "Against old two-party system; corruption/vested interests",
  58, "Refugee crisis & illegal immigration",
  59, "Restore Parliament’s role; democratic deficit",

  # Greece 2019
  248, "Economic recession",
  249, "Restructuring the state; return to normalcy",
  250, "Unemployment / Job creation",
  251, "National security",
  252, "Immigration",

  # Czechia 2017
  238, "Leader scandal (Babiš fraud; ANO 2011)",
  239, "Migration",
  240, "Corruption",
  241, "Minimum wage",
  242, "Lithium mining case",

  # Czechia 2021
  243, "Babiš fraud case; opposition alliances",
  244, "Economy/Inflation",
  245, "Corruption",
  246, "COVID-19 pandemic",
  247, "Housing",

  # Norway 2017
  90, "Immigration",
  91, "Environment",
  92, "Education",
  93, "Taxes",
  94, "Economy, industry & employment",

  # Portugal 2019
  128, "Healthcare",
  129, "Corruption",
  130, "Economic issues",

  # Sweden 2018
  150, "Healthcare",
  151, "Immigration & integration",
  152, "Schools/Education",
  153, "Environment",
  154, "Elderly care/pensions",

  # Switzerland 2019
  110, "Climate change (public debate & mobilization)",
  111, "Women’s strike (gender equality mobilization)",
  112, "Old-age pensions; welfare system pressures",
  113, "Relations with EU; institutional framework debate",
  114, "Negative campaigning (SVP/CVP cases)",

  # United States 2016
  45, "Candidate evaluations & scandals",
  46, "Immigration & anti-elitism",
  47, "Economy",
  48, "Healthcare",
  49, "Race",

  # United States 2020
  190, "COVID-19 pandemic",
  191, "Election integrity (mail-in, acceptance, interference)",
  192, "Racial injustice & inequality",
  193, "Economy",
  194, "Candidate evaluations & fitness for office",

  # Hungary 2018
  6, "Immigration (refugees/asylum/border control)",
  7, "Corruption (nepotism, procurement, oligarchs, graft)",
  8, "Economic conjuncture (jobs, wages, benefits)",
  9, "Opposition electoral cooperation (coordination failures)",
  10, "Discrediting campaigns by pro-gov media",

  # Ireland 2016
  40, "Health services",
  41, "Management of the economy",
  42, "Stable government",
  43, "Water charges",
  44, "Housing"
)


# Erwartet: salient_map mit Spalten `code` (integer) und `label` (character)
sal_vars <- paste0("salient_", 1:5)

df_all <- df_all %>%
  mutate(
    across(
      all_of(sal_vars),
      ~ {
        x <- suppressWarnings(as.integer(.))           # Code robust einlesen
        salient_map$label[match(x, salient_map$code)]  # Label per Lookup
      },
      .names = "{.col}"  # überschreibt direkt die Originalspalten
    )
  )

# RECODIERUNG DER PARTEIFAMILIEN - PARTEIEN A-I NACH STÄRKER GELISTET KEINEN ZUSAMMENHANG MIT PRÄFERENZ DER BEFRAGTEN / MAKRO VARIABLEN
# Zielvariablen A–I
pf_vars <- paste0("party_family_", letters[1:9])

# Mapping-Funktion (Code -> Label)
map_party_family <- function(x) {
  x <- suppressWarnings(as.integer(x))
  dplyr::case_when(
    x == 1  ~ "Green parties", #FORMER "ECOLOGY PARTIES"
    x == 2  ~ "Communist parties",
    x == 3  ~ "Socialist parties",
    x == 4  ~ "Social democratic parties",
    x == 5  ~ "Left liberal parties",
    x == 6  ~ "Liberal parties",
    x == 7  ~ "Right liberal parties",
    x == 8  ~ "Conservative parties", #FORMER "CHRISTIAN DEMOCRATIC PARTIES
    x == 9  ~ "Conservative parties",
    x == 10 ~ "National parties",
    x == 11 ~ "Agrarian parties",
    x == 12 ~ "Ethnic parties",
    x == 13 ~ "Regional parties",
    x == 14 ~ "Independent parties",
    x == 15 ~ "Other",
    x == 97 ~ "Not applicable",
    x == 98 ~ "No ideological family mentioned",
    x == 99 ~ NA_character_,      # Missing -> NA
    TRUE    ~ NA_character_       # Unerwartete Codes -> NA
  )
}

# Direkt-Recoding (überschreibt die Originalvariablen)
df_all <- df_all %>%
  mutate(across(all_of(pf_vars), map_party_family))


library(tibble)

#####AUSTRIA2017#####

lookup_AT2017 <- tribble(
  ~code,   ~party_name,
  40001L,  "Liste Sebastian Kurz - Die neue Volkspartei (ÖVP)",
  40002L,  "Sozialdemokratische Partei Österreichs (SPÖ)",
  40003L,  "Freiheitliche Partei Österreichs (FPÖ)",
  40004L,  "NEOS - Das Neue Österreich",
  40005L,  "Liste Peter Pilz (PILZ)",
  40006L,  "Die Grünen - Die Grüne Alternative",
  40007L,  "Liste Roland Düringer - Meine Stimme gilt (GILT)",
  40008L,  "Kommunistische Partei Österreichs und Plattform PLUS (KPÖ)",
  40009L,  "Freie Liste Österreich / FPS Liste Dr. Karl Schnell (FLOE)",
  40010L,  "Bündnis Zukunft Österreich (BZÖ)",
  40011L,  "Team Stronach für Österreich",
  40012L,  "Christliche Partei Österreichs (CPO)",
  40013L,  "Kommunistische Partei Österreichs (KPÖ)"
)

#####CZECHIA2017######

lookup_CZ2017 <- tribble(
  ~code,    ~party_name,
  203001L,  "Action of Dissatisfied Citizens (ANO 2011)",
  203002L,  "Civic Democratic Party (ODS)",
  203003L,  "Czech Pirate Party (Pi)",
  203004L,  "Freedom and Direct Democracy (SPD)",
  203005L,  "Communist Party of Bohemia and Moravia (KSCM)",
  203006L,  "Czech Social Democratic Party (CSSD)",
  203007L,  "Christian & Democratic Union – Czechoslovak People's Party (KDU-ČSL)",
  203008L,  "TOP 09",
  203009L,  "Mayors and Independents (STAN)",
  203010L,  "Party of Free Citizens (Svobodni)",
  203011L,  "Green Party (Strana zelených, SZ)",
  203012L,  "Party of Common Sense (Strana zdravého rozumu, Rozumní)",
  203013L,  "Realists (Realisté)",
  203014L,  "Party of Civic Rights (Strana práv občanů, SPO)",
  203015L,  "Workers' Party of Social Justice (DSSS)",
  203016L,  "Republican Party of Czechoslovakia (SPR-RSČ)",
  203017L,  "Bloc against Islamization – Defense of the Homeland",
  203018L,  "Good Choice 2016 (Dobrá volba 2016)",
  203019L,  "Tomio Okamura’s Dawn of Direct Democracy (Úsvit)",
  203020L,  "Freeholder Party of the Czech Republic (SsČR)",
  203021L,  "Czech Crown (Koruna česká, KČ)",
  203022L,  "Citizens of the Czech Republic (Občané České republiky)",
  203023L,  "Free Block (Volný blok)"
)

#####CZECHIA2012#####

lookup_CZ2021 <- tribble(
  ~code,     ~party_name,
  203101L,   "Together (SPOLU)",
  203102L,   "Action of Dissatisfied Citizens (ANO 2011)",
  203103L,   "Pirates and Mayors (PirStan)",
  203104L,   "Freedom and Direct Democracy (SPD)",
  203105L,   "Oath (Prisaha, PSH)",
  203106L,   "Czech Social Democratic Party (CSSD)",
  203107L,   "Communist Party of Bohemia and Moravia (KSCM)",
  203108L,   "Tricolour Citizen's Movement (Trikolora-Svobodni-Soukromnici)",
  203109L,   "Free Block (Volny blok)",
  203110L,   "Green Party (Strana zelenych, SZ)",
  203111L,   "Swiss Democracy (Svycarska demokracie, SD)",
  203112L,   "Moravians (Moravane)",
  203113L,   "Czech Crown (Koruna Ceska, CK)",
  203114L,   "Sources Movement (Hnuti prameny)",
  203115L,   "Don't Vote Urza.cz (Nevolte Urza.cz.)",
  203116L,   "Alliance of National Forces (Aliance narodnich sil, ANS)",
  203117L,   "Pensioners 21 (SENIORI 21)",
  203118L,   "The Left (Levice)",
  203119L,   "Realists (Realiste)",
  203120L,   "Party of Civic Rights (Strana Prav Obcanu, SPO)",
  203121L,   "Order of the Nation (Strana konzervativni pravice - Rad naroda, SKP - RN)",
  203122L,   "Civic Democratic Alliance (Obcanska demokraticka aliance, ODA)",
  203123L,   "Alliance of National Forces (Aliance narodnich sil, ANS)",
  203124L,   "Republican Party of Czechoslovakia (SPR-RSC)",
  203125L,   "Czech National Social Party (CSNS)",
  203196L,   "Tradition, Responsibility, Prosperity (TOP 09)",
  203197L,   "Christian and Democratic Union - Czechoslovak People's Party (KDU-CSL)",
  203198L,   "Mayors and Independents (STAN)",
  203199L,   "Party of Free Citizens (Svobodni)"
)

#####DENMARK#####

lookup_DK2019 <- tribble(
  ~code,    ~party_name,
  208001L,  "Social Democrats (Socialdemokratiet, SD)",
  208002L,  "Venstre, Denmark's Liberal Party (V)",
  208003L,  "Danish People's Party (Dansk Folkeparti, DF)",
  208004L,  "Danish Social Liberal Party (Radikale Venstre, RV)",
  208005L,  "Socialist People's Party (Socialistisk Folkeparti, SF)",
  208006L,  "Unity List - Red-Green Alliance (Enhedslisten - De Rod-Gronne, EL)",
  208007L,  "Conservative People's Party (Det Konservative Folkeparti, KF)",
  208008L,  "The Alternative (Alternativet, A)",
  208009L,  "The New Right (Nye Borgerlige, NB)",
  208010L,  "Liberal Alliance (LA)",
  208011L,  "Hard Line (Stram Kurs)",
  208012L,  "Christian Democrats (Kristendemokraterne, KD)",
  208013L,  "Klaus Riskaer Pedersen List"
)

#####FINLAND2019#####

lookup_FI2019 <- tribble(
  ~code,    ~party_name,
  246001L,  "Social Democratic Party of Finland (SDP)",
  246002L,  "The Finns Party (Perussuomalaiset, PS)",
  246003L,  "National Coalition Party (Kansallinen Kokoomus, KOK)",
  246004L,  "Center Party of Finland (Suomen Keskusta, KESK)",
  246005L,  "Green League (Vihreä liitto, VIHR)",
  246006L,  "Left Alliance (Vasemmistoliitto, VAS)",
  246007L,  "Swedish People's Party in Finland (Svenska folkpartiet i Finland, RKP)",
  246008L,  "Christian Democrats in Finland (Kristillisdemokraatit, KD)",
  246009L,  "Blue Reform (Sininen tulevaisuus, SIN)"
)

#####FRANCE2017######

lookup_FR2017 <- tribble(
  ~code,    ~party_name,
  250001,   "The Republic Onwards! (La République En Marche!, LaREM)",
  250002,   "National Front (Front National, FN)",
  250003,   "The Republicans (Les Républicains, LR)",
  250004,   "Indomitable France (La France Insoumise, FI)",
  250005,   "Socialist Party (Parti Socialiste, PS)",
  250006,   "France Arise (Debout la France, DLF)",
  250007,   "Resist! (Résistons!)",
  250008,   "New Anticapitalist Party (Nouveau Parti Anticapitaliste, NPA)",
  250009,   "Popular Republican Union (Union Populaire Républicaine, UPR)",
  250010,   "Workers' Struggle (Lutte Ouvrière, LO)",
  250011,   "Solidarity and Progress (Solidarité et Progrès, S&P)",
  250012,   "Democratic Movement (Mouvement Démocrate, MoDem)",
  250013,   "French Communist Party (Parti Communiste Français, PCF)",
  250014,   "Europe Ecology - The Greens (Europe Écologie - Les Verts, EELV)",
  250015,   "Left Front (Front de Gauche, FG)"
)

#####GERMANY2017#####

lookup_DE2017 <- tribble(
  ~code,    ~party_name,
  276001L,  "Christian Democratic Union / Christian Social Union (CDU/CSU)",
  276002L,  "Social Democratic Party of Germany (SPD)",
  276003L,  "Alternative for Germany (AfD)",
  276004L,  "Free Democratic Party (FDP)",
  276005L,  "The Left (Die Linke)",
  276006L,  "Alliance 90 / The Greens (Bündnis 90 / Die Grünen)",
  276007L,  "Christian Social Union in Bavaria (CSU)",
  276008L,  "Free Voters (Freie Wähler, FW)",
  276010L,  "The Party (Die PARTEI)",
  276011L,  "Animal Protection Party (Tierschutzpartei)",
  276012L,  "National Democratic Party of Germany (NPD)",
  276013L,  "Pirate Party of Germany (Piratenpartei Deutschland)",
  276014L,  "Ecological Democratic Party (ÖDP)",
  276015L,  "Basic Income Alliance (Bündnis Grundeinkommen, BGE)",
  276016L,  "V-Party3 - Party for Change, Vegetarians and Vegans (V-Partei3)",
  276017L,  "Democracy in Motion (Demokratie in Bewegung, DiB)",
  276018L,  "Bavarian Party (Bayernpartei, BP)",
  276019L,  "Alliance of German Democrats (Allianz Deutscher Demokraten, AD-Demokraten)",
  276020L,  "Marxist-Leninist Party of Germany (MLPD)",
  276021L,  "The Grays - Gray Panthers (Die Grauen - Graue Panther, GRAUE)",
  276022L,  "Civil Movement for Solidarity (Bürgerrechtsbewegung Solidarität, BüSo)",
  276023L,  "Magdeburg Garden Party (Magdeburger Gartenpartei, MG)",
  276024L,  "Berg-Party (Bergpartei, die Überpartei, B*)",
  276025L,  "Family Party of Germany (Familien-Partei Deutschlands, FAMILIE)",
  276026L,  "Pensioners Party (RENTNER Partei Deutschland, RENTNER)",
  276027L,  "Party of Literal Exegesis (Partei Bibeltreuer Christen, PBC)",
  276028L,  "Democratic Citizens Germany (Demokratische Bürger Deutschland, DBD)",
  276029L,  "The Violets (Die Violetten)"
)

#####GERMANY2021#####

lookup_DE2021 <- tribble(
  ~code,    ~party_name,
  276101L,  "Social Democratic Party of Germany (SPD)",
  276102L,  "Christian Democratic Union / Christian Social Union (CDU/CSU)",
  276103L,  "Alliance 90 / The Greens (Bündnis 90 / Die Grünen)",
  276104L,  "Free Democratic Party (FDP)",
  276105L,  "Alternative for Germany (AfD)",
  276106L,  "Christian Social Union in Bavaria (CSU)",
  276107L,  "The Left (Die Linke)",
  276108L,  "Free Voters (Freie Wähler, FW)",
  276109L,  "Animal Protection Party (Tierschutzpartei)",
  276110L,  "Grassroots Democratic Party of Germany (dieBasis)",
  276111L,  "The Party (Die PARTEI)",
  276112L,  "Team Todenhöfer - The Justice Party",
  276113L,  "Pirate Party of Germany (Piratenpartei Deutschland)",
  276114L,  "Volt Germany (Volt Deutschland)",
  276115L,  "Ecological Democratic Party (ÖDP)",
  276116L,  "National Democratic Party of Germany (NPD)",
  276117L,  "South Schleswig Voters' Association (SSW)",
  276118L,  "Party of Humanists (Die Humanisten)",
  276119L,  "Alliance C - Christians for Germany (Bündnis C)",
  276120L,  "Bavarian Party (Bayernpartei, BP)",
  276121L,  "V-Party3 - Party for Change, Vegetarians and Vegans (V-Partei3)",
  276122L,  "The Greys - For all Generations (Die Grauen)",
  276123L,  "Marxist-Leninist Party of Germany (MLPD)",
  276124L,  "Civic Movement (Bürgerbewegung)",
  276125L,  "Democracy in Motion (DiB)",
  276126L,  "Party of Progress (PdF)",
  276127L,  "Climate List Baden-Württemberg (KlimalisteBW)",
  276128L,  "Basic Income Alliance (Bündnis Grundeinkommen, BGE)",
  276129L,  "Courage (mut)"
)


#####Great Britain 2017#####

lookup_GB2017 <- tribble(
  ~code,    ~party_name,
  826001L,  "Conservative Party (Con)",
  826002L,  "Labour Party (Lab)",
  826003L,  "Liberal Democrats (LD)",
  826004L,  "Scottish National Party (SNP)",
  826005L,  "United Kingdom Independence Party (UKIP)",
  826006L,  "Green Party (GP)",
  826007L,  "Plaid Cymru (PC)",
  826008L,  "British National Party (BNP)"
)

#####Great Britain 2019#####

lookup_GB2019 <- tribble(
  ~code,    ~party_name,
  826101L,  "Conservative Party (Con)",
  826102L,  "Labour Party (Lab)",
  826103L,  "Liberal Democrats (LD)",
  826104L,  "Scottish National Party (SNP)",
  826105L,  "Green Party (GP)",
  826106L,  "Brexit Party (BP)",
  826107L,  "Plaid Cymru (PC)",
  826108L,  "United Kingdom Independence Party (UKIP)",
  826109L,  "British National Party (BNP)"
)

#####Greece 2015#####

lookup_GR2015 <- tribble(
  ~code,    ~party_name,
  300001L,  "Coalition of the Radical Left (Syriza)",
  300002L,  "New Democracy (Nea Dimokratia, ND)",
  300003L,  "Popular Association - Golden Dawn (Chrysi Aygi, XA)",
  300004L,  "Democratic Coalition (PASOK - DIMAR)",
  300005L,  "Communist Party of Greece (KKE)",
  300006L,  "The River (To Potami)",
  300007L,  "Independent Greeks - National Patriotic Alliance (ANEL)",
  300008L,  "Union of Centrists (Enosi Kentroon)",
  300009L,  "Popular Unity (Laiki Enotita, LAE)",
  300010L,  "Front of the Greek Anticapitalist Left (ANTARSYA) - Workers Revolutionary Party (EEK)",
  300011L,  "United Popular Front (EPAM)",
  300012L,  "Society (Koinonia)",
  300013L,  "Recreate Greece (Dimiourgia Xana, DX)",
  300014L,  "Democrats-Society of Values-Pirate Party of Greece (D-KA-KPE)",
  300015L,  "Popular Orthodox Rally (LAOS)",
  300016L,  "The Panhellenic Socialist Movement (PASOK)",
  300017L,  "Democratic Left (DIMAR)"
)

######Greece 2019######

lookup_GR2019 <- tribble(
  ~code,    ~party_name,
  300101L,  "New Democracy (Nea Dimokratia, ND)",
  300102L,  "Coalition of the Radical Left (Syriza)",
  300103L,  "Movement for Change (Kinima Allagis, KINAL)",
  300104L,  "Communist Party of Greece (KKE)",
  300105L,  "Greek Solution (Elliniki Lisi)",
  300106L,  "European Realistic Disobedience Front (MeRA25)",
  300107L,  "Popular Association - Golden Dawn (Chrysi Aygi, XA)",
  300108L,  "Course of Freedom (Plefsi Eleftherias)",
  300109L,  "Union of Centrists (Enosi Kentroon, EK)",
  300110L,  "Recreate Greece (Dimiourgia Xana!)",
  300111L,  "United Popular Front (Eniaio Pallaiko Metopo, EPAM)",
  300112L,  "Front of the Greek Anticapitalist Left (ANTARSYA)",
  300113L,  "Popular Unity (Laiki Enotita, LAE)",
  300114L,  "Democratic Coalition (Dimokratiki Symparataxi, DISI)",
  300115L,  "The River (To Potami)",
  300116L,  "Independent Greeks - National Patriotic Alliance (ANEL)",
  300117L,  "Society - Political Party of the Successors of Kapodistrias (Koinonia)",
  300118L,  "New Right (Nea Dexia)",
  300119L,  "Free Homeland (Eleftheri Patrida)"
)

# Hungary 2018
lookup_HU2018 <- tribble(
  ~code,    ~party_name,
  348001L,  "Fidesz - KNDP",
  348002L,  "Jobbik - Movement for a Better Hungary",
  348003L,  "Hungarian Socialist Party - Dialogue for Hungary (MSZP - PM)",
  348004L,  "Politics Can Be Different (LMP)",
  348005L,  "Democratic Coalition (DK)",
  348006L,  "Momentum Movement",
  348007L,  "Hungarian Two-tailed Dog Party",
  348008L,  "Together (Együtt - A Korszakváltók Pártja)",
  348009L,  "Hungarian Workers Party (Munkáspárt)",
  348010L,  "Unity (Összefogás)",
  348011L,  "Hungarian Social Green Party (Zöldek)"
)

# Ireland 2016
lookup_IE2016 <- tribble(
  ~code,    ~party_name,
  372001L,  "Fine Gael (FG) - Tribe of the Irish",
  372002L,  "Fianna Fáil (FF) - Soldiers of Destiny",
  372003L,  "Sinn Féin (SF) - We Ourselves",
  372004L,  "Labour Party (Lab)",
  372005L,  "Anti-Austerity Alliance - People Before Profit (AAA-PBP)",
  372006L,  "Social Democrats (SD)",
  372007L,  "Green Party (GP)",
  372008L,  "Renua Ireland (RI) - Renew Ireland",
  372009L,  "Workers' Party (TWP)",
  372010L,  "Direct Democracy Ireland (DDI)",
  372011L,  "Anti-Austerity Alliance (AAA)",
  372012L,  "People Before Profit (PBP)",
  999989L,  "Independent Candidate"
)

# Italy 2018
lookup_IT2018 <- tribble(
  ~code,    ~party_name,
  380001L,  "Five Star Movement (Movimento 5 Stelle, M5S)",
  380002L,  "Democratic Party (Partito Democratico, PD)",
  380003L,  "League (Lega, LN)",
  380004L,  "Forza Italia (FI)",
  380005L,  "Brothers of Italy (Fratelli d'Italia, FdI)",
  380006L,  "Free and Equal (Liberi e Uguali, LeU)",
  380007L,  "More Europe (+Europa, +E)",
  380008L,  "Us with Italy - Christian Democratic Union (Noi con l'Italia - UdC)",
  380009L,  "Power to the People (Potere al Popolo, PaP)",
  380010L,  "Popular Civic List (Civica Popolare, CP)",
  380011L,  "Together List (Insieme)",
  380012L,  "Communist Party (Partito Comunista, PC)",
  380013L,  "For a Revolutionary Left (Per una Sinistra Rivoluzionaria, PuSR)",
  380014L,  "CasaPound Italy (CasaPound Italia, CPI)",
  380015L,  "The People of Family (Il Popolo della Famiglia, PdF)",
  380016L,  "Great North (Grande Nord, GN)",
  380017L,  "Union of the Centre (Unione di Centro, UdC)",
  380018L,  "Amnesty Justice Freedom List (Lista Amnistia Giustizia Libertà, LAGL)",
  380019L,  "Left Ecology Freedom (Sinistra Ecologia Libertà, SEL)",
  380020L,  "Civil Revolution (Rivoluzione Civile, RC)",
  380021L,  "The Right (La Destra)",
  380022L,  "New Force (Forza Nuova, FN)",
  380023L,  "Civic Choice (Scelta Civica, SC)",
  380024L,  "Act to Stop the Decline (Fare per Fermare il Declino, FFD)",
  380025L,  "Great South (Grande Sud, GS)"
)

# Netherlands 2017
lookup_NL2017 <- tribble(
  ~code,    ~party_name,
  528001L,  "People's Party for Freedom and Democracy (Volkspartij Voor Vrijheid en Democratie, VVD)",
  528002L,  "Party for Freedom (Partij Voor de Vrijheid, PVV)",
  528003L,  "Christian Democratic Appeal (Christen-Democratisch Appel, CDA)",
  528004L,  "Democrats 66 (Democraten 66, D66)",
  528005L,  "Green Left (GroenLinks, GL)",
  528006L,  "Socialist Party (Socialistische Partij, SP)",
  528007L,  "Labour Party (Partij van de Arbeid, PvdA)",
  528008L,  "Christian Union (ChristenUnie, CU)",
  528009L,  "Party for the Animals (Partij voor de Dieren, PvdD)",
  528010L,  "50Plus (50+)",
  528011L,  "Reformed Political Party (Staatkundig Gereformeerde Partij, SGP)",
  528012L,  "Political Movement Think (Politieke Beweging DENK)",
  528013L,  "Forum for Democracy (Forum voor Democratie, FvD)",
  528014L,  "For Netherlands (VoorNederland, VNL)",
  528015L,  "Pirate Party (Piratenpartij, PPNL)",
  528016L,  "Article 1 (Artikel1)",
  528017L,  "New Ways (Nieuwe Wegen)",
  528018L,  "Entrepreneurs Party (OndernemersPartij)"
)

# Netherlands 2021
lookup_NL2021 <- tribble(
  ~code,    ~party_name,
  528101L,  "People's Party for Freedom and Democracy (VVD)",
  528102L,  "Democrats 66 (D66)",
  528103L,  "Party for Freedom (PVV)",
  528104L,  "Christian Democratic Appeal (CDA)",
  528105L,  "Socialist Party (SP)",
  528106L,  "Labour Party (PvdA)",
  528107L,  "Green Left (GL)",
  528108L,  "Forum for Democracy (FvD)",
  528109L,  "Party for the Animals (PvdD)",
  528110L,  "Christian Union (CU)",
  528111L,  "Volt Netherlands (Volt)",
  528112L,  "Correct Answer 2021 (JA21)",
  528113L,  "Reformed Political Party (SGP)",
  528114L,  "Political Movement Think (DENK)",
  528115L,  "50Plus (50+)",
  528116L,  "Farmer-Citizen Movement (BoerBurgerBeweging, BBB)",
  528117L,  "Together (BIJ1)",
  528118L,  "Code Orange (Code Oranje, CO)",
  528119L,  "NIDA",
  528120L,  "Splinter",
  528121L,  "Pirate Party (PPNL)",
  528122L,  "Young (JONG)",
  528123L,  "Proud of the Netherlands (Trots op Nederland, TON)",
  528124L,  "Henk Krol List (Lijst Henk Krol, LHK)",
  528125L,  "Netherlands Better (NLBeter)",
  528126L,  "List 30 (Lijst 30)",
  528127L,  "Libertarian Party (Libertaire Partij, LP)",
  528128L,  "OpRecht",
  528129L,  "Free and Social Netherlands (Vrij en Sociaal Nederland, VSN)",
  528130L,  "For Netherlands (VoorNederland, VNL)",
  528131L,  "New Ways (Nieuwe Wegen)"
)

# Norway 2017
lookup_NO2017 <- tribble(
  ~code,    ~party_name,
  578001L,  "Labor Party (Arbeiderpartiet, AP)",
  578002L,  "Conservative Party (Høyre, H)",
  578003L,  "Progress Party (Fremskrittspartiet, FRP)",
  578004L,  "Center Party (Senterpartiet, SP)",
  578005L,  "Socialist Left Party (Sosialistisk Venstreparti, SV)",
  578006L,  "Liberal Party (Venstre, V)",
  578007L,  "Christian Democratic Party (Kristelig Folkeparti, KRF)",
  578008L,  "The Greens (Miljøpartiet De Grønne, MDG)",
  578009L,  "Red Party (Rødt, R)"
)

# Poland 2019
lookup_PL2019 <- tribble(
  ~code,    ~party_name,
  616001L,  "United Right (Zjednoczona Prawica, ZP) - Law and Justice (Prawo i Sprawiedliwość, PiS)",
  616002L,  "Civic Coalition (Koalicja Obywatelska, KO) - Civic Platform (Platforma Obywatelska, PO)",
  616003L,  "Polish Coalition (Koalicja Polska, KP) - Polish People's Party (Polskie Stronnictwo Ludowe, PSL)",
  616004L,  "The Left (Lewica) - Democratic Left Alliance (Sojusz Lewicy Demokratycznej, SLD)",
  616005L,  "Kukiz'15 (K'15)",
  616006L,  "Left Together (Lewica Razem, Razem)",
  616007L,  "Spring (Wiosna)",
  616008L,  "Modern (Nowoczesna, Nowo)",
  616009L,  "New Hope (KORWiN)",
  616010L,  "Confederation Liberty and Independence (Konfederacja Wolność i Niepodległość, Konfederacja)",
  616011L,  "Nonpartisan Local Government Activists (Bezpartyjni Samorządowcy, BS)",
  616012L,  "German Minority Electoral Committee (Komitet Wyborczy Mniejszość Niemiecka, MN)"
)

# United States 2016
lookup_US2016 <- tribble(
  ~code,    ~party_name,
  840001L,  "Democratic Party (DEM)",
  840002L,  "Republican Party (GOP)",
  840003L,  "Libertarian Party (LP)",
  840004L,  "Green Party of the United States (GPUS)"
)

# United States 2020
lookup_US2020 <- tribble(
  ~code,    ~party_name,
  840101L,  "Democratic Party (DEM)",
  840102L,  "Republican Party (GOP)",
  840103L,  "Libertarian Party (LP)",
  840104L,  "Green Party of the United States (GPUS)"
)

# Sweden 2018
lookup_SE2018 <- tribble(
  ~code,    ~party_name,
  752001L,  "Sweden's Social Democratic Worker's Party (Sveriges Socialdemokratiska Arbetareparti, SAP)",
  752002L,  "Moderate Party (Moderata Samlingspartiet, M)",
  752003L,  "Sweden Democrats (Sverigedemokraterna, SD)",
  752004L,  "Centre Party (Centerpartiet, C)",
  752005L,  "Left Party (Vänsterpartiet, V)",
  752006L,  "Christian Democrats (Kristdemokraterna, KD)",
  752007L,  "Liberals (Liberalerna, L)",
  752008L,  "Green Party (Miljöpartiet de Gröna, MP)",
  752009L,  "Feminist Initiative (Feministiskt Initiativ, FI)"
)


# Switzerland 2019
lookup_CH2019 <- tribble(
  ~code,     ~party_name,
  756001L,   "Schweizerische Volkspartei (SVP/UDC) / Swiss People's Party",
  756002L,   "Sozialdemokratische Partei der Schweiz (SP/PS) / Social Democratic Party",
  756003L,   "Die Liberalen (FDP/PLR) / The Liberals",
  756004L,   "Grüne Partei (GPS/PES) / Green Party",
  756005L,   "Christlichdemokratische Volkspartei (CVP/PDC) / Christian Democratic People's Party",
  756006L,   "Grünliberale Partei der Schweiz (GLP/PVL) / Green Liberal Party",
  756007L,   "Bürgerlich-Demokratische Partei (BDP/PBD) / Conservative Democratic Party",
  # mögliche Schreibweise mit führender Null in Unterlagen:
  76008L,    "Evangelische Volkspartei der Schweiz (EVP/PEP) / Evangelical People's Party",
  756008L,   "Evangelische Volkspartei der Schweiz (EVP/PEP) / Evangelical People's Party",
  756009L,   "Partei der Arbeit der Schweiz (PdA/PST) / Swiss Party of Labor",
  756010L,   "Eidgenössisch-Demokratische Union (EDU/UDF) / Federal Democratic Union",
  756011L,   "Lega dei Ticinesi (Lega) / Ticino League",
  # mögliche Schreibweise mit führender Null in Unterlagen:
  76012L,    "Alternative Liste (AL) / Alternative List",
  756012L,   "Alternative Liste (AL) / Alternative List",
  756013L,   "Piratenpartei Schweiz (PPS) / Pirate Party Switzerland",
  756014L,   "Christlich-soziale Partei (CsP/PCS) / Christian Social Party",
  756015L,   "Mouvement Citoyens Genevois (MCG) / Geneva Citizens' Movement",
  756016L,   "Schweizer Demokraten (SD/DS) / Swiss Democrats",
  756017L,   "Integral Politics",
  756018L,   "Partei National Orientierter Schweizer (PNOS) / Swiss Nationalist Party",
  756019L,   "Together Left (EaG)",
  756020L,   "People's Movement (PM)",
  756021L,   "Liberale Partei der Schweiz (LPS/PLS) / Liberal Party of Switzerland"
)

# Portugal 2019
lookup_PT2019 <- tribble(
  ~code,    ~party_name,
  620001L,  "Partido Socialista (PS) / Socialist Party",
  620002L,  "Partido Social Democrata (PPD/PSD) / Social Democratic Party",
  620003L,  "Bloco de Esquerda (BE) / Left Bloc",
  620004L,  "Coligação Democrática Unitária (CDU) / Unitarian Democratic Coalition",
  620005L,  "Centro Democrático e Social – Partido Popular (CDS-PP) / Democratic and Social Centre – People's Party",
  620006L,  "Pessoas – Animais – Natureza (PAN) / People–Animals–Nature",
  620007L,  "Chega (CH)",
  620008L,  "Iniciativa Liberal (IL) / Liberal Initiative",
  620009L,  "LIVRE (L) / Free",
  620010L,  "Aliança (A) / Alliance"
)



######### 1) Alle lookups einsammeln und zu EINER Tabelle kombinieren
lookup_list  <- mget(ls(pattern = "^lookup_"), inherits = TRUE)
party_lookup <- bind_rows(lookup_list, .id = "source") %>%
  mutate(
    code = as.integer(code),                 # vereinheitlicht (FR2017 ohne L passt damit)
    party_name = as.character(party_name)
  ) %>%
  distinct(code, .keep_all = TRUE)           # falls ein Code doppelt definiert wurde


## 2) Direkte Partei-Code-Spalten (ÜBERSCHREIBEN mit Parteinamen)
party_code_vars_direct <- c(
  "close_party_party_id",   # E3024_3
  "best_party_id",          # E3010_2
  "pm_party_pre",           # E5010
  "pm_party_post",          # E5014
  "vote_lh_current_list",   # E3013_LH_PL
  "vote_prev_lh_list"       # E3015_LH_PL
) |> intersect(names(df_all))

## 3) Mapper & Anwendung
map_party_name <- function(x){
  v   <- suppressWarnings(as.integer(x))
  lbl <- party_lookup$party_name[match(v, party_lookup$code)]
  ifelse(!is.na(lbl), lbl, as.character(x))  # unbekannte Codes bleiben wie eingetragen
}

df_all <- df_all %>%
  mutate(across(all_of(party_code_vars_direct), map_party_name))

## 4) Kurzdiagnose: Wo blieben noch nackte Zahlen (nicht gemappt)?
sapply(df_all[party_code_vars_direct], function(v) sum(grepl("^\\d+$", as.character(v))))

library(dplyr)

# ---------- 1) Sondercode-Maps je Variable ----------
# Q22c / E3024_3
spec_close <- c(
  `999988` = "None of the candidates/parties",
  `999989` = "Independent candidate",
  `999990` = "Other left-wing candidate/party (nfs)",
  `999991` = "Other right-wing candidate/party (nfs)",
  `999992` = "Other candidate/party (nfs)",
  `999997` = "Refused",
  `999998` = "Don't know",
  `999999` = "Missing"
)

# Q10b / E3010_2
spec_best <- c(
  `999988` = "None of the parties",
  `999989` = "Independent candidate",
  `999990` = "Other left-wing candidate/party (nfs)",
  `999991` = "Other right-wing candidate/party (nfs)",
  `999992` = "Other candidate/party (nfs)",
  `999997` = "Refused",
  `999998` = "Don't know",
  `999999` = "Missing"
)

# M02b / E5010
spec_pm_pre <- c(
  `999989` = "Independent candidate",
  `999997` = "Not applicable",
  `999999` = "Missing"
)

# M03b / E5014
spec_pm_post <- c(
  `999989` = "Independent candidate",
  `999997` = "Not applicable",
  `999999` = "Missing"
)

# Q12LH-b / E3013_LH_PL (current LH list vote)
spec_lh_cur <- c(
  `999988` = "None of the candidates/parties",
  `999989` = "Independent candidate",
  `999990` = "Other left-wing candidate/party (nfs)",
  `999991` = "Other right-wing candidate/party (nfs)",
  `999992` = "Other candidate/party (nfs)",
  `999993` = "Invalid/blank ballot",
  `999995` = "Not applicable: not a list system",
  `999996` = "Not applicable: no lower house election",
  `999997` = "Refused",
  `999998` = "Don't know",
  `999999` = "Missing/abstained (did not vote)"
)

# Q13b / E3015_LH_PL (previous LH list vote)
spec_lh_prev <- c(
  `999988` = "None of the candidates/parties",
  `999989` = "Independent candidate",
  `999990` = "Other left-wing candidate/party (nfs)",
  `999991` = "Other right-wing candidate/party (nfs)",
  `999992` = "Other candidate/party (nfs)",
  `999993` = "Invalid/blank ballot",
  `999995` = "Not applicable: not a list system",
  `999996` = "Not applicable: no lower house election",
  `999997` = "Refused",
  `999998` = "Don't know",
  `999999` = "Missing/abstained (did not vote)"
)

# ---------- 2) Mapper: party_lookup + Sondercodes ----------
# Erwartet: party_lookup (Spalten: code:int, party_name:chr) existiert bereits
map_party_or_special <- function(x, specials) {
  v <- suppressWarnings(as.integer(x))
  # 1) Party-Lookup
  out <- party_lookup$party_name[match(v, party_lookup$code)]
  # 2) Sondercodes überschreiben (haben Vorrang)
  is_spec <- !is.na(v) & as.character(v) %in% names(specials)
  out[is_spec] <- unname(specials[as.character(v[is_spec])])
  # 3) Unzugeordnetes beibehalten (als Text)
  out[is.na(out)] <- as.character(x[is.na(out)])
  out
}

# ---------- 3) Anwenden: überschreibt Originalvariablen ----------
df_all <- df_all %>%
  mutate(
    close_party_party_id = map_party_or_special(close_party_party_id, spec_close),
    best_party_id        = map_party_or_special(best_party_id,        spec_best),
    pm_party_pre         = map_party_or_special(pm_party_pre,         spec_pm_pre),
    pm_party_post        = map_party_or_special(pm_party_post,        spec_pm_post),
    vote_lh_current_list = map_party_or_special(vote_lh_current_list, spec_lh_cur),
    vote_prev_lh_list    = map_party_or_special(vote_prev_lh_list,    spec_lh_prev)
  )

# ---------- 4) Quick-Checks ----------
# Noch "nackte Zahlen" vorhanden (d. h. weder in Lookup noch Sondercode)?
sapply(
  df_all[c("close_party_party_id","best_party_id","pm_party_pre","pm_party_post",
           "vote_lh_current_list","vote_prev_lh_list")],
  function(v) sum(grepl("^\\d+$", as.character(v)))
)


# --- Sondercodes definieren ---
spec_pres_cur <- c(
  `999988` = "None of the candidates/parties",
  `999989` = "Independent candidate",
  `999990` = "Other left-wing candidate/party (nfs)",
  `999991` = "Other right-wing candidate/party (nfs)",
  `999992` = "Other candidate/party (nfs)",
  `999993` = "Invalid/blank ballot",
  `999995` = "Not applicable: no role of president",
  `999996` = "Not applicable: no presidential election",
  `999997` = "Refused",
  `999998` = "Don't know",
  `999999` = "Missing/abstained (did not vote)"
)

spec_pres_prev <- spec_pres_cur # identisch für E3015_PR_1

# Turnout (vorherige Präsidentschaft, 1. Runde) – KEINE Parteicodes
spec_prev_pres_turnout <- c(
  `0`   = "Did not cast a ballot",
  `1`   = "Cast a ballot",
  `93`  = "Not registered / not eligible",
  `95`  = "Not applicable: no role of president",
  `96`  = "Not applicable: no presidential elections",
  `97`  = "Refused",
  `98`  = "Don't know",
  `99`  = "Missing"
)

# --- Mapper (Party-Lookup + Sondercodes) ---
# Erwartet: party_lookup mit Spalten code:int, party_name:chr existiert bereits
map_party_or_special <- function(x, specials) {
  v <- suppressWarnings(as.integer(x))
  out <- party_lookup$party_name[match(v, party_lookup$code)]  # Parteien
  is_spec <- !is.na(v) & as.character(v) %in% names(specials)  # Sondercodes
  out[is_spec] <- unname(specials[as.character(v[is_spec])])
  out[is.na(out)] <- as.character(x[is.na(out)])                # Unbekanntes beibehalten
  out
}

# --- Anwenden (überschreiben) ---
df_all <- df_all %>%
  mutate(
    vote_pres_current  = map_party_or_special(vote_pres_current,  spec_pres_cur),
    vote_prev_pres_1st = map_party_or_special(vote_prev_pres_1st, spec_pres_prev),
    voted_prev_pres_1st = unname(spec_prev_pres_turnout[as.character(voted_prev_pres_1st)]) %>%
      # Werte ohne Mapping als Text beibehalten
      ifelse(is.na(.), as.character(df_all$voted_prev_pres_1st), .)
  )

# --- Quick-Checks: verbleibende "nackte Zahlen" (nicht gemappt) ---
sapply(
  df_all[c("vote_pres_current", "vote_prev_pres_1st")],
  function(v) sum(grepl("^\\d+$", as.character(v)))
)
# Für voted_prev_pres_1st sind nur Labels zu erwarten:
sum(grepl("^\\d+$", as.character(df_all$voted_prev_pres_1st)))

#####RECODIERUNG DIREKTE DEMOKRATIE VARIABLEN

df_all <- df_all %>%
  mutate(
    # E5082_1, E5082_2, E5082_3: gleiche Codierung
    across(
      c(dd_ref_mandatory, dd_ref_optional, dd_citizen_initiative),
      ~ dplyr::recode(
        as.integer(.),
        `1` = "Yes",
        `2` = "No",
        `5` = "No information available",
        `9` = NA_character_,
        .default = as.character(.)
      )
    ),
    # E5082_4: eigene Codierung
    dd_binding_or_consult = dplyr::recode(
      as.integer(dd_binding_or_consult),
      `1` = "Always binding",
      `2` = "Sometimes binding",
      `3` = "Never binding",
      `5` = "No information available",
      `7` = "Not applicable",
      `9` = NA_character_,
      .default = as.character(dd_binding_or_consult)
    )
  )


#### RECODIERUNG POLITISCHES INTERESSE ####
# pol_interest, pol_media_follow: 1–4
df_all <- df_all %>%
  mutate(
    across(
      c(pol_interest, pol_media_follow),
      ~{
        x <- suppressWarnings(as.numeric(.))
        case_when(
          x %in% 1:4        ~ x,
          x %in% c(7, 8, 9) ~ NA_real_,
          TRUE              ~ NA_real_
        )
      }
    ),
    # internal_efficacy: 1–5
    internal_efficacy = {
      x <- suppressWarnings(as.numeric(internal_efficacy))
      case_when(
        x %in% 1:5        ~ x,
        x %in% c(7, 8, 9) ~ NA_real_,
        TRUE              ~ NA_real_
      )
    }
  )

#####RECODIERUNG VOTING; ELITIS; OUTGROUPS; NATIONALITY #####
df_all <- df_all %>%
  # Power of voting (E3016_1, E3016_2)
  mutate(
    across(
      c(power_makes_difference, voting_makes_difference),
      ~ {
        x <- suppressWarnings(as.numeric(.))
        case_when(
          x %in% 1:5 ~ x,
          x %in% c(7, 8, 9) ~ NA_real_,
          TRUE ~ NA_real_
        )
      }
    )
  ) %>%
  # Attitudes about elites (E3004_1 ... E3004_8_PT)
  mutate(
    across(
      c(
        comp_sellout, comp_important, pol_no_care, pol_trustworthy,
        pol_main_problem, strong_leader_rules, people_make_policy,
        pol_for_rich, poor_voice
      ),
      ~ {
        x <- suppressWarnings(as.numeric(.))
        case_when(
          x %in% 1:5 ~ x,
          x %in% c(7, 8, 9) ~ NA_real_,
          TRUE ~ NA_real_
        )
      }
    )
  )

df_all <- df_all %>%
  # Outgroup Attitudes (E3005_1 ... E3005_5)
  mutate(
    across(
      c(
        minorities_adapt, majority_over_minority,
        immig_good_econ, immig_harm_culture, immig_increase_crime
      ),
      ~ {
        x <- suppressWarnings(as.numeric(.))
        case_when(
          x %in% 1:5 ~ x,
          x %in% c(7, 8, 9) ~ NA_real_,
          TRUE ~ NA_real_
        )
      }
    )
  ) %>%
  # Nationale Identität (E3006_1 ... E3006_8)
  mutate(
    across(
      c(
        born_country, grandparents_born, speak_lang, follow_customs,
        lived_most_life, dominant_religion, respect_institutions, feel_nationality
      ),
      ~ {
        x <- suppressWarnings(as.numeric(.))
        case_when(
          x %in% 1:4 ~ x,
          x %in% c(6, 7, 8, 9) ~ NA_real_,
          TRUE ~ NA_real_
        )
      }
    )
  )

#####RECODIERUNG SATISFACTION DEMOCRACY, ECONOMY, GOVERNMENT, CORRUPTION#####

df_all <- df_all %>%
  # Satisfaction with democracy (E3023): 1–5 gültig; 6/7/8/9 -> NA
  mutate(
    satisfaction_democracy = {
      x <- suppressWarnings(as.numeric(satisfaction_democracy))
      case_when(
        x %in% 1:5 ~ x,
        x %in% c(6, 7, 8, 9) ~ NA_real_,
        TRUE ~ NA_real_
      )
    }
  ) %>%
  # State of the economy (E3011): 1–5 gültig; 7/8/9 -> NA
  mutate(
    economy_state = {
      x <- suppressWarnings(as.numeric(economy_state))
      case_when(
        x %in% 1:5 ~ x,
        x %in% c(7, 8, 9) ~ NA_real_,
        TRUE ~ NA_real_
      )
    }
  ) %>%
  # Left-right self-placement (E3020): 0–10 gültig; 95/97/98/99 -> NA
  mutate(
    left_right_self = {
      x <- suppressWarnings(as.numeric(left_right_self))
      case_when(
        !is.na(x) & x >= 0 & x <= 10 ~ x,
        x %in% c(95, 97, 98, 99) ~ NA_real_,
        TRUE ~ NA_real_
      )
    }
  ) %>%
  # How widespread is corruption (E3007): 1–4 gültig; 7/8/9 -> NA
  mutate(
    corruption_widespread = {
      x <- suppressWarnings(as.numeric(corruption_widespread))
      case_when(
        x %in% 1:4 ~ x,
        x %in% c(7, 8, 9) ~ NA_real_,
        TRUE ~ NA_real_
      )
    }
  ) %>%
  # GOVERNMENT DECREASE INCOME LEVELS (E3008): 1–5 gültig; 7/8/9 -> NA
  mutate(
    gov_decrease_income_diff = {
      x <- suppressWarnings(as.numeric(gov_decrease_income_diff))
      case_when(
        x %in% 1:5 ~ x,
        x %in% c(7, 8, 9) ~ NA_real_,
        TRUE ~ NA_real_
      )
    }
  ) %>%
  # Government performance: general (E3009): 1–4 gültig; 6/7/8/9 -> NA
  mutate(
    gov_performance_overall = {
      x <- suppressWarnings(as.numeric(gov_performance_overall))
      case_when(
        x %in% 1:4 ~ x,
        x %in% c(6, 7, 8, 9) ~ NA_real_,
        TRUE ~ NA_real_
      )
    }
  )

#####RECODIERUNG PARTY LIKE DISLIKE UND RESPONDENTS LEFT RIGHT#######

df_all <- df_all %>%
  # Respondents left-right placement (E3019_A ... E3019_I)
  mutate(
    across(
      c(
        party_place_lr_a, party_place_lr_b, party_place_lr_c,
        party_place_lr_d, party_place_lr_e, party_place_lr_f,
        party_place_lr_g, party_place_lr_h, party_place_lr_i
      ),
      ~ {
        x <- suppressWarnings(as.numeric(.))
        case_when(
          !is.na(x) & x >= 0 & x <= 10 ~ x,          # 0–10 gültig
          x %in% c(95, 96, 97, 98, 99) ~ NA_real_,   # Sondercodes raus
          TRUE ~ NA_real_
        )
      }
    )
  ) %>%
  # Respondents likeability (E3017_A ... E3017_I)
  mutate(
    across(
      c(
        party_like_a, party_like_b, party_like_c,
        party_like_d, party_like_e, party_like_f,
        party_like_g, party_like_h, party_like_i
      ),
      ~ {
        x <- suppressWarnings(as.numeric(.))
        case_when(
          !is.na(x) & x >= 0 & x <= 10 ~ x,          # 0–10 gültig
          x %in% c(96, 97, 98, 99) ~ NA_real_,       # Sondercodes raus
          TRUE ~ NA_real_
        )
      }
    )
  )


#####RECODIERUNG PARTNÄHE######
# Hilfs-Caster: immer echte Zahlen aus factor/labelled/character holen
to_num <- function(x) suppressWarnings(as.numeric(as.character(x)))

cols_any      <- intersect(c("close_to_any_party", "party_id_any"), names(df_all))
cols_one      <- intersect(c("close_to_one_party", "party_id_closer_one"), names(df_all))
cols_strength <- intersect(c("close_party_strength", "party_id_strength"), names(df_all))

df_all <- df_all %>%
  # 1) Irgendeine Partei? (0/1 gültig; 7/8/9 -> NA)
  mutate(
    across(
      all_of(cols_any),
      ~ {
        x <- to_num(.)
        case_when(
          x %in% 0:1 ~ x,
          x %in% c(7, 8, 9) ~ NA_real_,
          TRUE ~ NA_real_
        )
      }
    )
  ) %>%
  # 2) Näher an einer Partei? (0/1 gültig; 7/8/9 -> NA)
  mutate(
    across(
      all_of(cols_one),
      ~ {
        x <- to_num(.)
        case_when(
          x %in% 0:1 ~ x,
          x %in% c(7, 8, 9) ~ NA_real_,
          TRUE ~ NA_real_
        )
      }
    )
  ) %>%
  # 3) Same party vs switcher (0/1 gültig; 9 -> NA)
  mutate(
    across(
      all_of(intersect(c("vote_same_party"), names(df_all))),
      ~ {
        x <- to_num(.)
        case_when(
          x %in% 0:1 ~ x,
          x == 9 ~ NA_real_,
          TRUE ~ NA_real_
        )
      }
    )
  ) %>%
  # 4) PREV LH turnout (0/1 gültig; 93/96/97/98/99 -> NA)
  mutate(
    across(
      all_of(intersect(c("voted_prev_lh"), names(df_all))),
      ~ {
        x <- to_num(.)
        case_when(
          x %in% 0:1 ~ x,
          x %in% c(93, 96, 97, 98, 99) ~ NA_real_,
          TRUE ~ NA_real_
        )
      }
    )
  ) %>%
  # 5) Stärke der Parteibindung (1–3 gültig; 7/8/9 -> NA)
  mutate(
    across(
      all_of(cols_strength),
      ~ {
        x <- to_num(.)
        case_when(
          x %in% 1:3 ~ x,
          x %in% c(7, 8, 9) ~ NA_real_,
          TRUE ~ NA_real_
        )
      }
    )
  )



#####POPULISMUS KLASSIFIKATIONEN EINFÜGEN#####

library(dplyr)
library(readxl)
library(stringr)
library(rlang)

# --- 1) Lookup laden & Typen/Labels vereinheitlichen ---
popu_lookup <- read_excel(here::here("data", "raw", "PopuList", "full_lookup.xlsx")) %>%
  mutate(
    Party      = as.character(Party),
    Pop_NonPop = as.integer(Pop_NonPop),
    Pop_Type   = as.character(Pop_Type)
  ) %>%
  mutate(
    Pop_Type = case_when(
      str_detect(str_to_lower(trimws(Pop_Type)), "radical\\s*right") ~ "Populist radical right parties",
      str_detect(str_to_lower(trimws(Pop_Type)), "radical\\s*left")  ~ "Populist radical left parties",
      str_detect(str_to_lower(trimws(Pop_Type)), "valence")          ~ "Valence populist parties",
      TRUE ~ Pop_Type
    )
  ) %>%
  distinct(Party, .keep_all = TRUE)  # Duplikate im Lookup vermeiden

# --- 2) Zielspalten bestimmen (nur existierende) ---
stopifnot(exists("df_all"))
party_cols <- c(
  "close_party_party_id","best_party_id",
  "pm_party_pre","pm_party_post",
  "vote_lh_current_list","vote_prev_lh_list",
  grep("^party_code_[a-i]_name$", names(df_all), value = TRUE)
) |> intersect(names(df_all))

# Helper: Spalte zuverlässig zu 'character' machen (auch wenn list-column)
as_chr_col <- function(x) {
  if (is.list(x)) {
    vapply(x, function(el) paste(as.character(el), collapse = " | "), "", USE.NAMES = FALSE)
  } else {
    as.character(x)
  }
}

# --- 3) Schleife: join + Flags + aufräumen ---
for (v in party_cols) {
  # Spalte v vorher in character konvertieren (robust gegen list/factor)
  df_all[[v]] <- as_chr_col(df_all[[v]])

  # Join-Frame so benennen, dass 'by = v' klappt und neue Spalten eindeutig sind
  lk <- popu_lookup %>%
    transmute(
      !!v := Party,
      !!paste0(v, "_populist") := Pop_NonPop,
      !!paste0(v, "_type")     := Pop_Type
    )

  df_all <- df_all %>%
    left_join(lk, by = v) %>%
    mutate(
      !!sym(paste0(v, "_rrp")) := case_when(
        is.na(.data[[paste0(v, "_populist")]]) ~ NA_integer_,
        .data[[paste0(v, "_populist")]] == 1 & .data[[paste0(v, "_type")]] == "Populist radical right parties" ~ 1L,
        .data[[paste0(v, "_populist")]] == 1 ~ 0L,
        .data[[paste0(v, "_populist")]] == 0 ~ 0L,
        TRUE ~ NA_integer_
      ),
      !!sym(paste0(v, "_rlp")) := case_when(
        is.na(.data[[paste0(v, "_populist")]]) ~ NA_integer_,
        .data[[paste0(v, "_populist")]] == 1 & .data[[paste0(v, "_type")]] == "Populist radical left parties" ~ 1L,
        .data[[paste0(v, "_populist")]] == 1 ~ 0L,
        .data[[paste0(v, "_populist")]] == 0 ~ 0L,
        TRUE ~ NA_integer_
      ),
      !!sym(paste0(v, "_valence")) := case_when(
        is.na(.data[[paste0(v, "_populist")]]) ~ NA_integer_,
        .data[[paste0(v, "_populist")]] == 1 & .data[[paste0(v, "_type")]] == "Valence populist parties" ~ 1L,
        .data[[paste0(v, "_populist")]] == 1 ~ 0L,
        .data[[paste0(v, "_populist")]] == 0 ~ 0L,
        TRUE ~ NA_integer_
      )
    ) %>%
    relocate(
      all_of(c(paste0(v,"_populist"), paste0(v,"_rrp"),
               paste0(v,"_rlp"), paste0(v,"_valence"))),
      .after = all_of(v)
    ) %>%
    select(-all_of(paste0(v, "_type")))
}

#####RELOCATE SATISFACTION DEMOCRACY VARIABLES

if (all(c("satisfaction_democracy", "satisfaction_democracy_label") %in% names(df_all))) {
  df_all <- df_all %>%
    relocate(satisfaction_democracy_label, .after = satisfaction_democracy)
}


# 4) (Optional) Schnellcheck: wie viele NAs (nicht gematchte Namen) je Spalte?
sapply(party_cols, function(v) sum(is.na(df_all[[paste0(v,"_populist")]]) & !is.na(df_all[[v]]) & df_all[[v]] != ""))

#####RECODING PARTY FAMILY FOR EVERY OBSERVATION######

to_num <- function(x) suppressWarnings(as.numeric(as.character(x)))
to_chr <- function(x) as.character(x)

# 0) Alle lookup_* sauber einsammeln und zusammenführen (nur data.frames mit code & party_name)
lookup_names <- ls(pattern = "^lookup_")

lookup_tbls <- lapply(lookup_names, function(nm) {
  obj <- get(nm, inherits = TRUE)
  if (inherits(obj, "data.frame") && all(c("code","party_name") %in% names(obj))) {
    obj[, c("code","party_name")]
  } else if (is.list(obj)) {
    # Falls eine Liste von data.frames darunter ist, zusammenführen (nur gültige)
    sub <- lapply(obj, function(x) {
      if (inherits(x, "data.frame") && all(c("code","party_name") %in% names(x))) x[, c("code","party_name")] else NULL
    })
    sub <- sub[!vapply(sub, is.null, logical(1))]
    if (length(sub) > 0) dplyr::bind_rows(sub) else NULL
  } else {
    NULL
  }
})

lookup_tbls <- lookup_tbls[!vapply(lookup_tbls, is.null, logical(1))]
stopifnot(length(lookup_tbls) > 0)

party_lookup <- dplyr::bind_rows(lookup_tbls) %>%
  mutate(code = to_num(code), party_name = to_chr(party_name)) %>%
  distinct(code, party_name)

# 1) Wahl-spezifische Mappingtabelle A–I: (election_study_id, party_code) -> family
codes_long <- df_all %>%
  select(election_study_id, starts_with("party_code_")) %>%
  distinct(election_study_id, .keep_all = TRUE) %>%
  pivot_longer(starts_with("party_code_"),
               names_to = "letter", values_to = "party_code") %>%
  mutate(letter = sub("^party_code_", "", letter),
         party_code = to_num(party_code))

families_long <- df_all %>%
  select(election_study_id, starts_with("party_family_")) %>%
  distinct(election_study_id, .keep_all = TRUE) %>%
  pivot_longer(starts_with("party_family_"),
               names_to = "letter", values_to = "family") %>%
  mutate(letter = sub("^party_family_", "", letter),
         family = to_chr(family))

pf_map_code <- codes_long %>%
  inner_join(families_long, by = c("election_study_id","letter")) %>%
  filter(!is.na(party_code), !is.na(family)) %>%
  distinct(election_study_id, party_code, .keep_all = TRUE)

# 2) Auf NAMEN heben: (election_study_id, party_name) -> family
pf_map_name <- pf_map_code %>%
  left_join(party_lookup, by = c("party_code" = "code")) %>%
  filter(!is.na(party_name)) %>%
  distinct(election_study_id, party_name, family)


target_vars <- c(
  "close_party_party_id",
  "best_party_id",
  "vote_pres_current",
  "vote_prev_pres_1st",
  "vote_lh_current_list",
  "vote_prev_lh_list"
)
target_vars <- intersect(target_vars, names(df_all))

for (v in target_vars) {
  fam_col <- paste0(v, "_family")

  df_all <- df_all %>%
    mutate(.join_name = to_chr(.data[[v]])) %>%
    # Konflikte aus evtl. früheren Läufen entfernen:
    select(-any_of(c(fam_col, "family", "party_name"))) %>%
    left_join(
      pf_map_name,  # hat: election_study_id, party_name, family
      by = dplyr::join_by(election_study_id, .join_name == party_name)
    ) %>%
    rename(!!fam_col := family) %>%
    relocate(all_of(fam_col), .after = all_of(v)) %>%
    select(-.join_name, -any_of("party_name"))
}


# 4) Diagnose: wie viele Namen je Variable nicht gematcht?
diag_unmatched <- sapply(target_vars, function(v) {
  sum(!is.na(df_all[[v]]) & df_all[[v]] != "" & is.na(df_all[[paste0(v,"_family")]]))
})
diag_unmatched

#####RECODIERUNG DER POPULISMUSTYPEN IN DIE PARTYFAMILY VARIABLE#####

# welche Variablen enthalten Parteinamen (für die es *_family gibt)?
target_vars <- c(
  "close_party_party_id",
  "vote_pres_current",
  "best_party_id",
  "vote_lh_current_list",
  "vote_prev_pres_1st",
  "vote_prev_lh_list"
)
target_vars <- intersect(target_vars, names(df_all))

# kleine Hilfsfunktion: sichere Zeichenkette
to_chr <- function(x) as.character(x)

for (v in target_vars) {
  fam_col <- paste0(v, "_family")
  if (!fam_col %in% names(df_all)) next  # falls noch nicht erzeugt, überspringen

  # 1) Quelle für Populismus-Typ bestimmen
  pop_type_col <- paste0(v, "_pop_type")
  has_pop_type <- pop_type_col %in% names(df_all)

  # mögliche Dummy-Namen (zwei gängige Schemata unterstützen)
  d1 <- paste0(v, c("_rrp", "_rlp", "_valence"))
  d2 <- paste0(v, c("_pop_rrp", "_pop_rlp", "_pop_valence"))
  dummies <- d1[d1 %in% names(df_all)]
  if (length(dummies) < 3) dummies <- d2[d2 %in% names(df_all)]

  # 2) tmp-Typstring bauen (Prio: vorhandener String, sonst aus Dummies)
  if (has_pop_type) {
    df_all <- df_all %>%
      mutate(.pop_type_tmp = to_chr(.data[[pop_type_col]]))
  } else if (length(dummies) == 3) {
    rrp_col <- dummies[grepl("rrp", dummies)]
    rlp_col <- dummies[grepl("rlp", dummies)]
    val_col <- dummies[grepl("valence", dummies)]
    df_all <- df_all %>%
      mutate(
        .pop_type_tmp = case_when(
          !is.na(.data[[rrp_col]]) & .data[[rrp_col]] == 1 ~ "Populist radical right parties",
          !is.na(.data[[rlp_col]]) & .data[[rlp_col]] == 1 ~ "Populist radical left parties",
          !is.na(.data[[val_col]]) & .data[[val_col]] == 1 ~ "Valence populist parties",
          TRUE ~ NA_character_
        )
      )
  } else {
    df_all <- df_all %>% mutate(.pop_type_tmp = NA_character_)
  }

  # 3) *_family überschreiben, falls Populismustyp vorhanden; sonst Family beibehalten
  df_all <- df_all %>%
    mutate(
      !!fam_col := ifelse(!is.na(.pop_type_tmp), .pop_type_tmp, to_chr(.data[[fam_col]]))
    ) %>%
    select(-.pop_type_tmp)

  # 4) Optional: Typ-Dummies löschen (die globale *_populist 0/1 bleibt!)
  if (length(dummies) == 3) {
    df_all <- df_all %>% select(-any_of(dummies))
  }
  # Falls du auch den String <var>_pop_type loswerden willst, hier einkommentieren:
  # if (has_pop_type) df_all <- df_all %>% select(-all_of(pop_type_col))
}

# Kurzer Check: Häufigkeiten der neuen Labels je Variable
invisible(lapply(target_vars, function(v) {
  fam <- paste0(v, "_family")
  if (fam %in% names(df_all)) {
    cat("\n", fam, "\n")
    print(sort(table(df_all[[fam]], useNA = "ifany"), decreasing = TRUE))
  }
}))

#####RICHTIGSTELLUNG FRA2017 FÜR PARTEIFAMILIE BEI PRESIDENTSCHAFTSWAHL UND UNGARN#####

# 2) Korrektur NUR für FRA_2017
df_all <- df_all %>%
  mutate(
    vote_pres_current_family = case_when(
      election_study_id == "FRA_2017" & vote_pres_current == "National Front (Front National, FN)" ~ "Populist radical right parties",
      election_study_id == "FRA_2017" & vote_pres_current_family == "Other"                         ~ "Populist radical left parties",
      TRUE ~ vote_pres_current_family
    )
  )

df_all <- df_all %>%
  mutate(
    vote_prev_pres_1st_family = case_when(
      grepl("^FRA_", election_study_id) &
        vote_prev_pres_1st == "National Front (Front National, FN)" ~ "Radical right populists parties",
      grepl("^FRA_", election_study_id) &
        vote_prev_pres_1st == "Left Front (Front de Gauche, FG)"    ~ "Radical left populists parties",
      TRUE ~ vote_prev_pres_1st_family
    )
  )

df_all <- df_all %>%
  mutate(
    vote_lh_current_list_family = case_when(
      grepl("^HUN_", election_study_id) &
        !is.na(vote_lh_current_list) &
        toupper(gsub("\\s*[-–—]\\s*", "-", vote_lh_current_list)) %in% c("FIDESZ-KDNP","FIDESZ-KNDP") ~
        "Populist radical right parties",
      TRUE ~ vote_lh_current_list_family
    ),
    vote_prev_lh_list_family = case_when(
      grepl("^HUN_", election_study_id) &
        !is.na(vote_prev_lh_list) &
        toupper(gsub("\\s*[-–—]\\s*", "-", vote_prev_lh_list)) %in% c("FIDESZ-KDNP","FIDESZ-KNDP") ~
        "Populist radical right parties",
      TRUE ~ vote_prev_lh_list_family
    ),
    close_party_party_id_family = case_when(
      grepl("^HUN_", election_study_id) &
        !is.na(close_party_party_id) &
        toupper(gsub("\\s*[-–—]\\s*", "-", close_party_party_id)) %in% c("FIDESZ-KDNP","FIDESZ-KNDP") ~
        "Populist radical right parties",
      TRUE ~ close_party_party_id_family
    )
  )


##-------CONSTRUCTING PARTY VARIABLEN
#------- LOOKUPS FÜR PARTIES (A-I) UND LEADERS

##### AUSTRIA 2017 #####
lookup_AT2017_slots_parties <- tribble(
  ~slot, ~code,
  "a", 40001L,
  "b", 40002L,
  "c", 40003L,
  "d", 40004L,
  "e", 40005L,
  "f", 40006L
)
lookup_AT2017_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "Sebastian Kurz",
  "b", "Christian Kern",
  "c", "Heinz-Christian Strache",
  "d", "Matthias Strolz",
  "e", "Peter Pilz",
  "f", "Ulrike Lunacek"
)

##### CZECHIA 2017 #####
lookup_CZ2017_slots_parties <- tribble(
  ~slot, ~code,
  "a", 203001L,
  "b", 203002L,
  "c", 203003L,
  "d", 203004L,
  "e", 203005L,
  "f", 203006L,
  "g", 203007L,
  "h", 203008L,
  "i", 203009L
)
lookup_CZ2017_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "Andrej Babiš",
  "b", "Petr Fiala",
  "c", "Ivan Bartoš",
  "d", "Tomio Okamura",
  "e", "Vojtěch Filip",
  "f", "Lubomír Zaorálek",
  "g", "Pavel Bělobrádek",
  "h", "Miroslav Kalousek",
  "i", "Jan Farský"
)

##### CZECHIA 2021 #####
lookup_CZ2021_slots_parties <- tribble(
  ~slot, ~code,
  "a", 203101L,  # SPOLU (Slot A: ODS in SPOLU – Code auf Bündnis)
  "b", 203102L,  # ANO
  "c", 203103L,  # PirStan
  "d", 203104L,  # SPD
  "e", 203106L,  # ČSSD
  "f", 203107L   # KSČM
)
lookup_CZ2021_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "Petr Fiala",
  "b", "Andrej Babiš",
  "c", "Ivan Bartoš",
  "d", "Tomio Okamura",
  "e", "Jan Hamáček",
  "f", "Vojtěch Filip"
)

##### DENMARK 2019 #####
lookup_DK2019_slots_parties <- tribble(
  ~slot, ~code,
  "a", 208001L,
  "b", 208002L,
  "c", 208003L,
  "d", 208004L,
  "e", 208005L,
  "f", 208006L,
  "g", 208007L,
  "h", 208008L,
  "i", 208009L
)
lookup_DK2019_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "Mette Frederiksen",
  "b", "Lars Løkke Rasmussen",
  "c", "Kristian Thulesen Dahl",
  "d", "Morten Østergaard",
  "e", "Pia Olsen Dyhr",
  "f", "Pernille Skipper",
  "g", "Søren Pape Poulsen",
  "h", "Uffe Elbæk",
  "i", "Pernille Vermund"
)

##### FINLAND 2019 #####
lookup_FI2019_slots_parties <- tribble(
  ~slot, ~code,
  "a", 246001L,
  "b", 246002L,
  "c", 246003L,
  "d", 246004L,
  "e", 246005L,
  "f", 246006L,
  "g", 246007L,
  "h", 246008L,
  "i", 246009L
)
lookup_FI2019_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "Antti Rinne",
  "b", "Jussi Halla-aho",
  "c", "Petteri Orpo",
  "d", "Juha Sipilä",
  "e", "Pekka Haavisto",
  "f", "Li Andersson",
  "g", "Anna-Maja Henriksson",
  "h", "Sari Essayah",
  "i", "Sampo Terho"
)

##### FRANCE 2017 #####
lookup_FR2017_slots_parties <- tribble(
  ~slot, ~code,
  "a", 250001L,
  "b", 250002L,
  "c", 250003L,
  "d", 250004L,
  "e", 250005L,
  "f", 250006L
)
lookup_FR2017_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "Emmanuel Macron",
  "b", "Marine Le Pen",
  "c", "François Fillon",
  "d", "Jean-Luc Mélenchon",
  "e", "Benoît Hamon"
  # f: DLF – kein Leader explizit im Snippet
)

##### GERMANY 2017 #####
lookup_DE2017_slots_parties <- tribble(
  ~slot, ~code,
  "a", 276001L,  # CDU
  "b", 276002L,  # SPD
  "c", 276003L,  # AfD
  "d", 276004L,  # FDP
  "e", 276005L,  # Die Linke
  "f", 276006L,  # Grüne
  "g", 276007L,  # CSU
  "h", 276008L   # Freie Wähler
)
lookup_DE2017_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "Angela Merkel",
  "b", "Martin Schulz",
  "c", "Alexander Gauland",
  "d", "Christian Lindner",
  "e", "Sahra Wagenknecht",
  "f", "Cem Özdemir",
  "g", "Horst Seehofer"
  # h: FW – kein Leader im Snippet
)

##### GERMANY 2021 #####
lookup_DE2021_slots_parties <- tribble(
  ~slot, ~code,
  "a", 276101L,  # SPD
  "b", 276102L,  # CDU/CSU
  "c", 276103L,  # Grüne
  "d", 276104L,  # FDP
  "e", 276105L,  # AfD
  "f", 276106L,  # CSU
  "g", 276107L,  # Die Linke
  "h", 276108L,  # FW
  "i", 276109L   # Tierschutzpartei
)
lookup_DE2021_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "Olaf Scholz",
  "b", "Armin Laschet",
  "c", "Annalena Baerbock",
  "d", "Christian Lindner",
  "e", "Jörg Meuthen",
  "f", "Markus Söder",
  "g", "Janine Wissler"
  # h, i: nicht genannt
)

##### GREAT BRITAIN 2017 #####
lookup_GB2017_slots_parties <- tribble(
  ~slot, ~code,
  "a", 826001L,
  "b", 826002L,
  "c", 826003L,
  "d", 826004L,
  "e", 826005L,
  "f", 826006L,
  "g", 826007L
)
lookup_GB2017_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "Theresa May",
  "b", "Jeremy Corbyn",
  "c", "Tim Farron",
  "d", "Nicola Sturgeon",
  "e", "Paul Nuttall",
  "f", "Caroline Lucas",
  "g", "Leanne Wood"
)

##### GREAT BRITAIN 2019 #####
lookup_GB2019_slots_parties <- tribble(
  ~slot, ~code,
  "a", 826101L,
  "b", 826102L,
  "c", 826103L,
  "d", 826104L,
  "e", 826105L,
  "f", 826106L,
  "g", 826107L
)
lookup_GB2019_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "Boris Johnson",
  "b", "Jeremy Corbyn",
  "c", "Jo Swinson",
  "d", "Nicola Sturgeon",
  "e", "Sian Berry",
  "f", "Nigel Farage",
  "g", "Adam Price"
)

##### GREECE 2015 #####
lookup_GR2015_slots_parties <- tribble(
  ~slot, ~code,
  "a", 300001L,
  "b", 300002L,
  "c", 300003L,
  "d", 300004L,
  "e", 300005L,
  "f", 300006L,
  "g", 300007L,
  "h", 300008L
)
lookup_GR2015_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "Alexis Tsipras",
  "b", "Vaggelis Meimarakis",
  "c", "Nikos Michaloliakos",
  "d", "Fofi Gennimata",
  "e", "Dimitris Koutsoumbas",
  "f", "Stavros Theodorakis",
  "g", "Panos Kammenos",
  "h", "Vassilis Leventis"
)

##### GREECE 2019 #####
lookup_GR2019_slots_parties <- tribble(
  ~slot, ~code,
  "a", 300101L,
  "b", 300102L,
  "c", 300103L,
  "d", 300104L,
  "e", 300105L,
  "f", 300106L,
  "g", 300107L,
  "h", 300108L,
  "i", 300109L
)
lookup_GR2019_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "Kyriakos Mitsotakis",
  "b", "Alexis Tsipras",
  "c", "Fofi Gennimata",
  "d", "Dimitris Koutsoubas",
  "e", "Kyriakos Velopoulos",
  "f", "Yanis Varoufakis"
  # g, h, i: nicht genannt
)

##### HUNGARY 2018 #####
lookup_HU2018_slots_parties <- tribble(
  ~slot, ~code,
  "a", 348001L,
  "b", 348002L,
  "c", 348003L,
  "d", 348004L,
  "e", 348005L,
  "f", 348006L,
  "g", 348007L,
  "h", 348008L
)
lookup_HU2018_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "Viktor Orbán",
  "b", "Gábor Vona",
  "c", "Gyula Molnár",   # (MSZP – im Snippet „Molnar Gyla“)
  "d", "Bernadett Szél",
  "e", "Ferenc Gyurcsány"
  # f,g,h: nicht genannt
)

##### IRELAND 2016 #####
lookup_IE2016_slots_parties <- tribble(
  ~slot, ~code,
  "a", 372001L,
  "b", 372002L,
  "c", 372003L,
  "d", 372004L,
  "e", 372005L,
  "f", 372006L,
  "g", 372007L,
  "h", 372008L
)
lookup_IE2016_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "Enda Kenny",
  "b", "Micheál Martin",
  "c", "Gerry Adams",
  "d", "Joan Burton",
  "e", "Richard Boyd Barrett",
  "f", "Stephen Donnelly",
  "g", "Eamon Ryan"
  # h: nicht genannt
)

##### ITALY 2018 #####
lookup_IT2018_slots_parties <- tribble(
  ~slot, ~code,
  "a", 380001L,
  "b", 380002L,
  "c", 380003L,
  "d", 380004L,
  "e", 380005L,
  "f", 380006L
)
lookup_IT2018_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "Luigi Di Maio",
  "b", "Matteo Renzi",
  "c", "Matteo Salvini",
  "d", "Silvio Berlusconi",
  "e", "Giorgia Meloni",
  "f", "Pietro Grasso"
)

##### NETHERLANDS 2017 #####
lookup_NL2017_slots_parties <- tribble(
  ~slot, ~code,
  "a", 528001L,
  "b", 528002L,
  "c", 528003L,
  "d", 528004L,
  "e", 528005L,
  "f", 528006L,
  "g", 528007L,
  "h", 528008L,
  "i", 528009L
)
lookup_NL2017_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "Mark Rutte",
  "b", "Geert Wilders",
  "c", "Sybrand Buma",
  "d", "Alexander Pechtold",
  "e", "Jesse Klaver",
  "f", "Emile Roemer",
  "g", "Lodewijk Asscher",
  "h", "Gert-Jan Segers",
  "i", "Marianne Thieme"
)

##### NETHERLANDS 2021 #####
lookup_NL2021_slots_parties <- tribble(
  ~slot, ~code,
  "a", 528101L,  # VVD
  "b", 528102L,  # D66
  "c", 528103L,  # PVV
  "d", 528104L,  # CDA
  "e", 528105L,  # SP
  "f", 528106L,  # PvdA
  "g", 528107L,  # GL
  "h", 528108L,  # FvD
  "i", 528110L   # CU (528109 = PvdD ohne Slot)
)
lookup_NL2021_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "Mark Rutte",
  "b", "Sigrid Kaag",
  "c", "Geert Wilders",
  "d", "Wopke Hoekstra",
  "e", "Lilian Marijnissen",
  "f", "Lilianne Ploumen",
  "g", "Jesse Klaver",
  "h", "Thierry Baudet",
  "i", "Gert-Jan Segers"
)

##### NORWAY 2017 #####
lookup_NO2017_slots_parties <- tribble(
  ~slot, ~code,
  "a", 578001L,
  "b", 578002L,
  "c", 578003L,
  "d", 578004L,
  "e", 578005L,
  "f", 578006L,
  "g", 578007L,
  "h", 578008L,
  "i", 578009L
)
lookup_NO2017_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "Jonas Gahr Støre",
  "b", "Erna Solberg",
  "c", "Siv Jensen",
  "d", "Trygve Slagsvold Vedum",
  "e", "Audun Lysbakken",
  "f", "Trine Skei Grande",
  "g", "Knut Arild Hareide",
  "h", "Rasmus Hansson",
  "i", "Bjørnar Moxnes"
)

##### POLAND 2019 #####
lookup_PL2019_slots_parties <- tribble(
  ~slot, ~code,
  "a", 616001L,
  "b", 616002L,
  "c", 616003L,
  "d", 616004L,
  "e", 616005L,
  "f", 616006L,
  "g", 616007L,
  "h", 616008L
)
lookup_PL2019_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "Jarosław Kaczyński",
  "b", "Grzegorz Schetyna",
  "c", "Władysław Kosiniak-Kamysz",
  "d", "Włodzimierz Czarzasty"
  # e–h teils genannt (Mateusz Morawiecki war als Leader H notiert – Koalitionskontext),
)

##### PORTUGAL 2019 #####
lookup_PT2019_slots_parties <- tribble(
  ~slot, ~code,
  "a", 620001L,
  "b", 620002L,
  "c", 620003L,
  "d", 620004L,
  "e", 620005L,
  "f", 620006L,
  "g", 620007L,
  "h", 620008L,
  "i", 620009L
)
lookup_PT2019_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "António Costa",
  "b", "Rui Rio",
  "c", "Catarina Martins",
  "d", "Jerónimo de Sousa",
  "e", "Assunção Cristas",
  "f", "André Silva"
  # g–i: nicht genannt
)

##### SWEDEN 2018 #####
lookup_SE2018_slots_parties <- tribble(
  ~slot, ~code,
  "a", 752001L,
  "b", 752002L,
  "c", 752003L,
  "d", 752004L,
  "e", 752005L,
  "f", 752006L,
  "g", 752007L,
  "h", 752008L,
  "i", 752009L
)
lookup_SE2018_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "Stefan Löfven",
  "b", "Ulf Kristersson",
  "c", "Jimmie Åkesson",
  "d", "Annie Lööf",
  "e", "Jonas Sjöstedt",
  "f", "Ebba Busch Thor",
  "g", "Jan Björklund",
  "h", "Gustav Fridolin",
  "i", "Gudrun Schyman"
)

##### SWITZERLAND 2019 #####
lookup_CH2019_slots_parties <- tribble(
  ~slot, ~code,
  "a", 756001L,
  "b", 756002L,
  "c", 756003L,
  "d", 756004L,
  "e", 756005L,
  "f", 756006L,
  "g", 756007L,
  "h", 756011L,
  "i", 756015L
)
lookup_CH2019_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "Guy Parmelin",
  "b", "Alain Berset",
  "c", "Karin Keller-Sutter",
  "d", "Regula Rytz",
  "e", "Viola Amherd"
  # f–i: nicht genannt
)

##### UNITED STATES 2016 #####
lookup_US2016_slots_parties <- tribble(
  ~slot, ~code,
  "a", 840001L,
  "b", 840002L,
  "c", 840003L,
  "d", 840004L
)
lookup_US2016_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "Hillary Rodham Clinton",
  "b", "Donald J. Trump"
  # c,d: nicht genannt (Präsidentschaft Drittkandidaturen – im Snippet ohne Namen)
)

##### UNITED STATES 2020 #####
lookup_US2020_slots_parties <- tribble(
  ~slot, ~code,
  "a", 840101L,
  "b", 840102L,
  "c", 840103L
)
lookup_US2020_slots_leaders <- tribble(
  ~slot, ~leader_name,
  "a", "Joseph R. Biden Jr.",
  "b", "Donald J. Trump"
  # c: nicht genannt
)


all_slot_parties <- dplyr::bind_rows(mget(ls(pattern = "_slots_parties$")), .id = "study")
all_slot_leaders <- dplyr::bind_rows(mget(ls(pattern = "_slots_leaders$")), .id = "study")

# =============================================================================
# LEADER NAMES MAPPING — analog zu party_like_*_name
# =============================================================================

# --- 1) study_map für Leaders (analog zu study_map für Parties) ---
study_map_leaders <- tibble::tribble(
  ~study,                         ~election_study_id,
  "lookup_AT2017_slots_leaders",  "AUT_2017",
  "lookup_CH2019_slots_leaders",  "CHE_2019",
  "lookup_CZ2017_slots_leaders",  "CZE_2017",
  "lookup_CZ2021_slots_leaders",  "CZE_2021",
  "lookup_DE2017_slots_leaders",  "DEU_2017",
  "lookup_DE2021_slots_leaders",  "DEU_2021",
  "lookup_DK2019_slots_leaders",  "DNK_2019",
  "lookup_FI2019_slots_leaders",  "FIN_2019",
  "lookup_FR2017_slots_leaders",  "FRA_2017",
  "lookup_GB2017_slots_leaders",  "GBR_2017",
  "lookup_GB2019_slots_leaders",  "GBR_2019",
  "lookup_GR2015_slots_leaders",  "GRC_2015",
  "lookup_GR2019_slots_leaders",  "GRC_2019",
  "lookup_HU2018_slots_leaders",  "HUN_2018",
  "lookup_IE2016_slots_leaders",  "IRL_2016",
  "lookup_IT2018_slots_leaders",  "ITA_2018",
  "lookup_NL2017_slots_leaders",  "NLD_2017",
  "lookup_NL2021_slots_leaders",  "NLD_2021",
  "lookup_NO2017_slots_leaders",  "NOR_2017",
  "lookup_PL2019_slots_leaders",  "POL_2019",
  "lookup_PT2019_slots_leaders",  "PRT_2019",
  "lookup_SE2018_slots_leaders",  "SWE_2018",
  "lookup_US2016_slots_leaders",  "USA_2016",
  "lookup_US2020_slots_leaders",  "USA_2020"
)

# --- 2) election_study_id zu all_slot_leaders hinzufügen ---
all_slot_leaders <- all_slot_leaders %>%
  left_join(study_map_leaders, by = "study") %>%
  select(election_study_id, slot, leader_name)

# --- 3) Breite Slot-zu-Name Tabelle (eine Zeile pro election_study_id) ---
slot_leader_map <- all_slot_leaders %>%
  distinct(election_study_id, slot, leader_name) %>%
  pivot_wider(
    names_from   = slot,
    values_from  = leader_name,
    names_prefix = "slot_"
  )

# --- 4) Join auf df_all: leader_like_a_name ... leader_like_i_name ---
slots <- letters[1:9]

rename_vec_leaders <- setNames(
  paste0("slot_", slots),
  paste0("leader_like_", slots, "_name")
)

slot_leader_map_renamed <- slot_leader_map %>%
  rename(!!!rename_vec_leaders)

df_all <- df_all %>%
  left_join(slot_leader_map_renamed, by = "election_study_id")

# --- 5) Sondercodes bereinigen: gültig = 0–10, sonst NA ---
# 96 = Haven't heard of leader
# 97 = Refused
# 98 = Don't know enough about / Don't know where to rate
# 99 = Missing

leader_like_vars <- intersect(
  paste0("leader_like_", letters[1:9]),
  names(df_all)
)

df_all <- df_all %>%
  mutate(
    across(
      all_of(leader_like_vars),
      ~ {
        x <- suppressWarnings(as.numeric(.))
        case_when(
          x >= 0 & x <= 10 ~ x,
          TRUE              ~ NA_real_
        )
      }
    )
  )

# --- 6) _name-Spalten direkt hinter ihre Basis-Spalte verschieben ---
for (s in slots) {
  base_col <- paste0("leader_like_", s)
  name_col <- paste0("leader_like_", s, "_name")
  if (base_col %in% names(df_all) && name_col %in% names(df_all)) {
    df_all <- df_all %>% relocate(all_of(name_col), .after = all_of(base_col))
  }
}

# --- 7) Sanity Checks ---

# 7a) Slots ohne Leader-Namen
unmatched_leaders <- all_slot_leaders %>%
  filter(is.na(leader_name)) %>%
  distinct(election_study_id, slot)

if (nrow(unmatched_leaders) > 0) {
  message("⚠️ Folgende Slots haben keinen Leader-Namen:")
  print(unmatched_leaders)
} else {
  message("✅ Alle Slots haben einen Leader-Namen.")
}

# 7b) Keine Sondercodes mehr vorhanden (sollte überall 0 sein)
cat("\nVerbleibende Sondercodes (96/97/98/99) — sollte überall 0 sein:\n")
print(
  sapply(df_all[leader_like_vars], function(x)
    sum(x %in% c(96, 97, 98, 99), na.rm = TRUE)
  )
)

# 7c) Wertebereich (sollte 0–10 sein)
cat("\nWertebereich je Variable (sollte min=0, max=10 sein):\n")
print(
  sapply(df_all[leader_like_vars], function(x)
    c(min = min(x, na.rm = TRUE), max = max(x, na.rm = TRUE))
  )
)

# 7d) Schnellcheck erste Zeilen
df_all %>%
  select(election_study_id,
         leader_like_a, leader_like_a_name,
         leader_like_b, leader_like_b_name) %>%
  head()

# 0) Quelle: alle *_slots_parties zusammen (falls noch nicht geschehen)
if (!exists("all_slot_parties")) {
  all_slot_parties <- bind_rows(mget(ls(pattern = "_slots_parties$")), .id = "study")
}

# 1) Aus study-Namen die Basis-Lookup-Namen ableiten:
#    z.B. "lookup_DE2017_slots_parties" -> "lookup_DE2017"
base_lookup_name <- function(study_name) sub("_slots_parties$", "", study_name)

needed <- unique(base_lookup_name(all_slot_parties$study))

# 2) Prüfen, ob ALLE benötigten Lookups (Code -> party_name) existieren
missing <- needed[!vapply(needed, exists, logical(1), envir = .GlobalEnv)]
if (length(missing) > 0) {
  stop("Es fehlen folgende Code->Parteiname Lookups: ",
       paste(missing, collapse = ", "),
       "\nLege für jede dieser Studien ein tibble mit Spalten {code, party_name} an, z.B. lookup_US2020.")
}

# 3) Join pro Study: slots (a–i, code) + passendes lookup(code -> party_name)
all_slot_parties_named <- all_slot_parties %>%
  mutate(.lookup = base_lookup_name(study)) %>%
  split(.$study) %>%
  map_dfr(function(df_one) {
    lk <- get(unique(df_one$.lookup), envir = .GlobalEnv)
    df_one %>%
      select(-.lookup) %>%
      mutate(code = suppressWarnings(as.integer(code))) %>%
      left_join(lk %>% mutate(code = suppressWarnings(as.integer(code))), by = "code")
  })

# Ergebnis: all_slot_parties_named hat jetzt party_name je Study/Slot
# Optional: Breite Variante mit sprechenden Spaltennamen für spätere Merges
slot_names_wide <- all_slot_parties_named %>%
  mutate(var = paste0("party_like_", slot, "_name")) %>%
  select(study, var, party_name) %>%
  distinct() %>%
  pivot_wider(names_from = var, values_from = party_name)


# --- 1) Eindeutige Zuordnung: study -> election_study_id ----
study_map <- tibble::tribble(
  ~study,                         ~election_study_id,
  "lookup_AT2017_slots_parties",  "AUT_2017",
  "lookup_CH2019_slots_parties",  "CHE_2019",
  "lookup_CZ2017_slots_parties",  "CZE_2017",
  "lookup_CZ2021_slots_parties",  "CZE_2021",
  "lookup_DE2017_slots_parties",  "DEU_2017",
  "lookup_DE2021_slots_parties",  "DEU_2021",
  "lookup_DK2019_slots_parties",  "DNK_2019",
  "lookup_FI2019_slots_parties",  "FIN_2019",
  "lookup_FR2017_slots_parties",  "FRA_2017",
  "lookup_GB2017_slots_parties",  "GBR_2017",
  "lookup_GB2019_slots_parties",  "GBR_2019",
  "lookup_GR2015_slots_parties",  "GRC_2015",
  "lookup_GR2019_slots_parties",  "GRC_2019",
  "lookup_HU2018_slots_parties",  "HUN_2018",
  "lookup_IE2016_slots_parties",  "IRL_2016",
  "lookup_IT2018_slots_parties",  "ITA_2018",
  "lookup_NL2017_slots_parties",  "NLD_2017",
  "lookup_NL2021_slots_parties",  "NLD_2021",
  "lookup_NO2017_slots_parties",  "NOR_2017",
  "lookup_PL2019_slots_parties",  "POL_2019",
  "lookup_PT2019_slots_parties",  "PRT_2019",
  "lookup_SE2018_slots_parties",  "SWE_2018",
  "lookup_US2016_slots_parties",  "USA_2016",
  "lookup_US2020_slots_parties",  "USA_2020"
)

# --- 2) Join mit all_slot_parties_named ----
all_slot_parties_named <- all_slot_parties_named %>%
  left_join(study_map, by = "study") %>%
  select(election_study_id, everything(), -study)

# --- 3) Optionale breite Variante (für Merge mit df_all) ----
slot_names_wide <- all_slot_parties_named %>%
  mutate(var = paste0("party_like_", slot, "_name")) %>%
  select(election_study_id, var, party_name) %>%
  distinct() %>%
  pivot_wider(names_from = var, values_from = party_name)

# --- 4) Kontrolle ----
head(slot_names_wide)


# 1) Slot-zu-Name (breit): slot_a ... slot_i mit Parteinamen
slot_name_map <- all_slot_parties_named %>%
  select(election_study_id, slot, party_name) %>%
  distinct() %>%
  pivot_wider(
    names_from  = slot,
    values_from = party_name,
    names_prefix = "slot_"
  )

# 2) Helper: für ein Präfix *_name-Spalten anhängen
attach_party_names_for_prefix <- function(df, prefix, slot_map) {
  slots <- letters[1:9]  # a..i
  # RICHTIGE Richtung für rename: NEU = ALT
  rename_vec <- setNames(
    paste0("slot_", slots),                # ALT
    paste0(prefix, slots, "_name")         # NEU
  )
  slot_map_renamed <- slot_map %>% rename(!!!rename_vec)
  df %>% left_join(slot_map_renamed, by = "election_study_id")
}

# 3) Alle Präfixe anhängen  (inkl. party_votes_)
prefixes <- c("party_like_", "party_lr_", "party_pop_", "party_place_lr_", "party_votes_")

df_all <- reduce(
  prefixes,
  .init = df_all,
  .f = function(acc, pref) attach_party_names_for_prefix(acc, pref, slot_name_map)
)

# (Optional) Schnellcheck
df_all %>%
  select(election_study_id,
         party_like_a,  party_like_a_name,
         party_lr_a,    party_lr_a_name,
         party_votes_a, party_votes_a_name) %>%
  head()

# 4) *_name-Spalten direkt hinter ihre Basis-Spalte verschieben
slots <- letters[1:9]  # a..i
for (pref in prefixes) {
  for (s in slots) {
    base_col <- paste0(pref, s)
    name_col <- paste0(pref, s, "_name")
    if (base_col %in% names(df_all) && name_col %in% names(df_all)) {
      df_all <- df_all %>% relocate(all_of(name_col), .after = all_of(base_col))
    }
  }
}


#-------- ERGÄNZUNG PARTYFAMILY FOR PARTY_LIKE UND PARTY_PLACR_LR IN DF_ALL
to_chr <- function(x) as.character(x)

# Variablen, bei denen es NAME + *_family gibt
family_source_vars <- c(
  "close_party_party_id",
  "best_party_id",
  "vote_pres_current",
  "vote_prev_pres_1st",
  "vote_lh_current_list",
  "vote_prev_lh_list"
)
family_source_vars <- intersect(family_source_vars, names(df_all))

# Aus allen diesen Quellen eine gemeinsame Mapping-Tabelle bauen:
family_maps <- lapply(family_source_vars, function(v) {
  fam_col <- paste0(v, "_family")
  if (!fam_col %in% names(df_all)) return(NULL)

  df_all %>%
    select(election_study_id, !!sym(v), !!sym(fam_col)) %>%
    mutate(
      !!v      := to_chr(.data[[v]]),
      !!fam_col := to_chr(.data[[fam_col]])
    ) %>%
    rename(
      party_name = !!sym(v),
      family     = !!sym(fam_col)
    ) %>%
    filter(!is.na(party_name), party_name != "") %>%
    distinct(election_study_id, party_name, .keep_all = TRUE)
})

family_maps <- family_maps[!vapply(family_maps, is.null, logical(1))]

family_map_name <- bind_rows(family_maps) %>%
  distinct(election_study_id, party_name, .keep_all = TRUE)


to_chr <- function(x) as.character(x)

# Wir wollen für diese Präfixe Familien ergänzen
prefixes <- c("party_like_", "party_place_lr_")

# Slots a–i
slots <- letters[1:9]

for (pref in prefixes) {
  for (s in slots) {

    name_col <- paste0(pref, s, "_name")    # z.B. "party_like_a_name"
    fam_col  <- paste0(pref, s, "_family")  # z.B. "party_like_a_family"

    # Falls es die Namens-Spalte nicht gibt, nächsten Slot
    if (!name_col %in% names(df_all)) next

    df_all <- df_all %>%
      mutate(.join_name = to_chr(.data[[name_col]])) %>%
      # ggf. alte Läufe aufräumen
      select(-any_of(c(fam_col, "family", "party_name"))) %>%
      left_join(
        family_map_name,  # Spalten: election_study_id, party_name, family
        by = dplyr::join_by(election_study_id, .join_name == party_name)
      ) %>%
      rename(!!fam_col := family) %>%
      relocate(all_of(fam_col), .after = all_of(name_col)) %>%
      select(-.join_name, -any_of("party_name"))
  }
}


library(readr)

# Pfad-Basis
out_dir <- here::here("data", "processed", "cses5")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

## A) Best: RDS (genau so wieder laden)
saveRDS(df_all, file.path(out_dir, "df_all_clean_20251111.rds"))

#-----------------------------------------------------------

##  DISS_WORKING_DATA: ELECTION STUDIES IN
##- HUN_2018 // POL_2019 - STRONG POPULISTS GOVERNMENT
##- DEU_2021 // NLD_2021 - WEAK POPULISTS OPPOSITION
##- FRA_2017 // GRC_2019 - STRONG POPULISTS OPPOSITION

#-------------------------------------------------------------

# Basis-Pfad
out_dir <- here::here("data", "processed", "cses5")

# 1) Gefilterter Datensatz: nur ausgewählte Election Studies
DISS_DATA_CSES <- df_all %>%
  dplyr::filter(election_study_id %in% c(
    "POL_2019", "GRC_2019", # Populists in Governemnt confirmed and overturned
    "AUT_2017", "CZE_2017", # Strong populists in opposition who subsequently govern
    "DEU_2021", "NLD_2021",  # Relativ weak populist opposition who remain in opposition
    "GRC_2015"
  ))

# 2) Speicherung beider Datensätze als RDS
saveRDS(DISS_DATA_CSES, file.path(out_dir, "DISS_DATA_CSES_20251111.rds"))

# 3) Schnellcheck
DISS_DATA_CSES %>%
  dplyr::count(election_study_id)

suppressPackageStartupMessages(library(dplyr))

# Überblick aller in DISS_DATA_CSES enthaltenen Parteien pro election_study_id
party_overview <- DISS_DATA_CSES %>%
  group_by(election_study_id) %>%
  summarise(
    n_cases = n(),                                   # optional: Fälle in der Studie
    parties_list = paste(unique(close_party_party_id), collapse = ", ")
  ) %>%
  arrange(election_study_id)

# Tabelle anzeigen
party_overview

###############################################################################
## DISS_DATA_CSES: Erweiterung um zusätzliche Election Studies (ohne Überschreiben)
## - erstellt ausschließlich NEUE Objekte
## - speichert RDS unter NEUEM Dateinamen (falls Datei existiert: Suffix _v2, _v3, ...)
###############################################################################

suppressPackageStartupMessages({
  library(dplyr)
  library(stringr)
})

stopifnot(exists("df_all"))
stopifnot(exists("out_dir"))

# -------------------------
# 1) Studienliste (NEU)
# -------------------------
studies_diss_v2 <- c(
  "POL_2019", "GRC_2019",   # Populists in Government confirmed and overturned
  "AUT_2017", "CZE_2017",   # Strong populists in opposition who subsequently govern
  "DEU_2021", "NLD_2021",   # Relatively weak populist opposition who remain in opposition
  "FRA_2017", "ITA_2018",   # NEW
  "DEU_2017", "CHE_2019",   # NEW
  "CZE_2021", "GRC_2015"    # NEW
)

# -------------------------
# 2) Gefilterter Datensatz (NEU)
# -------------------------
DISS_DATA_CSES_v2 <- df_all %>%
  dplyr::filter(election_study_id %in% studies_diss_v2)

# -------------------------
# 3) Sanity Checks (NEU)
# -------------------------

# 3a) Count pro Study
study_counts_v2 <- DISS_DATA_CSES_v2 %>%
  count(election_study_id, name = "n_rows") %>%
  arrange(election_study_id)

print(study_counts_v2)

# 3b) Welche gewünschte Studien fehlen im Ergebnis?
missing_studies_v2 <- setdiff(studies_diss_v2, unique(DISS_DATA_CSES_v2$election_study_id))
if (length(missing_studies_v2) > 0) {
  message("⚠️ Fehlende Studies in DISS_DATA_CSES_v2: ", paste(missing_studies_v2, collapse = ", "))
} else {
  message("✅ Alle gewünschten Studies sind in DISS_DATA_CSES_v2 enthalten.")
}

# 3c) Party Overview pro Study (NA-sicher, NEU)
party_overview_v2 <- DISS_DATA_CSES_v2 %>%
  filter(!is.na(close_party_party_id)) %>%
  group_by(election_study_id) %>%
  summarise(
    n_cases = if ("respondent_id" %in% names(.)) n_distinct(respondent_id) else n(),
    n_parties = n_distinct(close_party_party_id),
    parties_list = paste(sort(unique(close_party_party_id)), collapse = ", "),
    .groups = "drop"
  ) %>%
  arrange(election_study_id)

print(party_overview_v2)

# -------------------------
# 4) Speichern & Weitergeben
# -------------------------

# Intermediäres RDS (Backup, historisch versioniert)
saveRDS(DISS_DATA_CSES_v2,
        file.path(out_dir, "DISS_DATA_CSES_20251111_v2.rds"))

# Eingabe für Abschnitt 01.02 — wird immer überschrieben
path_input <- here::here("data", "processed", "cses5", "CSES5_v3_input_20262301.rds")
saveRDS(DISS_DATA_CSES_v2, path_input)

# Kontrolle
stopifnot("GRC_2015" %in% unique(DISS_DATA_CSES_v2$election_study_id))
message("✅ Input-RDS gespeichert:\n", normalizePath(path_input, mustWork = FALSE))
cat("Enthaltene Studies:\n")
print(sort(unique(DISS_DATA_CSES_v2$election_study_id)))
# @ende

# 01.02  Befragungsdaten bereinigen ----
# @schritt 01.02
###############################################################################
## DISS_2026 — 01_prepare_cses5.R
## MASTER IMPORT & PREP PIPELINE (CSES5_v3_input_20262301)
## - lädt Input-RDS (data/processed/cses5/CSES5_v3_input_20262301.rds)
## - erzeugt _rev Variablen (ohne löschen)
## - Party-Likes: long + best-like + AP (party/family)
## - Soziodemographie recodes
## - Party-Mapping via Lexikon (tribble)
## - schreibt Outputs in neue Projektstruktur
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
})

# ============================================================
# 0) Pfade (Projektstruktur DISS_2026)
# ============================================================

PATH_CSES5_INPUT <- here("data", "processed", "cses5", "CSES5_v3_input_20262301.rds")

# abgeleitete Daten (RDS)
DIR_CSES5_DERIVED <- here("data", "processed", "cses5", "derived")

# Outputs
DIR_TAB <- here("outputs", "tables", "cses5")
DIR_LOG <- here("outputs", "logs", "cses5")

dir.create(DIR_CSES5_DERIVED, recursive = TRUE, showWarnings = FALSE)
dir.create(DIR_TAB, recursive = TRUE, showWarnings = FALSE)
dir.create(DIR_LOG, recursive = TRUE, showWarnings = FALSE)

# Output-Dateien (versioniert, aber in neuer Struktur)
PATH_CSES5_PREPARED      <- file.path(DIR_CSES5_DERIVED, "CSES5_20262301_prepared.rds")
PATH_LIKES_LONG          <- file.path(DIR_CSES5_DERIVED, "likes_long_20262301.rds")
PATH_LIKES_PERSON_PARTY  <- file.path(DIR_CSES5_DERIVED, "likes_person_party_20262301.rds")
PATH_MEAN_LIKE_BY_PARTY  <- file.path(DIR_CSES5_DERIVED, "mean_like_by_party_20262301.rds")

PATH_DESC_FAMILY_COUNTRY <- file.path(DIR_TAB, "desc_family_country_20262301.csv")
PATH_UNMAPPED_LIKES      <- file.path(DIR_LOG, "unmapped_party_likes_20262301.csv")
PATH_UNMAPPED_FAV        <- file.path(DIR_LOG, "unmapped_fav_party_20262301.csv")
PATH_UNMAPPED_CLOSE      <- file.path(DIR_LOG, "unmapped_close_party_20262301.csv")

# ============================================================
# 1) Datensatz laden (Input-RDS -> CSES5)
# ============================================================

if (!file.exists(PATH_CSES5_INPUT)) {
  stop(
    "❌ Input-RDS nicht gefunden:\n", PATH_CSES5_INPUT, "\n\n",
    "Erwartet wird:\n",
    "data/processed/cses5/CSES5_v3_input_20262301.rds\n\n",
    "Du bist im Projekt? Teste:\n",
    "  here::here()\n"
  )
}

CSES5 <- readRDS(PATH_CSES5_INPUT)

stopifnot(
  "election_study_id" %in% names(CSES5),
  "respondent_id" %in% names(CSES5)
)

cat("\n✅ Datensatz geladen: CSES5\n")
cat("Pfad:", PATH_CSES5_INPUT, "\n")
cat("Beobachtungen:", nrow(CSES5), "\nVariablen:", ncol(CSES5), "\n")
print(sort(unique(CSES5$election_study_id)))

# ============================================================
# 2) _rev Variablen erzeugen (ohne löschen)
# ============================================================

likert_1_4 <- c(
  "pol_interest","pol_media_follow","born_country","speak_lang","follow_customs",
  "corruption_widespread","satisfaction_democracy","gov_performance_overall"
)

likert_1_5 <- c(
  "internal_efficacy","comp_sellout","comp_important", "respect_institutions", "pol_no_care","pol_for_rich","pol_trustworthy",
  "pol_main_problem","strong_leader_rules","people_make_policy","minorities_adapt",
  "majority_over_minority","immig_good_econ","immig_harm_culture","immig_increase_crime",
  "lived_most_life","dominant_religion","feel_nationality","economy_state",
  "power_makes_difference","voting_makes_difference","gov_decrease_income_diff"
)

invert_1to4 <- function(x) ifelse(is.na(x), NA, 5 - x)
invert_1to5 <- function(x) ifelse(is.na(x), NA, 6 - x)

present_1_4 <- intersect(likert_1_4, names(CSES5))
present_1_5 <- intersect(likert_1_5, names(CSES5))

before_names <- names(CSES5)

if (length(present_1_4)) {
  CSES5 <- CSES5 %>%
    mutate(across(all_of(present_1_4), ~ invert_1to4(.), .names = "{.col}_rev"))
}
if (length(present_1_5)) {
  CSES5 <- CSES5 %>%
    mutate(across(all_of(present_1_5), ~ invert_1to5(.), .names = "{.col}_rev"))
}

added_rev <- setdiff(names(CSES5), before_names)
added_rev <- added_rev[grepl("_rev$", added_rev)]

cat("\n✅ Neu erzeugte invertierte Variablen (_rev):\n")
print(added_rev)

# ============================================================
# 3) Party name coding (Lexikon + Mapping)
# ============================================================

normalize_party_name <- function(x) {
  x %>%
    as.character() %>%
    str_replace_all("[–—−]", "-") %>%
    str_replace_all("\\s+", " ") %>%
    str_trim()
}

is_nonparty_response <- function(x) {
  x %in% c("Missing","Refused","Don't know","Other candidate/party (nfs)")
}

# ------------------------------------------------------------------
# PARTY-LEXIKON: HIER EINFÜGEN / PFLEGEN (genau hier ist die Stelle)
# ------------------------------------------------------------------
party_lexicon <- tribble(
  ~election_study_id, ~party_name_key, ~party_short, ~party_code,

  # ---------------- AUT_2017 ----------------
  "AUT_2017", "Die Grünen - Die Grüne Alternative", "GRUENE", "AUT_GRUENE",
  "AUT_2017", "Freie Liste Österreich / FPS Liste Dr. Karl Schnell (FLOE)", "FLOE", "AUT_FLOE",
  "AUT_2017", "Freiheitliche Partei Österreichs (FPÖ)", "FPOE", "AUT_FPOE",
  "AUT_2017", "Kommunistische Partei Österreichs und Plattform PLUS (KPÖ)", "KPOE", "AUT_KPOE",
  "AUT_2017", "Liste Peter Pilz (PILZ)", "PILZ", "AUT_PILZ",
  "AUT_2017", "Liste Sebastian Kurz - Die neue Volkspartei (ÖVP)", "OEVP", "AUT_OEVP",
  "AUT_2017", "NEOS - Das Neue Österreich", "NEOS", "AUT_NEOS",
  "AUT_2017", "Sozialdemokratische Partei Österreichs (SPÖ)", "SPOE", "AUT_SPOE",

  # ---------------- CHE_2019 ----------------
  "CHE_2019", "Christlich-soziale Partei (CsP/PCS) / Christian Social Party", "CSP", "CHE_CSP",
  "CHE_2019", "Christlichdemokratische Volkspartei (CVP/PDC) / Christian Democratic People's Party", "CVP", "CHE_CVP",
  "CHE_2019", "Die Liberalen (FDP/PLR) / The Liberals", "FDP", "CHE_FDP",
  "CHE_2019", "Eidgenössisch-Demokratische Union (EDU/UDF) / Federal Democratic Union", "EDU", "CHE_EDU",
  "CHE_2019", "Evangelische Volkspartei der Schweiz (EVP/PEP) / Evangelical People's Party", "EVP", "CHE_EVP",
  "CHE_2019", "Grüne Partei (GPS/PES) / Green Party", "GPS", "CHE_GPS",
  "CHE_2019", "Grünliberale Partei (GLP/PVL) / Green Liberal Party", "GLP", "CHE_GLP",
  "CHE_2019", "Lega dei Ticinesi (Lega) / Ticino League", "LEGA", "CHE_LEGA",
  "CHE_2019", "Mouvement Citoyens Genevois (MCG) / Geneva Citizens' Movement", "MCG", "CHE_MCG",
  "CHE_2019", "Partei der Arbeit der Schweiz (PdA/PST) / Swiss Party of Labor", "PDA", "CHE_PDA",
  "CHE_2019", "Schweizerische Volkspartei (SVP/UDC) / Swiss People's Party", "SVP", "CHE_SVP",
  "CHE_2019", "Sozialdemokratische Partei der Schweiz (SP/PS) / Social Democratic Party", "SP", "CHE_SP",

  # ---------------- CZE_2017 ----------------
  "CZE_2017", "Action of Dissatisfied Citizens (ANO 2011)", "ANO", "CZE17_ANO",
  "CZE_2017", "Christian & Democratic Union – Czechoslovak People's Party (KDU-ČSL)", "KDU-CSL", "CZE17_KDUCSL",
  "CZE_2017", "Civic Democratic Party (ODS)", "ODS", "CZE17_ODS",
  "CZE_2017", "Communist Party of Bohemia and Moravia (KSCM)", "KSCM", "CZE17_KSCM",
  "CZE_2017", "Czech Pirate Party (Pi)", "PIRATI", "CZE17_PIRATI",
  "CZE_2017", "Czech Social Democratic Party (CSSD)", "CSSD", "CZE17_CSSD",
  "CZE_2017", "Freedom and Direct Democracy (SPD)", "SPD", "CZE17_SPD",
  "CZE_2017", "Green Party (Strana zelených, SZ)", "SZ", "CZE17_SZ",
  "CZE_2017", "Mayors and Independents (STAN)", "STAN", "CZE17_STAN",
  "CZE_2017", "Party of Civic Rights (Strana práv občanů, SPO)", "SPO", "CZE17_SPO",
  "CZE_2017", "Party of Free Citizens (Svobodni)", "SVOBODNI", "CZE17_SVOBODNI",
  "CZE_2017", "Realists (Realisté)", "REALISTE", "CZE17_REALISTE",
  "CZE_2017", "Republican Party of Czechoslovakia (SPR-RSČ)", "SPR-RSC", "CZE17_SPRRSC",
  "CZE_2017", "TOP 09", "TOP09", "CZE17_TOP09",
  "CZE_2017", "Workers' Party of Social Justice (DSSS)", "DSSS", "CZE17_DSSS",

  # ---------------- CZE_2021 ----------------
  "CZE_2021", "Action of Dissatisfied Citizens (ANO 2011)", "ANO", "CZE21_ANO",
  "CZE_2021", "Christian and Democratic Union - Czechoslovak People's Party (KDU-CSL)", "KDU-CSL", "CZE21_KDUCSL",
  "CZE_2021", "Communist Party of Bohemia and Moravia (KSCM)", "KSCM", "CZE21_KSCM",
  "CZE_2021", "Czech Social Democratic Party (CSSD)", "CSSD", "CZE21_CSSD",
  "CZE_2021", "Free Block (Volny blok)", "VOLNY", "CZE21_VOLNY",
  "CZE_2021", "Freedom and Direct Democracy (SPD)", "SPD", "CZE21_SPD",
  "CZE_2021", "Green Party (Strana zelenych, SZ)", "SZ", "CZE21_SZ",
  "CZE_2021", "Mayors and Independents (STAN)", "STAN", "CZE21_STAN",
  "CZE_2021", "Oath (Prisaha, PSH)", "PRISAHA", "CZE21_PRISAHA",
  "CZE_2021", "Party of Free Citizens (Svobodni)", "SVOBODNI", "CZE21_SVOBODNI",
  "CZE_2021", "Pirates and Mayors (PirStan)", "PIRSTAN", "CZE21_PIRSTAN",
  "CZE_2021", "Together (SPOLU)", "SPOLU", "CZE21_SPOLU",
  "CZE_2021", "Tradition, Responsibility, Prosperity (TOP 09)", "TOP09", "CZE21_TOP09",
  "CZE_2021", "Tricolour Citizen's Movement (Trikolora-Svobodni-Soukromnici)", "TRIKOLORA", "CZE21_TRIKOLORA",

  # ---------------- DEU_2017 ----------------
  "DEU_2017", "Alliance 90 / The Greens (Bündnis 90 / Die Grünen)", "GRUENE", "DEU17_GRUENE",
  "DEU_2017", "Alternative for Germany (AfD)", "AFD", "DEU17_AFD",
  "DEU_2017", "Animal Protection Party (Tierschutzpartei)", "TIERSCHUTZ", "DEU17_TIERSCHUTZ",
  "DEU_2017", "Basic Income Alliance (Bündnis Grundeinkommen, BGE)", "BGE", "DEU17_BGE",
  "DEU_2017", "Christian Democratic Union / Christian Social Union (CDU/CSU)", "CDU", "DEU17_CDUCSU",
  "DEU_2017", "Christian Social Union in Bavaria (CSU)", "CSU", "DEU17_CSU",
  "DEU_2017", "Civil Movement for Solidarity (Bürgerrechtsbewegung Solidarität, BüSo)", "BUSO", "DEU17_BUSO",
  "DEU_2017", "Ecological Democratic Party (ÖDP)", "OEDP", "DEU17_OEDP",
  "DEU_2017", "Free Democratic Party (FDP)", "FDP", "DEU17_FDP",
  "DEU_2017", "Free Voters (Freie Wähler, FW)", "FW", "DEU17_FW",
  "DEU_2017", "National Democratic Party of Germany (NPD)", "NPD", "DEU17_NPD",
  "DEU_2017", "Party of Literal Exegesis (Partei Bibeltreuer Christen, PBC)", "PBC", "DEU17_PBC",
  "DEU_2017", "Pirate Party of Germany (Piratenpartei Deutschland)", "PIRATEN", "DEU17_PIRATEN",
  "DEU_2017", "Social Democratic Party of Germany (SPD)", "SPD", "DEU17_SPD",
  "DEU_2017", "The Left (Die Linke)", "LINKE", "DEU17_LINKE",
  "DEU_2017", "The Party (Die PARTEI)", "PARTEI", "DEU17_PARTEI",

  # ---------------- DEU_2021 ----------------
  "DEU_2021", "Alliance 90 / The Greens (Bündnis 90 / Die Grünen)", "GRUENE", "DEU21_GRUENE",
  "DEU_2021", "Alternative for Germany (AfD)", "AFD", "DEU21_AFD",
  "DEU_2021", "Animal Protection Party (Tierschutzpartei)", "TIERSCHUTZ", "DEU21_TIERSCHUTZ",
  "DEU_2021", "Basic Income Alliance (Bündnis Grundeinkommen, BGE)", "BGE", "DEU21_BGE",
  "DEU_2021", "Bavarian Party (Bayernpartei, BP)", "BP", "DEU21_BP",
  "DEU_2021", "Christian Democratic Union / Christian Social Union (CDU/CSU)", "CDU", "DEU21_CDUCSU",
  "DEU_2021", "Christian Social Union in Bavaria (CSU)", "CSU", "DEU21_CSU",
  "DEU_2021", "Democracy in Motion (DiB)", "DIB", "DEU21_DIB",
  "DEU_2021", "Ecological Democratic Party (ÖDP)", "OEDP", "DEU21_OEDP",
  "DEU_2021", "Free Democratic Party (FDP)", "FDP", "DEU21_FDP",
  "DEU_2021", "Free Voters (Freie Wähler, FW)", "FW", "DEU21_FW",
  "DEU_2021", "Grassroots Democratic Party of Germany (dieBasis)", "DIEBASIS", "DEU21_DIEBASIS",
  "DEU_2021", "Marxist-Leninist Party of Germany (MLPD)", "MLPD", "DEU21_MLPD",
  "DEU_2021", "National Democratic Party of Germany (NPD)", "NPD", "DEU21_NPD",
  "DEU_2021", "Pirate Party of Germany (Piratenpartei Deutschland)", "PIRATEN", "DEU21_PIRATEN",
  "DEU_2021", "Social Democratic Party of Germany (SPD)", "SPD", "DEU21_SPD",
  "DEU_2021", "South Schleswig Voters' Association (SSW)", "SSW", "DEU21_SSW",
  "DEU_2021", "Team Todenhöfer - The Justice Party", "TODENHOEFER", "DEU21_TODENHOEFER",
  "DEU_2021", "The Left (Die Linke)", "LINKE", "DEU21_LINKE",
  "DEU_2021", "The Party (Die PARTEI)", "PARTEI", "DEU21_PARTEI",
  "DEU_2021", "Volt Germany (Volt Deutschland)", "VOLT", "DEU21_VOLT",

  # ---------------- FRA_2017 ----------------
  "FRA_2017", "Democratic Movement (Mouvement Démocrate, MoDem)", "MODEM", "FRA_MODEM",
  "FRA_2017", "Europe Ecology - The Greens (Europe Écologie - Les Verts, EELV)", "EELV", "FRA_EELV",
  "FRA_2017", "France Arise (Debout la France, DLF)", "DLF", "FRA_DLF",
  "FRA_2017", "French Communist Party (Parti Communiste Français, PCF)", "PCF", "FRA_PCF",
  "FRA_2017", "Indomitable France (La France Insoumise, FI)", "LFI", "FRA_LFI",
  "FRA_2017", "National Front (Front National, FN)", "FN", "FRA_FN",
  "FRA_2017", "New Anticapitalist Party (Nouveau Parti Anticapitaliste, NPA)", "NPA", "FRA_NPA",
  "FRA_2017", "Socialist Party (Parti Socialiste, PS)", "PS", "FRA_PS",
  "FRA_2017", "The Republic Onwards! (La République En Marche!, LaREM)", "LAREM", "FRA_LAREM",
  "FRA_2017", "The Republicans (Les Républicains, LR)", "LR", "FRA_LR",
  "FRA_2017", "Workers' Struggle (Lutte Ouvrière, LO)", "LO", "FRA_LO",

  # ---------------- GRC_2015 ----------------
  "GRC_2015", "Coalition of the Radical Left (Syriza)", "SYRIZA", "GRC15_SYRIZA",
  "GRC_2015", "Communist Party of Greece (KKE)", "KKE", "GRC15_KKE",
  "GRC_2015", "Democratic Coalition (PASOK - DIMAR)", "PASOK-DIMAR", "GRC15_PASOK_DIMAR",
  "GRC_2015", "Front of the Greek Anticapitalist Left (ANTARSYA) - Workers Revolutionary Party (EEK)", "ANTARSYA-EEK", "GRC15_ANTARSYA_EEK",
  "GRC_2015", "Independent Greeks - National Patriotic Alliance (ANEL)", "ANEL", "GRC15_ANEL",
  "GRC_2015", "New Democracy (Nea Dimokratia, ND)", "ND", "GRC15_ND",
  "GRC_2015", "Popular Association - Golden Dawn (Chrysi Aygi, XA)", "XA", "GRC15_XA",
  "GRC_2015", "Popular Unity (Laiki Enotita, LAE)", "LAE", "GRC15_LAE",
  "GRC_2015", "Recreate Greece (Dimiourgia Xana, DX)", "DX", "GRC15_DX",
  "GRC_2015", "Society (Koinonia)", "KOINONIA", "GRC15_KOINONIA",
  "GRC_2015", "The River (To Potami)", "POTAMI", "GRC15_POTAMI",
  "GRC_2015", "Union of Centrists (Enosi Kentroon)", "EK", "GRC15_EK",
  "GRC_2015", "United Popular Front (EPAM)", "EPAM", "GRC15_EPAM",

  # ---------------- GRC_2019 ----------------
  "GRC_2019", "Coalition of the Radical Left (Syriza)", "SYRIZA", "GRC_SYRIZA",
  "GRC_2019", "Communist Party of Greece (KKE)", "KKE", "GRC_KKE",
  "GRC_2019", "Course of Freedom (Plefsi Eleftherias)", "PLEFSI", "GRC_PLEFSI",
  "GRC_2019", "European Realistic Disobedience Front (MeRA25)", "MERA25", "GRC_MERA25",
  "GRC_2019", "Free Homeland (Eleftheri Patrida)", "ELEFTHERI", "GRC_ELEFTHERI",
  "GRC_2019", "Front of the Greek Anticapitalist Left (ANTARSYA)", "ANTARSYA", "GRC_ANTARSYA",
  "GRC_2019", "Greek Solution (Elliniki Lisi)", "ELLINIKI", "GRC_ELLINIKI",
  "GRC_2019", "Movement for Change (Kinima Allagis, KINAL)", "KINAL", "GRC_KINAL",
  "GRC_2019", "New Democracy (Nea Dimokratia, ND)", "ND", "GRC_ND",
  "GRC_2019", "New Right (Nea Dexia)", "NEADEXIA", "GRC_NEADEXIA",
  "GRC_2019", "Popular Association - Golden Dawn (Chrysi Aygi, XA)", "XA", "GRC_XA",
  "GRC_2019", "Recreate Greece (Dimiourgia Xana!)", "DX", "GRC_DX",
  "GRC_2019", "United Popular Front (Eniaio Pallaiko Metopo, EPAM)", "EPAM", "GRC_EPAM",

  # ---------------- ITA_2018 ----------------
  "ITA_2018", "Brothers of Italy (Fratelli d'Italia, FdI)", "FDI", "ITA_FDI",
  "ITA_2018", "CasaPound Italy (CasaPound Italia, CPI)", "CPI", "ITA_CPI",
  "ITA_2018", "Communist Party (Partito Comunista, PC)", "PC", "ITA_PC",
  "ITA_2018", "Democratic Party (Partito Democratico, PD)", "PD", "ITA_PD",
  "ITA_2018", "Five Star Movement (Movimento 5 Stelle, M5S)", "M5S", "ITA_M5S",
  "ITA_2018", "For a Revolutionary Left (Per una Sinistra Rivoluzionaria, PuSR)", "PUSR", "ITA_PUSR",
  "ITA_2018", "Forza Italia (FI)", "FI", "ITA_FI",
  "ITA_2018", "Free and Equal (Liberi e Uguali, LeU)", "LEU", "ITA_LEU",
  "ITA_2018", "League (Lega, LN)", "LN", "ITA_LN",
  "ITA_2018", "More Europe (+Europa, +E)", "EUROPA", "ITA_EUROPA",
  "ITA_2018", "Popular Civic List (Civica Popolare, CP)", "CP", "ITA_CP",
  "ITA_2018", "Power to the People (Potere al Popolo, PaP)", "PAP", "ITA_PAP",
  "ITA_2018", "The People of Family (Il Popolo della Famiglia, PdF)", "PDF", "ITA_PDF",
  "ITA_2018", "Together List (Insieme)", "INSIEME", "ITA_INSIEME",
  "ITA_2018", "Us with Italy - Christian Democratic Union (Noi con l'Italia - UdC)", "UDC", "ITA_UDC",

  # ---------------- NLD_2021 ----------------
  "NLD_2021", "50Plus (50+)", "50PLUS", "NLD_50PLUS",
  "NLD_2021", "Christian Democratic Appeal (CDA)", "CDA", "NLD_CDA",
  "NLD_2021", "Christian Union (CU)", "CU", "NLD_CU",
  "NLD_2021", "Code Orange (Code Oranje, CO)", "CO", "NLD_CO",
  "NLD_2021", "Correct Answer 2021 (JA21)", "JA21", "NLD_JA21",
  "NLD_2021", "Democrats 66 (D66)", "D66", "NLD_D66",
  "NLD_2021", "Farmer-Citizen Movement (BoerBurgerBeweging, BBB)", "BBB", "NLD_BBB",
  "NLD_2021", "Forum for Democracy (FvD)", "FVD", "NLD_FVD",
  "NLD_2021", "Green Left (GL)", "GL", "NLD_GL",
  "NLD_2021", "Labour Party (PvdA)", "PVDA", "NLD_PVDA",
  "NLD_2021", "Libertarian Party (Libertaire Partij, LP)", "LP", "NLD_LP",
  "NLD_2021", "Netherlands Better (NLBeter)", "NLBETER", "NLD_NLBETER",
  "NLD_2021", "NIDA", "NIDA", "NLD_NIDA",
  "NLD_2021", "Party for Freedom (PVV)", "PVV", "NLD_PVV",
  "NLD_2021", "Party for the Animals (PvdD)", "PVDD", "NLD_PVDD",
  "NLD_2021", "People's Party for Freedom and Democracy (VVD)", "VVD", "NLD_VVD",
  "NLD_2021", "Pirate Party (PPNL)", "PPNL", "NLD_PPNL",
  "NLD_2021", "Political Movement Think (DENK)", "DENK", "NLD_DENK",
  "NLD_2021", "Reformed Political Party (SGP)", "SGP", "NLD_SGP",
  "NLD_2021", "Socialist Party (SP)", "SP", "NLD_SP",
  "NLD_2021", "Splinter", "SPLINTER", "NLD_SPLINTER",
  "NLD_2021", "Together (BIJ1)", "BIJ1", "NLD_BIJ1",
  "NLD_2021", "Volt Netherlands (Volt)", "VOLT", "NLD_VOLT",

  # ---------------- POL_2019 ----------------
  "POL_2019", "Civic Coalition (Koalicja Obywatelska, KO) - Civic Platform (Platforma Obywatelska, PO)", "KO_PO", "POL_KO_PO",
  "POL_2019", "Confederation Liberty and Independence (Konfederacja Wolność i Niepodległość, Konfederacja)", "KONFEDERACJA", "POL_KONFED",
  "POL_2019", "German Minority Electoral Committee (Komitet Wyborczy Mniejszość Niemiecka, MN)", "MN", "POL_MN",
  "POL_2019", "Kukiz'15 (K'15)", "K15", "POL_K15",
  "POL_2019", "Polish Coalition (Koalicja Polska, KP) - Polish People's Party (Polskie Stronnictwo Ludowe, PSL)", "KP_PSL", "POL_KP_PSL",
  "POL_2019", "The Left (Lewica) - Democratic Left Alliance (Sojusz Lewicy Demokratycznej, SLD)", "LEWICA_SLD", "POL_LEWICA_SLD",
  "POL_2019", "United Right (Zjednoczona Prawica, ZP) - Law and Justice (Prawo i Sprawiedliwość, PiS)", "PIS_ZP", "POL_PIS_ZP"

) %>%
  mutate(
    party_name_key = normalize_party_name(party_name_key),
    party_short    = normalize_party_name(party_short),
    party_code     = normalize_party_name(party_code)
  )

map_party <- function(study_id, party_name) {
  x <- normalize_party_name(party_name)
  if (is.na(x) || x == "" || is_nonparty_response(x)) return(c(NA_character_, NA_character_))
  hit <- party_lexicon %>%
    filter(election_study_id == study_id, party_name_key == x) %>%
    slice(1)
  if (nrow(hit) == 0) return(c(NA_character_, NA_character_))
  c(hit$party_short, hit$party_code)
}

party_short_code_vec <- function(study, party) {
  out <- map2(study, party, ~ map_party(.x, .y))
  tibble(
    party_short = map_chr(out, 1),
    party_code  = map_chr(out, 2)
  )
}

# ============================================================
# 4) PARTY_LIKES + PARTY_PREFERENCES (long + best-like)
# ============================================================

like_vars   <- intersect(paste0("party_like_", letters[1:9]), names(CSES5))
name_vars   <- intersect(paste0("party_like_", letters[1:9], "_name"), names(CSES5))
family_vars <- intersect(paste0("party_like_", letters[1:9], "_family"), names(CSES5))

stopifnot(length(like_vars) > 0, length(name_vars) > 0)

likes_rating_long <- CSES5 %>%
  select(respondent_id, election_study_id, all_of(like_vars)) %>%
  mutate(across(all_of(like_vars), as.character)) %>%
  pivot_longer(
    cols = all_of(like_vars),
    names_to = "slot",
    names_pattern = "^party_like_([a-i])$",
    values_to = "party_like"
  )

likes_name_long <- CSES5 %>%
  select(respondent_id, election_study_id, all_of(name_vars)) %>%
  mutate(across(all_of(name_vars), as.character)) %>%
  pivot_longer(
    cols = all_of(name_vars),
    names_to = "slot",
    names_pattern = "^party_like_([a-i])_name$",
    values_to = "party_like_name"
  )

likes_family_long <- if (length(family_vars) > 0) {
  CSES5 %>%
    select(respondent_id, election_study_id, all_of(family_vars)) %>%
    mutate(across(all_of(family_vars), as.character)) %>%
    pivot_longer(
      cols = all_of(family_vars),
      names_to = "slot",
      names_pattern = "^party_like_([a-i])_family$",
      values_to = "party_like_family"
    )
} else {
  tibble(respondent_id = character(0), election_study_id = character(0),
         slot = character(0), party_like_family = character(0))
}

likes_long <- likes_rating_long %>%
  left_join(likes_name_long, by = c("respondent_id","election_study_id","slot")) %>%
  left_join(likes_family_long, by = c("respondent_id","election_study_id","slot")) %>%
  mutate(
    party_like = suppressWarnings(as.numeric(party_like)),
    party_like_name = na_if(party_like_name, ""),
    party_like_family = na_if(party_like_family, "")
  ) %>%
  filter(!is.na(party_like), !is.na(party_like_name))

# Kontrolle: slots je Study
likes_long %>%
  count(election_study_id, slot) %>%
  arrange(election_study_id, slot) %>%
  print(n = 200)

likes_person_party <- likes_long %>%
  group_by(respondent_id, election_study_id, party_like_name, party_like_family) %>%
  summarise(party_like = max(party_like, na.rm = TRUE), .groups = "drop") %>%
  mutate(party_like_name_key = normalize_party_name(party_like_name))

mean_like_by_party <- likes_person_party %>%
  group_by(election_study_id, party_like_name) %>%
  summarise(mean_like = mean(party_like, na.rm = TRUE), .groups = "drop")

likes_person_party <- likes_person_party %>%
  left_join(mean_like_by_party, by = c("election_study_id","party_like_name")) %>%
  mutate(relative_like = party_like - mean_like,
         above_avg = relative_like > 0)

# Join close_party_party_id & best_party_id (falls vorhanden)
id_vars_possible <- intersect(c("close_party_party_id","best_party_id"), names(CSES5))
if (length(id_vars_possible) > 0) {
  likes_person_party <- likes_person_party %>%
    left_join(
      CSES5 %>% select(respondent_id, election_study_id, any_of(id_vars_possible)),
      by = c("respondent_id","election_study_id")
    )
}

best_like_per_person <- likes_person_party %>%
  group_by(election_study_id, respondent_id) %>%
  summarise(
    best_like_value = { v <- sort(party_like, decreasing = TRUE); if (length(v) >= 1) v[1] else NA_real_ },
    second_like_value = { v <- sort(party_like, decreasing = TRUE); if (length(v) >= 2) v[2] else NA_real_ },
    distance_best_second = ifelse(is.na(best_like_value) | is.na(second_like_value), NA_real_, best_like_value - second_like_value),
    n_above_avg_parties = sum(above_avg, na.rm = TRUE),

    best_liked_party = {
      max_parties <- party_like_name[party_like == best_like_value]
      cp <- if ("close_party_party_id" %in% names(cur_data())) close_party_party_id[1] else NA_character_
      bp <- if ("best_party_id" %in% names(cur_data())) best_party_id[1] else NA_character_

      if (length(max_parties) == 0) NA_character_
      else if (length(max_parties) == 1) max_parties[1]
      else if (!is.na(cp) && cp %in% max_parties) cp
      else if (!is.na(bp) && bp %in% max_parties) bp
      else NA_character_
    },

    best_liked_party_family = {
      if (is.na(best_liked_party[1])) NA_character_
      else {
        fams <- party_like_family[party_like_name == best_liked_party[1]]
        if (length(fams) >= 1) fams[1] else NA_character_
      }
    },
    .groups = "drop"
  )

# Merge best-like outputs into CSES5 (new columns only; remove if already there)
CSES5 <- CSES5 %>%
  select(-any_of(names(best_like_per_person)[!(names(best_like_per_person) %in% c("respondent_id","election_study_id"))])) %>%
  left_join(best_like_per_person, by = c("respondent_id","election_study_id"))

# Deskriptive Tabelle
desc_family_country <- likes_person_party %>%
  filter(!is.na(party_like_family), !is.na(party_like_name)) %>%
  group_by(election_study_id, party_like_family, party_like_name) %>%
  summarise(
    n_persons = n_distinct(respondent_id),
    n_above = sum(above_avg, na.rm = TRUE),
    n_not_above = sum(!above_avg & !is.na(above_avg)),
    share_above = n_above / n_persons,
    mean_like = mean(party_like, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(election_study_id, party_like_family, party_like_name)

write_csv(desc_family_country, PATH_DESC_FAMILY_COUNTRY)



# ============================================================
# 5) Sozio-Demographie (wie gehabt)
# ============================================================

to_chr <- function(x) as.character(x)

CSES5 <- CSES5 %>%
  mutate(
    gender = to_chr(gender),
    gender_female = case_when(gender == "Female" ~ 1L, gender == "Male" ~ 0L, TRUE ~ NA_integer_),
    gender_binary = factor(case_when(gender == "Female" ~ "Female", gender == "Male" ~ "Male", TRUE ~ NA_character_),
                           levels = c("Male","Female")),

    rural_urban = to_chr(rural_urban),
    rural_urban_recoded = factor(
      case_when(
        rural_urban == "Rural Area / Village" ~ "Rural",
        rural_urban == "Small or Middle-Sized Town" ~ "Town",
        rural_urban == "Suburbs of Large Town or City" ~ "Suburban",
        rural_urban == "Large Town or City" ~ "Large city",
        TRUE ~ NA_character_
      ),
      levels = c("Town","Rural","Suburban","Large city")
    ),

    employment_status = to_chr(employment_status),
    employment_status_recoded = factor(
      case_when(
        employment_status %in% c("Full-Time Employed (32+ hours)",
                                 "Part-Time Employed (15-32 hours)",
                                 "Employed - Less than 15 hours") ~ "Employed",
        employment_status == "Unemployed" ~ "Unemployed",
        employment_status == "Retired" ~ "Retired",
        employment_status == "Student / Vocational Training" ~ "Student",
        employment_status == "Housewife / Home Duties" ~ "Homemaker",
        employment_status %in% c("Civil / Military Service","Helping Family Member",
                                 "Other (Not in Labor Force)",
                                 "Temporary Job Leave (Maternity, Sick Leave, etc.)") ~ "Other",
        TRUE ~ NA_character_
      ),
      levels = c("Employed","Unemployed","Retired","Student","Homemaker","Other")
    ),

    education = to_chr(education),
    education_recoded = factor(
      case_when(
        education %in% c("Early Childhood Education (ISCED 0)","Primary Education (ISCED 1)","Lower Secondary (ISCED 2)") ~ "Low",
        education %in% c("Upper Secondary (ISCED 3)","Post-Secondary Non-Tertiary (ISCED 4)") ~ "Medium",
        education %in% c("Short-Cycle Tertiary (ISCED 5)","Bachelor or Equivalent (ISCED 6)",
                         "Master or Equivalent (ISCED 7)","Doctoral or Equivalent (ISCED 8)") ~ "High",
        TRUE ~ NA_character_
      ),
      levels = c("Medium","Low","High")
    ),

    age = suppressWarnings(as.numeric(age)),
    age_clean = case_when(
      is.na(age) ~ NA_real_,
      age >= 9990 ~ NA_real_,
      age > 100 ~ NA_real_,
      age < 16 ~ NA_real_,
      TRUE ~ age
    ),

    employment_sector = to_chr(employment_sector),
    employment_sector_recoded = factor(
      case_when(
        employment_sector == "Private Sector" ~ "Private",
        employment_sector == "Public Sector" ~ "Public",
        employment_sector == "Third Sector / Non-Profit" ~ "Third Sector",
        employment_sector == "Mixed" ~ "Mixed",
        TRUE ~ NA_character_
      ),
      levels = c("Private","Public","Third Sector","Mixed")
    ),

    urban_town = case_when(
      rural_urban_recoded == "Town" ~ 1L,
      rural_urban_recoded == "Rural" ~ 0L,
      rural_urban_recoded %in% c("Suburban","Large city") ~ 0L,
      TRUE ~ NA_integer_
    ),
    urban_city = case_when(
      rural_urban_recoded == "Large city" ~ 1L,
      rural_urban_recoded == "Rural" ~ 0L,
      rural_urban_recoded %in% c("Town","Suburban") ~ 0L,
      TRUE ~ NA_integer_
    ),

    unemployed = case_when(
      employment_status_recoded == "Unemployed" ~ 1L,
      employment_status_recoded %in% c("Employed","Retired","Student","Homemaker","Other") ~ 0L,
      TRUE ~ NA_integer_
    ),

    education_recodedLow = case_when(
      education_recoded == "Low" ~ 1L,
      education_recoded %in% c("Medium","High") ~ 0L,
      TRUE ~ NA_integer_
    ),
    education_recodedHigh = case_when(
      education_recoded == "High" ~ 1L,
      education_recoded %in% c("Medium","Low") ~ 0L,
      TRUE ~ NA_integer_
    ),

    left_right_clean = case_when(
      left_right_self >= 0 & left_right_self <= 10 ~ as.numeric(left_right_self),
      TRUE ~ NA_real_
    )
  )

# ============================================================
# 6) Party coding auf best_liked_party & close_party_party_id & likes
# ============================================================

tmp_fav   <- party_short_code_vec(CSES5$election_study_id, CSES5$best_liked_party)
tmp_close <- party_short_code_vec(CSES5$election_study_id, CSES5$close_party_party_id)

CSES5 <- CSES5 %>%
  mutate(
    fav_party_short_20262301   = tmp_fav$party_short,
    fav_party_code_20262301    = tmp_fav$party_code,
    close_party_short_20262301 = tmp_close$party_short,
    close_party_code_20262301  = tmp_close$party_code
  )

tmp_like <- party_short_code_vec(likes_person_party$election_study_id,
                                 likes_person_party$party_like_name)

likes_person_party <- likes_person_party %>%
  mutate(
    party_short_20262301 = tmp_like$party_short,
    party_code_20262301  = tmp_like$party_code
  )

# ============================================================
# 7) Affektive Polarisierung (neue Operationalisierung)
#    Partisanen-basiert: Ankerpunkt = close_party
# ============================================================

clean_party_short <- function(x) na_if(as.character(x), "")
clean_strength    <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  ifelse(is.finite(x) & x >= 1 & x <= 3, x, NA_real_)
}

likes_pp <- likes_person_party |>
  transmute(
    respondent_id     = as.character(respondent_id),
    election_study_id = as.character(election_study_id),
    party_short       = clean_party_short(party_short_20262301),
    party_like        = suppressWarnings(as.numeric(party_like))
  ) |>
  filter(!is.na(respondent_id), !is.na(election_study_id),
         !is.na(party_short), is.finite(party_like))

fav_party_pp <- CSES5 |>
  transmute(
    respondent_id              = as.character(respondent_id),
    election_study_id          = as.character(election_study_id),
    close_party_short_20262301 = clean_party_short(close_party_short_20262301),
    close_party_strength       = clean_strength(close_party_strength)
  ) |>
  filter(!is.na(close_party_short_20262301)) |>
  distinct(respondent_id, election_study_id, .keep_all = TRUE)

likes_with_fav <- likes_pp |>
  inner_join(fav_party_pp, by = c("respondent_id", "election_study_id")) |>
  mutate(is_fav = (party_short == close_party_short_20262301))

ap_close_df <- likes_with_fav |>
  group_by(election_study_id, respondent_id) |>
  summarise(
    close_party_strength      = first(close_party_strength),
    ap_close_n_parties_rated  = sum(!is.na(party_like)),
    ap_close_has_fav_rating   = any(is_fav, na.rm = TRUE),
    ap_close_fav_like = if (any(is_fav, na.rm = TRUE)) {
      max(party_like[is_fav], na.rm = TRUE)
    } else NA_real_,
    ap_close_mean_others_like = if (any(is_fav, na.rm = TRUE) && sum(!is_fav) >= 1) {
      mean(party_like[!is_fav], na.rm = TRUE)
    } else NA_real_,
    ap_close_udist = ifelse(
      is.na(ap_close_fav_like) | is.na(ap_close_mean_others_like),
      NA_real_,
      ap_close_fav_like - ap_close_mean_others_like
    ),
    ap_close_uvar = ifelse(
      ap_close_n_parties_rated >= 2,
      stats::sd(party_like, na.rm = TRUE),
      NA_real_
    ),
    ap_close_udist_strength = ifelse(
      is.na(ap_close_udist) | is.na(close_party_strength),
      NA_real_,
      ap_close_udist * close_party_strength
    ),
    .groups = "drop"
  )

ap_close_new_cols <- c(
  "ap_close_udist", "ap_close_uvar", "ap_close_udist_strength",
  "ap_close_fav_like", "ap_close_mean_others_like",
  "ap_close_n_parties_rated", "ap_close_has_fav_rating"
)

CSES5 <- CSES5 |>
  select(-any_of(ap_close_new_cols)) |>
  left_join(
    ap_close_df |> select(respondent_id, election_study_id, all_of(ap_close_new_cols)),
    by = c("respondent_id", "election_study_id")
  )

cat("\n✅ Neue AP-Variablen (close-party basiert):\n")
print(ap_close_new_cols)
ap_close_df |>
  summarise(
    N_partisans          = n(),
    share_has_fav_rating = mean(ap_close_has_fav_rating, na.rm = TRUE),
    mean_udist           = mean(ap_close_udist, na.rm = TRUE),
    sd_udist             = sd(ap_close_udist, na.rm = TRUE),
    mean_uvar            = mean(ap_close_uvar, na.rm = TRUE)
  ) |>
  print()

# ============================================================
# 8) QUALITY CHECKS: Unmapped parties
# ============================================================

unmapped_likes <- likes_person_party %>%
  filter(!is.na(party_like_name)) %>%
  mutate(party_like_name_key = normalize_party_name(party_like_name)) %>%
  filter(!is_nonparty_response(party_like_name_key)) %>%
  filter(is.na(party_code_20262301) | is.na(party_short_20262301)) %>%
  distinct(election_study_id, party_like_name) %>%
  arrange(election_study_id, party_like_name)

unmapped_fav <- CSES5 %>%
  filter(!is.na(best_liked_party)) %>%
  mutate(fav_party_key = normalize_party_name(best_liked_party)) %>%
  filter(!is_nonparty_response(fav_party_key)) %>%
  filter(is.na(fav_party_code_20262301) | is.na(fav_party_short_20262301)) %>%
  distinct(election_study_id, best_liked_party) %>%
  arrange(election_study_id, best_liked_party)

unmapped_close <- CSES5 %>%
  filter(!is.na(close_party_party_id)) %>%
  mutate(close_party_key = normalize_party_name(close_party_party_id)) %>%
  filter(!is_nonparty_response(close_party_key)) %>%
  filter(is.na(close_party_code_20262301) | is.na(close_party_short_20262301)) %>%
  distinct(election_study_id, close_party_party_id) %>%
  arrange(election_study_id, close_party_party_id)


# ============================================================
# 9) Save outputs
# ============================================================

saveRDS(CSES5, PATH_CSES5_PREPARED)
saveRDS(likes_person_party, PATH_LIKES_PERSON_PARTY)
saveRDS(likes_long, PATH_LIKES_LONG)
saveRDS(mean_like_by_party, PATH_MEAN_LIKE_BY_PARTY)

cat("\n Fertig. Prepared objects gespeichert:\n")
cat(" -", PATH_CSES5_PREPARED, "\n")
cat(" -", PATH_LIKES_LONG, "\n")
cat(" -", PATH_LIKES_PERSON_PARTY, "\n")
cat(" -", PATH_MEAN_LIKE_BY_PARTY, "\n\n")
cat("⚠️ Falls unmapped CSVs nicht leer sind: Party-Lexikon ergänzen.\n")
# @ende

})
