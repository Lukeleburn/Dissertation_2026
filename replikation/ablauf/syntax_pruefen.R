dateien <- list.files(
  c("skripte", "analysis", "data", "datenbezug", "ablauf", "RQ_Arbeitsdateien", "drucktabellen/quellen"),
  pattern = "\\.[Rr]$", recursive = TRUE, full.names = TRUE
)
for (datei in dateien) parse(file = datei, encoding = "UTF-8")
cat(length(dateien), "R-Dateien syntaktisch geprüft.\n")
