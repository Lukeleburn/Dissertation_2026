# Archivierte LPA-Messmodelle

Die drei Dateien `messparameter_*.rds` enthalten die ungerundeten Messparameter der in der Dissertation verwendeten Lösungen. Mit `readRDS()` lassen sich die Mittelwerte, Kovarianzmatrizen, Mischungsanteile, Indikatornamen und Profilbezeichnungen einsehen. Die Dateien enthalten ausschließlich Angaben zum Modell und zu den Profilen. Fallbezogene Messwerte, Kennungen, Klassifikationen und posteriore Wahrscheinlichkeiten entstehen erst in der lokalen Laufkopie aus den selbst bezogenen CSES-Daten.

| Wahlstudie | Vollständige Fälle | Profile | Ausgewählter Lauf von 100 | Seed |
|---|---:|---:|---:|---:|
| Österreich 2017 | 1.047 | 4 | 1 | 20262301 |
| Deutschland 2021 | 2.748 | 3 | 76 | 20262376 |
| Griechenland 2019 | 1.108 | 3 | 1 | 20262301 |

Der Schritt `lpa-rekonstruieren` verwendet dieselben aufbereiteten Fälle in derselben Reihenfolge und dieselbe Schätzfunktion wie die Auswertung der 100 Starts im Abschnitt `01.13`. Er wiederholt je Land den ausgewählten Start aus [der dokumentierten Auswahl](../referenz/lpa/lpa_multi_init_summary_all.csv). Dadurch stehen die im ursprünglichen Fit gespeicherten posterioren Wahrscheinlichkeiten zur Verfügung. Ein zusätzlicher E-Schritt allein mit den finalen Modellparametern würde in Deutschland bei drei Personen zu einer anderen modalen Zuordnung führen.

Der Schritt prüft den vollständigen Fit und das vollständige Messmodell-Bundle jedes Landes gegen die SHA-256-Prüfwerte in [referenzwerte.tsv](referenzwerte.tsv). Für diesen Vergleich sind die beiden Dateiverweise der ursprünglichen Bundles relativ zur Laufkopie angegeben. Die Hashes beziehen sich auf das R-Objekt (`digest` mit `serializeVersion = 2L`). Eine abweichende Rekonstruktion führt zu einer Fehlermeldung. Die lokal geprüfte Umgebung verwendet R 4.5.2 auf macOS mit Apple Silicon, tidyLPA 2.0.2 und mclust 6.1.2. Die weiteren Versionen stehen im [Paketverzeichnis](../ablauf/R_paketversionen.tsv).

In der Laufkopie entstehen die vollständigen Fits und Bundles unter `referenz/lpa/`. Im Archivmodus gelangen die Bundles auch in das Eingabeverzeichnis der RQ3-Analysen. Der Neuschätzungsmodus nutzt die rekonstruierten Referenzen für den Vergleich mit einer erneuten Modellauswahl aus 100 Starts je Land.
