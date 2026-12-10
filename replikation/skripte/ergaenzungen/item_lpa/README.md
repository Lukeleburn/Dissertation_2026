# Einzelitem-LPA im Vergleich mit den Konstruktprofilen

Dieser Schritt reproduziert für Österreich 2017, Griechenland 2019 und Deutschland 2021 die Modellauswahl sowie die sieben Abbildungen A.7–A.13 des Druckanhangs. Die Konstruktprofile stammen aus den drei Messmodellen der Hauptanalyse. Die Einzelitemmodelle werden mit `mclust` neu geschätzt. Fallkennungen, Antwortmatrizen und posteriore Wahrscheinlichkeiten werden ausschließlich lokal im temporären Verzeichnis verarbeitet. Die Ausgabe enthält Aggregatdaten und PDF-Grafiken.

## Berechnen

Nach der Skalentransformation und der Replikation von RQ2 kann der Schritt aus der vorbereiteten Laufkopie gestartet werden. Er liest den aufbereiteten CSES-Datensatz aus `data/processed/cses5/derived`, die rekonstruierten Messmodelle aus `referenz/lpa` und die ungewichteten Profilzusammenfassungen von RQ2 aus `outputs/tables/tidylpa_scaled_midpoint/plots`.

```sh
Rscript --vanilla skripte/ergaenzungen/item_lpa/erstellen.R . --stabilitaet
```

Alle Ergebnisse stehen unter `outputs/anhang/item_lpa`. Der Aufruf ohne `--stabilitaet` erzeugt das gesamte Modellraster und alle Druckabbildungen. Die Option ergänzt die Stabilitätsprüfung der vier deutschen Dreierlösungen mit je 20 Seed- und 50 Jitterstarts. `LPA_WORKERS` setzt die Zahl paralleler Prozesse für das Raster und die deutschen Initialisierungen (Vorgabe 4, unter Windows seriell). Die anschließende Stabilitätsprüfung läuft auf macOS seriell.

## Abbildungen aus den öffentlichen Aggregatdaten zeichnen

Für diesen kürzeren Weg reichen die Ergebnis-CSVs und die R-Pakete `ggplot2`, `tidyr`, `tidyselect`, `ggh4x` und `scales`. Vom Verzeichnis `replikation` aus lautet der Aufruf:

```sh
Rscript --vanilla skripte/ergaenzungen/item_lpa/erstellen.R --grafiken ../ergebnisse/anhang/item_lpa /pfad/zur/ausgabe
```

Im lokalen Paket liegen die gleichen Referenzdateien unter `referenz/ergebnisse/anhang/item_lpa`. Die Originalumgebung verwendete R 4.5.2 und `mclust` 6.1.2. Plattform und Paketversionen können sich auf Schätzungen nahe einer numerischen Grenze und auf die PDF-Darstellung auswirken.

## Daten und Rechenschritte

- `itemdaten.R` bringt die einzelnen Items auf −1 bis +1. Es prüft, dass die Fälle und die aus den Items gebildeten Konstruktmittel zu den Messmodellen der Hauptanalyse passen. `itemkuerzel.csv` ordnet die Variablen den Dimensionen und Achsenbeschriftungen zu.
- `modelle.R` schätzt je Land 1–5 Profile mit M1, M2, M3 und M6. Es prüft Konvergenz, die kleinste Eigenzahl der Kovarianzmatrizen (> 0,000001) und mindestens zwei Prozent der Fälle pro modal zugeordnetem Profil. Die Modellwahl folgt dem niedrigsten BIC unter den zulässigen Lösungen. Bei der Parameterzählung wird die `tidyLPA`-Konvention der Hauptanalyse für die Kovarianzen übernommen. In Österreich und Griechenland nutzt die hierarchische Standardinitialisierung alle Fälle. Für Deutschland werden alle 20 Modellspezifikationen über 100 Startwerte geprüft.
- `profilvergleich.R` berechnet die Profilmittel, Häufigkeiten und Übergänge. In Panel A ergeben sich die Mittel aus den Personen mit derselben modalen Konstruktprofilzuordnung. In Panel B sind die Itemmittel Modellparameter. Die Gruppenanteile und Übergänge beruhen auf ungewichteter modaler Zuordnung. `pct_main` bezeichnet den Anteil innerhalb des jeweiligen Konstruktprofils, `pct_item` den Anteil innerhalb des jeweiligen Einzelitemprofils.
- `grc_diagnose.R` zeichnet am Beispiel POPU4 den Varianzkollaps bei der griechischen Dreierlösung mit M2 nach. Die zusätzlichen Konsolenausgaben zeigen die Häufigkeiten der Antwortstufen, die modalen Fallzahlen im dritten Schritt sowie die Zahl verschiedener Konstruktwerte und die Varianzen im Konstruktmodell.
- `fitvergleich.R`, `profilplots.R` und `alluvial.R` zeichnen die Grafiken ausschließlich aus den aggregierten Ergebnissen. Die gemeinsame Gestaltung des Fitvergleichs liegt im Paket unter `ablauf/druckgrafiken`.

| Referenzdatei | Inhalt |
|---|---|
| `modellraster.csv` | Erster Standardstart in allen 60 Zellen |
| `deutschland_100_starts.csv` | 20 deutsche Zellen für jeden der 100 Seeds |
| `raster_nach_starts.csv` | Endgültiges Modellraster einschließlich Ausschlussgründen, Grundlage von A.7 |
| `finale_auswahl.csv` | BIC-beste Lösung und, soweit zulässig, gleiche Spezifikation wie in der Hauptanalyse |
| `auswahl_profilwerte.csv` | 381 Konstrukt- und Itemmittel für die Profilplots A.8, A.10 und A.12 |
| `zuordnungen.csv` | 47 Kreuztabellenzellen für die Alluvialdiagramme A.9, A.11 und A.13 |
| `grc_m2_standardstart.csv` | Vier Schritte der Diagnose für G3/M2 in Griechenland |
| `stabilitaet_G3_M*.csv` | Je 70 Stabilitätsstarts für die vier deutschen Dreierlösungen, einschließlich der Rückgabe erfolgloser Schätzungen |
