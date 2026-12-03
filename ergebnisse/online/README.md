# Daten zum Online-Anhang

Das [Verzeichnis nach S-Nummer](abbildungsdaten.tsv) führt von jedem Objekt im [Online-Anhang](../../online-anhang/Online-Anhang_Die-vielen-Gesichter-der-Demokratie.pdf) zu den verwendeten Spalten, Einheiten, Filtern und Skripten. Die lokalen Pfade beginnen im Arbeitsverzeichnis des Replikationslaufs. Die folgenden CSV-Dateien enthalten Daten auf der Ebene von Profilen, Antwortkategorien oder Modellen. Dezimalstellen sind durch einen Punkt getrennt.

## Politische Einstellungen, Parteibindung und Wahl

| Inhalt | Deutschland 2021 | Österreich 2017 | Griechenland 2019 |
|---|---|---|---|
| Antwortverteilungen der vier Einstellungsblöcke | [S7–S10](Einstellungen_DEU_2021.csv) | [S13–S16](Einstellungen_AUT_2017.csv) | [S19–S22](Einstellungen_GRC_2019.csv) |
| Durchschnittliche Parteibewertungen | [S11](Parteibewertungen_DEU_2021.csv) | [S17](Parteibewertungen_AUT_2017.csv) | [S23](Parteibewertungen_GRC_2019.csv) |
| Parteinähe, Stärke der Parteinähe, Wahlbeteiligung und Parteiwechsel | [S12](Parteibindung_und_Wahl_DEU_2021.csv) | [S18](Parteibindung_und_Wahl_AUT_2017.csv) | [S24](Parteibindung_und_Wahl_GRC_2019.csv) |

Bei den **Einstellungsbalken** gibt `pct` den demografisch gewichteten Anteil einer Antwortkategorie innerhalb des jeweiligen Profils und Items an. Die Kategorien ergeben zusammen 100 Prozent. Die ungewichteten Profilgrößen neben den Balken stehen in den Drucktabellen [14 für Deutschland](../drucktabellen/csv/tbl-lpa-posterior-deu.csv), [15 für Österreich](../drucktabellen/csv/tbl-lpa-posterior-aut.csv) und [13 für Griechenland](../drucktabellen/csv/tbl-lpa-posterior-grc.csv).

Bei den **Parteibewertungen** ist `mean` der profilbezogene Mittelwert auf der Skala von 0 bis 10. Das demografische Gewicht einer Person und ihre posteriore Wahrscheinlichkeit für das jeweilige Profil gehen gemeinsam in die Berechnung ein.

Bei den **Fließdiagrammen** enthält jede Länderdatei die vier Teilbilder untereinander. Die Spalte `variable` unterscheidet sie. `weighted_count` gibt die gewichtete Häufigkeit für die Kombination aus Profil und Antwort an. Wer den Anteil eines Profils an einer Antwortkategorie berechnen möchte, teilt diesen Wert durch die Summe derselben Kategorie über alle Profile. Bei der Stärke der Parteinähe stammen die Häufigkeiten aus der modalen Zuordnung. Für die drei anderen Teilbilder werden die posterioren Wahrscheinlichkeiten verwendet. Dort wiederholt sich die Zahl der beitragenden Befragten (`n_contributing`) je Antwortkategorie über die Profile hinweg.

## Modellvergleiche und Robustheitsprüfungen

| Objekte | Ergebnisdaten | Lesart |
|---|---|---|
| S25–S30 | [Parteikontraste](Parteimodelle_Kontraste.csv) und [Fallzahlen mit Referenzprofil](Parteimodelle_Fallzahlen.csv) | `difference` ist der geschätzte Unterschied zum Referenzprofil. Ein Wert von 0,10 entspricht zehn Prozentpunkten. Die Spalten `conf_low_50` bis `conf_high_95` enthalten die jeweiligen Grenzen der 50- und 95-Prozent-Intervalle. |
| S31–S54 | [Hauptmodelle und modale Robustheitsprüfung](../../replikation/referenz/ergebnisse/alle_schaetzungen.csv) | `main` und `modal` stehen für die beiden Schätzungen. `unit` gibt für jede Zeile Prozent, Prozentpunkte oder AP-Skalenpunkte an. Die Spalten mit den Endungen `_lo` und `_hi` enthalten die Grenzen der 95-Prozent-Intervalle. |
| S55 | [Fallzahlen bei zusätzlicher Einkommensangabe](AP_Einkommen_Fallzahlen.csv) | `n_baseline` zählt die Fälle im Hauptmodell, `n` die Fälle mit vollständiger Einkommensangabe. `lost` und `loss_pct` geben den Verlust in Personen und in Prozent an. |
| S56–S58 | [Affektive Polarisierung mit zusätzlicher Einkommenskontrolle](AP_Einkommen_Schaetzungen.csv) | `profile_to_ap` gibt den Niveauunterschied zum Referenzprofil in AP-Skalenpunkten an. Bei `ap_to_profile` ist `estimate` die Änderung der Profilwahrscheinlichkeit in Prozentpunkten bei einer um eine Standardabweichung höheren Polarisierung. |

In den Einkommensanalysen bezeichnet `S1` das Hauptmodell. `S2` verwendet dieselbe Spezifikation unter den Personen mit gültiger Einkommensangabe. `S3` ergänzt für dieselben Personen das Haushaltseinkommen als Kontrollvariable.

## Profilwahrscheinlichkeiten und Profilräume

S1–S6 verwenden die Wahrscheinlichkeiten und Indikatorwerte einzelner Personen. Die zugehörigen Eingaben lassen sich aus den lokal bezogenen CSES-Daten rekonstruieren. In der [Dokumentation der Messmodelle](../../replikation/modelle/README.md) stehen die Startwerte und der Weg zur Prüfung der wiederhergestellten Lösungen. Die fertigen Abbildungen sind im [Online-Anhang](../../online-anhang/Online-Anhang_Die-vielen-Gesichter-der-Demokratie.pdf) einsehbar.
