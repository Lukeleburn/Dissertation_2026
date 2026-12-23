# Daten zum Online-Anhang

Das [Verzeichnis nach S-Nummer](abbildungsdaten.tsv) führt von jedem Objekt im [Online-Anhang](../../online-anhang/Online-Anhang_Die-vielen-Gesichter-der-Demokratie.pdf) zu den verwendeten Spalten, Einheiten, Filtern und Skripten. Die lokalen Pfade beginnen im Arbeitsverzeichnis des Replikationslaufs. Die folgenden CSV-Dateien enthalten Daten auf der Ebene von Profilen, Antwortkategorien oder Modellen. Dezimalstellen sind durch einen Punkt getrennt.

## Politische Einstellungen, Parteibindung und Wahl

| Inhalt | Deutschland 2021 | Österreich 2017 | Griechenland 2019 |
|---|---|---|---|
| Antwortverteilungen der vier Einstellungsblöcke | [S7–S10](Einstellungen_DEU_2021.csv) | [S13–S16](Einstellungen_AUT_2017.csv) | [S19–S22](Einstellungen_GRC_2019.csv) |
| Durchschnittliche Parteibewertungen | [S11](Parteibewertungen_DEU_2021.csv) | [S17](Parteibewertungen_AUT_2017.csv) | [S23](Parteibewertungen_GRC_2019.csv) |
| Parteinähe, Stärke der Parteinähe, Wahlbeteiligung und Parteiwechsel | [S12](Parteibindung_und_Wahl_DEU_2021.csv) | [S18](Parteibindung_und_Wahl_AUT_2017.csv) | [S24](Parteibindung_und_Wahl_GRC_2019.csv) |

Für die **Swissplots** gibt `pct` den demografisch gewichteten Anteil einer Antwortkategorie unter den gültigen Antworten je Profil und Frage an. Die Spalte `n_gueltig` enthält das ungewichtete *n* neben dem Balken. `n_profil` gibt die Gesamtzahl der Personen im Profil an. Beide Fallzahlen wiederholen sich je Antwortkategorie und dürfen daher nicht summiert werden. Unbesetzte Antwortstufen haben den Anteil null. Die vollständige Skala steht in `item_facet`.

| Swissplots als PNG | Deutschland 2021 | Österreich 2017 | Griechenland 2019 |
|---|---|---|---|
| Politische Involviertheit | [S7](swissplots/S7.png) | [S13](swissplots/S13.png) | [S19](swissplots/S19.png) |
| Einstellungen zum politischen System | [S8](swissplots/S8.png) | [S14](swissplots/S14.png) | [S20](swissplots/S20.png) |
| Wirtschaft und Verteilung | [S9](swissplots/S9.png) | [S15](swissplots/S15.png) | [S21](swissplots/S21.png) |
| Zuwanderung und nationale Zugehörigkeit | [S10](swissplots/S10.png) | [S16](swissplots/S16.png) | [S22](swissplots/S22.png) |

[Swissplots neu zeichnen und prüfen](../../replikation/README.md#swissplots-im-online-anhang)

Bei den **Parteibewertungen** ist `mean` der profilbezogene Mittelwert auf der Skala von 0 bis 10. Die Spalte `assignment_method` unterscheidet zwei Berechnungen. Bei `hard` zählt eine Person mit ihrem demografischen Gewicht nur im wahrscheinlichsten Profil. Bei `posterior` wird dieses Gewicht mit der jeweiligen Profilwahrscheinlichkeit multipliziert. Die Zahl gültiger Bewertungen je Partei im Land ergibt sich aus der Summe von `n_unweighted` über die Profile für `hard`. Bei `posterior` kann jede Person zu mehreren Profilen beitragen. Die in den CSV-Dateien enthaltenen Intervallgrenzen werden in der deskriptiven Grafik nicht dargestellt.

[Deutschland S11](parteibewertungen/S11.png) · [Österreich S17](parteibewertungen/S17.png) · [Griechenland S23](parteibewertungen/S23.png) · [Anleitung und Prüfung](../../replikation/README.md#parteibewertungen-im-online-anhang)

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
