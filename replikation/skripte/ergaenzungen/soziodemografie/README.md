# Soziodemografische Zusammensetzung der Demokratieprofile

Die Tabelle beschreibt die Personen der konstruktbasierten Profilanalyse in Österreich 2017, Griechenland 2019 und Deutschland 2021. Sie verwendet die Zuordnung zum jeweils wahrscheinlichsten Profil im archivierten Ländermodell. Für jedes Merkmal zählen die Fälle mit gültiger Angabe und positivem, endlichem Demografiegewicht (`weight_polity_DEMOGRAPHIC`). Die Gesamtzahl im Tabellenkopf umfasst alle zugeordneten Personen.

## Berechnen

In der Wurzel einer vorbereiteten Archiv-Arbeitskopie ausführen. Die benötigten Schritte in der öffentlichen Fassung sind `01.01`, `01.02`, `01.05`, `lpa-rekonstruieren`, `lpa-archiv` und `rq3-01`. Nach einem vollständigen Archivlauf liegen alle Eingaben bereits vor. Die lokalen Referenzbundles im Ordner `referenz/lpa/` enthalten dann die ursprünglichen modalen Zuordnungen; `rq3-01` liefert die aufbereiteten soziodemografischen Variablen.

```sh
Rscript --vanilla skripte/ergaenzungen/soziodemografie/tabelle.R
```

Das Skript schreibt in `outputs/ergaenzungen/soziodemografie/`:

- `profilwerte_gesamt.csv` enthält pro Wahlstudie, Profil und Merkmalskategorie die aggregierten Ergebnisse einschließlich gültiger Fallzahl und Gewichtssumme.
- `tabelle.md` zeigt die gerundeten Zellen und die Namen zu den Profilkürzeln. Die Länderblöcke lassen sich direkt im Browser bzw. mit einer Markdown-Vorschau lesen.

Bei kategorialen Merkmalen steht die beobachtete Anzahl vor der Klammer und der demografisch gewichtete Anteil innerhalb des Profils in der Klammer. Für das Alter in Jahren und die Einkommensposition auf der Skala von 0 bis 1 werden gewichteter Mittelwert und gewichteter Median ausgegeben. Der gewichtete Median ist der kleinste beobachtete Wert, bei dem das kumulierte Gewicht mindestens die Hälfte der gültigen Gewichtssumme erreicht. In Österreich wurde Arbeitslosigkeit 2017 nicht gesondert erfasst.
