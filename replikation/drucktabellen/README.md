# Tabellen der Druckfassung

Nach den vorgelagerten Schritten der Archiv-Laufkopie erzeugt der folgende Befehl die Tabellen 1–18 und A.1–A.9.

```sh
python3 replikation.py schritt drucktabellen
```

In `outputs/drucktabellen/Drucktabellen.pdf` stehen die Tabellen mit Überschriften, Quellen, Anmerkungen und der Nummerierung des Buchs. Das Heft hat einen eigenen Seitenumbruch. Im Unterordner `csv/` liegt für jede Tabelle der an die Satzfunktion übergebene Datenrahmen. Die Zellen enthalten die im Buch verwendeten Rundungen und teilweise Auszeichnungen wie Fettdruck oder Kursivschrift. In `tabellensatz.json` stehen die vollständigen gesetzten Tabellenblöcke einschließlich mehrzeiliger Spaltenüberschriften.

Die drei Wahlergebnistabellen beruhen auf den ParlGov-Ausgaben und den im Analyseskript dokumentierten Ergänzungen. Die weiteren datenabhängigen Tabellen verwenden die Ergebnisse zu RQ1 und RQ2 sowie die soziodemografischen Profilverteilungen aus RQ3. Der Schritt für die [soziodemografischen Verteilungen](../skripte/ergaenzungen/soziodemografie/) liefert die Eingabe für A.8 unter `outputs/ergaenzungen/soziodemografie/profilwerte_gesamt.csv`. Die Tabellen 4, 5, 12, 17, 18 und A.9 enthalten redaktionell festgelegte Studienmerkmale, Itemzuordnungen, Modellbeschreibungen, Hypothesenbewertungen oder den vorgeschlagenen Itempool.

Die Tabellendefinitionen stehen nach Buchkapitel geordnet in `quellen/_*.qmd`. Die R-Hilfsdateien in diesem Ordner setzen die ländervergleichenden Tabellen. Das Paket benötigt die in `ablauf/R_paketversionen.tsv` aufgeführten R-Pakete, Quarto mit knitr sowie eine TeX-Installation mit XeLaTeX und TeX Gyre Pagella. Bei Bedarf lässt sich der Pfad zur ausführbaren Quarto-Datei über `QUARTO_PATH` angeben.
