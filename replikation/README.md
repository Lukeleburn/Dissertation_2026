# Analysen replizieren

Der **Archivlauf** reproduziert die Analysen aus den Rohdaten. Der Gesamtvergleich vom 3. Dezember 2026 dokumentiert Version 1.0. Die später ergänzten Anhangsanalysen und überarbeiteten Druckgrafiken sind unten mit Datum aufgeführt. Die Tabellen und ausgewählten Ergebnisdaten lassen sich auch direkt einsehen. [Materialübersicht](../README.md) · [Ergebnisdateien](../ergebnisse/README.md)

## Sieben Druckgrafiken vom 11. Dezember 2026

Der folgende Aufruf zeichnet ausschließlich die sieben überarbeiteten Abbildungen und prüft sie gemeinsam. Im Paketordner ausführen und den Beispielpfad durch den Speicherort der **Manifesto-Originaldatei 2025a** ersetzen. Liegt sie bereits unter `data/raw/CMP/MPDataset_MPDS2025a.csv` oder gibt es in der Arbeitskopie schon `data/processed/marpor/marpor_merged.rds`, kann `--manifesto` entfallen.

```sh
python3 -m pip install -r ablauf/requirements.txt
python3 replikation.py druckgrafiken --ziel ../Druckgrafiken_2026-12-11 --manifesto /pfad/zu/MPDataset_MPDS2025a.csv
```

Der Aufruf benötigt weder das Manuskript noch die CSES-Befragungsdaten. Im Zielordner liegen die sechs PDFs und die PNG-Datei unter `figures/manuscript/freigegeben/`. Die Datei `pruefbericht.tsv` im Zielordner nennt das Vergleichsergebnis für jede Abbildung.

| Abbildungen | Daten im separaten Grafiklauf | Herkunft im regulären Archivlauf |
|---|---|---|
| 6, 8, 10 · Links-Rechts-Positionen der Parteien in Österreich, Griechenland und Deutschland | Manifesto 2025a. Für jede Wahl werden die RILE-Werte der Parteien aus den Programmdaten gezeichnet. | `kontext-08` verwendet die aufbereiteten Manifesto-Daten. |
| 18 · Profilmittelwerte im Ländervergleich | Zehn aggregierte Profilzeilen aus den drei Ländertabellen. [Profilmittelwerte](referenz/ergebnisse/abb18_profilmittelwerte.tsv) | `kontext-01` zeichnet aus den Profilmittelwerten, die Schritt `01.16` erzeugt. |
| 22, 26, 30 · Affektive Polarisierung in Deutschland, Österreich und Griechenland | 51 aggregierte Punktschätzer mit 50- und 95-Prozent-Intervallen, Fallzahlen und Referenzprofilen. [AP-Schätzwerte](ablauf/druckgrafiken/ap_schaetzwerte.csv) | `rq3-druck-ap` liest die Schätzer und Diagnostik beider Modellrichtungen aus den von `rq3-13` erzeugten Dateien. |

In einer vorbereiteten Archiv-Arbeitskopie lassen sich diese regulären Schritte mit `python3 replikation.py schritt kontext-08`, `python3 replikation.py schritt kontext-01` oder `python3 replikation.py schritt rq3-druck-ap` einzeln ausführen, sobald die jeweiligen Eingaben vorliegen.

**System und Schriften.** Der Grafiklauf benötigt Python mit den Paketversionen aus `ablauf/requirements.txt` sowie R mit den dokumentierten Grafikpaketen, darunter tidyverse, cowplot, scales und ragg. Die RILE-Referenz wurde unter macOS mit Quartz und Helvetica erzeugt. Auf anderen Systemen verwendet der Code das PDF-Gerät von R mit Helvetica. Die AP-Referenz verwendet Arial in Regular, Bold und Italic. Einen lokalen TTF-Ordner kann man mit `--schriftordner` angeben. Ohne Arial kann der AP-Erzeuger eine installierte Liberation Sans verwenden. Andere Schriftdateien oder Grafikgeräte können zu abweichenden Buchstabenformen und Bildpunkten führen. [R-Paketversionen](ablauf/R_paketversionen.tsv) · [Python-Paketversionen](ablauf/requirements.txt)

**Ergebnis der Prüfung.** Der verlinkte Bericht dokumentiert die sieben Ausgaben der regulären Analyseschritte. Der separate Grafiklauf mit den mitgelieferten Profil- und AP-Werten bestand dieselben sieben Vergleiche. Bei den sechs PDF-Grafiken stimmen Zeichenbefehle, Text, Seitengröße und sämtliche Bildpunkte bei 144 dpi mit der jeweiligen Abbildung in der aktuellen Druckfassung überein. Das PNG für Abbildung 18 ist zudem bytegleich mit der Quelldatei. Alle 4.800 × 2.430 Bildpunkte entsprechen dem Bild im Buch. Die Prüfung umfasst diese sieben Abbildungen. Der Bericht vom 3. Dezember dokumentiert den damaligen Gesamtbuchsatz separat. [Prüflauf vom 11. Dezember](referenz/ergebnisse/druckgrafiken_prueflauf_2026-12-11.tsv) · [Referenzwerte der Druckfassung](referenz/ergebnisse/druckgrafiken_2026-12-11.tsv)

## Ergänzungen zum Druckanhang vom 10. Dezember 2026

Im Archivlauf berechnet der RQ2-Schritt `rq2-item-lpa` für alle drei Länder die Einzelitemmodelle und vergleicht sie mit den Konstruktprofilen aus Kapitel 8. Der RQ3-Schritt `rq3-profilverteilung` erstellt Tabelle A.8 mit der soziodemografischen Zusammensetzung dieser Profile. Beide Schritte sind Teil des Gesamtlaufs. In einer bereits vorbereiteten Archiv-Laufkopie mit den Ergebnissen der vorgelagerten Analysen können sie auch einzeln ausgeführt werden.

```sh
python3 replikation.py schritt rq2-item-lpa
python3 replikation.py schritt rq3-profilverteilung
python3 replikation.py schritt drucktabellen
```

Die Einzelschritte und ihre Eingaben sind bei den [Skripten zum Modellvergleich](skripte/ergaenzungen/item_lpa/) und zur [soziodemografischen Verteilung](skripte/ergaenzungen/soziodemografie/) dokumentiert. Die Prüfberichte mit Datum vom 3. Dezember beziehen sich auf Version 1.0.

## Umgebung einrichten

Geprüft wurde unter macOS auf Apple Silicon mit R 4.5.2, Accelerate-BLAS und Python 3.12.16. Paketversionen, numerische Bibliotheken und Schriften können sich auf Schätzung und Grafikausgabe auswirken. Die beiden Sprachumgebungen sollten während eines Laufs gleich bleiben. Der Tabellensatz benötigt Quarto mit knitr, XeLaTeX und TeX Gyre Pagella. Für die Druckgrafiken werden außerdem Ghostscript und `pdfcrop` benötigt. [R-Pakete und Versionen](ablauf/R_paketversionen.tsv) · [Python-Pakete und Versionen](ablauf/requirements.txt)

Wer eine neue R-Bibliothek einrichtet, kann die dokumentierten Paketversionen mit `pak` gemeinsam anfordern. Den folgenden R-Code im Ordner `replikation/` in der für den Lauf vorgesehenen R-Bibliothek ausführen. Für Pakete aus dem CRAN-Archiv kann ein Compiler erforderlich sein. [Installationssyntax von pak](https://pak.r-lib.org/reference/pak_package_sources.html)

```r
install.packages("pak", repos = "https://cloud.r-project.org")
stand <- read.delim("ablauf/R_paketversionen.tsv")
basis <- rownames(installed.packages(priority = "base"))
cran <- subset(stand, !paket %in% c(basis, "vdemdata"))
pak::pkg_install(paste0(cran$paket, "@", cran$version))
```

Der Datenbezug für V-Dem 16.0 ist gesondert dokumentiert. [Datengrundlagen](datenbezug/README.md)

Für den vollständigen Archivlauf wird einmalig die CSV-Datei von Manifesto 2025a benötigt. Nach der Anmeldung beim Manifesto Project die Originaldatei unter `data/raw/CMP/MPDataset_MPDS2025a.csv` in der **neu angelegten Arbeitskopie** ablegen. Die übrigen Eingaben sind bereits enthalten oder lassen sich mit dem Bezugsprogramm laden. [Bezugsquellen und Dateinamen](datenbezug/README.md)

Die folgenden Befehle beginnen im Ordner `replikation/`. Eine aktivierte Python-Umgebung sollte auch für den von R aufgerufenen Befehl `python3` gelten.

```sh
python3 -m pip install -r ablauf/requirements.txt
python3 replikation.py pruefen
python3 replikation.py plan archiv
python3 replikation.py arbeitskopie archiv ../../Lauf_Archiv
cd ../../Lauf_Archiv
# Hier die Manifesto-CSV wie oben beschrieben bereitstellen.
python3 datenbezug/beziehen.py
python3 datenbezug/beziehen.py --pruefen
python3 replikation.py gesamt
```

Der erste Prüfbefehl kontrolliert die ausgelieferten Dateien, die Skriptsyntax und den Ablaufplan. Die Arbeitskopie verlangt einen neuen Zielordner und hält Eingabedaten und Ergebnisse getrennt von den ausgelieferten Dateien. Die Bezugsanleitung nennt für jede externe Quelle die Version, den erwarteten Dateipfad, die Prüfsumme und gegebenenfalls erforderliche manuelle Schritte. Der Gesamtlauf kontrolliert seine Eingaben vor der ersten Rechnung. [Datenbezug](datenbezug/README.md)

## Die sechs R-Skripte

| Schritt | Inhalt |
|---|---|
| [01 Datenbereinigung](skripte/01_Datenbereinigung.R) | CSES-Modul 5 importieren, Parteicodes verbinden und Befragungsvariablen bereinigen. |
| [02 Operationalisierung](skripte/02_Skalentransformation_und_Operationalisierung.R) | Demokratieindizes um die Skalenmitte transformieren und alternative Faktorwerte berechnen. |
| [03 Demokratiedimensionen · RQ1](skripte/03_RQ1_Demokratiedimensionen.R) | Reliabilität, Faktorenstruktur, Verteilungen und alternative Operationalisierungen prüfen. |
| [04 Demokratieprofile · RQ2](skripte/04_RQ2_Demokratieprofile.R) | Modelle vergleichen, die ausgewählten Länderprofile wiederherstellen und ihre Stabilität untersuchen. |
| [05 Profile und externe Variablen · RQ3](skripte/05_RQ3_Profile_und_externe_Variablen.R) | Soziodemografie, Einstellungen, Parteivariablen und affektive Polarisierung modellieren. Die Robustheitsprüfungen umfassen die modale Zuordnung und die zusätzliche Einkommenskontrolle. |
| [06 Kontextanalysen und Abbildungen](skripte/06_Kontextanalysen_und_Abbildungen.R) | Abbildungen für Kapitel 3, 4 und 11 sowie den Druckanhang erstellen. Für Kapitel 4 werden unter anderem V-Dem 16.0 und Manifesto 2025a verwendet. |

Nach den Berechnungen entstehen das Tabellenheft unter `outputs/drucktabellen/Drucktabellen.pdf` und der Online-Anhang unter `online_anhang/`. Für eine Einzelprobe zeigt beispielsweise `python3 replikation.py plan archiv rq3` die verfügbaren Schritte an. Mit `python3 replikation.py schritt rq3-09` werden die vier Parteimodelle je Land berechnet, sobald die vorherigen Schritte die Eingabedaten erzeugt haben. Alle Abhängigkeiten ergeben sich aus der Reihenfolge. [Vollständiger Ablauf](REIHENFOLGE.tsv) · [Tabellensatz](drucktabellen/README.md)

## Archivierte Messmodelle und optionale Neuschätzung

Im Archivlauf wird für jedes Land genau der Start wiederholt, aus dem das berichtete Messmodell hervorging. Mit den dokumentierten Daten und Versionen entstehen damit dieselben Fits, individuellen Posteriorwahrscheinlichkeiten und modalen Zuordnungen wie im ursprünglichen Lauf. Der Schritt prüft die Fits und Messmodell-Bundles gegen die Referenzwerte. Diese Prüfung ist für Deutschland besonders wichtig. Eine Neuberechnung der Posteriorwahrscheinlichkeiten allein aus den finalen Modellparametern verschiebt dort bei drei Personen die wahrscheinlichste Zuordnung. [Modellparameter, Seeds und Prüfverfahren](modelle/README.md)

Wer die Auswahl aus **100 Starts je Land** wiederholen möchte, legt aus dem Paketordner eine zweite Arbeitskopie an. Dieser kürzere Analyseweg endet mit dem Ländervergleich zwischen neu geschätzter und archivierter Lösung.

```sh
python3 replikation.py arbeitskopie neuschaetzung ../../Lauf_Neuschaetzung
cd ../../Lauf_Neuschaetzung
python3 datenbezug/beziehen.py --gruppe cses
python3 replikation.py gesamt
```

## Prüfstand der Version 1.0 vom 3. Dezember 2026

| Gegenstand | Vergleich mit der Druckfassung |
|---|---|
| Drucktabellen und Abbildungen | Alle 26 Tabellen und 40 Abbildungen stimmen überein. Ein erneuter Buchsatz mit den geprüften Ergebnissen ergab auf allen 297 Seiten identische Texte, Zeichenbefehle und Rasterungen bei 144 dpi. [Prüfprotokoll](referenz/druckfassung.json) |
| RQ3 | 835 Ergebniszeilen für 45 Hauptmodelle und ihre 45 modalen Vergleiche. Im vollständigen Archivlauf stimmten alle 5.010 Schätzwerte und Intervallgrenzen überein. Der Schritt `rq3-abgleich` schreibt den eigenen Vergleich nach `outputs/pruefung/rq3_abweichungen.tsv`. [Referenzwerte](referenz/ergebnisse/alle_schaetzungen.csv) |
| Affektive Polarisierung | Die HC1-Berechnung der Hauptmodelle setzt an den archivierten 18 Parametervektoren an. Die Parameter und ihre Herkunft stehen als Eingabe zur Verfügung. [AP-Parameter](referenz/ap_v2_parameter.tsv) |
| Online-Anhang | Für alle 58 Einträge stimmen die zugrunde liegenden Daten. Bei 144 dpi stimmen 73 von 74 Seiten pixelgenau überein. In S25 zur Parteinähe und Repräsentation in Deutschland weichen 0,415 % der Pixel der Ausgangsgrafik ab. Alle 32 Kontraste, ihre Intervalle und die Beschriftungen stimmen überein. [Vergleichs-PDF](../online-anhang/Online-Anhang_Die-vielen-Gesichter-der-Demokratie.pdf) |

In einer separaten Probe der öffentlichen Fassung wurden die Analysedaten aus dem offiziellen CSES-Datensatz und der mitgelieferten Parteienzuordnung neu aufgebaut. Alle drei Fitdateien und Zuordnungsdateien waren bytegleich mit ihren Vorlagen. Auch die 45 neu geschätzten modalen Modelle reproduzierten ihre Ergebniswerte und Fallzahlen. Als Vergleich dienten die Hauptmodelle aus dem vollständigen Archivlauf. [Einzelheiten zur Folgeprüfung](referenz/oeffentliche_folgeprobe.json) · [Vergleich der Eingabedaten und Modelle](referenz/oeffentlicher_einstieg.tsv)

Für den historischen Vergleich mit Version 1.0 prüft `python3 ablauf/druckabbildungen_pruefen.py` ohne weitere Argumente die 40 damals berücksichtigten Druckabbildungen gegen die Referenzen vom 3. Dezember. Die Seitenangaben in den beiden Verzeichnissen bezeichnen die physischen PDF-Seiten. [Druckabbildungen](referenz/ergebnisse/druckabbildungen.tsv) · [Drucktabellen](referenz/ergebnisse/drucktabellen.tsv)
