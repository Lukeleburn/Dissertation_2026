# Die vielen Gesichter der Demokratie

Online-Anhang und Replikationsmaterialien zur Dissertation von Lukas Brenner. Untersucht werden Demokratievorstellungen in Österreich (2017), Griechenland (2019) und Deutschland (2021). Die [Version 1.0](https://github.com/Lukeleburn/Dissertation_2026/releases/tag/v1.0) dokumentiert den Stand vom 3. Dezember 2026. Am 10. Dezember kamen zwei Auswertungen für den Druckanhang hinzu. Der Stand vom 11. Dezember ergänzt die Replikation von sieben überarbeiteten Druckgrafiken.

**[Online-Anhang als PDF öffnen](online-anhang/Online-Anhang_Die-vielen-Gesichter-der-Demokratie.pdf)** · [PDF herunterladen](online-anhang/Online-Anhang_Die-vielen-Gesichter-der-Demokratie.pdf?raw=true)

Die S-Nummern entsprechen den Verweisen im Buch. Im aktuellen Anhang zeigen S7–S10, S13–S16 und S19–S22 die Antwortverteilungen als Swissplots. Über die Ländernamen lässt sich derselbe Fragenblock in den beiden anderen Ländern aufrufen. Die Seitenzahlen bleiben gegenüber Version 1.0 gleich. [Swissplots replizieren](replikation/README.md#swissplots-im-online-anhang) · [Prüfbericht](replikation/referenz/ergebnisse/swissplots_prueflauf.tsv)

Die **Parteibewertungen** in S11, S17 und S23 zeigen für jede Partei die Mittelwerte bei harter Zuordnung und bei posteriorer Gewichtung. In der PDF-Übersicht führen drei Links direkt zu den Ländergrafiken. [Einzelgrafiken und Daten](ergebnisse/online/README.md) · [Parteibewertungen replizieren](replikation/README.md#parteibewertungen-im-online-anhang) · [Prüfbericht](replikation/referenz/ergebnisse/parteibewertungen_prueflauf.tsv)

| Nummern | Inhalt |
|---|---|
| S1–S6 | Zugehörigkeitswahrscheinlichkeiten und Profilräume der drei Länder |
| S7–S24 | Deskriptive Verteilungen politischer Merkmale und Parteibindungen nach Profil |
| S25–S30 | Geschätzte Unterschiede zwischen den Profilen bei Parteinähe, Repräsentation und Wahlentscheidung |
| S31–S54 | Vergleich der Hauptmodelle mit dem Three-Step-Verfahren mit modaler Profilzuordnung |
| S55–S58 | Fallzahlen und Ergebnisse der Modelle zur affektiven Polarisierung mit zusätzlicher Einkommenskontrolle |

## Tabellen und Ergebnisse nachschlagen

Alle 27 Tabellen der Druckfassung liegen mit ihren Anmerkungen in einem separaten Heft vor. Für die Weiterverwendung gibt es zu jeder Tabelle eine CSV-Datei. Die Ergebnisübersicht führt auch zu den Daten des Online-Anhangs. [Tabellenheft als PDF](ergebnisse/drucktabellen/Drucktabellen.pdf) · [Ergebnisdateien und Tabellenverzeichnis](ergebnisse/README.md)

Der [Vergleich von Konstrukt- und Einzelitem-LPA](ergebnisse/anhang/item_lpa/) enthält die Informationskriterien und die Profildarstellungen für Österreich, Griechenland und Deutschland (A.2.5). [Tabelle A.8](ergebnisse/anhang/soziodemografie/tabelle.md) und die [zugehörige CSV](ergebnisse/anhang/soziodemografie/profilwerte_gesamt.csv) zeigen, wie sich die soziodemografischen Merkmale innerhalb der Profile verteilen. [Replikationsschritte](replikation/README.md#ergänzungen-zum-druckanhang-vom-10-dezember-2026)

Für die 45 Hauptmodelle in Kapitel 9 sind Schätzungen und Intervallgrenzen den Ergebnissen des modalen Verfahrens gegenübergestellt. Die Spalte `unit` nennt die jeweilige Maßeinheit. [Ergebnisse zu RQ3 als CSV](replikation/referenz/ergebnisse/alle_schaetzungen.csv)

## Abbildungen der aktuellen Druckfassung nachzeichnen

Ein eigener Grafiklauf erstellt die RILE-Verläufe der Parteien (Abb. 6, 8 und 10), die Profilmittelwerte im Ländervergleich (Abb. 18) und die drei Abbildungen zur affektiven Polarisierung (Abb. 22, 26 und 30). Dazu werden die Manifesto-Daten 2025a und die mitgelieferten aggregierten Ergebniswerte verwendet. Der Prüflauf der regulären Analyseschritte vom 11. Dezember bestätigte bei den sechs PDFs identische Zeichenbefehle, Texte, Maße und Bildpunkte bei 144 dpi. Für Abbildung 18 stimmen die PNG-Datei und die im Buch eingebetteten Bildpunkte überein. [Aufruf, Voraussetzungen und Datengrundlagen](replikation/README.md#sieben-druckgrafiken-vom-11-dezember-2026) · [Prüfbericht zu den sieben Abbildungen](replikation/referenz/ergebnisse/druckgrafiken_prueflauf_2026-12-11.tsv)

## Analysen replizieren

Sechs R-Skripte führen vom Import der Befragungsdaten über die drei Forschungsfragen bis zu den Kontextanalysen. Der empfohlene Archivlauf verwendet die in der Arbeit ausgewählten LPA-Lösungen. Die drei Messmodelle sind mit ihren ungerundeten Parametern enthalten. Personenbezogene Analyseobjekte werden beim Lauf auf dem eigenen Rechner erzeugt. [Anleitung für die Replikation](replikation/README.md) · [Datensätze und Bezugsquellen](replikation/datenbezug/README.md) · [LPA-Messmodelle](replikation/modelle/README.md)

Der Prüfstand vom 3. Dezember nennt die damaligen Datenversionen und die Ergebnisse des vollständigen Vergleichs für Version 1.0. Die SHA-256-Liste ermöglicht einen Integritätscheck aller ausgelieferten Dateien. [Prüfstand der Druckfassung](replikation/referenz/druckfassung.json) · [Prüfsummen](PRUEFSUMMEN.sha256)
