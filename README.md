# Die vielen Gesichter der Demokratie

Online-Anhang und Replikationsmaterialien zur Dissertation von Lukas Brenner. Untersucht werden Demokratievorstellungen in Österreich (2017), Griechenland (2019) und Deutschland (2021). Die [Version 1.0](https://github.com/Lukeleburn/Dissertation_2026/releases/tag/v1.0) dokumentiert den Stand vom 3. Dezember 2026. Am 10. Dezember kamen zwei Auswertungen für den Druckanhang hinzu.

**[Online-Anhang als PDF öffnen](online-anhang/Online-Anhang_Die-vielen-Gesichter-der-Demokratie.pdf)** · [PDF herunterladen](online-anhang/Online-Anhang_Die-vielen-Gesichter-der-Demokratie.pdf?raw=true)

Die S-Nummern entsprechen den Verweisen im Buch. Das verlinkte Inhaltsverzeichnis im PDF führt zu den einzelnen Abbildungen und zur Tabelle.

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

## Analysen replizieren

Sechs R-Skripte führen vom Import der Befragungsdaten über die drei Forschungsfragen bis zu den Kontextanalysen. Der empfohlene Archivlauf verwendet die in der Arbeit ausgewählten LPA-Lösungen. Die drei Messmodelle sind mit ihren ungerundeten Parametern enthalten. Personenbezogene Analyseobjekte werden beim Lauf auf dem eigenen Rechner erzeugt. [Anleitung für die Replikation](replikation/README.md) · [Datensätze und Bezugsquellen](replikation/datenbezug/README.md) · [LPA-Messmodelle](replikation/modelle/README.md)

Der Prüfstand nennt die verwendeten Datenversionen und die Ergebnisse des Vergleichs mit der Druckfassung. Die SHA-256-Liste ermöglicht einen Integritätscheck aller ausgelieferten Dateien. [Prüfstand der Druckfassung](replikation/referenz/druckfassung.json) · [Prüfsummen](PRUEFSUMMEN.sha256)
