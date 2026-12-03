# Daten für die Replikation beziehen

Der vollständige Archivlauf benötigt 15 Eingabedateien. Zwei liegen bereits unter `data/`. Zwölf lassen sich direkt von den Datenanbietern beziehen. Für die CSV des Manifesto Project ist eine Anmeldung erforderlich. Der kürzere Weg `neuschaetzung` benötigt aus dieser Liste nur CSES und die mitgelieferte Parteienzuordnung.

## Einrichtung

Zuerst wie in der [Hauptanleitung](../README.md) eine neue Arbeitskopie für `archiv` oder `neuschaetzung` anlegen und in deren Verzeichnis wechseln. Alle folgenden Pfade und Befehle beziehen sich auf diese Arbeitskopie.

1. Für den vollständigen Lauf beim Manifesto Project anmelden, Version **2025a** öffnen und unter **Dataset** die **CSV** herunterladen. Die Datei unverändert unter `data/raw/CMP/MPDataset_MPDS2025a.csv` in der neu angelegten Arbeitskopie speichern. Die ebenfalls angebotenen „List – Short“ und „List – Long“ enthalten nur die Parteienlisten. [Ausgabe 2025a](https://manifesto.wzb.eu/datasets/MPDS2025a) · [Downloadhinweise des Projekts](https://manifestoproject.wzb.eu/down/tutorials/primer.html)
2. Im Verzeichnis der Arbeitskopie den Datenbezug starten. Benötigt werden Python 3, `curl` und für V-Dem `Rscript`. Die Referenzumgebung nutzt R 4.5.2 und UTF-8. Bereits vorhandene Dateien werden geprüft. Bei Abweichungen bleiben sie zur Kontrolle am bisherigen Ort.

   ```sh
   python3 datenbezug/beziehen.py
   ```

3. Der vollständige Bezug schließt mit `15/15 Eingabedateien geprüft.` ab. Eine spätere Offlineprüfung und der Bezug allein für den Neuschätzungsweg sind separat möglich.

   ```sh
   python3 datenbezug/beziehen.py --pruefen
   python3 datenbezug/beziehen.py --gruppe cses
   ```

Die R-Version und die Kompression können bei V-Dem die äußeren RDS-Dateibytes verändern. In diesem Fall akzeptiert die Prüfung das Objekt ausschließlich, wenn der Serialisierungsstandard (XDR, Version 3, UTF-8) und der SHA-256-Wert des vollständigen dekomprimierten Datenobjekts mit dem Referenzobjekt übereinstimmen. Das Skript meldet diesen Fall gesondert.

Die Paketwurzel mit dem gewünschten Unterordner `data/` lässt sich mit `--ziel` angeben. Die SHA-256-Werte der 13 Kontexteingaben stehen im [Verzeichnis der Kontexteingaben](../ablauf/kontext_eingaben.tsv). Für CSES lautet der SHA-256-Wert der direkt eingelesenen R-Datei `04e327f1f0031747d0922383059fdfeb86deadcda40ca2609b18ba2b40b08ada`. Die Prüfsumme der veröffentlichten Parteienzuordnung lautet `6a3a47122db5f7506f7859a759bbf34b811bdd9b2d5563685ab6e788b8646cfc`.

## Erhebungen und Datensätze

| Datenquelle | Eingabe in die Replikation | Bezug und Datenstand |
|---|---|---|
| Comparative Study of Electoral Systems (CSES) | `data/raw/cses5/cses5.rdata` | Modul 5 (2016–2021), Full Release vom 25. Juli 2023. Das Skript prüft zuerst das R-ZIP, entpackt ausschließlich `cses5.rdata` und prüft anschließend die entpackte Datei. [CSES-Datensatz und Codebuch](https://cses.org/data-download/cses-module-5-2016-2021/) · [DOI](https://doi.org/10.7804/cses.module5.2023-07-25) |
| V-Dem | `data/raw/vdem_full.rds` | Coppedge et al. (2026), Country-Year Dataset V16. Das Skript lädt `data/vdem.RData` aus dem festen Commit des R-Pakets `vdemdata` 16.0, kontrolliert dessen SHA-256 und speichert das Objekt `vdem` mit `saveRDS()` wie für die Druckfassung. [Datensatz](https://doi.org/10.23696/vdemds26) · [Fixierter Paketstand](https://github.com/vdeminstitute/vdemdata/tree/f4dd26922e658442524dfd954bf14f7ebe622d5d/data) |
| ParlGov | `data/raw/ParlGov/view_election.csv` und `view_cabinet.csv` | Döring und Manow (2024), Ausgabe vom 12. August 2024. Bezogen werden die Original-CSV der Harvard-Dateien 10437092 (Wahlen) und 10437088 (Kabinette) über `format=original`. Der Dataverse-Export im TAB-Format hat andere Dateibytes. [Datensatz und Zitation](https://doi.org/10.7910/DVN/2VZ5ZC) |
| Manifesto Project | `data/raw/CMP/MPDataset_MPDS2025a.csv` | Lehmann et al. (2025), *The Manifesto Data Collection*, Ausgabe 2025a. Nach dem manuellen Download prüft das Skript die SHA-256 wie für alle anderen Originaldateien. [Datensatz](https://doi.org/10.25522/manifesto.mpds.2025a) |
| Chapel Hill Expert Survey | `data/raw/CHES/1999-2024_CHES_dataset_meansV2.csv` | Rovny et al. (2025), Trenddatei 1999–2024 mit Parteimittelwerten, Version V2. Bezug aus dem GitHub-Release `ches-trend`, auf den die Forschenden unter „Trend file, 1999–2024“ verweisen. [Projekt und Codebuch](https://www.chesdata.eu/ches-europe/) · [Begleitaufsatz](https://doi.org/10.1016/j.electstud.2025.102981) |
| The PopuList 4.0 | `The_PopuList_4.0.csv`, `P.csv`, `G_long.csv` in `data/raw/party_populism/populist_v4/data/` | Rooduijn et al. (2026). Klassifikation und zwei Zeitreihendateien aus dem Datenverzeichnis des Projekts. Für jede Datei ruft das Skript das Git-Objekt mit der archivierten Objekt-ID ab. [Projekt und Zitationshinweise](https://popu-list.org/) · [Datenverzeichnis](https://github.com/popu-list/popu-list.github.io/tree/main/Data) |
| POPPA | `poppa1_v2.rds`, `poppa2_v2.rds`, `poppa_integrated_v2.rds` in `data/raw/party_populism/poppa_2023_dataverse_v3/data/` | Zaslove, Meijers und Huber (2024), *Populism and Political Parties Expert Survey 2023*, Harvard Dataverse V3.0. Aus `final_data_v2` stammen die Dateien 13172381, 13172365 und 13172368. Die erste heißt im Archiv `poppa1.rds` und erhält im Paket den lokalen Namen `poppa1_v2.rds`. [Datensatz](https://doi.org/10.7910/DVN/RMQREQ) |
| Party Facts | `data/raw/party_populism/partyfacts/partyfacts-mapping.csv` | Der Export „External parties“ wird auf den für die Druckfassung archivierten SHA-256-Wert geprüft. Für eine spätere Änderung des Exports liegt der unten dokumentierte ID-Auszug bei. [Originaldownload](https://partyfacts.herokuapp.com/download/) · [Projektbeschreibung](https://doi.org/10.1177/1354068818820671) |

## Mitgelieferte Aufbereitungen

**ParlGov-Referenzwahlen.** Für die Punktgrößen der POPPA-Abbildungen enthält das Paket zusätzlich 757 ausgewählte Ergebniseinträge aus der ParlGov-SQLite-Datenbank. Sie umfassen die Referenzwahlen vor den Befragungswellen und die bündnisbezogenen Angaben zu den berichteten Stimmenanteilen. Auswahl und Datenfelder sind beim Auszug erläutert. Die ParlGov-Ausgabe von Döring und Manow (2024) ist auf Harvard Dataverse unter CC0 1.0 freigegeben. [Auszug mit Dokumentation](../analysis/party_populism/metadata/README.md) · [Datenstand und Lizenz](https://doi.org/10.7910/DVN/2VZ5ZC) · [SQLite-Original](https://dataverse.harvard.edu/api/access/datafile/10437086)

**CSES-Parteienzuordnung.** Die Datei `data/raw/PopuList/full_lookup.xlsx` entstand für diese Dissertation. Sie verbindet 313 Einträge aus der Bereinigung der CSES-Parteinamen mit den projektbezogenen Feldern `Pop_NonPop` und `Pop_Type`. Ausgangspunkt war The PopuList 3.0 von Rooduijn et al. (2023). Die Bereinigung vereinheitlichte Parteinamen und ergänzte fehlende Zuordnungen. Die in Kapitel 11 ausgewertete Parteienklassifikation stammt aus Version 4.0. Für die Veröffentlichung wurde die Tabelle aus den drei Datenfeldern neu geschrieben. Alle Namen, Werte, fehlenden Angaben, Spaltentypen und die Reihenfolge stimmen nach dem Einlesen mit `readxl` mit der Arbeitsdatei überein. Das Original aus Dataverse für The PopuList 3.0 steht unter CC0 1.0. [The PopuList 3.0 und Lizenz](https://doi.org/10.7910/DVN/WDZZ1V) · [CSES-Modul 5](https://doi.org/10.7804/cses.module5.2023-07-25)

**Ökonomische Indikatoren.** `data/processed/econ_processed.rds` enthält den für die Druckfassung gespeicherten WDI-Stand vom 12. Mai 2026 für Deutschland, Griechenland und Österreich, 2000–2025. Die projektspezifische Aufbereitung wählte fünf Reihen, benannte deren Felder und die Ländernamen um und ordnete die 78 Länderjahre. Ein neuer API-Abruf kann revidierte Werte ergeben. Alle fünf Reihen sind laut den Metadaten der Weltbank unter CC BY 4.0 verfügbar. [WDI-Metadaten zu den fünf Reihen einschließlich Lizenz](https://api.worldbank.org/v2/sources/2/series/NY.GDP.PCAP.KD;FP.CPI.TOTL.ZG;SL.UEM.TOTL.ZS;SI.POV.GINI;SL.UEM.1524.ZS/metadata?format=json) · [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)

| Indikator | Code | Datenanbieter laut World Development Indicators |
|---|---|---|
| BIP pro Kopf in konstanten US-Dollar von 2015 | `NY.GDP.PCAP.KD` | Nationale Statistikämter und Zentralbanken, OECD und Weltbank. [Datenreihe](https://data.worldbank.org/indicator/NY.GDP.PCAP.KD) |
| Verbraucherpreisinflation | `FP.CPI.TOTL.ZG` | Internationaler Währungsfonds, International Financial Statistics. [Datenreihe](https://data.worldbank.org/indicator/FP.CPI.TOTL.ZG) |
| Arbeitslosenquote | `SL.UEM.TOTL.ZS` | Internationale Arbeitsorganisation, ILO Modelled Estimates. [Datenreihe](https://data.worldbank.org/indicator/SL.UEM.TOTL.ZS) |
| Gini-Index | `SI.POV.GINI` | Weltbank, Poverty and Inequality Platform, auf Basis nationaler Haushaltserhebungen, bei einkommensstarken Ländern überwiegend Luxembourg Income Study. [Datenreihe](https://data.worldbank.org/indicator/SI.POV.GINI) |
| Jugendarbeitslosenquote | `SL.UEM.1524.ZS` | Internationale Arbeitsorganisation, ILO Modelled Estimates. [Datenreihe](https://data.worldbank.org/indicator/SL.UEM.1524.ZS) |

**Verknüpfungen zwischen Party Facts und ParlGov.** Der vollständige Webexport kann sich ändern. Die Auswertung liest daraus allein Land, Party-Facts-ID und ParlGov-ID für verknüpfte ParlGov-Einträge aus. Der mitgelieferte [ID-Auszug](partyfacts_parlgov_verknuepfungen.csv) sichert die 1.455 eindeutigen Verknüpfungen in der Reihenfolge des verwendeten Exports. 1.454 finden sich auch im CC0-Archiv von Bederke, Döring und Regel (2023). Fünf dort noch vorhandene IDs sind im verwendeten Stand entfallen. Hinzu kam für Australien die Verknüpfung von ParlGov-ID 2907 mit Party-Facts-ID 9149. Nach Anwendung der Auswahl aus Analyseskript 06 ergaben beide Eingabeformen mit `identical()` dieselbe R-Tabelle, einschließlich Datentypen und Zeilenfolge. Liefert der Webexport später andere Bytes oder ist er nicht erreichbar, installiert das Bezugsskript diesen Auszug unter demselben von der Analyse erwarteten Dateinamen und meldet das ausdrücklich. Die Prüfung akzeptiert neben dem archivierten vollständigen Export nur die veröffentlichte Kurzdatei mit SHA-256 `ee4dd3a181c578058647e8459cb7f98c58aabe40ae87a75979e0a0152902e828`. [Party Facts, archivierte Ausgabe 2023 und Lizenz](https://doi.org/10.7910/DVN/TJINLQ) · [Webexport](https://partyfacts.herokuapp.com/download/)
