# ParlGov-Referenzergebnisse für die POPPA-Punktgrößen

`parlgov_2024_reference_results.csv` enthält 757 unveränderte Ergebniseinträge der im Projekt verwendeten Referenzwahlen, einschließlich Bündnismitgliedern ohne eigenen Stimmenanteil.

- Quelle: [ParlGov 2024, Version 1](https://doi.org/10.7910/DVN/2VZ5ZC), veröffentlicht am 12. August 2024.
- Originaldatei: [ParlGov-SQLite-Datenbank, Dataverse-Datei 10437086](https://dataverse.harvard.edu/api/access/datafile/10437086).
- Auswahl der Wahlen: `outputs/party_populism_zeitgeist/tables/42_poppa_pre_fieldwork_reference_elections.csv` im Projekt.
- Tabellen: `election_result`, `election`, `country`, `party`.
- `alliance_id` verweist auf die ID eines anderen Ergebniseintrags, nicht auf eine Partei-ID. Leere Stimmenanteile bleiben fehlend, nicht null.

Reproduzierbare Extraktion aus dem heruntergeladenen Originalarchiv, aus dem Projektverzeichnis:

```sh
Rscript analysis/party_populism/tests/extract_parlgov_reference_metadata.R /pfad/parlgov-stable.db
```

Der normale Analyselauf liest die mitgelieferte CSV; er lädt nichts nach. Die erweiterte Zuordnung in `_panel_vote_sizes.R` dient nur den Punktgrößen. Ein unter dem Listenkopf berichteter gemeinsamer Stimmenanteil wird als solcher gekennzeichnet und nicht zusätzlich auf Mitglieder ohne eigenes Ergebnis übertragen. Auswahl und Interpretation sind im Methodentext dokumentiert. [Methodik des Parteienpanels](../Radikale_Populisten_Panel_Methodik.txt)
