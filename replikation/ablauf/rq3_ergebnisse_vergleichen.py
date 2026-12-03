"""Berichtete Größen und Intervallgrenzen nach dem RQ3-Lauf abgleichen."""
import csv
from decimal import Decimal
from pathlib import Path


ROOT = Path(__file__).resolve().parents[1]
KEY = ("country", "model", "estimand", "item_code", "profile")
VALUES = ("main", "main_lo", "main_hi", "modal", "modal_lo", "modal_hi")


def read_results(path):
    records = {}
    with path.open(encoding="utf-8-sig", newline="") as stream:
        for row in csv.DictReader(stream):
            key = tuple(row[k] for k in KEY)
            if key in records:
                raise ValueError(f"Doppelter Ergebnisschlüssel in {path}: {key}")
            if not all(Decimal(row[k]).is_finite() for k in VALUES):
                raise ValueError(f"Fehlender oder ungültiger Schätzwert in {path}: {key}")
            records[key] = row
    return records


def main():
    reference = read_results(ROOT / "referenz/ergebnisse/alle_schaetzungen.csv")
    result = read_results(ROOT / "RQ_Arbeitsdateien/RQ3/Robustheit_modale_Zuordnung/alle_schaetzungen.csv")
    if reference.keys() != result.keys():
        raise ValueError(f"Abweichende Ergebnisschlüssel. Fehlend: {reference.keys() - result.keys()}. "
                         f"Zusätzlich: {result.keys() - reference.keys()}.")
    target = ROOT / "outputs/pruefung/rq3_abweichungen.tsv"
    target.parent.mkdir(parents=True, exist_ok=True)
    with target.open("w", encoding="utf-8", newline="") as stream:
        writer = csv.writer(stream, delimiter="\t", lineterminator="\n")
        writer.writerow((*KEY, "einheit", "n_referenz", "n_neu", *("differenz_" + k for k in VALUES)))
        same_values = 0
        same_n = 0
        for key, old in reference.items():
            new = result[key]
            if old["unit"] != new["unit"]:
                raise ValueError(f"Abweichende Einheit für {key}")
            differences = [Decimal(new[k]) - Decimal(old[k]) for k in VALUES]
            same_values += sum(d == 0 for d in differences)
            same_n += old["n"] == new["n"]
            writer.writerow((*key, old["unit"], old["n"], new["n"], *differences))
    print(f"{same_values}/{len(reference) * len(VALUES)} Schätzwerte und Intervallgrenzen exakt gleich. "
          f"Fallzahlen für {same_n}/{len(reference)} Ergebniszeilen identisch. Datei: {target}")


if __name__ == "__main__":
    main()
