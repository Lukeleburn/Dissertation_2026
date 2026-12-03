"""Druckfertige POPPA- und PopuList-Grafiken an ihre Manuskriptpfade übernehmen."""
import csv
from pathlib import Path
import shutil

root = Path(__file__).resolve().parents[1]
with (root / "ablauf/abbildungen.tsv").open(encoding="utf-8", newline="") as stream:
    for row in csv.DictReader(stream, delimiter="\t"):
        dest = Path(row["manuskriptpfad"])
        if not dest.is_relative_to("figures/manuscript/party_populism_zeitgeist"):
            continue
        source = root / "outputs" / dest.relative_to("figures/manuscript")
        (root / dest.parent).mkdir(parents=True, exist_ok=True)
        shutil.copy2(source, root / dest)
