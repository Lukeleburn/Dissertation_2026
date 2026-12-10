"""Erstellt das Tabellenheft und die 27 CSV-Dateien aus der vorbereiteten Laufkopie."""
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile

SOURCE = Path(__file__).resolve().parent
PROJECT = SOURCE.parent


def quarto_path():
    for value in (os.environ.get("QUARTO_PATH"), shutil.which("quarto"),
                  "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/quarto",
                  "/Applications/Positron.app/Contents/Resources/app/quarto/bin/quarto"):
        if value and Path(value).is_file():
            return value
    raise SystemExit("Quarto fehlt im Suchpfad. QUARTO_PATH kann auf dessen ausführbare Datei zeigen.")


def main():
    if not (PROJECT / ".laufmodus").is_file():
        raise SystemExit("Bitte den Tabellensatz aus einer vorbereiteten Laufkopie ausführen.")
    target = PROJECT / "outputs" / "drucktabellen"
    with tempfile.TemporaryDirectory(prefix=".drucktabellen-", dir=PROJECT) as tmp:
        stage = Path(tmp)
        for file in SOURCE.iterdir():
            if file.name not in {"erstellen.py", "__pycache__", ".quarto"}:
                if file.is_dir():
                    shutil.copytree(file, stage / file.name)
                else:
                    shutil.copy2(file, stage / file.name)
        products = stage / "ergebnisse"
        csv_dir = products / "csv"
        csv_dir.mkdir(parents=True)
        env = dict(os.environ, DRUCKTABELLEN_CSV=str(csv_dir))
        if Path("/Library/TeX/texbin").is_dir():
            env["PATH"] = os.pathsep.join(("/Library/TeX/texbin", env["PATH"]))
        subprocess.run([quarto_path(), "render", "tabellen.qmd", "--to", "pdf", "--execute"],
                       cwd=stage, env=env, check=True)
        cache = stage / ".quarto" / "_freeze" / "tabellen" / "execute-results" / "tex.json"
        markdown = json.loads(cache.read_text())["result"]["markdown"]
        pattern = r"^:{3,} \{#(tbl-[-\w]+) [^\n]*\n.*?^:{3,}[ \t]*$"
        blocks = {match[1]: match[0] for match in re.finditer(pattern, markdown, re.MULTILINE | re.DOTALL)}
        if len(blocks) != 27 or set(blocks) != {file.stem for file in csv_dir.glob("*.csv")}:
            raise RuntimeError("Die erwarteten 27 Tabellen wurden nicht vollständig erstellt.")
        (products / "tabellensatz.json").write_text(json.dumps(blocks, ensure_ascii=False, indent=2) + "\n")
        (stage / "tabellen.pdf").replace(products / "Drucktabellen.pdf")
        target.mkdir(parents=True, exist_ok=True)
        (target / "csv").mkdir(exist_ok=True)
        for file in sorted(csv_dir.glob("*.csv")):
            file.replace(target / "csv" / file.name)
        for name in ("tabellensatz.json", "Drucktabellen.pdf"):
            (products / name).replace(target / name)
        print(f"27 Tabellen als PDF und CSV unter {target}")


if __name__ == "__main__":
    main()
