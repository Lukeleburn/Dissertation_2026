"""Replikationspaket prüfen und seine Bausteine in getrennten Arbeitskopien ausführen."""

import argparse
import csv
import hashlib
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile


ROOT = Path(__file__).resolve().parent
MODES = ("archiv", "neuschaetzung")
MARKER = ROOT / ".laufmodus"
HASHLIST = ROOT / "ablauf" / "dateien.sha256"
ORDER = ROOT / "REIHENFOLGE.tsv"


def manifest():
    with ORDER.open(encoding="utf-8", newline="") as stream:
        return list(csv.DictReader(stream, delimiter="\t"))


def steps(mode, module=None):
    return [row for row in manifest()
            if row[mode] == "ja" and (module is None or row["baustein"] == module)]


def r_sections(path):
    """Lese die markierten R-Abschnitte einschließlich ihrer ursprünglichen Zeilenumbrüche."""
    sections = {}
    active = None
    with path.open(encoding="utf-8", newline="") as stream:
        lines = stream.readlines()
    for index, line in enumerate(lines):
        marker = line.rstrip("\r\n")
        if marker.startswith("# @schritt "):
            name = marker.removeprefix("# @schritt ")
            if active is not None or name in sections or not name or any(c.isspace() for c in name):
                sys.exit(f"Ungültige Abschnittsmarkierung in {path}, Zeile {index + 1}: {marker}")
            active = name
            start = index + 1
        elif marker == "# @ende":
            if active is None or index == start:
                sys.exit(f"Unerwartetes Abschnittsende in {path}, Zeile {index + 1}.")
            sections[active] = "".join(lines[start:index])
            active = None
    if active is not None:
        sys.exit(f"Abschlussmarkierung fehlt in {path} für {active}.")
    return sections


def r_source(row):
    path = ROOT / row["pfad"]
    if path.suffix != ".R":
        sys.exit(f"{row['id']} ist kein R-Abschnitt.")
    sections = r_sections(path)
    if row["id"] not in sections:
        sys.exit(f"R-Abschnitt {row['id']} fehlt in {row['pfad']}.")
    return sections[row["id"]]


def sha256(path):
    value = hashlib.sha256()
    with path.open("rb") as stream:
        for block in iter(lambda: stream.read(1024 * 1024), b""):
            value.update(block)
    return value.hexdigest()


def check_package():
    checked = 0
    for line in HASHLIST.read_text(encoding="utf-8").splitlines():
        expected, name = line.split("  ", 1)
        path = ROOT / name
        if not path.is_file() or sha256(path) != expected:
            sys.exit(f"Datei fehlt oder weicht vom dokumentierten Paketstand ab: {name}")
        if path.suffix == ".py":
            compile(path.read_text(encoding="utf-8"), str(path), "exec")
        checked += 1
    rows = manifest()
    if len({row["id"] for row in rows}) != len(rows) or not all(steps(mode) for mode in MODES):
        sys.exit("Der Ablaufplan enthält doppelte IDs oder einen leeren Replikationsweg.")
    by_file = {}
    for row in rows:
        path = ROOT / row["pfad"]
        if not path.is_file():
            sys.exit(f"Skript für {row['id']} fehlt: {row['pfad']}")
        if path.suffix == ".R":
            by_file.setdefault(path, []).append(row["id"])
    for path, ids in by_file.items():
        if list(r_sections(path)) != ids:
            sys.exit(f"Die R-Abschnitte passen nicht zum Ablaufplan: {path}")
    print(f"{checked} Dateien und beide Ausführungsreihenfolgen geprüft.")
    subprocess.run(["Rscript", "--vanilla", "ablauf/syntax_pruefen.R"], cwd=ROOT, check=True)


def prepare(mode, destination):
    if MARKER.exists():
        sys.exit("Bitte die Arbeitskopie vom vorbereiteten Grundpaket aus anlegen.")
    target = Path(destination).expanduser().resolve()
    if target.exists() or ROOT in target.parents:
        sys.exit("Als Ziel bitte einen neuen Ordner außerhalb des Pakets angeben.")
    check_package()
    target.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=target.parent, prefix=".replikation-") as tmp:
        work = Path(tmp) / "arbeit"
        shutil.copytree(ROOT, work, ignore=shutil.ignore_patterns(".DS_Store", "__pycache__", ".git", ".venv", ".Rproj.user", ".Rhistory", "Rplots.pdf"))
        (work / MARKER.name).write_text(mode + "\n", encoding="utf-8")
        if target.exists():
            sys.exit(f"Das Ziel wurde inzwischen angelegt: {target}")
        work.rename(target)
    print(f"Arbeitskopie für {mode} vorbereitet: {target}")


def work_mode():
    if not MARKER.is_file():
        sys.exit("Analyseschritte laufen nur in einer vorbereiteten Arbeitskopie.")
    mode = MARKER.read_text(encoding="utf-8").strip()
    if mode not in MODES:
        sys.exit("Der Laufmodus der Arbeitskopie ist ungültig.")
    return mode


def run_step(row, arguments=()):
    # Frühere Export- und Prüfpfade im Benutzerprofil dürfen keine Ausgaben umleiten.
    env = {key: value for key, value in os.environ.items()
           if not key.startswith(("DISS_", "PARTY_POPULISM_", "POPPA_"))}
    print(f"[{row['id']}] {row['aufgabe']}", flush=True)
    if row["pfad"].endswith(".R"):
        # Ein echtes Rscript erhält nur den gewählten Abschnitt. Dadurch bleiben
        # .GlobalEnv, Zufallszustand und commandArgs(trailingOnly = TRUE) wie zuvor.
        with tempfile.TemporaryDirectory(prefix="replikation-r-") as tmp:
            path = Path(tmp) / f"{row['id']}.R"
            path.write_bytes(r_source(row).encode("utf-8"))
            subprocess.run(["Rscript", "--vanilla", str(path), *arguments], cwd=ROOT, env=env, check=True)
    else:
        subprocess.run([sys.executable, row["pfad"], *arguments], cwd=ROOT, env=env, check=True)


def select_step(rows, step_id):
    for row in rows:
        if row["id"] == step_id:
            return row
    sys.exit(f"Schritt in dieser Auswahl nicht vorhanden: {step_id}")


def draw_and_check_figures(destination, manifesto=None, fonts=None):
    """Zeichnet die sieben freigegebenen Druckgrafiken und prüft diesen Lauf."""
    target = Path(destination).expanduser().resolve()
    target.mkdir(parents=True, exist_ok=True)
    scripts = ROOT / "ablauf" / "druckgrafiken"
    references = ROOT / "referenz" / "ergebnisse" / "druckgrafiken_2026-12-11.tsv"
    images = Path("figures/manuscript/freigegeben")
    report = Path("pruefbericht.tsv")
    with tempfile.TemporaryDirectory(prefix=".grafiklauf-", dir=target) as temp:
        run = Path(temp)
        output = run / images
        output.mkdir(parents=True)
        rile = ["Rscript", "--vanilla", str(scripts / "rile.R"), str(output)]
        if manifesto:
            rile.append(str(Path(manifesto).expanduser().resolve()))
        subprocess.run(rile, cwd=ROOT, check=True)
        subprocess.run(["Rscript", "--vanilla", str(scripts / "abb18_profilvergleich.R"),
                        str(output)], cwd=ROOT, check=True)
        ap = [sys.executable, str(scripts / "ap_abbildungen.py"),
              "--daten", "referenz", "--ausgabe", str(output)]
        if fonts:
            ap.extend(["--schriftordner", str(Path(fonts).expanduser().resolve())])
        subprocess.run(ap, cwd=ROOT, check=True)
        test = subprocess.run([sys.executable, str(ROOT / "ablauf" / "druckabbildungen_pruefen.py"),
                               "--lauf", str(run), "--referenz", str(references),
                               "--ergebnis", str(run / report)], cwd=ROOT)
        if not (run / report).is_file():
            raise SystemExit(test.returncode or 1)
        (target / images).mkdir(parents=True, exist_ok=True)
        for figure in output.iterdir():
            figure.replace(target / images / figure.name)
        (run / report).replace(target / report)
        print(f"Abbildungen: {target / images}\nPrüfbericht: {target / report}", flush=True)
        if test.returncode:
            raise SystemExit(test.returncode)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="command", required=True)
    graphics = commands.add_parser("druckgrafiken", help="Sieben Grafiken der Druckfassung zeichnen und vergleichen")
    graphics.add_argument("--ziel", required=True, help="Ausgabeordner für die sieben Grafiken und den Prüfbericht")
    graphics.add_argument("--manifesto", help="Separat bezogene CSV 2025a; sonst Eingabe aus dem Paketpfad")
    graphics.add_argument("--schriftordner", help="Ordner mit den installierten Arial-TTF-Dateien für die AP-Grafiken")
    commands.add_parser("pruefen", help="Prüfsummen und Syntax überprüfen")
    plan = commands.add_parser("plan", help="Schritte in der vorgesehenen Reihenfolge anzeigen")
    plan.add_argument("modus", choices=MODES)
    plan.add_argument("baustein", nargs="?", help="Optional auf einen Baustein beschränken")
    prepare_cmd = commands.add_parser("arbeitskopie", help="Eine neue lokale Laufkopie ohne Modelllauf anlegen")
    prepare_cmd.add_argument("modus", choices=MODES)
    prepare_cmd.add_argument("ziel")
    step = commands.add_parser("schritt", help="In einer Laufkopie genau einen angegebenen Schritt ausführen")
    step.add_argument("id")
    step.add_argument("argumente", nargs="*", help="Optionale Argumente des gewählten Abschnitts")
    commands.add_parser("gesamt", help="Alle Schritte der vorbereiteten Arbeitskopie in dokumentierter Reihenfolge ausführen")
    module = commands.add_parser("baustein", help="Alle zum Laufmodus gehörenden Schritte eines Bausteins ausführen")
    module.add_argument("name")
    source = commands.add_parser("quelltext", help="Quelltext eines einzelnen R-Abschnitts ausgeben")
    source.add_argument("id")
    args = parser.parse_args()
    if args.command == "druckgrafiken":
        draw_and_check_figures(args.ziel, args.manifesto, args.schriftordner)
    elif args.command == "pruefen":
        check_package()
    elif args.command == "plan":
        rows = steps(args.modus, args.baustein)
        if not rows:
            sys.exit(f"Keine Schritte für {args.modus} und Baustein {args.baustein}.")
        previous_module = None
        for row in rows:
            if row["baustein"] != previous_module:
                print(f"\n{row['baustein']}")
                previous_module = row["baustein"]
            print(f"{row['id']:22s} {row['aufgabe']}\n                       {row['pfad']}")
    elif args.command == "arbeitskopie":
        prepare(args.modus, args.ziel)
    elif args.command == "quelltext":
        sys.stdout.buffer.write(r_source(select_step(manifest(), args.id)).encode("utf-8"))
    elif args.command == "schritt":
        run_step(select_step(steps(work_mode()), args.id), args.argumente)
    elif args.command == "gesamt":
        mode = work_mode()
        command = [sys.executable, "datenbezug/beziehen.py", "--pruefen"]
        if mode == "neuschaetzung":
            command.extend(["--gruppe", "cses"])
        status = subprocess.run(command, cwd=ROOT).returncode
        if status:
            sys.exit(status)
        for row in steps(mode):
            run_step(row)
    elif args.command == "baustein":
        mode = work_mode()
        rows = steps(mode, args.name)
        if not rows:
            sys.exit(f"Baustein {args.name} hat im Laufmodus {mode} keine Schritte.")
        for row in rows:
            run_step(row)


if __name__ == "__main__":
    main()
