"""Affektive Polarisierung, Abbildungen 22, 26 und 30.

Ohne Argumente: die aggregierten Ergebnisse des Replikationsschritts rq3-13
einlesen. Mit --daten referenz: aus den mitgelieferten Schätzwerten zeichnen.
Die Modelle werden hier weder erneut geschätzt noch simuliert.
"""
import argparse
import csv
import math
import os
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

from reportlab.lib.colors import HexColor
from reportlab.pdfbase import pdfmetrics
from reportlab.pdfbase.ttfonts import TTFont
from reportlab.pdfgen import canvas


SCRIPT = Path(__file__).resolve()
ROOT = SCRIPT.parents[2]
MODEL = "07_01_affective_polarization_all_cases_v4_EDU3_HC1"
WEIGHT = "demographic_weighted"
STUDIES = {"DEU_2021": "Deutschland", "AUT_2017": "Österreich", "GRC_2019": "Griechenland"}
MEASURES = {
    "WCD": "Nächststehende Partei, übrige Parteien nach Stimmenanteilen gewichtet",
    "UCD": "Nächststehende Partei, übrige Parteien gleich gewichtet",
    "WVD": "Gewählte Partei, übrige Parteien nach Stimmenanteilen gewichtet",
}
DIRECTIONS = ("profile_to_ap", "ap_to_profile")
CONTROL_SET = {
    "gender_female", "age_clean", "left_right_clean", "education_recodedHigh",
    "rural_largecity", "education_recodedLow",
}
QUANTILES = ("conf_low", "conf_low50", "conf_high50", "conf_high")
COLUMNS = (
    "study", "direction", "acronym", "n", "profile_class", "profile_label", "reference_class",
    "reference_label", "controls", "inference", "weight_mode", "estimate", *QUANTILES,
)

STYLE = {
    "DEU": [("#176C56", "circle"), ("#AC4418", "diamond"), ("#586977", "square")],
    "AUT": [("#586977", "square"), ("#207C9D", "circle"), ("#174F8A", "diamond"), ("#99570B", "triangle")],
    "GRC": [("#176C56", "circle"), ("#586977", "square"), ("#99570B", "triangle")],
}
WIDTH, LEFT, RIGHT = 628, 15, 613
TEXT, MUTED, RULE = "#1D2D3A", "#405461", "#C1CBD0"
GRID, BAND, STRIPE = "#D7DFE2", "#EEF2F3", "#F6F8F8"
FOOTER = (
    "Die beiden Spalten zeigen die Modellrichtungen getrennt. Kontrollvariablen sind Geschlecht, Alter, "
    "Bildung (niedrig und hoch gegenüber mittel), Großstadtwohnsitz und Links-Rechts-Selbsteinstufung. "
    "Die Intervalle beruhen auf HC1-Standardfehlern."
)


def read_csv(path):
    with path.open(encoding="utf-8-sig", newline="") as stream:
        return list(csv.DictReader(stream))


def model_rows(root):
    """Wähle die beiden Modellrichtungen und verbinde ihre Ergebniszeilen mit der passenden Diagnostik."""
    tables = root / "outputs" / "tables" / MODEL / "combined"
    diagnostics = root / "outputs" / "diagnostics" / MODEL / "02_all_model_diagnostics.csv"

    def selected(row):
        return row["weight_mode"] == WEIGHT and row["acronym"] in MEASURES and row["study"] in STUDIES

    details = {}
    for row in read_csv(diagnostics):
        if selected(row):
            key = row["study"], row["acronym"], row["direction"]
            if key in details:
                raise ValueError(f"Doppelte Modelldiagnostik für {key}.")
            details[key] = row
    sources = (
        ("profile_to_ap", "01_all_profile_to_ap_contrasts.csv", "difference"),
        ("ap_to_profile", "03_all_probability_changes_1sd.csv", "probability_change_1sd"),
    )
    combined = []
    for direction, filename, estimate in sources:
        for row in read_csv(tables / filename):
            if selected(row):
                diag = details[row["study"], row["acronym"], direction]
                if direction == "profile_to_ap" and row["reference_class"] != diag["reference_class"]:
                    raise ValueError(f"Widersprüchliche Referenzklasse für {row['study']}.")
                entry = {**diag, **row, "direction": direction, "estimate": row[estimate]}
                combined.append({field: entry[field] for field in COLUMNS})
    return combined


def single(values):
    result = set(values)
    if len(result) != 1:
        raise ValueError(f"Einen gemeinsamen Wert erwartet, gefunden: {result}")
    return result.pop()


def check_rows(rows, study):
    n_profiles = len(STYLE[study[:3]])
    focus = [r for r in rows if r["study"] == study]
    reference = int(single(r["reference_class"] for r in focus))
    profiles = {i: single(r["profile_label"] for r in focus if int(r["profile_class"]) == i)
                for i in range(1, n_profiles + 1)}
    if profiles[reference] != single(r["reference_label"] for r in focus):
        raise ValueError(f"Referenzprofil und Referenzbezeichnung stimmen in {study} nicht überein.")
    result = {}
    for row in focus:
        key = (row["direction"], row["acronym"], int(row["profile_class"]))
        if key in result:
            raise ValueError(f"Doppelte Schätzung für {study}, {key}.")
        if (row["weight_mode"] != WEIGHT or row["inference"] != "HC1_sandwich"
                or set(row["controls"].split(" | ")) != CONTROL_SET):
            raise ValueError(f"Abweichende Modellspezifikation für {study}, {key}.")
        values = [float(row[q]) for q in QUANTILES]
        if (not all(math.isfinite(x) for x in [*values, float(row["estimate"])])
                or values != sorted(values) or int(row["n"]) < 1):
            raise ValueError(f"Ungültige Schätzung, Fallzahl oder Intervalle für {study}, {key}.")
        result[key] = row
    expected = {(direction, measure, index) for direction in DIRECTIONS for measure in MEASURES
                for index in profiles if direction == "ap_to_profile" or index != reference}
    if set(result) != expected:
        raise ValueError(f"Fehlende oder unerwartete Schätzungen für {study}: {set(result) ^ expected}")
    return profiles, reference, result


def font_directories():
    directories = [
        Path("/System/Library/Fonts/Supplemental"), Path("/Library/Fonts"), Path.home() / "Library/Fonts",
        Path("/usr/share/fonts"), Path("/usr/local/share/fonts"), Path.home() / ".local/share/fonts",
        Path.home() / ".fonts",
    ]
    if os.name == "nt":
        directories.insert(0, Path(os.environ["WINDIR"]) / "Fonts")
        if os.environ.get("LOCALAPPDATA"):
            directories.append(Path(os.environ["LOCALAPPDATA"]) / "Microsoft/Windows/Fonts")
    return directories


def register_fonts(custom):
    """Eigene Server-/Desktop-Schriften lokal laden. Keine Schrift wird mit dem Paket verteilt."""
    directories = [custom] if custom else font_directories()
    if not custom and shutil.which("fc-match"):
        for family in ("Arial", "Liberation Sans"):
            found = subprocess.run(["fc-match", "-f", "%{file}", family], capture_output=True,
                                   text=True, check=False)
            if found.stdout.strip():
                directories.append(Path(found.stdout.strip()).parent)
    files = {}
    for directory in directories:
        if directory.is_dir():
            for path in sorted(directory.rglob("*")):
                if path.suffix.casefold() == ".ttf":
                    files.setdefault(path.name.casefold(), path)
    options = [
        ("Arial", [("arial.ttf",), ("arial bold.ttf", "arialbd.ttf", "arial-bold.ttf"),
                   ("arial italic.ttf", "ariali.ttf", "arial-italic.ttf")]),
        ("Liberation Sans", [("liberationsans-regular.ttf",), ("liberationsans-bold.ttf",),
                             ("liberationsans-italic.ttf",)]),
    ]
    for family, styles in options:
        matches = [next((files[name] for name in names if name in files), None) for names in styles]
        if all(matches):
            for alias, file in zip(("R", "B", "I"), matches):
                pdfmetrics.registerFont(TTFont(alias, str(file)))
            return family
    raise FileNotFoundError("Arial oder Liberation Sans in Regular, Bold und Italic als TTF erforderlich. "
                            "Einen lokalen Ordner gegebenenfalls mit --schriftordner angeben.")


def width(text, size, font="R"):
    return pdfmetrics.stringWidth(text, font, size)


def wrap(text, length, size):
    lines = [""]
    for word in text.split():
        trial = (lines[-1] + " " + word).strip()
        if lines[-1] and width(trial, size) > length:
            lines.append(word)
        else:
            lines[-1] = trial
    return lines


class Drawing:
    """Koordinaten in Punkten, mit Ursprung oben links."""
    def __init__(self, path, title, height):
        self.height = height
        self.pdf = canvas.Canvas(str(path), pagesize=(WIDTH, math.ceil(height)),
                                 pageCompression=1, invariant=1)
        self.pdf.setTitle(title)
        self.pdf.setAuthor("Lukas Brenner")
        self.pdf.setLineCap(1)

    def text(self, x, y, label, size, font="R", colour=TEXT, align="left"):
        self.pdf.setFont(font, size)
        self.pdf.setFillColor(HexColor(colour))
        if align == "center":
            x -= width(label, size, font) / 2
        elif align == "right":
            x -= width(label, size, font)
        self.pdf.drawString(x, self.height - y, label)

    def line(self, x1, y1, x2, y2, colour=RULE, weight=0.6):
        self.pdf.setStrokeColor(HexColor(colour))
        self.pdf.setLineWidth(weight)
        self.pdf.line(x1, self.height - y1, x2, self.height - y2)

    def rect(self, x, y, length, height, colour):
        self.pdf.setFillColor(HexColor(colour))
        self.pdf.rect(x, self.height - y - height, length, height, stroke=0, fill=1)

    def marker(self, x, y, shape, colour, filled, radius):
        y = self.height - y
        self.pdf.setFillColor(HexColor(colour if filled else "#FFFFFF"))
        self.pdf.setStrokeColor(HexColor(colour))
        self.pdf.setLineWidth(1)
        if shape == "circle":
            self.pdf.circle(x, y, radius, stroke=1, fill=1)
        elif shape == "square":
            self.pdf.rect(x - radius * .88, y - radius * .88, radius * 1.76, radius * 1.76, stroke=1, fill=1)
        else:
            if shape == "diamond":
                vertices = [(0, 1.23), (1.13, 0), (0, -1.23), (-1.13, 0)]
            else:
                vertices = [(0, 1.17), (1.05, -.88), (-1.05, -.88)]
            path = self.pdf.beginPath()
            path.moveTo(x + radius * vertices[0][0], y + radius * vertices[0][1])
            for dx, dy in vertices[1:]:
                path.lineTo(x + radius * dx, y + radius * dy)
            path.close()
            self.pdf.drawPath(path, stroke=1, fill=1)

    def close(self):
        self.pdf.showPage()
        self.pdf.save()


AREAS = [(105, 329), (374, 600)]
LIMITS = [(-3.2, 4.2), (-16, 16)]
TICKS = [range(-3, 5), range(-15, 16, 5)]


def coordinate(value, panel):
    left, right = AREAS[panel]
    minimum, maximum = LIMITS[panel]
    if not minimum <= value <= maximum:
        raise ValueError(f"{value} liegt außerhalb der Buchachse [{minimum}, {maximum}].")
    return left + (right - left) * (value - minimum) / (maximum - minimum)


def draw_axis(drawing, panel, top, bottom):
    for value in TICKS[panel]:
        x = coordinate(value, panel)
        drawing.line(x, top, x, bottom, "#768B94" if value == 0 else GRID, 1 if value == 0 else .5)
        drawing.text(x, bottom + 12, str(value).replace("-", "−"), 9.2, colour=MUTED, align="center")
    drawing.line(AREAS[panel][0], bottom, AREAS[panel][1], bottom)


def draw_interval(drawing, panel, y, row, colour, shape):
    # Die Änderung der Profilwahrscheinlichkeit liegt als Anteil vor und wird in Prozentpunkten abgetragen.
    factor = 100 if panel == 1 else 1
    low, low50, high50, high = [float(row[key]) * factor for key in QUANTILES]
    point = float(row["estimate"]) * factor
    drawing.line(coordinate(low, panel), y, coordinate(high, panel), y, colour, .9)
    drawing.line(coordinate(low50, panel), y, coordinate(high50, panel), y, colour, 2.7)
    drawing.marker(coordinate(point, panel), y, shape, colour, low > 0 or high < 0, 2.6)


def draw_country(directory, study, profiles, reference, results):
    code = study[:3]
    country = STUDIES[study]
    styles = STYLE[code]
    path = directory / f"fig-reg-ap-{code.lower()}.pdf"
    profile_lines = {i: wrap(name, 244, 10.4) for i, name in profiles.items()}
    row_heights = [max(len(profile_lines[i]) for i in pair if i in profiles) * 12 + 5
                   for pair in [(1, 2), (3, 4)]]
    footer_lines = wrap(FOOTER, RIGHT - LEFT, 9.8)
    block_height = 18 + 22 * len(profiles) + 23
    height = 78 + sum(row_heights) + 16 + 27 + len(MEASURES) * block_height + 9 + 28 + len(footer_lines) * 12.9 + 2
    drawing = Drawing(path, country + " | Affektive Polarisierung", height)
    drawing.text(LEFT, 22, country + " · " + study[-4:], 11, "B", MUTED)
    drawing.text(LEFT, 49, "Affektive Polarisierung und Profilzugehörigkeit", 21, "B")
    drawing.text(LEFT, 67, "Fixed-Parameter-Two-Step-Verfahren · demografisch gewichtet", 10, colour=MUTED)

    y = 78
    for start, row_height in zip((1, 3), row_heights):
        for index in range(start, min(start + 2, len(profiles) + 1)):
            base = LEFT + (index - start) * 303
            colour, shape = styles[index - 1]
            drawing.marker(base + 4, y + 9, shape, colour, True, 3.8)
            drawing.text(base + 13, y + 12, code + str(index), 10, "B", colour)
            for k, line in enumerate(profile_lines[index]):
                drawing.text(base + 48, y + 12 + k * 12, line, 10.4)
        y += row_height
    drawing.line(LEFT, y + 3, RIGHT, y + 3)
    y += 16
    headings = [
        ("(a) Unterschied in der Polarisierung", f"Gegenüber {code}{reference} · Skalenpunkte"),
        ("(b) Änderung der Profilwahrscheinlichkeit", "Bei +1 Standardabweichung · Prozentpunkte"),
    ]
    for (left, right), (title, units) in zip(AREAS, headings):
        middle = (left + right) / 2
        drawing.text(middle, y + 3, title, 11.4, "B", align="center")
        drawing.text(middle, y + 17, units, 9.5, colour=MUTED, align="center")
    y += 27

    for measure, description in MEASURES.items():
        n = single(r["n"] for (direction, key, index), r in results.items() if key == measure)
        drawing.rect(LEFT, y, RIGHT - LEFT, 18, BAND)
        drawing.text(LEFT + 5, y + 12.6, measure + " · " + description, 10.4, "B")
        drawing.text(RIGHT - 5, y + 12.6, "N = " + format(int(n), ",").replace(",", "."), 9.7,
                     colour=MUTED, align="right")
        y += 18
        for index in profiles:
            if index % 2 == 0:
                drawing.rect(LEFT, y + (index - 1) * 22, RIGHT - LEFT, 22, STRIPE)
        for panel in range(2):
            draw_axis(drawing, panel, y, y + len(profiles) * 22)
        for index in profiles:
            middle = y + (index - .5) * 22
            colour, shape = styles[index - 1]
            drawing.marker(LEFT + 7, middle, shape, colour, True, 3)
            drawing.text(LEFT + 18, middle + 4, code + str(index), 10.4, "B", colour)
            for panel, direction in enumerate(DIRECTIONS):
                if panel == 0 and index == reference:
                    zero = coordinate(0, panel)
                    drawing.rect(zero - 25, middle - 6, 50, 12, STRIPE if index % 2 == 0 else "#FFFFFF")
                    drawing.text(zero, middle + 3, "Referenz", 9, "I", MUTED, "center")
                else:
                    draw_interval(drawing, panel, middle, results[direction, measure, index], colour, shape)
        y += len(profiles) * 22 + 23

    drawing.line(LEFT, y - 4, RIGHT, y - 4)
    y += 9
    drawing.line(LEFT, y - 3, LEFT + 26, y - 3, TEXT, .9)
    drawing.line(LEFT + 7, y - 3, LEFT + 19, y - 3, TEXT, 2.7)
    drawing.marker(LEFT + 13, y - 3, "circle", TEXT, True, 2.4)
    drawing.text(LEFT + 34, y, "Punkt = Schätzwert, dicke Linie = mittlere 50 %, dünne Linie = 95 % der simulierten Werte.",
                 9.65, colour=MUTED)
    y += 14
    drawing.marker(LEFT + 13, y - 3, "circle", TEXT, False, 2.8)
    drawing.text(LEFT + 34, y, "Offenes Symbol = das 95-%-Intervall schließt null ein.", 9.65, colour=MUTED)
    y += 14
    for line in footer_lines:
        drawing.text(LEFT, y, line, 9.8, colour=MUTED)
        y += 12.9
    drawing.close()
    return path.name


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--daten", choices=["modell", "referenz"], default="modell")
    parser.add_argument("--wurzel", type=Path, default=ROOT, help="Arbeitskopie mit den Modelloutputs aus rq3-13.")
    parser.add_argument("--ausgabe", type=Path, help="Zielordner, Standard: figures/manuscript/freigegeben.")
    parser.add_argument("--schriftordner", type=Path, help="Optionaler Ordner mit den drei lokalen TTF-Schriften.")
    args = parser.parse_args()
    output = args.ausgabe or args.wurzel / "figures/manuscript/freigegeben"
    rows = (model_rows(args.wurzel) if args.daten == "modell"
            else read_csv(SCRIPT.with_name("ap_schaetzwerte.csv")))
    family = register_fonts(args.schriftordner)
    print(f"Daten: {args.daten}; Schriftfamilie: {family}")
    if family != "Arial":
        print("Liberation Sans ersetzt Arial. Schätzwerte und Intervalle sind identisch; "
              "die Glyphen können im Druck abweichen.", file=sys.stderr)
    output.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix="ap-", dir=output) as temp:
        staging = Path(temp)
        names = [draw_country(staging, study, *check_rows(rows, study)) for study in STUDIES]
        for name in names:
            (staging / name).replace(output / name)
            print(output / name)


if __name__ == "__main__":
    main()
