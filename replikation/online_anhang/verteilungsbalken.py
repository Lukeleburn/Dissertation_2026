"""Swissplots nach Paul Musgrave für S7–S10, S13–S16 und S19–S22.

Die Darstellung entspricht den Optionen intense und totals von swissplot 0.7.1.
PDF und Einzelgrafiken verwenden dieselbe Zeichenfunktion und dieselben Tabellen.
"""

import csv
from functools import lru_cache
from math import isclose
from pathlib import Path

from reportlab.lib.colors import HexColor
from reportlab.lib.pagesizes import A4, landscape
from reportlab.pdfbase.pdfmetrics import registerFont, stringWidth
from reportlab.pdfbase.ttfonts import TTFont


TABLES = Path(__file__).resolve().parent.parent / "outputs/tables"
DISTRIBUTIONS = TABLES / "descriptives/DESCRIPTIVES_BLOCKS_ITEMS_DE_v7_scaled_midpoint_final"
PROFILES = TABLES / "tidylpa_scaled_midpoint/plots"

# Reihenfolge von oben nach unten wie in den ursprünglichen Blockabbildungen (05_A).
PROFILE_ORDER = {
    "DEU_2021": ("pragmatisch geneigte Grauzone", "exklusionistisch neigende Populisten",
                 "anti-populistische Pragmatiker"),
    "AUT_2017": ("exklusionistisch und anti-elitär geneigte Grauzone",
                 "anti-elitäre und exklusionistische Minimalpragmatiker",
                 "anti-anti-elitäre Minimalpragmatiker", "anti-exklusionistische Minimalpragmatiker"),
    "GRC_2019": ("populistisch geneigte Grauzone", "exklusionistisch geneigte und anti-pragmatische Populisten",
                 "Pragmatisten"),
}
PALETTE = ("#a40e4c", "#f3b6c6", "#C4CED1", "#7ccba2", "#0b6e4f")
INK = "#182b36"
SUB = "#445b63"


@lru_cache(maxsize=None)
def _data(study):
    """Prozentwerte und ungewichtetes Profil-N aus denselben gespeicherten Analysen."""
    check = PROFILES / f"lpa_summary_{study}_unweighted.csv"
    sizes = DISTRIBUTIONS / study / f"DESCRIPTIVES_{study}_profil_n.csv"
    def profile_counts(path):
        with path.open(encoding="utf-8", newline="") as stream:
            return {row["class_label"]: int(row["n"]) for row in csv.DictReader(stream)}
    counts = profile_counts(sizes if sizes.is_file() else check)
    if sizes.is_file() and check.is_file() and counts != profile_counts(check):
        raise ValueError(f"Verschiedene Profilgrößen in 01.16 und rq3-04 für {study}")
    path = DISTRIBUTIONS / study / f"DESCRIPTIVES_{study}_demographic_weighted_pct.csv"
    return counts, _read_items(path, study, counts)


def _read_items(path, study, counts):
    items = {}
    with path.open(encoding="utf-8", newline="") as f:
        for row in csv.DictReader(f):
            block = int(row["block"].split(":")[0].split()[-1])
            title = row["item_question"]
            # Das exportierte Facettenlabel enthält die vollständige Antwortskala
            # in semantischer Reihenfolge, auch wenn eine Kategorie unbelegt ist.
            categories = " | ".join(row["item_facet"].splitlines()[1:]).split(" | ")
            scale, profiles = items.setdefault((block, title), (categories, {}))
            values = profiles.setdefault(row["lpa_class_label"], {})
            category = row["response"]
            pct = float(row["pct"])
            if (row["election_study_id"] != study or scale != categories or category not in scale
                    or category in values or not 0 <= pct <= 100
                    or not isclose(pct, 100 * float(row["share"]), abs_tol=1e-8)):
                raise ValueError(f"Ungültige Verteilung: {study}, {title}, {category}")
            values[category] = pct

    if set(counts) != set(PROFILE_ORDER[study]):
        raise ValueError(f"Uneinheitliche Profilzuordnung: {study}")
    for (_, title), (scale, profiles) in items.items():
        if len(scale) not in (4, 5) or set(profiles) != set(counts):
            raise ValueError(f"Fehlendes Profil oder unbekannte Skala: {study}, {title}")
        if any(not isclose(sum(values.values()), 100, abs_tol=1e-8) for values in profiles.values()):
            raise ValueError(f"Antwortanteile summieren sich nicht zu 100 Prozent: {study}, {title}")
    return items


@lru_cache(maxsize=None)
def _aggregated(study, folder):
    """Aggregierte Daten für die reine Grafikprobe ohne individuelle CSES-Fälle."""
    path = folder / f"Einstellungen_{study}.csv"
    counts, valid = {}, {}
    with path.open(encoding="utf-8", newline="") as f:
        for row in csv.DictReader(f):
            profile = row["lpa_class_label"]
            key = row["item_question"], profile
            n, size = int(row["n_gueltig"]), int(row["n_profil"])
            if not (0 < n <= size and counts.setdefault(profile, size) == size
                    and valid.setdefault(key, n) == n):
                raise ValueError(f"Widersprüchliche Fallzahl in {path}")
    return valid, _read_items(path, study, counts)


BLOCKS = ["Politische Involviertheit", "Einstellungen zum politischen System",
          "Wirtschaft und Verteilung", "Zuwanderung und nationale Zugehörigkeit"]
ITEMS = {
    "Interne politische Wirksamkeit": "Ich traue mir zu, die wichtigsten politischen Fragen meines Landes zu verstehen.",
    "Politisches Interesse": "Wie sehr interessieren Sie sich für Politik?",
    "Politische Mediennutzung": "Wie aufmerksam verfolgen Sie politische Nachrichten?",
    "Bewertung der Regierungsleistung": "Wie beurteilen Sie die Arbeit der Regierung?",
    "Starker Führer auch bei Regelbruch": "Ein starker politischer Führer ist gut für das Land, auch wenn er Regeln bricht.",
    "Zufriedenheit mit der Demokratie": "Wie zufrieden sind Sie mit dem Funktionieren der Demokratie?",
    "Einschätzung der wirtschaftlichen Lage": "Wie hat sich die Wirtschaftslage des Landes in den vergangenen zwölf Monaten verändert?",
    "Einwanderung als gut für die Wirtschaft": "Einwanderung ist gut für die Wirtschaft des Landes.",
    "Staatliche Verringerung von Einkommensunterschieden": "Der Staat sollte die Einkommensunterschiede verringern.",
    "Großeltern im Land geboren": "Wie wichtig ist es für die nationale Zugehörigkeit, dass die Großeltern im Land geboren wurden?",
    "Einwanderung erhöht Kriminalität": "Einwanderung erhöht die Kriminalität.",
    "Landessprache sprechen, um wirklich dazuzugehören": "Wie wichtig ist es für die nationale Zugehörigkeit, die Landessprache zu sprechen?",
}
LABELS = {
    "pragmatisch geneigte Grauzone": ("pragmatisch geneigte Grauzone",),
    "exklusionistisch neigende Populisten": ("exklusionistisch geneigte Populisten",),
    "anti-populistische Pragmatiker": ("anti-populistische Pragmatiker",),
    "exklusionistisch und anti-elitär geneigte Grauzone": ("exklusionistisch und anti-elitär", "geneigte Grauzone"),
    "anti-elitäre und exklusionistische Minimalpragmatiker": ("anti-elitäre und exklusionistische", "Minimalpragmatiker"),
    "anti-anti-elitäre Minimalpragmatiker": ("anti-anti-elitäre Minimalpragmatiker",),
    "anti-exklusionistische Minimalpragmatiker": ("anti-exklusionistische", "Minimalpragmatiker"),
    "populistisch geneigte Grauzone": ("populistisch geneigte Grauzone",),
    "exklusionistisch geneigte und anti-pragmatische Populisten": ("exklusionistisch geneigte und", "anti-pragmatische Populisten"),
    "Pragmatisten": ("Pragmatisten",),
}

URL = "https://github.com/profmusgrave/swissplot"
W, H = landscape(A4)
LEFT, RIGHT = 30, W - 30
LINK, RULE, WHITE = "#175E63", "#B9C8C8", "#FFFFFF"
L1, L2, GRAY, R2, R1 = PALETTE
# Die graue Skalenmitte und die beiden farbigen Seiten haben denselben Maßstab.
N_X, MIDDLE, ZERO, UNIT = 223, 246, 559, 2.13
MIN_LABEL = 12
STUDIES = {"DEU_2021": ("Deutschland", 7), "AUT_2017": ("Österreich", 13),
           "GRC_2019": ("Griechenland", 19)}
BAR_BLOCKS = {start+i: i+1 for _, start in STUDIES.values() for i in range(4)}


def _fonts():
    # Der Online-Anhang verwendet Arial. Auf Systemen ohne Arial genügt Helvetica.
    for directory in (Path("/System/Library/Fonts/Supplemental"), Path("C:/Windows/Fonts")):
        files = (("Arial", "Arial Bold", "Arial Italic") if directory.name == "Supplemental"
                 else ("arial", "arialbd", "ariali"))
        if all((directory / f"{f}.ttf").is_file() for f in files):
            names = ("SwissSans", "SwissBold", "SwissItalic")
            for alias, file in zip(names, files):
                registerFont(TTFont(alias, str(directory / f"{file}.ttf")))
            return names
    return "Helvetica", "Helvetica-Bold", "Helvetica-Oblique"


REG, BOLD, ITALIC = _fonts()


@lru_cache(maxsize=None)
def _valid_counts(study):
    """Ungewichtete gültige Antworten pro Frage und Profil. Profil-N dient nur der Prüfung."""
    counts, questions = _data(study)
    path = DISTRIBUTIONS / study / f"DESCRIPTIVES_{study}_unweighted_pct.csv"
    totals, sums = {}, {}
    with path.open(encoding="utf-8", newline="") as src:
        for row in csv.DictReader(src):
            key = row["item_question"], row["lpa_class_label"]
            n = int(row["n_total"])
            if row["election_study_id"] != study or totals.setdefault(key, n) != n:
                raise ValueError(f"Widersprüchliche Fallzahl für {study}, {key}")
            sums[key] = sums.get(key, 0) + int(row["n"])
    expected = {(title, profile) for _, title in questions for profile in counts}
    if set(totals) != expected or sums != totals or any(
        not 0 < n <= counts[profile] for (_, profile), n in totals.items()
    ):
        raise ValueError(f"Ungültige Fallzahlen in {path}")
    return totals


def _pct(value):
    return f"{value:.1f}".replace(".", ",")


class _Plot:
    """Positionen in Punkten ab der linken oberen Ecke der A4-Querformatseite."""

    def __init__(self, canvas, study, valid):
        self.c = canvas
        self.study = study
        self.valid = valid

    def text(self, x, y, label, size, font=REG, color=INK, anchor="left"):
        span = stringWidth(label, font, size)
        x -= span * {"left": 0, "center": .5, "right": 1}[anchor]
        if x < 15 or x + span > W - 16:
            raise ValueError(f"Text außerhalb des Satzspiegels: {label}")
        self.c.setFillColor(HexColor(color))
        self.c.setFont(font, size)
        self.c.drawString(x, H - y, label)
        return span

    def line(self, x, y, x2, y2, color=RULE, sw=.6):
        self.c.setLineWidth(sw)
        self.c.setStrokeColor(HexColor(color))
        self.c.line(x, H - y, x2, H - y2)

    def rect(self, x, y, w, h, color):
        self.c.setFillColor(HexColor(color))
        self.c.rect(x, H - y - h, w, h, fill=1, stroke=0)

    def legend_pair(self, keys, colors, edge, y, left):
        size, gap = 9.35, 13
        length = sum(stringWidth(s, REG, size) + 11 for s in keys) + gap
        x = edge - length if left else edge
        for key, color in zip(keys, colors):
            self.rect(x, y - 7, 7.3, 7.3, color)
            x += 11 + self.text(x + 11, y, key, size, REG, SUB) + gap
        return length

    def row(self, profile, title, values, y, height):
        label = LABELS[profile]
        for j, s in enumerate(label):
            span = self.text(LEFT, y + 3.25 + (j - (len(label) - 1) / 2) * 10.6, s, 9.7)
            if span > 166:
                raise ValueError(f"Profilname zu breit: {s}")
        count = self.valid[title, profile]
        self.text(N_X, y + 3.2, f"{count:,}".replace(",", "."), 9.2, REG, SUB, "right")

        # Die beiden äußersten Antwortstufen beginnen an der gemeinsamen Nulllinie.
        low, near_low, near_high, high = values[0], values[1], values[-2], values[-1]
        left, right = low + near_low, near_high + high
        xl, xr = ZERO - UNIT * left, ZERO + UNIT * right
        ty = y - height / 2
        for start, value, color in ((-left, near_low, L2), (-low, low, L1),
                                    (0, high, R1), (high, near_high, R2)):
            if not value:
                continue
            pos = ZERO + UNIT * start
            self.rect(pos, ty, value * UNIT, height, color)
            if value >= MIN_LABEL:
                dark = color in (R1, L1)
                self.text(pos + UNIT * value / 2, y + 3.2, _pct(value), 9.2,
                          BOLD if dark else REG, WHITE if dark else INK, "center")
        for pos, u, v in ((ZERO - low * UNIT, low, near_low), (ZERO + high * UNIT, high, near_high)):
            if min(u, v) > .45:
                self.line(pos, ty, pos, ty + height, WHITE, .42)

        a = self.text(xl - 4, y + 3.5, _pct(left) + " %", 10.2, BOLD, L1, "right")
        self.text(xr + 4, y + 3.5, _pct(right) + " %", 10.2, BOLD, R1)
        if len(values) == 5:
            middle = values[2]
            self.rect(MIDDLE, ty, UNIT * middle, height, GRAY)
            end = MIDDLE + UNIT * middle
            label_width = self.text(end + 4, y + 3.3, _pct(middle) + " %", 9.7, BOLD, SUB)
            if end + label_width + 15 >= xl - a:
                raise ValueError(f"Zu wenig Abstand zwischen Prozentwerten: {title}, {profile}")
            if xl - a - end - label_width > 27:
                self.line(end + label_width + 10, y, xl - a - 10, y, "#DBE2E3", .45)
        else:
            self.line(MIDDLE, y, xl - a - 10, y, "#DBE2E3", .45)

    def panel(self, title, scale, profiles, top):
        self.text(LEFT, top + 17, ITEMS[title], 12.6, BOLD)
        y = top + 36
        self.text(LEFT, y, "Demokratieprofil", 9.15, BOLD, SUB)
        self.text(N_X, y, "n", 9.8, ITALIC, SUB, "right")
        key = [k.removesuffix(" geworden") for k in scale]
        lw = self.legend_pair([key[1], key[0]], [L2, L1], ZERO - 10, y, True)
        self.legend_pair([key[-1], key[-2]], [R1, R2], ZERO + 10, y, False)
        if len(scale) == 5:
            self.rect(MIDDLE, y - 7, 7.3, 7.3, GRAY)
            mw = self.text(MIDDLE + 11, y, scale[2], 9.35, REG, SUB)
            if MIDDLE + 11 + mw + 6 >= ZERO - 10 - lw:
                raise ValueError(f"Legende zu breit: {title}")
        start, height = top + 43, 104
        order = PROFILE_ORDER[self.study]
        step = height / len(order)
        for j, profile in enumerate(order):
            shares = [profiles[profile].get(k, 0.) for k in scale]
            self.row(profile, title, shares, start + (j + .5) * step, 18.5 if len(order) == 3 else 15.7)
        self.line(ZERO, start, ZERO, start + height, "#35494C", .57)
        if len(scale) == 5:
            self.line(MIDDLE, start, MIDDLE, start + height, "#87999C", .5)

    def heading(self, block, navigation):
        land, start = STUDIES[self.study]
        self.text(LEFT, 26, f"Abbildung S{start + block - 1}", 11, BOLD, LINK)
        self.text(146, 26, f"{land} {self.study[-4:]}   ·   Kapitel 9", 10, REG, SUB)
        self.text(LEFT, 52, BLOCKS[block - 1], 20, BOLD)
        targets = []
        if navigation:
            cursor = RIGHT
            for key, (country, first) in reversed(list(STUDIES.items())):
                number = first + block - 1
                active = key == self.study
                width = self.text(cursor, 28, f"{country}  S{number}", 10,
                                  BOLD if active else REG, INK if active else LINK, "right")
                if active:
                    self.line(cursor - width, 33, cursor, 33, LINK, 1.4)
                else:
                    targets.append(((cursor - width - 4, H - 35, cursor + 3, H - 14), number))
                cursor -= width + 20
        return targets

    def note(self, navigation):
        self.text(LEFT, 547, "Die farbigen Prozentwerte fassen jeweils zwei Antwortstufen zusammen. "
                  "Bei fünf Stufen zeigt der graue Balken die mittlere Antwort.", 9.3, REG, SUB)
        self.text(LEFT, 561, "CSES 5   ·   Fragen sinngemäß. Demografisch gewichtete Anteile je Profil. "
                  f"Einzelwerte ab {MIN_LABEL} % im Balken. n = gültige Antworten, ungewichtet.", 9.3, REG, SUB)
        width = self.text(RIGHT, 561, "Nach Paul Musgrave, swissplot 0.7.1", 9.3, BOLD, LINK, "right")
        if navigation:
            self.c.linkURL(URL, (RIGHT - width, H - 565, RIGHT, H - 549), thickness=0)


def draw_bars(c, study, block, *, navigation=True, aggregates=None):
    """Zeichnet drei Items. Liefert die Linkflächen und S-Nummern der anderen Länder."""
    if aggregates is None:
        _, questions = _data(study)
        valid = _valid_counts(study)
    else:
        valid, questions = _aggregated(study, aggregates)
    plot = _Plot(c, study, valid)
    panels = sorted((title, *val) for (group, title), val in questions.items() if group == block)
    if len(panels) != 3:
        raise ValueError(f"Erwartet werden drei Items in {study}, Block {block}")
    c.saveState()
    targets = plot.heading(block, navigation)
    for i, (title, scale, profiles) in enumerate(panels):
        top = 65 + i * 159
        plot.line(LEFT, top, RIGHT, top, LINK if not i else RULE, .95 if not i else .55)
        plot.panel(title, scale, profiles, top)
    plot.note(navigation)
    c.restoreState()
    return targets
