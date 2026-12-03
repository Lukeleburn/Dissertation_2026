"""Gestapelte Balken für die Online-Abbildungen S7–S10, S13–S16 und S19–S22."""

import csv
from functools import lru_cache
from math import isclose
from pathlib import Path

from reportlab.lib.colors import HexColor
from reportlab.pdfbase.pdfmetrics import stringWidth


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
PALETTE = ("#a40e4c", "#f3b6c6", "#d9d9d9", "#7ccba2", "#0b6e4f")
INK = "#182b36"
SUB = "#445b63"


@lru_cache(maxsize=None)
def _data(study):
    """Prozentwerte und ungewichtetes Profil-N aus denselben gespeicherten Analysen."""
    with (PROFILES / f"lpa_summary_{study}_unweighted.csv").open(encoding="utf-8", newline="") as f:
        counts = {row["class_label"]: int(row["n"]) for row in csv.DictReader(f)}
    items = {}
    with (DISTRIBUTIONS / study / f"DESCRIPTIVES_{study}_demographic_weighted_pct.csv").open(
        encoding="utf-8", newline=""
    ) as f:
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
    return counts, items


def _lines(value, width, size):
    lines = [""]
    for word in value.split():
        candidate = (lines[-1] + " " + word).strip()
        if lines[-1] and stringWidth(candidate, "Sans", size) > width:
            lines.append(word)
        else:
            lines[-1] = candidate
    return lines


def _legend(c, scale, colors, left, right, top):
    size = 9.3
    widths = [stringWidth(label, "Sans", size) + 12 for label in scale]
    keys = list(zip(scale, colors, widths))
    lines = [keys] if sum(widths) + 9 * (len(keys) - 1) <= right - left else [keys[:3], keys[3:]]
    y = top
    for line in lines:
        x = left
        for label, color, width in line:
            c.setFillColor(HexColor(color))
            c.rect(x, y - .2, 7.4, 7.4, fill=1, stroke=0)
            c.setFont("Sans", size)
            c.setFillColor(HexColor(INK))
            c.drawString(x + 11, y, label)
            x += width + 9
        if x - 9 > right + 1:
            raise ValueError("Zu wenig Platz für die Antwortskala")
        y -= 13


def _panel(c, left, bottom, right, top, title, scale, profiles, counts, order):
    colors = PALETTE if len(scale) == 5 else (PALETTE[0], PALETTE[1], PALETTE[3], PALETTE[4])
    c.setFont("SansBold", 12)
    c.setFillColor(HexColor(INK))
    c.drawString(left, top - 12, title)
    _legend(c, scale, colors, left, right, top - 31)

    x0 = left + 164
    bar_width = right - x0
    chart_top = top - 55
    chart_bottom = bottom + 19
    row_height = (chart_top - chart_bottom) / len(order)
    bar_height = min(26, .60 * row_height)
    c.setFont("Sans", 9)
    c.setLineWidth(.4)
    for tick in (0, 25, 50, 75, 100):
        x = x0 + tick / 100 * bar_width
        c.setStrokeColor(HexColor("#d9ddde"))
        c.line(x, chart_bottom, x, chart_top)
        c.setFillColor(HexColor(SUB))
        # Die äußeren Achsenwerte bleiben innerhalb der Seitenränder.
        draw = c.drawString if tick == 0 else c.drawRightString if tick == 100 else c.drawCentredString
        draw(x, chart_bottom - 10, f"{tick} %")

    for i, profile in enumerate(order):
        mid = chart_top - (i + .5) * row_height
        label = profile.replace("exklusionistisch neigende Populisten", "exklusionistisch geneigte Populisten")
        lines = _lines(label, x0 - left - 9, 9.1)
        n_label = "n = " + format(counts[profile], ",").replace(",", ".")
        line_height = 10.3
        if (len(lines) + 1) * line_height > row_height:
            raise ValueError(f"Zu wenig Platz für Profilbeschriftung: {profile}")
        y = mid + len(lines) * line_height / 2 - 3.1
        c.setFillColor(HexColor(INK))
        c.setFont("Sans", 9.1)
        for line in lines:
            c.drawRightString(x0 - 8, y, line)
            y -= line_height
        c.setFillColor(HexColor(SUB))
        c.setFont("Sans", 8.4)
        c.drawRightString(x0 - 8, y, n_label)

        start = x0
        for category, color in zip(scale, colors):
            value = profiles[profile].get(category, 0)
            if value == 0:
                continue
            length = bar_width * value / 100
            c.setFillColor(HexColor(color))
            c.rect(start, mid - bar_height / 2, length, bar_height, fill=1, stroke=0)
            if start > x0:
                c.setStrokeColor(HexColor("#ffffff"))
                c.setLineWidth(.35)
                c.line(start, mid - bar_height / 2, start, mid + bar_height / 2)
            # Dieselbe 15-%-Beschriftungsschwelle und Rundung wie im Original.
            if value >= 15:
                c.setFont("SansBold", 9.5)
                c.setFillColor(HexColor("#ffffff" if color in (PALETTE[0], PALETTE[4]) else INK))
                c.drawCentredString(start + length / 2, mid - 3.3, f"{round(value)} %")
            start += length


def draw_bars(c, study, block, left, bottom, right, top):
    """Zeichnet einen Themenblock innerhalb der Kopf- und Fußzeile auf einer A4-Hochformatseite."""
    counts, items = _data(study)
    # Die bisherigen Facetten stehen in alphabetischer Reihenfolge der deutschen Titel.
    panels = sorted((title, *contents) for (group, title), contents in items.items() if group == block)
    if len(panels) != 3:
        raise ValueError(f"Erwartet werden drei Items in {study}, Block {block}")
    c.saveState()
    footer_height = 37
    gap = 12
    height = (top - bottom - footer_height - 2 * gap) / 3
    for i, (title, scale, profiles) in enumerate(panels):
        panel_top = top - i * (height + gap)
        _panel(c, left, panel_top - height, right, panel_top, title, scale, profiles, counts, PROFILE_ORDER[study])
    c.setFont("Sans", 9)
    c.setFillColor(HexColor(SUB))
    c.drawString(left, bottom + 17, "Die Balken zeigen demografisch gewichtete Anteile an den gültigen Antworten je Profil und Item.")
    c.drawString(left, bottom + 4, "Anteile ab 15 % sind beschriftet. n bezeichnet die ungewichtete Zahl aller Befragten im jeweiligen Profil.")
    c.restoreState()
