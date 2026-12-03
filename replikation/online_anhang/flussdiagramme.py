"""Vektorgrafiken für S12, S18 und S24 aus den gespeicherten Analyseergebnissen."""

import csv
from pathlib import Path

from reportlab.lib.colors import HexColor
from reportlab.pdfbase.pdfmetrics import stringWidth


FLOW_PARTS = ("Nähe zu mindestens einer Partei", "Stärke der Parteinähe",
              "Wahlbeteiligung", "Parteiwechsel zwischen zwei Wahlen")
VARIABLES = ("close_to_any_party", "close_party_strength", "turnout_main", "vote_same_party")
# Gleiche Farben wie in 06_00_descriptive_party_profiles_all_cases_v16.R (Klassenreihenfolge).
COLORS = {
    "DEU_2021": ("#009E73", "#D55E00", "#999999"),
    "AUT_2017": ("#999999", "#56B4E9", "#0072B2", "#E69F00"),
    "GRC_2019": ("#009E73", "#999999", "#E69F00"),
}
NAMES = {
    "99": "Keine Angabe (99)",
    "Refused": "Antwort verweigert",
    "exklusionistisch neigende Populisten": "exklusionistisch geneigte Populisten",
}
INK, SUB, RULE = "#182b36", "#445b63", "#a5b7ba"


def flow_data(root, study, part):
    var = VARIABLES[part]
    method = "hard" if var == "close_party_strength" else "posterior"
    directory = (Path(root) / "outputs/descriptives/06_00_DESCRIPTIVE_PARTY_PROFILES_ALL_CASES_v16"
                 / study / "demographic_weighted/tables")
    with (directory / f"distribution_{var}_{method}.csv").open(encoding="utf-8") as stream:
        rows = list(csv.DictReader(stream))
    profiles = list(dict.fromkeys(r["profile"] for r in sorted(rows, key=lambda r: int(r["class"]))))
    assert len(profiles) == len(COLORS[study])
    cats = list(dict.fromkeys(r["category"] for r in rows))
    values = {(r["profile"], r["category"]): float(r["weighted_count"]) for r in rows}
    assert len(values) == len(rows) and all(r["study"] == study and r["variable"] == var
        and r["weight_mode"] == "demographic_weighted" and r["assignment_method"] == method for r in rows)
    matrix = {p: {c: values.get((p, c), 0.) for c in cats} for p in profiles}
    cats.sort(key=lambda c: -sum(matrix[p][c] for p in profiles))
    if method == "hard":
        # Modale Gruppen sind disjunkt. Jede Person wird genau einmal gezählt.
        n = sum(int(r["n_unweighted"]) for r in rows)
    else:
        # Bei posteriorer Zuordnung werden dieselben Fälle je Kategorie für jedes Profil gezählt.
        # Die Fallzahl je Kategorie genau einmal übernehmen.
        n = 0
        for cat in cats:
            counts = {int(r["n_contributing"]) for r in rows if r["category"] == cat}
            assert len(counts) == 1, (study, var, cat, counts)
            n += counts.pop()
    return profiles, cats, matrix, n


def percent(share):
    return f"{share * 100:.1f}".replace(".", ",") + " %"


def label(c, x, y, value, size=10.5, bold=False, color=INK, align="left"):
    c.setFont("SansBold" if bold else "Sans", size)
    c.setFillColor(HexColor(color))
    painter = {"left": c.drawString, "right": c.drawRightString, "center": c.drawCentredString}[align]
    painter(x, y, value)


def lines(value, width, size):
    result = []
    for word in value.split():
        if result and stringWidth(result[-1] + " " + word, "Sans", size) <= width:
            result[-1] += " " + word
        else:
            result.append(word)
    return result


def spaced_centers(targets, sizes, lower, upper, gap):
    """Nahe am Ziel platzieren; Rechtecke überlappen weder einander noch den Rand."""
    result = []
    for i, target in enumerate(targets):
        edge = result[-1] + sizes[i-1] / 2 + gap if i else lower
        result.append(max(target, edge + sizes[i] / 2))
    for i in reversed(range(len(targets))):
        edge = result[i+1] - sizes[i+1] / 2 - gap if i+1 < len(targets) else upper
        result[i] = min(result[i], edge - sizes[i] / 2)
    assert result[0] - sizes[0] / 2 >= lower - .01
    return result


def bands(totals, scale, gap, bottom, top):
    height = sum(totals.values()) * scale + (len(totals) - 1) * gap
    cursor = (bottom + top + height) / 2
    out = {}
    for name, value in totals.items():
        out[name] = (cursor - value * scale, cursor)
        cursor = out[name][0] - gap
    return out


def annotate_nodes(c, spans, shares, x, width, low, high, left):
    """Prozentwerte der Randverteilungen stehen außerhalb der Flüsse, auch bei kleinen Gruppen."""
    keys = list(reversed(spans))
    names = [lines(NAMES.get(k, k), width, 10.5) for k in keys]
    heights = [(len(block) + 1) * 12 for block in names]
    original = [sum(spans[k]) / 2 for k in keys]
    centers = spaced_centers(original, heights, low, high, 4)
    side = -1 if left else 1
    align = "right" if left else "left"
    for key, block, center, target, height in zip(keys, names, centers, original, heights):
        c.setStrokeColor(HexColor(RULE))
        c.setLineWidth(.6)
        c.line(x + side * 2, target, x + side * 15, center)
        xx = x + side * 19
        yy = center + height / 2 - 9.5
        for line in block:
            label(c, xx, yy, line, align=align)
            yy -= 12
        label(c, xx, yy, percent(shares[key]), bold=True, align=align)


def draw_flow(c, root, study, part, box):
    """Eine Teilabbildung auf eine bestehende Querformatseite zeichnen.

    part läuft von 0 bis 3. box = (links, unten, rechts, oben) lässt Kopf/Fuß beim Aufrufer.
    Es werden die dort bereits registrierten Schriftfamilien Sans und SansBold genutzt.
    """
    profiles, cats, matrix, n = flow_data(root, study, part)
    colors = dict(zip(profiles, COLORS[study]))
    ps = {p: sum(matrix[p].values()) for p in profiles}
    cs = {cat: sum(matrix[p][cat] for p in profiles) for cat in cats}
    total = sum(ps.values())
    left, bottom, right, top = box
    width = right - left
    assignment = "Modale Profilzuordnung" if part == 1 else "Zuordnung anhand posteriorer Profilwahrscheinlichkeiten"
    sample = f"N = {n:,}".replace(",", ".")
    c.saveState()
    label(c, left, top-10, f"{sample}   ·   Demografisch gewichtet   ·   {assignment}", 10.25, color=SUB)
    basis = {
        1: "Einbezogen sind Befragte, die angeben, wie nahe sie der Partei stehen, der sie sich verbunden fühlen.",
        3: "Einbezogen sind Befragte mit gültiger Parteiwahl bei der aktuellen und der vorherigen Wahl.",
    }
    if part in basis:
        label(c, left, top-26, basis[part], 10.25, color=SUB)

    diagram_top = top - 68
    bar_start = bottom + 36
    row_height = 29
    caption_y = bar_start + len(cats) * row_height + 7
    diagram_low = caption_y + 26
    # Die beiden Randsummen teilen dieselbe Gewichtsskala. Dazwischen fließt
    # für jede Kombination aus Profil und Antwort genau ihr gespeichertes Gewicht.
    gap = 4
    scale = (diagram_top - diagram_low - gap * (max(len(profiles), len(cats)) - 1)) / total
    xs = left + width * .27
    xe = right - width * .225
    bar = 8
    left_nodes = bands(ps, scale, gap, diagram_low, diagram_top)
    right_nodes = bands(cs, scale, gap, diagram_low, diagram_top)
    label(c, left, diagram_top + 13, "Demokratieprofil", 11.5, bold=True)
    label(c, xe, diagram_top + 13, "Antwortkategorie", 11.5, bold=True)
    right_cursor = {cat: right_nodes[cat][1] for cat in cats}
    for profile in profiles:
        source = left_nodes[profile][1]
        for cat in cats:
            target = right_cursor[cat]
            height = matrix[profile][cat] * scale
            x0, x1 = xs + bar, xe
            xm = (x0 + x1) / 2
            path = c.beginPath()
            path.moveTo(x0, source)
            path.curveTo(xm, source, xm, target, x1, target)
            path.lineTo(x1, target - height)
            path.curveTo(xm, target - height, xm, source - height, x0, source - height)
            path.close()
            c.setFillColor(HexColor(colors[profile]), alpha=.72)
            c.drawPath(path, stroke=0, fill=1)
            source -= height
            right_cursor[cat] -= height
    for nodes, x in ((left_nodes, xs), (right_nodes, xe)):
        for key, (ylow, yhigh) in nodes.items():
            c.setFillColor(HexColor(colors.get(key, "#71868b")))
            c.rect(x, ylow, bar, yhigh-ylow, stroke=0, fill=1)
    annotate_nodes(c, left_nodes, {p: ps[p] / total for p in profiles}, xs,
                   xs-left-23, diagram_low, diagram_top, True)
    annotate_nodes(c, right_nodes, {cat: cs[cat] / total for cat in cats}, xe+bar,
                   right-xe-bar-22, diagram_low, diagram_top, False)

    label(c, left, caption_y, "Profilanteile innerhalb der jeweiligen Antwortkategorie", 11.5, bold=True)
    bx = left + 175
    bw = right - bx
    for row, cat in enumerate(cats):
        y = caption_y - 29 - row * row_height
        label(c, left, y + .8, NAMES.get(cat, cat), 10.25)
        x = bx
        centers, values = [], []
        for p in profiles:
            share = matrix[p][cat] / cs[cat]
            extent = bw * share
            c.setFillColor(HexColor(colors[p]))
            c.setLineWidth(.5)
            c.setStrokeColorRGB(1,1,1)
            c.rect(x, y-3, extent, 9, stroke=1, fill=1)
            centers.append(x + extent / 2)
            values.append(percent(share))
            x += extent
        sizes = [stringWidth(value, "Sans", 9.5) for value in values]
        safe_centers = spaced_centers(centers, sizes, bx, right, 4)
        for target, xx, value in zip(centers, safe_centers, values):
            if abs(target - xx) > 1:
                c.setStrokeColor(HexColor(SUB))
                c.setLineWidth(.55)
                c.line(target, y+6, xx, y+10)
            label(c, xx, y+11, value, 9.5, align="center")
    label(c, left, bottom+3, "Die Breite der Bänder zeigt die gewichteten Anteile an allen einbezogenen Befragten. "
          "Jeder Balken entspricht 100 %.", 9.3, color=SUB)
    c.restoreState()
