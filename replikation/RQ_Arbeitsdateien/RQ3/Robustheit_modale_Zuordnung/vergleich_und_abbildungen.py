"""Vergleichsdaten prüfen, zusammenführen und als gemeinsame Profilgrafiken ausgeben.

Nach den drei R-Skripten ausführen. Benötigt Python 3 und ReportLab.
"""
import csv
import math
import statistics
from collections import defaultdict
from pathlib import Path

import reportlab
from reportlab.lib.colors import HexColor
from reportlab.lib.pagesizes import A4, landscape
from reportlab.pdfbase.pdfmetrics import registerFont, stringWidth
from reportlab.pdfbase.ttfonts import TTFont
from reportlab.pdfgen import canvas

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
COUNTRIES = {"DEU": "Deutschland 2021", "AUT": "Österreich 2017", "GRC": "Griechenland 2019"}
REFERENCE = {"DEU": 3, "AUT": 1, "GRC": 2}
PROFILES = {
    "DEU": ["Anti-populistische Pragmatiker", "Exklusionistisch geneigte Populisten", "Pragmatisch geneigte Grauzone"],
    "AUT": ["Exklusionistisch und anti-elitär geneigte Grauzone", "Anti-anti-elitäre Minimalpragmatiker",
            "Anti-exklusionistische Minimalpragmatiker", "Anti-elitäre und exklusionistische Minimalpragmatiker"],
    "GRC": ["Pragmatisten", "Populistisch geneigte Grauzone", "Exklusionistisch geneigte und anti-pragmatische Populisten"],
}
STAT = ["main", "main_lo", "main_hi", "modal", "modal_lo", "modal_hi"]
SOURCES = ["soz_einstellungen", "parteien", "polarisierung"]
W, H = landscape(A4)
LEFT, RIGHT, LABEL = 34, 34, 207
DARK, MODAL, GREY, GRID = "#1b2633", "#006f78", "#4a5864", "#d6dce0"
fonts = Path(reportlab.__file__).parent / "fonts"
registerFont(TTFont("Vera", str(fonts / "Vera.ttf")))
registerFont(TTFont("VeraBold", str(fonts / "VeraBd.ttf")))


def read_csv(path):
    with path.open(encoding="utf-8-sig", newline="") as file:
        return list(csv.DictReader(file))


def write_csv(name, rows):
    with (HERE / name).open("w", encoding="utf-8", newline="") as file:
        writer = csv.DictWriter(file, fieldnames=list(rows[0]))
        writer.writeheader()
        writer.writerows(rows)


def check_assignments():
    rows = []
    for country, name in COUNTRIES.items():
        year = name[-4:]
        records = read_csv(ROOT / "outputs/tables/tidylpa_scaled_midpoint/final" / f"lpa_assignment_{country}_{year}.csv")
        assert len({r["respondent_id"] for r in records}) == len(records)
        by_profile = defaultdict(list)
        for r in records:
            probs = [float(r[f"posterior_class_{k}"]) for k in range(1, len(PROFILES[country]) + 1)]
            high = max(probs)
            k = probs.index(high) + 1
            # Das LPA-CSV speichert Wahrscheinlichkeiten mit vier Nachkommastellen.
            # Die drei Modellskripte verwenden für die Zuordnung das ungerundete R-Objekt.
            assert abs(sum(probs)-1) <= len(probs)*.00005 + 1e-12 and min(probs) >= 0 and probs.count(high) == 1
            assert k == int(r["lpa_class"]) and abs(high - float(r["lpa_posterior"])) < 1e-8
            by_profile[k].append(high)
            by_profile[0].append(high)
        for k, values in sorted(by_profile.items()):
            rows.append({"land": country, "profil": k or "Gesamt", "n_lpa": len(values),
                         "mittel_max_posterior": statistics.mean(values),
                         "anteil_max_posterior_unter_0_70": sum(v < .70 for v in values)/len(values)})
    write_csv("zuordnung_lpa.csv", rows)


def load_estimates():
    all_rows = []
    ap_n = {(r["country"], r["model"]): int(r["n"]) for r in read_csv(HERE / "polarisierung/modelldiagnostik.csv")}
    for source, expected in zip(SOURCES, [5, 4, 6]):
        rows = read_csv(HERE / source / "vergleich.csv")
        for r in rows:
            r.update({k: float(r[k]) for k in STAT})
            assert all(math.isfinite(r[k]) for k in STAT)
            assert r["main_lo"] <= r["main_hi"] and r["modal_lo"] <= r["modal_hi"]
            r["profile"] = int(r["profile"])
            r["source"] = source
            r["n"] = ap_n[r["country"], r["model"]] if source == "polarisierung" else int(r["n"])
            r["item_code"] = r.get("term", r.get("item", r["item_label"]))
            r["delta"] = r["modal"] - r["main"]
            assert 1 <= r["profile"] <= len(PROFILES[r["country"]])
        for country in COUNTRIES:
            assert len({r["model"] for r in rows if r["country"] == country}) == expected
        all_rows.extend(rows)
    groups = defaultdict(list)
    for r in all_rows:
        c, model, effect, item = (r[key] for key in ("country", "model", "estimand", "item_label"))
        groups[c, model, effect, item].append(r)
    for (c, model, effect, item), rows in groups.items():
        profiles = [r["profile"] for r in rows]
        expected = set(range(1, len(PROFILES[c]) + 1))
        if effect in ("parteikontrast", "apkontrast"):
            expected.remove(REFERENCE[c])
        assert len(set(profiles)) == len(profiles) and set(profiles) == expected, (c, model, effect, item, profiles)
        if effect == "profilkontrast":
            assert all(abs(sum(r[method] for r in rows)) < 1e-6 for method in ("main", "modal"))
    for r in all_rows:
        if r["estimand"] in ("apkontrast", "parteikontrast"):
            level = {"apkontrast": "apniveau", "parteikontrast": "parteiniveau"}[r["estimand"]]
            paired = {q["profile"]: q for q in groups[r["country"], r["model"], level, r["item_label"]]}
            for method in ("main", "modal"):
                diff = paired[r["profile"]][method] - paired[REFERENCE[r["country"]]][method]
                assert abs(r[method] - diff) < 1e-6
    for c in COUNTRIES:
        party = [r for r in all_rows if r["country"] == c and r["estimand"] == "parteiniveau"]
        for model in {r["model"] for r in party}:
            for p in range(1, len(PROFILES[c]) + 1):
                by_party = [r for r in party if r["model"] == model and r["profile"] == p]
                for method in ("main", "modal"):
                    assert abs(sum(r[method] for r in by_party) - 100) < 1e-6
    cols = ["country", "source", "model", "model_label", "n", "estimand", "item_code", "item_label",
            "profile", "profile_label", "unit", *STAT, "delta"]
    write_csv("alle_schaetzungen.csv", [{k: r[k] if k != "profile_label" else PROFILES[r["country"]][r["profile"]-1]
                                        for k in cols} for r in all_rows])
    return all_rows


def summarise_contrasts(data):
    groups = defaultdict(list)
    for r in data:
        if r["estimand"] in ("apniveau", "parteiniveau"):
            continue
        if r["source"] == "soz_einstellungen":
            category = "Soziodemografie" if r["model"].startswith("M1") else "Politische Einstellungen"
        else:
            category = {"parteikontrast": "Parteiangabe", "apkontrast": "Polarisierung als Ergebnis",
                        "profilkontrast": "Polarisierung als Prädiktor"}[r["estimand"]]
        for region in ["Gesamt", r["country"]]:
            groups[category, region].append(r)
    def ci_direction(r, method):
        return int(r[method + "_lo"] > 0) - int(r[method + "_hi"] < 0)
    result = []
    for (category, region), rows in groups.items():
        shifts = [abs(r["delta"]) for r in rows]
        result.append({"bereich": category, "land": region, "einheit": rows[0]["unit"], "anzahl_kontraste": len(rows),
                       "gleiches_vorzeichen": sum(r["main"]*r["modal"] > 0 for r in rows),
                       "modal_betrag_kleiner": sum(abs(r["modal"]) < abs(r["main"]) for r in rows),
                       "ki_null_nur_ein_verfahren": sum((ci_direction(r,"main") == 0) != (ci_direction(r,"modal") == 0) for r in rows),
                       "ki_auf_entgegengesetzten_seiten": sum(ci_direction(r,"main")*ci_direction(r,"modal") < 0 for r in rows),
                       "mediane_absolute_verschiebung": statistics.median(shifts), "groesste_absolute_verschiebung": max(shifts)})
    write_csv("uebersicht_kontraste.csv", result)


def tx(page, x, y, value, size=9, bold=False, color=DARK, centered=False):
    page.setFillColor(HexColor(color))
    page.setFont("VeraBold" if bold else "Vera", size)
    (page.drawCentredString if centered else page.drawString)(x, y, str(value))


def wrap(value, width, size=9, bold=False):
    font = "VeraBold" if bold else "Vera"
    lines = []
    line = ""
    for word in value.split():
        candidate = f"{line} {word}".strip()
        if line and stringWidth(candidate, font, size) > width:
            lines.append(line)
            line = word
        else:
            line = candidate
    return lines + [line]


def line(page, x1, y1, x2, y2, color, width):
    page.setStrokeColor(HexColor(color))
    page.setLineWidth(width)
    page.line(x1, y1, x2, y2)


def marker(page, x, y, key):
    color = HexColor(DARK if key == "main" else MODAL)
    page.setStrokeColor(color)
    page.setLineWidth(1.1)
    if key == "main":
        page.setFillColor(color)
        page.circle(x, y, 2.25, stroke=1, fill=1)
    else:
        page.setFillColor(HexColor("#ffffff"))
        page.rect(x-2.1, y-2.1, 4.2, 4.2, stroke=1, fill=1)


def tick_grid(values, unit):
    min_value = min(r[k] for r in values for k in ("main_lo", "modal_lo", "main", "modal"))
    max_value = max(r[k] for r in values for k in ("main_hi", "modal_hi", "main", "modal"))
    lo, hi = min(0, min_value), max(0, max_value)
    step0 = max((hi-lo)/4, 1e-8)
    power = 10 ** math.floor(math.log10(step0))
    step = next(s*power for s in (1, 2, 2.5, 5, 10) if s*power >= step0)
    lower, upper = math.floor(lo/step), math.ceil(hi/step)
    return [round(i * step, 8) for i in range(lower, upper+1)]


def block(title, rows):
    assert rows, title
    return title, rows


def draw_page(page, country, title, blocks, notes, number):
    profiles = PROFILES[country]
    col_width = (W - LEFT - RIGHT - LABEL) / len(profiles)
    columns = [LEFT + LABEL + p * col_width for p in range(len(profiles))]
    tx(page, LEFT, H-37, COUNTRIES[country], 12, color=GREY)
    tx(page, LEFT, H-66, title, 22, True)
    y = H-89
    for x, key, name in [(LEFT+4, "main", "Fixed-Parameter-Two-Step-Verfahren"), (LEFT+226, "modal", "Unkorrigiertes Three-Step-Verfahren mit modaler Zuordnung")]:
        line(page, x-4, y+2, x+12, y+2, DARK if key == "main" else MODAL, 1.1)
        marker(page, x+4, y+2, key)
        tx(page, x+19, y-1, name, 10)
    y -= 28
    for idx, (x, label) in enumerate(zip(columns, profiles), start=1):
        cx = x + col_width/2
        ref = " (Referenz)" if idx == REFERENCE[country] else ""
        tx(page, cx, y, f"Profil {idx}{ref}", 10, True, centered=True)
        for j, s in enumerate(wrap(label, col_width-7, 9)):
            tx(page, cx, y-13-10*j, s, 9, centered=True)
    body_top = y - 52
    foot = 29
    foot_lines = [s for note in notes for s in wrap(note, W-LEFT-RIGHT, 9)]
    bottom = foot + 13*len(foot_lines) + 20
    prepared = []
    for label, rows in blocks:
        labels = list(dict.fromkeys(r["item_label"] for r in rows))
        layout = [(item, wrap(item, LABEL-16, 9)) for item in labels]
        prepared.append((label, rows, layout))
    required = sum(sum(5 + 10*len(lines) for _, lines in layout) + 43 for _, _, layout in prepared)
    extra = body_top - bottom - required
    if extra < -0.01:
        raise ValueError(f"Grafik zu dicht auf Seite {number}: {extra:.1f} pt")
    row_extra = min(extra / sum(len(layout) for _, _, layout in prepared), 8.5)
    y = body_top
    for label, rows, layout in prepared:
        page.setFillColor(HexColor("#edf1f3"))
        page.rect(LEFT, y-3, W-LEFT-RIGHT, 17, fill=1, stroke=0)
        tx(page, LEFT+5, y+1, label, 10, True)
        y -= 6
        ticks = tick_grid(rows, rows[0]["unit"])
        start = y
        heights = [5 + 10*len(wrapped) + row_extra for _, wrapped in layout]
        end = start - sum(heights)
        def xx(value, p):
            return columns[p-1] + 11 + (value - ticks[0])/(ticks[-1]-ticks[0]) * (col_width-22)
        plotted = {r["profile"] for r in rows}
        for p in plotted:
            for tick in ticks:
                x = xx(tick, p)
                line(page, x, end, x, start, "#9ca8b0" if tick == 0 else GRID, .75 if tick == 0 else .45)
                tx(page, x, end-11, f"{tick:g}".replace(".", ","), 8, color=GREY, centered=True)
        for (item, wrapped), height in zip(layout, heights):
            cy = y-height/2
            for j, s in enumerate(wrapped):
                tx(page, LEFT+5, cy+(len(wrapped)-1)*5-3-j*10, s, 9)
            for r in (r for r in rows if r["item_label"] == item):
                for key, offset in (("main", 2.9), ("modal", -2.9)):
                    color = DARK if key == "main" else MODAL
                    yy = cy + offset
                    line(page, xx(r[key+"_lo"], r["profile"]), yy, xx(r[key+"_hi"], r["profile"]), yy, color, 1.15)
                    marker(page, xx(r[key], r["profile"]), yy, key)
            y -= height
        y -= 37
    line(page, LEFT, bottom-9, W-RIGHT, bottom-9, GRID, .7)
    for j, s in enumerate(foot_lines):
        tx(page, LEFT, bottom-22-j*12, s, 9, color=GREY)
    tx(page, W-RIGHT-19, 16, number, 8, color=GREY)
    page.showPage()


def make_pdf(data):
    pdf = canvas.Canvas(str(HERE / "abbildungen_modale_robustheit.pdf"), pagesize=(W,H))
    pdf.setTitle("RQ3 | Modale Robustheitsprüfung")
    pdf.setAuthor("RQ3 · Analyseunterlagen")
    page_nr = 0
    for c in COUNTRIES:
        rows = [r for r in data if r["country"] == c]
        s = [r for r in rows if r["source"] == "soz_einstellungen"]
        party = [r for r in rows if r["source"] == "parteien"]
        ap = [r for r in rows if r["source"] == "polarisierung"]
        modules = sorted({r["model"] for r in s})
        prefix = "Die Linien zeigen simulierte 95-Prozent-Konfidenzintervalle. "
        def render(title, blocks, notes):
            nonlocal page_nr
            page_nr += 1
            pdf.bookmarkPage(f"s{page_nr}")
            pdf.addOutlineEntry(f"{COUNTRIES[c]} · {title}", f"s{page_nr}", 0)
            draw_page(pdf, c, title, blocks, notes, page_nr)
        soc = [r for r in s if r["model"] == modules[0]]
        render("Soziodemografische Merkmale", [block("Veränderung der Profilwahrscheinlichkeit in Prozentpunkten   ·   N = " + str(soc[0]["n"]), soc)], [
            prefix + "Alter wird um zehn Jahre und die Einkommensposition um bis zu 0,2 erhöht.",
            "Verglichen werden Frauen mit Männern, hohe und niedrige mit mittlerer Bildung, Wohnorte mit Dorf/Land und Erwerbsstatus mit Erwerbstätigkeit."
        ] + (["In Österreich enthielt der Fragebogen keine eigene Antwortkategorie für Arbeitslosigkeit."] if c == "AUT" else []))
        for pair in [modules[1:3], modules[3:5]]:
            blocks = []
            for mod in pair:
                selected = [r for r in s if r["model"] == mod]
                blocks.append(block(selected[0]["model_label"] + "  ·  Prozentpunkte   ·   N = " + str(selected[0]["n"]), selected))
            title = "Politische Involvierung und Systembewertungen" if pair == modules[1:3] else "Politische Positionen und Migration"
            render(title, blocks, [prefix +
                   "Gezeigt wird die Veränderung der Profilwahrscheinlichkeit bei einem um einen Skalenpunkt höheren Einstellungswert" +
                   (" (Links-Rechts-Selbsteinstufung um zwei Punkte)." if pair == modules[3:5] else ".")])
        for model in dict.fromkeys(r["model"] for r in party):
            m = [r for r in party if r["model"] == model]
            b = [block("Durchschnittliche Wahrscheinlichkeit der Parteiangabe in Prozent   ·   N = " + str(m[0]["n"]), [r for r in m if r["estimand"]=="parteiniveau"]),
                 block("Unterschied zum Referenzprofil in Prozentpunkten", [r for r in m if r["estimand"]=="parteikontrast"])]
            render(m[0]["model_label"], b, [prefix +
                   "Für die Profilvergleiche werden die Vorhersagen jeweils über dieselben Personen gewichtet gemittelt."])
        render("Affektive Polarisierung", [
            block("Durchschnittliches Polarisierungsniveau in Skalenpunkten", [r for r in ap if r["estimand"]=="apniveau"]),
            block("Polarisierungsunterschied zum Referenzprofil in Skalenpunkten", [r for r in ap if r["estimand"]=="apkontrast"]),
            block("Veränderung der Profilwahrscheinlichkeit bei höherer Polarisierung in Prozentpunkten", [r for r in ap if r["estimand"]=="profilkontrast"])], [
            prefix + "Im unteren Teil wird je Person ein Anstieg der Polarisierung um eine landesspezifische Standardabweichung verglichen.",
            "WCD und UCD beziehen sich auf die nächststehende Partei, WVD auf die gewählte. WCD und WVD gewichten die übrigen Parteien nach Stimmenanteil.",
            "Einbezogen sind " + ", ".join(f"{next(r['n'] for r in ap if r['item_label'] == measure)} Personen für {measure}" for measure in ["WCD", "UCD", "WVD"]) + "."])
    pdf.save()
    return page_nr


if __name__ == "__main__":
    check_assignments()
    estimates = load_estimates()
    summarise_contrasts(estimates)
    pages = make_pdf(estimates)
    print(f"{len(estimates)} Schätzvergleiche, {pages} Abbildungsseiten.")
