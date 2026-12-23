"""Eigenständiges Abbildungs-PDF aus dem Manuskriptbestand erstellen.

Aufruf: python3 online_anhang/online_pdf_erstellen.py
Benötigt Pillow, pypdf (6.x) und ReportLab (4.x).
"""
import csv
import json
import re
from dataclasses import dataclass
from pathlib import Path
from tempfile import TemporaryDirectory

import reportlab
from PIL import Image, ImageChops
from pypdf import PdfReader, PdfWriter, Transformation
from pypdf.annotations import Link
from pypdf.generic import Fit, RectangleObject
from reportlab.lib.colors import HexColor
from reportlab.lib.pagesizes import A4, landscape
from reportlab.lib.utils import ImageReader
from reportlab.pdfbase.pdfmetrics import registerFont, stringWidth
from reportlab.pdfbase.ttfonts import TTFont
from reportlab.pdfgen.canvas import Canvas

from flussdiagramme import FLOW_PARTS, draw_flow
from parteibewertungen import NUMBERS as RATINGS, draw_ratings
from verteilungsbalken import BAR_BLOCKS, draw_bars

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent
OUTPUT = HERE / "Online-Anhang_Die-vielen-Gesichter-der-Demokratie.pdf"
MODAL = ROOT / "RQ_Arbeitsdateien/RQ3/Robustheit_modale_Zuordnung/abbildungen_modale_robustheit.pdf"
PARTY = ROOT / "figures/manuscript/plots/06_02_PLOT_NOMINAL_PARTY_RESULTS_ALL_CASES_v7"
COUNTRIES = {"DEU_2021": "Deutschland 2021", "AUT_2017": "Österreich 2017", "GRC_2019": "Griechenland 2019"}
REFS = {"DEU_2021": "pragmatisch geneigten", "AUT_2017": "exklusionistisch und anti-elitär geneigten",
        "GRC_2019": "populistisch geneigten"}
GROUPS = ["Profilwahrscheinlichkeiten und Profilräume", "Deskriptive Verteilungen nach Profil",
          "Parteiaffinitäten und Wahl im Vergleich zur Grauzone", "Robustheit bei modaler Profilzuordnung"]
GROUPS.append("Affektive Polarisierung und Haushaltseinkommen")
AP_DIR = ROOT / "figures/manuscript/plots/07_01_affective_polarization_all_cases_v4_EDU3_HC1/income_robustness"
SAMPLES = ROOT / "outputs/sensitivity/ap_income_2026-11-11/samples.csv"
FLOW_NUMBERS = (12, 18, 24)
NOTES = "Erläuterungen zu den Abbildungen S1–S24"
INK, SUB, LINK, RULE = "#182b36", "#445b63", "#175e63", "#b9c8c8"
TITLE = "Die vielen Gesichter der Demokratie"
FONTS = Path(reportlab.__file__).parent / "fonts"
for name, file in [("Sans", "Vera.ttf"), ("SansBold", "VeraBd.ttf")]:
    registerFont(TTFont(name, str(FONTS/file)))


@dataclass
class Figure:
    num: int
    group: int
    study: str
    caption: str
    file: Path | None
    source_page: int | None = None


def figures():
    legacy = json.loads((HERE/"manifest.json").read_text())
    result = []
    for r in legacy["figures"]:
        n = int(r["number"][1:])
        # S1–S6 kommen aus den neu gezeichneten archivierten LPA-Lösungen,
        # Die deskriptiven Grafiken aus Kapitel 9 entstehen direkt aus den Tabellen.
        path = None if n in BAR_BLOCKS or n in FLOW_NUMBERS or n in RATINGS else ROOT/f"outputs/online_anhang/grafiken/S{n}.png"
        result.append(Figure(n, 0 if n <= 6 else 1, r["study"], r["caption"], path))
    assert [r.num for r in result] == list(range(1,25))
    for study, land in COUNTRIES.items():
        for outcome, label in [("closeness_best", "Parteinähe und empfundene Repräsentation"),
                               ("vote_current_previous", "Aktuelle und vorherige Wahlentscheidung")]:
            caption = f"{label} in {land.split()[0]} – Wahrscheinlichkeitsunterschiede gegenüber der {REFS[study]} Grauzone"
            path = PARTY/study/"demographic_weighted/P2/combined_plots"/f"{outcome}_contrasts.png"
            number = len(result) + 1
            if number >= 26:
                path = ROOT/f"outputs/online_anhang/grafiken/S{number}.png"
            result.append(Figure(number, 2, study, caption, path))
    pdf = PdfReader(MODAL)
    assert len(pdf.pages) == 24
    for i, page in enumerate(pdf.pages):
        land, caption = page.extract_text().splitlines()[:2]
        study = list(COUNTRIES)[i//8]
        assert land == COUNTRIES[study]
        result.append(Figure(len(result)+1, 3, study, caption, MODAL, i))
    assert len(result) == 54
    result.append(Figure(55, 4, "alle", "Fallzahlen der Modelle zur affektiven Polarisierung", SAMPLES))
    for study, land in COUNTRIES.items():
        result.append(Figure(len(result)+1, 4, study, f"Zusätzliche Einkommenskontrolle in {land}",
                             AP_DIR/f"{study}_income_robustness.png"))
    assert all(r.file.is_file() for r in result if r.file is not None)
    return result


def prose_by_country():
    sections = []
    for file in ["analyse_II.md", "analyse_III.md"]:
        section = None
        for line in (HERE/file).read_text().splitlines():
            if line.startswith("## "):
                country = line[3:]
                assert country in COUNTRIES.values()
                section = (country, [])
                sections.append(section)
            elif section and line and not line.startswith(("#", "<", "!", "[PNG", "[Zur")):
                # Die PDF-Verweise werden über das Abbildungsverzeichnis aufgelöst.
                section[1].append(re.sub(r"\[([^\]]+)\]\(#[^)]+\)", r"\1", line).replace("**","").replace("*",""))
    assert [len(p) for _, p in sections] == [2, 2, 2, 3, 3, 3]
    return sections


def text(c, x, y, s, size=10, font="Sans", color=INK):
    c.setFont(font, size)
    c.setFillColor(HexColor(color))
    c.drawString(x, y, s)


def rule(c, x, y, end):
    c.setStrokeColor(HexColor(RULE))
    c.setLineWidth(.55)
    c.line(x, y, end, y)


def paragraph(c, x, y, value, width, size=10.5, leading=15, font="Sans", color=INK):
    line = ""
    for word in value.replace(" %", "\u00a0%").split(" "):
        candidate = (line + " " + word).strip()
        if line and stringWidth(candidate, font, size) > width:
            text(c, x, y, line, size, font, color)
            y -= leading
            line = word
        else:
            line = candidate
    if line:
        text(c, x, y, line, size, font, color)
        y -= leading
    return y


def range_text(group):
    first, last = group[0].num, group[-1].num
    return f"S{first}" if first == last else f"S{first}–S{last}"


def page_starts(items):
    starts = {}
    page = 1  # Die Übersicht steht auf PDF-Seite 1 (Index 0).
    for item in items:
        starts[item.num] = page
        page += len(FLOW_PARTS) if item.num in FLOW_NUMBERS else 1
    return starts, page


def cover(c, items, starts, notes_start, links):
    w, h = A4
    c.setPageSize(A4)
    x = 42
    text(c, x, h-43, "Lukas Brenner", 11)
    text(c, x, h-88, TITLE, min(27, (w-2*x)/stringWidth(TITLE, "SansBold", 1)), "SansBold")
    text(c, x, h-121, "Online-Anhang", 21)
    y = paragraph(c, x, h-148,
                  "Zwischen Pragmatismus, Ausschluss und Erlösung: Perspektiven auf Demokratie im »populistischen Zeitgeist«. "
                  "Eine vergleichende Analyse repräsentativer Befragungsdaten in Deutschland, Österreich und Griechenland",
                  w-2*x, 10.5, 15) - 16
    text(c, x, y, "Inhalt", 16, "SansBold")
    y -= 22

    def link_row(xpos, baseline, label, target, size=9.5, bold=False):
        font = "SansBold" if bold else "Sans"
        text(c, xpos, baseline, label, size, font, LINK)
        width = stringWidth(label, font, size)
        links.append((0, (xpos-2, baseline-4, xpos+width+2, baseline+size), target))
        return xpos+width+15

    for g, title in enumerate(GROUPS):
        subset = [r for r in items if r.group == g]
        rule(c, x, y+5, w-x)
        link_row(x, y-13, range_text(subset), starts[subset[0].num], size=11, bold=True)
        link_row(x+77, y-13, title, starts[subset[0].num], size=11, bold=True)
        y -= 32
        xpos = x+77
        for study in dict.fromkeys(r.study for r in subset):
            group = [r for r in subset if r.study == study]
            land = "Fallzahlen" if study == "alle" else COUNTRIES[study].split()[0]
            xpos = link_row(xpos, y, land+" "+range_text(group), starts[group[0].num], size=9)
        assert xpos-15 <= w-x
        if g == 1:
            for label, numbers in (("Parteibewertungen", RATINGS), ("Fließdiagramme", FLOW_NUMBERS)):
                y -= 18
                text(c, x+77, y, label, 9, color=SUB)
                xpos = x+178
                for num in numbers:
                    land = COUNTRIES[next(r.study for r in subset if r.num == num)].split()[0]
                    xpos = link_row(xpos, y, f"{land} S{num}", starts[num], size=9)
                assert xpos-15 <= w-x
        y -= 21

    rule(c, x, y+5, w-x)
    link_row(x, y-13, NOTES, notes_start, size=11, bold=True)
    y -= 51
    text(c, x, y, "Lesehinweise", 13, "SansBold")
    y = paragraph(c, x, y-20, "S1–S6 zeigen die ungewichteten Profillösungen aus Kapitel 8. "
                  "Für die Ergebnisse aus Kapitel 9 werden demografische Gewichte verwendet. "
                  "S25–S30 zeigen Unterschiede in der vorhergesagten Wahrscheinlichkeit einer Parteiangabe "
                  "gegenüber der Grauzone des jeweiligen Landes.", w-2*x, 9.7, 14)-7
    y = paragraph(c, x, y, "S31–S54 vergleichen die 45 Modelle der Hauptanalyse mit der modalen Zuordnung. "
                  "Dabei wird jede Person ihrem wahrscheinlichsten Profil zugeordnet. Die Befragten, Gewichte und "
                  "Kontrollvariablen sind in jedem Modellpaar gleich. Die Linien zeigen 95-Prozent-Konfidenzintervalle.",
                  w-2*x, 9.7, 14)-7
    y = paragraph(c, x, y, "S55–S58 zeigen, wie sich die Ergebnisse zur affektiven Polarisierung verändern, "
                  "wenn nur Personen mit Einkommensangabe einbezogen werden und wenn anschließend auf dieser "
                  "Fallbasis zusätzlich das Einkommen kontrolliert wird.", w-2*x, 9.7, 14)
    assert y > 28, y
    c.showPage()


def footer(c, size, page, links):
    w,_=size
    rule(c,28,26,w-28)
    text(c,29,13,"Zur Übersicht",8,color=LINK)
    links.append((page,(25,8,114,24),0))
    num=str(page+1)
    text(c,w-29-stringWidth(num,"Sans",8),13,num,8,color=SUB)


def draw_samples(c, r, top):
    w, _ = A4
    x = 36
    y = paragraph(c, x, top-14,
                  "Wie viele Befragte gehen in die Modelle ein, wenn zusätzlich ein gültiges Haushaltseinkommen "
                  "vorliegen muss? Die beiden Modelle auf der verkleinerten Fallbasis verwenden dieselben Personen.",
                  w-2*x, 11, 17) - 28
    with r.file.open(encoding="utf-8", newline="") as f:
        data = {(row["study"], row["measure"]): row for row in csv.DictReader(f) if row["spec"] == "S2"}
    left = (x, x+133)
    right = (x+299, x+420, w-x)
    def number(xpos, baseline, value, font="Sans", size=11):
        text(c, xpos-stringWidth(value, font, size), baseline, value, size, font)
    rule(c, x, y+12, w-x)
    for xpos, label in zip(left, ("Land", "AP-Maß")):
        text(c, xpos, y-8, label, 10, "SansBold")
    for xpos, label in zip(right, ("Hauptmodell", "Mit Einkommens-", "Fallverlust")):
        number(xpos, y-8, label, "SansBold", 9.8)
    number(right[1], y-21, "angabe", "SansBold", 9.8)
    rule(c, x, y-30, w-x)
    y -= 54
    for study in COUNTRIES:
        fields = ("n_baseline", "n", "lost", "loss_pct")
        assert all(data[study,"WCD"][key] == data[study,"UCD"][key] for key in fields)
        for measure in ("WCD", "WVD"):
            row = data[study,measure]
            if measure == "WCD":
                text(c, left[0], y, COUNTRIES[study], 10.5, "SansBold")
            text(c, left[1], y, "WCD / UCD" if measure == "WCD" else "WVD", 10.5)
            for xpos, field in zip(right, fields[:2]):
                number(xpos, y, f"{int(row[field]):,}".replace(",", "."))
            number(right[2], y, f'{float(row["loss_pct"]):.1f} %'.replace(".", ","))
            y -= 25
        rule(c, x, y+9, w-x)
        y -= 15
    text(c, x, y-7, "Lesebeispiel", 12, "SansBold")
    de = data["DEU_2021","WCD"]
    y = paragraph(c, x, y-29, f'In Deutschland fehlen bei {de["lost"]} Personen der WCD- und UCD-Hauptmodelle '
                  'gültige Einkommensangaben. Der Fallverlust bezieht sich auf die Personen im jeweiligen Hauptmodell.',
                  w-2*x, 10.5, 16)-16
    y = paragraph(c, x, y, "WCD und UCD messen den Bewertungsabstand zur nächststehenden Partei. "
                  "Die Bewertungen der übrigen Parteien gehen bei WCD nach Stimmenanteilen gewichtet und "
                  "bei UCD gleich gewichtet ein. WVD verwendet die gewählte Partei als Bezugspunkt und gewichtet "
                  "die übrigen Parteien nach Stimmenanteilen.", w-2*x, 10, 15)-14
    paragraph(c, x, y, "Quelle: CSES Modul 5, eigene Berechnung.", w-2*x, 9, 14, color=SUB)


def draw_figure(c, r, page, part, starts, links, *, aggregates=None):
    if r.num in BAR_BLOCKS:
        size = landscape(A4)
        c.setPageSize(size)
        for rect, target in draw_bars(c, r.study, BAR_BLOCKS[r.num], aggregates=aggregates):
            links.append((page, rect, starts[target]))
    elif r.num in RATINGS:
        size = landscape(A4)
        assert RATINGS[r.num] == r.study
        for rect, target in draw_ratings(c, r.study, aggregates=aggregates):
            links.append((page, rect, starts[target]))
    elif r.num in FLOW_NUMBERS or r.num == 55:
        size = landscape(A4) if r.num in FLOW_NUMBERS else A4
        w, h = size
        c.setPageSize(size)
        tag = "Tabelle" if r.num == 55 else "Abbildung"
        suffix = "abcd"[part] if r.num in FLOW_NUMBERS else ""
        text(c, 28, h-32, f"{tag} S{r.num}{suffix}", 11, "SansBold", LINK)
        land = "Drei Länder" if r.study == "alle" else COUNTRIES[r.study]
        text(c, 146, h-32, land+"   ·   Kapitel 9", 10, color=SUB)
        if r.num in FLOW_NUMBERS:
            end = paragraph(c, 28, h-59, FLOW_PARTS[part], w-56, 16, 19, "SansBold")
            draw_flow(c, ROOT, r.study, part, (32, 45, w-32, end-3))
            xpos = w-28
            for j in reversed(range(len(FLOW_PARTS))):
                name = ("a  Parteinähe", "b  Stärke", "c  Wahlbeteiligung", "d  Parteiwechsel")[j]
                font = "SansBold" if j == part else "Sans"
                width = stringWidth(name, font, 9)
                xpos -= width
                text(c, xpos, h-32, name, 9, font, INK if part == j else LINK)
                if j != part:
                    links.append((page, (xpos-3, h-36, xpos+width+3, h-21), starts[r.num]+j))
                xpos -= 18
        else:
            end = paragraph(c, 28, h-58, r.caption, w-56, 14, 18, "SansBold")
            draw_samples(c, r, end)
    elif r.source_page is None:
        with Image.open(r.file) as img:
            iw,ih=img.size
            size=landscape(A4) if iw>ih else A4
            w,h=size
            c.setPageSize(size)
            text(c,28,h-31,f"Abbildung S{r.num}",11,"SansBold",LINK)
            text(c,142,h-31,COUNTRIES[r.study]+"   ·   "+("Kapitel 8" if r.group==0 else "Kapitel 9"),10,color=SUB)
            if r.group == 4:
                # Die gespeicherten AP-Grafiken tragen einen eigenen Titel und vollständige Lesehinweise.
                rgb = img.convert("RGB")
                bounds = ImageChops.difference(rgb, Image.new("RGB", rgb.size, "white")).getbbox()
                if bounds:
                    img = rgb.crop(bounds)
                iw, ih = img.size
                title_bottom = h-49
            else:
                title_bottom=paragraph(c,28,h-54,r.caption,w-56,13,17,"SansBold")
            top=title_bottom-2
            bottom=39
            factor=min((w-48)/iw,(top-bottom)/ih)
            dw,dh=iw*factor,ih*factor
            # PNGs bleiben bei 300 dpi auf Detailansicht ausgelegt und werden verlustfrei eingebettet.
            img.thumbnail((round(dw*300/72),round(dh*300/72)), Image.Resampling.LANCZOS)
            c.drawImage(ImageReader(img),(w-dw)/2,bottom+(top-bottom-dh)/2,dw,dh,mask="auto")
    else:
        size=landscape(A4)
        w,h=size
        c.setPageSize(size)
        text(c,28,h-30,f"Abbildung S{r.num}",11,"SansBold",LINK)
        text(c,143,h-30,GROUPS[3]+"   ·   Kapitel 9",10,color=SUB)
        rule(c,28,h-39,w-28)
    footer(c,size,page,links)
    c.showPage()


def draw_notes(c,notes,items,starts,notes_start,links):
    for i,(name,paras) in enumerate(notes):
        w,h=A4
        c.setPageSize(A4)
        page=notes_start+i
        x=42
        heading=GROUPS[0 if i<3 else 1]
        text(c,x,h-49,"Erläuterungen   ·   "+heading,11,"SansBold",LINK)
        subset=[r for r in items if r.group==(0 if i<3 else 1) and COUNTRIES[r.study]==name]
        text(c,x,h-91,name,23,"SansBold")
        text(c,x,h-119,"Zu den Abbildungen "+range_text(subset),11,color=LINK)
        links.append((page,(x,h-126,x+230,h-107),starts[subset[0].num]))
        y=h-164
        for p in paras:
            y=paragraph(c,x,y,p,w-2*x,10.7,16)-13
        assert y>32,(name,y)
        footer(c,A4,page,links)
        c.showPage()


def add_navigation(writer, items, notes, starts, notes_start, links):
    writer.add_outline_item("Übersicht", 0)
    writer.add_named_destination("Inhalt", 0, fit=Fit.fit())
    for g, title in enumerate(GROUPS):
        subset = [r for r in items if r.group == g]
        section = writer.add_outline_item(title, starts[subset[0].num], bold=True, is_open=False)
        for study in dict.fromkeys(r.study for r in subset):
            group = [r for r in subset if r.study == study]
            parent = section
            if len(group) > 1:
                parent = writer.add_outline_item(COUNTRIES[study], starts[group[0].num], parent=section, is_open=False)
            for r in group:
                page = starts[r.num]
                item = writer.add_outline_item(f"S{r.num} · {r.caption}", page, parent=parent, is_open=False)
                writer.add_named_destination(f"S{r.num}", page, fit=Fit.fit())
                if r.num in FLOW_NUMBERS:
                    for j, name in enumerate(FLOW_PARTS):
                        tag = f"S{r.num}"+"abcd"[j]
                        writer.add_outline_item(f"{tag} · {name}", page+j, parent=item)
                        writer.add_named_destination(tag, page+j, fit=Fit.fit())
    section=writer.add_outline_item(NOTES,notes_start,bold=True,is_open=False)
    for i,(country,_) in enumerate(notes):
        writer.add_outline_item(("Kapitel 8" if i<3 else "Kapitel 9")+" · "+country,notes_start+i,parent=section)
    for source,rect,target in links:
        writer.add_annotation(source,Link(rect=rect,target_page_index=target,fit=Fit.fit()))


def merge_modal_pages(writer,items,starts):
    src=PdfReader(MODAL)
    for r in items:
        if r.source_page is None:
            continue
        page=src.pages[r.source_page]
        w,h=map(float,(page.mediabox.width,page.mediabox.height))
        # Der untere Rand enthält die Seitennummer der separaten Grafikdatei.
        crop=(20,25,w-20,h-16)
        page.cropbox=RectangleObject(crop)
        available_top,available_bottom=h-43,33
        scale=min((w-40)/(crop[2]-crop[0]), (available_top-available_bottom)/(crop[3]-crop[1]))
        x=(w-(crop[2]-crop[0])*scale)/2
        transform=Transformation().translate(-crop[0],-crop[1]).scale(scale).translate(x,available_bottom)
        writer.pages[starts[r.num]].merge_transformed_page(page,transform)


def main():
    items=figures()
    notes=prose_by_country()
    links=[]
    starts, notes_start = page_starts(items)
    with TemporaryDirectory() as tmp:
        stage=Path(tmp)/"pages.pdf"
        c=Canvas(str(stage),pagesize=A4,pageCompression=1)
        cover(c,items,starts,notes_start,links)
        for figure in items:
            parts = len(FLOW_PARTS) if figure.num in FLOW_NUMBERS else 1
            for part in range(parts):
                draw_figure(c,figure,starts[figure.num]+part,part,starts,links)
        draw_notes(c,notes,items,starts,notes_start,links)
        c.save()
        writer=PdfWriter()
        writer.append(stage,import_outline=False)
        merge_modal_pages(writer,items,starts)
        add_navigation(writer,items,notes,starts,notes_start,links)
        writer.add_metadata({"/Title":TITLE+" – Online-Anhang","/Author":"Lukas Brenner",
                            "/Subject":"Ergänzende Abbildungen und Robustheitsprüfungen zu Kapitel 8 und 9"})
        path=OUTPUT.with_suffix(".tmp.pdf")
        writer.write(path)
        reader=PdfReader(path)
        assert len(reader.pages) == notes_start+len(notes)
        assert len(reader.named_destinations) == 1+len(items)+len(FLOW_NUMBERS)*len(FLOW_PARTS)
        for r in items:
            assert reader.get_destination_page_number(reader.named_destinations[f"S{r.num}"])==starts[r.num]
            content=reader.pages[starts[r.num]].extract_text()
            tag = "Tabelle" if r.num == 55 else "Abbildung"
            assert f"{tag} S{r.num}" in content
            if r.num in FLOW_NUMBERS:
                for j in range(len(FLOW_PARTS)):
                    anchor = f"S{r.num}"+"abcd"[j]
                    assert reader.get_destination_page_number(reader.named_destinations[anchor]) == starts[r.num]+j
                    assert f"Abbildung {anchor}" in reader.pages[starts[r.num]+j].extract_text()
            if r.source_page is not None:
                assert r.caption in content
        path.replace(OUTPUT)
    print(f"{OUTPUT.name} · {len(items)-1} Abbildungen und eine Tabelle · {len(reader.pages)} Seiten")


if __name__=="__main__":
    main()
