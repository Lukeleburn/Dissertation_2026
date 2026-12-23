"""Zeichnet Swissplots oder Parteibewertungen und vergleicht sie mit dem Online-Anhang."""

import argparse
import csv
import hashlib
from io import BytesIO
import json
from pathlib import Path
import subprocess
from tempfile import TemporaryDirectory

from PIL import Image
from pypdf import PdfReader
import pypdfium2 as pdfium
from reportlab.lib.pagesizes import A4, landscape
from reportlab.pdfgen.canvas import Canvas

from online_pdf_erstellen import Figure, draw_figure, page_starts
from verteilungsbalken import BAR_BLOCKS, draw_bars
from parteibewertungen import NUMBERS, draw_ratings

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent



def figures():
    metadata = json.loads((HERE / "manifest.json").read_text(encoding="utf-8"))
    return [Figure(int(f["number"][1:]), 1, f["study"], f["caption"], None)
            for f in metadata["figures"]]


def sha(data):
    return hashlib.sha256(data).hexdigest()


def write_table(path, rows):
    with path.open("w", encoding="utf-8", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=rows[0], delimiter="\t", lineterminator="\n")
        writer.writeheader()
        writer.writerows(rows)


def metrics(page, pdf_page):
    """Prüft die ganze Seite einschließlich Länderleiste, Quellenhinweis und Seitenzahl."""
    bitmap = pdf_page.render(scale=2)
    image = bitmap.to_pil().convert("RGB")
    return {"text": sha(page.extract_text().encode("utf-8")),
            "format": "x".join(str(v) for v in (page.mediabox.width, page.mediabox.height)),
            "pixel_144dpi": sha(image.tobytes())}


def draw(folder, plots, starts, aggregates):
    # Die Fußzeilen bleiben auf die physischen Seiten des Online-Anhangs bezogen.
    # Der interne Prüfsatz erhält keine separaten Seiten- oder Linkziele.
    pages = BytesIO()
    doc = Canvas(pages, pagesize=landscape(A4), pageCompression=1)
    singles = Canvas(str(folder / "einzel.pdf"), pagesize=landscape(A4), pageCompression=1)
    for r in plots:
        draw_figure(doc, r, starts[r.num], 0, starts, [], aggregates=aggregates)
        if r.num in NUMBERS:
            draw_ratings(singles, r.study, navigation=False, aggregates=aggregates)
        else:
            draw_bars(singles, r.study, BAR_BLOCKS[r.num], navigation=False, aggregates=aggregates)
        singles.showPage()
    doc.save()
    singles.save()
    subprocess.run(["pdftoppm", "-r", "300", "-png", folder / "einzel.pdf",
                    folder / "plot"], check=True)
    return pages.getvalue()


def main(group):
    name = "Parteibewertungen" if group == "parteibewertungen" else "Swissplots"
    selected = NUMBERS if group == "parteibewertungen" else BAR_BLOCKS
    reference = ROOT / f"referenz/ergebnisse/{group}_referenz.tsv"
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--daten", choices=["lauf", "referenz"], default="lauf",
                        help="Lauftabellen oder aggregierte Länderdateien")
    parser.add_argument("--ziel", type=Path, default=ROOT / "outputs/online_anhang" / group)
    parser.add_argument("--pdf", type=Path, help="Optional dieselben Seiten auch im vollständigen PDF prüfen")
    args = parser.parse_args()
    aggregates = None
    if args.daten == "referenz":
        aggregates = ROOT.parent / "ergebnisse/online"
        if not aggregates.is_dir():
            aggregates = ROOT / "referenz/ergebnisse" / group
    listing = figures()
    starts, _ = page_starts(listing)
    plots = [r for r in listing if r.num in selected]
    with reference.open(encoding="utf-8") as src:
        expected = {r["grafik"]: r for r in csv.DictReader(src, delimiter="\t")}
    if len(plots) != len(selected) or set(expected) != {f"S{r.num}" for r in plots}:
        raise ValueError("Die ausgewählten Grafiken und die Referenz stimmen nicht überein.")
    rows = []
    args.ziel.mkdir(exist_ok=True, parents=True)
    with TemporaryDirectory(dir=args.ziel) as tmp:
        folder = Path(tmp)
        source = draw(folder, plots, starts, aggregates)
        reader = PdfReader(BytesIO(source))
        with pdfium.PdfDocument(source) as viewer:
            for index, plot in enumerate(plots):
                tag = f"S{plot.num}"
                ref = expected[tag]
                page = starts[plot.num]
                actual = metrics(reader.pages[index], viewer[index])
                png = folder / f"plot-{index+1:0{len(str(len(plots)))}}.png"
                with Image.open(png) as picture:
                    actual["png_pixel"] = sha(picture.convert("RGB").tobytes())
                actual["png_datei"] = sha(png.read_bytes())
                row = {"grafik": tag, "seite": page+1}
                row.update({name: "ja" if ref[name] == value else "nein" for name, value in actual.items()})
                row["identisch"] = "ja" if "nein" not in row.values() and str(page+1)==ref["seite"] else "nein"
                rows.append(row)
                png.replace(args.ziel / f"{tag}.png")
    if args.pdf:
        full = PdfReader(args.pdf)
        with pdfium.PdfDocument(args.pdf) as viewer:
            for row in rows:
                tag = row["grafik"]
                index = row["seite"] - 1
                if full.get_destination_page_number(full.named_destinations[tag]) != index:
                    raise ValueError(f"Seitenziel von {tag} stimmt nicht.")
                actual = metrics(full.pages[index], viewer[index])
                row["gesamtdokument"] = "ja"
                if any(expected[tag][key] != value for key, value in actual.items()):
                    row["gesamtdokument"] = row["identisch"] = "nein"
    report = args.ziel / "pruefbericht.tsv"
    write_table(report, rows)
    passed = sum(r["identisch"] == "ja" for r in rows)
    print(f"{passed}/{len(plots)} {name} identisch. Prüfbericht unter {report}")
    if passed != len(plots):
        raise SystemExit("Abweichungen siehe Prüfbericht. Arial, Poppler und Python-Paketversionen prüfen.")
