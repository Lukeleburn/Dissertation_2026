"""Zeichnet die zwölf Swissplots aus Tabellen und vergleicht sie mit dem Online-Anhang."""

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

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent
REFERENCE = ROOT / "referenz/ergebnisse/swissplots_referenz.tsv"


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
        draw_bars(singles, r.study, BAR_BLOCKS[r.num], navigation=False, aggregates=aggregates)
        singles.showPage()
    doc.save()
    singles.save()
    subprocess.run(["pdftoppm", "-r", "300", "-png", folder / "einzel.pdf",
                    folder / "plot"], check=True)
    return pages.getvalue()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--daten", choices=["lauf", "referenz"], default="lauf",
                        help="Lauftabellen aus rq3-04 oder aggregierte Länderdateien")
    parser.add_argument("--ziel", type=Path, default=ROOT / "outputs/online_anhang/swissplots")
    parser.add_argument("--pdf", type=Path, help="Optional zusätzlich die zwölf Seiten des Gesamtrenders prüfen")
    args = parser.parse_args()
    aggregates = None
    if args.daten == "referenz":
        aggregates = ROOT.parent / "ergebnisse/online"
        if not aggregates.is_dir():
            aggregates = ROOT / "referenz/ergebnisse/swissplots"
    listing = figures()
    starts, _ = page_starts(listing)
    plots = [r for r in listing if r.num in BAR_BLOCKS]
    with REFERENCE.open(encoding="utf-8") as src:
        expected = {r["grafik"]: r for r in csv.DictReader(src, delimiter="\t")}
    if len(plots) != 12 or set(expected) != {f"S{r.num}" for r in plots}:
        raise ValueError("Die Referenz muss alle zwölf Swissplots enthalten.")
    rows = []
    args.ziel.mkdir(exist_ok=True, parents=True)
    with TemporaryDirectory(dir=args.ziel) as tmp:
        folder = Path(tmp)
        stage = draw(folder, plots, starts, aggregates)
        source = args.pdf.read_bytes() if args.pdf else stage
        reader = PdfReader(BytesIO(source))
        with pdfium.PdfDocument(source) as viewer:
            for index, plot in enumerate(plots):
                tag = f"S{plot.num}"
                ref = expected[tag]
                page = starts[plot.num]
                pos = page if args.pdf else index
                if args.pdf and reader.get_destination_page_number(reader.named_destinations[tag]) != page:
                    raise ValueError(f"Seitenziel von {tag} stimmt nicht.")
                actual = metrics(reader.pages[pos], viewer[pos])
                png = folder / f"plot-{index+1:02}.png"
                with Image.open(png) as picture:
                    actual["png_pixel"] = sha(picture.convert("RGB").tobytes())
                actual["png_datei"] = sha(png.read_bytes())
                row = {"grafik": tag, "seite": page+1}
                row.update({name: "ja" if ref[name] == value else "nein" for name, value in actual.items()})
                row["identisch"] = "ja" if "nein" not in row.values() and str(page+1)==ref["seite"] else "nein"
                rows.append(row)
                png.replace(args.ziel / f"{tag}.png")
    report = args.ziel / "pruefbericht.tsv"
    write_table(report, rows)
    passed = sum(r["identisch"] == "ja" for r in rows)
    print(f"{passed}/12 Swissplots identisch. Prüfbericht unter {report}")
    if passed != 12:
        raise SystemExit("Abweichungen siehe Prüfbericht. Arial, Poppler und Python-Paketversionen prüfen.")


if __name__ == "__main__":
    main()
