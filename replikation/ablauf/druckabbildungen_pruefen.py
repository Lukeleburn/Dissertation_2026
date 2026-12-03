"""Vergleicht jede nummerierte Druckabbildung mit der Datei aus einem Replikationslauf.

Die Referenz wird aus dem gedruckten PDF gewonnen. PNG-Alpha und alle Pixel
werden berücksichtigt. Bei Vektorgrafiken werden Zeichenbefehle, Text,
Seitengröße und sämtliche Pixel einer einheitlichen 144-dpi-Rasterung geprüft.
Python-Pakete: pypdf, pypdfium2, Pillow. Nur zur Neuerhebung der Referenz
aus dem vollständigen Buch wird zusätzlich Poppler (pdfimages) benötigt.
"""
import argparse
import csv
import hashlib
from collections import defaultdict
from io import BytesIO
from pathlib import Path
import re
import subprocess
import tempfile

import pypdfium2 as pdfium
from PIL import Image
from pypdf import PdfReader, PdfWriter
from pypdf.generic import DecodedStreamObject, DictionaryObject, NameObject

BASE = Path(__file__).resolve().parent
IM_PAKET = BASE.name == "ablauf" and (BASE.parent / "REIHENFOLGE.tsv").is_file()
PNG = re.compile(r'^!\[(.*)\]\((\.\./.*?)\)\{#(fig-[^\s}]+)')
VECTOR = re.compile(r'^#\| label: (fig-[\w-]+)$')


def file_sha(path):
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for chunk in iter(lambda: stream.read(1024 * 1024), b""):
            digest.update(chunk)
    return digest.hexdigest()


def write_tsv(path, rows):
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open('w', encoding='utf-8', newline='') as stream:
        out = csv.DictWriter(stream, fieldnames=rows[0].keys(), delimiter='\t')
        out.writeheader()
        out.writerows(rows)


def read_tsv(path):
    with path.open(encoding='utf-8', newline='') as stream:
        return list(csv.DictReader(stream, delimiter='\t'))


def inventory(project):
    chapters = project / 'final_chapters'
    book = (chapters / '_quarto-book.yml').read_text(encoding='utf-8')
    for chapter in re.findall(r'^    - (\S+\.qmd)\s*$', book, re.M):
        for line in (chapters / chapter).read_text(encoding='utf-8').splitlines():
            png = PNG.match(line)
            if png:
                _, reference, key = png.groups()
                path = (chapters / reference).resolve().relative_to(project)
                yield chapter, key, path.as_posix(), 'PNG'
            vector = VECTOR.match(line)
            if vector:
                key = vector.group(1)
                yield chapter, key, f'figures/manuscript/druckanhang/{key}-1.pdf', 'PDF'


def pixels(image):
    rgba = image.convert('RGBA')
    digest = hashlib.sha256(f'{rgba.width},{rgba.height};RGBA;'.encode())
    for y in range(0, rgba.height, 128):
        digest.update(rgba.crop((0, y, rgba.width, min(y + 128, rgba.height))).tobytes())
    return digest.hexdigest()


def image_locations(pdfimages, book, tmp):
    listing = subprocess.check_output([pdfimages, '-list', book], text=True)
    locs = defaultdict(list)
    for line in listing.splitlines()[2:]:
        page, index, kind, *_ = line.split()
        locs[int(page)].append((kind, tmp / f'img-{int(index):03d}.png'))
    subprocess.run([pdfimages, '-png', book, tmp / 'img'], check=True)
    return locs


def embedded_image(row):
    images = dict(row)
    if len(images) != len(row) or set(images) not in ({'image'}, {'image', 'smask'}):
        raise ValueError(f'Abbildungsseite enthält unerwartete Bilder: {row}')
    with Image.open(images['image']) as colour:
        rgba = colour.convert('RGBA')
        if 'smask' in images:
            with Image.open(images['smask']) as mask:
                rgba.putalpha(mask.convert('L'))
        return pixels(rgba), f'{rgba.width}×{rgba.height} px'


def vector_page(form):
    """Gibt das eingebettete Vektorobjekt mit seinen eigenen Ressourcen aus."""
    x0, y0, x1, y1 = map(float, form['/BBox'])
    writer = PdfWriter()
    page = writer.add_blank_page(x1 - x0, y1 - y0)
    resources = DictionaryObject({NameObject('/Plot'): form.clone(writer).indirect_reference})
    page[NameObject('/Resources')] = DictionaryObject({NameObject('/XObject'): resources})
    paint = DecodedStreamObject()
    paint.set_data(f'q 1 0 0 1 {-x0:g} {-y0:g} cm /Plot Do Q'.encode())
    page[NameObject('/Contents')] = writer._add_object(paint)
    stream = BytesIO()
    writer.write(stream)
    return stream.getvalue()


def drawn_commands(obj, content):
    digest = hashlib.sha256()
    def visit(node, commands):
        digest.update(len(commands).to_bytes(8, 'big'))
        digest.update(commands)
        for key, ref in sorted(node['/Resources'].get('/XObject', {}).items()):
            child = ref.get_object()
            if child['/Subtype'] == '/Form':
                digest.update(key.encode())
                visit(child, child.get_data())
    visit(obj, content)
    return digest.hexdigest()


def vector_metrics(source):
    with pdfium.PdfDocument(source) as document:
        if len(document) != 1:
            raise ValueError('Eine Druckgrafik muss genau eine Seite umfassen.')
        page = document[0]
        width, height = page.get_size()
        image = page.render(scale=2).to_pil()
        text_hash = hashlib.sha256(page.get_textpage().get_text_bounded().encode()).hexdigest()
        return pixels(image), f'{width:g}×{height:g} pt', text_hash


def build_reference(project, book, pdfimages, result):
    reader = PdfReader(book)
    figures = sorted((k, v) for k, v in reader.named_destinations.items()
                     if re.fullmatch(r'figure\.caption\.\d+', k))
    figures.sort(key=lambda pair: int(pair[0].rsplit('.', 1)[1]))
    sources = list(inventory(project))
    if len(figures) != len(sources) or len({row[1] for row in sources}) != len(sources):
        raise ValueError('Abbildungszahl/Quarto-Label zwischen Druckbuch und Quellen prüfen.')
    rows = []
    book_sha = file_sha(book)
    appendix = 0
    with tempfile.TemporaryDirectory() as work, pdfium.PdfDocument(book) as viewer:
        locations = image_locations(pdfimages, book, Path(work))
        for i, ((_, dest), (chapter, key, path, kind)) in enumerate(zip(figures, sources), 1):
            page = reader.get_destination_page_number(dest) + 1
            if chapter.startswith('anhang'):
                appendix += 1
            number = f'A.{appendix}' if appendix else str(i)
            caption = f'Abbildung {number}:'
            printed = viewer[page - 1].get_textpage().get_text_bounded()
            if caption not in printed:
                raise ValueError(f'{key}: {caption} nicht auf Zielseite {page}.')
            source_sha = commands = text_hash = ''
            if kind == 'PNG':
                pic, size = embedded_image(locations[page])
                source_sha = file_sha(project / path)
                with Image.open(project / path) as manuscript:
                    if pic != pixels(manuscript):
                        raise ValueError(f'{key}: Buch-Pixel weichen von der Manuskript-PNG ab.')
            else:
                xobjects = reader.pages[page - 1]['/Resources']['/XObject']
                forms = [ref.get_object() for ref in xobjects.values()
                         if ref.get_object()['/Subtype'] == '/Form']
                if len(forms) != 1:
                    raise ValueError(f'{key}: Vektorobjekt der Seite nicht eindeutig.')
                form = forms[0]
                pic, size, text_hash = vector_metrics(vector_page(form))
                commands = drawn_commands(form, form.get_data())
            rows.append(dict(Abbildung=number, PDF_Seite=page, Kapitel=chapter, Kennung=key,
                             Format=kind, Laufpfad=path, Buch_SHA256=book_sha,
                             Manuskriptdatei_SHA256=source_sha, Groesse=size,
                             Pixel_SHA256=pic, Vektorbefehle_SHA256=commands, Text_SHA256=text_hash))
    write_tsv(result, rows)


def compare(lauf, references, result):
    rows = []
    for ref in read_tsv(references):
        path = lauf / ref['Laufpfad']
        row = dict(Abbildung=ref['Abbildung'], PDF_Seite=ref['PDF_Seite'], Kennung=ref['Kennung'],
                   Befund='fehlt im Lauf', Byteidentische_PNG='', Pixel_identisch='',
                   Vektorbefehle_identisch='', Text_identisch='', Groesse_Lauf='', Laufdatei_SHA256='',
                   Laufpfad=ref['Laufpfad'])
        if path.is_file():
            row['Laufdatei_SHA256'] = file_sha(path)
            if ref['Format'] == 'PNG':
                with Image.open(path) as image:
                    pixel = pixels(image)
                    row['Groesse_Lauf'] = f'{image.width}×{image.height} px'
                row['Byteidentische_PNG'] = row['Laufdatei_SHA256'] == ref['Manuskriptdatei_SHA256']
                row['Pixel_identisch'] = pixel == ref['Pixel_SHA256']
                if row['Byteidentische_PNG'] and row['Pixel_identisch']:
                    row['Befund'] = 'PNG byte- und im Buch pixelidentisch'
                elif row['Pixel_identisch']:
                    row['Befund'] = 'im Buch pixelidentisch, PNG-Datei verschieden'
                else:
                    row['Befund'] = 'Bilddaten abweichend'
            else:
                pixel, size, text = vector_metrics(path)
                page = PdfReader(path).pages[0]
                row['Vektorbefehle_identisch'] = drawn_commands(page, page.get_contents().get_data()) == ref['Vektorbefehle_SHA256']
                row['Pixel_identisch'] = pixel == ref['Pixel_SHA256']
                row['Text_identisch'] = text == ref['Text_SHA256']
                row['Groesse_Lauf'] = size
                exact = row['Vektorbefehle_identisch'] and row['Pixel_identisch'] and row['Text_identisch'] and size == ref['Groesse']
                row['Befund'] = 'Vektorbefehle, Text und Rasterung identisch' if exact else 'Vektorgrafik im Detail prüfen'
        rows.append(row)
    write_tsv(result, rows)
    return rows


if __name__ == '__main__':
    if IM_PAKET:
        default_project = None
        default_run = BASE.parent
        default_reference = BASE.parent / 'referenz/ergebnisse/druckabbildungen.tsv'
        default_result = BASE.parent / 'outputs/pruefung/druckabbildungen.tsv'
    else:
        default_project = BASE.parents[2]
        default_run = BASE / 'Lauf_Archiv'
        default_reference = BASE / 'druckabbildungen_referenz.tsv'
        default_result = BASE / 'druckabbildungen_vergleich.tsv'
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--projekt', type=Path, default=default_project,
                        help='Optionaler Dissertationsordner für den Abgleich der Buch-Prüfsumme.')
    parser.add_argument('--lauf', type=Path, default=default_run)
    parser.add_argument('--referenz', type=Path, default=default_reference)
    parser.add_argument('--ergebnis', type=Path, default=default_result)
    parser.add_argument('--pdfimages', default='pdfimages')
    parser.add_argument('--referenz-erstellen', action='store_true')
    parser.add_argument('--zwischenstand', action='store_true',
                        help='Prüft auch einen laufenden Rechenlauf ohne Fehlerstatus für fehlende Bilder.')
    a = parser.parse_args()
    if a.projekt is None and a.referenz_erstellen:
        parser.error('--referenz-erstellen benötigt den Dissertationsordner als --projekt.')
    if a.projekt is not None:
        project = a.projekt.resolve()
        book = project / 'final_chapters/export/book/Die-vielen-Gesichter-der-Demokratie-Endfassung.pdf'
        if a.referenz_erstellen:
            build_reference(project, book, a.pdfimages, a.referenz)
        expected_book = read_tsv(a.referenz)[0]['Buch_SHA256']
        if file_sha(book) != expected_book:
            raise SystemExit('Buch-PDF geändert. Zuerst --referenz-erstellen ausführen.')
    rows = compare(a.lauf, a.referenz, a.ergebnis)
    abweichend = [r['Abbildung'] for r in rows if r['Befund'] not in {
        'PNG byte- und im Buch pixelidentisch', 'Vektorbefehle, Text und Rasterung identisch'}]
    print(f'{len(rows) - len(abweichend)} von {len(rows)} Druckabbildungen exakt. Prüfdatei: {a.ergebnis}')
    if abweichend:
        print('Fehlend oder abweichend: ' + ', '.join(abweichend))
        if not a.zwischenstand:
            raise SystemExit(1)
