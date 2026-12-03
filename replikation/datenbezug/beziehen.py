#!/usr/bin/env python3
"""Bezieht die Eingabestände der Druckfassung oder kontrolliert vorhandene Dateien."""

import argparse
import base64
import csv
import gzip
import hashlib
import json
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import zipfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent
CSES = 'data/raw/cses5/cses5.rdata'
LOOKUP = 'data/raw/PopuList/full_lookup.xlsx'
WDI = 'data/processed/econ_processed.rds'
MANIFESTO = 'data/raw/CMP/MPDataset_MPDS2025a.csv'
VDEM = 'data/raw/vdem_full.rds'
PARTYFACTS = 'data/raw/party_populism/partyfacts/partyfacts-mapping.csv'
PARTYFACTS_EXTRACT = HERE / 'partyfacts_parlgov_verknuepfungen.csv'
EXTRACT_HASH = 'ee4dd3a181c578058647e8459cb7f98c58aabe40ae87a75979e0a0152902e828'
CSES_URL = 'https://cses.org/wp-content/uploads/2023/07/cses5_r.zip'
VDEM_URL = ('https://raw.githubusercontent.com/vdeminstitute/vdemdata/'
            'f4dd26922e658442524dfd954bf14f7ebe622d5d/data/vdem.RData')
DATAVERSE = 'https://dataverse.harvard.edu/api/access/datafile/'
FILES = {
    'view_election.csv': DATAVERSE + '10437092?format=original',
    'view_cabinet.csv': DATAVERSE + '10437088?format=original',
    'poppa1_v2.rds': DATAVERSE + '13172381?format=original',
    'poppa2_v2.rds': DATAVERSE + '13172365?format=original',
    'poppa_integrated_v2.rds': DATAVERSE + '13172368?format=original',
    '1999-2024_CHES_dataset_meansV2.csv': ('https://github.com/chesdata/chesdata.github.io/'
                                          'releases/download/ches-trend/1999-2024_CHES_dataset_meansV2.csv'),
    'partyfacts-mapping.csv': 'https://partyfacts.herokuapp.com/download/external-parties-csv/',
}
BLOBS = {
    'The_PopuList_4.0.csv': 'e277021fb5ffdf185bc4f0ac69953caab14f077a',
    'P.csv': '0e6be4cc19535b9ca42ee11eae5d2f669b761bdf',
    'G_long.csv': 'acbecd02c25b0f849e651ddb5aef731eac407eb2',
}


def digest(file):
    h = hashlib.sha256()
    with file.open('rb') as stream:
        for chunk in iter(lambda: stream.read(1024 * 1024), b''):
            h.update(chunk)
    return h.hexdigest()


def checked(file, expected):
    observed = digest(file)
    if observed != expected:
        raise ValueError(f'SHA-256 abweichend: {observed} (erwartet {expected})')


def state(file, path, expected):
    observed = digest(file)
    if observed == expected:
        return 'OK'
    if path == PARTYFACTS and observed == EXTRACT_HASH:
        return 'OK (geprüfter ID-Auszug)'
    if path == VDEM:
        # R speichert die schreibende R-Version im Kopf der Datei. Das
        # vollständige XDR-Datenobjekt lässt sich separat byteweise prüfen.
        with gzip.open(file, 'rb') as stream:
            if (stream.read(6) == bytes.fromhex('580a00000003')
                    and len(stream.read(4)) == 4
                    and stream.read(13) == bytes.fromhex('00030500000000055554462d38')):
                payload = hashlib.sha256()
                for chunk in iter(lambda: stream.read(1024 * 1024), b''):
                    payload.update(chunk)
                if payload.hexdigest() == '17fed1af95d3e057f808393eb31e7fcdf5f2a5019825bc52ac8b3493574bf368':
                    return 'OK (V-Dem-Datenobjekt byteidentisch, RDS-Datei abweichend)'
    raise ValueError(f'SHA-256 abweichend: {observed} (erwartet {expected})')


def download(url, file):
    subprocess.run(['curl', '--fail', '--location', '--silent', '--show-error',
                    '--retry', '2', '--connect-timeout', '20', '--max-time', '180',
                    '--output', str(file), url], check=True)


def fetch(path, expected, target, scratch):
    name = Path(path).name
    archive = scratch / 'quelle'
    if path == MANIFESTO:
        raise ValueError('CSV für MPDS2025a nach Anmeldung beziehen und am angegebenen Pfad speichern (siehe datenbezug/README.md).')
    if path in {WDI, LOOKUP}:
        raise ValueError('Datei ist Bestandteil der Veröffentlichung. Bitte aus demselben Paket wiederherstellen.')
    if path == CSES:
        download(CSES_URL, archive)
        checked(archive, 'b4b4cef34c21f0023eaeb1e94319e0bd5c291f3bebbaa85bc5dc9d8b0c926637')
        with zipfile.ZipFile(archive) as source, source.open('cses5.rdata') as item, target.open('wb') as out:
            shutil.copyfileobj(item, out)
    elif path == VDEM:
        download(VDEM_URL, archive)
        checked(archive, '39b412d39a061c18f20c98e4ad4d6355b05a0441df31be4ee9aec420dc3d95ea')
        subprocess.run(['Rscript', '--vanilla', str(HERE / 'vdem_export.R'), str(archive), str(target)], check=True)
    elif name in BLOBS:
        url = 'https://api.github.com/repos/popu-list/popu-list.github.io/git/blobs/' + BLOBS[name]
        download(url, archive)
        blob = json.loads(archive.read_text(encoding='utf-8'))
        if blob['sha'] != BLOBS[name] or blob['encoding'] != 'base64':
            raise ValueError('GitHub hat das angeforderte Datenobjekt nicht geliefert.')
        target.write_bytes(base64.b64decode(blob['content']))
    elif path == PARTYFACTS:
        try:
            download(FILES[name], target)
            checked(target, expected)
        except (subprocess.CalledProcessError, ValueError) as error:
            print(f'Party Facts: {error}. Verwende den archivierten ID-Auszug.', file=sys.stderr)
            checked(PARTYFACTS_EXTRACT, EXTRACT_HASH)
            shutil.copyfile(PARTYFACTS_EXTRACT, target)
    else:
        download(FILES[name], target)


def inputs(group):
    files = {}
    if group in ('alle', 'cses'):
        files.update({CSES: '04e327f1f0031747d0922383059fdfeb86deadcda40ca2609b18ba2b40b08ada',
                      LOOKUP: '6a3a47122db5f7506f7859a759bbf34b811bdd9b2d5563685ab6e788b8646cfc'})
    if group in ('alle', 'kontext'):
        with (ROOT / 'ablauf' / 'kontext_eingaben.tsv').open(encoding='utf-8') as stream:
            for row in csv.DictReader(stream, delimiter='\t'):
                files[row['pfad']] = row['sha256']
    return files


def main():
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument('--gruppe', choices=['alle', 'cses', 'kontext'], default='alle', help='Umfang der Datenprüfung')
    cli.add_argument('--pruefen', action='store_true', help='Nur vorhandene Dateien prüfen (offline)')
    cli.add_argument('--ziel', type=Path, default=ROOT, help='Paketwurzel mit Unterordner data (Standard: dieses Paket)')
    args = cli.parse_args()
    files = inputs(args.gruppe)
    complete = 0
    for path, expected in files.items():
        target = args.ziel / path
        try:
            if target.is_file():
                result = state(target, path, expected)
            elif args.pruefen:
                raise FileNotFoundError('Datei fehlt')
            else:
                target.parent.mkdir(parents=True, exist_ok=True)
                with tempfile.TemporaryDirectory(dir=target.parent) as tmp:
                    staged = Path(tmp) / 'ausgabe'
                    fetch(path, expected, staged, Path(tmp))
                    result = state(staged, path, expected)
                    staged.replace(target)
            print(f'{result}  {path}', flush=True)
            complete += 1
        except (EOFError, OSError, ValueError, KeyError, zipfile.BadZipFile, subprocess.CalledProcessError) as error:
            print(f'OFFEN  {path} — {error}', flush=True)
    print(f'{complete}/{len(files)} Eingabedateien geprüft.')
    return int(complete != len(files))


if __name__ == '__main__':
    sys.exit(main())
