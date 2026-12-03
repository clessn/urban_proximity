"""Station 2b: check every quote in stations/02b_factions.md against the full texts.

Usage: python3 -I stations/scratch/13_verify_factions_quotes.py <textdir> <pagemap.json>

<textdir> holds one reading-order text per source (`pdftotext` without -layout, from the
Zotero PDFs of group 5120604, collection GVLP7N8S), named <Stem>.txt; pages split on form feeds.
<pagemap.json> gives, per stem, {"offset": k}: printed page = PDF page index + k.
The PDFs and texts stay out of the repository (copyright).

Every straight-double-quoted span in the body of the map is a quote. It is attributed to the next
citation "Key, p. N" (optionally "submitted version," or "OSF preprint," before the page) within
MAX_GAP characters, and must be found in that source's text on that printed page. Roman page
numbers (front matter) are taken as PDF page index = value (true for Enos 2017). Exit 1 otherwise.
"""
import json, re, sys
from pathlib import Path

KEY_TO_STEM = {
    'PettigrewTropp2006': 'Pettigrew2006', 'DixonDurrheimTredoux2005': 'Dixon2005',
    'Barlow2012': 'Barlow2012', 'RothbartJohn1985': 'Rothbart1985', 'WeberCrocker1983': 'Weber1983',
    'TverskyKahneman1973': 'Tversky1973', 'Denis2015': 'Denis2015', 'Enos2014': 'Enos2014',
    'Enos2017': 'Enos2017', 'Hangartner2019': 'Hangartner2019', 'MoConn2018': 'Mo2018',
    'Thal2017': 'Thal2017', 'Christensen2024': 'Christensen2024', 'BoboHutchings1996': 'Bobo1996',
    'Quillian1995': 'Quillian1995', 'Bobo1999': 'Bobo1999', 'OliverMendelberg2000': 'Oliver2000',
    'OliverWong2003': 'Oliver2003', 'Hopkins2010': 'Hopkins2010', 'Enos2016': 'Enos2016',
    'GoldmanHopkins2020': 'Goldman2020', 'CoolsFinseraasRogeberg2021': 'Cools2021',
    'AnollDavenportLienesch2025': 'Anoll2025', 'Wong2025': 'Wong2025', 'Gravelle2018': 'Gravelle2018',
    'KamBurge2018': 'Kam2018', 'PeytonHuber2021': 'Peyton2021_osf', 'StephensDougan2023': 'StephensDougan2023',
    'White2015': 'White2015', 'BeauvaisStolle2022': 'Beauvais2022', 'BeauvaisWilliamson2026': 'Beauvais2026',
    'Krashinsky2025': 'Krashinsky2025', 'Hale2023': 'Hale2023', 'BescoMatthews2026': 'Besco2026',
    'BantingThompson2021': 'Banting2021', 'Wolfe2006': 'Wolfe2006', 'Gilens1996': 'Gilens1996',
    'Kuklinski2000': 'Kuklinski2000', 'LutzBitschnau2023': 'Lutz2023', 'Dinesen2025': 'Dinesen2025',
    'Schaeffer2026': 'Schaeffer2026', 'NewmanJohnstonLown2015': 'Newman2015', 'Munis2022': 'Munis2022',
    'BorweinLucasWoodMacLean2026': 'Borwein2026', 'NemereverRogers2021': 'Nemerever2021',
    'Maxwell2019': 'Maxwell2019', 'Gallego2016': 'Gallego2016',
}

CITE = re.compile(r'([A-Z][A-Za-z]+\d{4}[a-z]?),\s*(?:submitted version,\s*|OSF preprint,\s*)?'
                  r'pp?\.\s*([0-9]+|[ivxlc]+)(?:[-–]([0-9]+))?')
QUOTE = re.compile(r'"([^"]+)"')
MAX_GAP = 300
ROMAN = {'i': 1, 'v': 5, 'x': 10, 'l': 50, 'c': 100}


def roman(r):
    vals = [ROMAN[ch] for ch in r]
    return sum(-v if i + 1 < len(vals) and vals[i + 1] > v else v for i, v in enumerate(vals))


def norm(s):
    s = s.replace('­', '').replace('ﬁ', 'fi').replace('ﬂ', 'fl')
    s = re.sub(r'[‘’‛`´]', "'", s)
    s = re.sub(r'[“”„]', '"', s)
    s = re.sub(r'[‐-―]', '-', s)
    s = re.sub(r'(\w)-\s*\n\s*(\w)', r'\1\2', s)
    s = re.sub(r'\s+', ' ', s)
    s = s.replace('[', '').replace(']', '')
    return s.strip().lower()


def main():
    textdir, pagemap = Path(sys.argv[1]), json.load(open(sys.argv[2]))
    md = Path(__file__).resolve().parents[1] / '02b_factions.md'
    body = md.read_text().split('## 1. The camps', 1)[1]
    bad = n = 0
    for m in QUOTE.finditer(body):
        q = m.group(1)
        n += 1
        c = CITE.search(body, m.end())
        if not c or c.start() - m.end() > MAX_GAP:
            print(f'NO CITE  "{q[:60]}"'); bad += 1; continue
        key, pg, pg2 = c.group(1), c.group(2), c.group(3)
        stem = KEY_TO_STEM.get(key)
        if not stem:
            print(f'NO TEXT  {key}: "{q[:60]}"'); bad += 1; continue
        off = pagemap[stem]['offset']
        pages = (textdir / f'{stem}.txt').read_text(errors='ignore').split('\f')
        if pg.isdigit():
            i1, i2 = int(pg) - off, (int(pg2) if pg2 else int(pg)) - off
        else:
            i1 = i2 = roman(pg)
        span, nq = norm(' '.join(pages[i1 - 1:i2])), norm(q)
        if nq in span or nq.replace('-', '') in span.replace('-', ''):
            print(f'ok       {key} p.{pg}  "{q[:50]}"')
        else:
            where = [i + 1 + off for i, p in enumerate(pages) if nq in norm(p)]
            print(f'FAIL     {key} p.{pg}: "{q[:70]}"  found on: {where or "nowhere"}'); bad += 1
    print(f'\n{n} quotes checked, {bad} failed')
    sys.exit(1 if bad or n == 0 else 0)


if __name__ == '__main__':
    main()
