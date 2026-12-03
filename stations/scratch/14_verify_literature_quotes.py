"""Station 2c: check the literature section (stations/02c_literature.md) mechanically.

Usage: python3 -I stations/scratch/14_verify_literature_quotes.py <textdir> <pagemap.json> [<section.md>]

Extends 13_verify_factions_quotes.py (same texts, same page map, same matching) to Pandoc citations:
1. Quotes: every straight-double-quoted span in the section body must be found in the full text of the
   next cited source ("[@Key, p. N]" or "pp. N-M") within MAX_GAP characters, on that printed page.
2. Not-read sources (02b list) may only be cited inside a bracket that also cites a full-text source.
3. Causal words (station rules) must not appear in our own prose (quoted spans are exempt).
4. Word count of the body, with and without the [@...] citation brackets.
The body is everything after the first '## ' heading and before the first line that is exactly '---'.
Exit 1 on any failure in 1-3.
"""
import importlib.util, json, re, sys
from pathlib import Path

here = Path(__file__).resolve().parent
spec = importlib.util.spec_from_file_location('v13', here / '13_verify_factions_quotes.py')
v13 = importlib.util.module_from_spec(spec); spec.loader.exec_module(v13)
KEY_TO_STEM, norm, roman, QUOTE, MAX_GAP = v13.KEY_TO_STEM, v13.norm, v13.roman, v13.QUOTE, v13.MAX_GAP
KEY_TO_STEM = dict(KEY_TO_STEM)

CITE = re.compile(r'@([A-Z][A-Za-z]+\d{4}[a-z]?),\s*pp?\.\s*([0-9]+|[ivxlc]+)(?:[-–]([0-9]+))?')
BRACKET = re.compile(r'\[([^\]]*@[^\]]*)\]')
KEY = re.compile(r'@([A-Za-z]+\d{4}[a-z]?)')
NOT_READ = {'Allport1954', 'Blumer1958', 'BrownHewstone2005', 'KinderSanders1996', 'Gilens1999',
            'Cramer2016', 'Regan2011', 'BonillaSilva2017', 'vanOorschot2000', 'ArmstrongLucasTaylor2022'}
CAUSAL = re.compile(r'\b(effects?|drives?|driven|driving|makes?|comes? from|because of|leads? to|'
                    r'shapes?|shaped|causes?|caused|impact)\b', re.I)


def main():
    textdir, pagemap = Path(sys.argv[1]), json.load(open(sys.argv[2]))
    md = Path(sys.argv[3]) if len(sys.argv) > 3 else here.parent / '02c_literature.md'
    text = md.read_text()
    body = text[text.index('\n## '):]
    body = re.split(r'\n---\n', body, maxsplit=1)[0]
    bad = n = 0

    print('== 1. quotes')
    for m in QUOTE.finditer(body):
        q = m.group(1); n += 1
        c = CITE.search(body, m.end())
        if not c or c.start() - m.end() > MAX_GAP:
            print(f'NO CITE  "{q[:60]}"'); bad += 1; continue
        key, pg, pg2 = c.groups()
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
            print(f'ok       {key} p.{pg}  "{q[:55]}"')
        else:
            where = [i + 1 + off for i, p in enumerate(pages) if nq in norm(p)]
            print(f'FAIL     {key} p.{pg}: "{q[:70]}"  found on: {where or "nowhere"}'); bad += 1
    print(f'{n} quotes checked')

    print('== 2. not-read sources')
    keys_used = set()
    for b in BRACKET.finditer(body):
        ks = set(KEY.findall(b.group(1))); keys_used |= ks
        nr = ks & NOT_READ
        if nr and not (ks - NOT_READ):
            print(f'ALONE    {sorted(nr)} in [{b.group(1)}]'); bad += 1
        elif nr:
            print(f'ok       {sorted(nr)} with {sorted(ks - NOT_READ)}')
    unknown = keys_used - set(KEY_TO_STEM) - NOT_READ
    print(f'keys cited: {len(keys_used)}; without a full text in the cache: {sorted(unknown) or "none"}')

    print('== 3. causal words outside quotes')
    prose = QUOTE.sub('', body)
    for ln in prose.splitlines():
        for w in CAUSAL.finditer(ln):
            print(f'CAUSAL   "{w.group(0)}": {ln.strip()[:90]}'); bad += 1

    print('== 4. word count')
    words = lambda s: len(re.findall(r"[A-Za-zÀ-ÿ0-9][A-Za-zÀ-ÿ0-9'’.\-–]*", s))
    no_head = '\n'.join(l for l in body.splitlines() if not l.startswith('#'))
    print(f'body words, headings excluded: {words(no_head)} with citation brackets, '
          f'{words(BRACKET.sub("", no_head))} without')

    print(f'\n{bad} failures')
    sys.exit(1 if bad or n == 0 else 0)


if __name__ == '__main__':
    main()
