"""Station 8, batch 7: count the manuscript's words for the journal's limit (Political Behavior, 9,000).

Usage: python3 -I stations/scratch/21_count_words.py
Counts by whitespace, as `wc -w` does, with headings, citations and footnotes in, and without the "*DRAFT.*" marks.
Counted: the body of each section. Not counted: title, abstract, references, banners, notes, supplement.
Captions: the title and note of Table 1 (04b) and the captions of Figures 1 to 4 (05). Table contents are listed apart.
"""
import re
from pathlib import Path

S = Path(__file__).resolve().parents[1]
wc = lambda t: len(re.sub(r'^\*DRAFT\.\*$', '', t, flags=re.M).split())
blocks = lambda f: re.split(r'\n---\n', (S / f).read_text())
B = [('01 introduction', '01_story_and_question.md', 1000), ('02c literature', '02c_literature.md', 1200),
     ('03 hypotheses', '03_hypotheses.md', 500), ('04 context', '04_context.md', 400),
     ('04b data and methods', '04b_data_methods.md', 1500), ('05 results', '05_results.md', 1300),
     ('06 discussion', '06_discussion.md', 1300), ('07 conclusion', '07_conclusion.md', 600)]
total = 0
print(f'{"section":<24}{"words":>7}{"budget":>8}{"all above the notes":>21}')
for name, f, cap in B:
    b = blocks(f)
    if f.startswith('01'):
        body = b[0][b[0].index('\n## Introduction'):]
    elif f.startswith('02c'):
        body = b[0][b[0].index('\n## '):]
    else:
        body = b[1]
    n = wc(body); total += n
    above = wc(re.split(r'\n## (?:Notes for him|Checklist)', (S / f).read_text())[0])
    print(f'{name:<24}{n:>7}{cap:>8}{above:>21}' + ('' if n <= cap else '   OVER'))
tab = blocks('04b_data_methods.md')[2]
rows = '\n'.join(l for l in tab.splitlines() if l.startswith('|'))
cells = wc(re.sub(r'[|]|-{3,}', ' ', rows))
caps = wc('\n'.join(l for l in tab.splitlines() if not l.startswith('|'))) + wc(re.sub(r'^## .*$', '', blocks('05_results.md')[2], flags=re.M))
total += caps
print(f'{"captions":<24}{caps:>7}{300:>8}' + ('' if caps <= 300 else '   OVER'))
print(f'{"TOTAL":<24}{total:>7}\nwith the contents of Table 1 ({cells}): {total + cells}')
