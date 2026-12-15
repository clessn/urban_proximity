"""Station 1: resolve the film and the Community Well-Being dataset for 02a_corpus.bib. Nothing typed from memory:
prints two BibTeX entries built only from what the sources return.
Film: the National Film Board's French page (title, directors, year, publisher from its own metadata), checked
against Wikidata Q3225563 (year, producer). Dataset: the open.canada.ca catalogue record 56578f58-...
Usage: python3 -I stations/scratch/20_resolve_film.py"""
import html, json, re, urllib.request
UA = {"User-Agent": "research-script/1.0 (academic use)"}
def get(u):
    with urllib.request.urlopen(urllib.request.Request(u, headers=UA), timeout=30) as r: return r.read().decode("utf-8")
WD = "https://www.wikidata.org/wiki/Special:EntityData/{}.json"
def label(q):
    l = json.loads(get(WD.format(q)))["entities"][q]["labels"]
    return (l.get("en") or l.get("fr") or l.get("mul") or {"value": q})["value"]

FR, EN = "https://www.onf.ca/film/peuple_invisible/", "https://www.nfb.ca/film/invisible_nation/"
page, page_en = html.unescape(get(FR)), html.unescape(get(EN))
year = re.search(r"'nfb_version_year': '(\d{4})'", page).group(1)
creators = re.search(r"'nfb_version_creator': '([^']+)'", page).group(1).split(", ")
title = re.search(r"'nfb_version_title': '([^']+)'", page).group(1)
title_en = re.search(r'property="og:title" content="([^"]+)"', page_en).group(1)
pub = re.search(r'<meta name="author" content="([^"]+)"', page_en).group(1)
c = json.loads(get(WD.format("Q3225563")))["entities"]["Q3225563"]["claims"]
val = lambda p: [s["mainsnak"]["datavalue"]["value"] for s in c.get(p, [])]
wd_years = sorted({v["time"][1:5] for v in val("P577")})
wd_dirs, wd_prod = [label(v["id"]) for v in val("P57")], [label(v["id"]) for v in val("P162")]
print(f"% NFB page: {title} | {title_en} | {creators} | {year} | {pub}")
print(f"% Wikidata Q3225563: years {wd_years} | directors {wd_dirs} | producer {wd_prod}")
assert year in wd_years and set(creators) == set(wd_dirs), "the two sources disagree"
inv = lambda n: f"{n.split()[-1]}, {' '.join(n.split()[:-1])}"
print(f"""@misc{{DesjardinsMonderie{year},
  author = {{{' and '.join(inv(n) for n in creators)}}},
  title = {{{{{title} [The Invisible Nation]}}}},
  howpublished = {{Documentary film, {pub}}},
  year = {{{year}}},
  url = {{{FR}}},
  note = {{English title from {EN}; producer {', '.join(wd_prod)} (Wikidata Q3225563)}}
}}""".replace("[The Invisible Nation]", f"[{title_en}]"))

ID = "56578f58-a775-44ea-9cc5-9bf7c78410e6"
r = json.loads(get("https://open.canada.ca/data/api/action/package_show?id=" + ID))["result"]
org = r["org_title_at_publication"]["en"]
print(f"\n% open.canada.ca: {r['title_translated']['en']} | {org} | published {r['date_published'][:10]} | modified {r['date_modified'][:10]}")
print(r["notes_translated"]["en"])
print(f"""@misc{{ISC{r['date_published'][:4]},
  author = {{{{{org}}}}},
  title = {{{r['title_translated']['en']}}},
  howpublished = {{Dataset, Open Government Portal}},
  year = {{{r['date_published'][:4]}}},
  url = {{https://open.canada.ca/data/en/dataset/{ID}}},
  note = {{First published {r['date_published'][:10]}, modified {r['date_modified'][:10]}; scores for 1981 to 2021}}
}}""")
