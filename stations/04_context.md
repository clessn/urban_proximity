# Station 4 · The Canadian context (DRAFT, 2026-12-15)

*DRAFT for him to rewrite; cut to length 2026-12-15 (seventh batch). AI-drafted, one sentence per line. A short section for readers outside Canada, placed before the data and methods (`04b_data_methods.md`). Every count is printed by `stations/scratch/19_front_figures.R`; citation keys from `02a_corpus.bib`.*

---

## The Canadian context

**What reserves are.**
First Nations are one of three Indigenous peoples in Canada, with the Métis and the Inuit [@White2015, p. 281].
The Indian Act defines a reserve as "a tract of land, the legal title to which is vested in Her Majesty, that has been set apart by Her Majesty for the use and benefit of a band" [@IndianAct1985, s. 2(1)], that is, of a First Nations community.
Some reserves go back to treaties: in 1873, by the government's text of Treaty 3, 55,000 square miles were surrendered in exchange for "much smaller reserves", annuities, and other goods and services [@Denis2015, pp. 223-224].
Indigenous peoples are more likely than others in Canada to have low incomes and to be unemployed, and have a lower life expectancy [@White2015, p. 281].
We study 1,021 First Nations communities in the ten provinces; 990 are reserves in the census sense, and we call them all reserves (Supplement S3).

**What the index measures.**
The Community Well-Being index, published by Indigenous Services Canada, combines census data on income, education, housing and labour-force activity into one score per community, from 0 to 100 [@ISC2015].
In 2021, the 607 First Nations communities with a score averaged 62, against 79 for 3,725 non-Indigenous communities.
In the scores we use, First Nations communities range from 32 to 87.
We call a reserve well-off if it is in the top quarter (65 or more) and poor if it is in the bottom quarter (50 or less).
Well-off is relative to other reserves: only 14 of the 175 well-off ones score above the 2016 average of non-Indigenous communities.

**Why the geography matters.**
Living conditions vary with location.
Of the 167 poor reserves, 92 are in Manitoba and Saskatchewan, and at least 159 lie outside any metropolitan area or smaller urban centre.
Of the 175 well-off ones, 130 are in Ontario and British Columbia.
Most are rural too, but of the 56 scored reserves that we can place inside a metropolitan area, 34 are well-off and one is poor.
So 88% of non-Indigenous adults live in ridings closer to a well-off reserve than to a poor one.
Distance to the nearest reserve alone would not say which kind is near, so we measure the distance to each.

---

## Notes for him (not part of the section; not counted)

**Seventh batch (2026-12-15): the definition, and the cut.**

- **The definition of a reserve is now the Indian Act's,** subsection 2(1), "reserve", paragraph (a), word for word; bib entry `IndianAct1985`.
  Paragraph (b) adds that, for most of the Act, a reserve "includes designated lands" (land whose rights a band has released or surrendered other than absolutely); the text leaves it out.
  **How it was read:** the Justice Laws page (https://laws-lois.justice.gc.ca/eng/acts/I-5/section-2.html) answered with a browser check (HTTP 403) on 2026-12-15, so the wording comes from the Department of Justice's own XML of the Act (https://github.com/justicecanada/laws-lois-xml, `eng/acts/I-5.xml`; last amended 2019-08-15; the file is stamped 2025-07-24, the repository's index gives 2026-11-30 as the last consolidation). **To do in a browser:** open the page once and compare.
  "That is, of a First Nations community" is our gloss; the Act defines a band as "a body of Indians" for whose use and benefit such lands were set apart, among other cases.
- **Moved to Supplement S3:** the plain-words definition, the tax exemption, where Treaty 3 applies, what the 31 communities that are not census reserves are, and the closing sentences on the geography (the three-province one is in 04b).
- **Overlap with 04b settled:** the components of the index and the two cut-offs are here only.
- **The quote checker** (`scratch/14_verify_literature_quotes.py`) fails on this quote: it wants a page number and a cached article, so it takes the next citation, Denis. Checked against the XML instead: found word for word.
- Older notes below keep the old numbers (Table A2, "additional check 9"); the mapping is in the notes of `05_results.md`.

**New section (sixth batch, 2026-12-15; fix 2 of `08_review_and_journal.md`).** It says what a reader outside Canada needs before 04b, and no more: no hypothesis, no result.

- **New corpus passages** (read on the page, not in 02b or 02c before): Denis2015, pp. 223–224 (Treaty 3) and White2015, pp. 281 and 289. White and colleagues write "Aboriginal"; the section keeps "Indigenous" outside quotes. Their figures on disadvantage cite Statistics Canada (2010, 2013), so they are dated; the sentence gives directions, not numbers.
- **The index:** the catalogue record (`ISC2015`, printed by `scratch/20_resolve_film.py`) gives the four components and the census source; the 2021 data dictionary (`data/dl_context/cwb/CWB_2021_Data_Dictionary.csv`, not tracked by git) says a score needs a weighted population of at least 65. The 0–100 range is 04b's. `ISC2015` carries the year the dataset was first published; it has been updated since and holds the 2016 and 2021 scores.
- **Two sets of scores.** The 62 and 79 (62.4 and 78.7) are the official 2021 file. "The scores we use" are 2016 first, then 2021, then 2011 (04b). The 14 of 175 compares those with the 2016 non-Indigenous average (77.5).
- **Metropolitan location** comes from `reserves_cwb.rds` (Statistics Canada metropolitan areas and agglomerations), which lacks 23 of the 626 scored communities, hence "that we can place" and "at least". By that file 110 of the 175 well-off reserves are outside any urban centre.
- **Not said, because no source at hand supports it:** why some communities are better off than others, and how many Indigenous people live off reserve (06 names that as a limitation).
- **Overlap with 04b:** the components of the index, the two cut-offs and the three-province sentence are in both. At assembly, cut them from 04b's "Data" and "Variables", which can then point here.

**Checks.** `scratch/14_verify_literature_quotes.py` on this file (reading-order texts): 2 quotes found on their pages, 0 failures, no causal word outside quotes.
**Word count** (that script's word pattern, title excluded): 445 with citations, 432 without.
