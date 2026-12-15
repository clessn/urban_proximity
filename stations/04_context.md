# Station 4 · The Canadian context (DRAFT, 2026-12-15)

*DRAFT for him to rewrite. AI-drafted, one sentence per line. A short section for readers outside Canada, placed before the data and methods (`04b_data_methods.md`). Every count is printed by `stations/scratch/19_front_figures.R`; citation keys from `02a_corpus.bib`.*

---

## The Canadian context

**What reserves are.**
Reserves are communities on land set apart for First Nations.
First Nations are one of three Indigenous peoples in Canada, with the Métis and the Inuit [@White2015, p. 281].
Some reserves go back to treaties: in 1873, by the government's text of Treaty 3, 55,000 square miles in what is now northwestern Ontario and eastern Manitoba were surrendered in exchange for "much smaller reserves", annuities, and other goods and services [@Denis2015, pp. 223-224].
Reserves also have a legal status of their own: the Indian Act exempts "personal property of an Indian or a band situated on a reserve" from taxation [@White2015, p. 289].
Indigenous peoples in Canada are more likely than others to have low incomes and to be unemployed, and have a lower life expectancy [@White2015, p. 281].
We study 1,021 First Nations communities in the ten provinces; 990 are reserves in the census sense, the others are settlements, Cree and Naskapi lands and Indian government districts, and we call them all reserves.

**What the index measures.**
The Community Well-Being index, published by Indigenous Services Canada, combines census data on income, education, housing and labour-force activity into one score per community, from 0 to 100 [@ISC2015].
In 2021, the 607 First Nations communities with a score averaged 62, against 79 for 3,725 non-Indigenous communities.
That average hides wide differences: in the scores we use, First Nations communities range from 32 to 87.
We call a reserve well-off if it is in the top quarter (65 or more) and poor if it is in the bottom quarter (50 or less).
Well-off is therefore relative to other reserves: only 14 of the 175 well-off ones score above the 2016 average of non-Indigenous communities.

**Why the geography matters.**
Living conditions vary with location.
Of the 167 poor reserves, 92 are in Manitoba and Saskatchewan, and at least 159 lie outside any metropolitan area or smaller urban centre.
Of the 175 well-off ones, 130 are in Ontario and British Columbia.
Most of these are rural too, but of the 56 scored reserves that we can place inside a metropolitan area, 34 are well-off and one is poor.
So most non-Indigenous Canadians live in ridings closer to a well-off reserve than to a poor one (88% of non-Indigenous adults).
For them, living near a reserve mostly means living near a comparatively well-off one, and distance to the nearest reserve alone would not say which kind is near.
We therefore measure the distance to each kind.
Only in Saskatchewan, Alberta and British Columbia do people both live near poor reserves and differ much in how near, which is where we test the poor side.

---

## Notes for him (not part of the section; not counted)

**New section (sixth batch, 2026-12-15; fix 2 of `08_review_and_journal.md`).** It says what a reader outside Canada needs before 04b, and no more: no hypothesis, no result.

- **The definition of a reserve has no citation.** "Land set apart for First Nations" is my plain wording; the corpus has no sentence that defines a reserve, and the brief allows no source from outside it. The natural source is the Indian Act's own definition (section 2), which I did not open. **To add at assembly, or to strike.**
- **New corpus passages** (read on the page, not in 02b or 02c before): Denis2015, pp. 223–224 (Treaty 3) and White2015, pp. 281 and 289. White and colleagues write "Aboriginal"; the section keeps "Indigenous" outside quotes. Their figures on disadvantage cite Statistics Canada (2010, 2013), so they are dated; the sentence gives directions, not numbers.
- **The index:** the catalogue record (`ISC2015`, printed by `scratch/20_resolve_film.py`) gives the four components and the census source; the 2021 data dictionary (`data/dl_context/cwb/CWB_2021_Data_Dictionary.csv`, not tracked by git) says a score needs a weighted population of at least 65. The 0–100 range is 04b's. `ISC2015` carries the year the dataset was first published; it has been updated since and holds the 2016 and 2021 scores.
- **Two sets of scores.** The 62 and 79 (62.4 and 78.7) are the official 2021 file. "The scores we use" are 2016 first, then 2021, then 2011 (04b). The 14 of 175 compares those with the 2016 non-Indigenous average (77.5).
- **Metropolitan location** comes from `reserves_cwb.rds` (Statistics Canada metropolitan areas and agglomerations), which lacks 23 of the 626 scored communities, hence "that we can place" and "at least". By that file 110 of the 175 well-off reserves are outside any urban centre.
- **Not said, because no source at hand supports it:** why some communities are better off than others, and how many Indigenous people live off reserve (06 names that as a limitation).
- **Overlap with 04b:** the components of the index, the two cut-offs and the three-province sentence are in both. At assembly, cut them from 04b's "Data" and "Variables", which can then point here.

**Checks.** `scratch/14_verify_literature_quotes.py` on this file (reading-order texts): 2 quotes found on their pages, 0 failures, no causal word outside quotes.
**Word count** (that script's word pattern, title excluded): 445 with citations, 432 without.
