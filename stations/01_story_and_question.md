# Station 1 · Story and question (v2, 2026-12-02)

*Stamped by him on 2026-12-02 (rules of 2026-12-02: measurement language, no causal claims, hypotheses only after the literature). v1 (three hooks, "the reserves Canadians can see") is in git history (f4e57af).
v2 follows his framing of 2026-12-02: Richard Desjardins's* Le Peuple invisible *and the question
"where does this ignorance come from?"*

## The hook (opening prose, draft)

In 2007, the National Film Board released *Le Peuple invisible*, a documentary by Richard Desjardins
and Robert Monderie on the Algonquin nation and the conditions in which its communities live today.
The title says it all: a people living inside one of the richest countries in the world, in conditions
most of their fellow citizens would associate with somewhere else, and whom most of those citizens
never see. Canadians are quick to judge the poverty of distant countries; the poverty within their own
borders barely registers.

That invisibility has a geography. Most Canadians do live near a reserve, but not near the ones the
film is about. Half of Canadians live within 57 km of a reserve in the best-off quarter of First Nations
communities; the median distance to one in the worst-off quarter is 229 km. Forty-five percent live
within 50 km of a best-off reserve; seven percent live within 50 km of a worst-off one. The reserves
Canadians can see are, overwhelmingly, the ones that are doing comparatively well.

## The question

**Is living near reserves, and near which reserves, associated with whether non-Indigenous Canadians
recognise Indigenous disadvantage?**

We do not measure knowledge of living conditions: the 2021 Canadian Election Study has no such item.
We measure **recognition of Indigenous disadvantage**, with a three-item scale: rejecting that Indigenous peoples should get ahead "without special favours"; agreeing they have "gotten less than they deserve"; and agreeing colonialism and discrimination "created conditions" that hold them back (one factor; α = .85; N = 12,990).
The film motivates the question; the paper only claims what this scale measures.

---

## Notes for him (not part of the text)

What we can say: associations in one cross-section, with respondents located by riding. No causal
language ("effect", "drives", "makes", "comes from"): "is associated with", "is higher among",
"accounts for part of the difference".

Hypotheses are **not** set here: they come after the literature review (station 3), derived from it.
The analyses already run (`stations/notes/*.md`) are exploratory evidence for choosing the question; the
paper's tests are specified at stations 3 and 4.

α: the standardised Cronbach's α on the main analysis sample (2026-12-15; `05b_figures.R`), the one number used in every station.
Before, this file gave .84, computed on the 13,297 who answered all three items (`stations/scratch/09`).

### Sources for the hook (opened 2026-12-02)

- NFB / ONF film page, *Le Peuple invisible* (2007, Richard Desjardins and Robert Monderie):
  https://www.onf.ca/film/peuple_invisible ; English title *The Invisible Nation*:
  https://www.nfb.ca/film/invisible_nation/
- Wikipedia, "The Invisible Nation" (year, directors, producer Colette Loumède):
  https://en.wikipedia.org/wiki/The_Invisible_Nation
- Distances: computed from `data-clean/proximity_fed_v2.csv` and CES 2021 weights
  (`cps21_weight_general_all`), 2026-12-02.
- To check before the paper: the film's exact communities and the facts we cite from it (watch or read
  the NFB teaching guide https://www3.onf.ca/sg/100555.pdf).
