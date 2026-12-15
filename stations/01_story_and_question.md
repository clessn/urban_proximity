# Station 1 · Story and question (DRAFT v3, 2026-12-15)

**DRAFT: the question and the measure below were reworded on 2026-12-15 and await his stamp; the hook is the stamped v2.**

*v2 stamped by him on 2026-12-02 (rules of 2026-12-02: measurement language, no causal claims, hypotheses only after the literature). v1 (three hooks, "the reserves Canadians can see") is in git history (f4e57af).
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

**Is living near reserves, and near which reserves, associated with how much resentment non-Indigenous
Canadians express towards Indigenous peoples?**

We do not measure knowledge of living conditions: the 2021 Canadian Election Study has no such item.
We measure an attitude, **Indigenous resentment**, a name we take from Beauvais and Stolle [@BeauvaisStolle2022, p. 69].
Our scale has three items: agreeing that Indigenous peoples should get ahead without special favours; disagreeing that they have "gotten less than they deserve"; and disagreeing that colonialism and discrimination "created conditions" that hold them back (one factor; α = .84; N = 12,990).
A higher score means more resentment, not less knowledge.
The film motivates the question; the paper only claims what this scale measures.

---

## Notes for him (not part of the text)

What we can say: associations in one cross-section, with respondents located by riding. No causal
language ("effect", "drives", "makes", "comes from"): "is associated with", "is higher among",
"accounts for part of the difference".

Hypotheses are **not** set here: they come after the literature review (station 3), derived from it.
The analyses already run (`stations/notes/*.md`) are exploratory evidence for choosing the question; the
paper's tests are specified at stations 3 and 4.

α: the raw Cronbach's α on the main analysis sample, .84495, given as .84 in every station (call of 2026-12-15; `05b_figures.R`).

### Reworded 2026-12-15 (calls of that day)

- **The outcome is now "Indigenous resentment"** (it was "perceived privilege" in the other stations and "recognition of Indigenous disadvantage" here). The items, the coding and the scores are the same.
- **The question changed with it.** "Recognise Indigenous disadvantage" no longer matches the measure: the second and third items are about disadvantage, but the first (no special favours) is about what Indigenous peoples should do, not about whether they are disadvantaged. The question now names the attitude measured.
- The literature section (`02c`, stamped) and the factions map (`02b`) still say "recognise Indigenous disadvantage", in their opening lines and elsewhere. They were not in this job's list and are not edited: to align at assembly.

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
