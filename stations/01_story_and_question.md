# Station 1 · Story and question (v2, 2026-12-02)

*Draft for his stamp. v1 (three hooks, "the reserves Canadians can see") is in git history (f4e57af).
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
film is about. Half of Canadians live within 63 km of a reserve in the best-off quarter of First Nations
communities; the median distance to one in the worst-off quarter is 218 km. Forty-four percent live
within 50 km of a best-off reserve; seven percent live within 50 km of a worst-off one. The reserves
Canadians can see are, overwhelmingly, the ones that are doing comparatively well.

## The question

**Where does Canadians' blindness to Indigenous deprivation come from? Does it come from what they can
see, the reserves near them, or from somewhere else?**

Outcome: whether people recognise Indigenous disadvantage or see Indigenous peoples as privileged: the
3-item scale (Indigenous peoples should get ahead "without special favours"; they have "gotten less than
they deserve"; colonialism and discrimination "created conditions" that hold them back), CES 2021,
validated (one factor, alpha .84, N = 13,297; `stations/scratch/09`).

## Can our data answer it? What we already know

- **What people can see:** the CES places each respondent by riding; the Community Well-Being index
  scores each reserve. We can measure the distance to the nearest best-off and worst-off reserve
  (the figures above: weighted CES respondents, scored reserves only; 28 reserves not enumerated in
  2021, such as Kahnawake, are left out of the quartiles).
- **First answer, from the tests already run:** what people can see does **not** shape these beliefs
  much. Living near a poor reserve does not make people recognise disadvantage more
  (`rural_gap.md`, test 3); living near better-off, urban or commercial reserves makes people slightly
  warmer, not more resentful (`commerce_reserves.md`, `reserve_market_access.md`).
- **Where it does come from:** where people live and what they think. Rural and small-town Canadians
  score 9 points higher (0–1 scale) than city dwellers; about half of that travels with left-right and
  party, and most of the rest with how far people live from services (`rural_gap.md`,
  `rural_gap_context.md`). The pattern is not specific to Indigenous peoples: it is part of a wider rural
  pattern toward minorities and progressive spending.

So the paper's arc: an invisible people (the hook) → is the blindness about exposure? (the question) →
no: it is about place and ideology (the answer), which matters because it means showing Canadians the
reserves near them would not, by itself, change what they believe.

## Sources for the hook (opened 2026-12-02)

- NFB / ONF film page, *Le Peuple invisible* (2007, Richard Desjardins and Robert Monderie):
  https://www.onf.ca/film/peuple_invisible ; English title *The Invisible Nation*:
  https://www.nfb.ca/film/invisible_nation/
- Wikipedia, "The Invisible Nation" (year, directors, producer Colette Loumède):
  https://en.wikipedia.org/wiki/The_Invisible_Nation
- Distances: computed from `data-clean/proximity_fed_v2.csv` and CES 2021 weights
  (`cps21_weight_general_all`), 2026-12-02.
- To check before the paper: the film's exact communities and the facts we cite from it (watch or read
  the NFB teaching guide https://www3.onf.ca/sg/100555.pdf).
