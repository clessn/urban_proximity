# Station 1: the story and the question

*Urban proximity paper (Pelletier and Foisy). Drafted 2026-12-02 for stamping. Scratch code: `stations/scratch/`.*

## State of the evidence

1. **Which file fed which model.** `models.rds` (m1–m5, script 03) used `proximity_fed_enhanced` (its CWB values match exactly). `models_revised.rds` (mA–mD, script 03b) used `_corrected`. The headline result (urban × distance to a top-quartile reserve, script 04) was never saved. It ran on `_enhanced` until commit 527a3c2, then on `_v2`. I re-ran script 04's exact specification on both files from `analysis_dataset.rds` (`scratch/02`).
2. **Distance × CWB (the README's core claim) is null in every saved model.** m3: b = −0.016, clustered p = .70 (F-test against m2, p = .64). m5 (resentment): p = .18. mB (thermometer, `_corrected` file, where no respondent drops, N = 16,334): p = .17, and the sign flips to positive. mD (riding-mean resentment): p = .09. So the null does not come from the missing-CWB drop (point 5).
3. **"−0.011 → −0.021, stronger" belongs to another term.** It is urban × log distance to a top-quartile reserve, with the thermometer as outcome (p = .02 with v1, p < .001 with v2). On the other outcomes, v2 *weakened* it. Discrimination: −0.018 (p = .007) became −0.014 (p = .07). Resentment: p = .004 became p = .04. Full scale: p = .002 became p = .01. Urban residence alone predicts warmer views on all outcomes (−0.013 to −0.050, all p < .01). In v2 the effect is strongest on affect, the opposite of what AGENTS.md and the skeleton's Finding 2 say. Note also that `dv_discrim` and `dv_resentment` share 2 of their 3 items.
4. **Gaps.** There is no placebo (distance to a bottom-quartile reserve, or to any reserve), so "prosperous reserve" cannot yet be told apart from "any reserve". No three-way model exists in `R/`: the skeleton's Finding 3 and the "Model E" in AGENTS.md have no code behind them.
5. **Who drops when CWB is missing.** Going from m1 to m2 drops 7,687 of 16,334 respondents (47%). They come from the 150 of 338 ridings whose nearest reserve has no score. For 118 of those 150 ridings, the nearest reserve has no census population at all; they include Kahnawake, Six Nations, Akwesasne and Tsuu T'ina. A repo note calls these "incompletely-enumerated", and ISC scores only communities "enumerated in the census". The other 32 have 55 people or fewer, below ISC's cutoff of 65. The dropped respondents differ from those kept:
   - more urban: .75 vs .68;
   - closer to a reserve: median 30 vs 43 km;
   - 1.1 thermometer points warmer within province (p = .02);
   - 62% of Quebec respondents drop.

   The drop removes exactly the near-city cases the theory is about. v2 cuts the unscored ridings to 80, but no CWB model was run on it.
6. **The "3.3×" figure is a mix-up.** It divides the Q1 *median* (367.3 km) by the Q4 *mean* (110.7 km). Like for like, `_enhanced` gives 3.7× on means (408 vs 111 km) and 4.8× on medians. `_v2` gives 4.1× on means and 3.7× on medians. All are unweighted riding centroids. It needs fixing in `main.tex`.
7. All of the above came from `data-clean/`. The raw CES was not needed, because `analysis_dataset.rds` holds the CES columns these specifications use, for non-Indigenous respondents.

## Hooks

### Hook 1: The reserves Canadians can see

> In 2021, Ottawa scored 4,382 Canadian communities on its Community Well-Being index. The one at the very bottom, at 33 out of 100, was Fox Lake 162, a First Nations reserve in Alberta. Ninety-three of the hundred lowest-scoring communities in the country were First Nations. Yet these are not the reserves most Canadians live beside. Of the 54 reserves with a score that lie inside a census metropolitan area, 38 rank in the top quarter of scored reserves, and exactly one ranks in the bottom quarter. Burrard Inlet 3, in metropolitan Vancouver, scores 89, higher than 4,332 of the 4,382 communities measured. The First Nations that urban Canadians can see are, by the government's own measure, among the best-off in the country.

- **Sources.**
  - Indigenous Services Canada, *Overview of the Community Well-Being index, 1981 to 2021* (modified 2024-10-31), https://www.sac-isc.gc.ca/eng/1704400297800/1704400348268. It gives "93 of the 100 lowest CWB scores in Canada belonged to First Nations communities", the First Nations mean of 62.4 and the non-Indigenous mean of 78.7.
  - Scores and ranks: the official CWB 2021 CSV (open.canada.ca dataset 56578f58-a775-44ea-9cc5-9bf7c78410e6), recomputed in `scratch/05`.
  - The 54/38/1 split: our `reserves_cwb.rds`, with quartiles over its 556 scored reserves (`scratch/03`).
- **Research question.** Are non-Indigenous Canadians who live near prosperous reserves, city dwellers in particular, less likely to believe that Indigenous peoples face discrimination and structural disadvantage?
- **Can our data answer it?** Partly, yes. Script 04's urban × distance-to-a-top-quartile-reserve term points the predicted way on all four outcomes. With v2 it is clear for affect, resentment and the full scale, and it reaches only p = .07 for discrimination (point 3). One check is still needed before the paper can say "prosperous": the placebo with distance to a bottom-quartile reserve (`log_dist_cwb_q1_km` is already in both files). The three-way model also has to be written. No new data is needed.

### Hook 2: Kamloops, summer 2021

> On 28 May 2021, two federal ministers called "yesterday's news of the discovery of 215 bodies found in the area around the Kamloops Indian Residential School" a reminder of the harms that Survivors and their families continue to suffer. The school, open from 1890 to 1978, stands on Kamloops Indian Reserve No. 1, the lands of Tk̓emlúps te Secwépemc. By the government's own Community Well-Being index, that reserve scores 83. That is above the average non-Indigenous community in Canada (78.7), and only three of the 607 First Nations communities measured score higher. Less than twelve weeks later, the Canadian Election Study went into the field. The reserve where the school stands is not a typical First Nation. By the government's measure, it is one of the most prosperous, on the edge of a city.

- **Sources.**
  - Crown-Indigenous Relations and Northern Affairs Canada, "Statement on the discovery around Kamloops Indian Residential School", 28 May 2021, https://www.canada.ca/en/crown-indigenous-relations-northern-affairs/news/2021/05/statement-on-the-discovery-around-kamloops-indian-residential-school.html. The 215 figure was a preliminary radar finding. The hook uses the statement's own words; it does not say "remains confirmed".
  - Parks Canada, "The Former Kamloops Indian Residential School National Historic Site", https://parks.canada.ca/culture/designation/lieu-site/pensionnat-kamloops-residential-school. It gives the location on Kamloops Indian Reserve #1 and the years 1890–1978.
  - CWB 2021 CSV (`scratch/05`). CES field dates: campaign survey 17 Aug to 20 Sep 2021 (from the data).
- **Research question.** Do Canadians read the condition of Indigenous peoples from the First Nation nearest to them? That is: does the well-being of the nearest reserve change how proximity relates to attitudes?
- **Can our data answer it?** The question can be asked, but the current results do not carry it. Distance × CWB is null in every saved model, including mB on the `_corrected` file, where nobody drops (points 2 and 5). A new design would be needed for this question, not just a rerun. Whether the Kamloops news *shifted* attitudes cannot be answered from one cross-section. That would need comparable items in an earlier wave (e.g. CES 2019), which I have not checked. Tone note: if used, the opening must stay grave. The point is about who is visible, not a twist on the tragedy.

### Hook 3: Boil water since 1995

> Since February 1995, the 374 people living on the reserve of Neskantaga First Nation, in Ontario, have been under a boil water advisory. It became long-term in February 1996. As of September 2026, the federal government's own tracker still listed its projected lift date as "TBD". Ninety-three of the hundred lowest-scoring communities on Ottawa's own well-being index are First Nations, and the federal ridings where voters live are, on average, about four times farther from a bottom-quarter reserve than from a top-quarter one. In 2021, 38 percent of non-Indigenous respondents to the Canadian Election Study wanted the federal government to spend more on reconciliation with Indigenous peoples. More than one in five wanted it to spend less.

- **Sources.**
  - Indigenous Services Canada, "Neskantaga First Nation" (drinking water advisory page, modified 2026-09-22), https://www.sac-isc.gc.ca/eng/1614887856664/1614887885919. It gives "set in February 1995 and became long-term in February 1996", "374 people living on reserve" and "Projected lift date: TBD".
  - "93 of the 100": ISC CWB overview (Hook 1 source). "About four times": our riding-centroid distances, 3.7× to 4.1× on means (point 6).
  - Spending shares: CES 2021, `cps21_spend_rec_indi`, non-Indigenous respondents, campaign-survey weights. Spend more 37.9%, same 33.5%, less 21.6% (`scratch/04`).
  - I did not open a source saying the advisory is "the longest in Canada", so the hook does not say it.
- **Research question.** Does living far from the poorest First Nations, and near only prosperous ones, lower support for federal spending on reconciliation?
- **Can our data answer it?** Yes in principle: the spending item has N ≈ 20,300, and distances to bottom- and top-quartile reserves are already in the files. But no result exists. `R/04_cwb_targeted_hypotheses.R` was written for this ("H1 spending"), and neither its output nor its commit records a result. It would be a new analysis at a later station.

## My pick

**Hook 1**: it is the only hook whose question the existing results already partly carry, and it rests entirely on government figures and our own data.
