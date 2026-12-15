# Station 3 · Hypotheses (DRAFT v4, 2026-12-15)

*Draft for his stamp, not for circulation. Derived from the stamped literature section (`02c_literature.md`, stamped 2026-12-11) and the factions map (`02b_factions.md`): no new source, camp or claim. Citation keys from `02a_corpus.bib`; page numbers only where 2b or 2c already verified the passage. The hypothesis prose is AI-drafted (this project's setting), one sentence per line; everything else is notes. No data, models or results here: specifications are station 4's.*

*v2 follows his calls on the first draft (2026-12-12): the salience hypothesis on the nearest reserve of any kind is dropped; his original hunch (extrapolation) is the main hypothesis, with convergence and subtyping as its rivals; the scale is called **perceived privilege**; the Indigenous feelings thermometer comes in as a second outcome, to tell "negative" from "privileged".*

*v3 follows his call of 2026-12-15: H2 (convergence) is dropped as a hypothesis and kept as a reading of the thermometer; H1a and H1b are worded as higher and lower scores; the Disclosure is now in the text. H3 keeps its number and its wording.*

*v4 follows the calls of 2026-12-15 (second batch): the main outcome is renamed **Indigenous resentment**; H3 is restated as "no association larger than the smallest one of interest"; the labels H1a, H1b and H3 stay as the dated plan has them. See "Decisions, 2026-12-15 (second batch)" in the notes.*

**Outcomes and sign convention (fixed for the whole file).**
- Main outcome: the 3-item **Indigenous resentment** scale (mean; 0–1; **higher = more resentment towards Indigenous peoples**). Items (PES): agree they should work their way up "without special favours" (`pes21_ab_favors`); disagree they have "gotten less than they deserve" (`pes21_ab_deserve`); disagree that colonialism explains their conditions (`pes21_ab_col`). The 4-item scale is robustness only (his decision).
- Second outcome: the Indigenous feelings thermometer (CPS, `cps21_groups_therm_4`, 0–100), reversed and rescaled to 0–1 so that **higher = colder**, as in `R/05` and `R/06`. Run on the same respondents as the main outcome.
- Proximity: log(km + 1) from the respondent's riding to a reserve, as in `data-clean/proximity_fed_v2.csv`.
- So "living closer goes with more of the outcome" = a **negative** coefficient on log distance (β < 0); "living closer goes with less of it" = β > 0.
- "Well-off" = best-off quarter of scored First Nations communities on the Community Well-Being index (Q4, CWB ≥ 65); "poor" = worst-off quarter (Q1, CWB ≤ 50); cut-offs over v2's 626 scored communities.

---

## Hypotheses (prose, draft)

People rarely see the conditions of a whole group; they see the members who live near them.
A literature on judgement holds that people's picture of a group's conditions follows the members they happen to see [@TverskyKahneman1973]: affluent Americans' perceptions of national conditions track the conditions of their own neighbourhoods [@Thal2017, p. 401].
Disadvantage, in turn, is recognised where the structures that produce it are visible [@MoConn2018, p. 724].
On this reading, what matters is not how near a reserve is but which reserve is near.
Most Canadians who live near a reserve live near a comparatively well-off one, and few live near a poor one.
If the picture of Indigenous peoples' conditions is drawn from the communities people live near, a well-off reserve nearby should go with seeing little disadvantage, and a poor one with seeing more.
Indigenous resentment, as we measure it, is the view that Indigenous peoples should get ahead without special favours, have not received less than they deserve, and are not held back by what colonialism and discrimination created.
The step from seeing little disadvantage to more resentment follows from how this scale is defined: its items ask whether Indigenous peoples get more, or less, than they deserve, and answering that they have not received less, or are not held back, counts as more resentment.
On this scale, then, scores should be higher near a well-off reserve and lower near a poor one:

> **H1a.** Non-Indigenous Canadians who live closer to a well-off reserve have higher scores on Indigenous resentment.

> **H1b.** Non-Indigenous Canadians who live closer to a poor reserve have lower scores on Indigenous resentment.

Another literature predicts otherwise on the well-off side.

**Subtyping.**
The subtyping literature expects better-off members to leave the picture of the group untouched: the more atypical a member, the less that member is associated with the category [@RothbartJohn1985, p. 91], and high-status members of a stigmatised group are set apart as unrepresentative [@WeberCrocker1983, p. 976].
The one study on our ground fits this reading.
In Denis's Ontario town, whites recognise that remote northern reserves have few job opportunities, while assuming that people on nearby reserves "are as well off as whites" and calling them "Our Indians", set apart from northern First Nations [@Denis2015, pp. 229-230].
If well-off neighbours are treated as exceptions, then the view of Indigenous peoples as a whole should not track them:

> **H3.** Distance to a well-off reserve has no association with Indigenous resentment larger than the smallest one of interest.

The smallest association of interest was set before the tests (see Design).
H3 and H1a make opposite predictions about the well-off reserve: an association too small to matter, against one large enough to matter.

**Resentment is not coldness.**
Low resentment towards a group is not the same as feeling warmly towards it.
Denial of a group's disadvantage and affect towards it need not move together [@Blumer1958; @Bobo1999; @Denis2015], and the salience literature expects colder feelings near a nearby out-group whatever its conditions [@Enos2014, p. 3700].
Extrapolation speaks to what people believe about a group's conditions, not to how they feel about it.
So H1b can hold while people near a poor reserve feel no warmer, or colder, towards Indigenous peoples.
The salience literature gives colder feelings near a poor reserve a reading of their own, convergence: when a nearby group is mostly poor, "the boundaries of race converge with the boundaries of income" [@Enos2017, p. 69] and the category sharpens.
We therefore report the same comparisons on feelings towards Indigenous peoples, with no hypothesis of their own: they show whether lower resentment near poor reserves comes with warmer feelings or with colder ones.

### Disclosure

All three hypotheses concern relationships we had already examined, in exploratory analyses of the same data, before deriving them from the literature.
Between April and December 2026, we estimated associations between these attitude items, and feelings towards Indigenous peoples, and distance to the nearest reserve, to the nearest best-off and worst-off reserves, and the condition of the nearest reserve, among urban and rural respondents, including on the three-item scale used here.
Those analyses informed the choice of the research question.
The hypotheses and their directions are drawn from the literature reviewed above, and the analysis plan was written and dated in the project repository before the tests reported below were run.
That plan also named a rival to H1b, drawn from the threat and salience literature: higher scores closer to a poor reserve.
We dropped it after the tests were run, because that literature does not say why a sharper line around a poor group should go with more resentment of the kind we measure; the coefficient it rested on is the one reported for H1b.
That hypothesis was H2; we keep the labels H1a, H1b and H3 for the others, so that the paper matches the dated plan.
We made three other changes after the tests were run.
The plan calls the main outcome "perceived privilege"; the items, the coding and the scores are the same.
The plan words H3 as "not associated"; we now word it as what its test examines, no association larger than the smallest one of interest, and the band is unchanged.
And the plan clusters standard errors by riding; we rest the verdict on H3 on standard errors clustered by nearest well-off reserve, because ridings that share one share much of the exposure.
Under the plan's own standard errors H3 would be supported; under ours it is inconclusive.
Because the data are the same, these tests are not confirmatory in the strict sense; we report every pre-specified test, whatever its result, along with checks on the classification of two unscored reserves near Montreal on which some of the exploratory patterns depended.

---

## Notes for him (not part of the section)

### Third batch (2026-12-15): the step from seeing little disadvantage to more resentment

It now follows from the definition of the scale (the items ask whether Indigenous peoples get more, or less, than they deserve), with no citation and no claim beyond that. Texts in `docs/literature/urban2b/txt/` were searched for a source; the closest, and why none is cited for it:
- **MoConn2018** (pp. 730, 734): two years of teaching in low-income schools go with "a decrease in both class-based and racial resentment". But their battery, which includes our three items, is itself their measure of seeing injustice, so it does not show a step from one to the other; and the exposure is two years of contact, not a nearby community.
- **White2015** (p. 294): in Saskatchewan, seeing discrimination as an obstacle to Aboriginal economic success is "negatively associated" with the no-special-favours view. These are two items of the kind our scale adds up, so the correlation is the scale's coherence, not evidence for the step.
- **Schaeffer2026** (p. 1): evidence of discrimination corrects misperceptions "but does not change recognition of the problem", which if anything cautions against a causal reading of the step.

### Decisions, 2026-12-15 (second batch)

He delegated the drafting calls ("S-tier methodology, classical only") and said yes to the H3 wording.
- **Outcome renamed "Indigenous resentment"** (v2 to v3: "perceived privilege"). No item names privilege (the review's M6). The name follows BeauvaisStolle2022, who build an Indigenous resentment scale from CES items (p. 69; read in `docs/literature/urban2b/txt/Beauvais2022.txt`). Same items, same scores.
- **One linking step rewritten because of the rename.** H1a and H1b went from the picture of conditions to "the view that Indigenous peoples are privileged"; they now go from seeing little disadvantage to more resentment. Reworded in the third batch, below.
- **H3 restated**, "no association larger than the smallest one of interest" (was "not associated"), so that the wording and the equivalence test say the same thing. The band (±.027) does not move.
- **H3's verdict is now "inconclusive"** (`05_results.md`). The plan's main-model reading, inside the band with SEs clustered by riding, is reported as what the dated plan gives. Three reasons: with SEs clustered by nearest well-off reserve (86 clusters) the 90% interval, −.030 to .009, leaves the band; equal regional slopes are rejected; three of ten leave-one-province-out runs change the reading.
- **Reserve-level clustering is a departure from the plan**, made after the results were known, and disclosed here, in 04b and in 05. It reverses his rule of 2026-12-12, for the H3 verdict only. For β₄ nationally it widens the interval, so here it can only weaken our claim; that is not true of every coefficient (the Western β₄'s SE goes down, .010 to .007).
- **Labels stay H1a, H1b, H3**, as in the dated plan; one sentence in the Disclosure says why there is no H2.

### Decision (his call, 2026-12-15): H2 dropped

- **What was dropped.** H2, convergence, the rival to H1b: people closer to a poor reserve see Indigenous peoples as *more* privileged (β_Q1 < 0). It stays in the dated plan (`04c_analysis_plan.md`), which is not edited.
- **Why.** The review's M12 (`08_review_and_journal.md`, fix 19): nothing in the sources explains why a sharper boundary around a *poor* group should go with seeing it as *privileged*.
- **What stays.** Convergence, in one sentence, as a reading of the thermometer, with no hypothesis. H1b is tested on the same coefficient as before (β_Q1, West), so no estimate and no other verdict changes.
- **It was dropped after the results were known** (β_Q1 = .007, 95% CI −.014 to .028: neither direction). The Disclosure says so, because it also says that every pre-specified test is reported. His to cut or reword.
- **Numbering.** The paper goes H1a, H1b, H3 (settled 2026-12-15: the labels stay as the dated plan has them).

### Each hypothesis, its source and its test

All tests: non-Indigenous respondents who answered the three resentment items (PES respondents; N = 13,297 for the scale per station 1). The thermometer runs use the subset of these who also answered it (CPS item; count to be reported at station 4). Controls, weights, clustering and α are station 4's choices.

| | Tension, camp, sources | Exact comparison | Expected | Counts against |
|---|---|---|---|---|
| **H1a, H1b** Extrapolation (main) | T2 (C vs subtyping), camp C: TverskyKahneman1973, Thal2017 p. 401; with MoConn2018 p. 724 (the visibility side of T3) | One model with `log_dist_cwb_q4_km` **and** `log_dist_cwb_q1_km`, resentment scale. H1a = β_Q4; H1b = β_Q1. Both reported separately; **full support for his hunch = both together**; the contrast β_Q1 − β_Q4 reported alongside, not as the test. | β_Q4 < 0 (H1a) and β_Q1 > 0 (H1b) | Either slope in the wrong direction (on the well-off side, H3 then has the better claim). **Partial support:** one predicted sign holds and the other slope is null. A positive contrast alone is not support: β_Q4 = −.03 with β_Q1 = −.01 gives a positive contrast with β_Q1 in the direction opposite to H1b. |
| **H3** Subtyping (rival to H1a) | T2, camp D (subtyping): RothbartJohn1985 p. 91, WeberCrocker1983 p. 976, Denis2015 pp. 229–230 | β_Q4, same model; SEs clustered by nearest Q4 reserve since 2026-12-15 (the plan: by riding) | β_Q4 within an equivalence band around 0 | β_Q4 outside the band, in either direction. The band (smallest association of interest) is fixed at station 4, **before** the run (his call); otherwise a noisy null would count as support. |
| Second outcome (no hypothesis) | T3, camp D (denial vs affect); camp B (salience) | The same model on the reversed thermometer (higher = colder): β_Q1^coldness, β_Q4^coldness | Reported, not tested. Under H1b, β_Q1^resentment > 0 with any β_Q1^coldness; β_Q1^coldness < 0 (colder near) = less resentment but colder feelings, and convergence reads it as a sharper category. (Sign corrected 2026-12-15: the note had "> 0" for colder near.) | — |

**Why these comparisons.**
- "Which reserves" = his CWB decision. Q4 against Q1 is the hook's contrast (45% within 50 km of a best-off reserve, 7% of a worst-off one). A continuous version (CWB of the nearest reserve × distance) is a station-4 robustness candidate, not a separate hypothesis.
- H1a, H1b and H3 share one model, so the well-off and poor distances are each read net of the other. Their collinearity, and whether `log_dist_nearest_km` goes in as a control, are station-4 questions.
- **The horse race:** on the well-off side, H1a against H3 (at most one can be supported by β_Q4). On the poor side H1b has no rival hypothesis since 2026-12-15.
- **Thin cell for H1b:** every riding has a distance to its nearest Q1 reserve, but few people live close to one: 7% of Canadians live within 50 km of a worst-off reserve, against 45% for a best-off one (station 1). The Q1 slope therefore rests mostly on variation at long distances. Station 4 reports how many ridings and respondents lie within 50 km of a Q1 reserve.
- **The thermometer is a different respondent pool** (CPS, pre-election; the resentment items are PES, post-election). Running both on the same PES respondents keeps the comparison clean; the two waves were weeks apart.

**Scope (his call, 2026-12-12).** All hypotheses are stated for **all non-Indigenous respondents**. Urban (4–5 on `pes21_rural_urban`) against rural/town (1–3) is a **secondary comparison with no predicted direction**: Denis asks how these processes "play out in other contexts, including urban settings" (Denis2015 p. 237) but gives no direction, and a directional urban prediction would come from the April run (`R/04`), not from the literature.

**Montreal check (his call: Montreal-only = "Montreal-dependent").**
- Kahnawake and Kanesatake have no CWB score. Whether greater Montreal's nearest well-off reserve is 74–92 km away (Odanak, Akwesasne) or 7–31 km away (Kahnawake) depends on how they are classified (`notes/bounds_unscored.md`). Urban Montrealers are also 6–8 points warmer than other urban Quebecers on these items (`notes/commerce_reserves.md`, §4b).
- For every test: report the main run, the run **without the 34 Montreal-CMA ridings** (flag from scratch/08), and the two bounding scenarios of scratch/07 (A: the 12 unscored reserves as Q4; B: as Q1).
- A result that holds with Montreal but not without it is reported as **Montreal-dependent, not as support**.

**What gets no hypothesis.**
- **Salience on the nearest reserve of any kind** (former H1): dropped by him. The nearest-reserve distance can still enter station 4 as a control.
- **T4 (place or selection):** the standing rival to every hypothesis. Selection on stable traits can produce any of these associations, or flip their sign (Christensen2024, p. 1424). CES 2021 has no residential history (GoldmanHopkins2020, p. 535). Station 4 states what each test cannot rule out.
- **T3 (information gap or position):** attitude items alone cannot tell a gap from a position (2b, 2c). The thermometer comparison speaks to one part of it (belief vs affect), not to the whole; station 6 reads H1 with that limit (Bobo1999; DixonDurrheimTredoux2005, p. 706).

### Behind the Disclosure (the paragraph itself is in the text since 2026-12-15)

**What was already looked at (for him, not the paper).** Nearly every earlier run used this outcome. In `R/04` and scratch/06–08, the "resentment" scale (`dv_resentment`) (this project's April name, now the paper's again) is the mean of the same three items, with `na.rm = TRUE`, so respondents who answered fewer than three items are kept. scratch/09 already called it the privilege scale; scratch/11 and 12 use the stamped 3-item scale.
- **H1a and H3, well-off side:**
  - `R/04` (April): urban × Q4. **H1a is the project's original April hypothesis**; its direction here is drawn from camp C, but a reader of the git history will see that.
  - scratch/06 and 07: the urban Q4 slope was −.0150 (.0068)* in v2, H1a's direction. With Kahnawake and Kanesatake scored Q4 (scenario A) it was +.0031 (.0072), H3's direction.
- **H1b, poor side:** scratch/06 and 07: the urban Q1 slope was +.0062 (.0076) in v2, null; +.0311 (.0053)** only under scenario B (H1b's direction).
- **Condition of the nearest reserve:** scratch/11, Test 3 (CWB × distance: no association near or far; Q1 rested on 13 rural ridings); scratch/12 (a larger CWB gap went with less negative views in cities).
- **Nearest reserve of any kind:** `R/06`, scratch/08, 10 and 15 (no longer a hypothesis).
- **Thermometer:** `R/05` and `R/06` mapped the reversed thermometer by riding and nearest-reserve CWB (Camille).

### Analysis plan (his call, 2026-12-12)

A true pre-registration is not possible: the CES 2021 data were explored on these very relationships. Before any station-5 run, the analysis plan goes in the repo: hypotheses, variables, models, Montreal rule, H3's equivalence band and α. It is committed with its date, the paper cites that commit and the Disclosure above, and it is not called a pre-registration. The only strictly confirmatory test would be a fresh sample, such as another CES wave carrying the same three items; whether any wave does is **not checked**.

### Checks run on this file

- Citation keys: all in `02a_corpus.bib`; no source added in v2. Page numbers: only passages already verified in 2b/2c.
- Not used: Denis's "token minorities" line (its source, Hewstone and Brown, was not read) and Gilens1996 as neighbourhood evidence (Gilens finds that personal experience matters little next to the media, p. 530).
- Causal words (effect, drives, makes, comes from, because of, leads to, shapes, causes, impact): none in our prose (v3: the Enos2014 quote that held the one hit is gone).
