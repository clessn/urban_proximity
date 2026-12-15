# Station 7 · Conclusion (DRAFT, 2026-12-14)

*DRAFT for him to rewrite. AI-drafted, one sentence per line. Every number is from `stations/01_story_and_question.md` (the hook's population figures, weighted), `stations/04b_data_methods.md` (N, ridings, α), `stations/tables/t02_condition_runs.csv` (thermometer under scenarios A and B) or `stations/05_results.md` and `stations/06_discussion.md` (centroids corrected, rerun 2026-12-14). No citations; no new source.*

---

## Conclusion

Forty-five percent of Canadians live within 50 km of a reserve in the best-off quarter of First Nations communities, seven percent within 50 km of one in the worst-off quarter.
We asked whether living near reserves, and near which reserves, is associated with whether non-Indigenous Canadians recognise Indigenous disadvantage.

Extrapolation holds that people picture a group's conditions from the members they live near: a well-off reserve nearby should go with more perceived privilege (H1a), a poor one with less (H1b).
Subtyping holds that well-off members are set apart as exceptions: distance to a well-off reserve should not be associated with perceived privilege (H3).
Convergence (threat literature) holds that a poor out-group nearby goes with a sharper line between groups: a poor reserve nearby should go with more perceived privilege (H2).

We used the 2021 Canadian Election Study: 12,990 non-Indigenous respondents in 334 federal ridings.
The main outcome is an attitude, not knowledge: a three-item scale of perceived Indigenous privilege (special favours, getting less than deserved, colonialism; 0 to 1; α = .85), where a higher score means less recognition of disadvantage.
A feelings thermometer is a second outcome, with no hypothesis.
For each riding we measured the log distance to the nearest well-off and nearest poor reserve (top and bottom quarters of the Community Well-Being index), entered both in one regression with controls and province fixed effects, and tested the poor side in Saskatchewan, Alberta and British Columbia, the only provinces where people both live near poor reserves and differ much in how near.

A negative coefficient on log distance means more perceived privilege closer to the reserve.
Respondents in ridings closer to a well-off reserve do not report detectably more perceived privilege (β = −.011; 95% CI −.026 to .005): H1a is not supported.
Its 90% interval (−.023 to .002) lies inside ±.027, the smallest association our plan, dated before the estimates, said would matter: H3 is supported, though a band of ±.023 would leave it inconclusive.
The verdict holds without greater Montreal but is classification-sensitive: counting 12 communities with no well-being score, two next to Montreal, as well-off changes its sign (+.006), still inside the band.
Four of fourteen robustness checks change the verdict: on the full sample, adding distance to the nearest reserve of any kind gives β = −.023 (95% CI −.040 to −.005), in H1a's direction and outside the band; a four-item subsample scale is inconclusive; two are the subgroups below.
A supported H3 means the association is small, not that subtyping is at work.
In the West (those three provinces), distance to a poor reserve is not detectably associated with perceived privilege (β = .007; 95% CI −.014 to .028; 3,255 respondents in 90 ridings): neither H1b nor H2 is supported; inconclusive, not evidence of no association.
Feelings are not detectably colder or warmer closer to either kind of reserve: all four main intervals (two distances, two models) include zero, though two exclude it when unscored communities are reclassified.

Worth remembering, as a pattern, not a finding: closer to a well-off reserve goes with more perceived privilege among respondents who answered in French (β = −.036) and urban (suburb or city) respondents (−.017), and with less in the three Western provinces (+.023).
None was a test: the colonialism item differs in French, and most who answered in French live in Quebec; the urban pattern was the project's first, exploratory hypothesis; the Western estimate comes from the poor-side model; none is corrected for multiple comparisons.

The data are one cross-section, explored before the plan was written, with no residential history: people may have chosen where to live by views they already held.
Distance is measured from the riding's centre, not the home, and is not contact; this coarse measure adds noise, and the poor-side estimate is imprecise.

The paper leaves open the puzzle that motivated it, which an attitude scale cannot settle: whether what Canadians know of Indigenous peoples' conditions tracks the reserves they live, or once lived, near.
It would take a survey asking about conditions on reserves that locates respondents by home, records where they have lived and reaches enough people near poor reserves; a new sample with the same items would test these patterns.

---

## Notes for him (not part of the section; not counted)

**Word count.** 701 words for the section body (between the rules, without the `## Conclusion` heading); 753 above the second rule counting the title and the DRAFT banner. First draft 816, trimmed, then the fixes from both checks paid for with cuts. These notes are not counted.

**Sources of every number.** Hook (45%, 7%, weighted population shares): station 1. N 12,990 / 334 ridings, West 3,255 / 90, α .85: station 4b. β₄ −.011 [−.026, .005], 90% [−.023, .002], band ±.027, without Montreal holds, scenario A +.006, row 4 −.023 [−.040, −.005], French −.036, urban slope −.017, Western β₄ +.023, β₁ .007 [−.014, .028], thermometer (four main intervals include zero; scenario A national β₄ .009 [.002, .016]; scenario B national β₁ .016 [.008, .023]), 4 of 14 rows: station 5 (rerun 2026-12-14, centroids corrected). The thermometer's "two exclude it" was counted in `stations/tables/t02_condition_runs.csv`, all M3 and M4 rows under Montreal, A and B: exactly those two of sixteen exclude zero. Reviewer 2 rechecked every number against 01/04b/05/06: all match. No citations (the brief allows none; the film stays in the introduction, since it is not in `02a_corpus.bib`).

### Stand-alone test (item 2)

A fresh `general-purpose` agent got only the section text (v1, 719 words), with no file or tool access, and was asked to restate the question, design, findings and implications and list what was unclear.

**Its restatement, in short.** Question: whether living near well-off or poor reserves is associated with recognising Indigenous disadvantage, measured as a 0–1 perceived-privilege scale (higher = less recognition). Design: CES 2021, 12,990 respondents in 334 ridings, log distance from the riding centre to the nearest top- and bottom-quarter CWB reserve, both in one regression with controls and province fixed effects; the poor side tested in SK, AB, BC. Findings: H1a not supported; H3 supported (90% CI inside ±.027), meaning "small", not subtyping; H1b and H2 not supported, inconclusive; thermometer null; holds without Montreal; sign flips under reclassification; 4 of 14 checks differ. Pattern: French and urban in H1a's direction, West opposite, not tests. Open question: whether beliefs about conditions track nearby reserves; data needed: a knowledge item, home location, residential history.

**Compared with stations 1–6: no misreading of a verdict or a direction.** Gaps it named, and the fix:
- Sign convention never stated → added "A negative coefficient on log distance means more perceived privilege closer to the reserve."
- The three items not described → named in the outcome sentence (special favours, getting less than deserved, colonialism).
- Question sounds like knowledge, close says the scale cannot measure knowledge → "The main outcome is an attitude, not knowledge" in the design; the open question now says an attitude scale cannot settle it.
- Why H2 predicts more privilege → "a sharper line between groups".
- "H1a's rule" undefined; the 14 checks and the fourth differing one unnamed → "in H1a's direction and outside the band"; all four differing checks now accounted for (row 4 named with its numbers; the four-item subsample scale, inconclusive; the two subgroups).
- Why Montreal; what "unscored" means → "12 communities with no well-being score, two of them next to Montreal".
- Why not Manitoba → wording now 4b's exactly ("the only provinces where people both live near poor reserves and differ much in how near"); the reason Manitoba is out is not in 4b, so not added.
- "Four" thermometer intervals → "(two distances, national and Western models)".
- Attenuation makes H3 easier → raised; resolved under reviewer item 5 below (the claim is not added; see call 2).
- "Urban" undefined → "urban (suburb or city)".
- Not fixed (too fine for the conclusion, in 4b): the controls, clustering, weights; why the band is .027 in scale units; the French–urban overlap; no equivalence test on the poor side (the plan has none: H1b/H2 are tested on the 95% CI only).

### Reviewer 2 (item 3), objections and where each is answered

1. *"Not associated in either direction … inconclusive" contradicts itself.* Fixed: "not detectably associated" (poor-side sentence). The same slip is in `06_discussion.md` line 14 (not touched here).
2. *The pattern is an overclaim ("most worth remembering"; "sits between subgroups that lean in opposite directions" implies cancellation; it picks its counterweights).* Cancellation claim removed; the pattern is now three coefficients, labelled "as a pattern, not a finding", followed by why none was a test. "Worth remembering" kept because the brief asks for it.
3. *The robustness sentence omits that only one differing row is full-sample, and double-counts the subgroups.* Fixed: row 4 named with its numbers; "two are the subgroups below".
4. *"The question it started from" mischaracterises station 1's question (recognition, not knowledge).* Fixed: "the puzzle that motivated it".
5. *"Pulls estimates towards zero, which makes H3 easier" is wrong for an assigned riding value (Berkson-type error widens intervals, and with two correlated distances the bias has no sure sign); "little power" with no power analysis.* Fixed: "this coarse measure adds noise, and the poor-side estimate is imprecise". Station 6 says "biases nulls towards zero": see call 2.
6. *The band is the authors' own.* Fixed: "though a band of ±.023 would leave it inconclusive" (the 90% lower bound is −.0233, so ±.023 is the widest band that would fail; "stricter than ours" was not exact, since ±.025 still passes).
7. *The tests are not confirmatory; the urban pattern was the April hypothesis and is not run under scenario A or without Montreal.* Fixed in text: "explored before the plan was written" (limits) and "the urban pattern was the project's first, exploratory hypothesis". The missing runs: call 3.
8. *Causal wording ("sharpens", "makes", mechanisms stated as fact, "follows").* Fixed: "holds that … goes with a sharper line"; "makes" gone; each camp is "holds that"; "follows" → "tracks".
9. *H1b and H3 mischaracterised.* Fixed: H1b is "less" perceived privilege; H3 is about perceived privilege, not "how the group is seen".
10. *"Differ in how near" drops 4b's "much".* Fixed.
11. *"French-speaking" vs questionnaire language.* Fixed: "respondents who answered in French", "French-questionnaire respondents".
12. *The thermometer null is classification-sensitive (A: national β₄ .009 [.002, .016]; B: national β₁ .016 [.008, .023]).* Fixed: "though two exclude it when the unscored communities are reclassified".
13. *"No association has a direction" is ambiguous; "respondents closer" should be "respondents in ridings closer".* Fixed: the direction clause is now "people may have chosen where to live by views they already held"; "respondents in ridings closer".

Causal-word grep (effect, drive, makes, shape, leads to, because, impact, explain, cause) on the section: no hit except "fixed effects".

### Calls for him (at most three)

1. **The "worth remembering" item.** Options: (a) the subgroup pattern (French −.036, urban −.017 in H1a's direction; West +.023 opposite), as drafted; (b) the structural point that so few Canadians live near a poor reserve that the poor side can only be tested in three provinces. **My pick: (a)**: it is the only place the results depart from the verdicts, the urban slope is where the project began, and its caveats fit in one sentence; (b) is already in the design and limits.
2. **Measurement error, stated two ways.** Station 6 (limitations, "Riding centroids, not homes") says the centroid error "biases nulls towards zero"; reviewer 2 argues that an assigned riding value is Berkson-type error, which mainly widens intervals, so it would make H3 harder, not easier, to support, and with two correlated distances the bias has no sure sign. This conclusion says only "adds noise". **My pick: keep the neutral wording here and align station 6 to it at its next pass**: the neutral sentence is true under either reading, and the stronger claim is not checked.
3. **The urban slope under scenario A and without Montreal.** The conclusion features the urban slope (−.017), but row 14 was not run under scenario A or without the Montreal ridings, and its exploratory version turned positive (+.0031) under A (03 notes, before the centroid fix). **My pick: run row 14 under A and without Montreal (a few lines in `stations/05_results.R`) before you stamp this**; if it flips, the urban pattern gets the "classification-sensitive" or "Montreal-dependent" label here, or is dropped.

### Other notes

- The hook figures (45%, 7%) are station 1's, computed 2026-12-02 from `proximity_fed_v2.csv`, before the two centroid fixes (Halifax 36.8 → 16.3 km, still under 50 km; Flamborough–Glanbrook 25.6 → 26.5 km). Both well-off distances stay under 50 km, so the 45% should not move; their poor-reserve distances were not checked, and neither share was recomputed.
- Drafted directly rather than by the `conclusion-writer` agent named in the spec, so that the draft rests on stations 1–6 read in full.
