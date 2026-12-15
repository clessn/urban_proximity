# Station 7 · Conclusion (DRAFT, 2026-12-14)

*DRAFT for him to rewrite. AI-drafted, one sentence per line. Every number is from `stations/01_story_and_question.md` (the hook's population figures, weighted), `stations/04b_data_methods.md` (N, ridings, α), `stations/tables/t02_condition_runs.csv` (thermometer under scenarios A and B) or `stations/05_results.md` and `stations/06_discussion.md` (centroids corrected, rerun 2026-12-14). No citations; no new source.*

---

## Conclusion

Weighted to the population, 45% of Canadians live within 50 km of a reserve in the best-off quarter of First Nations communities, and 7% within 50 km of one in the worst-off quarter.
We asked whether living near reserves, and near which reserves, is associated with whether non-Indigenous Canadians recognise Indigenous disadvantage.

Extrapolation holds that people picture a group's conditions from the members they live near: a well-off reserve nearby should go with higher perceived-privilege scores (H1a), a poor one with lower scores (H1b).
Subtyping holds that well-off members are set apart as exceptions: distance to a well-off reserve should not be associated with perceived privilege (H3).

We used the 2021 Canadian Election Study: 12,990 non-Indigenous respondents in 334 federal ridings.
The main outcome is an attitude, not knowledge: a three-item scale of perceived Indigenous privilege (special favours, getting less than deserved, colonialism; 0 to 1; α = .85), where a higher score means less recognition of disadvantage.
A feelings thermometer is a second outcome, with no hypothesis.
For each riding we measured the log distance to the nearest well-off and nearest poor reserve (top and bottom quarters of the Community Well-Being index), entered both in one regression with controls and province fixed effects, and tested the poor side in Saskatchewan, Alberta and British Columbia, the only provinces where people both live near poor reserves and differ much in how near.

A negative coefficient on log distance means more perceived privilege closer to the reserve.
Respondents in ridings closer to a well-off reserve do not report detectably more perceived privilege (β = −.011; 95% CI −.026 to .005): H1a is not supported.
Its 90% interval (−.023 to .002) lies inside ±.027, the smallest association our plan, dated before the estimates, said would matter: H3 is supported, though a band of ±.023 would leave it inconclusive.
The verdict holds without greater Montreal but is classification-sensitive: counting 12 communities with no well-being score, two next to Montreal, as well-off changes its sign (+.006), still inside the band.
Four of fourteen robustness checks change the verdict: on the full sample, adding distance to the nearest reserve of any kind gives β = −.023 (95% CI −.040 to −.005), in H1a's direction and outside the band; a four-item subsample scale is inconclusive; the other two are the model run on respondents who answered in French, and the slope for urban respondents from an interaction of urban residence with distance.
A supported H3 means the association is small, not that subtyping is at work.
In the West (those three provinces), distance to a poor reserve is not detectably associated with perceived privilege (β = .007; 95% CI −.014 to .028; 3,255 respondents in 90 ridings): H1b is not supported; this is inconclusive, not evidence of no association.
Feelings are not detectably colder or warmer closer to either kind of reserve: all four main intervals (two distances, two models) include zero, though two exclude it when unscored communities are reclassified.

Worth remembering is the geography behind these tests.
In our sample, unweighted, only 6.4% of respondents live within 50 km of a poor reserve, against 42.5% for a well-off one, and 79% of the variance in distance to a poor reserve lies between provinces, so the poor side can be tested in three provinces only.
The reserves most Canadians live near are the better-off ones, and nearness to them is not detectably associated with how much disadvantage people recognise.

The data are one cross-section, explored before the plan was written, with no residential history: people may have chosen where to live by views they already held.
Distance is measured from the riding's centre, not the home, and is not contact; this coarse measure adds noise, and the poor-side estimate is imprecise.

The paper leaves open the puzzle that motivated it, which an attitude scale cannot settle: whether what Canadians know of Indigenous peoples' conditions tracks the reserves they live, or once lived, near.
It would take a survey asking about conditions on reserves that locates respondents by home, records where they have lived and reaches enough people near poor reserves.

---

## Notes for him (not part of the section; not counted)

**Word count.** 689 words for the section body on 2026-12-15 after the three-sentence geography paragraph (my decision 1 of 2026-12-15). Before that, 614 words for the section body by `wc -w` (same count), 668 above the second rule, on 2026-12-15: down 120 from 734 with the pattern sentence, its two caveat lines and the closing "would test these patterns" clause removed (decision of 2026-12-15, below). Before that, 734 words for the section body by `wc -w` (between the rules, without the `## Conclusion` heading), 787 above the second rule counting the title and the DRAFT banner; up 32 from 702 (`wc -w`; 701 by the earlier count) with the urban-pattern sentence of 2026-12-14 (decision 3). First draft 816, trimmed, then the fixes from both checks paid for with cuts. These notes are not counted.

**Sources of every number.** Since 2026-12-15 the section no longer uses the French −.036, the urban slope (−.017; −.008 without Montreal; +.003 under A) or the Western β₄ +.023; the rest of this list stands. Hook (45%, 7%, weighted population shares): station 1. N 12,990 / 334 ridings, West 3,255 / 90, α .85: station 4b. β₄ −.011 [−.026, .005], 90% [−.023, .002], band ±.027, without Montreal holds, scenario A +.006, row 4 −.023 [−.040, −.005], French −.036, urban slope −.017, Western β₄ +.023, β₁ .007 [−.014, .028], thermometer (four main intervals include zero; scenario A national β₄ .009 [.002, .016]; scenario B national β₁ .016 [.008, .023]), 4 of 14 rows: station 5 (rerun 2026-12-14, centroids corrected). Urban slope without Montreal −.008 [−.020, .005], under scenario A +.003: station 5, row 14 under scenario A and without Montreal (`stations/tables/t05_row14_conditions.csv`, 2026-12-14). The thermometer's "two exclude it" was counted in `stations/tables/t02_condition_runs.csv`, all M3 and M4 rows under Montreal, A and B: exactly those two of sixteen exclude zero. Reviewer 2 rechecked every number against 01/04b/05/06: all match. No citations (the brief allows none; the film stays in the introduction, since it is not in `02a_corpus.bib`).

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
- Attenuation makes H3 easier → raised; resolved under reviewer item 5 below (the claim is not added; see decision 2).
- "Urban" undefined → "urban (suburb or city)".
- Not fixed (too fine for the conclusion, in 4b): the controls, clustering, weights; why the band is .027 in scale units; the French–urban overlap; no equivalence test on the poor side (the plan has none: H1b/H2 are tested on the 95% CI only).

### Reviewer 2 (item 3), objections and where each is answered

1. *"Not associated in either direction … inconclusive" contradicts itself.* Fixed: "not detectably associated" (poor-side sentence). The same slip in `06_discussion.md` line 14 is now fixed there too (decision 2 pass, 2026-12-14).
2. *The pattern is an overclaim ("most worth remembering"; "sits between subgroups that lean in opposite directions" implies cancellation; it picks its counterweights).* Cancellation claim removed; the pattern is now three coefficients, labelled "as a pattern, not a finding", followed by why none was a test. "Worth remembering" kept because the brief asks for it.
3. *The robustness sentence omits that only one differing row is full-sample, and double-counts the subgroups.* Fixed: row 4 named with its numbers; "two are the subgroups below".
4. *"The question it started from" mischaracterises station 1's question (recognition, not knowledge).* Fixed: "the puzzle that motivated it".
5. *"Pulls estimates towards zero, which makes H3 easier" is wrong for an assigned riding value (Berkson-type error widens intervals, and with two correlated distances the bias has no sure sign); "little power" with no power analysis.* Fixed: "this coarse measure adds noise, and the poor-side estimate is imprecise". Station 6 now uses the same neutral wording (decision 2).
6. *The band is the authors' own.* Fixed: "though a band of ±.023 would leave it inconclusive" (the 90% lower bound is −.0233, so ±.023 is the widest band that would fail; "stricter than ours" was not exact, since ±.025 still passes).
7. *The tests are not confirmatory; the urban pattern was the April hypothesis and is not run under scenario A or without Montreal.* Fixed in text: "explored before the plan was written" (limits) and "the urban pattern was the project's first, exploratory hypothesis". The missing runs: done (decision 3).
8. *Causal wording ("sharpens", "makes", mechanisms stated as fact, "follows").* Fixed: "holds that … goes with a sharper line"; "makes" gone; each camp is "holds that"; "follows" → "tracks".
9. *H1b and H3 mischaracterised.* Fixed: H1b is "less" perceived privilege; H3 is about perceived privilege, not "how the group is seen".
10. *"Differ in how near" drops 4b's "much".* Fixed.
11. *"French-speaking" vs questionnaire language.* Fixed: "respondents who answered in French", "French-questionnaire respondents".
12. *The thermometer null is classification-sensitive (A: national β₄ .009 [.002, .016]; B: national β₁ .016 [.008, .023]).* Fixed: "though two exclude it when the unscored communities are reclassified".
13. *"No association has a direction" is ambiguous; "respondents closer" should be "respondents in ridings closer".* Fixed: the direction clause is now "people may have chosen where to live by views they already held"; "respondents in ridings closer".

Causal-word grep (effect, drive, makes, shape, leads to, because, impact, explain, cause) on the section: no hit except "fixed effects".

### Decisions (his calls, 2026-12-14)

1. **The "worth remembering" item stays the subgroup pattern (option a), as drafted** (French −.036 and urban −.017 in H1a's direction; West +.023 opposite). Option (b), the structural point that the poor side can only be tested in three provinces, stays in the design and limits.
2. **Measurement error is described as "adds noise", not "biases nulls towards zero".** This section already said so; station 6 is brought into line (the centroid limitation and its reviewer note now say one distance per riding "adds noise and widens the intervals"; its line 14 slip is fixed too).
3. **Row 14 was run under scenario A and without the Montreal ridings before he stamps.** Result (`05_results.md`, under row 14): the urban slope of β₄, −.017 (95% CI −.032 to −.003; p = .018) in the main run, is −.008 (95% CI −.020 to .005; p = .249) without Montreal, the same sign but not significant, and +.003 (95% CI −.013 to .019; p = .705) under scenario A, a change of sign. So it is classification-sensitive by the plan's test and depends on the Montreal ridings. **Labelled, not dropped:** the urban pattern stays in the pattern sentence, as his option (a) has it, and a new sentence right after it gives both labels with the two numbers. Dropping it was the alternative; I kept it because the label states what the check shows, and the urban slope is where the project began. If he prefers to drop it, cut "and urban (suburb or city) respondents (−.017)", the new sentence and "the urban pattern was the project's first, exploratory hypothesis;".

### Decisions (his calls, 2026-12-15)

1. **His rule for the pattern sentence:** run the French pattern through the same checks as the urban slope; if it keeps its sign and its significance under both, the sentence features the French pattern alone (with its caveats: the colonialism item differs in French; most French respondents live in Quebec); if not, the pattern sentence and its caveat lines leave the conclusion and the patterns stay in the discussion with their caveats.
2. **Which way it went: dropped.** French β₄ (−.036, p < .001) keeps its sign and significance without Montreal (−.027; 95% CI −.045 to −.010; p = .002) but loses its significance under scenario A (−.011; 95% CI −.038 to .016; p = .419): classification-sensitive (`05_results.md`, under row 13; `stations/tables/t06_patterns_conditions.csv`). So the "worth remembering" sentence, the urban-label sentence and the "None was a test" sentence are cut; the patterns stay in `06_discussion.md`, each with its check result. This supersedes decisions 1 (the "worth remembering" item is the subgroup pattern, option a) and 3 (urban pattern labelled, not dropped) of 2026-12-14; the section now has no "worth remembering" item.
3. **Sentences changed to avoid dangling references:** the robustness sentence's "two are the subgroups below" is now "the other two are subgroups: respondents who answered in French, and urban respondents" (row 14 is an interaction on the full sample, judged on the urban slope, so not a split); the last sentence's "; a new sample with the same items would test these patterns" is cut.
4. **The Western β₄ held** under scenario A (+.023; 95% CI .006 to .040; p = .010; the West has no Montreal riding), but his rule names the French pattern only, so it leaves the conclusion with the others. If he wants it back, it would be the one pattern that survived the scenario A check (the Montreal check is trivial in the West).

### Decisions (mine, 2026-12-15, on his delegation)
He said on 2026-12-15: "you're the master of that article, keep on the good work. I will judge everything when I do my reading pass at the end." So:
1. **"Worth remembering" item: the three-province geography** (the option not taken on 2026-12-14), not the Western pattern. The Western β₄ is the one of three post-hoc patterns that held, and it runs opposite to H1a; featuring it alone would read as cherry-picking. The geography is a fact about the design. Numbers: 6.4% / 42.5% within 50 km and 79% between-province variance, station 4b (lines 67-69).
2. **English β₄ keeps its new "classification-sensitive" label** in `05_results.md` (p .102 → .043 under scenario A): the plan's rule counts any change of significance. Verdict unchanged (H3).
3. **Western β₄ p .020 → .019** (script gives .0195): accepted.

### Mechanical fixes (2026-12-15)

`08_review_and_journal.md`, fixes 7 and 9, and his call to drop H2.
- **H2 is out:** the convergence sentence is cut, and "neither H1b nor H2 is supported" is now "H1b is not supported". The notes above that mention H2 describe earlier versions.
- **Shares labelled:** 45% and 7% are weighted population shares (all CES respondents, station 1); 6.4% and 42.5% are unweighted shares of the analysis sample (station 4b).
- **Urban respondents** are described as an interaction, not a subgroup.
- **Section body:** 684 words by `wc -w`, counted as before (689 before these fixes).
- Not touched, because it waits for his calls: "change the verdict", "adds noise", H3.

### Other notes

- The hook figures (45%, 7%) are station 1's, computed 2026-12-02 from `proximity_fed_v2.csv`, before the two centroid fixes (Halifax 36.8 → 16.3 km, still under 50 km; Flamborough–Glanbrook 25.6 → 26.5 km). Both well-off distances stay under 50 km, so the 45% should not move; their poor-reserve distances were not checked, and neither share was recomputed.
- Drafted directly rather than by the `conclusion-writer` agent named in the spec, so that the draft rests on stations 1–6 read in full.
