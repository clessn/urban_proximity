# Station 6 · Discussion and limitations (DRAFT, 2026-12-14)

*DRAFT for him to rewrite. AI-drafted, one sentence per line. Every number is from `stations/05_results.md` (stamped 2026-12-14) or `stations/tables/05_results_log.txt`. Citations are the citation keys of `stations/02b_factions.md`; the only quotes are the ones 02b already checked against the page. No new sources.*

---

## What we found, hypothesis by hypothesis

H1a is not supported.
Respondents in ridings closer to a well-off reserve do not report detectably more perceived Indigenous privilege (β₄ = −.011; 95% CI −.026 to .005).
H3 is supported, with the label "classification-sensitive".
The 90% interval of β₄ lies inside the band of ±.027 we set in the plan, so any association with distance to a well-off reserve is smaller than the smallest one we said would matter.
The verdict holds without Montreal, and the estimate stays inside the band when the 12 unscored communities are counted as well-off, but its sign changes there (+.006), hence the label.
H1b and H2 are not supported: in the West, distance to a poor reserve is not associated with perceived privilege in either direction (β₁ = .007; 95% CI −.014 to .028).
This is an inconclusive result, not evidence of no association: the interval is compatible with small associations of either sign.
Extrapolation as a whole, which needed both H1a and H1b, is not supported.
Nothing changes on the thermometer: all four distance coefficients on coldness have intervals that include zero.

## What this means for each camp

**The picture in the head (camp C).**
Our design took Thal's statement of this camp, that people form perceptions of social conditions "by extrapolating from the conditions that exist in their own neighborhoods" (Thal2017, p. 401), and applied it to the conditions of the nearest reserve.
At the scale of a federal riding and a reserve's community well-being score, we find no such extrapolation on perceived privilege.
This does not contradict Thal2017 or Gilens1996, whose samples are what people see in their own neighbourhood or in the news; it says that the nearest reserve's conditions, as measured here, are not a sample that moves this outcome detectably.
**Group position (camp D).**
A null on distance fits the camp's claim that denying a group's disadvantage varies less with contact or information than affect does (Bobo1999; BoboHutchings1996).
It does not confirm it: a null on distance is compatible with many accounts, and we did not measure group position.
The subtyping argument (Denis2015; RothbartJohn1985; WeberCrocker1983) predicts that well-off members are set aside as exceptions; our well-off-side estimate is small and inside the band, which is what that account would expect, but no test here separates subtyping from simple absence of an association.
**Contact (camp A) and threat (camp B).**
Distance is not contact, and our design never claimed to measure interaction (PettigrewTropp2006).
For camp B, the strongest designs in the corpus measure exposure at very short range (Enos2014; Hangartner2019; Christensen2024); a riding centroid is far coarser, so our nulls say little against that camp.
**The place sceptics.**
Our results are consistent with their view that place-attitude associations in a cross-section are weak once who lives where is held constant (Maxwell2019; GoldmanHopkins2020): the controls and province fixed effects leave little for distance to explain.

## Patterns outside the hypotheses (to examine, not findings)

**French-speaking respondents.**
Among respondents who answered in French, β₄ is −.036 (95% CI −.050 to −.022), outside the band; among English respondents it is +.010 and inside the band.
Three things stop us from reading this as a finding.
First, the French wording of `pes21_ab_col` asks a different question from the English (CES codebook, p. 257), and on the two-item scale without that item β₄ is −.010 nationally, inside the band (row 12).
Second, 3,208 of the 3,350 French respondents live in Quebec, so language and Quebec's geography of reserves cannot be told apart.
Third, the split was one of fourteen robustness rows, with no correction for multiple comparisons (Holm was dropped by his call, 2026-12-12).
Testing it would need the language split on the two-item scale, a Quebec-only model by language, and ideally a survey that asks the same item in both languages.
**The Western β₄.**
In the Western model, β₄ is +.023 (95% CI .004 to .042): Western respondents closer to a well-off reserve report *less* perceived privilege, the opposite of H1a.
It is a coefficient we did not test, in a model built for β₁; a replication in a second Western sample, or the 2019 or 2025 CES, would be needed before it means anything.
**The urban slope.**
Among urban respondents, β₄ is −.018 (95% CI −.032 to −.003), in H1a's direction; among rural respondents it is .001.
The urban–rural difference is −.018 (p = .030), from a secondary comparison with no predicted direction.
Testing it would need a pre-stated urban hypothesis and finer exposure than the riding, since urban ridings are small and their centroids closer to where people live.

## Limitations, named first

**A cross-section.**
We observe one moment, so no association here has a direction, and a null cannot rule out effects that cancel out.
It does not sink the paper because our claim is descriptive: we asked whether perceptions track nearby conditions, and a cross-section can show that they do not detectably do so.
**Riding centroids, not homes.**
Every respondent in a riding gets the same distance, measured from a point that can be tens of kilometres from where they live; this adds error and, for nulls, biases towards zero.
The error is largest in large rural ridings, where distances are long anyway; in urban ridings, where most respondents live, centroids are close to homes.
A related point he should know: the distances in the models come from centroids computed in `R/02d`, which differ from the centroids of the unioned riding polygons by a median of .01 km but by more than .5 km in about 87 ridings (up to 111 km in one Nova Scotia riding); see notes.
**How reserves are classified.**
The well-off and poor groups are quartiles of the 2016 CWB, and 12 communities have no score.
We reported both bounds (scenarios A and B), and labelled the H3 verdict classification-sensitive because its sign changes under A, while staying inside the band.
**The French item.**
One of three items differs by language; row 12 drops it and the national verdicts hold.
**The poor side rests on the West.**
Province fixed effects absorb most of the variation in distance to a poor reserve (79% of it lies between provinces), so the test is in Saskatchewan, Alberta and British Columbia (N = 3,255, 90 ridings), with less power; the inconclusive verdict is partly a power statement, and we say so.
Without province fixed effects (row 3) the verdict is the same.
**An opt-in online sample, unweighted models.**
The CES online panel is not a probability sample; the PES-weighted models (row 5) give the same verdicts.
**The band is ours.**
H3 rests on the ±.027 band we chose in the plan before seeing the main estimates; a reader with a smaller band would call the well-off side inconclusive, and the estimate and both intervals are printed so that anyone can apply their own.
**Exploratory runs before the plan.**
Earlier versions of this project ran models on these data before the plan was written (see the Disclosure); the plan fixed the hypotheses, models and rules, and every departure is listed.
**The thermometer is one item.**
It is a second outcome with no hypothesis, and all its intervals include zero.
**A three-item scale.**
The scale has three items (α = .845; first eigenvalue 2.29, the second .40; parallel analysis retains one component), so the one-factor model is just-identified and cannot be tested for fit; the four-item version (row 7) and each item alone (row 8) lead to the same or an inconclusive verdict.

## Reviewer 2, answered inside the section

- *"Distance is not contact."* Agreed; we do not claim contact (camp A paragraph).
- *"Ecological exposure: riding is the wrong unit."* Agreed it is coarse; it biases towards zero, which is why the nulls are stated as nulls within the band, not as proof of no effect.
- *"The French result is your real finding."* It is a pattern from one of fourteen rows, tied to a differently worded item and to Quebec; we state it and say what would test it.
- *"Holm was dropped."* Each verdict rests on its own pre-named coefficient; the subgroup patterns are labelled as patterns for that reason.
- *"Power on the poor side."* Said explicitly; the verdict is "inconclusive", never "no effect".

---

## Notes for him (not part of the section)

1. **Centroid discrepancy (needs a look).** `stations/05b_figures.R` recomputes distances from the centroids of the unioned riding polygons. They match `proximity_fed_v2.csv` to a median of .01 km, but about 87 ridings differ by more than .5 km, and one Nova Scotia riding (FEDUID 12005) differs by 111 km on the Q4 distance. The "any reserve" distance differs in the same ridings, so the cause is the centroids, not the reserve classification (175 well-off and 167 poor, the same as 04b). Should the models use the unioned centroids? That would change `data-clean/`, which I did not touch.
2. **Citations** are the keys from 02b; only the Thal and Bobo wording is quoted, and 02b already checked it against the page. Before submission, check the page numbers of the camp-level claims against the PDFs.
3. **Word count**: about 1,600 with the reviewer list. Cut the reviewer list into the text if needed.
