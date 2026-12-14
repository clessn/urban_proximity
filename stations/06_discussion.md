# Station 6 · Discussion and limitations (DRAFT, 2026-12-14)

*DRAFT for him to rewrite. AI-drafted, one sentence per line. Every number is from `stations/05_results.md` or `stations/tables/05_results_log.txt` (rerun 2026-12-14 after the centroid correction). Citations are the keys of `stations/02b_factions.md`; the only quotes are those 02b checked against the page. No new sources.*

---

## What we found, hypothesis by hypothesis

H1a is not supported.
Respondents in ridings closer to a well-off reserve do not report detectably more perceived Indigenous privilege (β₄ = −.011; 95% CI −.026 to .005).
H3 is supported, with the label "classification-sensitive".
The 90% interval of β₄ (−.023 to .002) lies inside the ±.027 band set in the plan, so any association is smaller than the smallest one we said would matter.
The verdict holds without Montreal; when the 12 unscored communities count as well-off, the estimate stays inside the band but changes sign (+.006), hence the label.
H1b and H2 are not supported: in the West, distance to a poor reserve is not associated with perceived privilege in either direction (β₁ = .007; 95% CI −.014 to .028).
This is inconclusive, not evidence of no association: the interval allows small associations of either sign.
Extrapolation, which needed both H1a and H1b, is not supported.
On the thermometer, all four distance coefficients have intervals that include zero.

## What this means for each camp

**The picture in the head (camp C).**
We applied Thal's statement of this camp, that people perceive social conditions "by extrapolating from the conditions that exist in their own neighborhoods" (Thal2017, p. 401), to the nearest reserve.
At the scale of a riding and a reserve's well-being score, we find no such extrapolation.
This does not contradict Thal2017 or Gilens1996, whose samples are neighbourhoods and the news; it says the nearest reserve, measured this way, is not a sample that moves this outcome detectably.
**Group position (camp D).**
A null on distance fits the claim that denying a group's disadvantage varies less with contact or information than affect does (Bobo1999; BoboHutchings1996), but does not confirm it: we did not measure group position.
The subtyping argument (Denis2015; RothbartJohn1985; WeberCrocker1983) expects well-off members to be set aside as exceptions; our small well-off estimate fits that, but nothing here separates subtyping from no association.
**Contact (camp A) and threat (camp B).**
Distance is not contact, and we never claimed to measure interaction (PettigrewTropp2006).
The strongest threat designs measure exposure at very short range (Enos2014; Hangartner2019; Christensen2024); a riding centroid is far coarser, so our nulls say little against camp B.
**The place sceptics.**
Our results fit their view that place-attitude associations in a cross-section are weak once who lives where is held constant (Maxwell2019; GoldmanHopkins2020).

## Patterns outside the hypotheses (to examine, not findings)

**French-speaking respondents.**
Among French respondents, β₄ is −.036 (95% CI −.050 to −.022), outside the band; among English respondents it is +.010, inside it.
Three things stop us from reading this as a finding.
The French wording of `pes21_ab_col` asks a different question (CES codebook, p. 257), and on the two-item scale without it β₄ is −.010 nationally, inside the band (row 12).
Of the 3,350 French respondents, 3,208 live in Quebec, so language and Quebec's reserve geography cannot be told apart.
The split was one of fourteen robustness rows, with no correction for multiple comparisons (Holm dropped by his call, 2026-12-12).
A test would need the split on the two-item scale, a Quebec-only model by language, and ideally an item worded the same in both languages.
**The Western β₄.**
In the Western model, β₄ is +.023 (95% CI .004 to .042): Western respondents closer to a well-off reserve report *less* perceived privilege, the opposite of H1a.
It is an untested coefficient in a model built for β₁; it needs a second Western sample, or the 2019 or 2025 CES, before it means anything.
**The urban slope.**
Among urban respondents, β₄ is −.017 (95% CI −.032 to −.003), in H1a's direction; among rural respondents it is .001.
The urban–rural difference is −.018 (p = .031), from a secondary comparison with no predicted direction.
A test would need a pre-stated urban hypothesis and finer exposure than the riding.

## Limitations, named first

**A cross-section.**
No association here has a direction, and a null cannot rule out effects that cancel out; our claim is descriptive, which a cross-section can support.
**Riding centroids, not homes.**
Everyone in a riding gets one distance, from a point that can be tens of kilometres from home; the error biases nulls towards zero and is largest in large rural ridings.
Two centroids that fell outside their riding (Halifax, pulled to sea by Sable Island, and Flamborough–Glanbrook) were moved inside before this section was stamped; no verdict changed.
The map and the scenario A/B distances still use the water-inclusive Elections Canada boundaries in about 85 coastal ridings, until the StatCan boundary file is on the server.
**How reserves are classified.**
The groups are quartiles of the 2016 CWB, and 12 communities have no score; we report both bounds (scenarios A and B), hence the "classification-sensitive" label.
**The French item.**
One item differs by language; without it (row 12) the national verdicts hold.
**The poor side rests on the West.**
79% of the variation in distance to a poor reserve lies between provinces, so the test is in Saskatchewan, Alberta and British Columbia (N = 3,255, 90 ridings); the inconclusive verdict is partly a power statement.
Without province fixed effects (row 3) the verdict is the same.
**An opt-in online sample, unweighted models.**
The CES panel is not a probability sample; PES-weighted models (row 5) give the same verdicts.
**The band is ours.**
H3 rests on the ±.027 band chosen in the plan before the main estimates; a reader with a smaller band would call the well-off side inconclusive, and both intervals are printed so anyone can apply their own.
**Exploratory runs before the plan.**
Earlier versions of the project modelled these data before the plan fixed the hypotheses, models and rules (see the Disclosure); every departure is listed.
**The thermometer is one item,** a second outcome with no hypothesis; all its intervals include zero.
**A three-item scale.**
With three items (α = .845; eigenvalues 2.29 and .40; parallel analysis retains one), the one-factor model is just-identified and has no fit test; the four-item version (row 7) and each item alone (row 8) give the same or an inconclusive verdict.

---

## Notes for him (not part of the section; not counted)

**Reviewer 2, answered inside the section**

- *"Distance is not contact."* Agreed; we do not claim contact (camp A paragraph).
- *"Ecological exposure: riding is the wrong unit."* Agreed it is coarse; it biases towards zero, which is why the nulls are stated as nulls within the band, not as proof of no effect.
- *"The French result is your real finding."* It is a pattern from one of fourteen rows, tied to a differently worded item and to Quebec; we state it and say what would test it.
- *"Holm was dropped."* Each verdict rests on its own pre-named coefficient; the subgroup patterns are labelled as patterns for that reason.
- *"Power on the poor side."* Said explicitly; the verdict is "inconclusive", never "no effect".

**Other notes**

1. **Centroids.** Checked and corrected 2026-12-14: `stations/notes/centroids_check.md`; before/after in `05_results.md`, Departures item 2. The urban slope moved from −.018 to −.017 (p .018); updated above.
2. **Citations** are the keys from 02b; only the Thal and Bobo wording is quoted. Before submission, check the page numbers of the camp-level claims against the PDFs.
3. **Word count**: 1,069 above the rule (1,016 for the section body without the title and header note), down from about 1,600; these notes and the reviewer list are not counted.
