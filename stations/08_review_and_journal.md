# Station 8 · Hostile review and journal (DRAFT, 2026-12-15)

**DRAFT, for his reading pass.**
**Nothing here is applied, submitted, sent or published.**
*AI-drafted on his delegation of 2026-12-15 ("you're the master of that article … I will judge everything when I do my reading pass at the end"): the fix picks and the journal pick are mine, with reasons; he overturns any of them.*
*Fixes are not applied in this job; they are the next one.*
*One sentence per line where it is prose.*

**In one screen.**
- Reviewer 2 recommends **reject** (13 major, 12 minor concerns).
- My check of its 25 concerns: 16 hold, 7 hold in part (part of each is already answered), 1 is already answered, 1 is wrong in substance (M2).
- I would not call it a reject at the journal I pick, but it is a fair reading of the draft as it stands: the paper is not yet a paper (no introduction, abstract or context), and two fixable things could change the headline (the three-distance model, regional heterogeneity).
- Fix list: 26 fixes. 14 are "must fix before submission", 7 "should fix", 5 "could fix". **Nine go to him** (marked **[HIM]**) because they would change a verdict, the question or the framing, or reverse a call he made.
- 13 cross-station mismatches, each folded into a fix; the worst is that 04b states the wrong CWB year.
- Journal: **Political Behavior** (9,000 words with notes and captions; abstract 150–250; double-blind; data deposited before publication), fallback **CJPS** (10,000 words without references; abstract 150; anonymous; deposit encouraged). The draft must shrink to about 7,500 counted words.

## 1. Reviewer 2, full report (verbatim)

*From the `reviewer-2` agent, 2026-12-15, given the seven station files in manuscript order and the figures and tables, and told that the notes below each rule record decisions already made (it may contest them, not report them as unnoticed). Not edited (set as a quotation; nothing added, cut or reworded). Line numbers are those of the station files on 2026-12-15.*

> Summary
>
> The paper asks whether non-Indigenous Canadians who live closer to reserves, and to which kind of reserve, differ in whether they recognise Indigenous disadvantage.
> The hook is a documentary about the invisibility of reserve poverty, plus a descriptive fact: most Canadians live near comparatively well-off reserves, few near poor ones.
> The outcome is a three-item CES 2021 PES scale that the paper calls "perceived privilege" (special favours, gotten less than deserved, colonialism created conditions), with a reversed feelings thermometer as a second outcome.
> The exposure is the log distance from the respondent's riding centroid to the nearest top-quartile ("well-off") and bottom-quartile ("poor") First Nations community on the Community Well-Being index.
> The theory sets extrapolation (H1a, H1b) against subtyping (H3, a predicted null on the well-off side) and convergence or threat (H2, the opposite sign to H1b on the poor side).
> The design is OLS with province fixed effects and riding-clustered SEs: H1a and H3 on the national sample (N = 12,990, 334 ridings), H1b and H2 on Saskatchewan, Alberta and British Columbia only (N = 3,255, 90 ridings).
> H3 is decided by an equivalence band of ±.027 per log unit, and each verdict also carries "Montreal-dependent" and "classification-sensitive" checks.
> The reported verdicts are H3 supported and classification-sensitive (β₄ = −.011, 90% CI −.023 to .002), H1a not supported, and H1b and H2 inconclusive (β₁ = .007, 95% CI −.014 to .028).
> The thermometer shows nothing, and three subgroup patterns (French respondents, urban respondents, the West) are reported as "patterns, not findings".
> The authors are commendably transparent: they disclose exploration, keep a dated plan, report every row and name every departure.
> That transparency does not rescue the inference.
> The main specification does not isolate the quantity the question asks about, the decisive null rests on a band and a rule that cannot carry the weight put on them, the classification checks are confounded by a geometry change, and the outcome does not measure what the hook and the label promise.
>
> Major concerns
>
> M1. The main model does not estimate "which reserve", and the one row that does contradicts the headline verdict.
> The question (01, line 24) is whether living near reserves, "and near which reserves", is associated with recognition.
> M1 enters distance to the nearest well-off reserve and to the nearest poor reserve, but not distance to the nearest reserve of any kind.
> β₄ therefore mixes "near a reserve at all" with "near a well-off one", and the two are confounded, because in central Canada the nearest reserve is often a well-off one (u18, panel C).
> Row 4 adds distance to the nearest reserve of any kind, and β₄ becomes −.023 (95% CI −.040 to −.005; 90% CI −.037 to −.008), outside the band, which meets the H1a rule (05, line 69; t2).
> That conditional coefficient, net of general proximity, is the estimand H1a describes.
> The authors dropped the salience hypothesis and left "whether log_dist_nearest_km goes in as a control" as a station-4 question (03, notes, lines 75 and 88), then demoted it to a robustness row.
> That decision is wrong: it is the specification that separates the paper's question from plain proximity, and it reverses the H3 verdict.
> Fix: make the three-distance model, or an equivalent, the main specification, or justify on theoretical grounds why general proximity should be left in the error term.
> Report the coefficient on nearest-any distance, the correlations and VIFs among the three distances, and the number of ridings whose nearest reserve is itself well-off.
> Run a placebo with distance to the nearest middle-quartile (Q2–Q3) community: if it behaves like β₄, the "which reserve" interpretation fails.
> Also run the continuous version the authors themselves listed as a candidate and never ran: CWB of the nearest reserve × distance (03, notes, line 74).
>
> M2. The scenario A/B checks change two things at once, so the "classification-sensitive" labels are not interpretable.
> The centroid note says the scenario A/B distances still use the water-inclusive Elections Canada centroids in about 85 ridings, while the main distances use the corrected or trilaterated centroids (06, line 68; notes/centroids_check.md, line 78).
> The log shows main-versus-map centroid gaps of 20 to 30 km in several ridings (05_results_log.txt, e4/eA for 10004, 35002, 35014, 59028, 59037).
> Every main-versus-A comparison therefore mixes reclassifying 12 communities with moving up to 85 riding centroids.
> That comparison is what labels H3 classification-sensitive, removes the French pattern from the conclusion, and partly undermines the urban slope.
> The authors treat this as a map problem (06, line 68), but it is an inference problem.
> Fix: rebuild the A/B distances from the same centroids as the main distance, e.g. scenario A distance = min(main Q4 distance, distance to the nearest of the 12 unscored), computed from the model centroids.
> Then rerun every condition run in t02, t05 and t06.
> Until then, no sentence in 05, 06 or 07 that turns on scenario A or B should stand.
>
> M3. H3 is a null presented as a theory, and the equivalence band cannot carry the verdict.
> Subtyping predicts no association, but so do a noisy exposure, a wrong unit of exposure, and the absence of any process at all.
> The authors concede the hypothesis does not discriminate: "nothing here separates subtyping from no association" (06, line 26; 07, line 26).
> A hypothesis whose support cannot be told apart from measurement failure is not a test of a theory.
> The band adds to the problem.
> It was fixed after months of exploration on the same data and the same scale, including an exploratory urban Q4 slope of −.015 (03, notes, line 103), so it is not independent of the estimates.
> The verdict flips at ±.023 (07, line 23), so it rests on four thousandths of a scale point.
> The band is calibrated on the interquartile range (04b, line 105), but the observed log-distance range is about 4.5 log units, so ±.027 allows differences of about .12, roughly 0.4 SD, between the nearest and farthest ridings: hardly "small".
> Its anchor, "a third of the gap between rural residents and city dwellers (.031)", is a raw gap of .092 (04a, line 152) that the paper never reports; the adjusted urban coefficient in Table 1 is −.055.
> The rules are also asymmetric: β₄ gets an equivalence test, β₁ does not (Table 1 in 04b, lines 148–155), so the poor side can never yield "no association".
> The overlap rule (04b, line 107) can call H3 "supported" while β₄ is significantly different from zero, which contradicts H3's own wording, "not associated" (03, line 47).
> Fix: restate H3 as "no association larger than δ", report the equivalence test across a range of δ (a plot of the largest band at which TOST fails), and justify δ on substantive grounds independent of earlier estimates.
> Apply the same equivalence logic to β₁, or report the minimum detectable effect so readers can see what the poor side can rule out.
> Drop the claim that H3 speaks to subtyping unless some observable implication separates subtyping from no association.
>
> M4. The pooled β₄ averages slopes of opposite sign, so a national equivalence "pass" says little.
> In the West, β₄ is +.023 (90% CI .007 to .039), outside the band on the positive side (05, line 39; Table 1 M2, starred).
> Among French respondents, almost all in Quebec, β₄ is −.036 (90% CI −.048 to −.024), outside the band on the negative side (05, line 96).
> Without Montreal the national estimate falls from −.011 to −.003 (05, line 29), so most of the national point estimate comes from 34 ridings.
> A national coefficient inside the band, built from regional coefficients outside it in both directions, is not evidence that "any association is smaller than the smallest one we said would matter" (06, line 12).
> The conclusion's earlier "cancellation" wording was removed after an internal review (07, notes, item 2); removing a word does not settle the empirical question.
> Fix: estimate β₄ × region (Atlantic, Quebec, Ontario, Prairies, BC, or province) and report a joint Wald test of homogeneity.
> Make the H3 verdict conditional on not rejecting homogeneity.
> Report leave-one-province-out and leave-one-CMA-out estimates of β₄, and riding-level influence statistics (dfbeta on a riding-mean regression).
> Run the Quebec-only model by language that 06, line 50 says a test would need; it is cheap and should be in this paper, not deferred.
>
> M5. The robustness labelling rule turns noise into labels, and the robustness count is not meaningful.
> "Classification-sensitive" is triggered by any change of sign or of significance at .05 (04b, line 118).
> H3 is labelled because a non-significant −.011 becomes a non-significant +.006, both inside the band (05, line 31).
> The English β₄ is labelled because p moves from .102 to .043 while the estimate moves from .010 to .012 (05, line 108).
> Labels driven by crossing .05 are the significant-versus-not-significant fallacy the authors themselves cite (Gelman and Stern, 04b, line 112).
> The count "10 of 14" mixes three kinds of row.
> Row 1 is a different estimand (national β₁) set against a West verdict.
> Rows 13 and 14 are heterogeneity analyses, not robustness checks.
> Rows 7 and 9 change the sample.
> The log reports 10 of 13 for rows 2–14 and 11 of 14 on rural slopes (05_results_log.txt), which shows the count depends on bookkeeping choices.
> Fix: replace the sign-or-significance rule with one stated on the estimate: the change relative to its SE, or whether the band decision changes.
> Separate specification checks (rows 2–12) from heterogeneity (rows 13–14) and from estimand changes (row 1), and drop the verdict count.
> Report the spread of β₄ point estimates across specifications, from −.023 to +.006 in the full sample, which is itself close to the band width.
>
> M6. Hook, question, outcome and label do not match.
> The hook is about ignorance and invisibility of reserve poverty, a question of knowledge (01, lines 9–20).
> Station 1 calls the scale "recognition of Indigenous disadvantage" (01, line 28); from station 3 on it is "perceived privilege" (03, line 8; 04b, line 38); the conclusion glosses it as "less recognition of disadvantage" (07, line 17).
> No item mentions privilege or advantage.
> Disagreeing that a group has "gotten less than they deserve" is not believing it has received more than it deserves.
> Rejecting a structural attribution is not perceiving privilege.
> A respondent at "neither" on all three items scores .5, halfway to "privileged".
> The first item is a racial-resentment-style item, and the literature section itself notes that Barlow and colleagues score a near-identical item as prejudice (02c, line 53).
> The literature section lists five readings of these items (02c, line 52), and none of them is "perceived privilege".
> The scale correlates .57 with the thermometer (04b, line 59), so it is partly affect.
> The conclusion concedes that the motivating puzzle is left open because "an attitude scale cannot settle" it (07, line 37).
> A paper that opens on a puzzle it says it cannot address will lose the reader in the first paragraph.
> Fix: rename the scale for what it measures (denial of disadvantage, or resentment toward Indigenous peoples) and use one name throughout, figures included (u02 and u17 hard-code "agree = privilege").
> Rewrite the hook around attitudes, not knowledge, or find a knowledge item.
> Report alpha and loadings by questionnaire language, since the French third item differs in content (04b, line 51).
>
> M7. The exposure measure has serious validity problems beyond coarseness.
> (a) Riding centroids are geometric, not population-weighted, so in large rural and suburban ridings the centroid can sit far from where respondents live (04b, line 21).
> (b) The authors argue the error "adds noise and widens the intervals" as Berkson-type error (06, line 66; 07, notes, item 5).
> That holds for an additive error in the regressor actually used, not obviously for log(km + 1) of a nearest-of-class distance, where the nearest community of a class can differ between homes in the same riding.
> The error then need not be independent of the assigned value, attenuation is possible, and an attenuated β₄ favours H3 by construction.
> (c) Of 1,021 communities, 395 have no CWB score (04b, line 17); only 12 are handled by scenarios, and the other 383 are silently excluded from both classes (u18 caption).
> The paper never says whether they are unpopulated parcels or populated communities with suppressed scores.
> (d) "Well-off" is relative to other First Nations communities, not to what the non-Indigenous observer sees around them; extrapolation concerns the observer's comparison.
> The notes mention a reserve-versus-neighbour CWB gap measure (03, notes, line 105) that would fit the theory better.
> (e) The exposure ignores community size: a small well-off community at 20 km is treated like a large one.
> (f) The main-model centroids were recovered by trilateration because the boundary file is not available (centroids_check.md, line 40), so the main exposure cannot currently be regenerated from source.
> Fix: compute population-weighted riding exposure (the population-weighted mean of log distance over dissemination areas within each riding), which is the correct assignment for a riding-level proxy.
> Document the 383 unscored communities and rerun treating the populated ones under bounds.
> Add an exposure based on the CWB gap with surrounding non-Indigenous communities, and a size-weighted exposure (population of well-off and poor communities within 25, 50 and 100 km).
> Replace or supplement the log slope with distance bins (0–25, 25–50, 50–100, more than 100 km), which match the hook's 50 km framing.
> Regenerate all distances from the StatCan boundary file before resubmission.
>
> M8. Confounding of the well-off exposure with metropolitan geography is not addressed.
> Well-off communities cluster around the Lower Mainland, southern Ontario and the St. Lawrence corridor (u18, panels B and C).
> Distance to them is largely a proxy for distance to large metropolitan labour markets, and plausibly so by construction, since community well-being reflects market access.
> The only control for this is a self-reported urban binary (04b, line 78).
> Row 11 (no controls) gives β₄ = −.003 against −.011 with controls (t2), so the controls, chiefly urban, create much of the negative slope; the paper never says this.
> The obvious alternative channel, the off-reserve Indigenous population living in the respondent's own riding or city, is never discussed; it is the contact the paper says distance is not.
> Fix: add riding-level census covariates measured before the survey (Indigenous population share, population density, median income), CMA fixed effects or log distance to the nearest CMA core, and report how β₄ moves.
> Discuss why the main specification should be read with the urban binary and without these.
>
> M9. The poor-side test is underpowered by construction, and the West restriction is not fully justified.
> With SE .011, the minimum detectable effect at 80% power and α = .05 is about .03 per log unit, larger than the band the paper calls meaningful on the well-off side.
> In the West the interquartile range of distance to a poor reserve is roughly 50 to 85 km (u20); almost no respondent is within 25 km, so "near a poor reserve" mostly means an hour's drive.
> Manitoba is excluded without a reason given in the text (04b, line 69); the station-7 notes record that "the reason Manitoba is out is not in 4b, so not added" (07, notes, stand-alone test).
> H1b and H2 could therefore only come out "inconclusive" at any plausible effect size, and the paper spends a hypothesis pair on a test it could not win.
> Fix: report the MDE for β₁ and β₄ in the methods section.
> Justify the provinces included with the same within-province variance statistic shown for the others, and report the model with Manitoba.
> Either drop H1b and H2 as tests and describe the poor side as descriptive, or find a design with exposure near poor communities.
>
> M10. Inference ignores spatial dependence in the exposure.
> Many ridings share the same nearest well-off or poor community, so the effective number of independent exposure values is far below 334, and below 90 in the West.
> Clustering by riding treats neighbouring ridings with the same nearest reserve as independent.
> The authors removed reserve clustering everywhere "by rule" (04b, notes, line 196); that is insufficient when the exposure is assigned from a small set of reserves.
> Fix: report the number of distinct nearest-Q4 and nearest-Q1 communities in each sample.
> Report SEs clustered by nearest reserve and by CMA or census division, and Conley (1999) spatial HAC SEs as a classical check.
> Also report a between-riding regression of riding means on the distances, weighted by riding n, which shows plainly that the effective sample is 334 or 90 units.
>
> M11. Selection into place is acknowledged but not probed with the data available.
> The paper rightly says the cross-section cannot rule out sorting (04b, lines 127–129).
> But a top journal will expect the classical probes that are possible here.
> Fix: compare β₄ for respondents born in Canada and for immigrants, especially recent arrivals, who have had less exposure; extrapolation predicts a weaker association among them.
> State whether the CES carries any residential-tenure item and, if so, use it.
> Report a placebo outcome from the CES that should not depend on nearby reserves (an attitude toward a group unrelated to reserves) to gauge spurious geographic gradients.
>
> M12. Hypothesis derivations do not reach the outcome.
> Extrapolation (H1a, H1b) draws on Thal (perceptions of national economic conditions) and Mo and Conn (seeing structures), both about perceived conditions (03, lines 18–23).
> The outcome is a deservingness and attribution attitude, and the mediating belief about conditions is not measured.
> H2 takes Enos's antipathy and category-sharpening argument (03, lines 32–35) and turns it into "seen as more privileged" without saying why a sharper race-and-income boundary around a poor group should make the group look privileged rather than poor.
> The conclusion's "a sharper line between groups" (07, line 14) does not supply the link.
> The "group position" camp (02c, line 11) produces no hypothesis, and contact produces none, so two of the four camps described do no work in the design.
> Fix: write out the mechanism from exposure to belief about conditions to deservingness for each hypothesis, and say which links are unmeasured.
> State the attitudinal step in H2 explicitly or drop H2.
> Trim the literature section to the camps that generate tests.
>
> M13. The manuscript is not yet a paper.
> There is no title, no abstract and no introduction beyond a two-paragraph hook and a question (01).
> There is no contribution statement, no Canadian context section (what reserves and the CWB are, and why communities differ in well-being), and no reference list; Denis2015, central to H3 and the framing, is not in the bibliography (02c, notes, line 97; 06, notes, item 2).
> The Disclosure paragraph that 04b, line 158 points to sits below the rule in 03 (lines 92–98), so it is not in the paper text.
> The results section narrates all fourteen robustness rows in prose, with fixed-effect singletons and per-province counts (05, line 101), which belongs in an appendix table.
> The data and methods section runs to 2,400 words, about a quarter of the manuscript.
> The conclusion's "worth remembering" item is the descriptive geography from the hook (07, lines 30–32), not a finding of the analysis.
> The authors list another CES wave with the same items as the only strictly confirmatory test, and record that it was "not checked" (03, notes, line 111).
> Fix: write the introduction, abstract and contribution statement, add a context section, move rows 1–14 to an appendix table with a one-paragraph summary, and put the Disclosure in the text.
> Check whether CES 2019 or 2025 carries the three items; if any does, run the pre-specified models on it, since that would be the paper's strongest asset.
>
> Minor concerns
>
> m1. Internal contradiction on whether robustness rows change verdicts.
> 05, line 58 says "none changes a verdict"; 05, line 130 says "in four rows the β₄ verdict differs"; 07, line 25 says "Four of fourteen robustness checks change the verdict"; the t2 note says the rules "do not change any verdict".
> Fix: say once, plainly, that robustness rows do not override the main verdict by design, and that four rows would give a different verdict on their own.
>
> m2. CWB year is inconsistent.
> 04b, line 16 uses the 2021 score with 2016 and 2011 backfill; 06, line 70 and the u18 caption say "2016 CWB".
> Fix: state one definition and say how many communities take backfilled scores.
>
> m3. Alpha and sample size vary across sections.
> Alpha is .84 (01, line 30), .85 (04b, line 46; 07, line 17) and .845 (06, line 84; u17).
> N is 13,297 in 01 and 03 against 12,990 in the analysis.
> French N is 3,350 (05, line 17) and 3,349 (05, line 96).
> Fix: use one rounding and one N, and explain the singleton.
>
> m4. The conclusion mixes weighted population figures with unweighted sample figures.
> 07, line 9 gives 45% and 7% (weighted, from 01, computed before the centroid fix); 07, line 31 gives 42.5% and 6.4% (unweighted sample, 04b, line 67).
> 01 gives medians of 57 and 229 km; 04b gives 62 and 218 km.
> Fix: pick one, say which, and recompute the hook figures after the centroid correction (07, notes, "Other notes" admits they were not recomputed).
>
> m5. Internal project language and file paths sit in the paper text.
> 06, line 49: "(Holm dropped by his call, 2026-12-12)".
> 01, line 31: "(`stations/scratch/09`)".
> 05: "Figure u13", "`t06_patterns_conditions.csv`", "`lme4::lmer`", "§3 of the plan", and variable names such as `pes21_ab_col` in prose and figure labels (u14, u17).
> Fix: remove all of these before circulation.
>
> m6. Multiple comparisons in the pattern section.
> Dropping Holm for the primary verdicts is defensible, since each hypothesis rests on one pre-named coefficient.
> But 06, lines 41–59 interpret patterns drawn from roughly 40 estimates, where two or three nominally significant results are expected by chance.
> Fix: report Holm-adjusted p-values for the pattern estimates, or cut the pattern subsection to one paragraph pointing to the appendix.
>
> m7. Scenario B results are reported selectively.
> National β₁ under scenario B is +.029 (95% CI .019 to .038; p < .001), which meets the H1b rule, and its SE halves; it appears only in the notes (05, notes, "Choices made where the plan is silent").
> The thermometer equivalents under A and B are in the text (05, line 51).
> Fix: report it in the text with the other condition runs; it is evidence of Montreal leverage (see M4).
>
> m8. The multilevel row uses unclustered model-based SEs, and its point estimate moves sharply.
> Row 2 gives β₄ = −.002 against −.011 (t2), and the text does not explain the shift.
> Fix: report cluster-robust SEs for the random-intercept model and explain why the estimate moves (the random-effects estimator weights ridings differently).
>
> m9. The weighted estimate is cited as a diagnostic but never read.
> 04b, line 124 cites Solon, Haider and Wooldridge for comparing weighted and unweighted estimates; β₄ moves from −.011 to −.006 (row 5) and nothing is said.
> Fix: interpret the gap or drop the claim that it is used as a diagnostic.
>
> m10. Figure problems.
> u13 shades the H3 band across the M2–M4 rows, where no band applies.
> u15's band covers only the slope, centred at the mean distance, producing a bowtie that understates uncertainty at the ends; say so in the caption or show the full prediction interval.
> The u18 caption says "334 provincial ridings"; they are federal ridings.
> u10 (two bars for a count of Montreal respondents) and the single-proportion bar charts (u07, u11) carry one number each; replace them with sentences.
> Twelve univariate figures plus u16–u21 are too many for a journal appendix; keep the scale items, the distances and the map.
>
> m11. Linear-scale and coding choices need one line each.
> Education enters as a linear 1–11 scale and age as linear; show that categorical coding does not move β₄.
> The thermometer heaps at 50 (u19); say whether this matters for the coldness models.
> How respondents are classified as non-Indigenous is never stated (04b, line 27).
> PES-only items imply attrition from CPS to PES; report whether attrition is related to distance.
>
> m12. Smaller wording and citation issues.
> Hypotheses are stated as "more likely to see" (03, lines 25–27, 37) for a continuous outcome; state them as higher or lower mean scores.
> 06, line 31 lists Christensen2024 among the salience camp's "strongest designs", but 02c, line 34 places it with the sceptics.
> The novelty claim that "no study relates attitudes to proximity to reserves" (02c, line 73) needs a stated search protocol (databases, terms, years).
> Allport1954 and Blumer1958 are cited without having been read (02c, notes, line 96); either read them or drop them.
> Abadie et al. (2023) is cited from an arXiv version for a treatment-effect setting applied by analogy (04b, notes); say so in a footnote or cite the published version.
> "−.000" (05, line 96) should be ".000" or the bound given to four decimals.
>
> Recommendation
>
> Reject.
> The weaknesses that decide the verdict cannot be fixed with these data: the outcome does not measure the knowledge the hook is about, the subtyping hypothesis cannot be told apart from no process at all, and the poor-side test lacks the power and the nearby exposure to come out other than inconclusive.
> Several fixable problems (the omitted general-proximity term, the geometry-confounded scenario checks, regional heterogeneity) would change the headline verdict, so the reported findings cannot be relied on as they stand.
> A reframed, shorter paper could suit a field journal: a well-labelled measure, population-weighted exposure, the three-distance model, regional heterogeneity tests and, ideally, a replication on another CES wave.

## 2. My check of the report

Each concern: **holds** (with the file and line, or the check, that shows it), **holds in part**, **already answered** (where), or **wrong** (why).
Five claims were checked against the data on 2026-12-15 with a throwaway script in `/tmp` that reuses sections 1–2 of `stations/05_results.R` (nothing written to the repo); those are marked "(checked today)".

**Count: 16 hold, 7 hold in part, 1 already answered, 1 wrong.**

| # | Verdict | Evidence |
|---|---|---|
| M1 | **Holds** | Row 4 meets the H1a rule (05 line 69). Checked today: for 60.3% of main-sample respondents (189 of 335 ridings), the nearest reserve of any kind *is* the nearest well-off one; the two log distances correlate .73; VIFs 2.19 (Q4), 1.21 (Q1), 2.49 (any). So β₄ in M1 does carry "near any reserve". The recorded decision (03 notes lines 75, 88; 04b robustness row 4) is noticed, and the reviewer's contest stands. The Q2–Q3 placebo has not been run; the continuous CWB × distance version was run only as exploration (03 line 105, scratch/11). |
| M2 | **Wrong in substance** | Scenarios A and B are already built the way the reviewer asks: `q4_A = log(min(main Q4 km, km to nearest unscored) + 1)` and `q1_B` the same way on the poor side (`05_results.R` lines 66–67), so the main distances are not moved; only the second term uses the other centroid file. Checked today, with the largest of the three stored-distance gaps (Q4, Q1, any) as a proxy for how far a centroid moved: scenario A changes 49 ridings (34 in Montreal; median gap 0.17 km, 90th percentile 1.1 km), scenario B 194 (median 0.01 km, 90th percentile 1.8 km). In the model's units, log(km + 1), the error this could put on the scenario distance is a median of .006 (A) and .000 (B), 90th percentile .06 and .02; it exceeds .05 in 6 ridings under A and 11 under B (max .41, in ridings where the trilateration itself is untrusted, `notes/centroids_check.md` line 42). The 20–30 km gaps the reviewer cites are mostly in ridings neither scenario touches. A small residual remains, so recomputing that term from the model centroids is fix 22, not an inference problem. |
| M3 | **Holds** | 06 line 26 and 07 line 130 concede H3 cannot be told from no association. The band's timing is disclosed (04a line 153; 03 Disclosure), so the reviewer contests a known decision. The arithmetic holds: checked today, the observed log range is 1.18 to 6.07 (4.9 log units), so ±.027 allows about .13 between the extremes. The .092 raw gap behind the ".031" anchor (04a line 152) is not in 04b line 105. The rules are asymmetric (04b Table 1). 04b line 107 can call H3 "supported" while β₄ is significant, against H3's wording "not associated" (03 line 47). |
| M4 | **Holds** | Western +.023 (05 line 39) and French −.036 (05 line 96) fall outside the band on opposite sides; without Montreal the national estimate is −.003 (05 line 29). No homogeneity test was run. 06 lines 41–59 report the patterns but do not test pooling. |
| M5 | **Holds** | The rule is the plan's (04b line 118), so this contests a decision, and the reviewer is right that it uses the significance crossing the paper itself warns against (04b line 112). The English label (05 line 108) is the clearest case. The mixed count is noticed (05 notes, his call of 2026-12-13), but the objection to counting at all stands. |
| M6 | **Holds** | The label is his call (03 line 5, v2, 2026-12-12), so this contests a decision. No item names privilege (04b lines 40–42). 02c lines 52–53 list other readings. 01 line 31 and 07 line 141 concede the knowledge puzzle is open. Alpha by language has not been reported. |
| M7 | **Holds in part** | (a), (e) and (f) hold (04b line 21; `notes/centroids_check.md` line 40: the main centroids were recovered by trilateration, and the StatCan file is not on the server). (b) holds: "adds noise and widens the intervals" (06 line 66) is as unproven as the "biases towards zero" it replaced. (c) is answered in the notes but not the paper: the 383 have census populations below 65, too small for a CWB score (`notes/bounds_unscored.md` line 7). (d) holds as theory. |
| M8 | **Holds** | Row 11 gives −.003 against −.011 with controls (05 line 90), and no station reads that difference. `data-clean/riding_context_2021.csv` exists, so the riding-covariate check is feasible. Off-reserve Indigenous neighbours are not discussed anywhere. |
| M9 | **Holds** | MDE ≈ 2.8 × SE: 2.8 × .0107 = .030 for β₁ in the West, above the .027 band (`t01_key_coefficients.csv`). The Manitoba reason exists (04a line 115: its poor-reserve distances barely vary, SD .17) but is not in 04b. |
| M10 | **Holds** | Checked today: the 334 ridings share 86 distinct nearest well-off communities; the 90 Western ridings share 30 distinct nearest poor ones. Reserve clustering was removed by his rule (04b notes line 196), so this contests a decision. |
| M11 | **Holds in part** | Residential tenure is answered (04b line 128: no residential history in the CES). The born-in-Canada split and a placebo outcome are feasible and classical, and have not been run. |
| M12 | **Holds** | 03 lines 33–35: nothing explains why a sharper boundary around a *poor* group should go with seeing it as *privileged*. Why T3 and T4 get no hypothesis is in 03 notes lines 87–90, but not in the paper. |
| M13 | **Holds** | No title, abstract, full introduction or context section (01). The Disclosure is below the rule (03 lines 92–98). Denis2015 is not in the bib (02c line 97). Other CES waves not checked (03 line 111). |
| m1 | **Holds** | Same as my mismatch 9. |
| m2 | **Holds** | The definition the reviewer reads from 04b is itself wrong: the code takes 2016 first (my mismatch 1). |
| m3 | **Holds in part** | Alpha holds (my mismatch 2). The two Ns are two stages, explained in 04b lines 28–31, and the French singleton is explained in 05 Departures item 1. |
| m4 | **Holds in part** | The mix holds (my mismatch 3). "Computed before the centroid fix" is now answered: recomputed today, unchanged (57.2 km, 229.4 km, 44.6%, 7.3%). |
| m5 | **Holds** | My mismatch 8; plus 01 line 31's script path. |
| m6 | **Already answered** | 06 lines 46–50 already state that no correction was applied and label the patterns as not findings. Holm-adjusted p-values would be a cheap addition (fix 26). |
| m7 | **Holds** | 05 line 171 (notes only). |
| m8 | **Holds in part** | The unclustered SE is disclosed in 05 notes line 176, but not in the text; why the estimate moves (−.011 to −.002) is not explained anywhere. |
| m9 | **Holds** | 04b line 124 against row 5 (05 line 72). |
| m10 | **Holds in part** | u13 shades the band on all four rows (seen); u18 says "provincial" (seen). u15's bowtie is his call (05 notes line 175), and its caption already says "95% CI of the slope". The one-number bar charts follow his blueprint ("every variable has a graph"); they move to the supplement under fix 13. |
| m11 | **Holds** | 04b line 27 does not say non-Indigenous is self-identification (`cps21_vismin_4`, `05_results.R` line 47); the thermometer heaps at .5 (u19); attrition by distance is not checked. |
| m12 | **Holds in part** | Christensen2024 (06 line 31 against 02c line 34), the search protocol and "−.000" hold. Allport and Blumer are answered: a recorded decision cites them only beside a full-text source (02c line 96). Abadie is disclosed in 04b's notes but not the text. |

**On the recommendation.**
"Reject" is a fair reading of the draft as it stands, because it is not yet a paper (M13) and because M1 and M4 could change the headline.
I disagree that the deciding weaknesses "cannot be fixed with these data".
The knowledge gap (M6) is a framing fault: the paper says it measures an attitude (04b line 48), and the fix is to say so from the first paragraph.
H3 (M3) can be restated as a bounded association, which is what the equivalence test actually supports.
The poor side (M9) can be reported honestly with its MDE.
After the must-fix list, I would expect "major revision" at Political Behavior, not a desk reject, unless M1's three-distance model or M4's homogeneity test overturns the well-off verdict, and then the paper changes.

## 3. Fix list

Ranked within each tier by how much a referee would weigh it.
**[HIM]** = would change a verdict, the question or the framing, or reverses a call he made: his decision; I give my pick.
Unmarked = my pick, his to overturn.
"New analysis" means a new model run; every method named is classical (OLS, fixed effects, clustered SEs, interactions, Wald tests, equivalence tests); none is new or fancy.
Nothing here is applied yet.

### Must fix before submission

1. **[HIM] Three-distance model and the "which reserve" question (M1).**
   Files: 04b, 05, 06, 07 (and 04c only if the main specification changes).
   The choice: keep the dated plan's main model, or make the model with the nearest reserve of any kind the main one (row 4: β₄ −.023, meets the H1a rule).
   My pick: **keep the plan's main model.**
   Switching after seeing row 4 is the forking path the dated plan exists to prevent.
   But give row 4 its own paragraph in 05 and 06 with the overlap numbers (60% of respondents' nearest reserve is a well-off one; r = .73; VIF ≤ 2.5), the coefficient on nearest-any distance, and a placebo with distance to the nearest middle-quartile (Q2–Q3) community.
   Needs new analysis (the placebo, and nearest-any's own coefficient from the existing row 4 fit).
2. **Write the title, abstract, full introduction and a short Canadian context section (M13).**
   Files: 01 (introduction), new abstract, a context block before 04b (what reserves and the CWB are; why communities differ).
   The introduction: hook kept short, question, contribution for a non-Canadian reader, design in two lines, verdicts, roadmap.
   No new analysis.
3. **[HIM] The outcome's name, and the hook (M6).**
   Files: 01, 03, 04b, 05, 06, 07; figure labels u02, u13–u15, u17, u19 (in `05_results.R` and `05b_figures.R`).
   "Perceived privilege" is his call of 2026-12-12, and the reviewer is right that no item names privilege.
   My pick: **"denial of Indigenous disadvantage"**, which is station 1's question ("recognise Indigenous disadvantage") turned around, so the question and the label say the same thing; and a hook sentence that says outright that the paper measures an attitude, not knowledge.
   No new analysis.
4. **Correct the CWB year (mismatch 1; m2).**
   Files: 04b line 16, 06 line 70, u18 caption.
   Say: the 2016 score, filled with the 2021 score and then the 2011 one where 2016 is missing (586, 32 and 8 of the 626 scores).
   Also say what the 383 unscored communities are (census population below 65, too small for a CWB score) (M7c).
   No new analysis.
5. **Bibliography (mismatch 13).**
   Files: `02a_corpus.bib`, 01.
   Resolve Denis2015 by script (Crossref), add the film, build the reference list.
   No new analysis.
6. **[HIM] What a robustness row can do, and the "classification-sensitive" rule (M5, m1, mismatch 9).**
   Files: 04b, 05, 07, `t2_robustness` note.
   Wording (my pick, no rule change): "Robustness rows do not override the main verdicts; in four, the rule applied to that row alone gives a different reading."
   Split the rows into specification checks (2–12), heterogeneity (13–14) and a different estimand (row 1), and report the spread of β₄ across rows (−.023 to +.006) in place of "10 of 14".
   The rule itself (any change of sign or significance at .05) is the plan's, so changing it is his call.
   My pick: keep it as the plan's label, and add beside it whether the band decision changes.
   No new analysis.
7. **Take the project's internal language out of reader-facing text (mismatch 8; m5).**
   Files: 05 (file names, `lme4::lmer`, variable names, "§5", "the plan's"), 06 lines 49, 67, 68, 01 line 31, the u14 caption, the `t2` title and note, and variable names in figure labels (u14, u17).
   No new analysis (figure labels need a rerun of the figure script only).
8. **Number the tables and figures, cite every body figure, fix the captions (mismatches 5–7; m10).**
   Files: 04b, 05, `05_results.R`, `05b_figures.R`.
   One "Table 1" (04b's rules table becomes Table 1, the main regression table Table 2 or A1); Figure 1…n in order of mention; cite u18 in 04b's Data and u19 in Variables; replace 04b's references to the retired U1, U3, U4, U6 and U8 age panel; u18 "federal ridings in the ten provinces"; u13 band shaded on the M1 row only.
   No new analysis (a figure rerun).
9. **Numbers and words that differ between stations (mismatches 2–4, 10, 12).**
   Files: 01, 03, 04b, 05, 06, 07.
   α = .85 on the analysis sample everywhere; 07 says which shares are weighted population shares (45%, 7%) and which unweighted sample shares (42.5%, 6.4%), or uses one set; 1.11 log units (04b line 105) and log 3.36 (05 line 179); urban respondents are "an interaction", not a subgroup (07 line 129); hypotheses as "higher/lower" scores, not "more/less likely" (03 lines 25, 27, 37).
   No new analysis.
10. **[HIM] Equivalence and power reported in full (M3, M9).**
    Files: 03 (H3 wording), 04b, 05, 06, 07.
    My picks, no new estimation: report the MDE for β₄ (≈ .022) and β₁ (≈ .030); state the band also as "about .13 between the nearest and farthest ridings"; give the .092 raw gap behind the .031 anchor; keep "the widest band that would fail is ±.023".
    Two items for him:
    (a) H3 says "not associated" while 04b line 107 allows "supported" with a significant β₄.
    My pick: restate H3 as "no association larger than the smallest one of interest".
    (b) The West β₁ 90% interval, −.011 to .024, lies inside ±.027, so H3's rule applied to the poor side would read as "no association larger than the band".
    The plan has no such test for β₁.
    My pick: report it as information, keep the verdict "inconclusive".
11. **[HIM] Is the national β₄ one slope or several (M4)?**
    Files: 05, 06, 07.
    New analysis, classical: β₄ × region (Atlantic, Quebec, Ontario, Prairies, BC) with a joint Wald test; leave-one-province-out β₄; the Quebec-only model by language (06 line 50 already asks for it).
    For him: whether the H3 verdict is made conditional on homogeneity.
    My pick: report the test beside the verdict, not as a condition (the plan did not make it one), and say plainly if homogeneity is rejected.
12. **Put the Disclosure paragraph in the paper text (M13).**
    Files: 03 (lines 92–98 move above the rule) or 04b.
    No new analysis.
13. **[HIM] Cut to about 7,500 counted words, with a supplement (journal, M13).**
    Files: all; 04b and 05 hardest (see section 5).
    Rows 1–14, the Montreal and scenario runs, the three patterns, u01–u12, u14, u16, u17, u20 and u21 go to the supplement, with one paragraph left in the text.
    Moving the three patterns to the supplement reverses his call of 2026-12-15 (07 notes, decision 2: the patterns stay in 06); my pick is one paragraph in 06 and the numbers in the supplement.
    No new analysis.
14. **Anonymised submission files and a replication package (journal).**
    Files: assembly files (title page, LaTeX, Dataverse package); no station file.
    Separate title page; no names, Laval, CLESSN, funding or repository link; the dated plan cited through an anonymised timestamped copy; Dataverse package (CES pointer, derived distances and CWB file, `05_results.R`, `05b_figures.R`, logs), with the StatCan and CWB redistribution terms checked.
    No new analysis.

### Should fix

15. **Metropolitan geography (M8).**
    Files: 04b, 05, 06.
    Say in 05 that the controls move β₄ from −.003 (row 11) to −.011.
    New robustness row: riding census covariates from `data-clean/riding_context_2021.csv` (Indigenous population share, density, median income) and log distance to the nearest CMA core.
    Name off-reserve Indigenous neighbours as an unmeasured channel in 06's limitations.
    Needs new analysis.
16. **Spatial dependence in the exposure (M10).**
    Files: 04b, 05.
    Report the 86 distinct nearest well-off and 30 distinct nearest poor communities; add a between-riding regression of riding means on the distances, weighted by riding n (my pick: classical, and it shows the effective sample plainly).
    **[HIM]** for SEs clustered by nearest reserve: his rule removed reserve clustering (04b notes line 196); my pick is to bring it back as one robustness row, since 86 and 30 make the reviewer's point concrete.
    I leave out Conley spatial SEs (closer to the "fancy" line than his rule allows).
    Needs new analysis.
17. **[HIM] Exposure validity (M7).**
    Files: 04b, 06; `R/02d` when the StatCan file is on the server.
    Replace "adds noise and widens the intervals" (06 line 66, 07 line 139), his decision 2 of 2026-12-14, with "its direction is not known" (my pick, since neither wording is checked); add distance bins (0–25, 25–50, 50–100, over 100 km) as a robustness row; regenerate all distances from the StatCan boundary file before the replication package (today the main centroids cannot be rebuilt from source).
    Population-weighted riding exposure (dissemination areas) is the better measure but needs DA data not in the repo; could-fix unless he gets the file.
    Needs new analysis (the bins; the regeneration).
18. **Manitoba (M9).**
    Files: 04b.
    Add 04a's reason (its poor-reserve distances barely vary, SD .17) and a West-plus-Manitoba model as a robustness row.
    Needs new analysis (one model).
19. **[HIM] H2's derivation (M12).**
    Files: 03, 07 line 118.
    Write the step from "a sharper boundary around a poor group" to "seeing the group as privileged" (e.g. through resentment of programmes seen to target it), or drop H2 and keep convergence as a reading of the thermometer.
    My pick: write the step from the corpus if 2b holds a source for it; if not, drop H2 (H1b's 95% interval is already the test on that side).
    No new analysis.
20. **Report what is now only in the notes (m7, m8, m9).**
    Files: 05, 04b.
    National β₁ under scenario B (+.029) in the text; row 2 with cluster-robust SEs and one sentence on why its estimate moves; one sentence reading the weighted–unweighted gap (−.011 to −.006) or drop the "diagnostic" claim.
    Needs new analysis (row 2 SEs only).
21. **Check whether another CES wave carries the three items (M13; mismatch 11).**
    Files: 03, 06 line 54, 07.
    Checking is not new analysis; if CES 2019 or 2025 carries them, running the dated models there is the strongest thing the paper could add (new analysis).
    Until checked, 06 says "another wave carrying the same items, if one exists".

### Could fix

22. **Scenario A/B unscored-distance term from the model centroids (M2 residual).**
    Files: `05_results.R`, 05.
    6 of the 49 ridings scenario A changes differ by more than .5 km between centroid files; recompute `d_tr` from the model centroids when the StatCan file is on the server, and rerun the condition runs.
    Needs new analysis.
23. **Selection probes (M11).**
    Files: 05 (supplement), 06.
    β₄ among people born in Canada against immigrants; a placebo outcome (a CES item on a group unrelated to reserves).
    Needs new analysis.
24. **Coding checks (m11; M6).**
    Files: 04b, supplement.
    Say that "non-Indigenous" is self-identification (`cps21_vismin_4`); age and education as categories; whether CPS-to-PES attrition varies with distance; α and loadings by questionnaire language; one line on the thermometer's heap at .5.
    Needs new analysis (small).
25. **Citations and wording (m12).**
    Files: 06 line 31 (Christensen2024 is the sceptics' design, not the salience camp's), 02c line 73 (one line on how the journals were searched), 04b (Abadie: arXiv version, used by analogy, in a footnote), 05 line 96 ("−.000" → "−.0004" or ".000").
    No new analysis.
26. **Holm-adjusted p-values for the three patterns (m6).**
    Files: 06, supplement.
    A classical adjustment, for information only: the patterns are already labelled as not findings.
    Needs new analysis (arithmetic on existing p-values).

**What goes to him: fixes 1, 3, 6, 10, 11, 13 (the patterns' place), 16 (reserve clustering), 17 (the measurement-error wording) and 19.**
Everything else is my pick.

## 5. Journal fit (the 8 only)

Assessed by the `journal-picker` agent on 2026-12-15, then checked by a second, independent fetch of the three guideline pages (a `web-fetch` agent, and `curl` for Springer).
Fit lines are judgement; limits are from the journals' own pages only, with what could not be confirmed said plainly.

### Fit, one or two lines each

- **APSR:** Wants a discipline-wide theoretical payoff; a one-country cross-section whose headline is an equivalence null is a near-certain desk reject.
- **AJPS:** Same problem, plus an identification bar that riding-level distances in one cross-section do not meet.
- **JOP:** Broad and open to comparative work, but a Canadian null is a long shot; its author-instructions page (https://www.journals.uchicago.edu/journals/jop/instruct) returned HTTP 403 on 2026-12-15, so nothing about its rules is verified.
- **BJPolS:** Open to single-country studies, Canada included, and to well-argued nulls; the ambitious option, if the theory is written for a general reader.
- **Political Behavior:** Core fit: mass attitudes towards groups, place and contact; publishes non-US cases; a bounded null about *which* members of a group people live near is a defensible contribution there.
- **POQ:** The outcome is an opinion scale, but POQ rewards survey measurement and method; a place study on the CES is not its core.
- **CJPS:** Natural home: Canadian case, the CES, Indigenous politics, Quebec authors, bilingual journal; the most tolerant of a careful null.
- **Political Analysis:** A methods journal; an equivalence test on OLS is not a methods contribution, so a misfit.

### Top three: limits from the journals' own pages

**Political Behavior** (Springer), https://link.springer.com/journal/11109/submission-guidelines, opened 2026-12-15 by the `journal-picker` agent (through Springer's cookie redirect; the tool returns a model's extraction with verbatim quotes).
**My second fetch could not open it:** the `web-fetch` agent was redirected to a Springer sign-in endpoint, and `curl` got a JavaScript "Client Challenge" page.
So the facts below rest on one fetch only, and he should read the page in a browser before relying on them.
- Words: "Submissions to Political Behavior should be no longer than 9,000 words."
  "The word count includes the main body of text, notes, and table and figure titles and captions."
  Not counted: "the title page, abstract, references" (whether table *contents* are excluded came through the extraction, not a verbatim quote).
  "Manuscripts that exceed the 9,000 word limit will be returned without review."
  No research-note format is listed.
- Abstract: "Please provide an abstract of 150 to 250 words."
- Anonymisation: "This journal follows a double-blind reviewing procedure"; a separate title page; no identifying self-citations.
- Data: replication files deposited "in a trusted data repository such as ICPSR or Dataverse"; "Manuscripts will not be published, even online, until those data are made available." No third-party verification described.
- Format: LaTeX accepted (Springer Nature template recommended).

**Canadian Journal of Political Science / RCSP** (Cambridge), https://www.cambridge.org/core/journals/canadian-journal-of-political-science-revue-canadienne-de-science-politique/information/author-instructions/preparing-your-materials, opened 2026-12-15 by both fetches; they agree.
- Words: "Research articles should be no more than 10,000 words in length (including notes, tables and figures)."
  "To encourage citation equity, references are not included in the word count."
  Research notes: "no more than 6,000 words" (same inclusions).
  Supplementary material is "exempt from word limits and is sent out as part of the peer review process."
  **Conflict on the page:** the French section says the count includes references ("y compris les références, les notes, les tableaux et les figures"); the English text, and the verbatim line "no longer includes references in the word count", exclude them. To ask the editorial office.
  First submissions: "Do not include tables and figures directly in the main body of the manuscript".
- Abstract: "a 150 word abstract", up to five keywords.
  Whether an English submission must also carry a French résumé at first submission: not verified.
- Anonymisation: "The CJPS/RCSP employs an anonymous review process with at least two reviews for every submission"; remove names, affiliations, funding and acknowledgements; third person for self-citation.
- Data: authors of accepted empirical papers "are strongly encouraged" to deposit data and code (CJPS Dataverse); encouraged, not required; no verification on the page.
- Format: the page asks for MS Word, double-spaced, 12-point; whether a LaTeX-built PDF is accepted at first submission is not verified.

**British Journal of Political Science** (Cambridge), https://www.cambridge.org/core/journals/british-journal-of-political-science/information/author-instructions/preparing-your-materials, opened 2026-12-15 by both fetches; they agree.
- Words: "Research Articles should generally be between 4,000 and 10,000 words in length"; above 10,000 "only in exceptional circumstances."
  "All parts of the manuscript count towards the word count with the exception of the appendix and the bibliography" (so abstract, notes, tables and captions count).
  Letters: "up to 4,000 words".
- Abstract: "An abstract not exceeding 150 words is required for all types of articles", plus 5–7 keywords.
- Anonymisation: "authors should not allude to themselves as the authors of their article in any part of the text", including self-citations.
- Data: required for quantitative articles: data, codebook, commands and output on the BJPolS Dataverse; "Articles are held back at the copy editing stage until the replication materials are deposited", and the deposit is checked.
- Fully open access (https://www.cambridge.org/core/journals/british-journal-of-political-science/information/open-access-options, opened 2026-12-15 by the `journal-picker` agent); the fee amount and whether Laval is covered are not verified.

### Pick and fallback

**Pick: Political Behavior.**
It is the one journal on the list where the question is core subfield business (which members of a group people live near, and what they believe about the group), where non-US cases are routine, and where a pre-dated, equivalence-tested null is a contribution rather than a confession.
Its 9,000-word cap is strict but matches what the paper must become anyway: his template articles run 6,600–8,000 words.
Its rules suit the workflow: LaTeX accepted, Dataverse deposit (which the one-command rerun already makes easy).
The caveat: its limits rest on one fetch; he reads the page before the cut is planned.

**Fallback: CJPS.**
Highest fit and most room (10,000 words, references out of the count by the English text).
It is the fallback, not the pick, because the paper's claim (which reserves, not whether reserves) speaks beyond Canada, and CJPS is easy to reach second: going from Political Behavior to CJPS needs reformatting only, going the other way needs cutting.
If he prefers certainty and the Canadian readership over reach, the order flips with no other change.

BJPolS is third: everything but the appendix and bibliography counts towards 10,000, it is fully open access with an unverified fee, and the theory would have to be rewritten for a general reader.

### What the manuscript must change for Political Behavior

1. **Length:** The prose above the rules is about 8,700 words today (01: 196; 02c: 1,495; 03: 604; 04b: 2,407; 05: 2,084; 06: 1,253; 07: 692; `wc -w` on 2026-12-15), with no abstract, no full introduction, no notes and no captions counted yet.
   Political Behavior counts body, notes and table and figure titles and captions; a full introduction and four body-figure captions put the draft over 9,000, which is returned without review.
   Target about 7,500 counted words: cut 04b hardest (2,407 → about 1,500: the methods-source detail, the weights paragraph and the robustness list go to the supplement), and 05 (2,084 → about 1,000: rows 1–14 and the condition runs go to the supplement, with one paragraph and u14 in the text).
2. **Introduction:** A full one (fix 2): hook kept short, the question, the contribution stated for a non-Canadian reader, the design in two lines, the verdicts, and the roadmap.
3. **Abstract.** 150–250 words (150 if it may go to CJPS next), leading with the verdicts.
4. **Anonymisation:** Separate title page; no names, Laval, CLESSN, funding or acknowledgements; no link to the `clessn/urban_proximity` repository; the dated analysis plan cited through an anonymised, timestamped copy.
5. **Replication package:** CES 2021 pointer, derived distance and CWB files, the riding join, `05_results.R`, `05b_figures.R` and the logs, ready before acceptance (publication waits for it); check that the StatCan boundary and CWB files may be redistributed.
6. **Supplement:** The 14-row robustness table, the Montreal and scenario A/B runs, the three subgroup patterns, the univariate figures u01–u12, u16, u17, u20 and u21.

## 4. Cross-station consistency

Checked by reading 01, 02c, 03, 04b, 05, 06 and 07 side by side, against the script outputs in `stations/tables/`, and with three recomputations (Rscript, nothing written to the repo).
Every mismatch below is also a fix in section 3 (its number is given).

### What matches

- **Hypothesis labels and verdicts** read the same in 03, 04b (Table 1), 05, 06 and 07.
  H1a not supported; H3 supported, classification-sensitive; H1b and H2 not supported, inconclusive; extrapolation as a whole not supported; thermometer has no hypothesis and its four main intervals include zero.
  (05 lines 24–50 and 148–152; 06 lines 9–17; 07 lines 126–132.)
- **Sample counts** match wherever they appear: 13,297 answered all three items (01, 03, 04b); 12,990 in 334 ridings; 12,262 thermometer; 3,255 in 90 Western ridings; 1,881 in 34 Montreal ridings; 3,350 French, 3,208 of them in Quebec (04b, 05, 06, 07).
  The French model N of 3,349 is explained in 05 (Departures, item 1).
- **Coefficients** quoted in more than one of 05, 06 and 07 all match 05 and `t01_key_coefficients.csv`: β₄ −.011 [−.026, .005], 90% [−.023, .002]; without Montreal −.003; scenario A +.006; β₁ .007 [−.014, .028]; row 4 −.023 [−.040, −.005]; French −.036, −.027 without Montreal, −.011 under A; Western β₄ +.023 [.004, .042], +.023 [.006, .040] under A; urban slope −.017 [−.032, −.003], −.008 without Montreal, +.003 under A; thermometer under A .009 [.002, .016] and under B .016 [.008, .023]; 4 of 14 rows.
- **Figures**: every figure any station names exists in `stations/figures/` (u01–u21, PDF and PNG), and both tables exist (`t1_main_models`, `t2_robustness`).
- **Station 1's hook figures still hold** after the centroid fix: recomputed today from the current `proximity_fed_v2.csv` with the CPS weight, the weighted median distance is 57.2 km to a well-off reserve and 229.4 km to a poor one, and 44.6% and 7.3% live within 50 km (07's note said these were not recomputed; they now are, and nothing moves).

### Mismatches (each is a fix)

1. **Which CWB year (fix 4).**
   04b line 16 says "We use the 2021 score, filled with the 2016 and then the 2011 score."
   The code does the reverse: `R/02d_proximity_expanded.R` lines 112–114 take 2016 first, then 2021, then 2011.
   In `data-clean/reserves_expanded.rds`, 586 of the 626 scores are from 2016, 32 from 2021 and 8 from 2011.
   06 line 70 says "quartiles of the 2016 CWB" and the u18 caption says "2016 Community Well-Being index", which is nearer the truth but leaves out the 40 filled scores.
2. **Cronbach's α (fix 9).**
   01 line 30 gives .84 (true on the 13,297 who answered all three items: .844, recomputed today); 04b line 46 and 07 line 121 give .85; 05 line 140 and 06 line 84 give .845 (analysis sample, log line 465).
   The paper should give one number, on the analysis sample.
3. **Weighted population shares against unweighted sample shares (fix 9).**
   01 lines 17–19 and 07 line 113 give weighted shares of all CES respondents (45% and 7% within 50 km; medians 57 and 229 km).
   04b lines 64 and 67 and 07 line 135 give unweighted shares of the analysis sample (42.5% and 6.4%; medians 62 and 218 km).
   Both are right, but 07 uses both sets five sentences apart without saying which is which.
4. **The interquartile range in log units (fix 9).**
   04b line 105 says the first and third quartiles are "1.09 log units apart"; 05 line 179 gives "log 3.38 to 4.47".
   The log (line 457) gives 3.360 to 4.473, so 1.11 log units.
   The band does not move (.027 × 1.11 = .030, still the ".03" the text gives).
5. **Two tables called "Table 1" (fix 8).**
   04b line 148 is the hypotheses-and-rules table; 05 line 22 calls the main regression table Table 1, and 05 line 140 sends that table to the appendix while line 22 reads as if it were in the body.
6. **Figures cited that 05 retires (fix 8).**
   04b cites U1 (line 45), U3 (line 58), U4 (line 63) and U6 (lines 73, 75); 05 line 141 replaces them with u19 and u20, and the age panel of U8 with u21.
   The body figures u18 (map) and u19 (outcomes) are cited nowhere in the prose; only 05's display list names them.
7. **u18 caption (fix 8):** It says "centroids of the 334 provincial ridings"; they are federal ridings in the ten provinces.
8. **Internal references in reader-facing text (fix 7).**
   The u14 caption and the `t2_robustness` title and note cite "04c §6" and "04c §5".
   05's results prose cites file names and code (`t06_patterns_conditions.csv`, `t05_row14_conditions.csv`, `lme4::lmer`, `pes21_ab_col`) and "§5".
   06 line 49 says "(Holm dropped by his call, 2026-12-12)"; line 67 "before this section was stamped"; line 68 "until the StatCan boundary file is on the server".
9. **"Changes the verdict" (fix 6).**
   05 line 58 says no robustness row "changes a verdict", and the `t2_robustness` note says the rules "do not change any verdict".
   05 lines 70, 79, 98 and 116 say "the β₄ verdict differs", and 07 line 129 says "Four of fourteen robustness checks change the verdict".
10. **Urban respondents called a subgroup (fix 9).**
    07 line 129 calls them one of two "subgroups"; row 14 is an interaction on the full sample, as 07's own note (decision 3 of 2026-12-15) says.
11. **A test sample nobody checked (fix 21).**
    06 line 54 says the Western pattern needs "the 2019 or 2025 CES"; 03 line 111 says whether any other wave carries the three items is not checked.
12. **Hypothesis wording (fix 9).**
    03 lines 25, 27 and 37 say "more likely" and "less likely to see Indigenous peoples as privileged", probability language for a continuous scale; 04b Table 1, 05 and 07 say "more" or "less perceived privilege".
13. **Citations not yet in the bibliography (fix 5):** Denis2015 is cited in 02c, 03 and 06 but is not in `02a_corpus.bib` (02c checklist, 06 note 2); the film in 01 has no entry either.
