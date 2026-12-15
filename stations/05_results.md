# Station 5 · Results (DRAFT, 2026-12-13; revised 2026-12-15)

*DRAFT for him to rewrite. AI-drafted; states results only, one sentence per line. Every number below is printed by the script and is in `stations/tables/05_results_log.txt` or the tables beside it.*

**Rerun everything (from the project root):**
`Rscript stations/05_results.R > stations/tables/05_results_log.txt 2>&1`
(about 20 seconds; writes `stations/tables/` and `stations/figures/u13`–`u21`, u02 and u12; u16–u21, u02 and u12 come from `stations/05b_figures.R`, sourced at the end).

Plan run: `stations/04c_analysis_plan.md` (dated and revised 2026-12-12). Hypotheses: `stations/03_hypotheses.md` v4 (H2 dropped, outcome renamed and H3 restated 2026-12-15).
Tables: `t1_main_models.md/.tex/.csv` (main table), `t2_robustness.md/.csv` (14 rows), `t02_condition_runs.csv` (Montreal, A, B for M1–M4), `t05_row14_conditions.csv` (row 14 without Montreal and under A), `t06_patterns_conditions.csv` (row 13 and the Western β₄ without Montreal and under A), `t07_review_checks.csv` and `t07_review_quantities.csv` (the checks added after the hostile review), `t08_regional_conditions.csv` (regional slopes of β₄ in the main run, without Montreal and under A, with Holm p-values), `t00_sample_check.csv`.
Figure and table numbers, with the file behind each: "Numbering and files" in the notes.

---

## Samples

The samples are those of the analysis plan: main sample 12,990 respondents in 334 ridings; thermometer 12,262; West 3,255 in 90 ridings; without Montreal 11,109 (the 34 Montreal ridings hold 1,881 respondents); English 9,640; French 3,350 (3,208 in Quebec, 142 elsewhere).
The mean of the Indigenous-resentment scale is .432 (SD .299) in the main sample and .478 in the West.

## Results (draft text)

Table A1 reports the four main models: Indigenous resentment in the national sample (M1) and in the West (M2), and coldness in the national sample (M3) and in the West (M4).
Figure 3 shows the two distance coefficients from each; for β₄ in M1 it shows two intervals, one with standard errors clustered by riding and one with standard errors clustered by nearest well-off reserve, beside the ±.027 band.

**H1a and H3 (well-off side, β₄ in M1).**
In the national model, each additional log unit of distance to the nearest well-off reserve is associated with an Indigenous-resentment score lower by .011 (SE .008; 95% CI −.026 to .005; p = .169).
The 95% interval includes zero, and so does the one with standard errors clustered by nearest well-off reserve (−.034 to .013), so H1a is not supported under either.
H3 says that there is no association larger than the smallest one of interest, ±.027.
With standard errors clustered by riding, as in the analysis plan, the 90% interval of β₄ is −.023 to .002, inside the band: by the analysis plan's main model alone, H3 would be supported.
We do not rest the verdict on that interval, for three reasons.
First, the 334 ridings share 86 nearest well-off reserves, and standard errors clustered by those reserves are larger (.012): the 95% interval becomes −.034 to .013 and the 90% interval −.030 to .009, which leaves the band.
Second, the national slope pools regional slopes that are not equal: equal slopes are rejected in the main run (F(4, 333) = 10.98, p < .001) and under scenario A (F(4, 333) = 2.74, p = .029).
In the main run the slope is +.033 in British Columbia and −.041 in Quebec; the first holds under scenario A, and the second is classification-sensitive (additional check 2).
Third, when one province at a time is left out, three of the ten runs give another reading.
**H3 is therefore inconclusive:** we detect no association, and we cannot rule out one as large as the smallest one of interest in H1a's direction (the interval does exclude one that large in the opposite direction).
Clustering by nearest reserve is a departure from the plan, made after the tests were run; here it widens the interval, so it can only weaken our claim.
The next estimates are again with riding clusters.
Without the 34 Montreal ridings, β₄ is −.003 (95% CI −.016 to .010; 90% CI −.014 to .007), inside the band.
Under scenario A, where the 12 unscored communities count as well-off, β₄ is +.006 (95% CI −.009 to .021; 90% CI −.006 to .019), still inside the band.
Because the sign of β₄ changes under scenario A, the estimate carries the label "classification-sensitive".
Under scenario B, β₄ is −.005 (95% CI −.016 to .006).

**H1b (poor side, β₁ in M2, West).**
In the Western model, each additional log unit of distance to the nearest poor reserve is associated with an Indigenous-resentment score higher by .007 (SE .011; 95% CI −.014 to .028; p = .527).
The 95% interval includes zero, so H1b is not supported: the result is inconclusive.
The test is underpowered: at 80% power, the smallest β₁ it could detect is .030 per log unit, above the .027 that we set as the smallest of interest.
With standard errors clustered by nearest poor reserve (30 clusters), the 95% interval is −.022 to .035, the same verdict.
Under scenario B, where the 12 unscored communities count as poor, β₁ in the West is .007 (95% CI −.013 to .027), with the same verdict; sign and significance do not change, so no classification label applies.
The West contains no Montreal riding, so the Montreal rule applies trivially.
In the same Western model, β₄ is +.023 (SE .010; 95% CI .004 to .042; p = .019).
Under scenario A, the Western β₄ is +.023 (SE .009; 95% CI .006 to .040; 90% CI .008 to .037; p = .010), the same sign and significance, so no classification label applies; the West contains no Montreal riding, so the Montreal check applies trivially (Table A3).
The difference β₁ − β₄ in the Western model is −.016 (95% CI −.050 to .018; p = .348); it is reported, not used as a test.
The correlation between the two log distances is .21 in the main sample and .33 in the West.

**Extrapolation as a whole.**
H1a is not supported and H1b is not supported, so the condition for full support of extrapolation (both supported) is not met.

**Thermometer (second outcome, no hypothesis).**
In the national model, β₄ on coldness is −.002 (95% CI −.009 to .005) and β₁ is −.002 (95% CI −.016 to .011).
In the Western model, β₄ on coldness is −.001 (95% CI −.014 to .013) and β₁ is .002 (95% CI −.024 to .027).
All four intervals include zero.
Without Montreal, national β₄ on coldness is .003 (95% CI −.003 to .010); under scenario A it is .009 (95% CI .002 to .016); under scenario B, national β₁ on coldness is .016 (95% CI .008 to .023).

**Predicted values.**
Figure 4 shows predicted Indigenous resentment across the observed range of each distance, from M1 for the well-off side and M2 for the poor side, with other covariates at their means.

## Robustness (Table A2, Figure A13)

The fourteen robustness rows of the analysis plan are reported in order.
For information, the analysis plan's rule is applied to each row alone, with that row's standard errors; robustness rows do not override the main verdicts.
Each row is compared with what the same rule gives the main model under riding-clustered standard errors: H3 for β₄ and inconclusive for β₁.
"Same readings" means that the row gives both.
β₄ is from the national model and β₁ from the Western model unless stated.

**Row 1.** In the national sample (M1), β₁ is .003 (95% CI −.013 to .018; p = .731), inconclusive by the H1b rule, the same as in the West.

**Row 2.** In a multilevel model with riding random intercepts, β₄ is −.002 (95% CI −.012 to .008; 90% CI inside the band: H3) and β₁ is .006 (95% CI −.016 to .028: inconclusive).
Same readings.

**Row 3.** Without province fixed effects, β₄ is −.002 (95% CI −.015 to .012: H3) and β₁ is .001 (95% CI −.018 to .020: inconclusive).
Same readings.

**Row 4.** With the log distance to the nearest reserve of any kind added, β₄ is −.023 (95% CI −.040 to −.005; p = .012; 90% CI −.037 to −.008, not inside the band), which meets the H1a rule; β₁ is .011 (95% CI −.013 to .036: inconclusive).
The β₄ reading differs.

**Row 5.** PES-weighted, β₄ is −.006 (95% CI −.021 to .010: H3) and β₁ is −.002 (95% CI −.024 to .021: inconclusive).
Same readings.

**Row 6.** Keeping respondents with one or two items (N = 14,062; West 3,531), β₄ is −.011 (95% CI −.025 to .003: H3) and β₁ is .009 (95% CI −.011 to .028: inconclusive).
Same readings.

**Row 7.** On the four-item scale (asked of a CPS subsample: N = 3,324 nationally, 806 in the West), β₄ is −.020 (95% CI −.041 to .001; p = .059; 90% CI −.037 to −.003, not inside the band: inconclusive) and β₁ is −.014 (95% CI −.058 to .030: inconclusive).
The β₄ reading differs.

**Row 8.** Item by item, β₄ is −.008 (special favours), −.012 (less than deserved) and −.011 (colonialism), each with a 90% interval inside the band (H3); β₁ is −.005, .013 and .012, each with a 95% interval that includes zero (inconclusive).
Same readings.

**Row 9.** With income and left-right self-placement added (N = 11,320; West 2,898), β₄ is −.010 (95% CI −.022 to .002: H3) and β₁ is .002 (95% CI −.014 to .019: inconclusive).
Same readings.

**Row 10.** With each distance alone in the model, β₄ is −.010 (95% CI −.026 to .005: H3) and β₁ is .017 (95% CI −.005 to .039; p = .121: inconclusive).
Same readings.

**Row 11.** With the two distances and province fixed effects and no other control, β₄ is −.003 (95% CI −.020 to .013: H3) and β₁ is .008 (95% CI −.012 to .028: inconclusive).
Same readings.

**Row 12.** On the two-item scale without the third item (colonialism), β₄ is −.010 (95% CI −.026 to .005: H3) and β₁ is .004 (95% CI −.017 to .025: inconclusive).
Same readings.

**Row 13.** Among English respondents (N = 9,640), β₄ is +.010 (95% CI −.002 to .022; 90% CI −.0001 to .020, inside the band: H3); among French respondents (N = 3,349), β₄ is −.036 (95% CI −.050 to −.022; p < .001; 90% CI −.048 to −.024, not inside the band), which meets the H1a rule.
National β₁ is −.004 (English) and .002 (French), both inconclusive.
The β₄ reading differs among French respondents.

**Row 13 under scenario A and without Montreal** (Table A3; a check on row 13, not a new row; same model, controls, fixed effects and clustering, with the condition runs of the main models).
Without the 34 Montreal ridings, 1,992 French respondents remain (the 1,358 in Montreal ridings are dropped), in 94 ridings: 1,850 in Quebec and 142 elsewhere (66 in Ontario, 50 in New Brunswick, 10 in Alberta, 8 in Manitoba, 5 in British Columbia, 2 in Nova Scotia, 1 in Saskatchewan); the model drops the Saskatchewan respondent as a fixed-effect singleton (N = 1,991; 93 ridings).
Among them, β₄ is −.027 (SE .009; 95% CI −.045 to −.010; 90% CI −.042 to −.013; p = .002), which meets the H1a rule, and β₁ is .001 (95% CI −.023 to .025; p = .930).
Under scenario A, among French respondents (N = 3,349), β₄ is −.011 (SE .014; 95% CI −.038 to .016; 90% CI −.034 to .012; p = .419), which is inconclusive, and β₁ is .007 (95% CI −.020 to .034; p = .624).
Among English respondents without Montreal (N = 9,117; 291 ridings), β₄ is +.010 (SE .006; 95% CI −.002 to .022; 90% CI .000 to .020; p = .093: H3) and β₁ is −.004 (95% CI −.020 to .013; p = .674).
Under scenario A, among English respondents, β₄ is +.012 (SE .006; 95% CI .000 to .023; 90% CI .002 to .021; p = .043: H3) and β₁ is −.004 (95% CI −.020 to .013; p = .647).
The French β₄ keeps its sign and its significance without Montreal; under scenario A it keeps its sign but loses its significance at .05.
By the classification rule (a change of sign or of significance at .05 under scenario A), the French β₄ is classification-sensitive; it does not depend on the Montreal ridings.
The English β₄ keeps its sign under both conditions and becomes significant at .05 under scenario A, so by the same rule it is also classification-sensitive; its 90% interval stays inside the band (H3).
β₁ stays inconclusive in both languages under both conditions.
The robustness count below is from the main runs and does not change.

**Row 14.** With urban × distance interactions, the rural slope of β₄ is .001 (95% CI −.020 to .021) and the urban–rural difference is −.018 (95% CI −.035 to −.002; p = .031); the urban slope is −.017 (SE .007; p = .018).
In the West, the rural slope of β₁ is −.007 (95% CI −.032 to .018) and the urban–rural difference is .028 (95% CI −.001 to .058; p = .061); the urban slope is .021 (SE .013; p = .117).
The rural slopes give the same readings as the main models.
On the urban slopes, β₄ is −.017 (95% CI −.032 to −.003; 90% CI −.029 to −.005), which meets the H1a rule, and β₁ is .021 (95% CI −.005 to .048: inconclusive).
Judged on the urban slope, the β₄ reading differs.

**Row 14 under scenario A and without Montreal** (Table A4; a check on row 14, not a new row; same model, controls, fixed effects and clustering, with the condition runs of the main models).
Without the 34 Montreal ridings (N = 11,109; 300 ridings), the rural slope of β₄ is .001 (95% CI −.018 to .021; p = .914), the urban slope is −.008 (SE .007; 95% CI −.020 to .005; 90% CI −.018 to .003; p = .249) and the urban–rural difference is −.009 (95% CI −.025 to .008; p = .310).
Under scenario A, the rural slope of β₄ is .010 (95% CI −.008 to .028; p = .287), the urban slope is .003 (SE .008; 95% CI −.013 to .019; 90% CI −.010 to .016; p = .705) and the urban–rural difference is −.007 (95% CI −.021 to .008; p = .358).
In the West, which contains no Montreal riding, β₁ without Montreal is the row 14 estimate above.
Under scenario A, the rural slope of β₁ in the West is −.006 (95% CI −.031 to .018; p = .625), the urban slope is .021 (SE .013; 95% CI −.005 to .048; p = .113) and the urban–rural difference is .027 (95% CI −.002 to .057; p = .067).
The urban slope of β₄ keeps its sign without Montreal but loses its significance at .05; under scenario A it changes sign and loses its significance.
By the classification rule (a change of sign or of significance at .05 under scenario A), the urban slope of β₄ is classification-sensitive; it also depends on the Montreal ridings.
Under both conditions the 90% interval of the urban slope lies inside the band, so the rule gives H3 for it there, as it does for the main model.
The urban slope of β₁ stays inconclusive under both.
The robustness count below is from the main runs and does not change.

In 10 of the 14 rows every coefficient keeps the main model's reading (rows 1–3, 5, 6 and 8–12), with row 14 judged on the urban slope.
In four rows, the rule applied to that row alone gives β₄ a different reading.
In row 4, β₄ is −.023 (95% CI −.040 to −.005), which meets the H1a rule.
In row 7, β₄ is −.020 (95% CI −.041 to .001; 90% CI −.037 to −.003), which is inconclusive.
In row 13, among French respondents, β₄ is −.036 (95% CI −.050 to −.022), which meets the H1a rule; it is classification-sensitive (−.011, p = .419, under scenario A) and does not depend on the Montreal ridings (−.027, p = .002, without them).
In row 14, the urban slope of β₄ is −.017 (95% CI −.032 to −.003; 90% CI −.029 to −.005), which meets the H1a rule; it is classification-sensitive (+.003, p = .705, under scenario A) and depends on the Montreal ridings (−.008, p = .249, without them).
β₁ keeps its reading (inconclusive) in every row, including the urban slope in row 14 (.021; 95% CI −.005 to .048).

## Additional checks

These checks were added after the tests above (Tables A5 to A7).
The main model, its estimates and the verdicts on H1a and H1b stay as they are; the verdict on H3 rests on checks 2 and 3 (inconclusive).
They use the same OLS, controls, province fixed effects and riding clusters as the main models unless the paragraph says otherwise.
The new distances (to the nearest middle-quartile community, and which community is nearest, for the clustering) come from the Elections Canada riding centroids, as the scenario distances do, not from the Statistics Canada centroids behind the main distances.
The two sets of centroids differ by more than .5 km on at least one distance in 100 of the 334 ridings.

**Four checks disagree with the analysis plan's reading of the main model, H3 for β₄.**
The regional slopes of β₄ are not equal (F(4, 333) = 10.98, p < .001; under scenario A, F(4, 333) = 2.74, p = .029): British Columbia's is +.033 and Quebec's −.041, both outside the band, on opposite sides; under scenario A British Columbia's stays there and Quebec's is zero (+.0005).
With standard errors clustered by nearest well-off community (86 clusters), the 90% interval of β₄ is −.030 to .009, no longer inside ±.027, so the H3 rule gives "inconclusive"; this is the standard error on which the verdict rests.
Leaving out one province at a time, three of ten runs give another reading: "inconclusive" without Ontario, and the H1a rule without Alberta or without British Columbia.
With distance to the nearest reserve of any kind in the model, β₄ meets the H1a rule; this is row 4, already in Table A2.
The distance bins also do not reproduce the log slope's shape (item 4).

**1. Which reserve.**
In the row 4 model, the coefficient on log distance to the nearest reserve of any kind is +.019 (SE .007; 95% CI .004 to .033; p = .010), and β₄ is −.023 (95% CI −.040 to −.005), as in Table A2.
Each holding the other constant, a greater distance from any reserve goes with a higher score, and a shorter distance from a well-off reserve with a higher score.
In the West, the same coefficient is −.012 (95% CI −.041 to .016; p = .402).
The two distances overlap: for 60.1% of respondents (7,802 of 12,990; 188 of 334 ridings) the nearest reserve of any kind is a well-off one.
The two log distances correlate at .73 across respondents and across ridings.
Among the three log distances alone, the variance inflation factors are 2.19 (well-off), 1.21 (poor) and 2.49 (any); in the full row 4 model, with the controls and province dummies, they are 3.03, 5.05 and 3.41.
For the placebo, the middle quartile is the 284 scored communities with a CWB between 50 and 65 (against 175 well-off and 167 poor, of 626 scored).
Added to M1, log distance to the nearest middle-quartile community has a coefficient of −.004 (SE .006; 95% CI −.016 to .008; p = .484), and β₄ is −.010 (95% CI −.026 to .006; 90% CI −.023 to .003).
In place of the well-off distance, it is −.007 (95% CI −.018 to .004; p = .214).
With all distances taken from the Elections Canada centroids, so that the geometry is the same for all three, the numbers barely move: M1's β₄ is −.011 (95% CI −.026 to .005), the middle-quartile coefficient is −.004 (p = .521) added and −.007 (p = .218) alone.
The middle-quartile distance has β₄'s sign and about two-thirds of its size, and neither is distinguishable from zero, so the placebo does not separate well-off reserves from middling ones.

**2. One slope or several.**
With β₄ estimated by region in one model, the slopes are −.015 in the Atlantic provinces (95% CI −.044 to .015; 765 respondents, 31 ridings), −.041 in Quebec (−.054 to −.028; 3,878, 78), −.003 in Ontario (−.025 to .018; 4,611, 121), +.014 in the Prairies, Manitoba included (−.006 to .035; 2,321, 62), and +.033 in British Columbia (.014 to .052; 1,415, 42).
The joint Wald test of equal slopes rejects (F(4, 333) = 10.98, p < .001).
Holm-adjusted over the five slopes, the p-values are below .001 for Quebec and .003 for British Columbia, and at least .496 for the other three.
Nothing in the analysis plan asked for this split, so it is a pattern, not a finding; it is also one of the reasons why H3 is inconclusive.
We put it through the two checks that the other patterns had (Table A7).
*What survives both checks: the slopes differ, and British Columbia's is positive.*
Under scenario A, equal slopes are still rejected, less clearly (F(4, 333) = 2.74, p = .029), and British Columbia's slope is +.033 (95% CI .014 to .052; p < .001; Holm p = .003).
Without the 34 Montreal ridings, equal slopes are rejected (F(4, 299) = 8.01, p < .001), and British Columbia's slope is +.036 (.018 to .055; p < .001; Holm p < .001).
British Columbia's slope keeps its sign and its significance at .05 under both, so it carries no label.
*What does not survive scenario A: the Quebec slope.*
It is −.029 without the Montreal ridings (95% CI −.044 to −.014; p < .001; Holm p < .001), but +.0005 under scenario A (−.028 to .029; p = .974; Holm p = 1.000).
By the classification rule, the Quebec slope is classification-sensitive: it depends on not counting the 12 unscored communities, two of them next to Montreal, as well-off; it does not depend on the Montreal ridings.
With riding clusters, the slopes in the Atlantic provinces, Ontario and the Prairies have intervals that include zero in all three runs (Holm p at least .290).
With standard errors clustered by nearest well-off reserve, as for the H3 verdict, the reading is the same: equal slopes are rejected in the main run (F(4, 85) = 10.86, p < .001), without Montreal (F(4, 85) = 7.49, p < .001) and under scenario A (F(4, 89) = 3.54, p = .010); British Columbia's slope has a Holm p of .003, .001 and .005 in the three runs; Quebec's has one of 1.000 under scenario A.
One slope moves: the Prairies' interval then excludes zero in the main run (95% CI .0001 to .029; Holm p = .145) and without Montreal (.003 to .032; Holm p = .0496), but not under scenario A (−.002 to .034; Holm p = .295).
These clusters are few within a region (25 in British Columbia, 13 in Quebec, 10 in the Prairies in the main run), so these standard errors are a check, not a replacement.
Leaving out one province at a time, β₄ runs from −.018 (without British Columbia; 95% CI −.034 to −.003; p = .017) to +.012 (without Quebec; 95% CI −.0001 to .024; p = .052).
The rule gives H3 in seven of the ten runs: the six where β₄ stays between −.011 and −.010, and the run without Quebec; "inconclusive" without Ontario (−.016; 90% CI −.030 to −.002); and the H1a rule without Alberta (−.017; 95% CI −.032 to −.001) and without British Columbia.
In Quebec alone, β₄ is −.036 among French respondents (95% CI −.051 to −.022; 3,208 respondents, 78 ridings) and −.052 among English respondents (95% CI −.101 to −.003; 670 respondents, 68 ridings); the French − English difference, from one Quebec model with both distances interacted with language, is +.010 (95% CI −.046 to .066; p = .716).
Within Quebec the slope does not differ by language; but 78% of English-speaking Quebec respondents live in a Montreal riding, against 42% of French-speaking ones, so this split cannot separate language from Montreal.
(Within Quebec, β₁ among English respondents is −.096, p = .003; in Quebec β₁ is a 200–500 km gradient and no test.)

**3. How many exposures.**
The 334 ridings share 86 distinct nearest well-off communities, and the 90 Western ridings share 30 distinct nearest poor communities (33 nearest well-off ones).
These identities come from the Elections Canada centroids.
Where the stored nearest reserve of any kind is the well-off one (188 ridings), the name matches in 184.
The identity is uncertain in 25 ridings (817 respondents) for the well-off side and in 8 Western ridings (266 respondents) for the poor side: there, the gap to the second-nearest community is less than twice the gap between the two centroid files.
In the between-riding regression (riding means on the two distances, the riding means of the controls and province fixed effects; heteroskedasticity-robust SEs), weighted by riding n, β₄ is −.012 (95% CI −.027 to .003; 90% CI −.024 to .001: inside the band) and β₁ in the West is .012 (95% CI −.008 to .033).
Unweighted, β₄ is +.001 (95% CI −.010 to .012) and β₁ in the West .008 (95% CI −.011 to .027).
In the West's between-riding regression, weighted, the Western β₄ is +.013 (95% CI −.012 to .038; p = .307), against +.023 (p = .019) in M2.
With SEs clustered by nearest well-off community (the main models keep riding clusters), β₄'s SE goes from .008 to .012: 95% CI −.034 to .013, 90% CI −.030 to .009, which the rule reads as "inconclusive": the verdict on H3.
In the West, clustered by nearest poor community (30 clusters), β₁'s SE goes from .011 to .014 (95% CI −.022 to .035: inconclusive), and the Western β₄ keeps p = .004 (p = .007 with 33 clusters by nearest well-off community).
Thirty and 33 clusters are inside the 20–50 zone where Cameron and Miller (2015) place the start of unreliable cluster-robust SEs.

**4. Distance bins.**
Both distances enter as bins (0–25, 25–50, 50–100 km), with 100 km or more as the reference; a positive coefficient on a near well-off bin is H1a's direction, the opposite sign to β₄.
Nationally, against the 1,511 respondents (55 ridings) 100 km or more from a well-off community, the bins are +.001 at 0–25 km (95% CI −.035 to .038; 3,094 respondents, 71 ridings), −.003 at 25–50 km (−.032 to .026; 2,418, 67) and −.031 at 50–100 km (−.059 to −.004; p = .025; 5,967, 141).
No near bin scores higher than the far one, so the bins show nothing in H1a's direction.
But they do not reproduce the log slope either: the bins within 50 km are flat against the far bin, and the one bin that differs, 50–100 km, scores .031 lower than respondents 100 km or more away (95% CI −.059 to −.004), a point estimate larger than the band allows over that span.
In the West, the poor-side bins are −.005 at 0–25 km (95% CI −.052 to .041; 180 respondents in 7 ridings, thin), +.004 at 25–50 km (−.036 to .045; 576, 15) and +.009 at 50–100 km (−.028 to .046; 1,724, 40), against 775 respondents (28 ridings) 100 km or more away: no gradient.
The Western well-off bin at 0–25 km is −.064 (95% CI −.117 to −.010; p = .020; 1,765 respondents, 40 ridings), against 417 respondents (19 ridings) 100 km or more away: in line with the positive Western β₄.

**5. Manitoba.**
With Manitoba added to the West (N = 3,736; 104 ridings; Manitoba 481 respondents in 14 ridings), β₁ is .006 (SE .010; 95% CI −.014 to .027; p = .537), the M2 verdict ("inconclusive"); the Western β₄ is +.021 (p = .025).
The SD of the log distance to the nearest poor community among Manitoba respondents is .17 (.21 across its ridings), against .60 in Saskatchewan, .50 in Alberta and .69 in British Columbia, which is why it was left out of the West.

**6. Row 2 with cluster-robust SEs.**
With CR1 standard errors clustered by riding (the random-intercept estimate is reproduced exactly by OLS on quasi-demeaned data, and the cluster-robust SE is taken from that fit), β₄ is −.002 (SE .006 against a model-based .005; 95% CI −.014 to .011; 90% CI −.012 to .009: H3) and β₁ in the West .006 (SE .010 against .011; 95% CI −.014 to .027: inconclusive).
The estimate moves from −.011 because the random-intercept estimator weights ridings almost equally (weight 1/(σ²ᵤ + σ²ₑ/n), with σ²ₑ/σ²ᵤ = 42, about the mean riding n of 39), while OLS weights them by their number of respondents: the between-riding β₄ is −.012 weighted by riding n, −.004 with the random-intercept weights and +.001 unweighted.

**7. Holm adjustment.**
For information, Holm-adjusted over the three subgroup patterns: French β₄ p from .0000017 to .0000051, the urban slope of β₄ from .018 to .037, the Western β₄ from .019 to .037; all three stay below .05.
They remain patterns, not findings; the five regional slopes are a family of their own, adjusted in item 2.

**8. Power and the band.**
At 80% power and two-sided .05, the minimum detectable β₄ is .022 per log unit (SE .0077), below the band of .027; the minimum detectable β₁ in the West is .030 (SE .0107), above it.
Both use riding-clustered standard errors; with standard errors clustered by nearest reserve they are .034 and .041, both above the band.
The band of ±.027 per log unit allows a predicted difference of .132 between the nearest riding (2 km from a well-off community, log 1.18) and the farthest (432 km, log 6.07), against .030 between the first and third quartiles of respondents; the minimum detectable β₄ over the same range is .106.
In the West, the minimum detectable β₁ amounts to .103 between the nearest riding (10 km from a poor community) and the farthest (336 km).
The 90% interval of the West β₁, −.011 to .024, lies inside ±.027; the analysis plan sets no such test for β₁, so this is information and the verdict stays "inconclusive"; with reserve-level clusters that interval is −.017 to .031, outside the band.

**Does each check agree with the analysis plan's reading of the main model (H3 for β₄, inconclusive for β₁)?**
- Nearest reserve of any kind (1): **disagrees**, as row 4 already did: with it in the model, β₄ meets the H1a rule.
- Middle-quartile placebo (1): **does not discriminate**: same sign as β₄, smaller, not significant; it neither supports nor rules out "which reserve".
- Regional slopes (2): **disagrees**: equal slopes are rejected, in the main run and under scenario A; British Columbia's slope lies outside the band in both; Quebec's does, on the other side, in the main run only (classification-sensitive).
- Leave one province out (2): **disagrees in three of ten runs** (without Ontario: inconclusive; without Alberta or British Columbia: the H1a rule).
- Quebec by language (2): **agrees with no language difference in Quebec**: the French pattern is a Quebec pattern, which this split cannot separate from Montreal.
- Between-riding regressions (3): **agrees** for β₄ (inside the band) and β₁ (inconclusive); the Western β₄ is not significant there.
- Clustering by nearest reserve (3): **disagrees for β₄**: the 90% interval leaves the band, and the H3 verdict follows it; **agrees for β₁** (inconclusive).
- Distance bins (4): **agrees in part**: no near bin shows H1a's direction and there is no poor-side gradient, but the national well-off bins do not follow the log slope (flat within 50 km, lower at 50–100 km than beyond 100 km).
- Manitoba (5): **agrees** (β₁ inconclusive).
- Row 2 with cluster-robust SEs (6): **agrees** (H3; β₁ inconclusive).
- Holm (7): **agrees**: the patterns stay below .05 and stay patterns.
- Power (8): **limits both sides**: with riding clusters β₄ can detect the band's size and β₁ cannot; with reserve clusters neither can.

---

## Notes for him (not part of the section)

### Numbering and files (2026-12-15)

Figures and tables are numbered in order of first mention in 04b, then 05; body and appendix follow his figure rules of 2026-12-14.
The numbers live in the text only: no figure file carries its number, so reordering needs no rerun.

| Number | File | First cited |
|---|---|---|
| Table 1 | hypotheses, coefficients and decision rules (in 04b) | 04b, Design |
| Table A1 | `t1_main_models.md/.tex/.csv` | 05, Results |
| Table A2 | `t2_robustness.md/.csv` (with the row 14 urban-slope lines) | 05, Robustness |
| Table A3 | `t06_patterns_conditions.csv` (French, English and Western β₄ without Montreal and under scenario A) | 05, Results |
| Table A4 | `t05_row14_conditions.csv` (urban and rural slopes, same conditions) | 05, Robustness |
| Table A5 | `t07_review_checks.csv` (coefficients of the additional checks) | 05, Additional checks |
| Table A6 | `t07_review_quantities.csv` (their other quantities) | 05, Additional checks |
| Table A7 | `t08_regional_conditions.csv` (regional slopes of β₄: main run, without Montreal, scenario A; Holm over the five; test of equal slopes) | 05, Additional checks |
| Figure 1 | `u18_map_ridings_reserves` | 04b, Data |
| Figure 2 | `u19_outcomes_violin` | 04b, Variables |
| Figure 3 | `u13_main_coefficients` (β₄ in M1 with both intervals: riding and nearest-reserve clusters) | 05, Results |
| Figure 4 | `u15_predicted_privilege` | 05, Results |
| Figure A1 | `u10_montreal` | 04b, Sample |
| Figure A2 | `u02_privilege_items` | 04b, Variables |
| Figure A3 | `u16_privilege_scree` (with parallel analysis) | 04b, Variables |
| Figure A4 | `u17_privilege_loadings` (α .84, λ₁ 2.29) | 04b, Variables |
| Figure A5 | `u12_discrimination_item` | 04b, Variables |
| Figure A6 | `u11_survey_language` | 04b, Variables |
| Figure A7 | `u20_distances_violin` | 04b, Variables |
| Figure A8 | `u05_q1_by_province` | 04b, Variables |
| Figure A9 | `u07_urban_rural` | 04b, Variables |
| Figure A10 | `u08_controls` (still shows the retired age panel) | 04b, Variables |
| Figure A11 | `u21_age_violin` | 04b, Variables |
| Figure A12 | `u09_robustness_controls` | 04b, Variables |
| Figure A13 | `u14_robustness_coefficients` (with the row 14 urban slope) | 05, Robustness |

- Tables A3 to A7 got their numbers on 2026-12-15; they are still CSV files, to be typeset at assembly. The minimum detectable effects with reserve clusters are in the log only.
- File names keep "privilege" (u02, u15, u16, u17): only the labels changed.
- **Retired:** u01 and u03 (replaced by u19), u04 and u06 (by u20), the age panel of u08 (by u21). Bars stay for categorical variables; u05 is already a boxplot.
- No interaction plot; row 14 is shown as rural and urban slopes in u14.

### Where the checks come from

- **Row 13 and the Western β₄ under scenario A and without Montreal:** `t06_patterns_conditions.csv`. **Row 14:** `t05_row14_conditions.csv`.
- **"Additional checks"** are fixes 1 (item 1), 11 (2), 16 (3), 17 (4), 18 (5), 20 (6), 26 (7) and 10 (8) of `08_review_and_journal.md` §3, run 2026-12-15: `t07_review_checks.csv` (coefficients) and `t07_review_quantities.csv` (everything else). Station 8 gave 60.3% and 189 of 335 ridings for item 1, on a different count of ridings. The StatCan centroids behind the main distances are not on this machine.
- **Rerun check.** After adding this block, `stations/05_results.R` was rerun with the one command: every earlier table in `stations/tables/` is byte-identical, the log only gains lines (261 added, none changed), and all 21 figure PDFs render pixel-identical to the committed ones (`pdftoppm` at 100 dpi, `compare -metric AE` = 0 on every page) and were restored.

### Verdicts (2026-12-15)

| Hypothesis | Verdict in the paper | What the dated plan's §5 rules give |
|---|---|---|
| H1a | not supported | not supported (β₄ = −.011, 95% CI −.026 to .005) |
| H3 | **inconclusive** (reserve-clustered 90% CI −.030 to .009, outside ±.027; slopes unequal across regions; 3 of 10 leave-one-province-out runs differ) | supported, classification-sensitive (riding-clustered 90% CI −.023 to .002, inside ±.027; holds without Montreal; sign changes under scenario A, still inside the band) |
| H1b | not supported, inconclusive, underpowered (MDE .030) | not supported (inconclusive; β₁ = .007, 95% CI −.014 to .028) |

`t03_verdicts.csv`, the log's "VERDICTS" block and the "Rule gives" column of Table A2 still print the plan's reading ("H3 supported"), on purpose: the rule in the script is the dated plan's and was not changed.

### Departures from the plan
1. **Row 13, French N = 3,349, not 3,350.** `fixest` drops one fixed-effect singleton before estimating: Saskatchewan has a single French respondent (`table(fre$prov)` in the log). All other model Ns equal the sample Ns.
2. **Riding centroids corrected 2026-12-14, before the discussion was stamped.** The whole-riding centroid of Halifax (12005; Sable Island pulls it into the Atlantic) and of Flamborough–Glanbrook (35030; it wraps around Hamilton) lies outside the riding. Both are moved inside (`R/02e_centroids_fix.R`; diagnosis in `stations/notes/centroids_check.md`): Halifax's distance to the nearest well-off reserve goes from 36.8 to 16.3 km, Flamborough–Glanbrook's from 25.6 to 26.5 km. Scenario A/B distances use the same two points. Every other riding is unchanged. Before → after, rerun of `stations/05_results.R`:

| Coefficient | Before: b [95% CI] | After: b [95% CI] | N |
|---|---|---|---|
| M1 β₄ (verdict, H1a/H3) | −.011 [−.026, .004] | −.011 [−.026, .005] | 12,990 |
| M2 β₁ (verdict, H1b) | .007 [−.014, .028] | .007 [−.014, .028] | 3,255 |
| M3 β₄ (thermometer) | −.002 [−.009, .005] | −.002 [−.009, .005] | 12,262 |
| M4 β₁ (thermometer, West) | .002 [−.024, .027] | .002 [−.024, .027] | 3,075 |

At four decimals M1 β₄ moves from −.0107 (95% upper bound .0044) to −.0106 (.0045); the 90% interval, −.0233 to .0020, becomes −.0233 to .0021, still inside the ±.027 band. Verdicts unchanged; robustness verdicts identical in all 39 rows (14 "H3 supported" before and after); sample Ns unchanged. Other numbers in the text that moved at three decimals (corrected in place, 2026-12-14, second pass): M1 β₄ p .166 → .169; row 1 β₁ p .729 → .731; without Montreal β₄ −.004 [−.017, .009] → −.003 [−.016, .010]; scenario A β₄ 90% upper .018 → .019; row 5 β₄ 95% upper .009 → .010; row 7 β₄ 95% upper .000 → .001, p .052 → .059; row 11 β₄ −.004 → −.003; row 14 urban–rural difference p .030 → .031, urban slope −.018 → −.017 (p .017 → .018; 90% CI −.030 to −.006 → −.029 to −.005, the old upper bound was already a rounding slip). Every other p-value change is in the third decimal of tables only (`t02`, `t04`). The u18 map and the scenario A/B distances still use the Elections Canada (water-inclusive) centroids in the other ~85 coastal ridings: see the note.

3. **H2 dropped, 2026-12-15 (his call), after the tests were run.** The plan (§1, §5) names it as the rival to H1b on the same coefficient, β₁ in the West. That coefficient is still reported and reads the same (inconclusive). Disclosed in 03 and 04b.
4. **CWB year.** The plan (§2) says "CWB 2021, filled with 2016 then 2011"; the code has always taken 2016, then 2021, then 2011 (586, 32 and 8 of the 626 scores). The text is corrected; the distances, and so every result, are the same.

5. **H3's standard errors, 2026-12-15 (call of that day), after the tests were run.** The plan clusters by riding (§4) and gives "H3 supported". The verdict now rests on SEs clustered by nearest well-off reserve (86 clusters), and is "inconclusive". Reason: ridings that share a nearest reserve share the exposure, and a top referee requires SEs at the level where exposure varies. For the national β₄ the SE goes from .008 to .012, so the change can only weaken our claim. Not so everywhere: the Western β₄'s SE goes down (.010 to .007). This brings back, for this verdict, the reserve clustering that his rule of 2026-12-12 removed. Disclosed in 03 and 04b.
6. **Checks that count towards a verdict, 2026-12-15.** The plan (§5) says that robustness rows change no verdict, and the rows still do not. The regional test and the leave-one-province-out runs are not in the plan; they are given as reasons for "inconclusive", beside the clustering, which is enough for it alone.
7. **H3's wording and the outcome's name, 2026-12-15.** "Not associated" became "no association larger than the smallest one of interest"; "perceived privilege" became "Indigenous resentment". No number depends on either.

### Choices made where the plan is silent
- **Row 12** is run on the main sample (all three items answered), so only the scale changes; respondents who answered `favors` and `deserve` but not `col` are not added. His call, 2026-12-13.
- **Row 7** requires all four items (as `scratch/09`), hence the small N (3,324; West 806). His call, 2026-12-13.
- **Row 14** is judged on the urban slope, so the text gives the stricter count, **10 of 14**. Judged on the rural slope it would be 11 of 14; the script prints both. His call, 2026-12-13.
- **National β₁ under scenario B** is +.029 (95% CI .019 to .038; p < .001), which would meet the H1b rule; it is not a verdict coefficient (the test is in the West, where B leaves β₁ at .007), and it is in `t02_condition_runs.csv`.
- **Row 1** is compared with the M2 verdict for information; both are inconclusive.
- **Confidence intervals** are `fixest`'s t-based intervals (df = ridings − 1), 95% and 90%.
- **"Classification-sensitive"** is set by a change of sign *or* of significance at .05 under scenario A (β₄) or B (β₁), as §5 says. For β₄ only the sign changes (−.011 to +.006, neither significant).
- **Figure u15**'s band is the 95% CI of the slope only, centred at the mean distance (province fixed effects are averaged, so there is no intercept uncertainty to add). His call, 2026-12-13.
- **Row 2** is fit with `lme4::lmer` (REML), as the plan names. `lmer` gives no p-values, so its p-values and intervals are Wald (normal) from the model-based SEs, which are not clustered. Both models converged without warnings. Its β₄ and β₁ equal the earlier `nlme::lme` estimates to five decimals; at three decimals only β₁'s p (.584 to .583) and upper 95% bound (.029 to .028) moved (the earlier values are in the log of commit 156e14a), and no verdict changed.

### Numbers he may want next to the text (from the log)
- Mean resentment .432 (SD .299); Q4 distance interquartile range 28 to 87 km (log 3.36 to 4.47); West Q1 distance 10 to 336 km.
- Multilevel model (`lmer`), national: riding intercept SD .043, residual SD .281.

### Third batch (2026-12-15): the regional split under scenario A, loose ends

- **The regional split stays the lead pattern, stated as what survives:** equal slopes rejected in the main run and under scenario A; British Columbia's slope holds; Quebec's is classification-sensitive. Same wording in 06 and 07.
- **New table:** `t08_regional_conditions.csv` (Table A7), written by the block of `05_results.R` that used to print to the log only. The script stops if its main run does not reproduce the slopes and the Wald F of Tables A5 and A6. No estimate changed. It also has every slope and test with SEs clustered by nearest well-off reserve, added because the stand-alone reader of 07 asked whether the split survives the clustering that moved H3: it does (under scenario A, p = .010 instead of .029).
- **Figure 3 redrawn:** β₄ in M1 now has both intervals, riding-clustered (black) and nearest-reserve-clustered (grey, 90% CI −.030 to .009), with the band.
- **Table A1, LaTeX version:** its stars used `fixest`'s default thresholds (.1, .05, .01); they now use the Markdown version's (.05, .01, .001), printed in its note. All 28 coefficient cells carry the same stars in both files (compared by script). The Western β₄ (p = .019) goes from two stars to one.
- **Rerun.** Every other table is byte-identical; the log changes in the regional block (one heading, and the reserve-clustered slopes added); every figure PDF except u13 renders pixel-identical and was restored.

### Second batch (2026-12-15): rename, H3 inconclusive

- **Calls recorded:** outcome renamed Indigenous resentment; H3 restated and its verdict "inconclusive"; the regional split is the lead pattern (06, 07), not a finding; α is the raw one (.84495, given as .84).
- **Scripts.** `05_results.R`: labels and notes, plus two blocks that printed to the log only (regional slopes under the two conditions with Holm over five, in Table A7 since the third batch; minimum detectable effects with reserve clusters). `05b_figures.R`: labels, raw α, and u02 and u12, whose code moved here from `scratch/17_univariate.R` because they carried the old name. With the old labels the moved code gave the committed u02 and u12 pixel for pixel. Rerunning `scratch/17` would bring the old labels back.
- **Rerun.** No estimate changed. Tables that moved, in labels, titles or notes only: `t01_key_coefficients.csv`, `t1_main_models.md/.csv/.tex`, `t2_robustness.md`. Figures that changed, in labels or captions only: u02, u12, u13 (its caption now gives the reserve-clustered interval), u15, u16, u17, u19. u14, u18, u20 and u21 render pixel-identical and were restored.
- **The Quebec half of the lead pattern does not survive scenario A** (−.041 to +.0005). It had not been checked before; it is in item 2 of the additional checks, and 06 and 07 say it.
- The Holm p-values that existed (item 7) cover the French, urban and Western patterns, not the regional slopes; the regional ones are new.

### Mechanical fixes (2026-12-15)
- `08_review_and_journal.md`, fixes 4, 7, 8, 9 and 25, and his call to drop H2. No estimate changed.
- **Scripts:** labels only. The rule for β₁ now prints "opposite to H1b" where it printed "H2 supported"; one line of `t07_review_checks.csv` has it (β₁, English-speaking Quebec). `05b_figures.R` has no standalone run, so the whole script was rerun: the only tables that moved are `t07_review_checks.csv` (that label), `t1_main_models.md` (title, note) and `t2_robustness.md/.csv` (title, note, row labels); every other table is byte-identical. u13, u14, u16, u17 and u18 changed in their labels and captions only; u15, u19, u20 and u21 render pixel-identical and were restored.
- **u18** now says 335 federal ridings, 334 of them in the main sample: the map draws all 335.
- **"−.000"** (row 13, English, 90% lower bound) is −.00006, written −.0001; `t2_robustness` still prints −0.000 at three decimals.
- The wording of "Additional checks" lost its project references; no number or reading in it changed.

### Decisions (his calls, 2026-12-15)
- Row 13 (both languages) and the Western β₄ run under scenario A and without the Montreal ridings, the checks row 14 had: a check on the patterns, not a new row, in `t06_patterns_conditions.csv` and the log; the script's self-check confirms the main condition reproduces row 13 and the Western β₄ exactly, and that scenario A reproduces the M2 β₄ already in `t02_condition_runs.csv`. Nothing else in the script's output moved (every other table byte-identical; all 21 figure PDFs render pixel-identical to the committed ones and were restored).
- French β₄: −.036 (p < .001) main, −.027 (p = .002) without Montreal, −.011 (p = .419) under A: classification-sensitive, not Montreal-dependent. English β₄: +.010 (p = .102) main, +.010 (p = .093) without Montreal, +.012 (p = .043) under A: classification-sensitive by the significance test, H3 in all three. Western β₄: +.023 (p = .019) main, +.023 (p = .010) under A: no label.
- Labels added to rows 13 and 14 in the robustness summary; no verdict changed and the count stays 10 of 14. The Western β₄ is not a robustness row, so it is labelled where it is reported (H1b paragraph).
- The Western β₄ p was printed as .020; the script gives .0195, so .019 (corrected in place).

### Decisions (his calls, 2026-12-14)
- Row 14 run under scenario A and without the Montreal ridings (call 3 on station 7), before he stamps the conclusion: a check on row 14, not a new row, in `t05_row14_conditions.csv` and the log; nothing else in the script's output moved. The urban slope of β₄ (−.017, p = .018) is −.008 (p = .249) without Montreal and +.003 (p = .705) under A: classification-sensitive by the §5 test and dependent on the Montreal ridings. Scenario B was not run for row 14 (not asked; B is the β₁ test, and the β₁ urban slope is inconclusive in all three runs).
- Row 14 urban slope added as its own lines to Table 2 and to u14, so they match the text (added after the counts, so the counts are unchanged).
- Row 2 keeps Wald p-values (no `lmerTest`).

### Decisions (his calls, 2026-12-13)
1. **Row 2 uses `lme4::lmer`**, as the plan says (riding random intercepts, province fixed effects, same covariates). `lme4` was installed in the R user library on swamp; the whole script was rerun with the one command. The `nlme` departure is removed. No verdict changed, so the count stays 10 of 14.
2. **Robustness count: the stricter count, 10 of 14**, with row 14 judged on the urban slope; the four rows that differ (4, 7, 13 French, 14 urban slope) are named with their coefficients.
3. **Kept as they are:** row 12 on the main sample; row 7 requiring all four items; the u15 band showing the slope's uncertainty only.
