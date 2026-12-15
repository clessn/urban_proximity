# Station 5 · Results (DRAFT, 2026-12-13)

*DRAFT for him to rewrite. AI-drafted; states results only, one sentence per line. Every number below is printed by the script and is in `stations/tables/05_results_log.txt` or the tables beside it.*

**Rerun everything (from the project root):**
`Rscript stations/05_results.R > stations/tables/05_results_log.txt 2>&1`
(about 20 seconds; writes `stations/tables/` and `stations/figures/u13`–`u21`; u16–u21 come from `stations/05b_figures.R`, sourced at the end).

Plan run: `stations/04c_analysis_plan.md` (dated and revised 2026-12-12). Hypotheses: `stations/03_hypotheses.md` v2.
Tables: `t1_main_models.md/.tex/.csv` (main table), `t2_robustness.md/.csv` (14 rows), `t02_condition_runs.csv` (Montreal, A, B for M1–M4), `t05_row14_conditions.csv` (row 14 without Montreal and under A), `t06_patterns_conditions.csv` (row 13 and the Western β₄ without Montreal and under A), `t00_sample_check.csv`.
Figures: `u13_main_coefficients`, `u14_robustness_coefficients`, `u15_predicted_privilege` (PDF + PNG).

---

## Samples

Every sample count matches §3 of the plan: main sample 12,990 respondents in 334 ridings; thermometer 12,262; West 3,255 in 90 ridings; without Montreal 11,109 (the 34 Montreal ridings hold 1,881 respondents); English 9,640; French 3,350 (3,208 in Quebec, 142 elsewhere).
The mean of the perceived-privilege scale is .432 (SD .299) in the main sample and .478 in the West.

## Results (draft text)

Table 1 reports the four main models, and Figure u13 shows the two distance coefficients from each.

**H1a and H3 (well-off side, β₄ in M1).**
In the national model, each additional log unit of distance to the nearest well-off reserve is associated with a perceived-privilege score lower by .011 (SE .008; 95% CI −.026 to .005; p = .169).
The 95% interval includes zero.
The 90% interval, −.023 to .002, lies entirely inside the band of ±.027 set in the plan.
By the decision rule, H3 is supported and H1a is not.
Without the 34 Montreal ridings, β₄ is −.003 (95% CI −.016 to .010; 90% CI −.014 to .007), inside the band, so the verdict holds without Montreal.
Under scenario A, where the 12 unscored communities count as well-off, β₄ is +.006 (95% CI −.009 to .021; 90% CI −.006 to .019), still inside the band.
Because the sign of β₄ changes under scenario A, the verdict carries the label "classification-sensitive".
Under scenario B, β₄ is −.005 (95% CI −.016 to .006).

**H1b and H2 (poor side, β₁ in M2, West).**
In the Western model, each additional log unit of distance to the nearest poor reserve is associated with a perceived-privilege score higher by .007 (SE .011; 95% CI −.014 to .028; p = .527).
The 95% interval includes zero, so neither H1b nor H2 is supported: the result is inconclusive.
Under scenario B, where the 12 unscored communities count as poor, β₁ in the West is .007 (95% CI −.013 to .027), with the same verdict; sign and significance do not change, so no classification label applies.
The West contains no Montreal riding, so the Montreal rule applies trivially.
In the same Western model, β₄ is +.023 (SE .010; 95% CI .004 to .042; p = .019).
Under scenario A, the Western β₄ is +.023 (SE .009; 95% CI .006 to .040; 90% CI .008 to .037; p = .010; `t06_patterns_conditions.csv`), the same sign and significance, so no classification label applies; the West contains no Montreal riding, so the Montreal check applies trivially.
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
Figure u15 shows predicted perceived privilege across the observed range of each distance, from M1 for the well-off side and M2 for the poor side, with other covariates at their means.

## Robustness (Table 2, Figure u14)

The fourteen rows of the plan are reported in order; each applies the same decision rule for information, and none changes a verdict.
β₄ is from the national model and β₁ from the Western model unless stated.

**Row 1.** In the national sample (M1), β₁ is .003 (95% CI −.013 to .018; p = .731), inconclusive by the H1b/H2 rule, the same as in the West.

**Row 2.** In a multilevel model with riding random intercepts (`lme4::lmer`), β₄ is −.002 (95% CI −.012 to .008; 90% CI inside the band: H3) and β₁ is .006 (95% CI −.016 to .028: inconclusive).
Same verdicts.

**Row 3.** Without province fixed effects, β₄ is −.002 (95% CI −.015 to .012: H3) and β₁ is .001 (95% CI −.018 to .020: inconclusive).
Same verdicts.

**Row 4.** With the log distance to the nearest reserve of any kind added, β₄ is −.023 (95% CI −.040 to −.005; p = .012; 90% CI −.037 to −.008, not inside the band), which meets the H1a rule; β₁ is .011 (95% CI −.013 to .036: inconclusive).
The β₄ verdict differs.

**Row 5.** PES-weighted, β₄ is −.006 (95% CI −.021 to .010: H3) and β₁ is −.002 (95% CI −.024 to .021: inconclusive).
Same verdicts.

**Row 6.** Keeping respondents with one or two items (N = 14,062; West 3,531), β₄ is −.011 (95% CI −.025 to .003: H3) and β₁ is .009 (95% CI −.011 to .028: inconclusive).
Same verdicts.

**Row 7.** On the four-item scale (asked of a CPS subsample: N = 3,324 nationally, 806 in the West), β₄ is −.020 (95% CI −.041 to .001; p = .059; 90% CI −.037 to −.003, not inside the band: inconclusive) and β₁ is −.014 (95% CI −.058 to .030: inconclusive).
The β₄ verdict differs.

**Row 8.** Item by item, β₄ is −.008 (favours), −.012 (deserve) and −.011 (colonialism), each with a 90% interval inside the band (H3); β₁ is −.005, .013 and .012, each with a 95% interval that includes zero (inconclusive).
Same verdicts.

**Row 9.** With income and left-right self-placement added (N = 11,320; West 2,898), β₄ is −.010 (95% CI −.022 to .002: H3) and β₁ is .002 (95% CI −.014 to .019: inconclusive).
Same verdicts.

**Row 10.** With each distance alone in the model, β₄ is −.010 (95% CI −.026 to .005: H3) and β₁ is .017 (95% CI −.005 to .039; p = .121: inconclusive).
Same verdicts.

**Row 11.** With the two distances and province fixed effects and no other control, β₄ is −.003 (95% CI −.020 to .013: H3) and β₁ is .008 (95% CI −.012 to .028: inconclusive).
Same verdicts.

**Row 12.** On the two-item scale without `pes21_ab_col`, β₄ is −.010 (95% CI −.026 to .005: H3) and β₁ is .004 (95% CI −.017 to .025: inconclusive).
Same verdicts.

**Row 13.** Among English respondents (N = 9,640), β₄ is +.010 (95% CI −.002 to .022; 90% CI −.000 to .020, inside the band: H3); among French respondents (N = 3,349), β₄ is −.036 (95% CI −.050 to −.022; p < .001; 90% CI −.048 to −.024, not inside the band), which meets the H1a rule.
National β₁ is −.004 (English) and .002 (French), both inconclusive.
The β₄ verdict differs among French respondents.

**Row 13 under scenario A and without Montreal** (a check on row 13, not a new row; `t06_patterns_conditions.csv`; same model, controls, fixed effects and clustering, with the condition runs of the main models).
Without the 34 Montreal ridings, 1,992 French respondents remain (the 1,358 in Montreal ridings are dropped), in 94 ridings: 1,850 in Quebec and 142 elsewhere (66 in Ontario, 50 in New Brunswick, 10 in Alberta, 8 in Manitoba, 5 in British Columbia, 2 in Nova Scotia, 1 in Saskatchewan); the model drops the Saskatchewan respondent as a fixed-effect singleton (N = 1,991; 93 ridings).
Among them, β₄ is −.027 (SE .009; 95% CI −.045 to −.010; 90% CI −.042 to −.013; p = .002), which meets the H1a rule, and β₁ is .001 (95% CI −.023 to .025; p = .930).
Under scenario A, among French respondents (N = 3,349), β₄ is −.011 (SE .014; 95% CI −.038 to .016; 90% CI −.034 to .012; p = .419), which is inconclusive, and β₁ is .007 (95% CI −.020 to .034; p = .624).
Among English respondents without Montreal (N = 9,117; 291 ridings), β₄ is +.010 (SE .006; 95% CI −.002 to .022; 90% CI .000 to .020; p = .093: H3) and β₁ is −.004 (95% CI −.020 to .013; p = .674).
Under scenario A, among English respondents, β₄ is +.012 (SE .006; 95% CI .000 to .023; 90% CI .002 to .021; p = .043: H3) and β₁ is −.004 (95% CI −.020 to .013; p = .647).
The French β₄ keeps its sign and its significance without Montreal; under scenario A it keeps its sign but loses its significance at .05.
By the plan's classification test (a change of sign or of significance at .05 under scenario A), the French β₄ is classification-sensitive; it does not depend on the Montreal ridings.
The English β₄ keeps its sign under both conditions and becomes significant at .05 under scenario A, so by the same test it is also classification-sensitive; its 90% interval stays inside the band (H3).
β₁ stays inconclusive in both languages under both conditions.
The robustness count below is from the main runs and does not change.

**Row 14.** With urban × distance interactions, the rural slope of β₄ is .001 (95% CI −.020 to .021) and the urban–rural difference is −.018 (95% CI −.035 to −.002; p = .031); the urban slope is −.017 (SE .007; p = .018).
In the West, the rural slope of β₁ is −.007 (95% CI −.032 to .018) and the urban–rural difference is .028 (95% CI −.001 to .058; p = .061); the urban slope is .021 (SE .013; p = .117).
The rural slopes give the same verdicts as the main models.
On the urban slopes, β₄ is −.017 (95% CI −.032 to −.003; 90% CI −.029 to −.005), which meets the H1a rule, and β₁ is .021 (95% CI −.005 to .048: inconclusive).
Judged on the urban slope, the β₄ verdict differs.

**Row 14 under scenario A and without Montreal** (a check on row 14, not a new row; `t05_row14_conditions.csv`; same model, controls, fixed effects and clustering, with the condition runs of the main models).
Without the 34 Montreal ridings (N = 11,109; 300 ridings), the rural slope of β₄ is .001 (95% CI −.018 to .021; p = .914), the urban slope is −.008 (SE .007; 95% CI −.020 to .005; 90% CI −.018 to .003; p = .249) and the urban–rural difference is −.009 (95% CI −.025 to .008; p = .310).
Under scenario A, the rural slope of β₄ is .010 (95% CI −.008 to .028; p = .287), the urban slope is .003 (SE .008; 95% CI −.013 to .019; 90% CI −.010 to .016; p = .705) and the urban–rural difference is −.007 (95% CI −.021 to .008; p = .358).
In the West, which contains no Montreal riding, β₁ without Montreal is the row 14 estimate above.
Under scenario A, the rural slope of β₁ in the West is −.006 (95% CI −.031 to .018; p = .625), the urban slope is .021 (SE .013; 95% CI −.005 to .048; p = .113) and the urban–rural difference is .027 (95% CI −.002 to .057; p = .067).
The urban slope of β₄ keeps its sign without Montreal but loses its significance at .05; under scenario A it changes sign and loses its significance.
By the plan's classification test (a change of sign or of significance at .05 under scenario A), the urban slope of β₄ is classification-sensitive; it also depends on the Montreal ridings.
Under both conditions the 90% interval of the urban slope lies inside the band, so the rule gives H3 for it there, the main verdict.
The urban slope of β₁ stays inconclusive under both.
The robustness count below is from the main runs and does not change.

In 10 of the 14 rows every coefficient keeps the main verdict (rows 1–3, 5, 6 and 8–12), with row 14 judged on the urban slope.
In four rows the β₄ verdict differs.
In row 4, β₄ is −.023 (95% CI −.040 to −.005), which meets the H1a rule.
In row 7, β₄ is −.020 (95% CI −.041 to .001; 90% CI −.037 to −.003), which is inconclusive.
In row 13, among French respondents, β₄ is −.036 (95% CI −.050 to −.022), which meets the H1a rule; it is classification-sensitive (−.011, p = .419, under scenario A) and does not depend on the Montreal ridings (−.027, p = .002, without them).
In row 14, the urban slope of β₄ is −.017 (95% CI −.032 to −.003; 90% CI −.029 to −.005), which meets the H1a rule; it is classification-sensitive (+.003, p = .705, under scenario A) and depends on the Montreal ridings (−.008, p = .249, without them).
β₁ keeps its verdict (inconclusive) in every row, including the urban slope in row 14 (.021; 95% CI −.005 to .048).

## Displays: body and appendix (his figure rules, 2026-12-14)

- **Body:** u13 (main coefficients), u15 (predicted values), u18 (map of riding centroids and reserves), u19 (outcomes, violin).
- **Appendix:** t1 (main regression table), t2 (robustness table, now with the row 14 urban-slope lines), u14 (robustness coefficient plot, now with the row 14 urban slope), u16 (scree, with parallel analysis), u17 (loadings: α .845, λ₁ 2.29, recomputed), u20 (distances, violin), u21 (age, violin).
- **Replaced:** u19 replaces the u01 and u03 histograms; u20 replaces u04 and u06; u21 replaces the age panel of u08. Bars stay for categorical variables (u02, u07, the rest of u08, u10, u11). u05 is already a boxplot.
- No interaction plot; row 14 is shown as rural and urban slopes in u14.

---

## Notes for him (not part of the section)

### Verdicts, as the §5 rules give them
- **H1a:** not supported (β₄ = −.011, 95% CI −.026 to .005).
- **H3:** supported, **classification-sensitive** (90% CI −.023 to .002 inside ±.027; holds without Montreal; β₄ changes sign under scenario A, still inside the band there).
- **H1b:** not supported (inconclusive; β₁ = .007, 95% CI −.014 to .028).
- **H2:** not supported (inconclusive; same coefficient).

### Departures from the plan
1. **Row 13, French N = 3,349, not 3,350.** `fixest` drops one fixed-effect singleton before estimating: Saskatchewan has a single French respondent (`table(fre$prov)` in the log). All other model Ns equal the sample Ns.
2. **Riding centroids corrected 2026-12-14, before the discussion was stamped.** The whole-riding centroid of Halifax (12005; Sable Island pulls it into the Atlantic) and of Flamborough–Glanbrook (35030; it wraps around Hamilton) lies outside the riding. Both are moved inside (`R/02e_centroids_fix.R`; diagnosis in `stations/notes/centroids_check.md`): Halifax's distance to the nearest well-off reserve goes from 36.8 to 16.3 km, Flamborough–Glanbrook's from 25.6 to 26.5 km. Scenario A/B distances use the same two points. Every other riding is unchanged. Before → after, rerun of `stations/05_results.R`:

| Coefficient | Before: b [95% CI] | After: b [95% CI] | N |
|---|---|---|---|
| M1 β₄ (verdict, H1a/H3) | −.011 [−.026, .004] | −.011 [−.026, .005] | 12,990 |
| M2 β₁ (verdict, H1b/H2) | .007 [−.014, .028] | .007 [−.014, .028] | 3,255 |
| M3 β₄ (thermometer) | −.002 [−.009, .005] | −.002 [−.009, .005] | 12,262 |
| M4 β₁ (thermometer, West) | .002 [−.024, .027] | .002 [−.024, .027] | 3,075 |

At four decimals M1 β₄ moves from −.0107 (95% upper bound .0044) to −.0106 (.0045); the 90% interval, −.0233 to .0020, becomes −.0233 to .0021, still inside the ±.027 band. Verdicts unchanged; robustness verdicts identical in all 39 rows (14 "H3 supported" before and after); sample Ns unchanged. Other numbers in the text that moved at three decimals (corrected in place, 2026-12-14, second pass): M1 β₄ p .166 → .169; row 1 β₁ p .729 → .731; without Montreal β₄ −.004 [−.017, .009] → −.003 [−.016, .010]; scenario A β₄ 90% upper .018 → .019; row 5 β₄ 95% upper .009 → .010; row 7 β₄ 95% upper .000 → .001, p .052 → .059; row 11 β₄ −.004 → −.003; row 14 urban–rural difference p .030 → .031, urban slope −.018 → −.017 (p .017 → .018; 90% CI −.030 to −.006 → −.029 to −.005, the old upper bound was already a rounding slip). Every other p-value change is in the third decimal of tables only (`t02`, `t04`). The u18 map and the scenario A/B distances still use the Elections Canada (water-inclusive) centroids in the other ~85 coastal ridings: see the note.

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
- Mean privilege .432 (SD .299); Q4 distance interquartile range 28 to 87 km (log 3.38 to 4.47); West Q1 distance 10 to 336 km.
- Multilevel model (`lmer`), national: riding intercept SD .043, residual SD .281.

### Decisions (his calls, 2026-12-15)
- Row 13 (both languages) and the Western β₄ run under scenario A and without the Montreal ridings, the checks row 14 had: a check on the patterns, not a new row, in `t06_patterns_conditions.csv` and the log; the script's self-check confirms the main condition reproduces row 13 and the Western β₄ exactly, and that scenario A reproduces the M2 β₄ already in `t02_condition_runs.csv`. Nothing else in the script's output moved (every other table byte-identical; all 21 figure PDFs render pixel-identical to the committed ones and were restored).
- French β₄: −.036 (p < .001) main, −.027 (p = .002) without Montreal, −.011 (p = .419) under A: classification-sensitive, not Montreal-dependent. English β₄: +.010 (p = .102) main, +.010 (p = .093) without Montreal, +.012 (p = .043) under A: classification-sensitive by the significance test, H3 in all three. Western β₄: +.023 (p = .019) main, +.023 (p = .010) under A: no label.
- Labels added to rows 13 and 14 in the robustness summary; no verdict changed and the count stays 10 of 14. The Western β₄ is not a robustness row, so it is labelled where it is reported (H1b/H2 paragraph).
- The Western β₄ p was printed as .020; the script gives .0195, so .019 (corrected in place).

### Decisions (his calls, 2026-12-14)
- Row 14 run under scenario A and without the Montreal ridings (call 3 on station 7), before he stamps the conclusion: a check on row 14, not a new row, in `t05_row14_conditions.csv` and the log; nothing else in the script's output moved. The urban slope of β₄ (−.017, p = .018) is −.008 (p = .249) without Montreal and +.003 (p = .705) under A: classification-sensitive by the §5 test and dependent on the Montreal ridings. Scenario B was not run for row 14 (not asked; B is the β₁ test, and the β₁ urban slope is inconclusive in all three runs).
- Row 14 urban slope added as its own lines to Table 2 and to u14, so they match the text (added after the counts, so the counts are unchanged).
- Row 2 keeps Wald p-values (no `lmerTest`).

### Decisions (his calls, 2026-12-13)
1. **Row 2 uses `lme4::lmer`**, as the plan says (riding random intercepts, province fixed effects, same covariates). `lme4` was installed in the R user library on swamp; the whole script was rerun with the one command. The `nlme` departure is removed. No verdict changed, so the count stays 10 of 14.
2. **Robustness count: the stricter count, 10 of 14**, with row 14 judged on the urban slope; the four rows that differ (4, 7, 13 French, 14 urban slope) are named with their coefficients.
3. **Kept as they are:** row 12 on the main sample; row 7 requiring all four items; the u15 band showing the slope's uncertainty only.
