# Station 5 · Results (DRAFT, 2026-12-13; cut to length 2026-12-15)

*DRAFT for him to rewrite. AI-drafted; states results only, one sentence per line. Cut to length on 2026-12-15 (seventh batch): the robustness rows, the condition runs and the additional checks are in `09_supplement.md`, S5 to S12. Every number below is printed by the script and is in `stations/tables/05_results_log.txt` or the tables beside it.*

**Rerun everything (from the project root):**
`Rscript stations/05_results.R > stations/tables/05_results_log.txt 2>&1`
(about 30 seconds; writes `stations/tables/` and `stations/figures/u13`–`u21`, u02 and u12; u16–u21, u02 and u12 come from `stations/05b_figures.R`, sourced at the end).

Plan run: `stations/04c_analysis_plan.md` (dated and revised 2026-12-12). Hypotheses: `stations/03_hypotheses.md` v4 (H2 dropped, outcome renamed and H3 restated 2026-12-15).
Tables: `t1_main_models.md/.tex/.csv` (main table), `t2_robustness.md/.csv` (14 rows), `t02_condition_runs.csv` (Montreal, A, B for M1–M4), `t05_row14_conditions.csv` (row 14 without Montreal and under A), `t06_patterns_conditions.csv` (row 13 and the Western β₄ without Montreal and under A), `t07_review_checks.csv` and `t07_review_quantities.csv` (the checks added after the hostile review), `t08_regional_conditions.csv` (regional slopes of β₄ in the main run, without Montreal and under A, with Holm p-values), `t09_remaining_checks.csv` and `t10_remaining_quantities.csv` (additional checks 9 to 11), `t00_sample_check.csv`.
Figure and table numbers, with the file behind each: "Numbering and files" in the notes.

---

## Results

Table S1 (Supplement S5) reports four models: Indigenous resentment in the national sample and in the West, and coldness in each.
Figure 3 shows their distance coefficients, and Figure 4 the resentment that the models predict across the observed range of each distance.

**H1a (closer to a well-off reserve, more resentment) is not supported.**
Each additional log unit of distance to the nearest well-off reserve is associated with a resentment score lower by .011 (β₄ = −.011; SE .008; 95% CI −.026 to .005; p = .169).
The 95% interval includes zero, and so does the one with standard errors clustered by nearest well-off reserve (−.034 to .013).
Without the 34 Montreal ridings, β₄ is −.003 (95% CI −.016 to .010).
Under scenario A, where the 12 unscored communities count as well-off, its sign changes (+.006; 95% CI −.009 to .021), so the estimate is classification-sensitive.

One check, added after the tests, gives a larger association.
With the riding's population density, median household income and Indigenous share in the model, β₄ is −.019 (95% CI −.031 to −.007), which would meet the rule for H1a with either clustering.
Density accounts for most of the change: dense ridings lie closer to well-off reserves and score lower on resentment.
But the result does not pass our two conditions.
Without the Montreal ridings, β₄ is −.015: with riding clusters its 90% interval lies inside the band (−.024 to −.006), and with reserve clusters its 95% interval includes zero (−.0298 to .0002); under scenario A it is −.008 and not distinguishable from zero (90% CI −.019 to .003).
The verdict on H1a therefore does not change (Supplement S6).

**H3 (no association larger than ±.027) is inconclusive.**
With standard errors clustered by riding, as in the analysis plan, the 90% interval of β₄ is −.023 to .002, inside the band, and H3 would be supported.
But the 334 ridings share only 86 nearest well-off reserves, and with standard errors clustered by those reserves the interval is −.030 to .009, which leaves the band on H1a's side.
We detect no association, and we cannot rule out that resentment is higher near well-off reserves by as much as the smallest association of interest; the interval does exclude one that large in the opposite direction.
This clustering is a departure from the plan, made after the tests were run; here it widens the interval, so it can only weaken our claim.
With it, the smallest β₄ detectable at 80% power is .034, above the band (.022 with riding clusters; Supplement S7).
Two further checks point the same way: the slope is not the same in every region (below), and leaving out one province at a time changes the reading in three of ten runs (Supplement S8).

**H1b (closer to a poor reserve, less resentment) is not supported.**
In the West, each additional log unit of distance to the nearest poor reserve is associated with a score higher by .007 (β₁ = .007; SE .011; 95% CI −.014 to .028; p = .527).
The test is inconclusive and underpowered, not evidence of no association: the smallest β₁ it could detect at 80% power is .030, above the .027 we set as the smallest of interest.
The verdict is the same with standard errors clustered by nearest poor reserve (30 clusters; 95% CI −.022 to .035) and under scenario B, where the unscored communities count as poor (95% CI −.013 to .027).
The national β₁, which is not the test, is .003 in the main run and would meet the rule only under scenario B (.028; 95% CI .019 to .038; Supplement S5).

**Extrapolation as a whole is not supported,** since it required both H1a and H1b.

**Feelings.**
Coldness is not detectably associated with either distance: all four intervals include zero (national: β₄ = −.002, β₁ = −.002; West: β₄ = −.001, β₁ = .002).
When the unscored communities are reclassified, two national intervals exclude it: β₄ is .009 under scenario A (95% CI .002 to .016) and β₁ is .016 under scenario B (95% CI .008 to .023).

**Robustness.**
In ten of the plan's fourteen checks, every coefficient reads as it does in the main models with the plan's riding clusters: H3 for β₄ (the plan's reading, which we set aside) and inconclusive for β₁ (Supplement S9; Table S8; Figure S13).
In the other four, β₄ reads differently.
It meets the rule for H1a when distance to the nearest reserve of any kind is added (−.023), among respondents who answered in French (−.036) and among urban respondents (−.017), and it is inconclusive on a four-item scale answered by 3,324 respondents (−.020; 95% CI −.041 to .001).
No check overrides a verdict, by the plan's own rule.

**Which reserve?**
With distance to the nearest reserve of any kind in the model, the two distances point in opposite directions: resentment is higher closer to a well-off reserve (β₄ = −.023; 95% CI −.040 to −.005), which by itself would meet the rule for H1a, and lower closer to a reserve of any kind (+.019; 95% CI .004 to .033).
But a placebo, distance to the nearest reserve in the middle half of the index in place of the well-off one, has the same sign and about two-thirds of the size (−.007; 95% CI −.018 to .004), so the data do not separate well-off reserves from middling ones (Supplement S10).

**A regional pattern, not a hypothesis.**
No hypothesis named it, and we looked for it after the tests.
Estimated by region in one model, β₄ is −.041 in Quebec, −.015 in the Atlantic provinces, −.003 in Ontario, +.014 in the Prairies and +.033 in British Columbia.
Equal slopes are rejected in the main run (F(4, 333) = 10.98, p < .001) and under scenario A (F(4, 333) = 2.74, p = .029), with either clustering.
They are also rejected with density in the model, with one exception: under scenario A, if density has a single slope for the whole country (F(4, 333) = 1.08, p = .366).

British Columbia is an example, not proof.
Resentment there is lower closer to a well-off reserve, the opposite of H1a, in the main run and under scenario A (+.033; 95% CI .014 to .052 in both).
But the ridings near a well-off reserve are also the dense ones, and the slope is +.005 (95% CI −.014 to .023) if density has one national slope and +.048 (95% CI .010 to .085) if each region has its own.
Quebec's slope is classification-sensitive: resentment is higher closer to a well-off reserve in the main run (−.041; 95% CI −.054 to −.028) and without the Montreal ridings (−.029), but the slope vanishes under scenario A (+.0005; 95% CI −.028 to .029).
Part of it is not specific to Indigenous peoples either: agreement that women exaggerate problems at work, a placebo outcome, has about half of it (−.019; 95% CI −.026 to −.012).

**Narrower patterns, not findings.**
β₄ also runs in H1a's direction among French-language respondents (−.036) and urban ones (−.017), and against it in the West (+.023).
The first two are classification-sensitive, and the urban one is also Montreal-dependent; the Western one is no longer detectable with the riding's census context in the model (+.010; 95% CI −.020 to .041; Supplement S11).

**Other checks.**
Adding Manitoba to the West, separating respondents born in Canada from immigrants, modelling who stayed for the post-election survey, and entering age and education as categories change no verdict; they are in Supplement S12, with the placebo outcome.

**The same models in the 2025 CES.**
The 2025 wave asks the same items; we ran the same models on 11,661 respondents in the same ridings (Supplement S14).
H1a (β₄ = −.004; 95% CI −.022 to .015, nearest-reserve clusters) and H1b (Western β₁ = −.003; 95% CI −.024 to .017; still underpowered) are again not supported.
H3 is supported, though classification-sensitive, with either clustering (90% CI −.019 to .012), but the two waves' national β₄ do not differ detectably (p = .256).
With density, income and Indigenous share in the model, β₄ is −.020 in 2025 (95% CI −.034 to −.006, nearest-reserve clusters) and, unlike in 2021, meets the rule for H1a without the Montreal ridings too and keeps its sign and significance under scenario A; this is again a check, so no verdict changes, but it is a reason not to read H3's support in 2025 as no association.
By a prediction dated before any regional run on 2025, the regional pattern is partly replicated: equal slopes are again rejected (F(4, 333) = 6.92, p < .001) and Quebec's slope is again below British Columbia's (by .049; 95% CI .014 to .085; classification-sensitive), but Quebec's own is not distinguishable from zero (−.024; 95% CI −.050 to .002).
British Columbia's is (+.025; 95% CI .003 to .047), but with riding clusters only and not with density in the model, and Ontario's, near zero in 2021, is now negative (−.035; 95% CI −.055 to −.014).
The pattern is thus no longer only exploratory, but it is not one of our hypotheses, and the places are the same, so this checks the sample and the year only.

---

## Captions (body figures; counted with the captions, not with the section)

**Figure 1. Federal ridings and First Nations communities.**
Grey dots: riding centroids (Elections Canada boundaries).
Triangles: well-off reserves (CWB ≥ 65); circles: poor ones (CWB ≤ 50); small light dots: the middle half; crosses: the 12 unscored communities of scenarios A and B.
The other 383 without a score (census population below 65) are not shown.
Dashed boxes: panels B and C.

**Figure 2. Indigenous resentment and coldness towards Indigenous peoples.**
Violin: distribution; box: quartiles and median; diamond: mean.
Resentment N = 12,990; coldness N = 12,262.
Unweighted.

**Figure 3. Distance to a well-off and to a poor reserve, resentment and coldness.**
OLS with controls and province fixed effects.
Thin bars: 95% CI; thick bars: 90% CI.
Black: standard errors clustered by riding; grey: by nearest well-off reserve (86 clusters), on which the verdict on H3 rests.
Shaded: the band of H3 (±.027).
Negative: higher closer to the reserve.
N = 12,990 (M1), 3,255 (M2), 12,262 (M3), 3,075 (M4).

**Figure 4. Predicted Indigenous resentment by distance.**
Linear predictions from the national model (left) and the Western model (right), other covariates at their means.
Band: 95% CI of the slope, clustered by riding.
Ticks: ridings.

---

## Notes for him (not part of the section)

### Tenth batch (2026-12-15): the density check on 2025

- **It changes what the section says, so one sentence is added.** National β₄ with density, income and Indigenous share: −.019 in 2021, −.020 in 2025 (difference −.001, p = .863 with nearest-reserve clusters). In 2021 it fails both conditions; in 2025 it meets the H1a rule with and without Montreal, with either clustering, and keeps its sign and significance under scenario A (−.017), where it is below the smallest association of interest, by a hair with nearest-reserve clusters (90% CI from −.0269997).
- **No verdict changes:** it is an additional check, after the tests, as in 2021.
- **British Columbia in 2025:** −.016 (95% CI −.037 to .005) with one national density slope, +.019 (−.024 to .062) with one per region; neither is detectable. A clause says so. Quebec's is negative and detectable in both forms (−.035, −.038).
- **Wording aligned with 06 and 07:** "not a finding" is now "not a hypothesis" for the regional pattern, with its status since 2025. The narrower patterns stay "not findings": they were not predicted.
- **Files:** section 12 of `05c_replication.R`; `t16_replication_density.csv` (Table S16). It stops unless it first reproduces the 2021 runs of `t09` and `t10`. `t00` to `t15` and every figure are unchanged. This replaces "Still not run on 2025" in the ninth batch below.

### Ninth batch (2026-12-15): the regional pattern tested in 2025

- **Verdict by the dated prediction's own rule (`notes/2026-12-15_regional_prediction_2025.md`, commit 4131fc9): partly replicated.** Criteria 1 (unequal slopes) and 4 (Quebec below British Columbia) are met, 2 (Quebec negative) is not, 3 (British Columbia positive) is met with riding clusters and just missed with nearest-reserve clusters (lower end −.0002). The verdict is the same with either clustering.
- **One reading fixed in the script before the run:** the prediction names both clusterings for criterion 1 only; 2 to 4 are judged on riding clusters, those of the 2021 slopes it quotes.
- **Outside the prediction, decided before the run:** without Montreal, scenario A, and a test between waves. Under scenario A the Quebec − British Columbia difference is not detectable in 2025 (−.015; 95% CI −.047 to .016). Ontario's slope differs between waves (−.032; 95% CI −.050 to −.013).
- **Still not run on 2025:** the density models. The abstract (01) and 04b now name the second wave. Both points replace what the eighth batch says below.
- **Files:** section 11 of `05c_replication.R`; `t15_replication_regional.csv` (Table S15). `t00` to `t14` and every figure are unchanged.

### Eighth batch (2026-12-15): the 2025 CES (fix 21)

- **Neither 2019 file has the items; the 2025 file has all three and 2013 ridings.** The 2019 items would be in a researchers' module left out of the public file (Beauvais and Stolle's; mergeable by respondent): ask them if he wants 2019, though their sample is 872 White respondents. This replaces "Wave to obtain first: the 2019 CES" in the fifth batch below. Files read in `~/globales-private/files/can/ces/`, read only; nothing respondent-level is in the repository.
- **Run:** `Rscript stations/05c_replication.R > stations/tables/05c_replication_log.txt 2>&1`. It writes `t11` to `t14` (Tables S12 to S14) and touches no earlier table or figure.
- **The verdicts of the paper stay those of 2021.** In 2025 the same rules give: H1a not supported, H3 supported (classification-sensitive, by sign only), H1b inconclusive.
- **For him to decide:** how much weight H3 gets from 2025, and whether the abstract (01) and Data (04b) name the second wave; neither does yet.
- **Not run on 2025, to avoid more looks at the data before he decides:** the five regional slopes, the density check, the pooled estimate of both waves.
- **Length:** the new paragraph takes the section over its 1,300 words; the total stays far below 9,000.

### Seventh batch (2026-12-15): cut to length, with a supplement

**What moved where.**

| It was | It is in |
|---|---|
| Samples; the main models in full; runs without Montreal and under scenarios A and B | Supplement S5 |
| Robustness rows 1 to 14, and the count | Supplement S9 |
| Rows 13 and 14 under scenario A and without Montreal | Supplement S11 |
| Additional check 1 (which reserve) and 4 (distance bins) | Supplement S10 |
| Additional check 2 (one slope or several) | Supplement S8 |
| Additional checks 3 (exposures) and 8 (power) | Supplement S7 |
| Additional checks 5, 6, 10, 11 and 12, and the list of how each check reads | Supplement S12 |
| Additional check 7 (Holm) | Supplement S11 |
| Additional check 9 (density) | Supplement S6 |

- **Stays in the text although a run without Montreal or under scenario A:** the numbers that give a verdict or a pattern its label (main β₄, the density check, British Columbia, Quebec, the one exception to unequal slopes).
- **H3's reasons.** The clustering decides the verdict; unequal slopes and the leave-one-province-out runs "point the same way". It read "for three reasons"; 03, 06 and 07 rest it on the clustering, and Departures item 6 says it is enough.
- **Added:** one sentence on the national β₁, which would meet H1b's rule only under scenario B. It was in these notes as +.029; the table gives .0285, so .028.
- **Corrected in S5:** the interval of national β₁ on coldness is −.015 to .011 (it read −.016; the estimate is −.015497).
- **Captions (updated 2026-12-16).** Figures 1 to 4 (u18, u19, u13, u15) no longer carry a drawn caption: `05b_figures.R` takes it off (`nocap()`), and the manuscript (`pub/manuscript.tex`) sets the four captions above. Labels inside Figures 1, 3 and 4 now say "well-off reserve" and "poor reserve", and Figure 3 says β₄ and β₁. In the supplement, Figures S7 (u20), S8 (u05) and S13 (u14) still say Q4 or Q1, and S13 also b4 and b1; the supplement figures keep their drawn captions.
- **Figure S13** (the robustness plot) is in the supplement, as fix 13 of `08_review_and_journal.md` has it, not in the text as its section 5 suggested.
- **Generated titles (updated 2026-12-16):** `t1_main_models.md` now says "Table S1" and `t2_robustness.md` "Table S8", as in the supplement.
- **Words:** `python3 -I stations/scratch/21_count_words.py`.

### Numbering and files (2026-12-15; renumbered in the seventh batch)

Figures 1 to 4 and Table 1 are in the text; everything else is S-numbered, in order of first mention in the supplement.
The numbers live in the text only: no figure file carries its number, so reordering needs no rerun.

| Number | Old number | File | Where |
|---|---|---|---|
| Table 1 | (same) | hypotheses, coefficients and decision rules (in 04b) | 04b, Design |
| Table S1 | Table A1 | `t1_main_models.md/.tex/.csv` | Supplement S5 |
| Table S2 | (new) | `t02_condition_runs.csv` (main models without Montreal and under scenarios A and B) | Supplement S5 |
| Table S3 | Table A5 | `t07_review_checks.csv` (coefficients of the additional checks) | Supplement S6 |
| Table S4 | Table A6 | `t07_review_quantities.csv` (their other quantities) | Supplement S6 |
| Table S5 | Table A8 | `t09_remaining_checks.csv` (coefficients of additional checks 9 to 11, each β₄ with both clusterings) | Supplement S6 |
| Table S6 | Table A9 | `t10_remaining_quantities.csv` (their other quantities) | Supplement S6 |
| Table S7 | Table A7 | `t08_regional_conditions.csv` (regional slopes of β₄: main run, without Montreal, scenario A; Holm over the five; test of equal slopes) | Supplement S8 |
| Table S8 | Table A2 | `t2_robustness.md/.csv` (with the row 14 urban-slope lines) | Supplement S9 |
| Table S9 | Table A3 | `t06_patterns_conditions.csv` (French, English and Western β₄ without Montreal and under scenario A) | Supplement S11 |
| Table S10 | Table A4 | `t05_row14_conditions.csv` (urban and rural slopes, same conditions) | Supplement S11 |
| Table S11 | (06, notes) | the three subgroup patterns side by side | Supplement S11 |
| Table S12 | (new) | `t11_replication_inventory.csv` (the items and ridings in the 2019 and 2025 CES) | Supplement S14 |
| Table S13 | (new) | `t12_replication_coefficients.csv` (2021 and 2025 under the same rules) | Supplement S14 |
| Table S14 | (new) | `t14_replication_models.md` (M1 and M2 in both waves) | Supplement S14 |
| Table S15 | (new) | `t15_replication_regional.csv` (β₄ by region in both waves, three runs, both clusterings; the difference between waves) | Supplement S14 |
| Table S16 | (new) | `t16_replication_density.csv` (the models with density, income and Indigenous share in both waves: national β₄, the West, β₄ by region under two forms of density; the difference between waves) | Supplement S14 |
| Figure 1 | (same) | `u18_map_ridings_reserves` | 04b, Data |
| Figure 2 | (same) | `u19_outcomes_violin` | 04b, Variables |
| Figure 3 | (same) | `u13_main_coefficients` (β₄ in M1 with both intervals: riding and nearest-reserve clusters) | 05, Results |
| Figure 4 | (same) | `u15_predicted_privilege` | 05, Results |
| Figure S1 | Figure A1 | `u10_montreal` | Supplement S3 |
| Figure S2 | Figure A2 | `u02_privilege_items` | Supplement S3 |
| Figure S3 | Figure A3 | `u16_privilege_scree` (with parallel analysis) | Supplement S3 |
| Figure S4 | Figure A4 | `u17_privilege_loadings` (α .84, λ₁ 2.29) | Supplement S3 |
| Figure S5 | Figure A5 | `u12_discrimination_item` | Supplement S3 |
| Figure S6 | Figure A6 | `u11_survey_language` | Supplement S3 |
| Figure S7 | Figure A7 | `u20_distances_violin` | Supplement S3 |
| Figure S8 | Figure A8 | `u05_q1_by_province` | Supplement S3 |
| Figure S9 | Figure A9 | `u07_urban_rural` | Supplement S3 |
| Figure S10 | Figure A10 | `u08_controls` (still shows the retired age panel) | Supplement S3 |
| Figure S11 | Figure A11 | `u21_age_violin` | Supplement S3 |
| Figure S12 | Figure A12 | `u09_robustness_controls` | Supplement S3 |
| Figure S13 | Figure A13 | `u14_robustness_coefficients` (with the row 14 urban slope) | Supplement S9 |

- Tables S1, S2 and S7 to S11 are set in `09_supplement.md`; Tables S3 to S6 are still CSV files. The minimum detectable effects with reserve clusters are in the log only.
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
- **National β₁ under scenario B** is +.028 (95% CI .019 to .038; p < .001), which would meet the H1b rule; it is not a verdict coefficient (the test is in the West, where B leaves β₁ at .007), and it is in `t02_condition_runs.csv`.
- **Row 1** is compared with the M2 verdict for information; both are inconclusive.
- **Confidence intervals** are `fixest`'s t-based intervals (df = ridings − 1), 95% and 90%.
- **"Classification-sensitive"** is set by a change of sign *or* of significance at .05 under scenario A (β₄) or B (β₁), as §5 says. For β₄ only the sign changes (−.011 to +.006, neither significant).
- **Figure u15**'s band is the 95% CI of the slope only, centred at the mean distance (province fixed effects are averaged, so there is no intercept uncertainty to add). His call, 2026-12-13.
- **Row 2** is fit with `lme4::lmer` (REML), as the plan names. `lmer` gives no p-values, so its p-values and intervals are Wald (normal) from the model-based SEs, which are not clustered. Both models converged without warnings. Its β₄ and β₁ equal the earlier `nlme::lme` estimates to five decimals; at three decimals only β₁'s p (.584 to .583) and upper 95% bound (.029 to .028) moved (the earlier values are in the log of commit 156e14a), and no verdict changed.

### Numbers he may want next to the text (from the log)
- Mean resentment .432 (SD .299); Q4 distance interquartile range 28 to 87 km (log 3.36 to 4.47); West Q1 distance 10 to 336 km.
- Multilevel model (`lmer`), national: riding intercept SD .043, residual SD .281.

### Fifth batch (2026-12-15): the remaining checks (fixes 15, 21, 23, 24)

- **No verdict rewritten. For him to weigh:** the census row meets the H1a rule with either clustering in the main run. It fails the plan's Montreal rule and is classification-sensitive, so by §5 it would not count as support; it also comes after the tests.
- **The lead pattern is weaker than 06 and 07 had it.** British Columbia's slope is +.005 with one density slope for the country and +.048 with regional ones. 06 now says so; 07 ("that holds under the reclassification and with either clustering") and `AGENTS.md` were outside this batch; the sixth batch, the same day, aligned them.
- **Chosen before the runs:** the three covariates, the placebo item, the attrition controls. **Added after seeing the census row:** its Montreal and scenario A runs, the regional slopes with covariates (common and regional density slopes), British Columbia alone, row 4 with covariates, and the placebo by region and with covariates.
- **Not asked for, added:** age and education as categories (in fix 24's list, not in the brief).
- **Density** is not a column of `riding_context_2021.csv`: it is that file's 2021 population over `LANDAREA` (km²) in `proximity_fed_v2.csv`.
- **Core distance:** the only metropolitan file is the CMA boundary file in `data/dl_commerce/cma`. Distance to a boundary is zero for every riding inside, which is another variable, so it was not used in its place.
- **Variables:** non-Indigenous is `cps21_vismin_4` ≠ 1; the placebo is `pes21_hostile4` ("don't know" missing); staying is a non-missing `pes21_consent`.
- *(Superseded by the eighth batch.)* **Wave to obtain first: the 2019 CES, online** (doi:10.5683/SP3/ZRKSXR), because a published scale of the same name was built from a module of it, and the article says that the file gives each respondent's forward sortation area (Beauvais and Stolle 2022, 70), which could place respondents in ridings; then 2025 (doi:10.7910/DVN/2YAQ8D). Searched: this repository and the sibling project folders (harmonised files in `article_crumbling_center`, whose two older Indigenous items, a thermometer and a "tried harder" item, are empty for 2019 and are not ours; the only CES codebook found is 1993's). Raw files with these names exist elsewhere on this machine, outside the folders this batch could open; they were not opened.
- **Rerun.** Every earlier table is byte-identical, the log only gains lines, and all 21 figure PDFs render pixel-identical (`pdftoppm` at 100 dpi, `compare -metric AE` = 0) and were restored.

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
