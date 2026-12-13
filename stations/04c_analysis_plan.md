# Analysis plan: distance to well-off and poor reserves and perceived Indigenous privilege

**Dated 2026-12-12.** Written before any model of an outcome on distance in this specification has been run for the paper (station 5).
**This is not a pre-registration.** The same CES 2021 data were explored on these relationships between April and December 2026; what was looked at, and what it showed, is in the Disclosure in `stations/03_hypotheses.md` (section "Disclosure", and "What was already looked at"). The plan fixes the tests before the paper's runs; it does not make them confirmatory.
Sources: hypotheses `stations/03_hypotheses.md` (v2); design `stations/04a_design.md` with his calls of 2026-12-12; counts `stations/scratch/16_design_descriptives.R` and `stations/scratch/17_univariate.R`.
Any departure from this plan is reported in the paper as a departure, with its reason.
**Revised 2026-12-12 after his calls on 4b**, still before any model of an outcome on distance was run: (1) the Holm adjustment for single-side claims is dropped (a departure from `04a_design.md` §2.8); each hypothesis rests on its own coefficient at α = .05, two-sided; (2) robustness row 11, no controls, confirmed (no longer pending); (3) the French `pes21_ab_col` item is a different question: the three-item scale stays the main outcome, and two rows are added, 12 (scale without `pes21_ab_col`) and 13 (M1 separately by survey language); no language control; (4) the urban × distance row moves from 13 to 14, so there are 14 robustness rows; (5) survey language coding and language Ns added to §2 and §3.

---

## 1. Hypotheses

- **H1a.** Non-Indigenous Canadians who live closer to a well-off reserve are more likely to see Indigenous peoples as privileged. (β₄ < 0)
- **H3** (rival to H1a). Distance to a well-off reserve is not associated with seeing Indigenous peoples as privileged. (β₄ inside the band)
- **H1b.** Non-Indigenous Canadians who live closer to a poor reserve are less likely to see Indigenous peoples as privileged. (β₁ > 0)
- **H2** (rival to H1b). Non-Indigenous Canadians who live closer to a poor reserve are more likely to see Indigenous peoples as privileged. (β₁ < 0)
- Second outcome, the thermometer: no hypothesis; reported, not tested.

Sign convention: outcomes run 0–1, higher = more perceived privilege (or colder feelings); distances are log(km + 1), so a negative coefficient means more of the outcome closer to the reserve.

## 2. Data and variables

- **Survey.** CES 2021 online, CPS and PES. Respondents located by federal riding (`feduid`).
- **Outcome, perceived privilege (`priv3`).** Mean of three PES items, each coded 0–1 toward "privileged"; code 6 ("Don't know/Prefer not to answer") = missing:
  - `pes21_ab_favors`: (x − 1) / 4 (agree = privileged);
  - `pes21_ab_deserve`: ((6 − x) − 1) / 4 (disagree = privileged);
  - `pes21_ab_col`: ((6 − x) − 1) / 4 (disagree = privileged).
  - Scored only if all three are answered.
- **Second outcome, coldness (`therm_cold`).** (100 − `cps21_groups_therm_4`) / 100; values outside 0–100 (including −99 "don't know") = missing.
- **Distances.** From `data-clean/proximity_fed_v2.csv`: `log_dist_cwb_q4_km` (nearest reserve with CWB ≥ 65, the top quarter of the 626 scored communities) and `log_dist_cwb_q1_km` (nearest with CWB ≤ 50, the bottom quarter); riding centroid to reserve centroid, EPSG:3347, log(km + 1). CWB 2021, filled with 2016 then 2011.
- **Scenario distances.** A: the 12 communities with neither a CWB score nor a census population count as Q4 (Q4 distance = min(v2 Q4 distance, distance to the nearest of the 12)). B: the same 12 count as Q1. Built as in `scratch/16` and `scratch/17`.
- **Controls.** Age (`cps21_age`, years); gender (`cps21_genderid`: woman = 1, man = 0; other answers missing); education (`cps21_education` 1–11, 12 = missing, entered linearly); born in Canada (`cps21_bornin_canada`: yes = 1, no = 0, 3 = missing); urban (`pes21_rural_urban` 4–5 = 1, 1–3 = 0, 6 = missing); province fixed effects, province taken from the riding code (`feduid %/% 1000`).
- **Robustness-only variables.** Log distance to the nearest reserve of any kind (`log_dist_nearest_km`); household income in the 8 CPS brackets (`cps21_income_number` binned, else `cps21_income_cat`; 9 = missing), entered as a scale 1–8; left-right self-placement (`cps21_lr_scale_bef_1`, 0–10; −99 = missing); PES weight (`pes21_weight_general_all`); survey language (`Q_Language`: `EN` = English, `FR-CA` = French; used only to split the sample in row 13, never as a control); `cps21_groupdiscrim_1` for the four-item scale (as `scratch/09`: 6 = missing, (x − 1) / 4, "none at all" = 1; asked of a CPS subsample).
- **Montreal flag.** Riding more than half inside the Montreal CMA (CMAUID 462), as `scratch/16`: 34 ridings.

## 3. Samples

| Sample | Definition | N |
|---|---|---|
| Main | non-Indigenous (`cps21_vismin_4` ≠ 1); all three items; provincial riding (FEDUID < 60000, not xx999); complete on age, gender, education, born in Canada, urban | **12,990** (334 ridings) |
| Thermometer | Main, with `therm_cold` | 12,262 |
| West | Main, riding in SK, AB or BC | **3,255** (90 ridings) |
| Without Montreal | Main, minus the 34 Montreal ridings | 11,109 |
| English (row 13) | Main, answered in English | 9,640 |
| French (row 13) | Main, answered in French (3,208 in Quebec, 142 elsewhere) | 3,350 |

## 4. Models

All models: OLS; standard errors clustered by riding (CR1, `fixest::feols(..., cluster = ~feduid)`); unweighted.

- **M1 (main, national):** `priv3 ~ log_dist_cwb_q4_km + log_dist_cwb_q1_km + age + female + educ + born_canada + urban | province`, Main sample. **β₄ from M1 tests H1a against H3.**
- **M2 (West):** the M1 formula on the West sample. **β₁ from M2 tests H1b against H2.** The contrast β₁ − β₄ from M2, with its 95% CI, is reported and not used as a test.
- **M3, M4 (thermometer):** M1 and M2 with `therm_cold` as the outcome, on the thermometer sample (and its West subset). Reported with 95% CIs; no test.
- **Condition runs** (each of M1–M4): (a) without the Montreal ridings; (b) scenario A distances; (c) scenario B distances. Scenarios replace both distances' v2 versions with A or B for the side concerned (A changes Q4 only, B changes Q1 only).

## 5. Decision rules

α = .05, two-sided, for each coefficient. Band for H3: **±.027 per log unit** (the smallest association of interest: .03 on the 0–1 scale across the interquartile range of Q4 distance, 28 to 87 km, 1.09 log units; = a tenth of the scale's SD and a third of the raw rural–city gap). Fixed here, before the run.

**β₄ (M1), H1a against H3:**
1. 95% CI below 0 and 90% CI **not** entirely inside [−.027, +.027] → **H1a supported**, H3 not supported.
2. 90% CI entirely inside [−.027, +.027] (equivalent to TOST at α = .05; Rainey 2014) → **H3 supported**. If β₄ is also significantly below 0, the verdict is worded "H1a's direction, below the smallest association of interest" and H1a is **not** supported as a substantive association (overlap rule (a), his call).
3. 95% CI above 0 and 90% CI not inside the band → neither supported; reported as an association opposite to H1a.
4. Otherwise (95% CI includes 0, 90% CI not inside the band) → **inconclusive**: neither H1a nor H3 supported.

**β₁ (M2), H1b against H2:**
1. 95% CI above 0 → **H1b supported**, H2 not.
2. 95% CI below 0 → **H2 supported**, H1b not.
3. Otherwise → **neither supported** (inconclusive).

**Conditions on every "supported" verdict:**
- **Montreal rule.** A verdict from M1 counts as supported only if the same rule gives the same verdict without the Montreal ridings. If it holds with Montreal and not without, it is reported as **"Montreal-dependent"** and not counted as supported. (M2 has no Montreal ridings; the rule applies to M2 trivially.)
- **Classification.** If the coefficient's sign or its significance at .05 changes under scenario A (β₄) or B (β₁), the verdict is labelled **"classification-sensitive"**. The label is reported with the verdict; it does not by itself overturn it.
- **Each hypothesis on its own coefficient.** Every verdict rests on its own coefficient at α = .05, two-sided, with no adjustment for the number of tests. "Full support for extrapolation" requires H1a and H1b each supported.
- The thermometer, the robustness rows and the national β₁ do not change any verdict; they are reported beside it.

## 6. Robustness rows (all reported, whatever they show)

On M1 and M2 unless stated; privilege outcome; same decision rules shown for information.
1. β₁ in the national sample (from M1), with the reason it is not the test (79% of Q1-distance variance lies between provinces; within ON and QC it is a 200–500 km gradient toward Lac Simon and Manawan).
2. Multilevel linear model: riding random intercepts, province fixed effects, same covariates (`lme4::lmer`).
3. No province fixed effects ("between-province").
4. Adding `log_dist_nearest_km`.
5. PES-weighted (`pes21_weight_general_all`).
6. Scale kept for respondents with one or two items (`na.rm` mean; N rises by up to 1,124 before controls).
7. Four-item scale (adds `cps21_groupdiscrim_1`, as `scratch/09`).
8. Each item on its own (0–1).
9. Adding income and left-right self-placement.
10. Each distance alone in the model (footnote).
11. The two distances and province FE, no other control (Lenz and Sahn 2021).
12. Scale without `pes21_ab_col` (mean of `pes21_ab_favors` and `pes21_ab_deserve`; the French wording of `pes21_ab_col` differs: see `04b` notes).
13. M1 run separately on English and French respondents (`Q_Language`). M1 only: the West sample has 16 French respondents.
14. Urban × distance: M1 and M2 with `urban × log_dist_cwb_q4_km` and `urban × log_dist_cwb_q1_km` added (the secondary comparison of 4a; no predicted direction).

Removed by his rule of 2026-12-12: two-way nearest-reserve clustering, wild bootstrap, Conley SEs.

## 7. Reported whatever the result

- The sample flow (20,335 → 14,421 → 13,297 → 13,126 → 13,036 → 12,990; thermometer 12,262; West 3,255).
- β₄, β₁, their SEs, 95% CIs and, for β₄, the 90% CI against the band, for M1–M4.
- Every condition run (Montreal, A, B) and its effect on each verdict, with the labels above.
- All 14 robustness rows, in an appendix table.
- One verdict per hypothesis, in the words of §5: supported, not supported, inconclusive, Montreal-dependent, classification-sensitive, or "H1a's direction, below the smallest association of interest".
- Any departure from this plan, with its reason.
