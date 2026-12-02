# Why are rural Canadians more negative towards Indigenous peoples? Four tests

*2026-12-02. Script: `stations/scratch/11_rural_gap.R` (full output printed by the script, ~35 s). Station 1 evidence for choosing the question, not the paper's specification.*

**Setup.**
- Outcome: the 3-item scale from scratch/09 (favors, deserve, colon; 0–1, higher = more negative). Same conventions as 06/09/10: non-Indigenous respondents, "don't know" = NA, OLS with province FE, SE clustered by riding.
- Rural measure (`pes21_rural_urban`): **rural/town** (1–3, N = 4,279), **suburb** (4, 3,491), **city** (5, reference, 6,578).
- Sample: respondents with a rural_urban answer (so PES respondents only) and a v2 riding (N = 14,348).
- The raw means reproduce the brief's .49 / .47 / .48 / .44 / .40.

**Coding choices to check.**
- **Income (a deviation from the brief, forced by the data).** `cps21_income_cat` was a follow-up for the 1,214 people who refused the dollar amount or typed 0; nobody else answered it (the script asserts this). Everyone else gave only `cps21_income_number`.
  - Income = the bracket where it was asked; otherwise the amount, cut at the same 8 brackets.
  - The 17 amounts of $10M or more are set to NA, as is "don't know".
- **Religion:** none = none + agnostic; Catholic; Protestant = Anglican, Baptist, Lutheran, Evangelical, Presbyterian, "Protestant", United, Christian Reformed, Salvation Army, Mennonite; other = everything else, including Orthodox, Jehovah's Witness and Mormon. DK = NA.
- **Party ID:** LPC / CPC / NDP / BQ / Green + other / none. DK = NA.
- **Left-right:** -99 = NA.
- **Group thermometers:** read from the CES 2021 codebook (public release, 2023-11-01): `_1` racial minorities, `_2` immigrants, `_3` francophones, `_4` Indigenous peoples, `_6` feminists, `_7` Americans.

## Test 1. Composition

**One common sample** for steps (a)–(d) (N = 10,316, 79% of step (a)). The loss is mostly left-right DK (1,510) and party DK (812).

Rural/town minus city on the 3-item scale; suburb is in every model.

Gelbach column: the share of the step-(a) gap that each block explains in a Gelbach decomposition, (a) → (d), on the same sample. Order-invariant, unlike the steps. Cluster bootstrap by riding, 500 reps.

| Step | Gap (SE) | 95% CI | % of (a) | Weighted gap | Gelbach: block explains (boot SE) |
|---|---|---|---|---|---|
| (a) province FE, full step-(a) sample, N = 13,079 | +.084 (.008)** | [.069, .099] | | | |
| (a) province FE | +.092 (.008)** | [.075, .108] | 100 | +.104 (.009)** | |
| (b) + age, female, educ, born_canada | +.070 (.008)** | [.055, .086] | 77 | +.083 (.009)** | .014 (.002) = 15% |
| (c) + income, religion, union | +.066 (.008)** | [.051, .081] | 72 | +.079 (.008)** | .002 (.001) = 2% |
| (d) + left-right, party ID | +.043 (.007)** | [.030, .056] | 47 | +.052 (.008)** | .034 (.004) = 37%; unexplained .043 = 47% |
| (d), DK on left-right and party kept as categories, N = 12,038 | +.040 (.006)** | [.028, .053] | | | |

- The largest single contributors are left-right (.016), CPC ID (.011) and education (.009). Rural respondents sit .49 points further right on the 0–10 scale.
- **Suburb gap:** +.052 at (a), +.020 at (d), both p < .01.
- **The 5 categories** at (d): village +.046, small town +.031, middle town +.054, suburb +.020 (all p < .01). There is still no gradient among the three non-city groups.
- **Own log distance to the nearest CMA:** +.019 per log-km at (a), +.010 at (d), both p < .01. From the city to 50 km out, that is +.076 at (a) and +.039 at (d).

## Test 2. Deservingness or history?

Rural/town minus city. Each outcome uses its own complete-case sample, the same for (b) and (d). z = gap divided by the outcome's SD.

| Outcome | Type | N | City mean | Gap (b) | z (b) | Gap (d) | z (d) |
|---|---|---|---|---|---|---|---|
| `favors` | deservingness | 10,773 | .436 | +.077 (.009)** | .22 | +.047 (.007)** | .13 |
| `deserve` | deservingness | 10,595 | .387 | +.064 (.009)** | .19 | +.040 (.008)** | .12 |
| `colon` | history | 10,685 | .343 | +.068 (.009)** | .21 | +.042 (.008)** | .13 |
| `therm_neg` | affect | 10,522 | .298 | +.021 (.006)** | .09 | +.009 (.005)+ | .04 |
| `discrim` | discrimination (subsample) | 2,811 | .329 | +.047 (.013)** | .17 | +.025 (.012)* | .09 |

**Stacked test, how it was done.**
- Sample: the 10,316 respondents with all 3 items and every control.
- Each item is z-scored on that sample, then stacked long (3 rows per respondent).
- Design: the fully interacted model, item × (intercept, rural/town, suburb, controls, province FE). Its point estimates equal the 3 separate regressions (asserted).
- SE clustered by respondent; clustering by riding gives the same answers.

**Contrast ½(favors + deserve) − colon:**
- (b) +.002 (SE .018), p = .89
- (d) +.002 (SE .018), p = .91

**Pairwise contrasts at (d):**
- favors − colon +.011, p = .60
- deserve − colon −.007, p = .71
- favors − deserve +.019, p = .36

## Test 3. Visible poverty (his mechanism)

**Who is in it.**
- Rural/town respondents with the scale and the (b) controls: 3,854.
- **2,936 (76%) have a scored nearest reserve:** 220 ridings, 92 distinct reserves.
- Unscored nearest reserves: Kahnawake (245 respondents), Kanesatake (114), Doncaster (106), and others. So the Montreal area mostly drops out.
- **Q1 (CWB ≤ 50, the reserve-level quartile as in v2):** 239 rural respondents in **13 ridings** (13 reserves, mostly Alberta: Montana, Samson, Pigeon Lake, Big Horn; also Wemotaci, Manawan, Fort Albany and others). With so few clusters, the clustered SEs on Q1 are not reliable.
- Rural respondents' distance to their nearest reserve: median 46 km (p10 15, p90 106).

**Rural/town only.** Model: scale ~ X × log(km + 1) + (b) controls + province FE. The prediction is CWB < 0 near the reserve (or Q1 > 0), fading with distance.

| X | N | No interaction | Interaction | Effect at 10 km | At 25 km | At 50 km |
|---|---|---|---|---|---|---|
| CWB / 10 | 2,936 | −.005 (.007) | −.010 (.009) | +.007 (.014) | −.001 (.009) | −.007 (.008) |
| Q1 | 2,936 | +.003 (.017) | −.006 (.016) | +.011 (.026) | +.006 (.018) | +.002 (.018) |

**All respondents with a scored nearest reserve (N = 9,690).** Model: X × (rural/town + suburb) + log distance + (b) controls + province FE.
- **CWB / 10:** city slope −.006 (.007); rural/town slope −.013 (.006)*; rural − city −.007 (.009), p > .1.
- **Q1:** city slope +.107 (.031)**; rural/town slope +.031 (.016)+; rural − city −.076 (.029)**.
  - The city Q1 slope rests on 71 suburb/city respondents in 9 ridings near Alberta and Quebec reserves. It cannot carry weight.

## Test 4. Specific to Indigenous peoples?

**Coding.**
- Spending: "spend less" = 1, same = .5, more = 0; DK = NA.
- Thermometers: (100 − x)/100.
- Housing and childcare were each asked of half the sample.

**Columns.**
- "Indig − this" is the Indigenous item's z-gap minus this item's z-gap. It is stacked on the respondents who answered both items, as in Test 2, with SE clustered by respondent.
- p (riding) is the same (d) contrast clustered by riding.

| Item | N | City mean | Gap (b) | z (b) | Gap (d) | z (d) | Indig − this (b) | Indig − this (d) | p (riding), d |
|---|---|---|---|---|---|---|---|---|---|
| **Spend: reconciliation with Indigenous peoples** | 10,537 | .394 | +.066 (.010)** | .17 | +.038 (.009)** | .10 | | | |
| Spend: immigrants & minorities | 10,650 | .510 | +.054 (.009)** | .15 | +.024 (.008)** | .07 | +.010 (.025) | +.025 (.025) | .34 |
| Spend: environment | 10,810 | .221 | +.058 (.009)** | .17 | +.025 (.007)** | .07 | −.014 (.026) | +.008 (.027) | .75 |
| Spend: affordable housing (half) | 5,353 | .188 | +.043 (.011)** | .14 | +.021 (.010)* | .07 | +.060 (.038) | +.046 (.038) | .27 |
| Spend: education | 10,727 | .225 | +.025 (.007)** | .09 | +.009 (.007) | .03 | +.080 (.030)** | +.062 (.030)* | .03 |
| Spend: childcare (half) | 5,206 | .309 | +.032 (.013)* | .09 | +.004 (.012) | .01 | +.048 (.038) | +.063 (.039) | .10 |
| Spend: justice/law | 10,668 | .409 | −.032 (.009)** | −.10 | −.016 (.008)* | −.05 | +.258 (.035)** | +.138 (.032)** | <.001 |
| Spend: defence | 10,611 | .540 | −.031 (.009)** | −.09 | −.009 (.008) | −.03 | +.252 (.035)** | +.120 (.032)** | <.001 |
| **Therm: Indigenous peoples** | 10,522 | .298 | +.021 (.006)** | .09 | +.009 (.005)+ | .04 | | | |
| Therm: racial minorities | 10,435 | .297 | +.025 (.006)** | .11 | +.012 (.005)* | .05 | −.023 (.019) | −.016 (.019) | .39 |
| Therm: immigrants | 10,570 | .309 | +.026 (.006)** | .11 | +.012 (.005)* | .05 | −.024 (.020) | −.014 (.020) | .48 |
| Therm: feminists | 10,440 | .381 | +.037 (.007)** | .14 | +.015 (.006)* | .06 | −.050 (.023)* | −.021 (.023) | .38 |
| Therm: francophones | 10,254 | .323 | +.007 (.007) | .03 | +.000 (.006) | .00 | +.059 (.024)* | +.039 (.023)+ | .16 |
| Therm: Americans | 10,595 | .459 | −.003 (.006) | −.01 | +.006 (.006) | .03 | +.099 (.030)** | +.011 (.028) | .69 |

## What the four tests say

1. **Composition:** controls halve the gap (.092 → .043, still CI .030–.056). Demographics explain 15%, income/religion/union 2%, and left-right + party ID 37%.
2. **Deservingness vs history:** the gap is the same on `favors`, `deserve` and `colon` (z ≈ .12–.13; contrast +.002, p ≈ .9). It is much smaller on the thermometer (z .04).
3. **Visible poverty:** no support. Among rural respondents, the nearest reserve's CWB has no effect near or far (+.007 at 10 km, the wrong sign). Q1 rests on 13 ridings.
4. **Specificity:** the reconciliation-spending gap is the largest spending gap, but not significantly larger than immigrants/minorities, environment or housing. The Indigenous thermometer gap is no larger than for racial minorities, immigrants or feminists. Francophones and Americans show no gap.
5. **Overall:** a robust rural gap that is about half ideology. It is not item-specific, not reserve poverty, and part of a wider rural pattern on progressive spending and some minority groups, with Indigenous policy at its upper end.

**Robustness scope:** the weighted, 5-category and own-distance versions were run for Test 1 only. Tests 2–4 use the main 3-group measure, unweighted.

## Open for him

- **Income coding** (above) replaces the brief's `cps21_income_cat`. It matters little: income, religion and union together explain 2%.
- **Framing (his call):** whether the paper treats the rural gap as Indigenous-specific or as one case of the general rural–urban cleavage. Test 4 leans to the latter.
- **Should step (d) be in the main composition test?** Left-right and party ID are plausibly mediators. Steps (b)/(c) give the "pure composition" answer: 23–28% explained.
- **Q1 cutoff** (reserve-level CWB ≤ 50) leaves 13 rural ridings. A respondent-level quartile of nearest-reserve CWB (p25 = 62 among rural respondents) would give more cells, but it would no longer mean "poor reserve" in v2's sense. Not run.
