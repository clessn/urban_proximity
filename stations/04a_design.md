# Station 4a · Design options and decisions (DRAFT, 2026-12-12)

> **Dated working station, kept as written; superseded in part on 2026-12-15:** the outcome "perceived privilege" is now Indigenous resentment (`03_hypotheses.md` v4; same items, same scores); H2 is dropped (`03_hypotheses.md`); H3 is "no association larger than the smallest one of interest" and its verdict rests on standard errors clustered by nearest well-off reserve, not by riding (`04b_data_methods.md`; `05_results.md`, Departures 3, 5 and 7).

*For his stamp. Part (a) only: the design and the choices to make before the data-and-methods section (4b) is written. No model here has the outcome on distance. Descriptive facts are from `stations/scratch/16_design_descriptives.R` (runs in ~10 s). Methods references come from `stations/scratch/16b_resolve_methods_dois.py`, which resolves each DOI from Crossref and gets citation counts from OpenAlex; none was typed from memory. Sign convention as in station 3: outcomes are 0–1, higher = more perceived privilege (or colder); β < 0 on log distance means more of the outcome closer to the reserve.*

---

## 0. The facts that drive the decisions (scratch/16)

**Sample.**
- Non-Indigenous CES 2021 respondents: 20,335. Answered at least one privilege item (PES): 14,421.
- All three items answered (the stamped rule): **13,297**. Answered one or two: 1,124.
- With a provincial riding: **13,126**. The other 171 have a territory riding (36) or an `xx999` "riding unknown" code (135), so they have no distance.
- Complete on the controls (age, gender, education, born in Canada): **13,036**. Adding the urban/rural item: 12,990.
- With the thermometer too (same respondents): **12,293**. The thermometer has 1,553 "don't know" (−99) answers among non-Indigenous respondents.
- 334 ridings in the scale sample. Respondents per riding: median 37, range 4–180.

**Outcomes (descriptive, no predictor).**
- Privilege scale: mean .431, **SD .299** (weighted .436 / .295).
- Thermometer, reversed: mean .313, SD .243.
- The two correlate at .57 on the same respondents.
- Share of variance between ridings: .055 for privilege, .020 for the thermometer.

**Distances (respondents, km).**

| | p10 | p25 | median | p75 | p90 | max |
|---|---|---|---|---|---|---|
| Nearest reserve, any kind | 9 | 18 | 35 | 66 | 84 | 255 |
| Nearest Q4 (CWB ≥ 65) | 13 | 28 | 62 | 87 | 106 | 432 |
| Nearest Q1 (CWB ≤ 50) | 56 | 105 | 218 | 504 | 573 | 800 |
| Q4, scenario A (12 unscored = Q4) | 10 | 20 | 40 | 72 | 105 | 432 |
| Q1, scenario B (12 unscored = Q1) | 21 | 52 | 119 | 168 | 258 | 701 |

**Within 50 km.**

| | Of a Q4 reserve | Of a Q1 reserve | Of both |
|---|---|---|---|
| Ridings (of 335) | 138 (41%) | 25 (7.5%) | 14 |
| Respondents (of 13,126) | 5,577 (42.5%; 45.0% weighted) | **837 (6.4%; 7.4% weighted)** | 607 |
| Urban respondents | 3,880 | 540 | |
| Rural/town respondents | 1,671 | 293 | |

- The 837 respondents within 50 km of a Q1 reserve are in AB (316), BC (398), SK (53), MB (38) and QC (32).
- Within 25 km: 3,083 respondents for Q4, 216 for Q1.

**Correlations of the log distances.**

| | Q4–Q1 | Q4–nearest | Q1–nearest |
|---|---|---|---|
| Ridings | .12 | .73 | .38 |
| Respondents | **.21** | **.73** | .40 |
| Respondents, within province | .11 | .72 | .23 |

- Under scenario A, Q4–Q1 = .23; under scenario B, −.09.
- VIF with province fixed effects: Q4 1.5 and Q1 **4.8** when the two enter together; 3.0, 5.0 and 3.3 when the nearest-reserve distance is added.
- For 60% of respondents, the nearest reserve of any kind is itself a Q4 reserve. For 2.4%, it is a Q1 reserve.

**Where the Q1 variation lies (the key fact).**
- **79% of the variance in log Q1 distance lies between provinces**, against 32% for Q4. The within-province SD is .41 for Q1 and .72 for Q4.
- **Two reserves account for most respondents' nearest Q1.** Lac Simon and Manawan are the nearest Q1 for about 7,600 of 13,126 respondents.
  - In Ontario, Lac Simon (QC) is the nearest Q1 for 3,813 of 4,666 respondents; the median Ontario respondent is 513 km from a Q1 reserve.
  - **42% of respondents have their nearest Q1 reserve in another province.**
- Within-province variation in Q1 distance is real only in BC, SK and AB: SD .69, .60 and .50, against .34 in ON and QC and .17 in MB.
- **Caveat on reserve names.** v2 stores no name for the nearest Q4 or Q1 reserve. The names above, the 42% cross-province share and the cluster counts below come from scratch/16's rebuild (Elections Canada 2013 ridings, as in scratch/07), which matches v2's Q4 and Q1 distances within 5 km for 92% and 91% of ridings. Option C's reserve clusters would rest on the same rebuild.

**Montreal CMA.**
- 34 ridings and **1,897 scale respondents (14.5%)**; 1,820 of them have the thermometer too.
- Under v2, **no Montreal riding is within 50 km of any scored Q4 or Q1 reserve**. Their nearest Q4 is Odanak (20 ridings) or Akwesasne (14), 56–92 km away. Their nearest Q1 is 172–218 km away.
- Scenario A (Kahnawake and Kanesatake counted as Q4) moves Montreal's Q4 distance to 7–53 km. Scenario B moves its Q1 distance to the same 7–53 km.
- Montreal therefore sits at the far end of the Q4 axis under v2 and at the near end under A, and that one reclassification decides where 14.5% of the sample falls. This is why the Montreal rule is needed, not a courtesy.
- Overall, scenario A changes the Q4 distance for 49 ridings (2,480 respondents). Scenario B changes the Q1 distance for 194 ridings (8,361 respondents).

**Possible cluster units.**

| Unit | Clusters | Comment |
|---|---|---|
| Ridings | 334 | |
| Distinct nearest-Q4 reserves | 85 | Largest: Odanak, 1,773 respondents |
| Distinct nearest-Q1 reserves | 48 | Largest: Lac Simon, 3,872 respondents |

---

## 1. Design options

**Option A: OLS on the 0–1 scale, both distances together, province fixed effects, SEs clustered by riding.**
- The model: `privilege ~ log_dist_cwb_q4_km + log_dist_cwb_q1_km + controls + province FE`. The same model on the reversed thermometer.
- **Buys:** a coefficient in scale points per log-km that he can read directly. TOST for H3 on a single coefficient. The specification of every exploratory run, so nothing changes silently. The templates' style (one table, one test per hypothesis).
- **Costs:** riding-level variance enters only through the SEs. A linear model on a bounded scale; harmless here, since the mean is .43 and no prediction comes near 0 or 1.
- **Methods support:**
  - Moulton (1990) on aggregate regressors with micro units: distance is a riding-level variable, so the SEs must be clustered by riding.
  - Cameron and Miller (2015) on cluster-robust inference, with 334 clusters, well above the few-cluster zone.
  - Arceneaux and Nickerson (2009, *Political Analysis*): with many clusters, cluster-robust OLS and multilevel models give similar inferences for upper-level predictors.

**Option B: a multilevel linear model with riding random intercepts and province fixed effects.**
- **Buys:** it models the riding variance (ICC .055) and uses partial pooling. It is more efficient when many ridings have few respondents (minimum 4).
- **Costs:** it assumes riding intercepts unrelated to the regressors, and it adds a layer to explain. With 334 ridings, it should agree with A (Arceneaux and Nickerson 2009).
- **Methods support:**
  - Steenbergen and Jones (2002, *AJPS*).
  - Stegmueller (2013, *AJPS*), on the number of upper-level units. His concern is ~20–30 countries, not 334 ridings, so our case is the comfortable one.

**Option C: as A, but with SEs that allow correlation between ridings that share a reserve.**
- Either two-way clustering by nearest-Q4 and nearest-Q1 reserve (Cameron, Gelbach and Miller 2011), or Conley (1999) spatial-HAC SEs.
- **Buys:** honest SEs for the fact that neighbouring ridings share one reserve. 7,500 respondents share two nearest Q1 reserves, so the Q1 slope rests on far fewer independent sources than 334.
- **Costs:** 48 Q1 clusters dominated by two, so the SEs are unstable and need a wild bootstrap. It is harder to explain, and the result depends on a distance cut-off (Conley).
- **Methods support:** Cameron, Gelbach and Miller (2011); Conley (1999); Abadie et al. (2023) on choosing the clustering level from the design.

**My pick: A.** It is the simplest design whose SEs match how distance is assigned (by riding), and H3's equivalence test needs exactly one coefficient with one SE. B and C go in the robustness appendix: B for the riding variance, C's two-way reserve clustering for the Q1 problem.

---

## 2. Decisions (one line each: options → my pick)

0. **Province fixed effects** (the biggest one). Options: (i) province FE; (ii) five region FE (Atlantic, QC, ON, Prairies, BC); (iii) no FE.
   → **(i) in the main model**, and say plainly what it does to Q1. With FE, β_Q1 is a within-province gradient. In ON and QC that gradient is mostly 200–500 km toward three Quebec reserves, so for most respondents it is not "living near a poor reserve". Without FE, β_Q1 becomes a West-versus-East contrast tangled with provincial political culture.
   - Robustness: (iii), labelled "between-province".
   - A **West-only Q1 check** (SK, AB, BC; n ≈ 3,300). There Q1 reserves are near (medians 57–84 km) and vary within province (SD .50–.69). Manitoba is left out: its Q1 distances barely vary (SD .17).
   - **His call:** whether the West-only check is promoted to the main H1b/H2 test.
1. **Controls.** Options: the April set (age, gender, education, born in Canada); plus urban/rural; plus income, ideology or party.
   → **The April set plus province FE, with urban/rural (binary) as a control too.**
   - Confounders: traits associated both with where people live and with the outcome. Age: younger and older Canadians are unevenly spread between cities, suburbs and the country. Born in Canada: immigrants are concentrated in a few large CMAs. Education: university graduates are concentrated in cities. Urban/rural: a property of the place, associated with the outcome (the rural gap of .092, `notes/rural_gap.md`) and with distance; distance to a reserve does not plausibly alter whether a place is urban.
   - **Gender** has no plausible association with distance from a reserve. It stays as a **precision control** (it is associated with the outcome) and for comparability with the April runs.
   - **Left out as possible mediators or consequences of place** (Montgomery, Nyhan and Torres 2018): ideology and party (37% of the rural gap, `notes/rural_gap.md`), the riding's Indigenous share and contact. Income is left out as both a sorting variable and a possible consequence of place. Income and ideology go in a robustness row, reported whatever they show (Lenz and Sahn 2021 on disclosing control choices).
   - **His call:** urban as a control in the main model (costs 46 respondents) or only as the secondary comparison.
   - Note: gender is coded man/woman, as in the April scripts. 58 scale respondents (another answer, or none) drop out.
2. **Survey weights.** Options: PES weight (`pes21_weight_general_all`); CPS weight (used for the station-1 shares); unweighted.
   → **Unweighted main models, weighted (PES) as robustness.**
   - Reason: if the weights are built on variables the model controls for (age, gender, province, likely education), unweighted OLS is the more efficient choice (Winship and Radbill 1994; Solon, Haider and Wooldridge 2015). The weights cost efficiency: design effect 1.68, effective N ≈ 7,900. That premise depends on the codebook check below.
   - Population shares (the 45% / 7%) stay weighted.
   - Use the PES weight, not the CPS one, because the outcome is a PES item.
   - **To check before 4b:** the list of weighting variables in the CES 2021 codebook (not verified here).
3. **Clustering level.** Options: riding (334); nearest reserve (85 Q4, 48 Q1, two-way); province (10, too few).
   → **Riding**, the level at which distance is assigned (Abadie et al. 2023). Two-way nearest-reserve clustering with a wild bootstrap as robustness (Option C).
4. **`log_dist_nearest_km`.** Options: in the main model; robustness only; out.
   → **Robustness only.**
   - It correlates .73 with Q4 distance, and the nearest reserve is itself Q4 for 60% of respondents. Adding it turns β_Q4 into "Q4 net of any reserve" and removes most of Q4's variation (VIF 3.0).
   - Station 3 dropped the any-reserve hypothesis. Reported as a robustness row.
5. **Q4/Q1 collinearity.**
   → **Not a problem: keep both in one model, as stamped.**
   - r = .21 across respondents, .11 within province.
   - The VIF of 4.8 on Q1 reflects province FE absorbing Q1's between-province variance, not from Q4 (decision 0).
   - Each slope is also reported in a model on its own, as a footnote.
6. **Missing data on the three items.** Options: the stamped rule (all three answered); `na.rm` (any item, as in `R/04`); multiple imputation (King et al. 2001).
   → **The stamped rule.**
   - The 1,124 respondents with one or two items score higher (.457 against .431), so they are not ignorable noise.
   - Including them on a mean of fewer items mixes scales of different reliability.
   - `na.rm` as one robustness row. Imputation is not worth it for 8% of the PES respondents.
   - Listwise deletion on controls loses 90 more respondents.
7. **H3's equivalence band.** Options: 0.05 SD standardised (±.017); my anchor below (±.027); half a response step on one item over the IQR (±.038).
   → **±.027 per log-km**, tested by **TOST at α = .05**: the 90% CI of β_Q4 must lie inside [−.027, +.027] (Rainey 2014; Hartman and Hidalgo 2018).
   - Reasoning: the smallest difference that matters is .03 on the 0–1 scale between a respondent at the 25th and one at the 75th percentile of Q4 distance (28 and 86 km, 1.09 log units). That is .03 / 1.09 = .027 per log unit.
   - Two anchors, neither taken from any distance estimate, both land on .03:
     - a tenth of the scale's SD (.030);
     - a third of the raw rural–city gap on the same scale (.092 / 3 = .031).
   - **Disclosure:** the exploratory urban Q4 slope (−.015, SE .007, scratch/06) is known, and it falls inside this band. The band was set from the two anchors, not from that number. He should judge whether ±.027 reads as tuned.
   - **Feasibility:** with SEs of about .007, the 90% CI half-width is about .012. Equivalence is therefore reachable only if |β̂_Q4| < ~.015.
   - **What the band decides, on a hypothetical estimate equal to the exploratory one.** That exploratory number is a different quantity: the urban slope in an interaction model, on the `na.rm` scale. Take β̂_Q4 = −.015 with SE .007 anyway: its 90% CI is about [−.027, −.004], and its 95% CI excludes 0.
     - With **±.017**, the CI is not inside the band: H3 not supported, H1a supported.
     - With **±.027**, the CI sits on the edge of the band. Under the overlap rule below, H3 would be supported, by a hair.
     - With **±.038**, the CI is well inside the band: H3 supported. The band then calls an association of .04 across the IQR negligible.
   - **Overlap rule** (β_Q4 significantly below 0 *and* the 90% CI inside the band). Options:
     - (a) "H1a's direction, below the smallest association of interest": H3 supported, H1a not supported as a substantive association.
     - (b) "H1a supported, below the smallest association of interest": H3 not supported.
     → **(a)**, because the band is defined as the smallest association that matters. **His call.**
8. **α and correction.**
   → **α = .05, two-sided, for each of the two coefficients** (β_Q4 tests H1a against H3; β_Q1 tests H1b against H2, whose predictions are opposite signs on one coefficient).
   - "Full support for his hunch" (H1a and H1b together) is a conjunction: each must clear .05 on its own, which needs no correction.
   - A claim about one side alone uses Holm-adjusted p over the two coefficients. Holm's paper did not resolve on Crossref (Scand. J. Stat. 1979), so it needs his call or a manual DOI.
   - The Montreal and A/B runs are conditions that a supported result must also meet, not extra tests, so they get no correction.
   - The thermometer is reported with 95% CIs and no test.
   - The Q1 − Q4 contrast is reported, never used as the test (Gelman and Stern 2006).

**Every test, run in this grid (so the analysis plan can be written mechanically):**
- Outcome {privilege, thermometer} × sample {all, without the 34 Montreal ridings} × distances {v2, A, B}.
- Main: privilege × all × v2. A hypothesis counts as supported only if it also holds without Montreal. If it holds with Montreal but not without, it is "Montreal-dependent".
- **To fix in the plan:** how A and B enter the verdict (his call). My suggestion: report them, and call a result "classification-sensitive" if A or B flips its sign or its significance.
- Robustness rows: multilevel (B); two-way reserve clusters with a wild bootstrap (C); no province FE; West only (Q1); `+ log_dist_nearest_km`; PES-weighted; `na.rm` scale; 4-item scale; each item on its own; `+` income and ideology; urban × distance (the secondary comparison, no predicted direction).

---

## 3. Sketch of section 4b (for shape, not prose)

**Data.**
- CES 2021: the online campaign-period survey (CPS) and its post-election wave (PES), with respondents located by federal riding.
- Why these data: the only large Canadian survey with items on Indigenous disadvantage, and enough respondents per riding.

**Sample.**
- Non-Indigenous respondents who answered all three PES items and live in a provincial riding with a known code: N = 13,036 with controls; 12,293 with the thermometer.
- The 171 territory and unknown-riding cases are excluded, and the 1,124 partial answerers are listed.

**Variables, each with a univariate graph.**
- The perceived-privilege scale: the three wordings quoted, coding, factor analysis (α .84, one factor), and its imperfection (an attitude, not knowledge).
- The reversed thermometer.
- The three log distances: the CWB index, Q4 and Q1 cut-offs over 626 scored communities, riding-centroid distance (v2), and the two unscored-reserve scenarios.
- Urban/rural; the controls.
- A map of nearest-Q4 and nearest-Q1 distance by riding.

**Design.**
- Option A, its justification, and what it cannot rule out: selection into place, with no residential history in the CES.
- The Q1 caveat (between-province variance, two reserves).
- The Montreal rule; H3's band and TOST; α and the correction; the robustness grid.
- A pointer to the dated analysis plan and the Disclosure paragraph from station 3.

---

## 4. Methods references (DOIs resolved by `scratch/16b`; OpenAlex citation count)

**Within the tier rule** (S-tier journal or highly cited classic):
- Rainey 2014, *AJPS* 58(4): 1083–1091, 10.1111/ajps.12102 (288)
- Hartman and Hidalgo 2018, *AJPS* 62(4): 1000–1013, 10.1111/ajps.12387 (240)
- Montgomery, Nyhan and Torres 2018, *AJPS* 62(3): 760–775, 10.1111/ajps.12357 (927)
- Arceneaux and Nickerson 2009, *Political Analysis* 17(2): 177–190, 10.1093/pan/mpp004 (224)
- Lenz and Sahn 2021, *Political Analysis* 29(3): 356–369, 10.1017/pan.2020.31 (181)
- Steenbergen and Jones 2002, *AJPS* 46(1): 218ff, 10.2307/3088424 (1,711)
- Stegmueller 2013, *AJPS* 57(3): 748–761, 10.1111/ajps.12001 (964)
- King, Honaker, Joseph and Scheve 2001, *APSR* 95(1): 49–69, 10.1017/s0003055401000235 (1,981)
- Moulton 1990, *REStat* 72(2): 334ff, 10.2307/2109724 (3,072), as a classic
- Cameron and Miller 2015, *J. Human Resources* 50(2): 317–372, 10.3368/jhr.50.2.317 (7,403), as a classic
- Cameron, Gelbach and Miller 2011, *JBES* 29(2): 238–249, 10.1198/jbes.2010.07136 (3,722), as a classic
- Conley 1999, *J. Econometrics* 92(1): 1–45, 10.1016/s0304-4076(98)00084-0 (3,315), as a classic

**Outside the tier rule, for his call** (methods journals, not political science; cited often enough to pass as classics, but recent or not field classics):
- Abadie, Athey, Imbens and Wooldridge 2023, *QJE* 138(1): 1–35, 10.1093/qje/qjac038 (2,144)
- Solon, Haider and Wooldridge 2015, *J. Human Resources* 50(2): 301–316, 10.3368/jhr.50.2.301 (1,757)
- Winship and Radbill 1994, *Sociol. Methods & Research* 23(2): 230–257, 10.1177/0049124194023002004 (1,647)
- Gelman and Stern 2006, *Am. Statistician* 60(4): 328–331, 10.1198/000313006x152649 (1,730)

**Not resolved, not cited:** Holm 1979 (*Scand. J. Stat.*). Lakens 2017 is not needed: Rainey and Hartman and Hidalgo cover TOST within the tier.
**Not read in full text:** all of the above. What each is cited for here comes from recall, not from reading. That includes Arceneaux and Nickerson, which carries the case for A over B. Station 4b reads each one before the paper attributes a claim to it.

---

## Decisions he must make (summary)

1. Province FE in the main model, and whether the West-only Q1 check becomes the main H1b/H2 test (§2.0).
2. Urban/rural as a control in the main model, or only as the secondary comparison (§2.1).
3. H3's band: ±.027 per log-km with TOST, or ±.017 or ±.038. The overlap rule, (a) or (b) (§2.7).
4. How scenarios A and B enter the verdict (§2 grid).
5. The methods references outside the tier rule (§4).
6. Pick among Options A, B, C (§1).
