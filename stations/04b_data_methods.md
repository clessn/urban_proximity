# Station 4b · Data and methods (DRAFT, 2026-12-12; revised 2026-12-15)

*DRAFT for his stamp. The section as it would appear in the paper, one sentence per line. Counts come from `stations/scratch/17_univariate.R` (descriptive only; no model of an outcome on any predictor), figures from `stations/figures/` (the file behind each figure number is listed in the notes of `05_results.md`). Corrected 2026-12-15: CWB year, H2 dropped, numbering; then the outcome renamed Indigenous resentment, H3 restated and its standard errors clustered by nearest reserve (see "Notes for him"). Methods sources: only what was read in full text is cited for a claim (see "Notes for him" at the end). The dated analysis plan is `stations/04c_analysis_plan.md`.*

---

## Data and methods

### Data

We use the 2021 Canadian Election Study (CES), an online survey of Canadian adults fielded in two waves: a campaign-period survey (CPS) and a post-election survey (PES) of the same respondents.
It asks several items about Indigenous peoples' conditions, records each respondent's federal electoral district (riding), and is large enough that most ridings hold dozens of respondents (median 37), so distance varies across many places rather than a few.

The second source describes reserves.
Indigenous Services Canada's Community Well-Being (CWB) index scores First Nations communities from 0 to 100 on income, education, labour-force activity and housing, from census data.
We use the 2016 score; where it is missing, we take the 2021 score, and then the 2011 one.
Of 1,021 communities in our reserve file, 626 have a score: 586 from 2016, 32 from 2021 and 8 from 2011.
Of the 395 without one, 383 have a census population below 65 (zero for 132 of them), and 12 have neither a score nor a census population; we return to these 12 below.
We call a reserve *well-off* if its score is in the top quarter of these 626 (CWB ≥ 65; 175 communities) and *poor* if it is in the bottom quarter (CWB ≤ 50; 167 communities).
The CWB measures a community's material conditions; it says nothing about how a community is governed, how it is seen, or what its neighbours know of it.

Distances are measured from the centroid of each respondent's riding to the centroid of each reserve, in Statistics Canada's Lambert projection; Figure 1 maps both.
Every respondent in a riding therefore gets the same distance.
This is coarse, especially in large rural ridings, but the riding is the finest location the CES records for all respondents.

### Sample

The sample is non-Indigenous respondents.
Of 20,335 such respondents, 14,421 answered at least one of the three resentment items in the PES, and 13,297 answered all three.
We keep only those who answered all three, so that every score rests on the same items; the 1,124 who answered one or two enter one robustness check.
We then drop 171 respondents whose riding is in a territory or is coded as unknown, which leaves 13,126.
Dropping the 136 missing on a control (most of them on gender, coded man or woman, or on the urban/rural item) leaves **12,990 respondents in 334 ridings**, the main analysis sample.
Of these, 12,262 also answered the feelings thermometer.
The poor-reserve hypothesis (H1b) is tested on the 3,255 who live in Saskatchewan, Alberta and British Columbia (90 ridings).
The 34 Montreal-area ridings hold 1,881 respondents (Figure A1).

### Variables

**Indigenous resentment (main outcome).**
In the United States, attitudes towards racial out-groups are often studied with a measure of "racial resentment toward Black Americans"; for Canada, Beauvais and Stolle (2022, 69) use items available in the CES to "construct a scale tapping into Indigenous resentment".
We follow them in the name and in the approach.
Our scale is not a copy of theirs, which was built on the 2019 CES for a sample of White Canadians.
Three PES items ask respondents how much they agree with a statement, on a five-point scale from "strongly disagree" to "strongly agree":
"Irish, Italian, Jewish and many other minorities overcame prejudice and worked their way up. Aboriginal peoples in Canada should do the same without any special favors";
"Over the past few years, Aboriginal peoples have gotten less than they deserve";
and "Generations of colonialism and discrimination have created conditions that make it difficult for Aboriginal peoples to work their way out of the lower class" (CES 2021 codebook, 255–257).
The first item has almost the same wording as a racial-resentment item of the American National Election Studies, with "Aboriginal peoples in Canada" in the place of "Blacks" (the American item is printed in Krashinsky 2025, 549).
We code each item from 0 to 1 so that higher values mean more resentment: agreeing with the first item, and disagreeing with the second and third.
"Don't know" answers are treated as missing.
The scale is the mean of the three (Figure 2; the items in Figure A2).
The items correlate between .61 and .69, form a single factor (eigenvalues 2.29 and .40; Figures A3 and A4), and have a Cronbach's α of .84; the scale's mean is .43 (SD .30).

The scale measures an attitude: the view that Indigenous peoples should get ahead without special favours, have not received less than they deserve, and are not held back by what colonialism and discrimination created.
It does not measure what respondents know about Indigenous peoples' conditions, and a high score does not show a factual error.
Critics of the American index argue that it can be conflated with attitudes towards racial policies (Krashinsky 2025, 546), and the first item leaves ours open to the same objection.
Nor does any of the three items ask directly whether Indigenous peoples face discrimination; that item was asked in the other wave, and it enters a four-item robustness scale (Figure A5).

The French questionnaire, answered by 26% of the sample (Figure A6), asks a different third item: social and economic conditions make it "à peu près impossible" (nearly impossible) for most Indigenous peoples to escape poverty (codebook, 257).
It is stronger ("nearly impossible", not "difficult") and names no cause, neither colonialism nor discrimination.
Both versions ask whether Indigenous peoples' conditions hold them back; disagreeing with either denies that disadvantage and counts towards resentment.
We therefore also run the scale without that item, and the main model separately for English and French respondents.

**Feelings towards Indigenous peoples (second outcome).**
The CPS asks respondents to rate "Indigenous peoples" on a thermometer from 0 ("really dislike") to 100 ("really like") (codebook, 171).
We reverse it and divide by 100, so that higher means colder (Figure 2; mean .31, SD .24).
It correlates .57 with the resentment scale.
It asks how much respondents like Indigenous peoples, not what they think Indigenous peoples deserve or why their conditions are what they are; the two overlap, and the thermometer has no hypothesis of its own.

**Distance to the nearest well-off reserve and to the nearest poor reserve (the two measures of interest).**
For each riding we take the distance in kilometres to the nearest reserve with CWB ≥ 65 and to the nearest with CWB ≤ 50, and use the natural log of distance plus one (Figure A7).
The median respondent is 62 km from a well-off reserve (interquartile range 28–87) and 218 km from a poor one (105–504).
The two log distances correlate at .21 across respondents and .11 within provinces, so they can enter one model.

Few Canadians live near a poor reserve: 6.4% of the sample is within 50 km of one, against 42.5% for a well-off reserve.
And 79% of the variance in distance to a poor reserve lies between provinces (32% for well-off reserves); within Ontario and Quebec it is mostly a gradient of 200 to 500 km towards two Quebec reserves, Lac Simon and Manawan (Figure A8).
Only in Saskatchewan, Alberta and British Columbia do people both live near poor reserves (medians 57–84 km) and differ much in how near.

**Unscored reserves.**
Twelve communities have neither a CWB score nor a census population, among them Kahnawake and Kanesatake, next to Montreal.
They would be the nearest reserve for much of greater Montreal, so we build two alternative distances: one that counts all twelve as well-off (scenario A) and one that counts them as poor (scenario B) (Figure A7).

**Distance to the nearest reserve of any kind** is used only in a robustness check (Figure A7).

**Controls.**
We control for traits associated both with where people live and with views of Indigenous peoples: age, education (eleven categories, entered as a scale from 1 to 11), whether the respondent was born in Canada, and whether they live in a suburb or a large town or city (coded 1) or in a rural area, a small town or a middle-sized town (coded 0) (Figures A9 and A10; age in Figure A11).
Gender (man or woman) is kept to make the estimates more precise, and province fixed effects compare respondents within the same province.
We do not control for household income, left-right self-placement or party, because where people live may shape them.
Controlling for a variable that may itself be affected by the variable of interest can bias its estimate; Montgomery, Nyhan and Torres (2018) show this for experiments and argue that the problem is likely greater in observational research.
Income and ideology enter one robustness check (Figure A12).

### Design

The main model is ordinary least squares regression of the resentment scale on the two log distances together, the controls and province fixed effects:

resentment = β₄ · log distance to well-off reserve + β₁ · log distance to poor reserve + controls + province + error.

Because distance is a property of the riding, the standard errors are clustered by riding.
When a predictor takes the same value for everyone in a group, even weak correlation of errors within the group can make default standard errors several times too small (Cameron and Miller 2015).
The CES sample is not drawn by riding, and the riding is the level at which distance is assigned, so that is where we cluster.^[Abadie et al. (2023) recommend clustering at the level of assignment when the sample is not drawn by cluster; we cite the arXiv version of their paper (v4, 2022).
Their case is the effect of a treatment, so we use the rule by analogy, for a distance that varies by riding.]
Cameron and Miller (2015) place the zone where cluster-robust standard errors become unreliable at fewer than 20 to 50 clusters, with no clear threshold and more needed when clusters are unequal in size; the 334 ridings are well above it, and the 90 Western ridings above it but less comfortably.

Ridings are not independent exposures, however.
Neighbouring ridings often have the same nearest reserve, and so much of their distance in common: the 334 ridings share 86 nearest well-off communities, and the 90 Western ridings share 30 nearest poor ones.
H3 is a claim that an association is too small to matter, and standard errors that are too small would make it too easy to support.
We therefore rest its verdict on standard errors clustered by nearest well-off reserve, the level at which the exposure varies.
This is a departure from the analysis plan, which clusters by riding, and we made it after the tests were run; we report both.
For β₄ it widens the interval, so here it can only weaken our claim.
H1a rests on the same coefficient, so we give its interval under both; it is not supported under either.
For H1b we keep riding clusters, as planned, and report the reserve-level ones beside them, since 30 clusters are few.

A negative coefficient means more of the outcome closer to the reserve: β₄ is the difference in the resentment scale associated with a one-unit difference in log distance to the nearest well-off reserve, holding distance to the nearest poor reserve, the controls and the province constant; β₁ is read the same way.
The model is linear on a bounded scale; with a mean of .43, this is a harmless simplification.

**Where each hypothesis is tested (Table 1).**
H1a against H3 is tested on β₄ in the national sample; H1b is tested on β₁ in the same model estimated on the West, because elsewhere a difference in distance to a poor reserve is mostly one between 200 and 500 km, which says little about living near one.
The national β₁ is a robustness check.

**H3, an association too small to matter, needs its own test.**
A coefficient that is not statistically significant does not show that there is no association; the data must also be shown to be inconsistent with associations large enough to matter (Rainey 2014, 1085).
We therefore set, before running the model, the smallest association that would matter: .027 on the 0–1 scale per log unit of distance.
This is .03 between a respondent at the first and one at the third quartile of distance to a well-off reserve (1.11 log units apart), which equals a tenth of the scale's standard deviation (.030) and a third of the gap between rural residents and city dwellers on the same scale (.031).
H3 is supported if the 90% confidence interval of β₄, with standard errors clustered by nearest well-off reserve, lies entirely inside −.027 to +.027, which is equivalent to two one-sided tests (TOST) at the .05 level (Rainey 2014, 1087).
If β₄ is significantly negative but its 90% interval still lies inside the band, we read the result as H1a's direction, below the smallest association of interest: H3 is supported, and H1a is not supported as a substantive association.
If the 95% interval includes zero and the 90% interval leaves the band, the result is inconclusive: neither H1a nor H3 is supported.

**Significance.**
Each test uses α = .05, two-sided.
Full support for the extrapolation hypotheses requires H1a and H1b to clear this level each on its own.
If one coefficient is significant and the other is not, we do not read that as a difference between them, since the difference between a significant and a non-significant estimate need not itself be significant (Gelman and Stern 2006, 329); the difference β₁ − β₄ is reported, with its own confidence interval, from the West model, where both are estimated together, and is not used as a test.
The thermometer results are shown with 95% confidence intervals and are not tested.

**Two conditions on every supported result.**
Greater Montreal holds 14.5% of the main sample and sits at the far end of the well-off axis or the near end, depending only on how Kahnawake and Kanesatake are classified.
A result counts as supported only if it also holds when the 34 Montreal-area ridings are dropped; one that holds only with them is reported as "Montreal-dependent".
A result whose sign or significance changes under scenario A or B is reported as "classification-sensitive".

**Weights.**
The main models are unweighted, and the same models with the PES survey weight are a robustness check.
The CES weights are built by raking to the 2016 census on four margins: province, gender, age group and education (CES 2021 codebook, 4).
All four are in our model.
When sampling probabilities vary only with the explanatory variables, weighting may be unnecessary for consistency and harmful for precision, and the contrast between weighted and unweighted estimates is a useful diagnostic (Solon, Haider and Wooldridge 2015); we report both.
Population shares, such as the share of Canadians living near a reserve, are weighted.

**What the design cannot do.**
People choose where to live, and the CES has no residential history, so we cannot rule out that people who already held certain views settled nearer or farther from a given kind of reserve.
All results are therefore associations: they describe whether the resentment scale is higher or lower among people who live closer to well-off or poor reserves, not what living there does to anyone.

**Robustness checks.**
Robustness rows do not override the main verdicts.
Each is reported whatever it shows, including the model with no controls, so that readers can see what the controls do to the estimates (Lenz and Sahn 2021):
(1) β₁ in the national sample;
(2) a multilevel model with a random intercept for each riding, which lets ridings differ in their average level instead of handling that difference only through the standard errors;
(3) without province fixed effects;
(4) adding the log distance to the nearest reserve of any kind;
(5) with the PES weight;
(6) the scale kept for respondents who answered one or two items;
(7) the four-item scale;
(8) each item on its own;
(9) adding income and left-right self-placement;
(10) each distance alone in the model;
(11) the two distances and province fixed effects with no other control;
(12) the scale without the third item;
(13) the main model run separately for English and French respondents;
(14) the interaction of urban residence with each distance, a secondary comparison with no predicted direction.

**Table 1. Hypotheses, coefficients and decision rules (main model; α = .05; band ±.027).**

| Hypothesis | Coefficient, sample | Supported if | Rival |
|---|---|---|---|
| H1a: closer to a well-off reserve, higher Indigenous-resentment scores | β₄, national | β₄ < 0, 95% CI excludes 0, 90% CI not inside the band (both with SEs clustered by nearest well-off reserve) | H3 |
| H3: no association with distance to a well-off reserve larger than the smallest one of interest | β₄, national | 90% CI inside [−.027, +.027], SEs clustered by nearest well-off reserve | H1a |
| H1b: closer to a poor reserve, lower Indigenous-resentment scores | β₁, West | β₁ > 0, 95% CI excludes 0 | none |

*SEs are clustered by riding except where the table says otherwise; the analysis plan clusters by riding throughout.*

The analysis plan, with these models, samples and rules, was written and dated in the project repository on 12 December 2026, before any of the tests above was run; it is not a pre-registration, since the same data had been explored before.
The plan also named a rival to H1b, which we dropped after the tests were run; it calls the main outcome "perceived privilege", and it words H3 as "not associated" (see the Disclosure in the hypotheses section).

---

## Notes for him (not part of the section)

**Calls of 2026-12-15 (second batch) and what changed here.**
- **Outcome renamed Indigenous resentment** (was perceived privilege). Items, coding and scores unchanged.
  - BeauvaisStolle2022, p. 69, read in `docs/literature/urban2b/txt/Beauvais2022.txt`: both quotes are exact. They give their scale as reliable (Table S4) and unidimensional (Figure S6), but the items are in a supplement we do not have, so the text does not say theirs and ours share items. Getting that supplement would settle it.
  - Krashinsky2025, read in `docs/literature/urban2b/txt/Krashinsky2025.txt`: the item is printed on p. 549 (Figure 2); p. 546 says the four questions are the traditional ones "used in the ANES" and reports the critics. That the CES item resembles the ANES one is **our** comparison of the two wordings; Krashinsky does not discuss the CES item. Krashinsky measures resentment towards Black people in Canada, not Indigenous peoples, and says so against Beauvais and Stolle (p. 547).
- **H3 restated**, and **its SEs clustered by nearest well-off reserve**: a departure, in the text, in 03's Disclosure and in 05's Departures. His reason: a top referee requires SEs at the level where exposure varies. This partly reverses his rule of 2026-12-12 (last line of these notes): reserve clustering is back, one-way, for the H3 verdict; the wild bootstrap and two-way clustering stay out.
- "Here it can only weaken our claim" is true of the national β₄ (SE .008 to .012). It is not a general property: the Western β₄'s SE goes down (.010 to .007).
- **α is the raw Cronbach's α, .84** (.84495), as S-tier papers report it; this replaces the α line below.
- Figures A2 and A5 (u02, u12) carried the old name and came from `scratch/17_univariate.R`; `05b_figures.R` now draws them.

**Corrected 2026-12-15** (fixes 4, 5, 8, 9 and 25 of `08_review_and_journal.md`, and his call to drop H2).
- **CWB year.** The text said 2021 first; the code takes 2016, then 2021, then 2011 (`R/02d_proximity_expanded.R` lines 112-117). Counted in `data-clean/reserves_expanded.rds`: 586, 32 and 8 of 626. The dated plan (`04c`, §2) has the old order and is not edited; it is listed under Departures in `05_results.md`.
- **The 383.** From `notes/bounds_unscored.md`, checked in the same file: every one has a census population below 65, and 132 have zero. The text does not say this is *why* they have no score: 16 scored communities also have a population below 65 in our file, and no CWB rule was opened.
- **α.** Superseded the same day: see above.
- **1.11 log units.** Quartiles 3.360 and 4.473 (log file). The dated plan's 1.09 is not edited; the band does not move (.027 × 1.11 = .030).
- **Retired figures replaced:** u01 and u03 by u19, u04 and u06 by u20, the age panel of u08 by u21 (u08 still shows it).

**Word count.** 2,930 words between the rules after the second batch of 2026-12-15 (the outcome paragraph and the clustering paragraph grew; fix 13 cuts this section hardest). Before it, 2,497 on 2026-12-15 (`wc -w` style; 2,407 the same way before that day's fixes). Earlier count: about 2,407 words for the section, table included, notes excluded (2,413 before his calls; left as is, to be trimmed at assembly). Per-control missing counts (moved here from the text): gender 57, education 13, born in Canada 21, urban/rural 47 (138; some respondents miss more than one, so 136 are dropped). The 1,124 partial answerers score higher on the items they answered (.457 against .431).

**Methods sources: what was read (2026-12-12, three reader agents, full text unless noted).**

| Source | Read? | Cited here for | Version read |
|---|---|---|---|
| Cameron & Miller 2015 | yes | clustering when the regressor is constant within cluster (p. 2, 6, 17); "few" = 20–50, no clear threshold, more for unbalanced (p. 3, 25) | author version, Cameron's site; **pages are the author version's**, map to JHR pages at assembly |
| Moulton 1990 | **no** (closed, no OA copy) | **not cited**; the claim is attributed to Cameron & Miller, who report it (author version p. 6). For your library if you want Moulton cited | — |
| Abadie et al. 2023 | yes | cluster at the level of assignment when sampling is not clustered (pp. 31–32) | arXiv v4 (2022); their frame is a treatment effect, our use for a continuous riding-level measure is an analogy |
| Rainey 2014 | yes | m and the 90% CI; equivalent to TOST; a null is not evidence of no effect (pp. 1083–1087) | published version, Rainey's site |
| Montgomery, Nyhan & Torres 2018 | yes | post-treatment bias; shown for experiments, argued (not shown) for observational work (manuscript p. 2) | author manuscript, Jan 2018 |
| Lenz & Sahn 2021 | yes | disclose the specification without controls (p. 16) | OSF preprint, Feb 2020; their focus is controls that inflate estimates |
| Solon, Haider & Wooldridge 2015 | yes | both consistent under exogenous sampling, unweighted "may be more precise", report both as a diagnostic | NBER WP 18859 (2013), via the Wayback Machine |
| Winship & Radbill 1994 | **abstract only** (closed) | **not cited** (abstract: "Where sampling weights are solely a function of independent variables included in the model, unweighted OLS estimates are preferred"). For your library access; it is the cleanest statement of our case | Crossref abstract |
| Gelman & Stern 2006 | yes | significant vs not significant is not a test of the difference (p. 329) | author version, journal pages |
| Holm 1979 | **no** (record only) | **dropped** (his call, 2026-12-12: no multiplicity adjustment; each hypothesis rests on its own coefficient at .05, two-sided) | — |
| Arceneaux & Nickerson 2009 | **no** (closed) | **dropped**: no longer cited. The multilevel row is described in one plain sentence without it. For your library if you want it back |
| Hartman & Hidalgo 2018 | **no** (Wiley and MIT copies blocked by bot checks) | **dropped**: Rainey alone carries TOST. Open https://dspace.mit.edu/handle/1721.1/126115 in a browser if you want it back |
| Ansolabehere et al. 2008, Steenbergen & Jones 2002, Stegmueller 2013, King et al. 2001, CGM 2011, Conley 1999 | not read | **dropped** (Option C gone; multilevel row needs no citation; imputation not discussed) |

**The PES weight (the check 4a flagged).** CES 2021 Technical Report and Codebook v2 (Dataverse doi:10.7910/DVN/XBZHKC), printed p. 4: "Marginal values were successively weighted according to province, as well as gender, age group, and education level. All population data were taken from the 2016 Canadian census." Raking on one-way margins, no crossed cells, no trimming mentioned; the PES weight comes from the same raking, with no separate attrition adjustment described. **All four margins are in our model** (province FE, gender, age, education), so the premise of unweighted-main holds, approximately: our age and education codings need not match their (unpublished) categories, and urban/rural and distance are not raking margins, which is fine (they are regressors, not the reason for unequal selection). No change proposed.

**His call on the French `pes21_ab_col` (2026-12-12), applied.** English: "Generations of colonialism and discrimination have created conditions that make it difficult for Aboriginal peoples to work their way out of the lower class." French (codebook p. 257): "Les conditions sociales et économiques sont telles qu'il est à peu près impossible pour la plupart des peuples autochtones de sortir de la pauvreté." The stamped three-item scale stays the main outcome; two robustness rows are added: (12) the scale without `pes21_ab_col`, (13) the main model (M1) run separately on English and French respondents. No language control. In the main sample 3,350 of 12,990 (25.8%) answered in French: 3,208 in Quebec, 142 outside it; 670 Quebecers answered in English. Row (13) is run on M1 only: the West has 16 French respondents (3,239 English), too few for a separate M2.

**Smaller things I decided mechanically from 4a and his calls (check them).**
- Main N is **12,990** (with urban/rural as a control, his call 2), not 13,036; thermometer N **12,262**; West **3,255** in 90 ridings (SK 259, AB 1,581, BC 1,415). The brief's 13,036 and 12,293 are the counts before the urban item.
- The West model keeps both distances and province FE, like the main model, and β₁ from it is the H1b test. The Montreal rule cannot bite there (no Montreal ridings in the West); for β₁ the Montreal condition applies to the national robustness row only.
- Because β₄ and the H1b β₁ now come from different samples, the β₁ − β₄ contrast is reported from the West model only.
- Province for the fixed effects is the riding's province (from the riding code), the same unit as the distances.
- Holm dropped (his call, 2026-12-12), a departure from 4a §2.8: the sentence and its citation are gone; each hypothesis rests on its own coefficient at α = .05, two-sided.
- Row (11), no controls (Lenz and Sahn), is in (his call). Rows (12) and (13) are the French-item rows; row (14) is 4a's urban × distance interaction.
- Univariate graphs now exist for every variable in the main and robustness models: U11 survey language, U12 `cps21_groupdiscrim_1` (asked of a CPS subsample: 3,324 of the 12,990 answered it). U02 and U08 fixed (caption cut off; overlapping labels and titles); all captions now wrap inside the figure.
- Two-way reserve clustering and the wild bootstrap are gone everywhere (his rule). One-way clustering by nearest well-off reserve came back on 2026-12-15, for the H3 verdict.
