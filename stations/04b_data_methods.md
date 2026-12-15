# Station 4b · Data and methods (DRAFT, 2026-12-12; revised 2026-12-15)

*DRAFT for his stamp; cut to length 2026-12-15 (seventh batch), the rest in Supplement S3 and S4. The section as it would appear in the paper, one sentence per line. Counts come from `stations/scratch/17_univariate.R` (descriptive only; no model of an outcome on any predictor), figures from `stations/figures/` (the file behind each figure number is listed in the notes of `05_results.md`). Corrected 2026-12-15: CWB year, H2 dropped, numbering; then the outcome renamed Indigenous resentment, H3 restated and its standard errors clustered by nearest reserve (see "Notes for him"). Methods sources: only what was read in full text is cited for a claim (see "Notes for him" at the end). The dated analysis plan is `stations/04c_analysis_plan.md`.*

---

## Data and methods

### Data

We use the 2021 Canadian Election Study (CES), an online survey of Canadian adults in two waves: a campaign-period survey and a post-election survey of the same respondents.
It records each respondent's federal electoral district (riding), and most ridings hold dozens of respondents (median 37), so distance varies across many places.

Of the 1,021 reserves, 626 have a Community Well-Being (CWB) score: the 2016 one or, where it is missing, the 2021 and then the 2011 one.
The top quarter of these scores makes 175 reserves *well-off*, and the bottom quarter makes 167 *poor*.
Of the 395 without a score, 383 have a census population below 65; the other 12 have neither a score nor a census population, among them Kahnawake and Kanesatake, next to Montreal.
The index measures a community's material conditions; it says nothing about how it is governed or seen, or what its neighbours know of it.

Distances run from the centroid of each respondent's riding to the centroid of each reserve (Figure 1), so every respondent in a riding gets the same distance.
This is coarse, but the riding is the finest location the CES records for all respondents.

### Sample

The sample is non-Indigenous respondents in the ten provinces who answered all three resentment items and have no missing control: **12,990 respondents in 334 ridings**.
Of these, 12,262 also answered the feelings thermometer.
H1b is tested on the 3,255 who live in Saskatchewan, Alberta and British Columbia (90 ridings), which we call the West.
Supplement S3 gives each step, every variable's distribution and the full item wordings.

### Variables

**Indigenous resentment (main outcome).**
We follow Beauvais and Stolle (2022, 69) in the name and in the approach, though our scale is not a copy of theirs.
Three post-election items ask respondents how much they agree, on five points, that:
"Irish, Italian, Jewish and many other minorities overcame prejudice and worked their way up. Aboriginal peoples in Canada should do the same without any special favors";
"Over the past few years, Aboriginal peoples have gotten less than they deserve";
and "Generations of colonialism and discrimination have created conditions that make it difficult for Aboriginal peoples to work their way out of the lower class" (CES 2021 codebook, 255–257).
We code each item from 0 to 1 so that higher values mean more resentment, and take the mean (Figure 2).
The items form a single factor, with a Cronbach's α of .84; the scale's mean is .43 (SD .30).
The scale records an attitude: it does not measure what respondents know about Indigenous peoples' conditions, and a high score does not show a factual error.
The first item is worded almost like one of the American racial-resentment items, whose critics argue that the index can be conflated with attitudes towards racial policies (Krashinsky 2025, 546); ours is open to the same objection.
The French questionnaire, answered by 26% of the sample, asks a different third item: that conditions make it nearly impossible for most Indigenous peoples to escape poverty, with no cause named.
Disagreeing with either version denies that conditions hold Indigenous peoples back and counts towards resentment, but the French one is stronger, so we also run the scale without it, and the main model separately by language.

**Feelings towards Indigenous peoples (second outcome).**
A campaign-period thermometer runs from 0 ("really dislike") to 100 ("really like"); we reverse it and divide by 100, so that higher means colder (mean .31, SD .24).
It correlates .57 with the resentment scale, but asks how much respondents like Indigenous peoples, not what they think Indigenous peoples deserve.

**Distance to the nearest well-off and to the nearest poor reserve.**
We use the natural log of kilometres plus one.
The median respondent is 62 km from a well-off reserve and 218 km from a poor one; the two log distances correlate at .21, so they can enter one model.
Few live near a poor reserve: 6.4% of the sample is within 50 km of one, against 42.5% for a well-off reserve (unweighted).
And 79% of the variance in distance to a poor reserve lies between provinces.
Only in the West do people both live near poor reserves and differ much in how near, which is why H1b is tested there.

**Unscored reserves.**
The 12 communities with neither a score nor a census population would be the nearest reserve for much of greater Montreal.
We build two alternative distances: all twelve count as well-off (scenario A) or as poor (scenario B).

**Controls.**
We control for traits associated both with where people live and with views of Indigenous peoples: age, education, birth in Canada, and living in a suburb or a large town or city rather than in a smaller place.
Gender is kept for precision, and province fixed effects compare respondents within the same province.
We leave out income, left-right self-placement and party, because where people live may shape them, and controlling for such variables can bias the estimate (Montgomery, Nyhan and Torres 2018); the first two enter one robustness check.

### Design

The main model is an ordinary least squares regression of the resentment scale on both log distances, unweighted:

resentment = β₄ · log distance to well-off reserve + β₁ · log distance to poor reserve + controls + province + error.

A negative coefficient means more resentment closer to the reserve.
H1a and H3 are tested on β₄ in the national sample, and H1b on β₁ in the same model estimated on the West (Table 1); each test uses α = .05, two-sided.
Extrapolation as a whole requires both H1a and H1b.

**Standard errors.**
Distance is a property of the riding, and when a predictor takes the same value for everyone in a group, default standard errors can be several times too small (Cameron and Miller 2015).
We therefore cluster by riding, the level at which distance is assigned (Abadie et al. 2023).
But ridings are not independent exposures: the 334 ridings share 86 nearest well-off reserves, and the 90 Western ones share 30 nearest poor ones.
H3 claims that an association is too small to matter, and standard errors that are too small would make it too easy to support.
We therefore rest its verdict on standard errors clustered by nearest well-off reserve, a departure from the analysis plan made after the tests were run, and report both.
H1a rests on the same coefficient, so we give its interval under both.
For H1b we keep riding clusters, as planned, and report the reserve-level ones beside them, since 30 clusters are few.

**The test of H3.**
A coefficient that is not statistically significant does not show that there is no association; the data must also be inconsistent with associations large enough to matter (Rainey 2014, 1085).
Before running the model, we set the smallest one that would matter at .027 per log unit of distance, which is .03 between the first and third quartiles of distance to a well-off reserve: a tenth of the scale's standard deviation, and a third of the gap between rural residents and city dwellers.
H3 is supported if the 90% confidence interval of β₄ lies entirely inside −.027 to +.027, which is equivalent to two one-sided tests at the .05 level (Rainey 2014, 1087).
If β₄ is significantly negative but that interval still lies inside the band, we read the result as H1a's direction, below the smallest association of interest: H3 is supported, and H1a is not.
If the interval leaves the band and the 95% interval includes zero, the result is inconclusive.

**Two conditions on every supported result.**
Greater Montreal holds 14.5% of the main sample and sits at the far or the near end of the well-off axis, depending only on how Kahnawake and Kanesatake are classified.
A result that holds only with the 34 Montreal-area ridings is reported as "Montreal-dependent", not as supported; one whose sign or significance changes under scenario A or B, as "classification-sensitive".

**Robustness.**
The plan sets fourteen checks, among them a multilevel model, survey weights, other versions of the scale, other sets of controls, and interactions with urban residence; each is reported whatever it shows, and none overrides a verdict (Supplement S4).
The main models are unweighted because the four margins behind the survey weights (province, gender, age and education) are all in the model.

**Replication.**
We run the dated models on the 2025 CES (11,661 respondents, same ridings; only the urban question differs), where H1a and H1b are again not supported, H3 is supported (classification-sensitive), and the 2021 regional pattern, predicted in writing beforehand, is partly replicated (Supplement S14).
Our verdicts stay those of 2021.

**What the design cannot do.**
People choose where to live, and the CES has no residential history, so we cannot rule out that people with certain views settled nearer to or farther from a given kind of reserve.
All results are therefore associations: they do not say what living near a reserve does to anyone.

---

**Table 1. Hypotheses, coefficients and decision rules.**

| Hypothesis | Coefficient, sample | Supported if | Rival |
|---|---|---|---|
| H1a: closer to a well-off reserve, higher Indigenous-resentment scores | β₄, national | β₄ < 0, 95% CI excludes 0, 90% CI not inside the band (both with SEs clustered by nearest well-off reserve) | H3 |
| H3: no association with distance to a well-off reserve larger than the smallest one of interest | β₄, national | 90% CI inside [−.027, +.027], SEs clustered by nearest well-off reserve | H1a |
| H1b: closer to a poor reserve, lower Indigenous-resentment scores | β₁, West | β₁ > 0, 95% CI excludes 0 | none |

*Main model; α = .05, two-sided; band ±.027 per log unit.
SEs are clustered by riding except where the table says otherwise; the analysis plan clusters by riding throughout.*

---

## Notes for him (not part of the section)

**Ninth batch (2026-12-15): the second wave.**

- **Added:** "Replication", with the 2025 N and what it found.
- **Paid for:** the count of Montreal-area respondents (1,881, in Supplement S3; the text keeps its 14.5%), and shorter wording in five sentences; nothing a verdict rests on.

**Seventh batch (2026-12-15): cut to length.**

- **Moved to Supplement S3:** the sample's steps, the counts behind the scores, the comparison with the American item, the French wording, the coding of each control, the quartiles of each distance, and Figures S1 to S12.
- **Moved to Supplement S4:** why clustering by riding and where it becomes unreliable, the reading of a coefficient, Gelman and Stern, the weights, and the list of the fourteen checks (Lenz and Sahn; Solon, Haider and Wooldridge are now cited only there).
- **Kept because a verdict's meaning rests on it:** the departure on H3's standard errors, the band and where it comes from, the reading of a small but significant β₄, the two conditions, and what the design cannot do.
- **Table 1 has its own block,** after the section: its title and note count as captions. The sentence on the plan's date is in 03's Disclosure.
- Older notes below keep the old numbers (Table A2, "additional check 9"); the mapping is in the notes of `05_results.md`.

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
