# Bounding test: reserves with no CWB score

*2026-12-02. Script: `stations/scratch/07_bounds_unscored_reserves.R`. Same specification as `scratch/06` (script 04: OLS, age + female + educ + born_canada, province FE, SE clustered by riding, non-Indigenous respondents). Only the distance variables change. Outcomes are coded higher = more negative.*

## 1. Which reserves are treated

**Rule.** A community is treated if it has no CWB score in v2 (`reserves_expanded.rds`, `CWB` = NA) and no census population in either the 2016 or the 2021 CWB file (`Pop` = NA). That gives 12 communities. The other 383 unscored communities all have a census population, every one below 65; they are left as they are.

**The brief's typical cases are already scored in v2.** Station 1 counted on the `_enhanced` file (2021 CWB only). Script 02d, which builds v2, fills gaps with the 2016 score and then the 2011 one, so most incompletely enumerated reserves already have a score there:
- Six Nations: 70 and 65 (2011)
- Akwesasne: 65 and 66 (2016)
- Tsuu T'ina: 80 (2016)
- Listuguj: 67 (2016)

With the Q4 cut-off at ≥ 65, all of these are **already Q4 in v2**, and they are not treated here. In total, 28 reserves with no 2021 census population carry a 2016 or 2011 score in v2.

**Statistics Canada's list could not be opened.** The page is https://www12.statcan.gc.ca/census-recensement/2021/ref/iers-repd-eng.cfm, which lists 63 reserves and settlements for 2021. Its host serves a JavaScript browser check that refuses scripted downloads (the 2016 archived page too), and the headless-browser fetch was refused by the session's permissions. The list below therefore rests on evidence in this folder, and should be checked against that page.

**The 12 treated communities.** "Inhabited, evidence" means one of two things: a population above 65 in the 2006 or 2011 CWB file, or the repo note in `R/02d` naming the community as populated. "City" is the CMA from `reserves_cwb.rds` where there is one; otherwise the column gives the Elections Canada riding that contains the reserve.

| Reserve | Prov. | City (CMA) or riding | Inhabited, evidence | Becomes someone's nearest under |
|---|---|---|---|---|
| Kahnawake | QC | Montréal CMA | named in 02d note | A (34 ridings), B (46) |
| Kanesatake (S-É) | QC | riding Mirabel | named in 02d note | A (6), B (21) |
| Doncaster | QC | riding Laurentides–Labelle | none in folder | A (3), B (7) |
| Lac-Rapide | QC | riding Pontiac | none in folder | B (2) |
| Wahta Mohawk Territory | ON | riding Parry Sound–Muskoka | none in folder | B (100) |
| Rankin Location 15D | ON | Sault Ste. Marie CMA | pop. 566 (2006) | B (1) |
| Goulais Bay 15A | ON | riding Sault Ste. Marie | pop. 82 (2006) | none |
| Obadjiwan 15E | ON | riding Sault Ste. Marie | none in folder | A (1), B (2) |
| Pikangikum 14 | ON | riding Kenora | pop. 2,100 (2006) | A (1) |
| Saddle Lake 125 | AB | riding Lakeland | none in folder | A (2), B (1) |
| Stoney 142B | AB | riding Banff–Airdrie | none in folder | A (2), B (7) |
| Basque 18 | BC | riding Mission–Matsqui–Fraser Canyon | none in folder | B (7) |

**Main and strict scenarios.** The main scenarios A and B treat all 12, the widest set of candidates. The strict variants, 5 reserves with evidence of being inhabited, are closer to the brief's "real inhabited community"; the conclusions are the same under both. `A_strict` and `B_strict` treat only these 5: Kahnawake, Kanesatake, Rankin Location 15D, Goulais Bay 15A and Pikangikum 14. The borderline cases to check on StatCan's page are Doncaster, Obadjiwan 15E, Stoney 142B, Basque 18 and Wahta. Wahta matters for B, where it becomes the nearest Q1 reserve for 100 Ontario ridings.

## 2. Baseline check

**Where the riding boundaries came from.** They are not saved in `data-clean/`. StatCan's `lfed000b21a_e` (the file 02d used) sits behind the same browser check. So I used Elections Canada's 2013 representation-order FED file from NRCan (`federal_electoral_districts_boundaries_2015_shp_en.zip`, URL in the script), took plain centroids in EPSG:3347 (02d's method), and used the reserve centroids from `reserves_expanded.rds`.

**Rebuilt distances against v2** (335 ridings):

| | correlation | median abs. diff. | p90 | max | within 1 km |
|---|---|---|---|---|---|
| nearest reserve | 0.992 | 0.014 km | 4.3 km | 61.6 km | 80% |
| nearest Q4 | 0.995 | 0.013 km | 3.5 km | 111.0 km | 80% |
| nearest Q1 | 1.000 | 0.016 km | 4.1 km | 34.9 km | 79% |

The same nearest reserve comes out in 95.8% of ridings. The large gaps are coastal and lakeshore ridings (Sheet Harbour, Sheshatshiu, Gitanyow…). That fits the difference between the two boundary files (EC versus StatCan cartographic), but this is likely, not confirmed. So the rebuild is close, but not exact.

**How the scenarios are built so the baseline is exactly v2.** The cut-offs stay fixed (Q4 ≥ 65, Q1 ≤ 50, over v2's 626 scored communities). A only *adds* reserves to Q4, and B only adds them to Q1. So:
- A: d_Q4 = min(v2 d_Q4, distance to the nearest treated reserve), and Q1 is untouched.
- B is the mirror: d_Q1 changes, Q4 is untouched.

The rebuilt geometry therefore enters only where a treated reserve becomes the nearest one.

**How much the rebuild gap matters in the ridings that change:**
- A: 49 ridings change (43 in Quebec). The largest gap is 1.3 km in Quebec and 12 km overall (Kenora).
- B: 194 ridings change. The median gap is 0.01 km, p90 1.3 km, max 21 km.

**Respondents in the changed ridings.** A: 2,063 urban respondents (1,999 of them in Quebec). B: 6,559 urban respondents (2,385 in Quebec). Out of 10,191 urban respondents in all. N is identical across v2, A and B in every model (asserted in the script).

## 3. Urban slope of log distance (clustered SE)

"Alone" = the Q4 or the Q1 model on its own. "Joint" = both distances in one model. ** p < .01, * p < .05, + p < .10.

| Outcome | Scenario | N | Q4 alone | Q1 alone | Q4 joint | Q1 joint |
|---|---|---|---|---|---|---|
| Affect (therm.) | v2 | 13,218 | −.0072 (.0035)* | .0007 (.0073) | −.0076 (.0036)* | .0017 (.0076) |
| | A | | .0060 (.0040) | .0007 (.0073) | .0062 (.0041) | −.0020 (.0073) |
| | B | | −.0072 (.0035)* | .0169 (.0041)** | −.0029 (.0036) | .0153 (.0042)** |
| Discrimination | v2 | 13,970 | −.0159 (.0068)* | .0058 (.0079) | −.0174 (.0067)** | .0111 (.0090) |
| | A | | .0024 (.0074) | .0058 (.0079) | .0016 (.0078) | .0050 (.0083) |
| | B | | −.0159 (.0068)* | .0314 (.0051)** | −.0077 (.0052) | .0294 (.0049)** |
| Resentment | v2 | 14,062 | −.0150 (.0068)* | .0062 (.0076) | −.0167 (.0067)* | .0111 (.0085) |
| | A | | .0031 (.0072) | .0062 (.0076) | .0020 (.0075) | .0052 (.0079) |
| | B | | −.0150 (.0068)* | .0311 (.0053)** | −.0069 (.0051) | .0292 (.0051)** |
| Full scale | v2 | 14,157 | −.0132 (.0055)* | .0059 (.0068) | −.0147 (.0055)** | .0099 (.0077) |
| | A | | .0038 (.0061) | .0059 (.0068) | .0028 (.0063) | .0045 (.0071) |
| | B | | −.0132 (.0055)* | .0278 (.0044)** | −.0059 (.0043) | .0260 (.0044)** |
| `ab_favors` (bootstrap) | v2 | 13,738 | −.0140 (.0067)* | .0090 (.0078) | −.0164 (.0067)* | .0134 (.0086) |
| | A | | .0046 (.0072) | .0090 (.0078) | .0026 (.0075) | .0077 (.0082) |
| | B | | −.0140 (.0067)* | .0307 (.0065)** | −.0060 (.0053) | .0287 (.0065)** |
| `ab_deserve` (deserve less) | v2 | 13,490 | −.0195 (.0077)* | .0001 (.0093) | −.0202 (.0079)* | .0053 (.0103) |
| | A | | .0004 (.0083) | .0001 (.0093) | .0006 (.0087) | −.0010 (.0096) |
| | B | | −.0195 (.0077)* | .0337 (.0060)** | −.0110 (.0061)+ | .0304 (.0056)** |

**Strict variants** (only the 5 reserves with evidence) tell the same story:
- `A_strict`: the Q4 urban slope is +.0002 to +.0058 on all six outcomes, none significant.
- `B_strict`: the Q1 urban slope is +.0129 to +.0238 on all six, all p < .01.

The script prints the full rows, including the rural slope and the interaction term.

## 4. What it means for his hunch

1. **The v2 Q4 result depends on leaving Kahnawake and Kanesatake out.** In v2, the ridings on the island of Montreal sit 74–92 km from their nearest Q4 reserve (Odanak, Akwesasne). Code those two reserves as rich (A, his hunch), and they move to 7–31 km from a Q4 reserve. Over all 40 ridings whose new nearest Q4 is one of the two, the move is from 43–102 km to 7–85 km. The urban Q4 slope then goes to zero or turns slightly positive on all six outcomes, including the two privilege items (`ab_favors` −.014* → +.005; `ab_deserve` −.020* → +.000).
2. **Under B the pattern looks like the full hunch** (Q4 negative when estimated alone, Q1 positive: closer to a poor reserve, warmer views). **But it gets there only by calling Kahnawake and Kanesatake poor**, which contradicts his own premise about grey-area commerce. And in the joint model the Q4 slope loses significance on all six outcomes (p < .10 on `ab_deserve` only). Both scenarios are consistent with one fact, not tested directly: urban respondents near Kahnawake and Kanesatake (greater Montreal) hold warmer views than other urban respondents in their province.
3. **So, as things stand, the data do not support "near a rich reserve → perceived privilege".** Under his own premise (A) the result disappears. This design cannot separate reserve wealth from Montreal itself (language, diversity, and a province FE that does not distinguish Montreal from the rest of Quebec).

## Open for him

- **The 28 reserves with no 2021 census population but a v2 score.** Should a wider variant also override those scores (Six Nations, Akwesasne, Tsuu T'ina, Listuguj; all already Q4)? Not run.
- **Next descriptive check (not run, outside this brief):** urban respondents in greater Montreal against the rest of urban Quebec, on the six outcomes.
- **The treated list needs checking against StatCan's 2021 page** (URL above), which I could not open, especially Wahta, Doncaster, Stoney 142B, Basque 18 and Obadjiwan 15E.
