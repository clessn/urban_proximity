# Visible-commerce reserves: the list and the urban slope

*2026-12-02. Script: `stations/scratch/08_commerce_reserves.R`. List: `data-clean/commerce_reserves.csv`. This is station 1 evidence for choosing the question, not a model for the paper. The specification is that of scratch/06 and 07 (script 04): OLS, controls age + female + educ + born_canada, province FE, SE clustered by riding, non-Indigenous respondents. Only the distance variable changes. Outcomes are coded higher = more negative.*

## 1. The list

**How it was built.**
- Three research passes, all from public pages opened in this session, nothing from memory:
  - First Nations-owned or on-reserve casinos and gaming halls, East (ON, QC, Atlantic);
  - the same, West (MB, SK, AB, BC);
  - on-reserve tobacco retail sold to outside buyers.
- Every row has a source URL and a verbatim quote of at most 25 words.
- I re-opened 15 of those URLs myself, spread across all three passes and across ON, QC, NB, NS, MB, SK and AB (they cover 22 rows; column `checked_by_main_session`). The quoted text was on the page every time. No BC row was re-checked.
  - Where several rows share one URL (AGLC's 2021 list, SIGA's 2021 homepage), I checked one phrase per URL, not every row's quote.
  - The BCLC 2021 PDF would not download for me.

**Columns.**
- `match_confidence`: how sure the match to our reserve file is.
- `operating_2021`: what the source says about 2021.
- `in_distance`: whether the row enters the distance, with the reason in `distance_note`.

**What goes into the distance.**
- A row counts only when the venue sits on a reserve CSD of `reserves_expanded.rds` and was not closed in 2021.
- The script flags a reserve split across two "(Part)" CSDs as a whole. Otherwise the "nearest non-commerce reserve" would be the other half of the same community. In this run the rule added nothing: both Six Nations (Part) 40 CSDs and both Akwesasne CSDs (QC, ON) were already listed directly.

**Counts.**
- 59 rows, 48 communities in all.
- In the distance: 43 rows, 35 communities, 38 reserve CSDs.
- High-confidence matches only: 18 rows, 15 CSDs.

| Communities in the distance | casino | gaming hall | tobacco |
|---|---|---|---|
| QC | 1 | 1 | 3 (Kahnawake, Kanesatake, Akwesasne) |
| ON | 2 (Rama, Scugog) | 2 (Six Nations, Wauzhushk Onigum) | 2 (Six Nations, Akwesasne) |
| NB | 1 (Grey Rock) | 5 | 0 |
| NS | 0 | 6 | 1 (Millbrook, Cole Harbour site) |
| MB | 3 | 4 | 0 |
| SK | 2 (Dakota Dunes, Bear Claw) | 0 | 0 |
| AB | 5 (AGLC's five 2021 host casinos) | 0 | 0 |
| BC | 1 (St. Eugene, St. Mary's) | 0 | 0 |

Kahnawake has rows of all three types, so the cells overlap.

**Left out of the distance (16 rows, kept in the CSV):**
- 5 SIGA casinos on urban reserves not in our file: North Battleford, Prince Albert, Yorkton, Swift Current, Lloydminster.
- 4 Manitoba gaming centres on urban reserves: next to Winnipeg (×2), Portage la Prairie, Swan River.
- 3 BC Chances sites on band land, where no source names the reserve: Duncan, Squamish, Salmon Arm.
- Akwesasne Mohawk Casino, which is on the US side.
- Riverside (Metepenagiag), which is off reserve in Miramichi.
- Hammonds Plains Entertainment (Acadia), whose reserve status is unknown.
- Bear Hills, which opened in 2024.

**Weak spots.**
- **Tobacco is thin.**
  - Many press pages (CBC, La Presse, Maclean's, Revenu Québec) refused automated fetches.
  - Only Kahnawake and Kanesatake have evidence close to 2021: 2020 press on outsiders coming to buy.
  - Six Nations rests on one MP's statement in committee (2008).
  - Akwesasne rests on the Globe and Mail in 2025 ("smoke shops are everywhere on the reserve"). That article does not mention outside buyers and may include cannabis shops.
  - Tyendinaga, Membertou and Wendake stayed unverified.
- 12 rows in the distance have `operating_2021` = unknown, mostly Atlantic and Manitoba VLT halls.
- 4 rows in the distance rest on directories or an old letter: Kingsclear, Eagle's Nest, St. Mary's NB, and Swan Lake #7.
- Coverage of small band VLT lounges and bingo halls is partial everywhere. PE and NL have none.

## 2. Baseline check

- I rebuilt the geometry as in 07: EC 2013 ridings and plain centroids in EPSG:3347, with reserve centroids from `reserves_expanded.rds`.
- Against v2 it reproduces 07 exactly. The script asserts it.
  - Correlations: nearest reserve .992, nearest Q4 .995, nearest Q1 1.000.
  - Median absolute gap: 0.01 km.
  - p90 gap: 3.5–4.3 km.
  - Same nearest reserve in 95.8% of ridings.
- One difference from 07: there, the rebuilt geometry entered only in ridings that changed. Here, both new distances come entirely from the rebuild, so the few-km gap from the boundary file applies to every riding.
- The commerce and non-commerce log distances correlate at −.46 across respondents.

**Montreal CMA.**
- The respondent file has no postal code or CMA column, so this is done at riding level.
- A riding counts as Montreal when more than half its area lies inside the CMA. The boundary is NRCan's mirror of StatCan's **2016** CMA file; StatCan's own 2021 file is behind the browser check.
- That gives 34 ridings: 2,938 respondents, 1,864 of them urban.
- Borderline ridings:
  - Beloeil–Chambly (.65 inside, so counted as Montreal);
  - Pierre-Boucher–Les Patriotes–Verchères (.47, not counted);
  - Montcalm (.32) and Saint-Jean (.33), not counted.

## 3. Urban slope of log distance (clustered SE)

The urban slope is the coefficient on log distance plus the urban × distance interaction.
- Negative = city dwellers closer to such a reserve are more negative. That is the hunch.
- Positive = closer is warmer.

"Alone" = one distance per model; "joint" = both distances in one model. Main list (43 rows). ** p < .01, * p < .05, + p < .10.

| Outcome | Sample | N | Commerce alone | Non-commerce alone (placebo) | Commerce joint | Non-commerce joint |
|---|---|---|---|---|---|---|
| Affect (therm.) | all | 13,218 | .0127 (.0034)** | −.0084 (.0036)* | .0113 (.0039)** | −.0034 (.0042) |
| | without Montreal | 11,259 | .0046 (.0043) | −.0022 (.0039) | .0039 (.0046) | −.0027 (.0042) |
| Discrimination | all | 13,970 | .0231 (.0052)** | −.0208 (.0068)** | .0188 (.0053)** | −.0125 (.0068)+ |
| | without Montreal | 11,947 | .0116 (.0061)+ | −.0112 (.0064)+ | .0085 (.0063) | −.0107 (.0068) |
| Resentment | all | 14,062 | .0241 (.0051)** | −.0211 (.0066)** | .0199 (.0053)** | −.0123 (.0066)+ |
| | without Montreal | 12,017 | .0146 (.0061)* | −.0117 (.0061)+ | .0115 (.0063)+ | −.0108 (.0065)+ |
| Full scale | all | 14,157 | .0211 (.0043)** | −.0180 (.0054)** | .0175 (.0045)** | −.0102 (.0055)+ |
| | without Montreal | 12,099 | .0114 (.0051)* | −.0091 (.0051)+ | .0089 (.0053)+ | −.0087 (.0054) |
| `ab_favors` (bootstrap) | all | 13,738 | .0242 (.0057)** | −.0206 (.0066)** | .0204 (.0061)** | −.0111 (.0068) |
| | without Montreal | 11,739 | .0153 (.0063)* | −.0108 (.0063)+ | .0125 (.0066)+ | −.0099 (.0068) |
| `ab_deserve` (deserve less) | all | 13,490 | .0270 (.0057)** | −.0234 (.0080)** | .0222 (.0058)** | −.0140 (.0079)+ |
| | without Montreal | 11,529 | .0169 (.0069)* | −.0130 (.0075)+ | .0135 (.0071)+ | −.0121 (.0079) |

**High-confidence matches only** (15 CSDs): same signs, larger.
- Commerce alone: +.013 to +.031 on all six outcomes in the full sample.
- Without Montreal: +.016 to +.025 on the five non-affect outcomes, all p < .01. Affect is +.005, not significant.
- The script prints every row.

**It is not an urban effect.**
- The rural slope of commerce distance is also positive: +.012 to +.027 in the full sample, all p < .01.
- The urban × commerce interaction is near zero in the national runs (main and high-confidence lists, with or without Montreal, alone or joint): |b| ≤ .010, all p > .16.
- So nationally, "closer to a commerce reserve, warmer" holds for rural and urban respondents alike. The East-only runs below are the one exception, and only for the interaction.

**East only (QC, ON, Atlantic), where the list is closest to complete.** In the West, the urban-market venues are the ones that fell out of the distance: SIGA's city casinos, the halls next to Winnipeg, and BC's Chances sites. So St. Mary's, near Cranbrook, is the nearest commerce reserve for 38 ridings, nearly all of BC including Vancouver.

| Outcome | Sample | N | Commerce alone | Non-commerce alone | Commerce joint | Non-commerce joint |
|---|---|---|---|---|---|---|
| Affect | East | 9,438 | .0163 (.0041)** | −.0113 (.0045)* | .0155 (.0045)** | −.0028 (.0051) |
| | East without Montreal | 7,479 | .0066 (.0064) | −.0032 (.0050) | .0068 (.0065) | −.0024 (.0049) |
| Discrimination | East | 9,941 | .0278 (.0059)** | −.0383 (.0055)** | .0184 (.0056)** | −.0282 (.0067)** |
| | East without Montreal | 7,918 | .0130 (.0080) | −.0272 (.0061)** | .0059 (.0073) | −.0268 (.0065)** |
| Resentment | East | 10,010 | .0273 (.0059)** | −.0374 (.0054)** | .0184 (.0057)** | −.0273 (.0066)** |
| | East without Montreal | 7,965 | .0143 (.0079)+ | −.0266 (.0060)** | .0075 (.0075) | −.0261 (.0064)** |
| Full scale | East | 10,081 | .0248 (.0049)** | −.0313 (.0048)** | .0177 (.0050)** | −.0217 (.0058)** |
| | East without Montreal | 8,023 | .0115 (.0068)+ | −.0208 (.0053)** | .0063 (.0065) | −.0204 (.0056)** |
| `ab_favors` | East | 9,788 | .0260 (.0070)** | −.0353 (.0063)** | .0176 (.0070)* | −.0255 (.0072)** |
| | East without Montreal | 7,789 | .0111 (.0084) | −.0239 (.0067)** | .0051 (.0082) | −.0240 (.0070)** |
| `ab_deserve` | East | 9,619 | .0323 (.0065)** | −.0422 (.0064)** | .0227 (.0062)** | −.0297 (.0075)** |
| | East without Montreal | 7,658 | .0219 (.0090)* | −.0305 (.0072)** | .0149 (.0084)+ | −.0288 (.0075)** |

What the East runs show:
- The positive commerce sign holds in the East. Without Montreal it shrinks towards zero, and in the joint model it is not significant except on `ab_deserve` (p < .10).
- The **non-commerce** slope is the strong one in the East: city dwellers closer to an ordinary reserve are more negative, about −.02 to −.03, p < .01 on the five non-affect outcomes, with or without Montreal.
- **The one result in the hunch's direction.** In the East without Montreal, the urban × commerce *interaction* turns negative:
  - `ab_favors`: −.021 (p = .04) alone, −.027 (p = .01) joint;
  - resentment and the full scale, joint: −.019 (p = .04) and −.016 (p = .05).
- Rural respondents there are warmer the closer they live to a commerce reserve (rural slope about +.02 to +.03). City dwellers are not: their slope is flat. So, relative to rural neighbours, city dwellers near a commerce reserve are less warm. But they are **not more negative** than city dwellers far from one: their urban slope is about zero, never negative.

## 4. Is it just Montreal?

**(a) Without the Montreal CMA** (table above):
- The commerce slope roughly halves.
- Affect: it disappears.
- The five other outcomes: it stays positive at about +.011 to +.017, significant at p < .05 on four of them and p < .10 on discrimination.
- In the joint model it weakens to p < .10 or not significant.

**(b) Urban Quebec only, Montreal CMA versus the rest** (same controls, SE by riding; 34 Montreal ridings against 40 others):

| Outcome | N (Montreal) | Mean, rest of urban QC | Montreal − rest |
|---|---|---|---|
| Affect | 2,740 (1,760) | .330 | −.020 (.012), p = .10 |
| Discrimination | 2,840 (1,820) | .440 | −.071 (.016)** |
| Resentment | 2,860 (1,840) | .472 | −.066 (.017)** |
| Full scale | 2,880 (1,850) | .435 | −.057 (.014)** |
| `ab_favors` | 2,810 (1,800) | .522 | −.057 (.019)** |
| `ab_deserve` | 2,750 (1,760) | .454 | −.078 (.020)** |

Urban Montrealers are clearly warmer than other urban Quebecers, by about 6–8 points on the 0–1 privilege and discrimination items. The thermometer gap is small.

**What survives.**
- Leaving out Montreal leaves a smaller, still positive association between commerce proximity and warmer views on the five non-affect items.
- No version of the test shows the hunch's sign: city dwellers near a commerce reserve being more negative.

## 5. What it means for his hunch

1. As measured here, the data run against it. Living closer to a casino, gaming hall or smoke-shop reserve goes with *warmer* views on perceived privilege (`ab_favors`, `ab_deserve`), not colder ones. That holds nationally and in the East (QC, ON, Atlantic), where the list is closest to complete. In the West the test is weak, because the urban-market venues are off-file (St. Mary's is "nearest" for 38 ridings).
2. Nationally, nothing is specific to cities: the rural slope is the same and the urban interaction is zero. The one trace of his mechanism is the East without Montreal. There, city dwellers lose the warmth that rural neighbours of commerce reserves show (interaction −.02 on `ab_favors`, p = .04), but they end up flat, not more negative. It is one subsample among many runs, so treat it as a lead, not a finding.
3. Montreal is a large part of the association, and Montrealers are much warmer than other urban Quebecers. But a smaller version survives without Montreal, so it is not only a Montreal story.
4. The likeliest reading is untested. Commerce reserves sit beside the biggest metros (Montreal, Toronto, Calgary, Edmonton, Winnipeg), so the distance is partly a big-metro marker within each province. The placebo's opposite sign (near an ordinary reserve, more negative) fits that reading too.
5. Measuring what people *perceive* as rich would need perception data, not venue lists. With these data, Kahnawake-style visibility does not show up as resentment.

## Open for him

- **Montreal CMA uses the 2016 boundary** (NRCan mirror). StatCan's 2021 file could not be fetched by script.

- **The 16 venues on sites not in our reserve file**, mainly SIGA's urban-reserve casinos and Manitoba's urban gaming centres. These are exactly the city-facing venues his hunch is about, so the West test is weak without them. Geocode them, or map them to the band's main reserve? Both depart from 02c/02d's method. Not done.
- **The tobacco list is thin** because press sites refused automated fetches. A browser pass on CBC, La Presse and Revenu Québec would probably add Tyendinaga, Membertou and a 2020 source for Six Nations. Akwesasne's tobacco rows rest on a 2025 article: keep them or drop them?
- **The 12 rows in the distance with unknown 2021 status**, and the 4 resting on directories: keep or drop?
- **The big-metro confound (point 4)** would need a test outside this brief's "change nothing else" rule, e.g. CMA size or distance to the CMA core.
