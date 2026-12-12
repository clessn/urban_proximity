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

- ~~**The 16 venues on sites not in our reserve file**~~ Done 2026-12-12: see "Rerun with the city-facing venues" below. 13 added, 3 stay out.
- **Off-file urban reserves without a venue (new, 2026-12-12).** Our reserve file has no urban reserve that StatCan does not make a CSD of. CLSS shows several near the cities in this test:
  - Prince Albert: Opawakoscikan 201, Kistapinan 211 and 231, Chief Joseph Custer;
  - Winnipeg: 1075 Portage Avenue, Long Plain Madison 1, Naawi-Oodena;
  - Saskatoon: Kahkewistahaw 72A-2.

  Adding them as *ordinary* reserves would shorten the "nearest ordinary reserve" distance in exactly those cities. That is the robustness check that could move the non-commerce slope. Not built: do you want it?
- **The tobacco list is thin** because press sites refused automated fetches. A browser pass on CBC, La Presse and Revenu Québec would probably add Tyendinaga, Membertou and a 2020 source for Six Nations. Akwesasne's tobacco rows rest on a 2025 article: keep them or drop them?
- **The 12 rows in the distance with unknown 2021 status**, and the 4 resting on directories: keep or drop?
- **The big-metro confound (point 4)** would need a test outside this brief's "change nothing else" rule, e.g. CMA size or distance to the CMA core.

## Rerun with the city-facing venues (2026-12-11)

*Run 2026-12-12 for his decision of 2026-12-11 (ticket urban-ju7.12, option 1). Scripts: `stations/scratch/15a_locate_venues.R` (locations, writes the new CSV columns) and `15_commerce_rerun.R` (distances and models). Same specification as above: OLS, age + female + educ + born_canada, province FE, SE clustered by riding, non-Indigenous respondents, distance × urban. Outcomes: `ab_favors`, `ab_deserve` and the 3-item scale (favors + deserve + colon, NA unless all three are answered, as in scratch/10–11). The old run is recomputed in the same script and reproduces section 3 (`ab_favors` +.0242 (.0057), N 13,738; `ab_deserve` +.0270 (.0057), N 13,490); the script asserts it.*

### How the venues were located

- **Boundaries.** NRCan's Aboriginal Lands of Canada Legislative Boundaries (CLSS), downloaded 2026-12-12 (`AL_TA_CA_SHP_eng.zip`, kept in `data/dl_venues/`). This is the federal register of reserve polygons, urban reserves included.
- **Venue points.** OpenStreetMap search (Nominatim), one query per venue. The URL and the returned address are kept in the CSV.
- **Rule.** A venue's site is the CLSS polygon that contains its point. Where OSM had no point (Kiinu, Swan Lake 8A, Club Sapp), the site is the CLSS reserve in the venue's town whose name carries the band's name. The coordinate is the parcel's centroid, because 07/08 use reserve centroids. Gold Horse is the exception: there is no reserve at the venue, so its coordinate is the venue point.
- **Gold Horse breaks section 1's on-reserve rule.**
  - It is the one added row the rule would drop. No CLSS reserve contains it: it is Little Pine-owned land, like Riverside's off-reserve site, which stays out.
  - I kept it in the main spec because the brief listed it among the 12.
  - It is the nearest commerce site for 1 riding only. Without it (spec `new_nogh`), no estimate moves by more than .001, and every urban slope in the table below is the same to 4 decimals.
  - Your call whether it stays.
- **Nothing from memory.** Every added row has the CLSS name and record link and the OSM address in `rerun_coord_source_url` / `rerun_coord_source_quote`. Ownership comes from the row's existing `source_url`. Two rows needed new pages, quoted in `rerun_extra_source`: the Adams Lake band page and ISC's 2017 Acadia release.
- **The CSV change is additive only.** New columns: `in_distance_rerun`, `rerun_site`, `rerun_csduid`, `rerun_location`, `lon`, `lat`, `rerun_coord_source_url`, `rerun_coord_source_quote`, `rerun_extra_source` and `rerun_match_confidence`. The old columns are unchanged: a field-by-field comparison with the committed file found 0 differences. Script 08, rerun on the new CSV, gives output identical to its run before the change.

### The added rows (13: the 12 city-facing venues and Acadia)

| Venue | Town | Site (CLSS) | In `reserves_expanded`? | Location match |
|---|---|---|---|---|
| Gold Eagle Casino | North Battleford | Gold Eagle I.R. (3.2 ha) | no: parcel point | high (venue inside parcel) |
| Northern Lights Casino | Prince Albert | Northern Lights I.R. 220 (2.0 ha) | no: parcel point | high |
| Painted Hand Casino | Yorkton | Kahkewistahaw I.R. 72 A-1 (4.2 ha) | no: parcel point | high |
| Living Sky Casino | Swift Current | Nekaneet Cree Nation I.R., its 2.6 ha Swift Current part | no: parcel point; see Nekaneet below | high |
| Gold Horse Casino | Lloydminster | **no reserve in CLSS**: Little Pine-owned land | no: venue point | low |
| Kiinu Oasis | next to Winnipeg (Hwy 6) | Roseau River Anishinabe FN I.R. 2B (30.3 ha) | no: parcel point | medium (by name) |
| Swan Lake FN Gaming Centre #8a | Headingley, next to Winnipeg | Swan Lake 8A (17.7 ha) | no: parcel point | medium (by name) |
| Club Sapp | Swan River | Swan River Lot – Sapotaweyak Cree Nation (2014 parcel; not Lot 2, from 2019, nor Phase 3, whose CLSS record dates from 2026) | no: parcel point | medium (by name) |
| Keeshkeemaquah Centre | Portage la Prairie | Long Plain 6, a detached part | **yes: 4609025 Long Plain 6** | high |
| Chances Cowichan | Duncan | Cowichan 1 | **yes: 5919822 Cowichan** | high |
| Chances Squamish | Squamish | Stawamus I.R. 24 | **yes: 5931807 Stawamus 24** | high |
| Chances Salmon Arm | Salmon Arm | Switsemalph 7 (Adams Lake) | **yes: 5939811 Switsemalph** | high |
| Hammonds Plains Entertainment (Acadia) | Hammonds Plains, Halifax | Hammonds Plains Reserve (5.1 ha) | no: parcel point | high |

**Corrections to section 1.**
- Four of the "left out" venues are on CSDs already in our file: Cowichan, Squamish, Salmon Arm and Portage. The old location notes ("reserve not named"; "Long Plain … not Portage") were wrong. Squamish sits in Stawamus 24, the fourth of the candidates the CSV listed, not in the three Brackendale reserves.
- These four now enter by `csduid` under section 1's rule. The parcel point is added as well, because the Long Plain 6 centroid is the main reserve, 17.2 km from the Portage venue. The other three venues are 0.3–2.9 km from their CSD centroids.
- Dropping the parcel points (spec `new_csd`) changes no estimate by more than .0003.

**Acadia, settled.**
- ISC's release (October 2017) says Acadia completed an Addition to Reserve of "approximately 12 acres of property located on the Hammonds Plains Road" and calls it "this urban reserve".
- The venue's address (2 David Paul Drive, from the band's page) geocodes inside CLSS's "Hammonds Plains Reserve" (5.1 ha, about 12.6 acres).
- So it was a reserve in 2021. `operating_2021` stays unknown, like the other VLT halls.
- It changes little: Sipekne'katik's Wallace Hills 14A VLT site, 2.4 km away, was already in the distance.

**The other three stay out.** Nothing new was found:
- Akwesasne Mohawk Casino: US side.
- Riverside: off reserve, Miramichi.
- Bear Hills: opened 2024.

**Operating in 2021.**
- The five SIGA casinos and the three Chances sites have 2021 evidence in the CSV: the SIGA snapshot of 2021-12-24, and the BCLC 2021 report.
- The Manitoba halls and Acadia are `unknown`. They are kept, under the same rule as the 12 unknown rows in the first run.

**Nekaneet and the "(Part)" rule.**
- CLSS counts the Swift Current parcel and the main reserve as one reserve, "Nekaneet Cree Nation Indian Reserve" (71 parts). Our CSD 4704802 is the main part only.
- I flagged 4704802 as commerce, following the rule's purpose (one reserve, flagged as a whole), as was done for Six Nations.
- Effect: the nearest non-commerce reserve changes in 2 ridings only, Cypress Hills–Grasslands and Medicine Hat–Cardston–Warner (127 → 145 km and 124 → 136 km).

### Which spec changes what

- **Main (`new`).**
  - The commerce distance gains the 13 sites.
  - The non-commerce distance loses the 4 host CSDs and Nekaneet.
  - 60 of 335 ridings get a new nearest commerce site. Median distance before → after:

    | Province | Ridings | Before | After |
    |---|---|---|---|
    | BC | 40 | 524 km | 54 km |
    | MB | 10 | 64 km | 18 km |
    | SK | 7 | 188 km | 82 km |
    | AB | 2 | 236 km | 147 km |
    | NS | 1 | 4 km | 1 km |

  - St. Mary's (Cranbrook) is no longer the nearest commerce reserve for Vancouver. All eight Vancouver and North Shore ridings now have Stawamus 24 (Squamish), 29–53 km away.
  - The non-commerce distance changes only for the 2 Nekaneet ridings (the four host CSDs were never anyone's nearest).
  - The commerce/non-commerce correlation across respondents goes from −.46 to −.14.
- **Robustness (urban reserves added to the general reserve set).**
  - **It changes nothing.** Every urban reserve added hosts a venue, so it joins the commerce set. The non-commerce set is untouched, and both distances are identical to the main spec in all 335 ridings; the script asserts it.
  - Gold Horse is left out of this set because it is not a reserve.
  - The version that would move "nearest ordinary reserve" adds the *other* off-file urban reserves (see "Open for him").
- **High-confidence (`new_high`).**
  - Old rows with `match_confidence` = high, plus the 9 added rows whose venue point falls inside the parcel.
  - This drops Gold Horse (low) and Kiinu, Swan Lake 8A and Club Sapp (medium).

### Old versus new, urban slope (log distance + urban × log distance)

Clustered SE. ** p < .01, * p < .05, + p < .10. Positive = city dwellers closer to the site are *warmer* (less negative). The hunch predicts negative. "West only" (AB, BC, MB, SK) is not one of 08's samples. I added it because 12 of the 13 new sites are in the West.

| Outcome | Sample | N | Commerce alone: old | new | Commerce joint: old | new | Non-commerce alone: old | new | Non-commerce joint: old | new |
|---|---|---|---|---|---|---|---|---|---|---|
| `ab_favors` | all | 13,738 | +.0242 (.0057)** | +.0249 (.0060)** | +.0204 (.0061)** | +.0216 (.0060)** | −.0206 (.0066)** | −.0206 (.0066)** | −.0111 (.0068) | −.0129 (.0060)* |
| | without Montreal | 11,739 | +.0153 (.0063)* | +.0160 (.0066)* | +.0125 (.0066)+ | +.0146 (.0066)* | −.0108 (.0063)+ | −.0108 (.0063)+ | −.0099 (.0068) | −.0100 (.0061) |
| | West only | 3,950 | +.0082 (.0096) | +.0242 (.0114)* | +.0179 (.0109) | +.0253 (.0115)* | +.0109 (.0102) | +.0109 (.0102) | +.0333 (.0130)* | +.0156 (.0095) |
| `ab_deserve` | all | 13,490 | +.0270 (.0057)** | +.0291 (.0059)** | +.0222 (.0058)** | +.0255 (.0056)** | −.0234 (.0080)** | −.0233 (.0080)** | −.0140 (.0079)+ | −.0143 (.0068)* |
| | without Montreal | 11,529 | +.0169 (.0069)* | +.0209 (.0071)** | +.0135 (.0071)+ | +.0194 (.0069)** | −.0130 (.0075)+ | −.0130 (.0075)+ | −.0121 (.0079) | −.0119 (.0069)+ |
| | West only | 3,871 | +.0025 (.0113) | +.0195 (.0123) | +.0112 (.0128) | +.0216 (.0126)+ | +.0198 (.0102)+ | +.0199 (.0102)+ | +.0318 (.0135)* | +.0209 (.0096)* |
| **3-item scale** | all | 12,990 | +.0260 (.0053)** | +.0279 (.0055)** | +.0219 (.0053)** | +.0246 (.0053)** | −.0218 (.0072)** | −.0218 (.0072)** | −.0120 (.0070)+ | −.0131 (.0061)* |
| | without Montreal | 11,109 | +.0154 (.0062)* | +.0187 (.0065)** | +.0125 (.0064)* | +.0172 (.0064)** | −.0114 (.0066)+ | −.0113 (.0066)+ | −.0103 (.0069) | −.0103 (.0062)+ |
| | West only | 3,736 | +.0065 (.0095) | +.0242 (.0108)* | +.0169 (.0108) | +.0262 (.0110)* | +.0179 (.0093)+ | +.0179 (.0093)+ | +.0366 (.0119)** | +.0212 (.0086)* |

**Rural slope and urban × distance interaction, commerce distance alone, old → new.**

| Outcome | Sample | Rural slope: old | new | Interaction: old | new |
|---|---|---|---|---|---|
| `ab_favors` | all | +.0181 (.0062)** | +.0176 (.0062)** | +.0062 (.0070) | +.0072 (.0080) |
| | without Montreal | +.0186 (.0070)** | +.0197 (.0069)** | −.0032 (.0080) | −.0037 (.0089) |
| | West only | −.0212 (.0137) | −.0188 (.0138) | +.0294 (.0124)* | +.0430 (.0170)* |
| `ab_deserve` | all | +.0266 (.0071)** | +.0302 (.0073)** | +.0004 (.0069) | −.0011 (.0082) |
| | without Montreal | +.0205 (.0080)* | +.0269 (.0083)** | −.0036 (.0078) | −.0060 (.0094) |
| | West only | −.0058 (.0138) | +.0218 (.0146) | +.0082 (.0114) | −.0023 (.0164) |
| 3-item scale | all | +.0226 (.0060)** | +.0230 (.0061)** | +.0034 (.0061) | +.0049 (.0071) |
| | without Montreal | +.0178 (.0069)* | +.0203 (.0070)** | −.0024 (.0070) | −.0016 (.0082) |
| | West only | −.0122 (.0127) | −.0008 (.0130) | +.0186 (.0105)+ | +.0250 (.0146)+ |

**Other specs.**
- **Nationally:** the new interaction stays near zero (|b| ≤ .0085, all p > .36), and the new rural slope is positive everywhere (+.018 to +.030, all p < .01).
- **High-confidence only (urban slope, commerce alone):**

  | Sample | `ab_favors` | `ab_deserve` | 3-item scale |
  |---|---|---|---|
  | all | +.0248** | +.0302** | +.0295** |
  | without Montreal | +.0153* | +.0229** | +.0216** |
  | West only | +.0322* | +.0208 | +.0320** |

- **East:** the East runs of section 3 are not repeated. The only East site added is Hammonds Plains, next to an existing site, and it changes one riding (Halifax West: 4 km → 1 km).
- **Full output:** `data/dl_venues/run15.log` (not tracked); the script prints every cell.

### Reading

1. The reversal holds, and it grows slightly. On the 3-item scale, the urban slope of commerce distance goes from +.026 to +.028 nationally, and from +.015 to +.019 without Montreal: city dwellers closer to a commerce site score as *less* negative, not more.
2. In the West, where the city-facing casinos and halls were missing, the urban slope was about zero (+.007, n.s.). With them it is +.024 (p < .05) on the 3-item scale and on `ab_favors`. The West now looks like the rest of the country, not like the hunch.
3. Nationally the association still does not differ between city and rural respondents (interaction near zero). In the West the urban × distance term is positive on `ab_favors` (+.043, p < .05) and the 3-item scale (+.025, p < .10), while the rural slope is negative but not significant on `ab_favors` (−.019, se .014) and near zero on the scale. There is no such term on `ab_deserve`. This rests on a single sample of about 3,900 respondents.
4. No spec, sample or outcome shows the hunch's sign: city dwellers living closer to a casino, gaming hall or smoke-shop reserve are never more negative.
