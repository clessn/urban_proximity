# His model: attitudes ~ how close the respondent's nearest reserve is to a city

*2026-12-02. Script: `stations/scratch/10_reserve_market_access.R` (full output printed by the script). This is station 1 evidence for choosing the question, not the paper's specification. The specification is scratch/06 (= script 04):*
- *OLS with age, female, educ, born_canada and province FE;*
- *SE clustered by riding;*
- *non-Indigenous respondents.*

*Outcomes are coded as in scratch/09: 0–1, higher = more negative, "don't know" = NA.*

## 0. Key variable and boundaries

**Key variable.** For each riding I take its nearest reserve. I then measure the km from that reserve's centroid to the nearest CMA polygon (0 if the centroid is inside a CMA). The variable is log(km + 1). The robustness version measures to the nearest CMA **or CA**.

**Boundary year: 2016 polygons.** StatCan's 2021 CMA file (`lcma000b21a_e`, `lcma000a21a_e`) returned its browser-check page to the script, so I used the NRCan mirror of StatCan's **2016** CMA/CA file (`ftp.maps.canada.ca/pub/statcan_statcan/Census_Recensement/census_metropolitan_area/`).

**CMA list: 2021, rebuilt on the 2016 polygons.** Per StatCan's 2021 dictionary (quoted on Wikipedia; StatCan's own page not opened):
- Six 2016 CAs became CMAs in 2021: Fredericton, Drummondville, Red Deer, Kamloops, Chilliwack and Nanaimo. I count them as CMAs.
- Three 2016 CAs were absorbed into CMAs in 2021: Arnprior and Carleton Place (into Ottawa–Gatineau) and Leamington (into Windsor). I count them as CMA territory.
- Other boundary growth between 2016 and 2021 is not captured.

With the pure 2016 list instead, the key changes for 898 respondents. Coefficients move by at most .0008 and every sign stays the same (key `cma16` in the script). The only change in stars is M1 without Montreal on the 3-item scale: p = .07 instead of .10.

**Montreal.** The Montreal CMA flag is 08's: 34 ridings that lie more than half inside CMA 462 (2016 polygon).

## 1. Baseline check

**The rebuild reproduces 07/08 exactly** (the script asserts it):
- Correlation with v2: nearest .992, Q4 .995, Q1 1.000.
- The same nearest reserve comes out in 95.8% of ridings.

**The nearest reserve is taken from v2 itself** (`nearest_reserve_name`), not from the rebuild, so the boundary-file gap does not move it.
- In 37 ridings the reserve name matches more than one CSD (`(Part)` pairs and similar). There I kept the CSD with v2's CWB, then the one closest to v2's distance.
- After that, CWB agrees with v2 in 335 of 335 ridings.

**Distances.**
- M2 uses v2's own `log_dist_nearest_km`, which equals log(km + 1).
- The rebuilt EC 2013 centroids enter only M3's "my own distance to the nearest CMA".
- Rebuilt and v2 distances to the same reserve differ by more than 10 km in 9 coastal or lakeshore ridings (as in 07). The largest gap is Halifax to Cole Harbour 30: 36.8 km in v2 against 147.8 km in the rebuild, i.e. the rebuild puts Halifax's centroid somewhere else. This gap enters M3 only.

**Sample.**
- 285 respondents have no v2 riding (riding coded xx999, or the territories). They drop out, as in 06.
- Within each outcome × sample, M1–M4 share one complete-case sample, so N is identical across models (asserted).
- The 4-item scale is small (N = 3,324), because the discrimination item went to a subsample.

## 2. The key variable on its own (3-item sample, N = 12,990)

- **For 51.9% of respondents (6,736), the nearest reserve is inside a CMA**, so the key is 0. That is 5,410 of 9,136 urban respondents and 1,326 of 3,854 rural ones. With CMA or CA it is 54.3%.
- **Quantiles (km):** p10 0, p25 0, median 0, p75 15.9, p90 50.6, max 822.
- **Bins:** 0: 6,736 | 0–10: 1,522 | 10–25: 1,956 | 25–50: 1,416 | 50–100: 417 | 100–200: 622 | >200: 321.
- **log(km + 1):** mean 1.46, sd 1.79.
- **The variable is concentrated.** 126 distinct nearest reserves cover 334 ridings, and a handful of reserves carry most respondents:

| Nearest reserve | CWB | km to CMA | Respondents | Ridings |
|---|---|---|---|---|
| Kahnawake | NA | 0 (Montréal) | 1,940 | 34 |
| Scugog Island | 74 | 15.9 (Oshawa) | 1,438 | 31 |
| Six Nations (two Part CSDs) | 70 / 65 | 1.3 / 0 (Brantford) | 765 + 380 | 21 + 12 |
| Akwesasne (Part) | 66 | 37.8 (Montréal) | 657 | 12 |
| Wendake | 80 | 0 (Québec) | 644 | 10 |
| Tsuu T'ina | 80 | 0 (Calgary) | 568 | 10 |

- **Correlations with the respondent's own location** (respondent level):
  - with the respondent's log distance to the nearest CMA: **.60**;
  - with log distance to the nearest reserve: .46;
  - with urban_binary: −.32.
- So "my reserve is near a city" is largely "I am near a city": when a riding's centroid is inside a CMA, its nearest reserve is often inside or next to the same CMA.

## 3. Coefficient of log reserve-to-CMA distance

Main version: 2021 CMA list. ** p < .01, * p < .05, + p < .10. Clustered SE in parentheses. N is the same for M1–M4 within a row; the "no Montreal" N is in brackets.

**His hunch predicts a negative coefficient.**

| Outcome | N [no MTL] | M1 | M2 | M3 | M4 rural slope | M4 urban slope | M4 interaction |
|---|---|---|---|---|---|---|---|
| 3-item scale (main) | 12,990 [11,109] | **+.0069 (.0020)\*\*** p=.001 | +.0030 (.0021) p=.14 | −.0008 (.0025) p=.75 | +.0017 (.0025) p=.50 | +.0045 (.0033) p=.17 | +.0028 (.0041) p=.49 |
| 4-item scale | 3,324 [2,821] | +.0031 (.0033) p=.35 | +.0013 (.0037) p=.73 | −.0037 (.0044) p=.40 | +.0025 (.0044) p=.57 | +.0000 (.0055) p=.99 | −.0025 (.0069) p=.72 |
| `favors` | 13,738 [11,739] | **+.0053 (.0022)\*** p=.015 | +.0009 (.0023) p=.69 | −.0015 (.0027) p=.57 | −.0010 (.0027) p=.72 | +.0029 (.0036) p=.41 | +.0039 (.0044) p=.37 |
| `deserve` | 13,490 [11,529] | **+.0073 (.0023)\*\*** p=.001 | +.0040 (.0023)+ p=.086 | −.0018 (.0029) p=.52 | +.0032 (.0029) p=.26 | +.0049 (.0036) p=.18 | +.0016 (.0045) p=.72 |

**Without respondents in the Montreal CMA:**

| Outcome | M1 | M2 | M3 |
|---|---|---|---|
| 3-item scale | +.0035 (.0021) p=.10 | +.0022 (.0021) p=.31 | −.0014 (.0026) p=.58 |
| 4-item scale | −.0005 (.0034) p=.89 | −.0001 (.0036) p=.98 | −.0052 (.0044) p=.24 |
| `favors` | +.0022 (.0022) p=.32 | +.0004 (.0023) p=.88 | −.0023 (.0027) p=.40 |
| `deserve` | +.0037 (.0024) p=.12 | +.0028 (.0024) p=.25 | −.0026 (.0030) p=.38 |

**Robustness, nearest CMA or CA** (same samples and N as above):

| Outcome | M1 | M2 | M3 | M4 rural | M4 urban | M4 interaction | M1 no MTL | M2 no MTL | M3 no MTL |
|---|---|---|---|---|---|---|---|---|---|
| 3-item scale | +.0092 (.0023)** | +.0034 (.0024) | −.0017 (.0031) | +.0007 (.0028) | +.0075 (.0038)* | +.0068 (.0046) | +.0052 (.0025)* | +.0022 (.0026) | −.0025 (.0033) |
| 4-item scale | +.0065 (.0041) | +.0032 (.0043) | −.0039 (.0052) | +.0017 (.0052) | +.0053 (.0066) | +.0036 (.0081) | +.0024 (.0043) | +.0018 (.0043) | −.0050 (.0052) |
| `favors` | +.0081 (.0026)** | +.0021 (.0027) | −.0004 (.0033) | −.0010 (.0032) | +.0069 (.0042) | +.0079 (.0052) | +.0046 (.0027)+ | +.0015 (.0028) | −.0011 (.0035) |
| `deserve` | +.0087 (.0028)** | +.0034 (.0028) | −.0049 (.0037) | +.0016 (.0033) | +.0063 (.0044) | +.0047 (.0052) | +.0045 (.0030) | +.0018 (.0030) | −.0059 (.0039) |

Same pattern as the main version, slightly larger. The only starred urban slope anywhere is here, and it is positive (3-item scale, p = .048).

**In the pure-2016 check (`cma16`), M3's own distance still uses the 2021 list.**

**The other terms in M2 and M3.**
- **urban_binary** is −.044 to −.050 (p < .001) in M2 on every outcome.
- **The respondent's own log distance to the nearest CMA** (M3) is positive and significant on every outcome, with or without Montreal. On the 3-item scale it is +.0084 (.0025)**; on `deserve`, +.0128 (.0031)**. People living farther from a city are more negative.
- **Distance to the nearest reserve** (M2) is near zero nationally. Without Montreal it is negative: −.007 to −.017 in M2 (p = .08 to .26), and −.008 to −.019 in M3 (p = .04 to .16). That leans towards "closer to any reserve, more negative", not significant in most runs.

## 4. What it means for his hunch

1. **The sign is the opposite of the hunch.** In his model as stated (M1), respondents whose nearest reserve sits **farther** from a city are **more** negative: +.007 per log-km on the 3-item scale, p = .001. On the 0–1 scale, going from a reserve inside a CMA (0 km) to one 50 km out (log 3.9) is about +.03. The hunch predicts the reverse.
2. **The M1 association is mostly the respondent's own location, not the reserve's.**
   - It halves once urban_binary and distance to the reserve enter (M2, not significant except `deserve` at p < .10).
   - It disappears once the respondent's own distance to a city enters (M3), and that distance stays strong. The key and own distance correlate at .60, so M1 mostly carries the familiar urban–rural gap through a reserve-level label.
   - **But with own location held fixed, the key's sign turns to the hunch's direction.** M3 is negative in every cell: 4 outcomes, with and without Montreal, under all three city definitions. None is significant; the smallest p is .13 (CMA or CA, `deserve`, without Montreal: −.0059). The cells share the data, so this is one consistent tilt, not 24 replications.
   - On the 3-item scale, M3 is −.0008 per log-km, 95% CI [−.0057, +.0041]. Going from a reserve inside a CMA to one 50 km out, that is between −.022 and +.016. The urban gap is .05 for comparison. The data rule out a large hunch-direction effect, but not a small one.
3. **No group of respondents shows the hunch's slope.** M4 gives no rural/urban difference (interaction +.003, p = .49), and the urban slope is itself positive, not negative.
4. **Montreal is about half of M1:** without it, +.0035 (p = .10). Kahnawake, inside the Montreal CMA, is the nearest reserve for 1,940 respondents (15% of the sample). 1,758 of them live in the Montreal-flagged ridings; the other 182 are in neighbouring ridings below the .5 area share. Montreal is a warm metro (08: −.06 to −.08 on these items against the rest of urban Quebec). This is the same Kahnawake/Montreal leverage as in 07 and 08.
5. **Honest limit.** The key is 0 for half the sample and is carried by about six reserves. It measures geography, not commerce or visibility, so it cannot tell "near a market" from "the respondent lives in that market". As stated (M1), his model does not support the hunch; the sign is reversed. M3, which compares respondents at the same distance from a city, is the closest this design gets to his question. There the sign leans his way, but the effect is small and not significant, with the CI above. A sharper test needs more respondents whose own location is similar but whose nearest reserves differ in market access, i.e. finer geography than the riding.

## Open for him

- **2016 vs 2021 CMA polygons.** The 2021 file is behind StatCan's browser check. The 2021 list on 2016 polygons and the pure 2016 list give the same results, so this looks immaterial. Fetching the 2021 file by hand from a browser (`lcma000b21a_e.zip`) would close it.
- **Kahnawake's CWB is NA in v2** (unscored, as in 07). That does not affect this variable, which uses no CWB.
- **Riding level only.** The respondent file has no postal code, so "the respondent's nearest reserve" is the riding centroid's nearest reserve. This is the same limit as v2.
