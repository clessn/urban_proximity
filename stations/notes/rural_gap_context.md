# Rural gap, step 1: riding context from outside data

*2026-12-02. Scripts: `stations/scratch/12a_download_context.sh` (downloads, official links) and
`stations/scratch/12_rural_gap_context.R` (build + models, ~10 min). Output: `data-clean/riding_context_2021.csv`.
Station 1 evidence for his question (why are rural Canadians more negative toward Indigenous peoples?), not the paper's
specification. Follows `rural_gap.md` (four tests) and `outside_data_inventory.md`. Hunting set aside, as asked.*

## Sources

**Used** (all into `data/dl_context/<source>/`, gitignored):

| What | Source | Level | Link |
|---|---|---|---|
| Block crosswalk + services | Proximity Measures Database (StatCan/CMHC, 2020 release), NRCan mirror | 2016 dissemination block (489,676) | `ftp.maps.canada.ca/pub/statcan_statcan/Services_Service/proximity_measures_mesures_proximite/proximity_measures_database_en.gdb.zip` |
| CSD polygons 2016 | StatCan boundary file, NRCan mirror | CSD | `…/Census_Recensement/census_subdivisions_2016/census_subdivisions_2016_en.gdb.zip` |
| CT polygons 2016 | StatCan boundary file, NRCan mirror | CT | `…/Census_Recensement/census_tracts/census_tracts_en.gdb.zip` |
| Riding populations 2021 | Census table 98-10-0010 | 2013 FED | `www150.statcan.gc.ca/n1/tbl/csv/98100010-eng.zip` |
| DA populations 2021 | 98-10-0015 | DA | `…/98100015-eng.zip` |
| Indigenous identity 2021 | 98-10-0266 | CSD | `…/98100266-eng.zip` |
| Median household income 2020 | 98-10-0058 (CT), 98-10-0057 (CSD) | CT / CSD | `…/98100058-eng.zip`, `…/98100057-eng.zip` |
| Low income, LIM-AT 2020 | 98-10-0104 (CT), 98-10-0103 (CSD) | CT / CSD | `…/98100104-eng.zip`, `…/98100103-eng.zip` |
| Index of Remoteness **2016** | 17-10-0143 | CSD 2016 | `…/17100143-eng.zip` |
| CWB 2021, 2016 | ISC (open.canada `56578f58-a775-44ea-9cc5-9bf7c78410e6`) | CSD | `data.sac-isc.gc.ca/…/CWB/CWB_2021.csv`, `www.sac-isc.gc.ca/…/CWB_2016_DATA_1557324628212_eng.csv` |

StatCan's HTML pages and www12 refuse scripts (security check, HTTP 403). The table CSVs on www150 (`/n1/tbl/csv/`)
download normally.

**Refused (HTTP 403 security check), not used. He can download these in a browser:**
- Census Profile 2021 on the 2013 ridings (GEONO=010):
  `https://www12.statcan.gc.ca/census-recensement/2021/dp-pd/prof/details/download-telecharger/comp/getFile.cfm?LANG=E&GEONO=010&FILETYPE=CSV`
- Geographic Attribute File 2021 (92-151):
  `https://www12.statcan.gc.ca/census-recensement/2021/geo/aip-pia/attribute-attribs/files-fichiers/2021_92-151_X.zip`
- Dissemination Geographies Relationship File 2021:
  `https://www12.statcan.gc.ca/census-recensement/2021/geo/sip-pis/dguid-idugd/files-fichiers/2021_98260004.zip`
- Index of Remoteness 2021 (17-26-0001): page `https://www150.statcan.gc.ca/n1/pub/17-26-0001/172600012020001-eng.htm`
  refuses scripts. Reading an archived copy to find the file link was denied by the permission system, so it was not tried.

## How the file is built (deviations from the brief, forced by the refusals)

- **Crosswalk.** Built from the PMD instead of the 2021 Geographic Attribute File.
  - 2016 blocks nest in the 2013 ridings, so block → riding is exact (PMD `fed_name`, all 338 matched).
  - Block → 2016 CSD and → 2016 CT: PMD centroid in polygon. CSD names agree with the PMD's own `cs_name` for 100% of
    blocks.
  - 2016 and 2021 CSD codes are identical wherever a CSD exists in both (ISC's CWB time series).
- **Weights: 2021 populations on 2016 blocks.**
  - The PMD's `db_pop` is truncated at 999. No block has 1,000 or more people; the total is 32.4M against 35.2M in 2016.
    High-rise blocks are therefore lost: raw sums are as low as 46% of a riding's 2021 population (Spadina–Fort York; Toronto Centre 52%, Mississauga Centre 54%).
  - Fix 1: each 2016 DA whose code exists among 2021 DAs (54,622 of 56,589) is rescaled to its 2021 population
    (98-10-0015), split across its blocks in proportion to `db_pop`.
  - Fix 2: each riding is calibrated to its 2021 population (98-10-0010). The calibration factor has median 1.008 and
    p5–p95 of .997–1.186.
- **Census values: CSD (or CT) level, not riding level.** Each riding value is the population-weighted mean over its
  blocks of the block's CT value (income, low income, where a 2016 CT has 2021 data: 75% of the population) or else its
  CSD value.
  - 2016 CTs split by 2021 take the weighted mean of their 2021 parts (407 CTs). 72 CTs have no value.
  - **Indigenous share is CSD-only**: no CT table exists on www150. In 200 of the 335 provincial ridings, the largest CSD
    spans several ridings. In 138 of those it holds 90%+ of the riding, so their Indigenous share is the city's (flat
    across, e.g., Toronto's ridings).
  - National check: riding-weighted Indigenous share .0496 vs .0497 in the table.
- **Remoteness is the 2016 index** (2021 refused).
- **Share rural:** no population-centre data. `outside_cmaca` (share of the population in blocks outside any CMA/CA) is a
  proxy. It is not a model block: it is the riding-level copy of the rural treatment.
- **Services index.**
  - The 7 PMD gravity scores: employment, pharmacy, childcare, health care, grocery, primary school, secondary school.
    0 = no such service within its distance threshold; blocks flagged "N/A" are NA.
  - Each block's score becomes its national population-weighted percentile (mid-rank).
  - Riding value = the population-weighted mean percentile. Index = the mean of the 7 (0–1, higher = closer to
    services). Cronbach α of the 7 across ridings = .964.
- **CWB gap.**
  - `nonind_cwb21`: population-weighted CWB of the non-Indigenous CSD parts inside the riding.
  - `fn_cwb21_50km`: **unweighted** mean CWB of the scored First Nations CSDs within **50 km of the riding boundary**
    (polygon to polygon, so CSDs inside count). Inuit communities are excluded.
  - Gap = non-Indigenous minus First Nations.
  - 73 of the 1,066 First Nations CSDs of 2021 are not in the 2016 polygons and are dropped (15 of them scored).
  - **117 of 335 ridings have no scored First Nations CSD within 50 km** (gap NA; 4,451 of the 10,316 respondents). This
    includes Montreal, where Kahnawake and Kanesatake are unscored.
  - In the models, a missing gap is set to the mean (0 in SD units) and flagged with `nogap`.
  - The 2021 and 2016 gaps correlate .89.

### Columns of `data-clean/riding_context_2021.csv` (one row per 2013-order FEDUID, 338 rows incl. territories)

| Column | Meaning |
|---|---|
| `FEDUID`, `pop21` | Riding (2013 Representation Order); 2021 population (98-10-0010) |
| `indig_share`, `fn_share`, `metis_share`, `inuit_share` | Indigenous identity (total; single First Nations, Métis, Inuk responses), share of the private-household population, CSD-level, 2021 |
| `indig_data_cov`, `inc_data_cov`, `ir_data_cov` | Share of the riding's population in blocks whose CSD/CT has data for that variable |
| `med_hh_inc` | Median household total income 2020 ($), CT where available else CSD, population-weighted mean |
| `lowinc_limat` | Prevalence of low income (LIM-AT, 2020), same rule |
| `inc_from_ct` | Share of the riding's population whose income values come from a CT |
| `outside_cmaca` | Share of population outside any CMA/CA (PMD; rural proxy) |
| `remote_ir2016` | Index of Remoteness 2016, population-weighted (0 = least remote) |
| `svc_employment` … `svc_educsec` | Mean national population-weighted percentile of the PMD proximity score, 7 services |
| `services_index` | Mean of the 7 `svc_` columns |
| `nonind_cwb21`, `nonind_cwb16` | Population-weighted CWB of non-Indigenous CSD parts in the riding |
| `fn_cwb21_50km`, `fn_cwb16_50km` | Unweighted mean CWB of scored First Nations CSDs within 50 km of the riding |
| `cwb_gap21_50km`, `cwb_gap16_50km` | `nonind` − `fn` (NA if no scored First Nations CSD within 50 km) |
| `n_fn_50km`, `n_fn_scored_50km` | First Nations CSDs within 50 km (all; with a 2021 CWB score) |
| `n_fn_in`, `fn_cwb21_in`, `cwb_gap21_in` | Same, First Nations CSDs inside or touching the riding |
| `n_csd`, `main_csd`, `main_csd_share`, `main_csd_spans` | CSDs in the riding; its largest CSD, that CSD's share of the riding's population, and whether that CSD spans several ridings |

## Models

**Setup.**
- Script 11's common sample, reproduced exactly: N = 10,316; (b) +.070, (d) +.043.
- Every respondent has every context variable (334 ridings), so the sample does not move.
- Outcome: the 3-item scale (0–1). Rural/town and suburb vs city. OLS, province FE, SE clustered by riding.
- Context variables are per 1 SD across the 335 provincial ridings (unweighted).
- Blocks:
  - Indigenous share
  - income: log median household income + low income
  - remoteness
  - services index
  - CWB gap: gap + `nogap`
- Models:
  - A = script 11's (b)
  - D = C + left-right + party ID (the brief, literally)
  - D′ = C + all of script 11's step-(d) controls (adds income, religion, union)

**Table 1. Rural/town minus city, 3-item scale (N = 10,316)**

| Model | Rural/town gap (SE) | 95% CI | % of A | Suburb gap |
|---|---|---|---|---|
| (a) province FE only | +.092 (.008)** | | 131 | |
| **A** = (b): + age, female, educ, born in Canada | **+.070 (.008)**\*\* | [.055, .086] | 100 | +.046 (.008)** |
| B: A + Indigenous share | +.064 (.009)** | [.047, .080] | 90 | +.045 (.008)** |
| B: A + income / low income | +.056 (.009)** | [.040, .073] | 80 | +.031 (.008)** |
| B: A + remoteness | +.046 (.009)** | [.029, .063] | 65 | +.042 (.008)** |
| B: A + services index | +.017 (.009)+ | [−.001, .035] | 24 | +.021 (.007)** |
| B: A + CWB gap | +.054 (.008)** | [.038, .069] | 76 | +.041 (.008)** |
| **C**: A + all five blocks | **+.018 (.009)+** | [−.000, .037] | 26 | +.021 (.007)** |
| **D**: C + left-right + party ID | **+.006 (.009)** | [−.011, .023] | 9 | +.010 (.007) |
| D′: C + all step-(d) controls | +.007 (.009) | [−.010, .024] | 10 | +.009 (.007) |

- On the larger step-(b) sample (N = 12,990): A +.067, C +.017*.
- Joint Wald test of the context variables in C: F = 16.8, p < .001.

**Gelbach decomposition, share of A's gap (.0705) explained by each block (cluster bootstrap by riding, 500 reps)**

| Block | A → C | A → D |
|---|---|---|
| Services index | .030 (.010) = **42%** | .010 (.008) = 15% |
| CWB gap | .010 (.003) = 14% | .007 (.003) = 10% |
| Remoteness | .009 (.007) = 13% | .015 (.007) = 21% |
| Income / low income | .002 (.004) = 3% | .003 (.003) = 5% |
| Indigenous share | .002 (.004) = 2% | .002 (.004) = 3% |
| Left-right + party ID | | .027 (.004) = 38% |
| Unexplained | .018 = 26% | .006 = 9% |

- Within the CWB block, almost all of the .010 comes from `nogap` (Γ −.352 × β −.024 = .0085), not from the size of the
  gap (Γ −.102 × β −.016 = .0016). Rural respondents are more often within 50 km of a scored First Nation.
- Rural/town respondents' riding context, relative to city respondents (Γ, in riding SDs):
  - services −1.51
  - remoteness +.73
  - low income −.51
  - Indigenous share +.34
  - gap −.10
  - `nogap` −.35

**Table 2. Context coefficients (per riding SD; outcome 0–1; SE clustered by riding)**

| Variable (raw SD) | B (own block) | C | D | D′ |
|---|---|---|---|---|
| Indigenous share (.083) | +.020 (.008)* | +.005 (.011) | +.006 (.011) | +.005 (.011) |
| Log median household income (.197) | −.015 (.007)* | +.008 (.007) | −.003 (.006) | −.002 (.006) |
| Low income, LIM-AT (.039) | −.029 (.007)** | −.003 (.007) | −.007 (.006) | −.006 (.006) |
| Remoteness 2016 (.124) | +.034 (.006)** | +.013 (.010) | +.020 (.009)* | +.019 (.009)* |
| Services index (.181) | −.035 (.004)** | −.020 (.006)** | −.007 (.005) | −.007 (.005) |
| CWB gap (6.8 points) | −.016 (.006)** | −.016 (.006)** | −.010 (.005)* | −.009 (.005)+ |
| No scored First Nation within 50 km | −.043 (.008)** | −.024 (.008)** | −.018 (.007)* | −.018 (.007)* |

**Services or urbanness?**
- The services index correlates −.60 with rural/town among respondents and −.70 with `outside_cmaca` across ridings.
- The riding's share outside CMA/CA on its own barely moves the gap: A + `outside_cmaca` gives +.061.
- Adding services to that gives +.025, and in C + `outside_cmaca` both keep their own coefficient: services −.026**,
  outside CMA/CA −.015*.
- So the index carries more than the CMA/non-CMA split. But it is still a block-level measure of how much is nearby, and
  it cannot separate "fewer services" from "fine-grained urbanness".

**Does the CWB gap moderate the rural gap?** Model: gap × (rural/town, suburb), with `nogap` also interacted.
- On A:
  - gap slope in cities −.028 (.008)**
  - **gap slope for rural/town −.009 (.007)**
  - rural × gap +.019 (.009)*
- On C:
  - gap slope in cities −.026**
  - rural/town slope −.010 (.007)
  - rural × gap +.016 (.009)+
- Ridings with a gap only (N = 5,865, 217 ridings):
  - A + gap: rural × gap +.016 (.010)
  - C: rural × gap +.012 (.009)
- With the 2016 gap: rural × gap +.017 (.009)+.
- Reading: a larger gap goes with *less* negative views in cities and with nothing in rural ridings. The "visible poverty"
  prediction is the reverse (a positive rural slope).

**Multicollinearity.**
- Riding-level correlations: log income–low income −.79; remoteness–Indigenous share .68; remoteness–services −.66;
  Indigenous share–gap .39. Everything else is |r| ≤ .35.
- VIF in C: Indigenous share 3.6, log income 5.8, low income 5.7, remoteness 5.9, services 4.5, gap 2.0, `nogap` 1.8.
  This is moderate, but with 334 clusters, the shares that the blocks split among themselves are fragile: remoteness goes
  from 13% (A → C) to 21% (A → D).

## Five honest lines

1. Riding context accounts for about three quarters of the rural gap left after demographics (.070 → .018, CI touching
   0). Adding left-right and party leaves .006 (n.s.). On these data, the rural gap is context plus ideology, with
   little left over.
2. Most of that is the services index (42%). It is a block-level measure of density and proximity to everything, so it
   says "rural respondents live far from everything", not that services cause attitudes. It may simply measure urbanness
   better than the self-reported rural/urban item.
3. Local Indigenous share and income or poverty explain almost nothing once the others are in (2–3% each). Remoteness
   matters some (13–21%, imprecise).
4. The CWB gap does not support "visible poverty". Its 14% comes from merely having a First Nation within 50 km. A larger
   gap goes with less negative views in cities and with nothing in rural ridings: the wrong sign.
5. The measures are coarse:
   - CSD-level Indigenous share (flat across big-city ridings)
   - 2016 remoteness
   - 2016 block geometry with rescaled 2021 populations
   - 43% of respondents (35% of ridings) with no gap
   - 334 clusters

   Treat the block shares as orders of magnitude, not estimates.

## Open for him

- **Framing of the services result:** a mechanism (rural people lack services, and resentment follows), or a better
  urbanness measure (riding-level density does the work the self-report does)? A test that could tell them apart, not
  run: services within the rural/town group only, or services at a finer scale than the riding.
- **D as written:** C + left-right + party, per the brief. D′ adds income, religion and union and changes nothing
  (+.007).
- **Manual downloads, if he wants them** (browser):
  - the Census Profile on the 2013 ridings (GEONO=010), for a true riding-level Indigenous share;
  - the 2021 Geographic Attribute File, for exact 2021 block weights;
  - the 2021 Index of Remoteness.
  URLs are above. Put them in `data/dl_context/` and say so; the script would need small changes to use them.
- **Choices to confirm:**
  - First Nations mean unweighted (each community counts once)
  - 50 km from the riding boundary
  - missing gap = mean + indicator
  - context SD across ridings, not respondents
