**DRAFT** (2026-12-14). Which riding centroids are right: the model file or the map's? Script: `stations/scratch/18_centroids_check.R`.

## How each was computed

**Model file** (`data-clean/proximity_fed_v2.csv`, made by `R/02d_proximity_expanded.R`, last run 2026-04-05, commit 7def6f6):

```r
fed <- st_read("data/shapefiles/fed_boundary/lfed000b21a_e.shp",  quiet = TRUE) %>%
  filter(as.numeric(PRUID) < 60)   # exclude territories
fed_proj <- fed %>% st_transform(3347)
fed_centroids <- fed_proj %>% st_centroid() %>% mutate(FEDUID = as.numeric(FEDUID))
```

- Boundaries: Statistics Canada 2021 Census federal electoral districts, **cartographic** file (`b`), so clipped to the shoreline. The CSV still carries the file's `DGUID` (`2013A0004…`, the 2013 Representation Order) and `LANDAREA`.
- One row per riding, so `st_centroid` takes the centroid of the whole multipolygon: all parts, islands included, in EPSG:3347 (planar).
- This file is **not on this machine**, and I could not download it (the download was refused).

**Map** (`stations/05_results.R` §2, used by `05b_figures.R` for u18, and for `d_tr`, the scenario A/B distances):

```r
fed <- st_read("data/dl_fed/shp/FED_CA_2_2_ENG.shp", quiet = TRUE) %>% st_transform(3347) %>% st_make_valid() %>%
  group_by(FEDUID = as.numeric(FEDNUM)) %>% summarise(geometry = st_union(geometry), .groups = "drop") %>%
  filter(FEDUID < 60000)
fc  <- suppressWarnings(st_centroid(fed))
```

- Boundaries: Elections Canada, 2013 Representation Order. This is the **legal** boundary file: boundaries run into lakes and the sea.
- 347 rows for 338 ridings. The union puts the parts back together, so here too the centroid is of all parts, in EPSG:3347.

**Same method, same representation order, same codes: the geometry is the only difference.** The Elections Canada polygons include water:

- Elections Canada area divided by StatCan land area: median 1.07, above 1.02 in 293 of 335 ridings.
- Largest ratios: Victoria 10.6×, Richmond Centre 9.2×, Saanich–Gulf Islands 3.1×, Halifax 3.1×.
- The gap tracks the water. The Spearman correlation between the "any" gap and the area ratio is 0.67. The median ratio is 1.34 in the 87 ridings that differ by more than 0.5 km, against 1.06 in the rest.
- The large gaps are all on coasts or the Great Lakes: Labrador, Skeena, Manicouagan, Bruce–Grey–Owen Sound (Georgian Bay and Lake Huron), North Island–Powell River, Parry Sound–Muskoka, Chatham-Kent–Leamington (Lake Erie). In each, water pulls the map's centroid offshore.
- I tried to build land-only ridings by clipping to the 2016 census subdivisions (`data/dl_context/csd2016`). The clip changed nothing: that file also includes water, so **no land-only boundary file is available locally.**

## Where the model file's centroids lie

The StatCan file isn't here. So I recovered each model-file centroid by trilateration: it is the point that reproduces the three distances stored in v2 (nearest reserve of any kind, nearest Q4, nearest Q1) to the known reserve centroids.

- Only credible where the three gaps differ. Where the nearest reserve of any kind is also the nearest Q4 or Q1, two circles coincide and there are two mirror solutions.
- That is why 35002, 10003, 35100, 59041 and 35092 show shifts of 27 to 450 km in the scratch output. **Those five are not trusted.**

| Riding | Map centroid | Model-file centroid (recovered) | Distance between them |
|---|---|---|---|
| 12005 Halifax | **outside**, 122 km at sea | **outside**, 33 km at sea, beyond even the water-inclusive polygon | 113 km |
| 10004 Labrador | inside (water-inclusive polygon) | inside | 32 km |
| 24046 Manicouagan | inside | inside | 38 km |
| 35014 Bruce–Grey–Owen Sound | pulled toward Georgian Bay | inside | 23 km |
| 59037 North Island–Powell River | pulled toward the strait | inside | 22 km |

- All five model-file centroids fit with a residual under 1e-11 km².
- "Inside" is tested against the Elections Canada polygon, which includes water. So "inside" there means not beyond the legal boundary. It does not prove the point is on land.
- **Halifax (12005).** The riding is the Halifax peninsula and mainland (about 184 km² of land) plus **Sable Island**, about 290 km offshore (about 31 km² of land). The island pulls the whole-riding centroid into the Atlantic in both files, so neither centroid is near where people live. Under his rule ("moved inside the riding only if it falls outside"), both are wrong.
- **Flamborough–Glanbrook (35030)** wraps around Hamilton. Its centroid of all parts falls in Hamilton, outside the riding: the map's does, and the model file's agrees with the map's within 0.5 km on all three distances. So it also falls outside.
- **Steveston–Richmond East (59031).** The map's centroid is outside (in the water). The recovered model-file centroid is inside.

## Verdict

- **The model file is right in method and wrong in two ridings.**
  - Method: StatCan land boundaries, the riding codes CES 2021 uses, and the centroid of all parts.
  - The two ridings: Halifax (12005, 73 CES respondents) and Flamborough–Glanbrook (35030, 32 respondents). Their whole-riding centroids lie outside the riding.
- **The map's centroids are wrong for all 87 ridings that differ by more than 0.5 km.** They are centroids of land plus water.
- So, by his rule: correct the model file for those two ridings and rerun (Part 2). Separately, the map and `d_tr` should use the model file's centroids.

## The fix, as done (`R/02e_centroids_fix.R`)

Only rows whose centroid falls outside the riding are patched (Halifax, Flamborough–Glanbrook). Every other row of v2 is unchanged.

- **Halifax.** New point: the centroid of the riding's mainland part, i.e. the Elections Canada part nearest the recovered centroid, which is not the Sable Island part. It lies inside the riding.
- **Flamborough–Glanbrook.** New point: the nearest point of the riding to its whole-riding centroid, moved 250 m inside.
- For both rows, every distance, count, log column and nearest-reserve attribute (name, type, CWB, population) is recomputed from the new point.
- The new points' coordinates are saved in `data-clean/riding_centroid_fixes.csv`. `05_results.R` now uses them for `d_tr` in those two ridings.

**Not fixed, needs the StatCan file:**

- In the other 85 differing ridings, the scenario A/B distances (`d_tr`) and the u18 map dots still use the Elections Canada (water-inclusive) centroids.
- A full regeneration of 02d needs `lfed000b21a_e.shp` in `data/shapefiles/fed_boundary/` (and `lcsd000b21a_e.shp` for the reserves), and a check of whether any centroid in an island riding falls in water.
