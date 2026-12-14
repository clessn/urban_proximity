# Scratch 18 (2026-12-14): which riding centroids are right? The model file (data-clean/proximity_fed_v2.csv, R/02d)
# vs the map's (stations/05_results.R §2: centroid of the unioned Elections Canada FED_CA_2_2 polygons).
# The StatCan boundary file R/02d read (data/shapefiles/fed_boundary/lfed000b21a_e.shp) is not on this machine, so the
# 02d centroid of each riding is recovered by trilateration from the three distances stored in v2 (nearest reserve of
# any kind, nearest Q4, nearest Q1) to the known reserve centroids (data-clean/reserves_expanded.rds).
.libPaths(c('/home/ral/R/library', .libPaths()))
suppressMessages({library(sf); library(dplyr)})
sf_use_s2(FALSE)
setwd("/home/ral/Projects/urban_proximity")
raw <- st_read("data/dl_fed/shp/FED_CA_2_2_ENG.shp", quiet = TRUE) %>% st_transform(3347) %>% st_make_valid()
fed <- raw %>% group_by(FEDUID = as.numeric(FEDNUM)) %>% summarise(geometry = st_union(geometry), .groups = "drop") %>% filter(FEDUID < 60000)
fc  <- suppressWarnings(st_centroid(fed)); XY <- st_coordinates(fc)
res <- readRDS("data-clean/reserves_expanded.rds") %>% st_transform(3347)
R   <- st_coordinates(suppressWarnings(st_centroid(res)))
v2  <- read.csv("data-clean/proximity_fed_v2.csv")
cat("v2 rows", nrow(v2), "; unique FEDUID", n_distinct(v2$FEDUID), "; duplicated:", v2$FEDUID[duplicated(v2$FEDUID)], "\n")
v2 <- v2[match(fed$FEDUID, v2$FEDUID), ]
i4 <- which(!is.na(res$CWB) & res$CWB >= 65); i1 <- which(!is.na(res$CWB) & res$CWB <= 50)
mind <- function(p, idx) sqrt(min((R[idx, 1] - p[1])^2 + (R[idx, 2] - p[2])^2)) / 1000
obj <- function(p, k) (mind(p, seq_len(nrow(R))) - v2$dist_nearest_reserve_km[k])^2 +
  (mind(p, i4) - v2$dist_nearest_cwb_Q4_km[k])^2 + (mind(p, i1) - v2$dist_nearest_cwb_Q1_km[k])^2
# the map centroid's mismatch with v2
gapA <- sapply(seq_len(nrow(fed)), function(k) abs(mind(XY[k, ], seq_len(nrow(R))) - v2$dist_nearest_reserve_km[k]))
gap4 <- sapply(seq_len(nrow(fed)), function(k) abs(mind(XY[k, ], i4) - v2$dist_nearest_cwb_Q4_km[k]))
gap1 <- sapply(seq_len(nrow(fed)), function(k) abs(mind(XY[k, ], i1) - v2$dist_nearest_cwb_Q1_km[k]))
big <- which(gapA > .5 | gap4 > .5 | gap1 > .5)
cat("ridings off by > .5 km on any of the three:", length(big), "\n")
# recover the 02d centroid for the differing ridings: multi-start Nelder-Mead around the map centroid
rec <- t(sapply(big, function(k) {
  starts <- rbind(XY[k, ], XY[k, ] + c(5e4, 0), XY[k, ] - c(5e4, 0), XY[k, ] + c(0, 5e4), XY[k, ] - c(0, 5e4),
                  XY[k, ] + c(1.5e5, 0), XY[k, ] - c(1.5e5, 0), XY[k, ] + c(0, 1.5e5), XY[k, ] - c(0, 1.5e5))
  fits <- lapply(seq_len(nrow(starts)), function(s) optim(starts[s, ], obj, k = k, control = list(maxit = 4000, reltol = 1e-14)))
  b <- fits[[which.min(sapply(fits, `[[`, "value"))]]; c(b$par, b$value) }))
rec <- data.frame(FEDUID = fed$FEDUID[big], x02d = rec[, 1], y02d = rec[, 2], fit_km2 = rec[, 3])
p02 <- st_as_sf(rec, coords = c("x02d", "y02d"), crs = 3347)
# geometry facts per riding: parts, area, map centroid inside?, 02d centroid inside?, distance between them,
# distance of each to the nearest part boundary if outside
parts <- st_cast(fed[big, ], "MULTIPOLYGON") %>% st_cast("POLYGON", warn = FALSE)
pinfo <- parts %>% mutate(a = as.numeric(st_area(geometry)) / 1e6) %>% st_drop_geometry() %>% group_by(FEDUID) %>%
  summarise(n_parts = n(), area_km2 = sum(a), largest_share = max(a) / sum(a), .groups = "drop")
out <- rec %>% mutate(gap_any = gapA[big], gap_q4 = gap4[big], gap_q1 = gap1[big],
  shift_km = sqrt((x02d - XY[big, 1])^2 + (y02d - XY[big, 2])^2) / 1000,
  map_inside = as.logical(st_intersects(fc[big, ], fed[big, ], sparse = FALSE)[cbind(seq_along(big), seq_along(big))]),
  v2_inside = as.logical(st_intersects(p02, fed[big, ], sparse = FALSE)[cbind(seq_along(big), seq_along(big))]),
  map_out_km = as.numeric(st_distance(fc[big, ], fed[big, ], by_element = TRUE)) / 1000,
  v2_out_km = as.numeric(st_distance(p02, fed[big, ], by_element = TRUE)) / 1000) %>% left_join(pinfo, by = "FEDUID") %>%
  mutate(name = raw$ENNAME[match(FEDUID, as.numeric(raw$FEDNUM))])
options(width = 220)
cat("\nAll ridings off by > .5 km, sorted by the Q4 gap:\n")
print(out %>% arrange(desc(gap_q4)) %>% transmute(FEDUID, name = substr(name, 1, 34), gap_q4 = round(gap_q4, 1), gap_q1 = round(gap_q1, 1),
  gap_any = round(gap_any, 1), shift_km = round(shift_km, 1), fit = signif(fit_km2, 2), n_parts, area_km2 = round(area_km2),
  largest_share = round(largest_share, 3), map_inside, v2_inside, map_out_km = round(map_out_km, 1), v2_out_km = round(v2_out_km, 1)), row.names = FALSE)
cat("\nRecovered (fit < 0.01 km^2):", sum(out$fit_km2 < .01), "of", nrow(out), "\n")
cat("Map centroid outside its riding:", sum(!out$map_inside), "; v2 centroid outside:", sum(!out$v2_inside), "\n")
# all 334 ridings: is the map centroid inside its own riding?
allin <- as.logical(st_intersects(fc, fed, sparse = FALSE)[cbind(seq_len(nrow(fed)), seq_len(nrow(fed)))])
cat("All 334: map centroid outside its riding:", sum(!allin), "->", fed$FEDUID[!allin], "\n")
saveRDS(list(out = out, fed = fed, fc = fc, p02 = p02), "/tmp/cc/check.rds")
