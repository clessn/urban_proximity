# =============================================================================
# 02e_centroids_fix.R (2026-12-14)
# Patch data-clean/proximity_fed_v2.csv/.rds (made by 02d) for the ridings whose whole-riding centroid lies OUTSIDE the
# riding (diagnosis: stations/notes/centroids_check.md):
#   12005 Halifax: Sable Island (~290 km offshore) pulls the centroid into the Atlantic. New point: centroid of the
#         mainland part (the Elections Canada part that touches Halifax West, 12006).
#   35030 Flamborough--Glanbrook: wraps around Hamilton; the centroid falls in Hamilton. New point: nearest point of the
#         riding to its centroid, moved 250 m inside.
# Every other row is left as 02d wrote it (StatCan cartographic boundaries; a full rerun of 02d needs
# data/shapefiles/fed_boundary/lfed000b21a_e.shp, not on the server). Reserve groups are untouched (reserves_expanded.rds).
# Idempotent: the patched rows are recomputed from geometry, not from the previous values.
# =============================================================================
.libPaths(c('/home/ral/R/library', .libPaths()))
suppressMessages({library(sf); library(dplyr)})
sf_use_s2(FALSE)
setwd("/home/ral/Projects/urban_proximity")

raw <- st_read("data/dl_fed/shp/FED_CA_2_2_ENG.shp", quiet = TRUE) %>% st_transform(3347) %>% st_make_valid() %>%
  mutate(FEDUID = as.numeric(FEDNUM))

# Halifax: mainland part
hx <- raw %>% filter(FEDUID == 12005)
hw <- raw %>% filter(FEDUID == 12006) %>% st_union()          # Halifax West, the mainland neighbour
dhw <- as.numeric(st_distance(hx, hw)) / 1000
print(data.frame(part = seq_len(nrow(hx)), area_km2 = as.numeric(st_area(hx)) / 1e6, km_to_halifax_west = dhw))
hx_main <- hx[which.min(dhw), ]     # the mainland part touches Halifax West; the Sable Island part lies ~290 km offshore
p_hx <- suppressWarnings(st_centroid(st_geometry(hx_main)))
# Flamborough--Glanbrook: nearest point inside
fg <- raw %>% filter(FEDUID == 35030) %>% group_by(FEDUID) %>% summarise(geometry = st_union(geometry), .groups = "drop")
c_fg <- suppressWarnings(st_centroid(st_geometry(fg)))
p_fg <- st_cast(st_nearest_points(c_fg, st_buffer(st_geometry(fg), -250)), "POINT")[2]
fix <- data.frame(FEDUID = c(12005, 35030), x = c(st_coordinates(p_hx)[1], st_coordinates(p_fg)[1]),
                  y = c(st_coordinates(p_hx)[2], st_coordinates(p_fg)[2]),
                  method = c("centroid of the mainland part (Sable Island excluded)", "nearest point inside the riding (250 m in)"))
pts <- st_as_sf(fix, coords = c("x", "y"), crs = 3347)
whole <- raw %>% filter(FEDUID %in% fix$FEDUID) %>% group_by(FEDUID) %>% summarise(geometry = st_union(geometry), .groups = "drop")
fix$inside <- as.logical(st_intersects(pts, whole[match(fix$FEDUID, whole$FEDUID), ], sparse = FALSE)[cbind(1:2, 1:2)])
stopifnot(all(fix$inside))
print(fix)

# Recompute every proximity column for the patched rows, exactly as 02d §5 does
res <- readRDS("data-clean/reserves_expanded.rds")
rc  <- suppressWarnings(st_centroid(st_transform(res, 3347)))
cwb <- res$CWB
q4 <- quantile(cwb, .75, na.rm = TRUE); q1 <- quantile(cwb, .25, na.rm = TRUE)
i4 <- which(!is.na(cwb) & cwb >= q4); i1 <- which(!is.na(cwb) & cwb <= q1)
stopifnot(length(i4) == 175, length(i1) == 167, sum(!is.na(cwb)) == 626)      # groups unchanged (04b)
Dm <- matrix(as.numeric(st_distance(pts, rc)), nrow(pts)) / 1000

v2 <- readRDS("data-clean/proximity_fed_v2.rds")
for (k in seq_len(nrow(fix))) {
  r <- which(v2$FEDUID == fix$FEDUID[k]); d <- Dm[k, ]; n <- which.min(d)
  v2$dist_nearest_reserve_km[r] <- min(d); v2$nearest_reserve_cwb[r] <- cwb[n]
  v2$nearest_reserve_name[r] <- rc$CSDNAME[n]; v2$nearest_reserve_type[r] <- rc$CSDTYPE[n]; v2$nearest_reserve_pop[r] <- res$Pop[n]
  v2$dist_nearest_cwb_Q4_km[r] <- min(d[i4]); v2$dist_nearest_cwb_Q1_km[r] <- min(d[i1])
  v2$reserves_within_50km[r] <- sum(d < 50); v2$reserves_within_100km[r] <- sum(d < 100); v2$reserves_within_200km[r] <- sum(d < 200)
  v2$log_dist_nearest_km[r] <- log(v2$dist_nearest_reserve_km[r] + 1)
  v2$log_dist_cwb_q4_km[r] <- log(v2$dist_nearest_cwb_Q4_km[r] + 1); v2$log_dist_cwb_q1_km[r] <- log(v2$dist_nearest_cwb_Q1_km[r] + 1)
  v2$log_reserves_50km[r] <- log(v2$reserves_within_50km[r] + 1); v2$log_reserves_100km[r] <- log(v2$reserves_within_100km[r] + 1)
  v2$log_reserves_200km[r] <- log(v2$reserves_within_200km[r] + 1)
}
print(v2[v2$FEDUID %in% fix$FEDUID, c("FEDUID", "dist_nearest_reserve_km", "nearest_reserve_name", "dist_nearest_cwb_Q4_km",
                                       "dist_nearest_cwb_Q1_km", "reserves_within_50km", "reserves_within_100km", "reserves_within_200km")])
write.csv(v2, "data-clean/proximity_fed_v2.csv", row.names = FALSE)
saveRDS(v2, "data-clean/proximity_fed_v2.rds")
write.csv(fix, "data-clean/riding_centroid_fixes.csv", row.names = FALSE)
cat("Patched", nrow(fix), "rows of data-clean/proximity_fed_v2.csv/.rds; points in data-clean/riding_centroid_fixes.csv\n")
