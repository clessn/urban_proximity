# His model (2026-12-02): lm(perception ~ distance of the respondent's nearest reserve from an urban centre).
# Hunch: a reserve close to an urban market can run tax-free / gaming commerce, so people whose nearest reserve
# is close to a city see Indigenous peoples as privileged. Station 1 evidence, NOT the paper's specification.
# Key variable: for each riding's nearest reserve (v2's nearest_reserve_name; riding centroid, EPSG:3347,
#   reserves_expanded.rds), km from that reserve's centroid to the nearest CMA polygon (0 if inside), log(km + 1).
#   Robustness: nearest CMA or CA.
# Boundaries: StatCan's 2021 CMA file is behind a browser check (refused by script, 2026-12-02), so the NRCan mirror
#   of StatCan's 2016 file is used (CMATYPE B = CMA, K/D = CA). The 2021 CMA list is rebuilt on those 2016 polygons:
#   the 6 CAs promoted to CMA in 2021 (Fredericton, Drummondville, Red Deer, Kamloops, Chilliwack, Nanaimo) count as
#   CMAs, and the 3 CAs absorbed in 2021 (Arnprior, Carleton Place into Ottawa-Gatineau; Leamington into Windsor)
#   count as CMA territory. Other 2016-2021 boundary changes are not captured.
# Specification: scratch/06 (= script 04): OLS, age + female + educ + born_canada + factor(province), SE clustered by
#   feduid, non-Indigenous respondents. Outcomes coded as in scratch/09 (0-1, higher = more negative, "don't know" = NA).
# Read-only on data-clean/. Downloads in data/ (gitignored, already there from 07/08). No plots (Rplots.pdf is tracked).
.libPaths(c('/home/ral/R/library', .libPaths()))
suppressMessages({library(dplyr); library(haven); library(sandwich); library(lmtest); library(sf)})
sf_use_s2(FALSE)
setwd("/home/ral/Projects/urban_proximity")

# ---------------------------------------------------------------------------------------------------------
# 0. Geometry: verbatim from scratch/07-08 (EC 2013 ridings, plain centroids in EPSG:3347, reserve centroids).
fed_url <- paste0("https://ftp.maps.canada.ca/pub/elections_elections/Electoral-districts_Circonscription-electorale/",
                  "federal_electoral_districts_boundaries_2015/federal_electoral_districts_boundaries_2015_shp_en.zip")
fed_shp <- "data/dl_fed/shp/FED_CA_2_2_ENG.shp"
if (!file.exists(fed_shp)) {
  dir.create("data/dl_fed", showWarnings = FALSE, recursive = TRUE)
  download.file(fed_url, "data/dl_fed/fed2013.zip", mode = "wb")
  unzip("data/dl_fed/fed2013.zip", exdir = "data/dl_fed/shp")
}
fed <- st_read(fed_shp, quiet = TRUE) %>% st_transform(3347) %>% st_make_valid() %>%
  group_by(FEDUID = as.numeric(FEDNUM)) %>% summarise(geometry = st_union(geometry), .groups = "drop") %>%
  filter(FEDUID < 60000)
fc  <- suppressWarnings(st_centroid(fed))
res <- readRDS("data-clean/reserves_expanded.rds") %>% st_transform(3347)
rc  <- suppressWarnings(st_centroid(res))
D   <- matrix(as.numeric(st_distance(fc, rc)), nrow(fc)) / 1000   # km, ridings x reserves
v2  <- read.csv("data-clean/proximity_fed_v2.csv")
stopifnot(setequal(fc$FEDUID, v2$FEDUID))
v2  <- v2[match(fc$FEDUID, v2$FEDUID), ]

# ---------------------------------------------------------------------------------------------------------
# 1. Baseline check (verbatim from 08): the rebuild must reproduce 07/08 (cor .992 / .995 / 1.000, 95.8% same nearest).
q4_cut <- quantile(res$CWB, .75, na.rm = TRUE); q1_cut <- quantile(res$CWB, .25, na.rm = TRUE)
i4 <- which(!is.na(res$CWB) & res$CWB >= q4_cut); i1 <- which(!is.na(res$CWB) & res$CWB <= q1_cut)
rb <- data.frame(FEDUID = fc$FEDUID, near = apply(D, 1, min), d4 = apply(D[, i4], 1, min), d1 = apply(D[, i1], 1, min),
                 near_name = res$CSDNAME[apply(D, 1, which.min)])
chk <- function(a, b) c(cor = cor(a, b), med_absdiff = median(abs(a - b)), p90 = unname(quantile(abs(a - b), .9)),
                        max = max(abs(a - b)), share_within_1km = mean(abs(a - b) < 1))
baseline_check <- rbind(nearest = chk(rb$near, v2$dist_nearest_reserve_km), q4 = chk(rb$d4, v2$dist_nearest_cwb_Q4_km),
                        q1 = chk(rb$d1, v2$dist_nearest_cwb_Q1_km))
same_nearest <- mean(rb$near_name == v2$nearest_reserve_name)
cat("Baseline check, rebuilt vs v2 (km):\n"); print(round(baseline_check, 3))
cat("Same nearest reserve as v2:", round(same_nearest, 3), "\n")
stopifnot(abs(baseline_check[, "cor"] - c(.992, .995, 1.000)) < .0006, abs(same_nearest - .958) < .0006)
stopifnot(all.equal(v2$log_dist_nearest_km, log(v2$dist_nearest_reserve_km + 1)))   # v2's log is log(km + 1)

# The nearest reserve itself is taken from v2 (nearest_reserve_name), so the rebuild gap does not move it.
# Names are not unique in reserves_expanded (9 duplicates): among same-name CSDs, keep the one whose rebuilt distance
# from the riding centroid is closest to v2's dist_nearest_reserve_km.
# Tie-break: first keep candidates whose CWB is identical to v2's nearest_reserve_cwb (NA = NA), then the closest distance.
near_idx <- sapply(seq_len(nrow(v2)), function(i) {
  cand <- which(res$CSDNAME == v2$nearest_reserve_name[i])
  stopifnot(length(cand) >= 1)
  same_cwb <- cand[sapply(cand, function(j) identical(as.numeric(res$CWB[j]), as.numeric(v2$nearest_reserve_cwb[i])))]
  if (length(same_cwb)) cand <- same_cwb
  cand[which.min(abs(D[i, cand] - v2$dist_nearest_reserve_km[i]))]
})
gap <- D[cbind(seq_len(nrow(v2)), near_idx)] - v2$dist_nearest_reserve_km
cwb_ok <- mapply(identical, as.numeric(res$CWB[near_idx]), as.numeric(v2$nearest_reserve_cwb))
cat("\nv2 nearest reserve matched to a CSD in every riding:", length(near_idx) == nrow(v2),
    "| ridings whose name had >1 candidate CSD:", sum(sapply(v2$nearest_reserve_name, function(n) sum(res$CSDNAME == n)) > 1),
    "| CWB agrees with v2:", sum(cwb_ok), "of", nrow(v2), "\n")
cat("Rebuilt minus v2 distance to that reserve (km): median", round(median(abs(gap)), 3), "p90",
    round(quantile(abs(gap), .9), 2), "max", round(max(abs(gap)), 1), "\n")
stopifnot(all(cwb_ok))
cat("Ridings with |rebuilt - v2| > 10 km to the same reserve:\n")
print(data.frame(FEDUID = v2$FEDUID, riding = v2$FEDNAME.x, reserve = v2$nearest_reserve_name, v2_km = round(v2$dist_nearest_reserve_km, 1),
                 rebuilt_km = round(D[cbind(seq_len(nrow(v2)), near_idx)], 1))[abs(gap) > 10, ], row.names = FALSE)

# ---------------------------------------------------------------------------------------------------------
# 2. CMA / CA polygons (NRCan mirror of StatCan's 2016 file; download already made by 08).
cma_url <- "https://ftp.maps.canada.ca/pub/statcan_statcan/Census_Recensement/census_metropolitan_area/census_metropolitan_area_en.gdb.zip"
cma_gdb <- "data/dl_commerce/cma/census_metropolitan_area_en.gdb"
if (!dir.exists(cma_gdb)) {
  dir.create("data/dl_commerce", showWarnings = FALSE, recursive = TRUE)
  download.file(cma_url, "data/dl_commerce/census_metropolitan_area_en.gdb.zip", mode = "wb")
  unzip("data/dl_commerce/census_metropolitan_area_en.gdb.zip", exdir = "data/dl_commerce/cma")
}
cmaca <- st_read(cma_gdb, quiet = TRUE) %>% st_transform(3347) %>% st_make_valid()
cma21_extra <- c(promoted = c("320", "447", "830", "925", "930", "938"),  # Fredericton, Drummondville, Red Deer, Kamloops, Chilliwack, Nanaimo
                 absorbed = c("507", "509", "557"))                        # Arnprior, Carleton Place (Ottawa-Gatineau), Leamington (Windsor)
stopifnot(all(cma21_extra %in% cmaca$CMAUID), all(cmaca$CMATYPE[cmaca$CMAUID %in% cma21_extra] %in% c("K", "D")))
polys <- list(cma21 = cmaca %>% filter(CMATYPE == "B" | CMAUID %in% cma21_extra),   # main: 2021 CMA list, 2016 polygons
              cma16 = cmaca %>% filter(CMATYPE == "B"),                             # check: 2016 CMA list
              cmaca = cmaca)                                                        # robustness: any CMA or CA (2016)
cat("\nPolygons: CMA 2021 list", n_distinct(polys$cma21$CMANAME), "rows | CMA 2016", nrow(polys$cma16),
    "rows (Ottawa-Gatineau = 2) | CMA or CA", nrow(polys$cmaca), "\n")
near_poly <- function(pts, pl) {   # km to nearest polygon (0 if inside) and its name
  M <- matrix(as.numeric(st_distance(pts, pl)), nrow(pts)) / 1000
  data.frame(km = apply(M, 1, min), name = pl$CMANAME[apply(M, 1, which.min)])
}
# Distances for each reserve that is someone's nearest, and for each riding centroid (M3).
ur  <- sort(unique(near_idx))
rk  <- lapply(polys, function(pl) near_poly(rc[ur, ], pl))
fk  <- lapply(polys, function(pl) near_poly(fc, pl))
riding <- data.frame(feduid = fc$FEDUID, near_csd = res$CSDUID[near_idx], near_name = res$CSDNAME[near_idx],
                     near_cwb = res$CWB[near_idx], log_dist_res = v2$log_dist_nearest_km,
                     res_cma_km = rk$cma21$km[match(near_idx, ur)], res_cma_name = rk$cma21$name[match(near_idx, ur)],
                     res_cma16_km = rk$cma16$km[match(near_idx, ur)], res_cmaca_km = rk$cmaca$km[match(near_idx, ur)],
                     res_cmaca_name = rk$cmaca$name[match(near_idx, ur)],
                     own_cma_km = fk$cma21$km, own_cmaca_km = fk$cmaca$km) %>%
  mutate(log_res_cma = log(res_cma_km + 1), log_res_cma16 = log(res_cma16_km + 1), log_res_cmaca = log(res_cmaca_km + 1),
         log_own_cma = log(own_cma_km + 1), log_own_cmaca = log(own_cmaca_km + 1))

# ---------------------------------------------------------------------------------------------------------
# 3. Montreal CMA at riding level, verbatim from 08 (area share > .5 inside CMA 462, 2016 polygon).
mtl <- cmaca %>% filter(CMAUID == "462") %>% st_union() %>% st_sf(geometry = .)
fq  <- fed %>% filter(FEDUID %/% 1000 == 24)
ov  <- suppressWarnings(st_intersection(fq, mtl))
share <- setNames(rep(0, nrow(fq)), fq$FEDUID)
share[as.character(ov$FEDUID)] <- as.numeric(st_area(ov)) / as.numeric(st_area(fq))[match(ov$FEDUID, fq$FEDUID)]
mtl_feds <- as.numeric(names(share)[share > .5])
stopifnot(length(mtl_feds) == 34)   # as in 08

# ---------------------------------------------------------------------------------------------------------
# 4. Respondents. Items coded as in scratch/09; controls as in scratch/06.
ad <- readRDS("data-clean/analysis_dataset.rds")
d <- ad %>% transmute(
  favors  = { x <- zap_labels(pes21_ab_favors);  x[x == 6] <- NA; (x - 1) / 4 },
  deserve = { x <- zap_labels(pes21_ab_deserve); x[x == 6] <- NA; ((6 - x) - 1) / 4 },
  colon   = { x <- zap_labels(pes21_ab_col);     x[x == 6] <- NA; ((6 - x) - 1) / 4 },
  discrim = { x <- zap_labels(cps21_groupdiscrim_1); x[x == 6] <- NA; (x - 1) / 4 },
  age = as.numeric(cps21_age),
  female = ifelse(zap_labels(cps21_genderid) == 2, 1, ifelse(zap_labels(cps21_genderid) == 1, 0, NA)),
  educ = ifelse(zap_labels(cps21_education) == 12, NA, zap_labels(cps21_education)),
  born_canada = ifelse(zap_labels(cps21_bornin_canada) == 1, 1, ifelse(zap_labels(cps21_bornin_canada) == 2, 0, NA)),
  urban = ifelse(zap_labels(pes21_rural_urban) %in% 1:5, zap_labels(pes21_rural_urban), NA),
  urban_binary = ifelse(urban %in% 4:5, 1, ifelse(urban %in% 1:3, 0, NA)),
  province = zap_labels(cps21_province), feduid = as.numeric(feduid),
  is_indigenous = zap_labels(cps21_vismin_4) == 1) %>%
  mutate(scale3 = (favors + deserve + colon) / 3,                 # NA unless all 3 answered
         scale4 = (favors + deserve + colon + discrim) / 4) %>%   # NA unless all 4 answered
  filter(!is_indigenous %in% TRUE) %>% left_join(riding, by = "feduid") %>%
  mutate(montreal = as.numeric(feduid %in% mtl_feds))
# Respondents with no riding in v2 (xx999 = riding unknown, 60001-62001 = territories) get no distance and drop out
# of every model, as in scratch/06.
stopifnot(all(is.na(d$log_res_cma) == !(d$feduid %in% v2$FEDUID)))
cat("\nRespondents without a v2 riding (xx999 or territories), dropped as in 06:", sum(is.na(d$log_res_cma)), "\n")

# ---------------------------------------------------------------------------------------------------------
# 5. Univariate look at the key variable (respondents in the 3-item sample of M1-M4).
ctrl_vars <- c("age", "female", "educ", "born_canada", "province", "feduid", "urban_binary")
u <- d %>% filter(if_all(all_of(c("scale3", ctrl_vars, "log_res_cma", "log_dist_res")), ~ !is.na(.)))
cat("\n=== Key variable, respondents in the 3-item sample (N =", nrow(u), ") ===\n")
cat("Nearest reserve inside a CMA (2021 list):", sum(u$res_cma_km == 0), sprintf("(%.1f%%)", 100 * mean(u$res_cma_km == 0)),
    "| urban respondents:", sum(u$res_cma_km == 0 & u$urban_binary == 1), "of", sum(u$urban_binary == 1),
    "| rural:", sum(u$res_cma_km == 0 & u$urban_binary == 0), "of", sum(u$urban_binary == 0), "\n")
cat("... inside a CMA or CA:", sum(u$res_cmaca_km == 0), sprintf("(%.1f%%)", 100 * mean(u$res_cmaca_km == 0)), "\n")
cat("... inside a CMA, 2016 list:", sum(u$res_cma16_km == 0), "\n")
cat("Reserve-to-CMA km, quantiles (0, 10, 25, 50, 75, 90, 100%):\n")
print(round(quantile(u$res_cma_km, c(0, .1, .25, .5, .75, .9, 1)), 1))
cat("log(km + 1): mean", round(mean(u$log_res_cma), 2), "sd", round(sd(u$log_res_cma), 2), "\n")
cat("Distribution of km (respondents): ")
print(table(cut(u$res_cma_km, c(-Inf, 0, 10, 25, 50, 100, 200, Inf), labels = c("0", "0-10", "10-25", "25-50", "50-100", "100-200", ">200"))))
cat("Distinct nearest reserves:", n_distinct(u$near_csd), "(in", n_distinct(u$feduid), "ridings)\n")
cat("Top 15 nearest reserves by respondents:\n")
top <- u %>% group_by(near_name, near_cwb, res_cma_km = round(res_cma_km, 1), res_cma_name) %>%
  summarise(n = n(), ridings = n_distinct(feduid), urban_share = round(mean(urban_binary), 2), .groups = "drop") %>%
  arrange(desc(n))
print(as.data.frame(head(top, 15)), row.names = FALSE)
cat("Correlations across respondents (log distances: reserve-to-CMA, me-to-reserve, me-to-CMA, urban_binary):\n")
print(round(cor(u[, c("log_res_cma", "log_dist_res", "log_own_cma", "urban_binary")]), 2))
cat("Respondents whose key changes between the 2021 and 2016 CMA lists:", sum(abs(u$res_cma_km - u$res_cma16_km) > .001), "\n")

# ---------------------------------------------------------------------------------------------------------
# 6. Models. Within each outcome x sample, one complete-case frame over every variable of M1-M4 (and M3's own
#    distance), so N is the same across models.
ctrl <- "age + female + educ + born_canada + factor(province)"
slope <- function(m, V, a, b) {   # urban slope = coef a + coef b, with clustered SE
  stopifnot(all(c(a, b) %in% colnames(V)))
  g <- setNames(rep(0, ncol(V)), colnames(V)); g[c(a, b)] <- 1
  est <- sum(g * coef(m)[colnames(V)]); se <- sqrt(drop(t(g) %*% V %*% g))
  c(est = est, se = se, p = 2 * pnorm(-abs(est / se)))
}
dvs <- c("scale3", "scale4", "favors", "deserve")
keys <- list(cma = c(key = "log_res_cma", own = "log_own_cma"), cmaca = c(key = "log_res_cmaca", own = "log_own_cmaca"),
             cma16 = c(key = "log_res_cma16", own = "log_own_cma"))
out <- list()
for (kn in names(keys)) for (smp in c("all", "no_montreal")) for (dv in dvs) {
  k <- keys[[kn]][["key"]]; o <- keys[[kn]][["own"]]
  dd <- d %>% filter(if_all(all_of(c(dv, ctrl_vars, k, "log_dist_res", o)), ~ !is.na(.)))
  if (smp == "no_montreal") dd <- dd %>% filter(montreal == 0)
  rhs <- list(M1 = k, M2 = paste(k, "+ log_dist_res + urban_binary"), M3 = paste(k, "+ log_dist_res + urban_binary +", o),
              M4 = paste(k, "* urban_binary + log_dist_res"))
  if (smp == "no_montreal") rhs$M4 <- NULL
  for (mn in names(rhs)) {
    m <- lm(as.formula(paste(dv, "~", rhs[[mn]], "+", ctrl)), data = dd)
    V <- vcovCL(m, cluster = ~ feduid); ct <- coeftest(m, vcov = V)
    row <- data.frame(key = kn, sample = smp, dv = dv, model = mn, N = nobs(m), ridings = n_distinct(dd$feduid),
                      b = ct[k, 1], se = ct[k, 2], p = ct[k, 4])
    if (mn %in% c("M2", "M3")) row <- cbind(row, b_dist_res = ct["log_dist_res", 1], p_dist_res = ct["log_dist_res", 4],
                                            b_urban = ct["urban_binary", 1], p_urban = ct["urban_binary", 4])
    if (mn == "M3") row <- cbind(row, b_own = ct[o, 1], se_own = ct[o, 2], p_own = ct[o, 4])
    if (mn == "M4") {
      xi <- intersect(c(paste0(k, ":urban_binary"), paste0("urban_binary:", k)), colnames(V))
      us <- slope(m, V, k, xi)
      row <- cbind(row, int_b = ct[xi, 1], int_se = ct[xi, 2], int_p = ct[xi, 4],
                   urban_slope = us[["est"]], urban_se = us[["se"]], urban_p = us[["p"]])
    }
    out[[length(out) + 1]] <- row
  }
}
out <- bind_rows(out); rownames(out) <- NULL
stopifnot(all(tapply(out$N, paste(out$key, out$sample, out$dv), function(n) length(unique(n)) == 1)))
cat("\n=== All models (coefficient of the key variable; M4: b = rural slope) ===\n")
print(out %>% mutate(across(where(is.numeric) & !c(N, ridings), ~ signif(., 3))), width = 250)

fmt <- function(b, se, p) sprintf("%.4f (%.4f)%s p=%.3f", b, se, ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .1, "+", ""))), p)
for (kn in names(keys)) {
  cat("\n=== Key variable coefficient, key =", kn, "| ** p<.01 * p<.05 + p<.1 ===\n")
  tab <- out %>% filter(key == kn) %>% mutate(cell = fmt(b, se, p), col = paste(model, ifelse(sample == "all", "", "noMTL"), sep = "")) %>%
    select(dv, sample, N, col, cell) %>% group_by(dv) %>% mutate(N = paste(unique(N), collapse = "/")) %>% ungroup() %>%
    select(-sample) %>% tidyr::pivot_wider(names_from = col, values_from = cell)
  print(as.data.frame(tab), row.names = FALSE, right = FALSE)
  cat("M4 urban slope (key + key:urban) and interaction:\n")
  print(out %>% filter(key == kn, model == "M4") %>%
          transmute(dv, N, rural = fmt(b, se, p), urban = fmt(urban_slope, urban_se, urban_p), interaction = fmt(int_b, int_se, int_p)),
        row.names = FALSE, right = FALSE)
  cat("M3 own log distance to nearest CMA:\n")
  print(out %>% filter(key == kn, model == "M3") %>% transmute(dv, sample, own = fmt(b_own, se_own, p_own)), row.names = FALSE, right = FALSE)
}
