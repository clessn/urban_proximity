# Bounding test for reserves with no CWB score (his request, 2026-12-02, after scratch/06).
# Scenarios: A = incompletely enumerated reserves count as top-quartile (Q4, his hunch);
#            B = they count as bottom-quartile (Q1).
# Model specification: identical to scratch/06 (= script 04): OLS, controls age + female + educ + born_canada,
# province FE, SE clustered by feduid, non-Indigenous respondents. Only the distance variables change.
# Outcomes: the four scales + ab_favors_neg and ab_deserve_neg on their own (script 04 recoding).
# Read-only on data-clean/. Downloads the riding boundaries into data/dl_fed/ (gitignored).
.libPaths(c('/home/ral/R/library', .libPaths()))
suppressMessages({library(dplyr); library(haven); library(sandwich); library(lmtest); library(sf)})
sf_use_s2(FALSE)
setwd("/home/ral/Projects/urban_proximity")

# ---------------------------------------------------------------------------------------------------------
# 0. Geometry. Reserves: data-clean/reserves_expanded.rds (the 1,021 communities 02d used for v2).
#    Ridings: not saved in data-clean/, and StatCan's lfed000b21a_e (used by 02d) sits behind a browser
#    check that refuses scripted downloads. So: Elections Canada's 2013 representation-order FED file
#    (same 338 ridings, used for the 2021 election), from NRCan's open-data server.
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
  filter(FEDUID < 60000)                                   # provinces only, as in 02d
fc  <- suppressWarnings(st_centroid(fed))                  # 02d method: plain centroid of the riding polygon
res <- readRDS("data-clean/reserves_expanded.rds") %>% st_transform(3347)
rc  <- suppressWarnings(st_centroid(res))
D   <- matrix(as.numeric(st_distance(fc, rc)), nrow(fc)) / 1000   # km, ridings x reserves
v2  <- read.csv("data-clean/proximity_fed_v2.csv")
stopifnot(setequal(fc$FEDUID, v2$FEDUID))
v2  <- v2[match(fc$FEDUID, v2$FEDUID), ]

# Quartile cut-offs exactly as 02d: over all scored communities in reserves_expanded. Kept fixed in A and B.
q4_cut <- quantile(res$CWB, .75, na.rm = TRUE); q1_cut <- quantile(res$CWB, .25, na.rm = TRUE)
i4 <- which(!is.na(res$CWB) & res$CWB >= q4_cut); i1 <- which(!is.na(res$CWB) & res$CWB <= q1_cut)

# ---------------------------------------------------------------------------------------------------------
# 1. Baseline check: rebuild v2's three distances from the saved reserves + EC ridings.
rb <- data.frame(FEDUID = fc$FEDUID, near = apply(D, 1, min), d4 = apply(D[, i4], 1, min), d1 = apply(D[, i1], 1, min),
                 near_name = res$CSDNAME[apply(D, 1, which.min)])
chk <- function(a, b) c(cor = cor(a, b), med_absdiff = median(abs(a - b)), p90 = unname(quantile(abs(a - b), .9)),
                        max = max(abs(a - b)), share_within_1km = mean(abs(a - b) < 1))
baseline_check <- rbind(nearest = chk(rb$near, v2$dist_nearest_reserve_km), q4 = chk(rb$d4, v2$dist_nearest_cwb_Q4_km),
                        q1 = chk(rb$d1, v2$dist_nearest_cwb_Q1_km))
cat("Q4 cut-off (>=):", q4_cut, " Q1 cut-off (<=):", q1_cut, " | scored:", sum(!is.na(res$CWB)), "of", nrow(res), "\n")
cat("Baseline check, rebuilt vs v2 (km):\n"); print(round(baseline_check, 3))
cat("Same nearest reserve as v2:", round(mean(rb$near_name == v2$nearest_reserve_name), 3), "\n")

# ---------------------------------------------------------------------------------------------------------
# 2. Treated set: no CWB score in v2 AND no census population in either the 2016 or 2021 CWB file.
#    (The other 383 unscored communities have a census population, all below 65: left as they are.)
#    Evidence that each is an inhabited community: 2006/2011 CWB-file populations, plus the repo note in 02d.
c06 <- read.csv("data/cwb/CWB_2006.csv", fileEncoding = "latin1", check.names = FALSE)[, c(1, 3)]
c11 <- read.csv("data/cwb/CWB_2011.csv", fileEncoding = "latin1", check.names = FALSE)[, c(1, 3)]
names(c06) <- c("CSDUID", "pop2006"); names(c11) <- c("CSDUID", "pop2011")
c06$CSDUID <- as.character(c06$CSDUID); c11$CSDUID <- as.character(c11$CSDUID)
rcwb <- readRDS("data-clean/reserves_cwb.rds") %>% st_drop_geometry() %>% mutate(CSDUID = as.character(CSDUID)) %>%
  select(CSDUID, pop_2021, cma_name)
tr_idx <- which(is.na(res$CWB) & is.na(res$Pop))
fed_of <- st_join(rc[tr_idx, "CSDUID"], fed["FEDUID"], join = st_within) %>% st_drop_geometry()
fed_names <- st_read(fed_shp, quiet = TRUE) %>% st_drop_geometry() %>% distinct(FEDUID = as.numeric(FEDNUM), ENNAME)
treated <- st_drop_geometry(res[tr_idx, ]) %>% select(CSDUID, CSDNAME, CSDTYPE, PRUID, LANDAREA) %>%
  left_join(c06, by = "CSDUID") %>% left_join(c11, by = "CSDUID") %>% left_join(rcwb, by = "CSDUID") %>%
  left_join(fed_of, by = "CSDUID") %>% left_join(fed_names, by = "FEDUID") %>% rename(riding = ENNAME)
# Strict subset: an inhabited community on evidence in this folder = a CWB-file population above 65 in 2006 or 2011,
# or named as a populated community in the repo note of R/02d (Kahnawake, Kanesatake). The rest stay as candidates.
treated$evidence <- ifelse(coalesce(treated$pop2006, 0) > 65 | coalesce(treated$pop2011, 0) > 65, "pop 2006/2011 > 65",
                    ifelse(treated$CSDNAME %in% c("Kahnawake", "Kanesatake"), "named in R/02d note", "none in folder"))
cat("\nTreated reserves (no score, no 2016/2021 census population):", nrow(treated), "\n")
print(treated %>% select(-CSDUID), row.names = FALSE)

# ---------------------------------------------------------------------------------------------------------
# 3. Scenario distances. A only ADDS reserves to Q4 and B only ADDS reserves to Q1, with the cut-offs fixed,
#    so: d_q4(A) = min(v2 d_q4, distance to nearest treated reserve); Q1 unchanged (mirror for B).
#    The baseline is then exactly v2; EC geometry enters only where a treated reserve becomes the nearest.
tr_strict <- tr_idx[treated$evidence != "none in folder"]
d_trs <- apply(D[, tr_strict, drop = FALSE], 1, min)
d_tr  <- apply(D[, tr_idx, drop = FALSE], 1, min)
who_tr <- res$CSDNAME[tr_idx][apply(D[, tr_idx, drop = FALSE], 1, which.min)]
scen <- list(
  v2 = v2 %>% transmute(FEDUID, log_dist_cwb_q4_km, log_dist_cwb_q1_km),
  A  = v2 %>% transmute(FEDUID, log_dist_cwb_q4_km = log(pmin(dist_nearest_cwb_Q4_km, d_tr) + 1), log_dist_cwb_q1_km),
  B  = v2 %>% transmute(FEDUID, log_dist_cwb_q4_km, log_dist_cwb_q1_km = log(pmin(dist_nearest_cwb_Q1_km, d_tr) + 1)),
  A_strict = v2 %>% transmute(FEDUID, log_dist_cwb_q4_km = log(pmin(dist_nearest_cwb_Q4_km, d_trs) + 1), log_dist_cwb_q1_km),
  B_strict = v2 %>% transmute(FEDUID, log_dist_cwb_q4_km, log_dist_cwb_q1_km = log(pmin(dist_nearest_cwb_Q1_km, d_trs) + 1)))
chg_A <- which(d_tr < v2$dist_nearest_cwb_Q4_km); chg_B <- which(d_tr < v2$dist_nearest_cwb_Q1_km)
near4 <- res$CSDNAME[i4][apply(D[, i4], 1, which.min)]   # v2's nearest Q4 (rebuilt geometry), for the record
changed <- function(ix, col) data.frame(FEDUID = v2$FEDUID[ix], riding = v2$FEDNAME.x[ix], v2_km = round(v2[[col]][ix], 1),
  v2_nearest_q4 = near4[ix],
  new_km = round(d_tr[ix], 1), new_nearest = who_tr[ix],
  rebuild_gap_near_km = round(abs(rb$near[ix] - v2$dist_nearest_reserve_km[ix]), 2))
cat("\nRidings whose nearest Q4 changes under A:", length(chg_A), "\n"); print(changed(chg_A, "dist_nearest_cwb_Q4_km"), row.names = FALSE)
cat("\nRidings whose nearest Q1 changes under B:", length(chg_B), "\n"); print(changed(chg_B, "dist_nearest_cwb_Q1_km"), row.names = FALSE)
gap <- abs(rb$near - v2$dist_nearest_reserve_km)
cat("\nRebuild gap (|rebuilt - v2| nearest-reserve km) in changed ridings: A max", round(max(gap[chg_A]), 2),
    "(Quebec max", round(max(gap[chg_A][v2$PRUID.x[chg_A] == 24]), 2), ") | B median", round(median(gap[chg_B]), 2),
    "p90", round(quantile(gap[chg_B], .9), 2), "max", round(max(gap[chg_B]), 2), "\n")
cat("A: changed ridings by new nearest Q4:"); print(table(who_tr[chg_A]))
cat("B: changed ridings by new nearest Q1:"); print(table(who_tr[chg_B]))
qa <- chg_A[who_tr[chg_A] %in% c("Kahnawake", "Kanesatake")]
cat("A, ridings whose new nearest Q4 is Kahnawake/Kanesatake: v2 km", round(range(v2$dist_nearest_cwb_Q4_km[qa]), 1),
    "-> new km", round(range(d_tr[qa]), 1), "\n")
cat("\nTreated reserves that become anyone's nearest: A:", paste(sort(unique(who_tr[chg_A])), collapse = ", "),
    "| B:", paste(sort(unique(who_tr[chg_B])), collapse = ", "), "\n")

# ---------------------------------------------------------------------------------------------------------
# 4. Data: script 04 / scratch 06 construction, verbatim.
ad <- readRDS("data-clean/analysis_dataset.rds")
build <- function(prox) {
  prox <- prox %>% rename(feduid = FEDUID) %>% mutate(feduid = as.numeric(feduid))
  ad %>% transmute(
    therm_neg        = { raw <- zap_labels(cps21_groups_therm_4); raw[raw == -99] <- NA; (100 - raw) / 100 },
    groupdiscrim_neg = { x <- zap_labels(cps21_groupdiscrim_1); x[x == 6] <- NA; (x - 1) / 4 },
    ab_col_neg       = { x <- zap_labels(pes21_ab_col);     x[x == 6] <- NA; ((6 - x) - 1) / 4 },
    ab_deserve_neg   = { x <- zap_labels(pes21_ab_deserve); x[x == 6] <- NA; ((6 - x) - 1) / 4 },
    ab_favors_neg    = { x <- zap_labels(pes21_ab_favors);  x[x == 6] <- NA; (x - 1) / 4 },
    age = as.numeric(cps21_age),
    female = ifelse(zap_labels(cps21_genderid) == 2, 1, ifelse(zap_labels(cps21_genderid) == 1, 0, NA)),
    educ = ifelse(zap_labels(cps21_education) == 12, NA, zap_labels(cps21_education)),
    born_canada = ifelse(zap_labels(cps21_bornin_canada) == 1, 1, ifelse(zap_labels(cps21_bornin_canada) == 2, 0, NA)),
    urban = ifelse(zap_labels(pes21_rural_urban) %in% 1:5, zap_labels(pes21_rural_urban), NA),
    urban_binary = ifelse(urban %in% 4:5, 1, ifelse(urban %in% 1:3, 0, NA)),
    province = zap_labels(cps21_province), feduid = as.numeric(feduid),
    is_indigenous = zap_labels(cps21_vismin_4) == 1,
    dv_affect = therm_neg,
    dv_discrim = rowMeans(cbind(groupdiscrim_neg, ab_deserve_neg, ab_col_neg), na.rm = TRUE),
    dv_resentment = rowMeans(cbind(ab_favors_neg, ab_deserve_neg, ab_col_neg), na.rm = TRUE),
    dv_perception = rowMeans(cbind(therm_neg, groupdiscrim_neg, ab_favors_neg, ab_deserve_neg, ab_col_neg), na.rm = TRUE)) %>%
    mutate(across(starts_with("dv_"), ~ ifelse(is.nan(.), NA, .))) %>%
    filter(!is_indigenous) %>% left_join(prox, by = "feduid")
}
d0 <- build(scen$v2)
n_resp <- function(ix) sum(d0$feduid %in% v2$FEDUID[ix] & d0$urban_binary %in% 1)
cat("\nUrban respondents in changed ridings: A:", n_resp(chg_A), " B:", n_resp(chg_B), "of", sum(d0$urban_binary %in% 1), "\n")
cat("  of which in Quebec ridings: A:", n_resp(chg_A[v2$PRUID.x[chg_A] == 24]), " B:", n_resp(chg_B[v2$PRUID.x[chg_B] == 24]), "\n")
cat("Changed ridings by province: A:"); print(table(v2$PRUID.x[chg_A])); cat("B:"); print(table(v2$PRUID.x[chg_B]))

# ---------------------------------------------------------------------------------------------------------
# 5. Models: scratch/06 loop, verbatim, over v2 / A / B and six outcomes.
ctrl <- "age + female + educ + born_canada"
slope <- function(m, V, a, b) {   # urban slope = coef a + coef b, with clustered SE
  stopifnot(all(c(a, b) %in% colnames(V)))
  g <- setNames(rep(0, ncol(V)), colnames(V)); g[c(a, b)] <- 1
  est <- sum(g * coef(m)[colnames(V)]); se <- sqrt(drop(t(g) %*% V %*% g))
  c(est = est, se = se, p = 2 * pnorm(-abs(est / se)))
}
dvs <- c("dv_affect", "dv_discrim", "dv_resentment", "dv_perception", "ab_favors_neg", "ab_deserve_neg")
out <- list()
for (sc in names(scen)) {
  d <- build(scen[[sc]])
  for (dv in dvs) {
    for (spec in c("q4", "q1", "joint")) {
      rhs <- switch(spec, q4 = "log_dist_cwb_q4_km * urban_binary", q1 = "log_dist_cwb_q1_km * urban_binary",
                    joint = "log_dist_cwb_q4_km * urban_binary + log_dist_cwb_q1_km * urban_binary")
      m <- lm(as.formula(paste(dv, "~", rhs, "+", ctrl, "+ factor(province)")), data = d)
      V <- vcovCL(m, cluster = ~ feduid)
      for (q in intersect(c("q4", "q1"), if (spec == "joint") c("q4", "q1") else spec)) {
        x <- paste0("log_dist_cwb_", q, "_km"); ct <- coeftest(m, vcov = V)
        xi <- intersect(c(paste0(x, ":urban_binary"), paste0("urban_binary:", x)), colnames(V))
        u <- slope(m, V, x, xi)
        out[[length(out) + 1]] <- data.frame(scenario = sc, dv = dv, spec = spec, reserve = q, N = nobs(m),
          rural_b = ct[x, 1], rural_p = ct[x, 4], int_b = ct[xi, 1], int_p = ct[xi, 4],
          urban_slope = u[["est"]], urban_se = u[["se"]], urban_p = u[["p"]])
      }
    }
  }
}
out <- bind_rows(out); rownames(out) <- NULL
# Same respondents in every scenario (distances never go missing): any drift would be a bug.
stopifnot(all(tapply(out$N, paste(out$dv, out$spec), function(n) length(unique(n)) == 1)))
print(out %>% mutate(across(where(is.numeric), ~ signif(., 3))), width = 220)

# Compact table for the note: urban slope (SE) [p], separate models (q4, q1) and joint model.
fmt <- function(b, se, p) sprintf("%.4f (%.4f)%s", b, se, ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .1, "+", ""))))
tab <- out %>% mutate(cell = fmt(urban_slope, urban_se, urban_p), model = ifelse(spec == "joint", "joint", "alone"),
                      col = paste(reserve, model, sep = "_")) %>%
  select(dv, scenario, N, col, cell) %>% tidyr::pivot_wider(names_from = col, values_from = cell) %>%
  mutate(dv = factor(dv, dvs), scenario = factor(scenario, names(scen))) %>% arrange(dv, scenario)
cat("\nUrban slope of log distance, clustered SE. ** p<.01 * p<.05 + p<.1\n")
print(as.data.frame(tab), row.names = FALSE, right = FALSE)
