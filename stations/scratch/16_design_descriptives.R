# Station 4a (2026-12-12): descriptive facts the design decisions need. DESCRIPTIVE ONLY:
# no model has the outcome on distance or on any predictor. Read-only on data-clean/ and data/.
# Sample, item missingness, thermometer overlap, weights, distance distributions, the Q4-Q1 correlation,
# 50 km counts, Montreal-CMA counts, the unscored-reserve scenarios (A, B) and how many distinct reserves
# serve as "nearest" (possible clusters). Geometry as in scratch/07 (ridings, reserves) and scratch/08 (Montreal).
.libPaths(c('/home/ral/R/library', .libPaths()))
suppressMessages({library(dplyr); library(haven); library(sf)})
sf_use_s2(FALSE)
setwd("/home/ral/Projects/urban_proximity")
hr <- function(x) cat("\n==========", x, "==========\n")

# ---- 1. Respondents and items --------------------------------------------------------------------------
ad <- readRDS("data-clean/analysis_dataset.rds")
d <- ad %>% transmute(
  favors  = { x <- zap_labels(pes21_ab_favors);  x[x == 6] <- NA; (x - 1) / 4 },
  deserve = { x <- zap_labels(pes21_ab_deserve); x[x == 6] <- NA; ((6 - x) - 1) / 4 },
  colon   = { x <- zap_labels(pes21_ab_col);     x[x == 6] <- NA; ((6 - x) - 1) / 4 },
  therm_raw = { r <- zap_labels(cps21_groups_therm_4); r[r < 0 | r > 100] <- NA; r },
  therm_cold = (100 - therm_raw) / 100,
  age = as.numeric(cps21_age),
  female = ifelse(zap_labels(cps21_genderid) == 2, 1, ifelse(zap_labels(cps21_genderid) == 1, 0, NA)),
  educ = ifelse(zap_labels(cps21_education) == 12, NA, zap_labels(cps21_education)),
  born_canada = ifelse(zap_labels(cps21_bornin_canada) == 1, 1, ifelse(zap_labels(cps21_bornin_canada) == 2, 0, NA)),
  urban5 = ifelse(zap_labels(pes21_rural_urban) %in% 1:5, zap_labels(pes21_rural_urban), NA),
  urban = ifelse(urban5 %in% 4:5, 1, ifelse(urban5 %in% 1:3, 0, NA)),
  province = zap_labels(cps21_province), feduid = as.numeric(feduid),
  w_pes = pes21_weight_general_all, w_cps = cps21_weight_general_all,
  indig = zap_labels(cps21_vismin_4) == 1) %>% filter(!indig %in% TRUE)
d$n_items <- rowSums(!is.na(d[, c("favors", "deserve", "colon")]))
d$priv3  <- ifelse(d$n_items == 3, rowMeans(d[, c("favors", "deserve", "colon")]), NA)      # stamped rule
d$privNR <- ifelse(d$n_items >= 1, rowMeans(d[, c("favors", "deserve", "colon")], na.rm = TRUE), NA)  # R/04 rule
d$therm_raw_lab <- zap_labels(ad$cps21_groups_therm_4)[!(zap_labels(ad$cps21_vismin_4) == 1) %in% TRUE]

hr("1. Sample")
cat("Non-Indigenous respondents (CPS):", nrow(d), "\n")
cat("Answered at least one privilege item (PES):", sum(d$n_items >= 1), "\n")
cat("Items answered, among those:"); print(table(d$n_items[d$n_items >= 1]))
cat("Missing ('don't know' or skipped) per item, among PES item-answerers:\n")
print(sapply(d[d$n_items >= 1, c("favors", "deserve", "colon")], function(x) sum(is.na(x))))
cat("N scale, stamped rule (all 3 items):", sum(!is.na(d$priv3)), "| na.rm rule (>= 1 item):", sum(!is.na(d$privNR)),
    "| >= 2 items:", sum(d$n_items >= 2), "\n")
cat("Thermometer raw codes outside 0-100 (all non-Indigenous):"); print(table(d$therm_raw_lab[d$therm_raw_lab < 0 | d$therm_raw_lab > 100], useNA = "no"))
s3 <- d %>% filter(!is.na(priv3))
cat("Scale sample with thermometer too:", sum(!is.na(s3$therm_cold)), "of", nrow(s3), "\n")
cat("Scale sample with riding (feduid):", sum(!is.na(s3$feduid)), "\n")
cc <- function(df, v) sum(complete.cases(df[, v]))
ctl <- c("age", "female", "educ", "born_canada")
cat("Scale sample complete on controls (age, female, educ, born_canada):", cc(s3, c("priv3", ctl)), "\n")
cat("  missing per control:"); print(sapply(s3[, ctl], function(x) sum(is.na(x))))
cat("  + urban/rural item:", cc(s3, c("priv3", ctl, "urban")), "| urban = 1:", sum(s3$urban %in% 1), " rural/town = 0:", sum(s3$urban %in% 0), "\n")
cat("  + thermometer:", cc(s3, c("priv3", "therm_cold", ctl)), "\n")
cat("PES weight present in scale sample:", sum(!is.na(s3$w_pes)), "\n")
w <- s3$w_pes[!is.na(s3$w_pes)]
cat(sprintf("PES weight: min %.3f, p1 %.3f, median %.3f, p99 %.3f, max %.3f; Kish design effect 1 + CV^2 = %.2f (effective N %.0f)\n",
            min(w), quantile(w, .01), median(w), quantile(w, .99), max(w), 1 + (sd(w) / mean(w))^2, sum(w)^2 / sum(w^2)))

hr("1b. Outcome descriptives (no predictor)")
for (v in c("priv3", "privNR", "therm_cold")) {
  src <- if (v == "privNR") d else s3                      # privNR on everyone with >= 1 item; others on the scale sample
  x <- src[[v]]; ok <- !is.na(x) & !is.na(src$w_pes)
  wsd <- sqrt(sum(src$w_pes[ok] * (x[ok] - weighted.mean(x[ok], src$w_pes[ok]))^2) / sum(src$w_pes[ok]))
  cat(sprintf("%-10s n %5d  mean %.3f  SD %.3f  | weighted mean %.3f  weighted SD %.3f\n", v, sum(!is.na(x)),
              mean(x, na.rm = TRUE), sd(x, na.rm = TRUE), weighted.mean(x[ok], src$w_pes[ok]), wsd))
}
cat(sprintf("Respondents with 1-2 items (kept only by na.rm): mean %.3f vs complete cases %.3f\n",
            mean(d$privNR[d$n_items %in% 1:2]), mean(d$priv3, na.rm = TRUE)))
cat(sprintf("priv3 vs therm_cold correlation (same respondents): %.3f\n", cor(s3$priv3, s3$therm_cold, use = "complete.obs")))
# Between-riding share of variance (one-way ANOVA estimator of the ICC; no predictor in it).
icc <- function(y, g) {
  ok <- !is.na(y) & !is.na(g); y <- y[ok]; g <- factor(g[ok])
  a <- anova(lm(y ~ g)); k <- nlevels(g); n <- length(y); nj <- table(g)
  n0 <- (n - sum(nj^2) / n) / (k - 1)
  msb <- a$`Mean Sq`[1]; msw <- a$`Mean Sq`[2]
  c(icc = (msb - msw) / (msb - msw + n0 * msw), ridings = k, mean_per_riding = n / k, min = min(nj), max = max(nj))
}
cat("Between-riding share of variance (ICC, ANOVA estimator):\n")
print(round(rbind(priv3 = icc(s3$priv3, s3$feduid), therm_cold = icc(s3$therm_cold, s3$feduid)), 3))

# ---- 2. Geometry: ridings, reserves, nearest Q4/Q1 reserve, Montreal CMA --------------------------------
fed_shp <- "data/dl_fed/shp/FED_CA_2_2_ENG.shp"
fed <- st_read(fed_shp, quiet = TRUE) %>% st_transform(3347) %>% st_make_valid() %>%
  group_by(FEDUID = as.numeric(FEDNUM)) %>% summarise(geometry = st_union(geometry), .groups = "drop") %>%
  filter(FEDUID < 60000)
fc  <- suppressWarnings(st_centroid(fed))
res <- readRDS("data-clean/reserves_expanded.rds") %>% st_transform(3347)
rc  <- suppressWarnings(st_centroid(res))
D   <- matrix(as.numeric(st_distance(fc, rc)), nrow(fc)) / 1000
v2  <- read.csv("data-clean/proximity_fed_v2.csv")
v2  <- v2[match(fc$FEDUID, v2$FEDUID), ]
q4_cut <- quantile(res$CWB, .75, na.rm = TRUE); q1_cut <- quantile(res$CWB, .25, na.rm = TRUE)
i4 <- which(!is.na(res$CWB) & res$CWB >= q4_cut); i1 <- which(!is.na(res$CWB) & res$CWB <= q1_cut)
near4 <- res$CSDNAME[i4][apply(D[, i4], 1, which.min)]; near1 <- res$CSDNAME[i1][apply(D[, i1], 1, which.min)]
d4r <- apply(D[, i4], 1, min); d1r <- apply(D[, i1], 1, min)
tr_idx <- which(is.na(res$CWB) & is.na(res$Pop)); d_tr <- apply(D[, tr_idx, drop = FALSE], 1, min)
geo <- data.frame(feduid = fc$FEDUID, prov = fc$FEDUID %/% 1000,
                  km_near = v2$dist_nearest_reserve_km, km_q4 = v2$dist_nearest_cwb_Q4_km, km_q1 = v2$dist_nearest_cwb_Q1_km,
                  near4 = near4, near1 = near1,
                  rebuilt_ok4 = abs(d4r - v2$dist_nearest_cwb_Q4_km) < 5, rebuilt_ok1 = abs(d1r - v2$dist_nearest_cwb_Q1_km) < 5,
                  km_q4_A = pmin(v2$dist_nearest_cwb_Q4_km, d_tr), km_q1_B = pmin(v2$dist_nearest_cwb_Q1_km, d_tr))
cma_gdb <- "data/dl_commerce/cma/census_metropolitan_area_en.gdb"
mtl <- st_read(cma_gdb, quiet = TRUE) %>% filter(CMAUID == "462") %>% st_transform(3347) %>% st_make_valid() %>%
  st_union() %>% st_sf(geometry = .)
fq <- fed %>% filter(FEDUID %/% 1000 == 24); ov <- suppressWarnings(st_intersection(fq, mtl))
share <- setNames(rep(0, nrow(fq)), fq$FEDUID)
share[as.character(ov$FEDUID)] <- as.numeric(st_area(ov)) / as.numeric(st_area(fq))[match(ov$FEDUID, fq$FEDUID)]
geo$montreal <- as.numeric(geo$feduid %in% as.numeric(names(share)[share > .5]))
L <- function(km) log(km + 1)
geo <- geo %>% mutate(l_near = L(km_near), l_q4 = L(km_q4), l_q1 = L(km_q1), l_q4_A = L(km_q4_A), l_q1_B = L(km_q1_B))

r <- s3 %>% filter(!is.na(feduid)) %>% inner_join(geo, by = "feduid")
cat("\nScale respondents matched to a provincial riding:", nrow(r), "of", sum(!is.na(s3$feduid)), "\n")
um <- s3$feduid[!s3$feduid %in% geo$feduid]
cat("Unmatched feduid values (territories = 60001-62001):"); print(table(um))
cat("Matched sample complete on controls:", sum(complete.cases(r[, ctl])), "; + thermometer:", sum(complete.cases(r[, c(ctl, "therm_cold")])),
    "; + urban item:", sum(complete.cases(r[, c(ctl, "urban")])), "; Montreal excluded:", sum(complete.cases(r[r$montreal == 0, ctl])), "\n")

hr("2. Distance distributions (km)")
qs <- c(0, .1, .25, .5, .75, .9, 1)
tabq <- function(df) round(rbind(nearest = quantile(df$km_near, qs), Q4 = quantile(df$km_q4, qs), Q1 = quantile(df$km_q1, qs),
                                 Q4_scenA = quantile(df$km_q4_A, qs), Q1_scenB = quantile(df$km_q1_B, qs)), 1)
cat("Ridings (n =", nrow(geo), "), unweighted:\n"); print(tabq(geo))
cat("Scale respondents (n =", nrow(r), "):\n"); print(tabq(r))
cat("Rebuilt nearest-Q4/Q1 distance within 5 km of v2 (so the nearest-reserve names below are v2's):",
    mean(geo$rebuilt_ok4), mean(geo$rebuilt_ok1), "\n")

hr("3. Within 50 km")
w50 <- function(df, lab) cat(sprintf("%-22s Q4 <= 50: %4d (%.1f%%)  Q1 <= 50: %4d (%.1f%%)  both: %4d  Q4 <= 25: %4d  Q1 <= 25: %4d\n", lab,
  sum(df$km_q4 <= 50), 100 * mean(df$km_q4 <= 50), sum(df$km_q1 <= 50), 100 * mean(df$km_q1 <= 50),
  sum(df$km_q4 <= 50 & df$km_q1 <= 50), sum(df$km_q4 <= 25), sum(df$km_q1 <= 25)))
w50(geo, "Ridings"); w50(r, "Respondents"); w50(r %>% filter(urban %in% 1), "  urban (4-5)"); w50(r %>% filter(urban %in% 0), "  rural/town (1-3)")
w50(r %>% filter(montreal == 0), "  without Montreal CMA")
cat(sprintf("Weighted share of respondents within 50 km: Q4 %.1f%%, Q1 %.1f%%\n",
            100 * weighted.mean(r$km_q4 <= 50, r$w_pes, na.rm = TRUE), 100 * weighted.mean(r$km_q1 <= 50, r$w_pes, na.rm = TRUE)))
cat("Respondents within 50 km of a Q1 reserve, by province:"); print(table(r$province[r$km_q1 <= 50]))
cat("Ridings within 50 km of a Q1 reserve, by province code:"); print(table(geo$prov[geo$km_q1 <= 50]))
cat("Scenario B: respondents within 50 km of Q1:", sum(r$km_q1_B <= 50), "| Scenario A: within 50 km of Q4:", sum(r$km_q4_A <= 50), "\n")

hr("4. Correlations of log distances")
cm <- function(df) round(cor(df[, c("l_q4", "l_q1", "l_near")]), 3)
cat("Ridings:\n"); print(cm(geo)); cat("Respondents:\n"); print(cm(r))
dm <- function(df) { x <- df[, c("l_q4", "l_q1", "l_near")]; x - apply(x, 2, function(v) ave(v, df$prov)) }
cat("Within province (province-demeaned), respondents:\n"); print(round(cor(dm(r)), 3))
cat("Share of each log distance's variance between provinces (R^2 on province dummies), respondents:\n")
print(round(sapply(c("l_q4", "l_q1", "l_near"), function(v) summary(lm(r[[v]] ~ factor(r$province)))$r.squared), 3))
vif <- function(df, v, others, fe = TRUE) {
  f <- as.formula(paste(v, "~", paste(others, collapse = "+"), if (fe) "+ factor(prov)" else ""))
  1 / (1 - summary(lm(f, data = df))$r.squared) }
cat("VIF (respondents, with province FE in the auxiliary regression; distances only, no outcome):\n")
cat(sprintf("  Q4 & Q1 only:          VIF(Q4) %.2f  VIF(Q1) %.2f\n", vif(r, "l_q4", "l_q1"), vif(r, "l_q1", "l_q4")))
cat(sprintf("  Q4, Q1 and nearest:    VIF(Q4) %.2f  VIF(Q1) %.2f  VIF(near) %.2f\n", vif(r, "l_q4", c("l_q1", "l_near")),
            vif(r, "l_q1", c("l_q4", "l_near")), vif(r, "l_near", c("l_q4", "l_q1"))))
cat(sprintf("Nearest reserve is itself Q4 in %.1f%% of respondents' ridings, Q1 in %.1f%%\n",
            100 * mean(abs(r$km_near - r$km_q4) < .01), 100 * mean(abs(r$km_near - r$km_q1) < .01)))
cat(sprintf("Scenario A corr(l_q4_A, l_q1) = %.3f; scenario B corr(l_q4, l_q1_B) = %.3f (respondents)\n",
            cor(r$l_q4_A, r$l_q1), cor(r$l_q4, r$l_q1_B)))
cat("SD of log distances (respondents): Q4", round(sd(r$l_q4), 3), " Q1", round(sd(r$l_q1), 3), " nearest", round(sd(r$l_near), 3), "\n")
cat("IQR of log distances (respondents): Q4", round(IQR(r$l_q4), 3), " Q1", round(IQR(r$l_q1), 3), "\n")
cat("Within-province SD (respondents): Q4", round(sd(dm(r)$l_q4), 3), " Q1", round(sd(dm(r)$l_q1), 3), "\n")

hr("5. Montreal CMA")
cat("Ridings with > half their area in Montreal CMA:", sum(geo$montreal), "\n")
cat("Scale respondents there:", sum(r$montreal), "(urban:", sum(r$montreal & r$urban %in% 1), ") =",
    round(100 * mean(r$montreal), 1), "% of the scale sample; with thermometer:", sum(r$montreal & !is.na(r$therm_cold)), "\n")
cat("Montreal ridings' nearest-Q4 km range (v2):", round(range(geo$km_q4[geo$montreal == 1]), 1),
    "| under scenario A:", round(range(geo$km_q4_A[geo$montreal == 1]), 1), "\n")
cat("Montreal ridings' nearest-Q1 km range (v2):", round(range(geo$km_q1[geo$montreal == 1]), 1),
    "| under scenario B:", round(range(geo$km_q1_B[geo$montreal == 1]), 1), "\n")
cat("Montreal ridings by nearest Q4 (v2):"); print(table(geo$near4[geo$montreal == 1]))
cat("Ridings whose distance changes: A (Q4):", sum(geo$km_q4_A < geo$km_q4), " B (Q1):", sum(geo$km_q1_B < geo$km_q1), "\n")
cat("Respondents in those ridings: A:", sum(r$km_q4_A < r$km_q4), " B:", sum(r$km_q1_B < r$km_q1), "\n")

hr("6. Distinct nearest reserves (possible cluster units)")
cat("Distinct nearest-Q4 reserves across ridings:", n_distinct(geo$near4), "| across respondents' ridings:", n_distinct(r$near4), "\n")
cat("Distinct nearest-Q1 reserves across ridings:", n_distinct(geo$near1), "| across respondents' ridings:", n_distinct(r$near1), "\n")
top <- function(x) head(sort(table(x), decreasing = TRUE), 6)
cat("Largest nearest-Q4 groups (respondents):"); print(top(r$near4))
cat("Largest nearest-Q1 groups (respondents):"); print(top(r$near1))
cat("Ridings in the scale sample:", n_distinct(r$feduid), "; respondents per riding: median", median(table(r$feduid)),
    "min", min(table(r$feduid)), "max", max(table(r$feduid)), "\n")

hr("7. Where the Q1 variation comes from")
p1 <- res$PRUID[i1][apply(D[, i1], 1, which.min)]
geo$near1_pr <- as.numeric(p1); geo$fed_pr <- geo$feduid %/% 1000
r <- r %>% left_join(geo %>% select(feduid, near1_pr, fed_pr), by = "feduid")
cat(sprintf("Respondents whose nearest Q1 reserve lies in another province: %.1f%%\n", 100 * mean(r$near1_pr != r$fed_pr)))
cat("Nearest-Q1 reserve by riding province (respondents):\n")
print(r %>% count(fed_pr, near1) %>% group_by(fed_pr) %>% slice_max(n, n = 2) %>% as.data.frame())
cat("Within-province SD of log Q1 and log Q4 distance, and n, by riding province (respondents):\n")
print(r %>% group_by(fed_pr) %>% summarise(n = n(), sd_l_q1 = round(sd(l_q1), 3), sd_l_q4 = round(sd(l_q4), 3),
      med_km_q1 = round(median(km_q1)), med_km_q4 = round(median(km_q4))) %>% as.data.frame())
cat("ICC recomputed on the 334 matched ridings: priv3", round(icc(r$priv3, r$feduid)[["icc"]], 3),
    " therm_cold", round(icc(r$therm_cold, r$feduid)[["icc"]], 3), "\n")
