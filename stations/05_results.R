# Station 5 (2026-12-13): results. Runs exactly the plan in stations/04c_analysis_plan.md (dated 2026-12-12).
# One command reruns everything, from the project root:
#     Rscript stations/05_results.R > stations/tables/05_results_log.txt 2>&1
# Inputs: the same as stations/scratch/17_univariate.R (data-clean/analysis_dataset.rds, data-clean/proximity_fed_v2.csv,
# data-clean/reserves_expanded.rds, the FED and CMA shapefiles). Read-only on data/ and data-clean/.
# Writes: stations/tables/ (CSV + Markdown + LaTeX; t05_row14_conditions.csv: row 14 under scenario A and without Montreal; t06_patterns_conditions.csv: row 13 and the Western b4 under the same checks; t07_review_checks.csv and t07_review_quantities.csv: the checks added after the hostile review of station 8; t08_regional_conditions.csv: the regional slopes of b4 without Montreal and under scenario A, with Holm p-values; t09_remaining_checks.csv and t10_remaining_quantities.csv: the remaining checks of station 8) and stations/figures/u13-u15, plus u02, u12 and u16-u21 via stations/05b_figures.R (PDF + PNG).
.libPaths(c('/home/ral/R/library', .libPaths()))
suppressMessages({library(dplyr); library(tidyr); library(haven); library(sf); library(ggplot2); library(fixest)})
stopifnot(requireNamespace("lme4", quietly = TRUE))          # row 2 only, called as lme4:: (not attached)
sf_use_s2(FALSE)
setwd("/home/ral/Projects/urban_proximity")
out <- "stations/figures"; tab <- "stations/tables"; dir.create(tab, showWarnings = FALSE)
hr <- function(x) cat("\n==========", x, "==========\n")
BAND <- .027                                           # 04c §5: smallest association of interest, per log unit

# ---- 1. Respondents, items, controls (identical to scratch/17 §1) -----------------------------------------
ad <- readRDS("data-clean/analysis_dataset.rds")
inc_cut <- c(0, 1, 30000, 60000, 90000, 110000, 150000, 200000, Inf)
d <- ad %>% transmute(
  favors_raw = { x <- zap_labels(pes21_ab_favors);  x[x == 6] <- NA; x },
  deserve_raw = { x <- zap_labels(pes21_ab_deserve); x[x == 6] <- NA; x },
  colon_raw  = { x <- zap_labels(pes21_ab_col);     x[x == 6] <- NA; x },
  favors  = (favors_raw - 1) / 4,
  deserve = ((6 - deserve_raw) - 1) / 4,
  colon   = ((6 - colon_raw) - 1) / 4,
  therm_raw = { r <- zap_labels(cps21_groups_therm_4); r[r < 0 | r > 100] <- NA; r },
  therm_cold = (100 - therm_raw) / 100,
  age = as.numeric(cps21_age),
  female = ifelse(zap_labels(cps21_genderid) == 2, 1, ifelse(zap_labels(cps21_genderid) == 1, 0, NA)),
  educ = ifelse(zap_labels(cps21_education) == 12, NA, zap_labels(cps21_education)),
  born_canada = ifelse(zap_labels(cps21_bornin_canada) == 1, 1, ifelse(zap_labels(cps21_bornin_canada) == 2, 0, NA)),
  urban5 = ifelse(zap_labels(pes21_rural_urban) %in% 1:5, zap_labels(pes21_rural_urban), NA),
  urban = ifelse(urban5 %in% 4:5, 1, ifelse(urban5 %in% 1:3, 0, NA)),
  income8 = { n <- as.numeric(cps21_income_number); n[n < 0] <- NA
              k <- as.numeric(cut(n, inc_cut, right = FALSE, labels = FALSE))
              cat <- zap_labels(cps21_income_cat); cat[cat == 9] <- NA
              ifelse(is.na(k), cat, k) },
  ideology = { x <- as.numeric(zap_labels(cps21_lr_scale_bef_1)); x[x < 0 | x > 10] <- NA; x },
  feduid = as.numeric(feduid),
  w_pes = pes21_weight_general_all,
  lang = ifelse(Q_Language == "FR-CA", "French", ifelse(Q_Language == "EN", "English", NA)),
  discrim_raw = { x <- zap_labels(cps21_groupdiscrim_1); x[x == 6] <- NA; x },
  discrim = (discrim_raw - 1) / 4,
  indig = zap_labels(cps21_vismin_4) == 1) %>% filter(!indig %in% TRUE)
d$n_items <- rowSums(!is.na(d[, c("favors", "deserve", "colon")]))
d$priv3 <- ifelse(d$n_items == 3, rowMeans(d[, c("favors", "deserve", "colon")]), NA)
d$priv_any <- ifelse(d$n_items >= 1, rowMeans(d[, c("favors", "deserve", "colon")], na.rm = TRUE), NA)   # row 6
d$priv4 <- rowMeans(d[, c("favors", "deserve", "colon", "discrim")])                                       # row 7 (complete, as scratch/09)
d$priv2 <- rowMeans(d[, c("favors", "deserve")])                                                           # row 12

# ---- 2. Geometry: provincial ridings, Montreal CMA, scenarios A and B (identical to scratch/17 §2) --------
fed <- st_read("data/dl_fed/shp/FED_CA_2_2_ENG.shp", quiet = TRUE) %>% st_transform(3347) %>% st_make_valid() %>%
  group_by(FEDUID = as.numeric(FEDNUM)) %>% summarise(geometry = st_union(geometry), .groups = "drop") %>%
  filter(FEDUID < 60000)
fc  <- suppressWarnings(st_centroid(fed))
# 2026-12-14: the two ridings whose centroid falls outside the riding use the moved-inside points of R/02e (stations/notes/centroids_check.md)
fx <- read.csv("data-clean/riding_centroid_fixes.csv"); ix <- match(fx$FEDUID, fc$FEDUID)
st_geometry(fc)[ix] <- st_geometry(st_as_sf(fx, coords = c("x", "y"), crs = 3347))
res <- readRDS("data-clean/reserves_expanded.rds") %>% st_transform(3347)
rc  <- suppressWarnings(st_centroid(res))
D   <- matrix(as.numeric(st_distance(fc, rc)), nrow(fc)) / 1000
v2  <- read.csv("data-clean/proximity_fed_v2.csv"); v2 <- v2[match(fc$FEDUID, v2$FEDUID), ]
tr_idx <- which(is.na(res$CWB) & is.na(res$Pop)); d_tr <- apply(D[, tr_idx, drop = FALSE], 1, min)
L <- function(km) log(km + 1)
geo <- data.frame(feduid = fc$FEDUID, prov = fc$FEDUID %/% 1000,
                  km_q4 = v2$dist_nearest_cwb_Q4_km, km_q1 = v2$dist_nearest_cwb_Q1_km,
                  q4 = v2$log_dist_cwb_q4_km, q1 = v2$log_dist_cwb_q1_km, near = v2$log_dist_nearest_km,
                  q4_A = L(pmin(v2$dist_nearest_cwb_Q4_km, d_tr)), q1_B = L(pmin(v2$dist_nearest_cwb_Q1_km, d_tr)))
mtl <- st_read("data/dl_commerce/cma/census_metropolitan_area_en.gdb", quiet = TRUE) %>% filter(CMAUID == "462") %>%
  st_transform(3347) %>% st_make_valid() %>% st_union() %>% st_sf(geometry = .)
fq <- fed %>% filter(FEDUID %/% 1000 == 24); ov <- suppressWarnings(st_intersection(fq, mtl))
share <- setNames(rep(0, nrow(fq)), fq$FEDUID)
share[as.character(ov$FEDUID)] <- as.numeric(st_area(ov)) / as.numeric(st_area(fq))[match(ov$FEDUID, fq$FEDUID)]
geo$montreal <- as.numeric(geo$feduid %in% as.numeric(names(share)[share > .5]))
hr("Check: v2 log distances = log(km + 1) of v2 km distances")
cat("max |q4 - L(km_q4)|:", max(abs(geo$q4 - L(geo$km_q4))), " max |q1 - L(km_q1)|:", max(abs(geo$q1 - L(geo$km_q1))), "\n")

# ---- 3. Samples, checked against 04c §3 before any model --------------------------------------------------
ctl <- c("age", "female", "educ", "born_canada", "urban")
main <- d %>% filter(!is.na(priv3)) %>% inner_join(geo, by = "feduid") %>% filter(complete.cases(across(all_of(ctl))))
therm <- main %>% filter(!is.na(therm_cold))
west  <- main %>% filter(prov %in% c(47, 48, 59)); westT <- therm %>% filter(prov %in% c(47, 48, 59))
nomtl <- main %>% filter(montreal == 0)
eng <- main %>% filter(lang == "English"); fre <- main %>% filter(lang == "French")
hr("Sample Ns against 04c §3")
chk <- data.frame(sample = c("Main", "Main ridings", "Thermometer", "West", "West ridings", "Without Montreal", "Montreal ridings",
                             "English", "French", "French in Quebec", "French elsewhere"),
                  plan = c(12990, 334, 12262, 3255, 90, 11109, 34, 9640, 3350, 3208, 142),
                  got = c(nrow(main), n_distinct(main$feduid), nrow(therm), nrow(west), n_distinct(west$feduid), nrow(nomtl),
                          sum(geo$montreal), nrow(eng), nrow(fre), sum(fre$prov == 24), sum(fre$prov != 24)))
chk$status <- ifelse(chk$plan == chk$got, "MATCH", "DIFFERS")
print(chk, row.names = FALSE)
write.csv(chk, file.path(tab, "t00_sample_check.csv"), row.names = FALSE)
if (any(chk$status != "MATCH")) cat("\n*** SAMPLE COUNT DIFFERS FROM THE PLAN: report as a departure ***\n")
cat("French respondents by province (FE singletons in row 13):\n"); print(table(fre$prov))
cat("Montreal respondents:", sum(main$montreal), "; West respondents in Montreal ridings:", sum(west$montreal), "\n")

# ---- 4. Model helpers -------------------------------------------------------------------------------------
f_rhs <- function(d4 = "q4", d1 = "q1", extra = character(0), controls = ctl) paste(c(d4, d1, controls, extra), collapse = " + ")
fit <- function(y, data, rhs = f_rhs(), fe = TRUE, w = NULL) {
  fml <- as.formula(paste(y, "~", rhs, if (fe) "| prov" else ""))
  if (is.null(w)) feols(fml, data = data, cluster = ~feduid) else feols(fml, data = data, cluster = ~feduid, weights = w)
}
# one coefficient: estimate, SE, p, 95% and 90% CI (fixest t-based CIs, df = number of ridings - 1)
grab <- function(m, term, label = term) {
  ct <- coeftable(m); if (!term %in% rownames(ct)) return(NULL)
  c95 <- confint(m, parm = term, level = .95); c90 <- confint(m, parm = term, level = .90)
  data.frame(term = label, b = ct[term, 1], se = ct[term, 2], p = ct[term, 4], lo95 = c95[1, 1], hi95 = c95[1, 2],
             lo90 = c90[1, 1], hi90 = c90[1, 2], N = nobs(m), ridings = NA)
}
nrid <- function(m, data) n_distinct(data$feduid[obs(m)])
row_of <- function(m, data, term, label) { g <- grab(m, term, label); g$ridings <- nrid(m, data); g }
# decision rules, 04c §5
rule_b4 <- function(lo95, hi95, lo90, hi90) {
  inside <- lo90 >= -BAND & hi90 <= BAND
  if (inside && hi95 < 0) return("H3 supported (H1a's direction, below the smallest association of interest)")
  if (inside) return("H3 supported")
  if (hi95 < 0) return("H1a supported")
  if (lo95 > 0) return("neither (opposite to H1a)")
  "inconclusive"
}
# 2026-12-15: H2 dropped (his call), so a significantly negative b1 is labelled as opposite to H1b, like rule_b4 for H1a
rule_b1 <- function(lo95, hi95) if (lo95 > 0) "H1b supported" else if (hi95 < 0) "opposite to H1b" else "inconclusive"
fmt <- function(x, k = 3) formatC(x, format = "f", digits = k)
fp  <- function(p) ifelse(p < .001, "<.001", sub("^0", "", formatC(p, format = "f", digits = 3)))

# ---- 5. Main models M1-M4 ---------------------------------------------------------------------------------
hr("Main models")
M1 <- fit("priv3", main); M2 <- fit("priv3", west); M3 <- fit("therm_cold", therm); M4 <- fit("therm_cold", westT)
mods <- list(M1 = M1, M2 = M2, M3 = M3, M4 = M4); dats <- list(M1 = main, M2 = west, M3 = therm, M4 = westT)
for (k in names(mods)) { cat("\n--", k, "--\n"); print(coeftable(mods[[k]])) ; cat("N", nobs(mods[[k]]), "ridings", nrid(mods[[k]], dats[[k]]), "R2", r2(mods[[k]], "r2"), "\n") }

key <- bind_rows(lapply(names(mods), function(k) bind_rows(
  row_of(mods[[k]], dats[[k]], "q4", "b4 (Q4, well-off)"), row_of(mods[[k]], dats[[k]], "q1", "b1 (Q1, poor)")) %>% mutate(model = k)))
key$outcome <- ifelse(key$model %in% c("M1", "M2"), "Indigenous resentment", "Coldness (thermometer)")
key$sample <- ifelse(key$model %in% c("M1", "M3"), "National", "West")
print(key %>% mutate(across(c(b, se, lo95, hi95, lo90, hi90), ~round(.x, 4)), p = signif(p, 3)), row.names = FALSE)
write.csv(key, file.path(tab, "t01_key_coefficients.csv"), row.names = FALSE)

# contrast b1 - b4 in M2 (and M4), with its 95% CI; reported, not a test
contrast <- function(m) { V <- vcov(m); est <- coef(m)["q1"] - coef(m)["q4"]
  se <- sqrt(V["q1", "q1"] + V["q4", "q4"] - 2 * V["q1", "q4"]); df <- fixest::degrees_freedom(m, "t")
  data.frame(est = est, se = se, lo95 = est - qt(.975, df) * se, hi95 = est + qt(.975, df) * se, p = 2 * pt(-abs(est / se), df)) }
hr("Contrast b1 - b4 (reported, not a test)")
ctr <- bind_rows(M2 = contrast(M2), M4 = contrast(M4), .id = "model"); print(ctr, row.names = FALSE)
write.csv(ctr, file.path(tab, "t01b_contrast.csv"), row.names = FALSE)
cat("Q4-Q1 log-distance correlation, main:", cor(main$q4, main$q1), " West:", cor(west$q4, west$q1), "\n")

# ---- 6. Condition runs (each of M1-M4): (a) without Montreal; (b) scenario A (Q4 only); (c) scenario B (Q1 only)
hr("Condition runs")
cond <- list()
for (k in names(mods)) {
  y <- if (k %in% c("M1", "M2")) "priv3" else "therm_cold"; dd <- dats[[k]]
  runs <- list(`Main` = list(dd, f_rhs()), `(a) without Montreal` = list(dd %>% filter(montreal == 0), f_rhs()),
               `(b) scenario A` = list(dd, f_rhs(d4 = "q4_A")), `(c) scenario B` = list(dd, f_rhs(d1 = "q1_B")))
  for (r in names(runs)) { m <- fit(y, runs[[r]][[1]], runs[[r]][[2]])
    t4 <- if (r == "(b) scenario A") "q4_A" else "q4"; t1 <- if (r == "(c) scenario B") "q1_B" else "q1"
    cond[[paste(k, r)]] <- bind_rows(row_of(m, runs[[r]][[1]], t4, "b4"), row_of(m, runs[[r]][[1]], t1, "b1")) %>% mutate(model = k, run = r) }
}
cond <- bind_rows(cond)
cond$verdict <- ifelse(cond$model %in% c("M1", "M2") & cond$term == "b4", mapply(rule_b4, cond$lo95, cond$hi95, cond$lo90, cond$hi90),
                ifelse(cond$model %in% c("M1", "M2") & cond$term == "b1", mapply(rule_b1, cond$lo95, cond$hi95), "(no test: thermometer)"))
print(cond %>% select(model, run, term, b, se, p, lo95, hi95, lo90, hi90, N, ridings, verdict) %>%
        mutate(across(c(b, se, lo95, hi95, lo90, hi90), ~round(.x, 4)), p = signif(p, 3)), row.names = FALSE)
write.csv(cond, file.path(tab, "t02_condition_runs.csv"), row.names = FALSE)

# ---- 7. Verdicts, 04c §5 ----------------------------------------------------------------------------------
hr("VERDICTS (04c §5)")
g <- function(mm, rr, tt) cond %>% filter(model == mm, run == rr, term == tt)
sig_sign <- function(x) paste(sign(x$b), x$p < .05)
v4 <- with(g("M1", "Main", "b4"), rule_b4(lo95, hi95, lo90, hi90))
v4_mtl <- with(g("M1", "(a) without Montreal", "b4"), rule_b4(lo95, hi95, lo90, hi90))
v4_lab <- c(if (grepl("supported", v4) && v4 != v4_mtl) "Montreal-dependent (not counted as supported)",
            if (sig_sign(g("M1", "Main", "b4")) != sig_sign(g("M1", "(b) scenario A", "b4"))) "classification-sensitive")
v1 <- with(g("M2", "Main", "b1"), rule_b1(lo95, hi95))
v1_lab <- c(if (sig_sign(g("M2", "Main", "b1")) != sig_sign(g("M2", "(c) scenario B", "b1"))) "classification-sensitive")
cat("b4 (M1), H1a vs H3:", v4, if (length(v4_lab)) paste0("[", paste(v4_lab, collapse = "; "), "]"), "\n")
cat("   without Montreal:", v4_mtl, "| scenario A:", with(g("M1", "(b) scenario A", "b4"), rule_b4(lo95, hi95, lo90, hi90)), "\n")
cat("b1 (M2), H1b:", v1, if (length(v1_lab)) paste0("[", paste(v1_lab, collapse = "; "), "]"), "\n")
cat("   scenario B:", with(g("M2", "(c) scenario B", "b1"), rule_b1(lo95, hi95)), "\n")
verdicts <- data.frame(coef = c("b4 (M1)", "b1 (M2)"), verdict = c(v4, v1),
                       labels = c(paste(v4_lab, collapse = "; "), paste(v1_lab, collapse = "; ")))
write.csv(verdicts, file.path(tab, "t03_verdicts.csv"), row.names = FALSE)

# ---- 8. Main regression table (M1-M4) ---------------------------------------------------------------------
lab <- c(q4 = "Log distance, nearest well-off reserve (Q4), b4", q1 = "Log distance, nearest poor reserve (Q1), b1",
         age = "Age (years)", female = "Woman", educ = "Education (1-11)", born_canada = "Born in Canada", urban = "Urban")
cell <- function(m, t) { ct <- coeftable(m); if (!t %in% rownames(ct)) return(c("", ""))
  st <- ifelse(ct[t, 4] < .001, "***", ifelse(ct[t, 4] < .01, "**", ifelse(ct[t, 4] < .05, "*", "")))
  c(paste0(fmt(ct[t, 1]), st), paste0("(", fmt(ct[t, 2]), ")")) }
rows <- list()
for (t in names(lab)) { cc <- sapply(mods, cell, t = t); rows[[length(rows) + 1]] <- c(lab[[t]], cc[1, ]); rows[[length(rows) + 1]] <- c("", cc[2, ]) }
rows[[length(rows) + 1]] <- c("Province fixed effects", rep("yes", 4))
rows[[length(rows) + 1]] <- c("Respondents (N)", sapply(mods, function(m) format(nobs(m), big.mark = ",")))
rows[[length(rows) + 1]] <- c("Ridings (clusters)", mapply(function(m, dd) nrid(m, dd), mods, dats))
rows[[length(rows) + 1]] <- c("R²", sapply(mods, function(m) fmt(r2(m, "r2"))))
rows[[length(rows) + 1]] <- c("Within R²", sapply(mods, function(m) fmt(r2(m, "wr2"))))
T1 <- do.call(rbind, rows); colnames(T1) <- c("", "M1 Resentment, national", "M2 Resentment, West", "M3 Coldness, national", "M4 Coldness, West")
md <- function(M, file, title, note) {
  con <- file(file, "w"); writeLines(c(paste0("**", title, "**"), "", paste("|", paste(colnames(M), collapse = " | "), "|"),
    paste("|", paste(rep("---", ncol(M)), collapse = " | "), "|"), apply(M, 1, function(r) paste("|", paste(r, collapse = " | "), "|")), "", note), con); close(con) }
md(T1, file.path(tab, "t1_main_models.md"), "Table S1. Distance to well-off and poor reserves, Indigenous resentment and coldness (OLS)",
   paste("OLS, unweighted. Standard errors clustered by riding (CR1) in parentheses. * p < .05, ** p < .01, *** p < .001 (two-sided).",
         "Outcomes 0-1: Indigenous resentment (higher = more resentment), coldness (1 - thermometer/100). Distances log(km + 1) from the riding centroid.",
         "H1a/H3 rest on b4 in M1; H1b on b1 in M2. M3 and M4 are reported, not tested. West = SK, AB, BC."))
write.csv(T1, file.path(tab, "t1_main_models.csv"), row.names = FALSE)
etable(M1, M2, M3, M4, tex = TRUE, file = file.path(tab, "t1_main_models.tex"), replace = TRUE, dict = c(lab, priv3 = "Indigenous resentment", therm_cold = "Coldness"),
       extralines = list("Ridings (clusters)" = unname(mapply(function(m, dd) nrid(m, dd), mods, dats))),
       headers = c("Resentment, national", "Resentment, West", "Coldness, national", "Coldness, West"),
       signif.code = c("***" = .001, "**" = .01, "*" = .05),      # the Markdown version's thresholds (fixest's default is .01/.05/.1)
       fitstat = ~ n + r2 + wr2, digits = 3, digits.stats = 3)

# ---- 9. Robustness rows 1-14 (04c §6) ---------------------------------------------------------------------
hr("Robustness rows")
rob <- list()
add <- function(row, label, m, data, term, coefname, note = "") {
  r <- row_of(m, data, term, coefname); r$row <- row; r$spec <- label; r$note <- note; rob[[length(rob) + 1]] <<- r }
both <- function(row, label, m1, d1, m2, d2, t4 = "q4", t1 = "q1", note = "") {
  add(row, label, m1, d1, t4, "b4", note); add(row, label, m2, d2, t1, "b1", note) }
# 0. main, for reference
both(0, "Main (M1 for b4, M2 for b1)", M1, main, M2, west)
# 1. b1 in the national sample (M1)
add(1, "b1 in the national sample (M1)", M1, main, "q1", "b1",
    "not the test: 79% of Q1-distance variance lies between provinces; within ON and QC a 200-500 km gradient")
# 2. multilevel: riding random intercepts, province FE, same covariates: lme4::lmer (REML), as the plan names.
#    lmer gives no p-values: Wald (normal) p and intervals from the model-based SEs (not clustered).
mlm <- function(dd) lme4::lmer(as.formula(paste("priv3 ~", f_rhs(), "+ factor(prov) + (1 | feduid)")), data = dd, REML = TRUE)
ml_row <- function(m, dd, term, cn) { cf <- summary(m)$coefficients; b <- cf[term, 1]; se <- cf[term, 2]
  stopifnot(nobs(m) == nrow(dd))
  rob[[length(rob) + 1]] <<- data.frame(term = cn, b = b, se = se, p = 2 * pnorm(-abs(b / se)),
                                        lo95 = b - qnorm(.975) * se, hi95 = b + qnorm(.975) * se,
                                        lo90 = b - qnorm(.95) * se, hi90 = b + qnorm(.95) * se, N = nrow(dd), ridings = n_distinct(dd$feduid), row = 2,
                                        spec = "Multilevel: riding random intercepts + province FE", note = "lme4::lmer, REML; model-based SEs, Wald intervals") }
ml1 <- mlm(main); ml2 <- mlm(west); ml_row(ml1, main, "q4", "b4"); ml_row(ml2, west, "q1", "b1")
vc1 <- as.data.frame(lme4::VarCorr(ml1))
cat("Multilevel (lmer) riding intercept SD / residual SD, national:", vc1$sdcor, "\n")
cat("Multilevel (lmer) convergence messages, national / West:", length(ml1@optinfo$conv$lme4$messages), "/", length(ml2@optinfo$conv$lme4$messages), "\n")
# 3. no province FE
both(3, "No province fixed effects", fit("priv3", main, fe = FALSE), main, fit("priv3", west, fe = FALSE), west)
# 4. adding log distance to the nearest reserve of any kind
both(4, "Adding log distance to nearest reserve (any)", fit("priv3", main, f_rhs(extra = "near")), main,
     fit("priv3", west, f_rhs(extra = "near")), west)
# 5. PES-weighted
cat("Row 5: PES weight missing in main:", sum(is.na(main$w_pes)), " West:", sum(is.na(west$w_pes)), "\n")
both(5, "PES-weighted", fit("priv3", main, w = ~w_pes), main, fit("priv3", west, w = ~w_pes), west)
# 6. scale kept for respondents with one or two items
part <- d %>% filter(!is.na(priv_any)) %>% inner_join(geo, by = "feduid") %>% filter(complete.cases(across(all_of(ctl))))
partW <- part %>% filter(prov %in% c(47, 48, 59))
cat("Row 6: N with >= 1 item and complete controls:", nrow(part), " (main + ", nrow(part) - nrow(main), "); West:", nrow(partW), "\n")
both(6, "Scale kept with 1-2 items (na.rm mean)", fit("priv_any", part), part, fit("priv_any", partW), partW)
# 7. four-item scale (complete on all four items, as scratch/09)
both(7, "Four-item scale (adds discrimination item)", fit("priv4", main), main, fit("priv4", west), west,
     note = "CPS subsample asked the fourth item")
# 8. each item on its own
for (it in c("favors", "deserve", "colon")) both(8, paste0("Item alone: ", c(favors = "pes21_ab_favors", deserve = "pes21_ab_deserve", colon = "pes21_ab_col")[it]),
                                                fit(it, main), main, fit(it, west), west)
# 9. adding income and left-right self-placement
both(9, "Adding income and left-right", fit("priv3", main, f_rhs(extra = c("income8", "ideology"))), main,
     fit("priv3", west, f_rhs(extra = c("income8", "ideology"))), west)
# 10. each distance alone
add(10, "Each distance alone", fit("priv3", main, f_rhs(d1 = NULL)), main, "q4", "b4", "Q4 distance only")
add(10, "Each distance alone", fit("priv3", west, f_rhs(d4 = NULL)), west, "q1", "b1", "Q1 distance only")
# 11. the two distances and province FE, no other control
both(11, "No controls (two distances + province FE)", fit("priv3", main, f_rhs(controls = NULL)), main,
     fit("priv3", west, f_rhs(controls = NULL)), west)
# 12. scale without pes21_ab_col (same respondents as the main sample)
both(12, "Scale without pes21_ab_col (2 items)", fit("priv2", main), main, fit("priv2", west), west)
# 13. M1 by survey language (M1 only; West has 16 French respondents)
for (lg in c("English", "French")) { dd <- main %>% filter(lang == lg); m <- fit("priv3", dd)
  add(13, paste0("M1, ", lg, " respondents"), m, dd, "q4", "b4", "M1 only"); add(13, paste0("M1, ", lg, " respondents"), m, dd, "q1", "b1", "M1 only; b1 national") }
# 14. urban x distance (secondary comparison, no predicted direction)
mi1 <- fit("priv3", main, f_rhs(extra = c("urban:q4", "urban:q1"))); mi2 <- fit("priv3", west, f_rhs(extra = c("urban:q4", "urban:q1")))
cat("\nRow 14, M1 with interactions:\n"); print(coeftable(mi1)); cat("\nRow 14, M2 with interactions:\n"); print(coeftable(mi2))
add(14, "Urban x distance", mi1, main, "q4", "b4", "rural slope (urban = 0)")
add(14, "Urban x distance", mi1, main, "q4:urban", "urban x b4", "M1; difference urban - rural")
add(14, "Urban x distance", mi2, west, "q1", "b1", "rural slope (urban = 0)")
add(14, "Urban x distance", mi2, west, "q1:urban", "urban x b1", "M2; difference urban - rural")
# urban slopes (main term + interaction), for information
uslope <- function(m, a, b) { V <- vcov(m); est <- coef(m)[a] + coef(m)[b]; se <- sqrt(V[a, a] + V[b, b] + 2 * V[a, b])
  df <- fixest::degrees_freedom(m, "t"); c(est = est, se = se, p = 2 * pt(-abs(est / se), df)) }
cat("Row 14 urban slope of Q4 in M1:", round(uslope(mi1, "q4", "q4:urban"), 4), "\n")
cat("Row 14 urban slope of Q1 in M2:", round(uslope(mi2, "q1", "q1:urban"), 4), "\n")

rob <- bind_rows(rob)
rob$verdict <- ifelse(rob$term == "b4", mapply(rule_b4, rob$lo95, rob$hi95, rob$lo90, rob$hi90),
               ifelse(rob$term == "b1", mapply(rule_b1, rob$lo95, rob$hi95), "(no rule: interaction)"))
rob$same <- ifelse(rob$term == "b4", rob$verdict == v4, ifelse(rob$term == "b1", rob$verdict == v1, NA))
rob$same[rob$row == 1] <- NA                                     # row 1 is national b1: not the test, compared for information below
print(rob %>% select(row, spec, term, b, se, p, N, ridings, verdict, same) %>% mutate(across(c(b, se), ~round(.x, 4)), p = signif(p, 3)), row.names = FALSE)
write.csv(rob, file.path(tab, "t04_robustness.csv"), row.names = FALSE)

hr("How many robustness rows keep the verdict")
keep <- rob %>% filter(row %in% 2:14, term %in% c("b4", "b1")) %>% group_by(row) %>% summarise(all_same = all(same), .groups = "drop")
cat("Rows 2-14 where every b4/b1 estimate keeps the main verdict:", sum(keep$all_same), "of", nrow(keep), "\n"); print(keep)
cat("b4 estimates keeping the M1 verdict:", sum(rob$same[rob$term == "b4" & rob$row %in% 2:14]), "of", sum(rob$term == "b4" & rob$row %in% 2:14), "\n")
cat("b1 estimates keeping the M2 verdict:", sum(rob$same[rob$term == "b1" & rob$row %in% 2:14]), "of", sum(rob$term == "b1" & rob$row %in% 2:14), "\n")
cat("Row 1 (national b1) under the H1b rule:", rob$verdict[rob$row == 1], "\n")
r1same <- rob$verdict[rob$row == 1] == v1
cat("ROWS 1-14 KEEPING THE MAIN VERDICT (row 14 on rural slopes, row 1 vs the M2 verdict):", sum(keep$all_same) + r1same, "of 14\n")
u4 <- uslope(mi1, "q4", "q4:urban"); u1 <- uslope(mi2, "q1", "q1:urban")
dfi1 <- fixest::degrees_freedom(mi1, "t"); dfi2 <- fixest::degrees_freedom(mi2, "t")
vu4 <- rule_b4(u4[1] - qt(.975, dfi1) * u4[2], u4[1] + qt(.975, dfi1) * u4[2], u4[1] - qt(.95, dfi1) * u4[2], u4[1] + qt(.95, dfi1) * u4[2])
vu1 <- rule_b1(u1[1] - qt(.975, dfi2) * u1[2], u1[1] + qt(.975, dfi2) * u1[2])
cat("Row 14 urban slope of Q4 (M1): 95% CI", round(u4[1] + c(-1, 1) * qt(.975, dfi1) * u4[2], 4), " 90% CI", round(u4[1] + c(-1, 1) * qt(.95, dfi1) * u4[2], 4), " rule:", vu4, "\n")
cat("Row 14 urban slope of Q1 (M2): 95% CI", round(u1[1] + c(-1, 1) * qt(.975, dfi2) * u1[2], 4), " rule:", vu1, "\n")
r14u <- (vu4 == v4) && (vu1 == v1)
cat("ROWS 1-14 KEEPING THE MAIN VERDICT if row 14 is judged on the urban slopes:", sum(keep$all_same[keep$row != 14]) + r1same + r14u, "of 14\n")

# Row 14 urban slopes as their own lines in Table 2 and u14 (his call, 2026-12-14), so the table and figure match the text.
# Added AFTER the counts above, under their own term names, so no count changes.
us_row <- function(u, df, m, data, cn, verdict, v_main) data.frame(term = cn, b = u[[1]], se = u[[2]], p = u[[3]],
  lo95 = u[[1]] - qt(.975, df) * u[[2]], hi95 = u[[1]] + qt(.975, df) * u[[2]], lo90 = u[[1]] - qt(.95, df) * u[[2]],
  hi90 = u[[1]] + qt(.95, df) * u[[2]], N = nobs(m), ridings = nrid(m, data), row = 14, spec = "Urban x distance",
  note = paste0(if (grepl("b4", cn)) "M1" else "M2", "; urban slope (main term + interaction)"), verdict = verdict, same = verdict == v_main)
rob <- bind_rows(rob, us_row(u4, dfi1, mi1, main, "b4 urban slope", vu4, v4), us_row(u1, dfi2, mi2, west, "b1 urban slope", vu1, v1))
cat("Row 14 urban-slope lines added to Table 2:\n"); print(rob %>% filter(grepl("urban slope", term)) %>% select(term, b, se, p, lo95, hi95, lo90, hi90, verdict), row.names = FALSE)
write.csv(rob, file.path(tab, "t04_robustness.csv"), row.names = FALSE)

# robustness table, Markdown. Reader-facing labels are set here only, so rob and t04 keep the names the checks below match on.
plain <- function(x) { for (k in names(plain_lab)) x <- sub(k, plain_lab[[k]], x, fixed = TRUE); x }
plain_lab <- c("Item alone: pes21_ab_favors" = "Item 1 alone (special favours)", "Item alone: pes21_ab_deserve" = "Item 2 alone (less than deserved)",
               "Item alone: pes21_ab_col" = "Item 3 alone (colonialism)", "Scale without pes21_ab_col (2 items)" = "Scale without the third item (2 items)",
               "(na.rm mean)" = "(mean of the items answered)", "lme4::lmer, REML" = "REML")
R <- rob %>% mutate(ci = paste0("[", fmt(lo95), ", ", fmt(hi95), "]"), ci90 = ifelse(grepl("^b4", term), paste0("[", fmt(lo90), ", ", fmt(hi90), "]"), ""),
                    Nf = format(N, big.mark = ","))
RT <- as.matrix(R %>% transmute(Row = ifelse(row == 0, "Main", row), Specification = plain(spec), Coefficient = term, Estimate = fmt(b), SE = fmt(se),
                                p = fp(p), `95% CI` = ci, `90% CI` = ci90, N = Nf, Ridings = ridings, `Rule gives` = verdict, Note = plain(note)))
md(RT, file.path(tab, "t2_robustness.md"), "Table S8. Robustness rows 1-14, Indigenous resentment",
   paste("b4 from the national model (M1 version), b1 from the West model (M2 version), unless the row says otherwise.",
         "OLS with riding-clustered (CR1) SEs, unweighted, unless the row says otherwise. The band and interval rules of Table 1 are applied to each row with that row's SEs, for information; robustness rows do not override the main verdicts.",
         "The H3 verdict in the text (inconclusive) rests on SEs clustered by nearest well-off reserve, not on the riding-clustered SEs shown here.",
         "Band for b4: ±.027 per log unit."))
write.csv(RT, file.path(tab, "t2_robustness.csv"), row.names = FALSE)

# Row 14 under scenario A and without Montreal (his call 3 on station 7, 2026-12-14). A check on row 14, not a new row:
# same model as mi1/mi2 (row 14 formula, controls, province FE, riding clusters), with the condition runs of section 6
# ((a) Montreal ridings dropped; (b) scenario A: q4_A replaces q4 in the main term and in the interaction).
# Writes t05_row14_conditions.csv only; rob, t04, t2 and u14 are untouched (new objects are prefixed c14_).
hr("Row 14 under scenario A and without Montreal (check on row 14)")
c14_runs <- list(`Main` = list(main, west, "q4"), `(a) without Montreal` = list(nomtl, west %>% filter(montreal == 0), "q4"),
                 `(b) scenario A` = list(main, west, "q4_A"))
c14_piece <- function(m, data, a, b, cond, coefname, model) {
  ct <- coeftable(m); stopifnot(a %in% rownames(ct), b %in% rownames(ct))      # no silent NULL from a misnamed term
  df <- fixest::degrees_freedom(m, "t"); V <- vcov(m)
  one <- function(piece, est, se) data.frame(run = cond, model = model, coef = coefname, piece = piece, b = est, se = se,
    p = 2 * pt(-abs(est / se), df), lo95 = est - qt(.975, df) * se, hi95 = est + qt(.975, df) * se,
    lo90 = est - qt(.95, df) * se, hi90 = est + qt(.95, df) * se, N = nobs(m), ridings = nrid(m, data))
  us <- uslope(m, a, b)
  bind_rows(one("rural slope (urban = 0)", ct[a, 1], ct[a, 2]), one("urban slope (main term + interaction)", us[[1]], us[[2]]),
            one("difference urban - rural (interaction)", ct[b, 1], ct[b, 2])) }
c14 <- bind_rows(lapply(names(c14_runs), function(cn) { r <- c14_runs[[cn]]; t4 <- r[[3]]
  rhs <- f_rhs(d4 = t4, extra = c(paste0("urban:", t4), "urban:q1"))
  m1 <- fit("priv3", r[[1]], rhs); m2 <- fit("priv3", r[[2]], rhs)
  i4 <- grep(paste0("^", t4, ":urban$|^urban:", t4, "$"), names(coef(m1)), value = TRUE)
  i1 <- grep("^q1:urban$|^urban:q1$", names(coef(m2)), value = TRUE); stopifnot(length(i4) == 1, length(i1) == 1)
  bind_rows(c14_piece(m1, r[[1]], t4, i4, cn, "b4", "M1 version (national)"), c14_piece(m2, r[[2]], "q1", i1, cn, "b1", "M2 version (West)")) }))
c14$rule <- ifelse(c14$piece == "difference urban - rural (interaction)", "(no rule: interaction)",
             ifelse(c14$coef == "b4", mapply(rule_b4, c14$lo95, c14$hi95, c14$lo90, c14$hi90), mapply(rule_b1, c14$lo95, c14$hi95)))
# self-check: the Main condition through this path reproduces row 14 as reported above (rob, u4, u1, vu4, vu1)
c14_m <- function(cf, pc) c14 %>% filter(run == "Main", coef == cf, piece == pc)
stopifnot(isTRUE(all.equal(c14_m("b4", "urban slope (main term + interaction)")$b, unname(u4[1]))),
          isTRUE(all.equal(c14_m("b4", "urban slope (main term + interaction)")$se, unname(u4[2]))),
          isTRUE(all.equal(c14_m("b1", "urban slope (main term + interaction)")$b, unname(u1[1]))),
          c14_m("b4", "urban slope (main term + interaction)")$rule == vu4, c14_m("b1", "urban slope (main term + interaction)")$rule == vu1,
          isTRUE(all.equal(c14_m("b4", "rural slope (urban = 0)")$b, rob$b[rob$row == 14 & rob$term == "b4"])),
          isTRUE(all.equal(c14_m("b4", "difference urban - rural (interaction)")$p, rob$p[rob$row == 14 & rob$term == "urban x b4"])),
          isTRUE(all.equal(c14_m("b1", "difference urban - rural (interaction)")$b, rob$b[rob$row == 14 & rob$term == "urban x b1"])))
cat("Self-check passed: the Main condition reproduces row 14.\n")
print(c14 %>% mutate(across(c(b, se, lo95, hi95, lo90, hi90), ~round(.x, 4)), p = signif(p, 3)), row.names = FALSE)
write.csv(c14, file.path(tab, "t05_row14_conditions.csv"), row.names = FALSE)
# the plan's classification test (04c §5: sign or significance at .05), applied to the urban slope of b4, and the same test without Montreal
c14_u4 <- c14 %>% filter(coef == "b4", piece == "urban slope (main term + interaction)")
for (cn in c("(a) without Montreal", "(b) scenario A")) {
  x0 <- c14_u4 %>% filter(run == "Main"); x1 <- c14_u4 %>% filter(run == cn)
  cat("Urban slope of b4,", cn, ": sign", sign(x1$b), "(main", sign(x0$b), "); p < .05:", x1$p < .05, "(main", x0$p < .05, ");",
      if (sig_sign(x0) == sig_sign(x1)) "KEEPS sign and significance" else "CHANGES sign or significance",
      "| rule:", x1$rule, "(main:", x0$rule, ")\n") }

# Row 13 and the Western b4 under scenario A and without Montreal (his call, 2026-12-15). A check on the subgroup
# patterns, not a new row: row 13 is M1 by survey language (fit("priv3", <language subsample>)), the Western b4 is
# b4 in M2. Conditions as in section 6: (a) Montreal ridings dropped; (b) scenario A (q4_A replaces q4; b1 stays q1).
# The West has no Montreal riding, so (a) is not run there (identical by construction). Scenario B is not run (not asked).
# Writes t06_patterns_conditions.csv only; everything is computed inside local(), so no object used later changes.
hr("Row 13 (by language) and the Western b4 under scenario A and without Montreal (check on the patterns)")
local({
  one <- function(m, data, term, coefname, pattern, cond) { r <- row_of(m, data, term, coefname)
    r$pattern <- pattern; r$run <- cond; r$sample_n <- nrow(data); r }
  ptab <- list()
  for (lg in c("English", "French")) {
    runs <- list(`Main` = list(main %>% filter(lang == lg), "q4"), `(a) without Montreal` = list(nomtl %>% filter(lang == lg), "q4"),
                 `(b) scenario A` = list(main %>% filter(lang == lg), "q4_A"))
    for (cn in names(runs)) { dd <- runs[[cn]][[1]]; t4 <- runs[[cn]][[2]]; m <- fit("priv3", dd, f_rhs(d4 = t4))
      ptab[[length(ptab) + 1]] <- bind_rows(one(m, dd, t4, "b4", paste0("Row 13, ", lg, " respondents (M1)"), cn),
                                        one(m, dd, "q1", "b1", paste0("Row 13, ", lg, " respondents (M1)"), cn)) }
  }
  for (cn in c("Main", "(b) scenario A")) { t4 <- if (cn == "Main") "q4" else "q4_A"; m <- fit("priv3", west, f_rhs(d4 = t4))
    ptab[[length(ptab) + 1]] <- one(m, west, t4, "b4", "Western b4 (M2)", cn) }
  ptab <- bind_rows(ptab)
  ptab$rule <- ifelse(ptab$term == "b4", mapply(rule_b4, ptab$lo95, ptab$hi95, ptab$lo90, ptab$hi90), mapply(rule_b1, ptab$lo95, ptab$hi95))
  # self-check 1: the Main condition reproduces row 13 exactly (rob, row 13, both languages, both coefficients)
  for (lg in c("English", "French")) for (tt in c("b4", "b1")) {
    a <- ptab %>% filter(pattern == paste0("Row 13, ", lg, " respondents (M1)"), run == "Main", term == tt)
    b <- rob %>% filter(row == 13, spec == paste0("M1, ", lg, " respondents"), term == tt)
    stopifnot(nrow(a) == 1, nrow(b) == 1, isTRUE(all.equal(a$b, b$b)), isTRUE(all.equal(a$se, b$se)), isTRUE(all.equal(a$p, b$p)),
              isTRUE(all.equal(c(a$lo95, a$hi95, a$lo90, a$hi90), c(b$lo95, b$hi95, b$lo90, b$hi90))), a$N == b$N, a$ridings == b$ridings, a$rule == b$verdict) }
  # self-check 2: the Main condition reproduces the Western b4 of M2 (key), and scenario A reproduces t02 (cond, M2, (b) scenario A, b4)
  for (cn in c("Main", "(b) scenario A")) {
    a <- ptab %>% filter(pattern == "Western b4 (M2)", run == cn); b <- cond %>% filter(model == "M2", run == cn, term == "b4")
    stopifnot(nrow(a) == 1, nrow(b) == 1, isTRUE(all.equal(c(a$b, a$se, a$p, a$lo95, a$hi95, a$lo90, a$hi90), c(b$b, b$se, b$p, b$lo95, b$hi95, b$lo90, b$hi90))), a$N == b$N) }
  k2 <- key %>% filter(model == "M2", grepl("^b4", term)); a <- ptab %>% filter(pattern == "Western b4 (M2)", run == "Main")
  stopifnot(isTRUE(all.equal(c(a$b, a$se, a$p), c(k2$b, k2$se, k2$p))))
  cat("Self-check passed: the Main condition reproduces row 13 (both languages) and the Western b4 of M2; scenario A reproduces t02.\n")
  cat("West respondents in Montreal ridings:", sum(west$montreal), "(so the Western b4 without Montreal is the main estimate)\n")
  fr0 <- nomtl %>% filter(lang == "French"); en0 <- nomtl %>% filter(lang == "English")
  cat("French respondents without Montreal:", nrow(fr0), "in", n_distinct(fr0$feduid), "ridings; in Quebec:", sum(fr0$prov == 24),
      "; elsewhere:", sum(fr0$prov != 24), "; Montreal French respondents dropped:", sum(main$lang == "French" & main$montreal == 1, na.rm = TRUE), "\n")
  cat("French respondents without Montreal, by province:\n"); print(table(fr0$prov))
  cat("English respondents without Montreal:", nrow(en0), "in", n_distinct(en0$feduid), "ridings; Montreal English respondents dropped:",
      sum(main$lang == "English" & main$montreal == 1, na.rm = TRUE), "\n")
  print(ptab %>% select(pattern, run, term, b, se, p, lo95, hi95, lo90, hi90, N, sample_n, ridings, rule) %>%
          mutate(across(c(b, se, lo95, hi95, lo90, hi90), ~round(.x, 4)), p = signif(p, 3)), row.names = FALSE)
  write.csv(ptab, file.path(tab, "t06_patterns_conditions.csv"), row.names = FALSE)
  # the plan's classification test (04c §5: sign or significance at .05), applied to each pattern's b4, and the same test without Montreal
  for (pat in unique(ptab$pattern)) { x0 <- ptab %>% filter(pattern == pat, run == "Main", term == "b4")
    for (cn in setdiff(unique(ptab$run[ptab$pattern == pat]), "Main")) { x1 <- ptab %>% filter(pattern == pat, run == cn, term == "b4")
      cat(pat, "b4,", cn, ": sign", sign(x1$b), "(main", sign(x0$b), "); p < .05:", x1$p < .05, "(main", x0$p < .05, ");",
          if (sig_sign(x0) == sig_sign(x1)) "KEEPS sign and significance" else "CHANGES sign or significance",
          "| rule:", x1$rule, "(main:", x0$rule, ")\n") } }
  fr <- ptab %>% filter(pattern == "Row 13, French respondents (M1)", term == "b4")
  cat("His conclusion rule (2026-12-15): French b4 keeps its sign and significance under both checks:",
      all(sign(fr$b) == sign(fr$b[fr$run == "Main"]) & (fr$p < .05) == (fr$p[fr$run == "Main"] < .05)), "\n")
})

# Checks added after the hostile review (station 8, 2026-12-15): fixes 1, 11, 16, 17, 18, 20, 26 and 10 of
# stations/08_review_and_journal.md §3. Reporting only: no verdict, main model or earlier table changes. Everything is
# computed inside local(), with fit(), feols and row_of() only (no add()/both()/ml_row(), which write to rob), and with
# no random draws. Writes t07_review_checks.csv (coefficients) and t07_review_quantities.csv (every other number).
# New distances (middle quartile, and the nearest-reserve identities used for clustering) come from the Elections Canada
# centroids fc, as d_tr does: the StatCan centroids behind q4, q1 and near are not on this machine (notes/centroids_check.md).
hr("Checks added after the hostile review (2026-12-15)")
local({
  CK <- list(); QY <- list()
  ck <- function(item, spec, m, data, term, label, note = "", cl = "riding") {
    r <- row_of(m, data, term, label); r$item <- item; r$spec <- spec; r$note <- note; r$cluster <- cl
    r$clusters <- if (cl == "riding") r$ridings else NA; CK[[length(CK) + 1]] <<- r; r }
  qy <- function(item, quantity, value) QY[[length(QY) + 1]] <<- data.frame(item = item, quantity = quantity, value = as.numeric(value))
  vif3 <- function(X) sapply(colnames(X), function(v) { y <- X[, v]; o <- X[, setdiff(colnames(X), v), drop = FALSE]
    1 / (1 - summary(lm(y ~ o))$r.squared) })

  # ---- reserve classes (02d: quartiles of the scored communities) and the new fc-based distances ----
  cw <- res$CWB; t4 <- unname(quantile(cw, .75, na.rm = TRUE)); t1 <- unname(quantile(cw, .25, na.rm = TRUE))
  stopifnot(t4 == 65, t1 == 50)                                         # the thresholds 04b states
  i4 <- which(!is.na(cw) & cw >= t4); i1 <- which(!is.na(cw) & cw <= t1); im <- which(!is.na(cw) & cw > t1 & cw < t4)
  stopifnot(length(i4) + length(i1) + length(im) == sum(!is.na(cw)))
  near_k <- function(idx) list(km = apply(D[, idx, drop = FALSE], 1, min), id = idx[apply(D[, idx, drop = FALSE], 1, which.min)],
    margin = apply(D[, idx, drop = FALSE], 1, function(x) diff(sort(x)[1:2])))
  n4 <- near_k(i4); n1 <- near_k(i1); nm <- near_k(im); na_ <- near_k(seq_len(ncol(D)))
  gx <- data.frame(feduid = fc$FEDUID, mid = L(nm$km), km_mid = nm$km, q4_fc = L(n4$km), q1_fc = L(n1$km), near_fc = L(na_$km),
                   id4 = n4$id, id1 = n1$id, mar4 = n4$margin, mar1 = n1$margin,
                   km_any = v2$dist_nearest_reserve_km, any_cwb = v2$nearest_reserve_cwb, any_name = v2$nearest_reserve_name,
                   gap4 = abs(n4$km - v2$dist_nearest_cwb_Q4_km), gap1 = abs(n1$km - v2$dist_nearest_cwb_Q1_km),
                   gapa = abs(na_$km - v2$dist_nearest_reserve_km))
  gx$shift <- pmax(gx$gap4, gx$gap1, gx$gapa)                           # lower bound on how far the two centroids lie apart
  X <- main %>% left_join(gx, by = "feduid"); XW <- X %>% filter(prov %in% c(47, 48, 59))
  stopifnot(nrow(X) == nrow(main), !anyNA(X$mid), all(X$priv3 == main$priv3))
  rid <- X %>% distinct(feduid, .keep_all = TRUE); ridW <- XW %>% distinct(feduid, .keep_all = TRUE)
  qy("0", "communities scored", sum(!is.na(cw))); qy("0", "communities Q4", length(i4)); qy("0", "communities middle (Q2-Q3)", length(im)); qy("0", "communities Q1", length(i1))
  qy("0", "main ridings where fc and model centroids differ by > .5 km on any of the three stored distances", sum(rid$shift > .5))
  qy("0", "main ridings where the fc-based Q4 distance is within .5 km of the model one", sum(rid$gap4 <= .5))
  qy("0", "main ridings", nrow(rid))

  # ---- Item 1 (fix 1, M1): the three-distance question ----
  r4 <- fit("priv3", main, f_rhs(extra = "near")); r4w <- fit("priv3", west, f_rhs(extra = "near"))
  rr <- rob %>% filter(row == 4, term == "b4"); rw <- rob %>% filter(row == 4, term == "b1")
  stopifnot(isTRUE(all.equal(c(coef(r4)[["q4"]], se(r4)[["q4"]], pvalue(r4)[["q4"]]), c(rr$b, rr$se, rr$p))),
            isTRUE(all.equal(c(coef(r4w)[["q1"]], se(r4w)[["q1"]]), c(rw$b, rw$se))))
  ck("1", "Row 4 (national): + log distance to nearest reserve (any)", r4, main, "q4", "b4")
  ck("1", "Row 4 (national): + log distance to nearest reserve (any)", r4, main, "q1", "b1")
  ck("1", "Row 4 (national): + log distance to nearest reserve (any)", r4, main, "near", "nearest reserve (any)")
  ck("1", "Row 4 (West): + log distance to nearest reserve (any)", r4w, west, "q4", "b4")
  ck("1", "Row 4 (West): + log distance to nearest reserve (any)", r4w, west, "q1", "b1")
  ck("1", "Row 4 (West): + log distance to nearest reserve (any)", r4w, west, "near", "nearest reserve (any)")
  isq4 <- abs(X$km_any - X$km_q4) < 1e-9; stopifnot(all(isq4 == (X$any_cwb >= 65 & !is.na(X$any_cwb))))   # two ways, same answer
  qy("1", "share of main respondents whose nearest reserve (any) is a Q4 one", mean(isq4))
  qy("1", "main respondents whose nearest reserve (any) is a Q4 one", sum(isq4))
  qy("1", "main ridings whose nearest reserve (any) is a Q4 one", sum(abs(rid$km_any - rid$km_q4) < 1e-9))
  qy("1", "share of West respondents whose nearest reserve (any) is a Q4 one", mean(abs(XW$km_any - XW$km_q4) < 1e-9))
  qy("1", "share of West respondents whose nearest reserve (any) is a Q1 one", mean(abs(XW$km_any - XW$km_q1) < 1e-9))
  qy("1", "r(log any, log Q4), respondents", cor(X$near, X$q4)); qy("1", "r(log any, log Q1), respondents", cor(X$near, X$q1))
  qy("1", "r(log Q4, log Q1), respondents", cor(X$q4, X$q1))
  qy("1", "r(log any, log Q4), ridings", cor(rid$near, rid$q4))
  v3 <- vif3(as.matrix(X[, c("q4", "q1", "near")]))
  for (v in names(v3)) qy("1", paste0("VIF among the three log distances only (respondents): ", v), v3[[v]])
  Xf <- model.matrix(~ q4 + q1 + near + age + female + educ + born_canada + urban + factor(prov), X)[, -1]
  vf <- vif3(Xf)[c("q4", "q1", "near")]
  for (v in names(vf)) qy("1", paste0("VIF in the full row 4 design (controls and province dummies): ", v), vf[[v]])
  # placebo: nearest middle-quartile (Q2-Q3) community. (a) model q4/q1 + fc-based mid; (b) all three from fc
  qy("1", "r(log mid, log Q4), respondents", cor(X$mid, X$q4)); qy("1", "r(log mid, log any), respondents", cor(X$mid, X$near))
  qy("1", "share of main respondents whose nearest reserve (any, fc) is a middle-quartile one", mean(abs(X$km_mid - exp(X$near_fc) + 1) < 1e-6))
  pa <- fit("priv3", X, f_rhs(extra = "mid")); pb <- fit("priv3", X, f_rhs(d4 = "mid"))
  fa <- fit("priv3", X, f_rhs(d4 = "q4_fc", d1 = "q1_fc")); fb <- fit("priv3", X, f_rhs(d4 = "q4_fc", d1 = "q1_fc", extra = "mid"))
  fcc <- fit("priv3", X, f_rhs(d4 = "mid", d1 = "q1_fc"))
  ck("1", "Placebo (a): M1 + log distance to nearest middle-quartile community", pa, X, "q4", "b4", "q4, q1 from the model centroids; mid from fc")
  ck("1", "Placebo (a): M1 + log distance to nearest middle-quartile community", pa, X, "mid", "middle quartile (Q2-Q3)", "q4, q1 from the model centroids; mid from fc")
  ck("1", "Placebo (a): middle quartile in place of Q4", pb, X, "mid", "middle quartile (Q2-Q3)", "q1 from the model centroids; mid from fc")
  ck("1", "Placebo (b): M1 with all distances from fc", fa, X, "q4_fc", "b4", "all distances from fc (reference for (b))")
  ck("1", "Placebo (b): M1 (fc) + middle quartile", fb, X, "q4_fc", "b4", "all distances from fc")
  ck("1", "Placebo (b): M1 (fc) + middle quartile", fb, X, "mid", "middle quartile (Q2-Q3)", "all distances from fc")
  ck("1", "Placebo (b): middle quartile in place of Q4 (fc)", fcc, X, "mid", "middle quartile (Q2-Q3)", "all distances from fc")

  # ---- Item 2 (fix 11, M4): one slope or several ----
  X$region <- factor(ifelse(X$prov %in% 10:13, "Atlantic", ifelse(X$prov == 24, "Quebec", ifelse(X$prov == 35, "Ontario",
                     ifelse(X$prov %in% 46:48, "Prairies", "BC")))), c("Atlantic", "Quebec", "Ontario", "Prairies", "BC"))
  stopifnot(!anyNA(X$region))
  rhs_c <- paste(c("q1", ctl), collapse = " + ")
  mr <- feols(as.formula(paste("priv3 ~ i(region, q4) +", rhs_c, "| prov")), X, cluster = ~feduid)
  md0 <- feols(as.formula(paste("priv3 ~ q4 + i(region, q4, ref = 'Ontario') +", rhs_c, "| prov")), X, cluster = ~feduid)
  stopifnot(isTRUE(all.equal(fitted(mr), fitted(md0))), nobs(mr) == nrow(X))
  for (rg in levels(X$region)) { tn <- paste0("region::", rg, ":q4"); stopifnot(tn %in% names(coef(mr)))
    ck("2", "b4 by region (one model, province FE)", mr, X, tn, paste0("b4, ", rg), paste0("respondents ", sum(X$region == rg), "; ridings ", n_distinct(X$feduid[X$region == rg]))) }
  dn <- grep("^region::", names(coef(md0)), value = TRUE); stopifnot(length(dn) == 4)
  wd <- fixest::wald(md0, keep = "^region::", print = FALSE); stopifnot(wd$df1 == 4)
  Rb <- coef(md0)[dn]; Vd <- vcov(md0)[dn, dn]; Fm <- as.numeric(t(Rb) %*% solve(Vd) %*% Rb) / 4
  stopifnot(isTRUE(all.equal(Fm, wd$stat)))
  qy("2", "Wald F, equal b4 across the five regions", wd$stat); qy("2", "Wald df1", wd$df1); qy("2", "Wald df2", wd$df2); qy("2", "Wald p", wd$p)
  # 2026-12-15: the same model without Montreal and under scenario A (section 6), with Holm-adjusted p-values over the five
  # regional slopes of each run and the Wald test of equal slopes. Written to t08_regional_conditions.csv (Table A7).
  # The Main run must reproduce the slopes and the Wald F above.
  RG <- list()
  cat("\nRegional slopes of b4: main, without Montreal, scenario A (t08_regional_conditions.csv)\n")
  for (cn in c("Main", "(a) without Montreal", "(b) scenario A")) {
    dd <- if (cn == "(a) without Montreal") X %>% filter(montreal == 0) else X; tq4 <- if (cn == "(b) scenario A") "q4_A" else "q4"
    mc <- feols(as.formula(paste0("priv3 ~ i(region, ", tq4, ") + ", rhs_c, " | prov")), dd, cluster = ~feduid)
    tc <- paste0("region::", levels(X$region), ":", tq4); cc <- coeftable(mc)[tc, ]; c5 <- confint(mc)[tc, ]; dfc <- fixest::degrees_freedom(mc, "t")
    Rm <- cbind(-1, diag(4)); dc <- Rm %*% cc[, 1]; Fc <- as.numeric(t(dc) %*% solve(Rm %*% vcov(mc)[tc, tc] %*% t(Rm)) %*% dc) / 4
    if (cn == "Main") stopifnot(isTRUE(all.equal(unname(cc[, 1]), unname(coef(mr)[tc]))), isTRUE(all.equal(Fc, wd$stat)))
    cat("--", cn, ": N", nobs(mc), "; equal slopes: F(4,", dfc, ") =", round(Fc, 2), ", p =", signif(pf(Fc, 4, dfc, lower.tail = FALSE), 3), "\n")
    print(data.frame(region = levels(X$region), b = round(cc[, 1], 4), se = round(cc[, 2], 4), lo95 = round(c5[, 1], 4), hi95 = round(c5[, 2], 4),
                     p = signif(cc[, 4], 3), holm5 = signif(p.adjust(cc[, 4], "holm"), 3)), row.names = FALSE)
    # the same slopes with SEs clustered by nearest well-off community (the H3 verdict's clusters; scenario A: the 12 unscored included)
    dd$idc <- if (cn == "(b) scenario A") { ia <- c(i4, tr_idx); near_k(ia)$id[match(dd$feduid, fc$FEDUID)] } else dd$id4
    mk <- feols(as.formula(paste0("priv3 ~ i(region, ", tq4, ") + ", rhs_c, " | prov")), dd, cluster = ~idc)
    for (kl in c("riding", "nearest well-off community")) { mm <- if (kl == "riding") mc else mk
      ck_ <- coeftable(mm)[tc, ]; ci_ <- confint(mm)[tc, ]; df_ <- fixest::degrees_freedom(mm, "t"); dk <- Rm %*% ck_[, 1]
      Fk <- as.numeric(t(dk) %*% solve(Rm %*% vcov(mm)[tc, tc] %*% t(Rm)) %*% dk) / 4; stopifnot(isTRUE(all.equal(ck_[, 1], cc[, 1])))
      if (kl == "riding") stopifnot(isTRUE(all.equal(Fk, Fc)))
      clv <- if (kl == "riding") dd$feduid else dd$idc
      RG[[paste(cn, kl)]] <- data.frame(run = cn, cluster = kl, region = levels(X$region), b = ck_[, 1], se = ck_[, 2], lo95 = ci_[, 1], hi95 = ci_[, 2],
        p = ck_[, 4], holm5 = p.adjust(ck_[, 4], "holm"), respondents = as.vector(table(dd$region)), ridings = as.vector(tapply(dd$feduid, dd$region, n_distinct)),
        clusters_region = as.vector(tapply(clv, dd$region, n_distinct)), N = nobs(mm), clusters = n_distinct(clv),
        equal_slopes_F = Fk, df1 = 4, df2 = df_, equal_slopes_p = pf(Fk, 4, df_, lower.tail = FALSE)) } }
  RG <- bind_rows(RG); stopifnot(nrow(RG) == 30, !anyNA(RG))
  cat("-- The same slopes, SEs clustered by nearest well-off community\n")
  print(RG %>% filter(cluster != "riding") %>% transmute(run, region, b = round(b, 4), se = round(se, 4), lo95 = round(lo95, 4), hi95 = round(hi95, 4), p = signif(p, 3),
          holm5 = signif(holm5, 3), clusters_region, clusters, F = round(equal_slopes_F, 2), df2, F_p = signif(equal_slopes_p, 3)), row.names = FALSE)
  write.csv(RG, file.path(tab, "t08_regional_conditions.csv"), row.names = FALSE)
  for (pv in sort(unique(main$prov))) { dd <- main %>% filter(prov != pv); m <- fit("priv3", dd)
    ck("2", paste0("Leave one province out: without ", pv), m, dd, "q4", "b4", paste0("province dropped: ", pv, " (", sum(main$prov == pv), " respondents)")) }
  qc <- X %>% filter(prov == 24) %>% mutate(fr = as.numeric(lang == "French"))
  for (lg in c("French", "English")) { dd <- qc %>% filter(lang == lg); m <- fit("priv3", dd)
    ck("2", paste0("Quebec only, ", lg, " respondents"), m, dd, "q4", "b4", paste0("Montreal-riding respondents: ", sum(dd$montreal)))
    ck("2", paste0("Quebec only, ", lg, " respondents"), m, dd, "q1", "b1")
    qy("2", paste0("Quebec ", lg, " respondents"), nrow(dd)); qy("2", paste0("Quebec ", lg, " respondents in Montreal ridings"), sum(dd$montreal))
    qy("2", paste0("Quebec ", lg, " ridings"), n_distinct(dd$feduid)) }
  mq <- fit("priv3", qc); ck("2", "Quebec only, both languages", mq, qc, "q4", "b4")
  mqi <- fit("priv3", qc, f_rhs(extra = c("fr", "fr:q4", "fr:q1")))
  tq <- grep("^q4:fr$|^fr:q4$", names(coef(mqi)), value = TRUE); stopifnot(length(tq) == 1)
  ck("2", "Quebec only, pooled: French x distance", mqi, qc, tq, "French - English difference in b4", "both distances interacted with French; controls not")
  qy("2", "share of Quebec French respondents in Montreal ridings", mean(qc$montreal[qc$fr == 1]))
  qy("2", "share of Quebec English respondents in Montreal ridings", mean(qc$montreal[qc$fr == 0]))

  # ---- Item 3 (fix 16, M10): effective number of exposures ----
  qy("3", "distinct nearest Q4 communities, 334 main ridings", n_distinct(rid$id4))
  qy("3", "distinct nearest Q1 communities, 90 West ridings", n_distinct(ridW$id1))
  qy("3", "distinct nearest Q4 communities, 90 West ridings", n_distinct(ridW$id4))
  qy("3", "distinct nearest Q1 communities, 334 main ridings", n_distinct(rid$id1))
  # identity checks: (i) where v2's nearest reserve (any) is the Q4 one, its name against the fc-based nearest Q4;
  # (ii) elsewhere, an identity is uncertain when the margin to the second-nearest is under twice the centroid shift (a lower bound)
  sameq4 <- abs(rid$km_any - rid$km_q4) < 1e-9
  qy("3", "ridings where v2 nearest (any) is Q4: fc-based nearest Q4 has the same name", sum(res$CSDNAME[rid$id4[sameq4]] == rid$any_name[sameq4]))
  qy("3", "ridings where v2 nearest (any) is Q4", sum(sameq4))
  qy("3", "main ridings whose nearest-Q4 identity is uncertain (margin < 2 x shift)", sum(rid$mar4 < 2 * rid$shift))
  qy("3", "main respondents in those ridings", sum(X$mar4 < 2 * X$shift))
  qy("3", "West ridings whose nearest-Q1 identity is uncertain (margin < 2 x shift)", sum(ridW$mar1 < 2 * ridW$shift))
  qy("3", "West respondents in those ridings", sum(XW$mar1 < 2 * XW$shift))
  # between-riding regressions: riding means on the two distances, riding means of the controls, province FE; HC1 SEs
  bmean <- function(dd) dd %>% group_by(feduid, prov) %>% summarise(n = n(), across(all_of(c("priv3", "q4", "q1", ctl)), mean), .groups = "drop")
  B <- bmean(main); BW <- bmean(west); stopifnot(nrow(B) == 334, nrow(BW) == 90)
  bf <- as.formula(paste("priv3 ~", f_rhs(), "| prov"))
  bw <- feols(bf, B, weights = ~n, vcov = "hetero"); bu <- feols(bf, B, vcov = "hetero")
  bww <- feols(bf, BW, weights = ~n, vcov = "hetero"); buw <- feols(bf, BW, vcov = "hetero")
  ckb <- function(spec, m, data, term, label) { r <- ck("3", spec, m, data, term, label, "units are ridings; HC1 SEs", cl = "none (HC1)")
    CK[[length(CK)]]$ridings <<- nrow(data); CK[[length(CK)]]$N <<- nobs(m) }
  ckb("Between ridings, national, weighted by riding n", bw, B, "q4", "b4"); ckb("Between ridings, national, weighted by riding n", bw, B, "q1", "b1")
  ckb("Between ridings, national, unweighted", bu, B, "q4", "b4")
  ckb("Between ridings, West, weighted by riding n", bww, BW, "q1", "b1"); ckb("Between ridings, West, weighted by riding n", bww, BW, "q4", "b4")
  ckb("Between ridings, West, unweighted", buw, BW, "q1", "b1")
  # SEs clustered by nearest reserve (one robustness row; point estimates are M1's and M2's)
  m1r <- feols(as.formula(paste("priv3 ~", f_rhs(), "| prov")), X, cluster = ~id4)
  m2r <- feols(as.formula(paste("priv3 ~", f_rhs(), "| prov")), XW, cluster = ~id1)
  m2r4 <- feols(as.formula(paste("priv3 ~", f_rhs(), "| prov")), XW, cluster = ~id4)
  stopifnot(isTRUE(all.equal(coef(m1r), coef(M1))), isTRUE(all.equal(coef(m2r), coef(M2))))
  ckr <- function(spec, m, data, term, label, cv) { ck("3", spec, m, data, term, label, paste("clusters:", n_distinct(data[[cv]])), cl = cv)
    CK[[length(CK)]]$clusters <<- n_distinct(data[[cv]]) }
  ckr("M1, SEs clustered by nearest Q4 community", m1r, X, "q4", "b4", "id4")
  ckr("M2 (West), SEs clustered by nearest Q1 community", m2r, XW, "q1", "b1", "id1")
  ckr("M2 (West), SEs clustered by nearest Q1 community", m2r, XW, "q4", "b4 (Western)", "id1")
  ckr("M2 (West), SEs clustered by nearest Q4 community", m2r4, XW, "q4", "b4 (Western)", "id4")

  # ---- Item 4 (fix 17, M7): distance bins in place of both log distances; reference: 100 km or more ----
  brk <- c(0, 25, 50, 100, Inf); bl <- c("0-25", "25-50", "50-100", "100+")
  binit <- function(dd) dd %>% mutate(bin4 = relevel(cut(km_q4, brk, bl, right = FALSE), "100+"), bin1 = relevel(cut(km_q1, brk, bl, right = FALSE), "100+"))
  XB <- binit(main); XBW <- binit(west); stopifnot(!anyNA(XB$bin4), !anyNA(XB$bin1))
  bfm <- as.formula(paste("priv3 ~ bin4 + bin1 +", paste(ctl, collapse = " + "), "| prov"))
  mb1 <- feols(bfm, XB, cluster = ~feduid); mb2 <- feols(bfm, XBW, cluster = ~feduid)
  for (s in list(list(mb1, XB, "M1 (national), distances in bins"), list(mb2, XBW, "M2 (West), distances in bins")))
    for (bv in c("bin4", "bin1")) for (lv in bl[1:3]) { tn <- paste0(bv, lv); dd <- s[[2]]; stopifnot(tn %in% names(coef(s[[1]])))
      ck("4", s[[3]], s[[1]], dd, tn, paste0(if (bv == "bin4") "Q4 " else "Q1 ", lv, " km (vs 100+)"),
         paste0("respondents ", sum(dd[[bv]] == lv), "; ridings ", n_distinct(dd$feduid[dd[[bv]] == lv]))) }
  for (s in list(list(XB, "national"), list(XBW, "West"))) for (bv in c("bin4", "bin1")) for (lv in bl) {
    qy("4", paste0(s[[2]], " ", if (bv == "bin4") "Q4" else "Q1", " bin ", lv, ": respondents"), sum(s[[1]][[bv]] == lv))
    qy("4", paste0(s[[2]], " ", if (bv == "bin4") "Q4" else "Q1", " bin ", lv, ": ridings"), n_distinct(s[[1]]$feduid[s[[1]][[bv]] == lv])) }

  # ---- Item 5 (fix 18, M9): the West model with Manitoba ----
  wm <- main %>% filter(prov %in% c(46, 47, 48, 59)); mwm <- fit("priv3", wm)
  w0 <- main %>% filter(prov %in% c(47, 48, 59)); mw0 <- fit("priv3", w0)
  stopifnot(isTRUE(all.equal(coef(mw0), coef(M2))), isTRUE(all.equal(se(mw0), se(M2))))      # same code without Manitoba = M2
  ck("5", "M2 with Manitoba (MB, SK, AB, BC)", mwm, wm, "q1", "b1"); ck("5", "M2 with Manitoba (MB, SK, AB, BC)", mwm, wm, "q4", "b4 (Western)")
  for (pv in c(46, 47, 48, 59)) { qy("5", paste0("SD of log Q1 distance, respondents, province ", pv), sd(main$q1[main$prov == pv]))
    qy("5", paste0("SD of log Q1 distance, ridings, province ", pv), sd(rid$q1[rid$prov == pv]))
    qy("5", paste0("median km to nearest Q1, respondents, province ", pv), median(main$km_q1[main$prov == pv])) }
  qy("5", "Manitoba respondents", sum(wm$prov == 46)); qy("5", "Manitoba ridings", n_distinct(wm$feduid[wm$prov == 46]))

  # ---- Item 6 (fix 20, m8): row 2 with cluster-robust SEs (quasi-demeaning of the random-intercept GLS estimator) ----
  ml_cr <- function(m, dd, label) {
    Xm <- lme4::getME(m, "X"); y <- lme4::getME(m, "y"); gr <- lme4::getME(m, "flist")[[1]]
    su2 <- as.numeric(lme4::VarCorr(m)[[1]]); se2 <- sigma(m)^2; ng <- table(gr)[as.character(gr)]
    th <- as.numeric(1 - sqrt(se2 / (se2 + ng * su2)))
    gm <- function(z) as.matrix(rowsum(as.matrix(z), gr) / as.numeric(table(gr)))[as.character(gr), , drop = FALSE]
    Xt <- Xm - th * gm(Xm); yt <- y - th * as.numeric(gm(y))
    lf <- lm(yt ~ Xt - 1); b <- setNames(coef(lf), colnames(Xm))
    stopifnot(max(abs(b - lme4::fixef(m)[colnames(Xm)])) < 1e-6)     # reproduces lmer's fixed effects
    V <- sandwich::vcovCL(lf, cluster = gr, type = "HC1"); dimnames(V) <- list(colnames(Xm), colnames(Xm))
    G <- length(unique(gr)); list(b = b, V = V, G = G, theta = th, ratio = se2 / su2) }
  cr1 <- ml_cr(ml1, main); cr2 <- ml_cr(ml2, west)
  crow <- function(cr, term, lab, dd, spec) { b <- cr$b[[term]]; s <- sqrt(cr$V[term, term]); df <- cr$G - 1
    CK[[length(CK) + 1]] <<- data.frame(term = lab, b = b, se = s, p = 2 * pt(-abs(b / s), df), lo95 = b - qt(.975, df) * s,
      hi95 = b + qt(.975, df) * s, lo90 = b - qt(.95, df) * s, hi90 = b + qt(.95, df) * s, N = nrow(dd), ridings = cr$G,
      item = "6", spec = spec, note = "lme4::lmer REML estimates; CR1 by riding via quasi-demeaning; t(ridings - 1) intervals", cluster = "riding", clusters = cr$G) }
  crow(cr1, "q4", "b4", main, "Row 2, multilevel, cluster-robust SEs (national)"); crow(cr1, "q1", "b1", main, "Row 2, multilevel, cluster-robust SEs (national)")
  crow(cr2, "q1", "b1", west, "Row 2, multilevel, cluster-robust SEs (West)"); crow(cr2, "q4", "b4 (Western)", west, "Row 2, multilevel, cluster-robust SEs (West)")
  stopifnot(isTRUE(all.equal(cr1$b[["q4"]], rob$b[rob$row == 2 & rob$term == "b4"])), isTRUE(all.equal(cr2$b[["q1"]], rob$b[rob$row == 2 & rob$term == "b1"])))
  qy("6", "row 2 model-based SE of b4 (as in t2)", rob$se[rob$row == 2 & rob$term == "b4"])
  qy("6", "row 2 model-based SE of b1 (as in t2)", rob$se[rob$row == 2 & rob$term == "b1"])
  qy("6", "national: residual variance / riding-intercept variance", cr1$ratio)
  qy("6", "national: mean respondents per riding", nrow(main) / 334); qy("6", "national: median respondents per riding", median(B$n))
  qy("6", "national: theta (share of the riding mean removed), median", median(cr1$theta)); qy("6", "national: theta min", min(cr1$theta)); qy("6", "national: theta max", max(cr1$theta))
  # why it moves: the random-intercept estimator weights ridings by 1 / (s2u + s2e / n), almost equally; OLS by n
  su2 <- as.numeric(lme4::VarCorr(ml1)[[1]]); se2 <- sigma(ml1)^2
  bre <- feols(bf, B %>% mutate(wre = 1 / (su2 + se2 / n)), weights = ~wre, vcov = "hetero")
  ckb("Between ridings, national, random-intercept weights 1/(s2u + s2e/n)", bre, B, "q4", "b4")
  qy("6", "share of main respondents in the 34 Montreal ridings", mean(main$montreal))
  qy("6", "share of total random-intercept weight on the 34 Montreal ridings", with(B %>% mutate(wre = 1 / (su2 + se2 / n)), sum(wre[feduid %in% geo$feduid[geo$montreal == 1]]) / sum(wre)))
  qy("6", "mean respondents per Montreal riding", mean(B$n[B$feduid %in% geo$feduid[geo$montreal == 1]]))

  # ---- Item 7 (fix 26, m6): Holm-adjusted p-values for the three patterns, from the stored p-values ----
  pf <- rob$p[rob$row == 13 & rob$spec == "M1, French respondents" & rob$term == "b4"]
  pu <- unname(u4[3]); pw <- key$p[key$model == "M2" & grepl("^b4", key$term)]
  stopifnot(length(pf) == 1, length(pw) == 1)
  ph <- p.adjust(c(pf, pu, pw), "holm")
  qy("7", "French b4 (row 13): p", pf); qy("7", "French b4 (row 13): Holm p", ph[1])
  qy("7", "urban slope of b4 (row 14): p", pu); qy("7", "urban slope of b4 (row 14): Holm p", ph[2])
  qy("7", "Western b4 (M2): p", pw); qy("7", "Western b4 (M2): Holm p", ph[3])

  # ---- Item 8 (fix 10, M3/M9): power and the band, reporting only ----
  k4 <- key %>% filter(model == "M1", grepl("^b4", term)); k1 <- key %>% filter(model == "M2", grepl("^b1", term))
  d1 <- fixest::degrees_freedom(M1, "t"); d2 <- fixest::degrees_freedom(M2, "t")
  mde4 <- (qt(.975, d1) + qt(.80, d1)) * k4$se; mde1 <- (qt(.975, d2) + qt(.80, d2)) * k1$se
  # log only (2026-12-15, batch 3): the same formula with the SEs clustered by nearest reserve (df = clusters - 1)
  dr4 <- fixest::degrees_freedom(m1r, "t"); dr1 <- n_distinct(XW$id1) - 1
  cat("\nMDE with reserve-clustered SEs (log only): b4 (M1)", round((qt(.975, dr4) + qt(.80, dr4)) * se(m1r)[["q4"]], 4), "df", dr4,
      "; b1 (M2, West)", round((qt(.975, dr1) + qt(.80, dr1)) * CK[[which(sapply(CK, function(r) r$spec == "M2 (West), SEs clustered by nearest Q1 community" && r$term == "b1"))]]$se, 4), "df", dr1, "\n")
  qy("8", "MDE (80% power, two-sided .05) for b4 (M1), per log unit", mde4); qy("8", "SE of b4 (M1)", k4$se)
  qy("8", "MDE for b1 (M2, West), per log unit", mde1); qy("8", "SE of b1 (M2)", k1$se)
  rg4 <- range(rid$q4); rg1 <- range(ridW$q1)
  qy("8", "log Q4 distance, nearest riding", rg4[1]); qy("8", "log Q4 distance, farthest riding", rg4[2])
  qy("8", "km to Q4, nearest riding", min(rid$km_q4)); qy("8", "km to Q4, farthest riding", max(rid$km_q4))
  qy("8", "band (.027) x log range: predicted difference nearest vs farthest riding", BAND * diff(rg4))
  qy("8", "MDE b4 x log range", mde4 * diff(rg4))
  qy("8", "band x interquartile range of log Q4 (respondents)", BAND * diff(quantile(main$q4, c(.25, .75))))
  qy("8", "West log Q1 distance, nearest riding", rg1[1]); qy("8", "West log Q1 distance, farthest riding", rg1[2])
  qy("8", "West km to Q1, nearest riding", min(ridW$km_q1)); qy("8", "West km to Q1, farthest riding", max(ridW$km_q1))
  qy("8", "MDE b1 x West log range", mde1 * diff(rg1))
  qy("8", "West b1 90% CI, lower", k1$lo90); qy("8", "West b1 90% CI, upper", k1$hi90)
  qy("8", "West b1 90% CI inside +-.027 (1 = yes)", as.numeric(k1$lo90 >= -BAND & k1$hi90 <= BAND))

  # ---- assemble, rules for information, write ----
  CKd <- bind_rows(CK)
  CKd$rule <- NA_character_
  isb4 <- CKd$term == "b4"; isb1 <- CKd$term == "b1"
  CKd$rule[isb4] <- mapply(rule_b4, CKd$lo95[isb4], CKd$hi95[isb4], CKd$lo90[isb4], CKd$hi90[isb4])
  CKd$rule[isb1] <- mapply(rule_b1, CKd$lo95[isb1], CKd$hi95[isb1])
  CKd <- CKd %>% select(item, spec, term, b, se, p, lo95, hi95, lo90, hi90, N, ridings, cluster, clusters, rule, note)
  QYd <- bind_rows(QY)
  op <- options(width = 250)
  print(CKd %>% mutate(across(c(b, se, lo95, hi95, lo90, hi90), ~round(.x, 4)), p = signif(p, 3)), row.names = FALSE)
  print(QYd %>% filter(!is.na(value)) %>% mutate(value = signif(value, 5)), row.names = FALSE)
  options(op)
  write.csv(CKd, file.path(tab, "t07_review_checks.csv"), row.names = FALSE)
  write.csv(QYd %>% filter(!is.na(value)), file.path(tab, "t07_review_quantities.csv"), row.names = FALSE)
  cat("Self-checks passed: row 4 refit = t04 row 4; the region model's two parametrisations fit identically and the Wald F matches by hand;",
      "reserve-clustered fits have M1's and M2's coefficients; the West code without Manitoba = M2; quasi-demeaning reproduces lmer's fixed effects.\n")
})

# Remaining checks of station 8 (2026-12-15, batch 5): fixes 15, 23 and 24 of stations/08_review_and_journal.md §3 (fix 21, another
# CES wave, needs no run: no file in reach carries the items). Reporting only: no verdict, main model or earlier table changes.
# Everything is computed inside local(), with no random draws. Writes t09_remaining_checks.csv (coefficients) and
# t10_remaining_quantities.csv (every other number). Choices fixed before the runs: the covariates of item 9 (Indigenous share, log density,
# log median income), the placebo item of item 10 (pes21_hostile4) and the controls of the attrition logit (no urban: it is a PES item).
hr("Remaining checks of station 8 (2026-12-15, batch 5)")
local({
  CK <- list(); QY <- list()
  i4 <- which(!is.na(res$CWB) & res$CWB >= 65); i1 <- which(!is.na(res$CWB) & res$CWB <= 50)      # nearest-reserve identities, as in t07
  ids <- data.frame(feduid = fc$FEDUID, id4 = i4[apply(D[, i4], 1, which.min)], id1 = i1[apply(D[, i1], 1, which.min)])
  # one coefficient, with riding clusters or with clusters by nearest reserve (same estimate, other SE)
  ck <- function(item, spec, m, data, term, label, note = "", cl = "feduid") {
    stopifnot(term %in% names(coef(m))); if (cl != "feduid") m <- summary(m, cluster = data[[cl]][obs(m)])
    r <- row_of(m, data, term, label); r$item <- item; r$spec <- spec; r$note <- note
    r$cluster <- c(feduid = "riding", id4 = "nearest well-off community", id1 = "nearest poor community")[[cl]]
    r$clusters <- n_distinct(data[[cl]][obs(m)]); CK[[length(CK) + 1]] <<- r; invisible(r) }
  ck4 <- function(item, spec, m, data, term = "q4", label = "b4", note = "") for (k in c("feduid", "id4")) ck(item, spec, m, data, term, label, note, k)
  ck1 <- function(item, spec, m, data, term = "q1", label = "b1", note = "") for (k in c("feduid", "id1")) ck(item, spec, m, data, term, label, note, k)
  qy <- function(item, quantity, value) QY[[length(QY) + 1]] <<- data.frame(item = item, quantity = quantity, value = as.numeric(value))

  # ---- data: d keeps the row order of ad (its filter drops no one: ad already excludes Indigenous respondents) ----
  stopifnot(nrow(d) == nrow(ad), all(d$feduid == as.numeric(ad$feduid)), isTRUE(all.equal(d$age, as.numeric(ad$cps21_age))))
  A <- d
  A$stay <- as.numeric(!is.na(ad$pes21_consent)); stopifnot(all(A$stay[!is.na(A$favors_raw) | !is.na(A$urban)] == 1))
  A$women <- { x <- zap_labels(ad$pes21_hostile4); x[x == 6] <- NA; (x - 1) / 4 }                # agree = 1, as item 1 of the scale
  cx <- read.csv("data-clean/riding_context_2021.csv"); cx <- cx[match(geo$feduid, cx$FEDUID), ]; stopifnot(!anyNA(cx$FEDUID), all(v2$FEDUID == geo$feduid))
  gx <- geo %>% left_join(ids, by = "feduid") %>% mutate(indshare = cx$indig_share, logdens = log(cx$pop21 / v2$LANDAREA), loginc = log(cx$med_hh_inc))
  P <- A %>% inner_join(gx, by = "feduid")
  X <- P %>% filter(!is.na(priv3), complete.cases(across(all_of(ctl)))); stopifnot(nrow(X) == nrow(main), all(X$priv3 == main$priv3), all(X$feduid == main$feduid))
  XW <- X %>% filter(prov %in% c(47, 48, 59)); stopifnot(nrow(XW) == nrow(west)); cv <- c("indshare", "logdens", "loginc"); stopifnot(!anyNA(X[, cv]))
  # self-check: this path gives M1 with both clusterings as already reported (t07)
  m1 <- fit("priv3", X); r7 <- read.csv(file.path(tab, "t07_review_checks.csv")) %>% filter(spec == "M1, SEs clustered by nearest Q4 community", term == "b4")
  ck4("0", "M1, for reference", m1, X); ck1("0", "M2 (West), for reference", fit("priv3", XW), XW)
  stopifnot(isTRUE(all.equal(coef(m1), coef(M1))), isTRUE(all.equal(CK[[1]]$se, se(M1)[["q4"]])), isTRUE(all.equal(CK[[2]]$se, r7$se)), CK[[2]]$clusters == r7$clusters)

  # ---- Item 9 (fix 15, M8): which controls move b4, and the riding's census context ----
  m0 <- fit("priv3", X, f_rhs(controls = NULL)); stopifnot(isTRUE(all.equal(coef(m0)[["q4"]], rob$b[rob$row == 11 & rob$term == "b4"])))
  ck4("9", "No controls (row 11)", m0, X)
  for (k in ctl) { ck("9", paste0("Row 11 + ", k, " only"), fit("priv3", X, f_rhs(controls = k)), X, "q4", "b4")
    ck("9", paste0("M1 without ", k), fit("priv3", X, f_rhs(controls = setdiff(ctl, k))), X, "q4", "b4") }
  # exact split of the change (omitted-variable formula): b4(row 11) - b4(M1) = sum over controls of coefficient in M1 x slope of the control on q4
  dl <- sapply(ctl, function(k) coef(m1)[[k]] * coef(fit(k, X, f_rhs(controls = NULL)))[["q4"]])
  stopifnot(isTRUE(all.equal(sum(dl), coef(m0)[["q4"]] - coef(m1)[["q4"]])))
  qy("9", "change in b4 from row 11 to M1", -sum(dl))
  for (k in ctl) { qy("9", paste0("part of that change due to ", k), -dl[[k]]); qy("9", paste0("coefficient of ", k, " in M1"), coef(m1)[[k]])
    qy("9", paste0("slope of ", k, " on log Q4 distance (with log Q1 distance and province FE)"), coef(fit(k, X, f_rhs(controls = NULL)))[["q4"]]) }
  mc1 <- fit("priv3", X, f_rhs(extra = cv)); mc2 <- fit("priv3", XW, f_rhs(extra = cv))
  ck4("9", "M1 + riding census covariates", mc1, X); ck("9", "M1 + riding census covariates", mc1, X, "q1", "b1")
  for (k in cv) ck("9", "M1 + riding census covariates", mc1, X, k, k)
  ck1("9", "M2 (West) + riding census covariates", mc2, XW); ck4("9", "M2 (West) + riding census covariates", mc2, XW, label = "b4 (Western)")
  for (k in cv) ck4("9", paste0("M1 + ", k, " only"), fit("priv3", X, f_rhs(extra = k)), X)
  # the census row under the two conditions every pattern went through (section 6), nationally and by region (as t08), with both
  # clusterings (scenario A: the 12 unscored communities are in the nearest well-off set). Added after the row above met the H1a rule.
  rg <- function(p) factor(ifelse(p %in% 10:13, "Atlantic", ifelse(p == 24, "Quebec", ifelse(p == 35, "Ontario", ifelse(p %in% 46:48, "Prairies", "BC")))), c("Atlantic", "Quebec", "Ontario", "Prairies", "BC"))
  X$region <- rg(X$prov); iA <- c(i4, tr_idx); X$id4_A <- iA[apply(D[, iA], 1, which.min)][match(X$feduid, fc$FEDUID)]; XW$id4_A <- X$id4_A[match(XW$feduid, X$feduid)]
  slopes <- function(y, data, t4, extra, nm, item) {                     # regional slopes and the Wald test of equal slopes, both clusterings
    m <- feols(as.formula(paste0(y, " ~ i(region, ", t4, ") + ", paste(c("q1", ctl, extra), collapse = " + "), " | prov")), data, cluster = ~feduid)
    tn <- paste0("region::", levels(data$region), ":", t4); Rm <- cbind(-1, diag(4))
    for (j in seq_along(tn)) ck4(item, nm, m, data, tn[j], paste0("b4, ", levels(data$region)[j]))
    for (k in c("feduid", "id4")) { ms <- summary(m, cluster = data[[k]][obs(m)]); dk <- Rm %*% coef(ms)[tn]; kl <- c(feduid = "riding", id4 = "nearest-reserve")[[k]]
      Fk <- as.numeric(t(dk) %*% solve(Rm %*% vcov(ms)[tn, tn] %*% t(Rm)) %*% dk) / 4; df2 <- fixest::degrees_freedom(ms, "t")
      qy(item, paste0(nm, ": F, equal slopes, ", kl, " clusters"), Fk); qy(item, paste0(nm, ": df2, ", kl, " clusters"), df2); qy(item, paste0(nm, ": p, ", kl, " clusters"), pf(Fk, 4, df2, lower.tail = FALSE))
      for (j in seq_along(tn)) qy(item, paste0(nm, ": Holm p over the five, ", levels(data$region)[j], ", ", kl, " clusters"), p.adjust(coeftable(ms)[tn, 4], "holm")[[j]]) } }
  for (cn in c("main", "without Montreal", "scenario A")) { t4 <- if (cn == "scenario A") "q4_A" else "q4"
    dd <- if (cn == "without Montreal") X %>% filter(montreal == 0) else X; if (cn == "scenario A") dd$id4 <- dd$id4_A
    if (cn != "main") ck4("9", paste0("M1 + riding census covariates, ", cn), fit("priv3", dd, f_rhs(d4 = t4, extra = cv)), dd, t4)
    slopes("priv3", dd, t4, cv, paste0("M1 + riding census covariates by region, ", cn), "9") }
  t8 <- read.csv(file.path(tab, "t08_regional_conditions.csv")) %>% filter(run == "Main", cluster == "riding"); n0 <- length(CK); q0 <- length(QY)
  slopes("priv3", X, "q4", NULL, "check", "9"); z <- bind_rows(CK[(n0 + 1):length(CK)]) %>% filter(cluster == "riding")      # same function without the covariates = t08
  stopifnot(isTRUE(all.equal(z$b, t8$b)), isTRUE(all.equal(z$se, t8$se)), isTRUE(all.equal(QY[[q0 + 1]]$value, t8$equal_slopes_F[1]))); CK <- CK[1:n0]; QY <- QY[1:q0]
  # which covariate moves the regional slopes, and how closely density follows the well-off distance within each region
  for (k in cv) slopes("priv3", X, "q4", k, paste0("M1 + ", k, " only, by region"), "9")
  for (g in levels(X$region)) { r_ <- X %>% filter(region == g) %>% distinct(feduid, .keep_all = TRUE)
    qy("9", paste0("r(log Q4 distance, log density), ridings, ", g), cor(r_$q4, r_$logdens)); qy("9", paste0("ridings, ", g), nrow(r_)) }
  # British Columbia on its own, where the density slope is not borrowed from the other regions
  bc <- X %>% filter(prov == 59); for (e in list(NULL, "logdens", cv)) { m <- fit("priv3", bc, f_rhs(extra = e)); nm <- paste0("British Columbia only", if (length(e)) paste0(" + ", paste(e, collapse = ", ")))
    ck4("9", nm, m, bc, label = "b4, BC"); if ("logdens" %in% e) ck4("9", nm, m, bc, "logdens", "log density, BC") }
  # the census row with one density slope per region (i(region, logdens)) instead of a common one, nationally and by region, same three conditions
  ckd <- c("i(region, logdens)", "indshare", "loginc")
  for (cn in c("main", "without Montreal", "scenario A")) { t4 <- if (cn == "scenario A") "q4_A" else "q4"
    dd <- if (cn == "without Montreal") X %>% filter(montreal == 0) else X; if (cn == "scenario A") dd$id4 <- dd$id4_A
    m <- fit("priv3", dd, f_rhs(d4 = t4, extra = ckd)); ck4("9", paste0("M1 + census covariates, density slope by region, ", cn), m, dd, t4)
    if (cn == "main") for (g in levels(dd$region)) ck("9", "M1 + census covariates, density slope by region, main", m, dd, paste0("region::", g, ":logdens"), paste0("log density, ", g))
    slopes("priv3", dd, t4, ckd, paste0("Regional b4 with regional density slopes, ", cn), "9") }
  wA <- XW; wA$id4 <- wA$id4_A; ck4("9", "M2 (West) + riding census covariates, scenario A", fit("priv3", wA, f_rhs(d4 = "q4_A", extra = cv)), wA, "q4_A", "b4 (Western)")
  mr1 <- fit("priv3", X, f_rhs(extra = c("near", cv))); ck4("9", "Row 4 + riding census covariates", mr1, X); ck("9", "Row 4 + riding census covariates", mr1, X, "near", "nearest reserve (any)")
  rd <- X %>% distinct(feduid, .keep_all = TRUE)
  for (k in cv) { qy("9", paste0("r(log Q4 distance, ", k, "), ridings"), cor(rd$q4, rd[[k]])); qy("9", paste0("r(log Q1 distance, ", k, "), ridings"), cor(rd$q1, rd[[k]])) }
  qy("9", "median Indigenous share, ridings", median(rd$indshare)); qy("9", "largest Indigenous share, ridings", max(rd$indshare))

  # ---- Item 10 (fix 23, M11): born in Canada against immigrants; placebo outcome ----
  for (s in list(list("M1 x born in Canada", "urb0", NULL), list("M1 x born in Canada, both distances interacted", "urb1", "born_canada:q1"))) {
    m <- fit("priv3", X, f_rhs(extra = c("born_canada:q4", s[[3]]))); ti <- grep("^q4:born_canada$|^born_canada:q4$", names(coef(m)), value = TRUE); stopifnot(length(ti) == 1)
    ck4("10", s[[1]], m, X, "q4", "b4, immigrants"); ck4("10", s[[1]], m, X, ti, "difference in b4, born in Canada - immigrants")
    # the born-in-Canada slope and its SE: the same model with the dummy reversed
    Z <- X %>% mutate(immig = 1 - born_canada); e2 <- if (is.null(s[[3]])) "immig:q4" else c("immig:q4", "immig:q1")
    mz <- fit("priv3", Z, f_rhs(controls = c("age", "female", "educ", "immig", "urban"), extra = e2)); stopifnot(isTRUE(all.equal(fitted(mz), fitted(m))))
    ck4("10", s[[1]], mz, Z, "q4", "b4, born in Canada")
    if (s[[2]] == "urb0") for (k in c("feduid", "id4")) { w <- fixest::wald(summary(m, cluster = X[[k]][obs(m)]), keep = ti, print = FALSE); kl <- c(feduid = "riding", id4 = "nearest-reserve")[[k]]
      qy("10", paste0("Wald F, born in Canada x b4, ", kl, " clusters"), w$stat); qy("10", paste0("Wald df2, ", kl, " clusters"), w$df2); qy("10", paste0("Wald p, ", kl, " clusters"), w$p) } }
  qy("10", "main respondents born in Canada", sum(X$born_canada == 1)); qy("10", "main respondents not born in Canada", sum(X$born_canada == 0))
  qy("10", "ridings with at least one immigrant respondent", n_distinct(X$feduid[X$born_canada == 0]))
  Y <- X %>% filter(!is.na(women)); YW <- Y %>% filter(prov %in% c(47, 48, 59)); Y$gap <- Y$priv3 - Y$women
  mp <- fit("women", Y); ck4("10", "Placebo outcome: women exaggerate problems at work (national)", mp, Y); ck1("10", "Placebo outcome: women exaggerate problems at work (national)", mp, Y, label = "b1 (national)")
  ck4("10", "Resentment on the placebo's respondents", fit("priv3", Y), Y); ck4("10", "Resentment minus placebo, same respondents", fit("gap", Y), Y, label = "difference in b4, resentment - placebo")
  mpw <- fit("women", YW); ck1("10", "Placebo outcome, West", mpw, YW); ck4("10", "Placebo outcome, West", mpw, YW, label = "b4 (Western)")
  qy("10", "placebo respondents", nrow(Y)); qy("10", "placebo mean", mean(Y$women)); qy("10", "placebo SD", sd(Y$women)); qy("10", "r(placebo, resentment)", cor(Y$women, Y$priv3))
  # the placebo by region: does the lead pattern (t08) appear for a group unrelated to reserves?
  Y$region <- rg(Y$prov)
  for (y in c("women", "priv3", "gap")) slopes(y, Y, "q4", NULL, c(women = "Placebo outcome by region", priv3 = "Resentment by region, the placebo's respondents", gap = "Resentment minus placebo by region")[[y]], "10")
  ck4("10", "Placebo outcome + riding census covariates", fit("women", Y, f_rhs(extra = cv)), Y); ck4("10", "Resentment minus placebo + riding census covariates", fit("gap", Y, f_rhs(extra = cv)), Y, label = "difference in b4, resentment - placebo")

  # ---- Item 11 (fix 24, m11, M6): coding checks ----
  dv <- zap_labels(readRDS("data-clean/ces2021_dv.rds")$cps21_vismin_4)
  qy("11", "CES respondents before the exclusion", length(dv)); qy("11", "of these, selected 'Indigenous' (excluded)", sum(dv == 1)); qy("11", "left as non-Indigenous", sum(dv != 1)); stopifnot(sum(dv != 1) == nrow(ad))
  it <- c(favors = "item 1 (special favours)", deserve = "item 2 (less than deserved)", colon = "item 3 (colonialism; French: social and economic conditions)")
  for (lg in c("all", "English", "French")) { I <- X[if (lg == "all") rep(TRUE, nrow(X)) else X$lang == lg, names(it)]; f1 <- psych::fa(I, nfactors = 1, fm = "ml")
    qy("11", paste0(lg, ": respondents"), nrow(I)); qy("11", paste0(lg, ": raw alpha"), psych::alpha(I)$total$raw_alpha); qy("11", paste0(lg, ": first eigenvalue"), f1$e.values[1]); qy("11", paste0(lg, ": second eigenvalue"), f1$e.values[2])
    qy("11", paste0(lg, ": mean of the scale"), mean(rowMeans(I)))
    for (k in names(it)) qy("11", paste0(lg, ": loading, ", it[[k]]), abs(f1$loadings[k, 1])) }
  # attrition: staying for the PES on the two distances, CPS controls and province FE (logit)
  cc <- setdiff(ctl, "urban"); S <- P %>% filter(complete.cases(across(all_of(cc))))
  fl <- as.formula(paste("stay ~ q4 + q1 +", paste(cc, collapse = " + "), "| prov")); ml <- feglm(fl, S, family = binomial("logit"), cluster = ~feduid); stopifnot(nobs(ml) == nrow(S))
  ck4("11", "Staying for the post-election wave (logit, log-odds)", ml, S, "q4", "log Q4 distance"); ck1("11", "Staying for the post-election wave (logit, log-odds)", ml, S, "q1", "log Q1 distance")
  ph <- fitted(ml); ame <- mean(ph * (1 - ph)); qy("11", "respondents in the attrition model", nrow(S)); qy("11", "share who stayed", mean(S$stay)); qy("11", "ridings in the attrition model", n_distinct(S$feduid))
  for (k in c("q4", "q1")) { qy("11", paste0("average marginal effect on staying, log ", toupper(k), " distance"), ame * coef(ml)[[k]])
    qy("11", paste0("average marginal effect x interquartile range of log ", toupper(k), " distance"), ame * coef(ml)[[k]] * diff(quantile(S[[k]], c(.25, .75)))) }
  # age and education as categories
  Xc <- X %>% mutate(ageb = cut(age, c(17, 24, 34, 44, 54, 64, Inf)), edb = factor(educ)); XcW <- Xc %>% filter(prov %in% c(47, 48, 59)); stopifnot(!anyNA(Xc$ageb))
  rc_ <- f_rhs(controls = c("ageb", "female", "edb", "born_canada", "urban"))
  ck4("11", "M1, age in six bands and education in eleven categories", fit("priv3", Xc, rc_), Xc); ck1("11", "M2 (West), age in six bands and education in eleven categories", fit("priv3", XcW, rc_), XcW)
  TT <- X$therm_raw[!is.na(X$therm_raw)]; stopifnot(length(TT) == nrow(therm)); qy("11", "thermometer respondents", length(TT)); qy("11", "thermometer: share at exactly 50", mean(TT == 50)); qy("11", "thermometer: share at 100", mean(TT == 100))
  hp <- sort(table(TT), decreasing = TRUE); qy("11", "thermometer: most frequent value", as.numeric(names(hp)[1])); qy("11", "thermometer: second most frequent value", as.numeric(names(hp)[2])); qy("11", "thermometer: share at the second most frequent value", hp[[2]] / length(TT))
  H <- X %>% filter(!is.na(therm_cold), therm_raw != 50); ck4("11", "M3 without the respondents at 50", fit("therm_cold", H), H, note = "conditions on the outcome: a look at the heap, not an estimate of b4")

  # ---- assemble, rules for information, write ----
  K <- bind_rows(CK); K$rule <- NA_character_; pr <- grepl("Placebo|thermometer|M3|Staying", K$spec)
  a <- K$term %in% c("b4") & !pr; K$rule[a] <- mapply(rule_b4, K$lo95[a], K$hi95[a], K$lo90[a], K$hi90[a]); b <- K$term == "b1" & !pr; K$rule[b] <- mapply(rule_b1, K$lo95[b], K$hi95[b])
  K <- K %>% select(item, spec, term, b, se, p, lo95, hi95, lo90, hi90, N, ridings, cluster, clusters, rule, note); Q <- bind_rows(QY); stopifnot(!anyNA(Q$value), !anyNA(K$b), !anyNA(K$se))
  op <- options(width = 250)
  print(K %>% mutate(across(c(b, se, lo95, hi95, lo90, hi90), ~round(.x, 4)), p = signif(p, 3)), row.names = FALSE); print(Q %>% mutate(value = signif(value, 5)), row.names = FALSE); options(op)
  write.csv(K, file.path(tab, "t09_remaining_checks.csv"), row.names = FALSE); write.csv(Q, file.path(tab, "t10_remaining_quantities.csv"), row.names = FALSE)
  cat("Self-checks passed: M1 under both clusterings = t01 and t07; row 11 = t04; the controls' parts add up to the change in b4; the reversed nativity dummy gives the same fit.\n")
})

# ---- 10. Figures (grayscale, style of u01-u12) ------------------------------------------------------------
theme_set(theme_classic(base_size = 10) + theme(strip.background = element_blank(), strip.text = element_text(face = "bold"),
                                                plot.caption = element_text(hjust = 0, size = 8),
                                                plot.caption.position = "plot", plot.title.position = "plot"))
wrap <- function(x, w = 105) paste(strwrap(x, width = w), collapse = "\n")
save <- function(p, name, w = 6.5, h = 3.6, dev = NULL) {   # dev = cairo_pdf for a label with a Greek letter (u13)
  ggsave(file.path(out, paste0(name, ".pdf")), p, width = w, height = h, device = dev)
  ggsave(file.path(out, paste0(name, ".png")), p, width = w, height = h, dpi = 300); cat("wrote", name, "\n") }

# U13. Main distance coefficients, M1-M4, 95% (thin) and 90% (thick) CIs; band for b4. For b4 in M1, a second interval just below
# the first: the same estimate with SEs clustered by nearest well-off reserve, on which the H3 verdict rests (2026-12-15).
k13 <- key %>% mutate(side = ifelse(grepl("b4", term), "β₄: well-off reserve", "β₁: poor reserve"),
                      side = factor(side, c("β₄: well-off reserve", "β₁: poor reserve")),
                      who = factor(paste0(model, ", ", sample), rev(c("M1, National", "M2, West", "M3, National", "M4, West"))),
                      outcome = factor(outcome, c("Indigenous resentment", "Coldness (thermometer)")))
r4c <- read.csv(file.path(tab, "t07_review_checks.csv")) %>% filter(spec == "M1, SEs clustered by nearest Q4 community", term == "b4"); stopifnot(nrow(r4c) == 1)
k13$cl <- "By riding"
r13 <- k13 %>% filter(model == "M1", grepl("^b4", term)); stopifnot(nrow(r13) == 1, isTRUE(all.equal(r13$b, r4c$b)))
r13b <- r13; r13[c("lo95", "hi95", "lo90", "hi90")] <- r4c[c("lo95", "hi95", "lo90", "hi90")]; r13$cl <- "By nearest well-off reserve (H3 verdict)"
nd <- position_nudge(y = -.27)
p <- ggplot(k13, aes(b, who)) +
  geom_rect(data = data.frame(side = factor("β₄: well-off reserve", levels(k13$side))), inherit.aes = FALSE,
            aes(xmin = -BAND, xmax = BAND, ymin = -Inf, ymax = Inf), fill = "grey90") +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_errorbar(aes(xmin = lo95, xmax = hi95, colour = cl), width = 0, orientation = "y", linewidth = .4) +
  geom_errorbar(aes(xmin = lo90, xmax = hi90, colour = cl), width = 0, orientation = "y", linewidth = 1.1) +
  geom_errorbar(data = r13, aes(xmin = lo95, xmax = hi95, colour = cl), width = 0, orientation = "y", linewidth = .4, position = nd) +
  geom_errorbar(data = r13, aes(xmin = lo90, xmax = hi90, colour = cl), width = 0, orientation = "y", linewidth = 1.1, position = nd) +
  geom_point(aes(shape = outcome), size = 2.2, fill = "white") + scale_shape_manual(values = c(16, 21), name = NULL) +
  geom_point(data = r13, aes(shape = outcome), colour = "grey50", size = 2.2, position = nd, show.legend = FALSE) +
  scale_colour_manual(values = c("By riding" = "black", "By nearest well-off reserve (H3 verdict)" = "grey50"),
                      breaks = c("By riding", "By nearest well-off reserve (H3 verdict)"), name = "SEs clustered:") +
  facet_wrap(~side, ncol = 2) + labs(x = "Coefficient on log(km + 1) (outcome 0-1; negative = higher closer to the reserve)", y = NULL,
  caption = wrap(paste0("OLS with province fixed effects and controls. Thin bars: 95% CI; thick bars: 90% CI. Black: SEs clustered by riding. ",
    "Grey (b4 in M1 only): the same estimate with SEs clustered by nearest well-off reserve (", r4c$clusters, " clusters). Shaded: the H3 band (±.027). ",
    "H1a/H3 rest on b4 in M1; H1b on b1 in M2. The H3 verdict rests on the grey 90% CI (", fmt(r4c$lo90), " to ", fmt(r4c$hi90),
    "), which leaves the band; the black one (", fmt(r13b$lo90), " to ", fmt(r13b$hi90), ") does not. Coldness models (M3, M4) are reported, not tested. ",
    "N: M1 ", format(nobs(M1), big.mark = ","), ", M2 ", format(nobs(M2), big.mark = ","), ", M3 ", format(nobs(M3), big.mark = ","),
    ", M4 ", format(nobs(M4), big.mark = ","), ". Unweighted."))) + theme(legend.position = "top", legend.box = "vertical", legend.spacing.y = unit(0, "pt"), legend.margin = margin(0, 0, 0, 0), legend.title = element_text(size = rel(.8)))
save(p, "u13_main_coefficients", h = 4.3, dev = cairo_pdf)

# U14. Robustness rows: does it hold up
r14 <- rob %>% filter(term %in% c("b4", "b1", "b4 urban slope", "b1 urban slope"), !(row == 1)) %>%
  mutate(side = factor(ifelse(grepl("^b4", term), "b4: well-off reserve (Q4), national", "b1: poor reserve (Q1), West"),
                       c("b4: well-off reserve (Q4), national", "b1: poor reserve (Q1), West")),
         lab = ifelse(row == 0, "Main model", paste0(row, ". ", spec)))
r14$lab[r14$row == 13] <- paste0("13. ", sub("M1, ", "", r14$spec[r14$row == 13]), " (national b1)")[seq_len(sum(r14$row == 13))]
r14$lab[r14$row == 13 & r14$term == "b4"] <- paste0("13. ", sub("M1, ", "", r14$spec[r14$row == 13 & r14$term == "b4"]))
r14$lab[r14$row == 14] <- "14. Urban x distance: rural slope"
r14$lab[grepl("urban slope", r14$term)] <- "14. Urban x distance: urban slope"
r14$lab[r14$row == 6] <- "6. Scale with 1-2 items kept"
r14$lab[r14$row == 2] <- "2. Multilevel (riding intercepts)"
r14$lab[r14$row == 4] <- "4. + distance to nearest reserve"
r14$lab[r14$row == 7] <- "7. Four-item scale"
r14$lab[r14$row == 11] <- "11. No controls"
r14$lab[r14$row == 12] <- "12. Without the third item"
i8 <- c(pes21_ab_favors = "8. Item 1 alone: special favours", pes21_ab_deserve = "8. Item 2 alone: less than deserved", pes21_ab_col = "8. Item 3 alone: colonialism")
r14$lab[r14$row == 8] <- unname(i8[sub("Item alone: ", "", r14$spec[r14$row == 8])]); stopifnot(!anyNA(r14$lab))
r14$lab[r14$row == 9] <- "9. + income and left-right"
r14$lab[r14$row == 13 & r14$term == "b1"] <- paste0(r14$lab[r14$row == 13 & r14$term == "b1"])
r14 <- r14 %>% group_by(side) %>% mutate(ord = row_number()) %>% ungroup()
lv14 <- unique(r14$lab[order(r14$row, r14$ord)])
r14$lab <- factor(r14$lab, rev(lv14))
mainref <- r14 %>% filter(row == 0) %>% select(side, b)
p <- ggplot(r14, aes(b, lab)) +
  geom_rect(data = data.frame(side = factor("b4: well-off reserve (Q4), national", levels(r14$side))), inherit.aes = FALSE,
            aes(xmin = -BAND, xmax = BAND, ymin = -Inf, ymax = Inf), fill = "grey90") +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_vline(data = mainref, aes(xintercept = b), linetype = "dotted") +
  geom_errorbar(aes(xmin = lo95, xmax = hi95), width = 0, orientation = "y", linewidth = .4) +
  geom_point(aes(shape = row == 0), size = 1.8) + scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 15), guide = "none") +
  facet_wrap(~side, ncol = 2, scales = "free_x") + scale_x_continuous(breaks = scales::breaks_pretty(n = 4)) +
  theme(panel.spacing = unit(1.5, "lines")) + labs(x = "Coefficient on log(km + 1), with 95% CI", y = NULL,
  caption = wrap(paste0("Each line is one robustness row of the analysis plan; square: main model; dotted line: main estimate. ",
    "Row 14: slopes for rural (urban = 0) and urban respondents; the interaction terms themselves are in the robustness table. Row 1 (b1 in the national sample) is in the table, not here. ",
    "Row 13 is estimated on the national model only, so its b1 is national. Shaded: the H3 band (±.027). Riding-clustered SEs except row 2.")))
save(p, "u14_robustness_coefficients", h = 6.2)

# U15. Predicted Indigenous resentment across distance, observed range only (other covariates at their means, province FE averaged)
pred_line <- function(m, dd, term, kmcol, side) {
  xs <- seq(min(dd[[term]]), max(dd[[term]]), length.out = 100); b <- coef(m)[term]; se <- se(m)[term]
  df <- fixest::degrees_freedom(m, "t"); base <- mean(fitted(m)); xbar <- mean(dd[[term]][obs(m)])
  data.frame(side = side, x = xs, fit = base + b * (xs - xbar), lo = base + b * (xs - xbar) - qt(.975, df) * se * abs(xs - xbar),
             hi = base + b * (xs - xbar) + qt(.975, df) * se * abs(xs - xbar)) }
s4l <- "Well-off reserve: national sample, M1"; s1l <- "Poor reserve: West, M2"
pl <- bind_rows(pred_line(M1, main, "q4", "km_q4", s4l), pred_line(M2, west, "q1", "km_q1", s1l)) %>% mutate(side = factor(side, c(s4l, s1l)))
rug <- bind_rows(data.frame(side = s4l, x = unique(main$q4)), data.frame(side = s1l, x = unique(west$q1))) %>% mutate(side = factor(side, c(s4l, s1l)))
kmb <- c(1, 5, 25, 100, 250, 500, 1000)
p <- ggplot(pl, aes(x, fit)) + geom_ribbon(aes(ymin = lo, ymax = hi), fill = "grey80") + geom_line(linewidth = .7) +
  geom_rug(data = rug, aes(x = x), inherit.aes = FALSE, sides = "b", alpha = .4, length = unit(.025, "npc")) +
  facet_wrap(~side, ncol = 2, scales = "free_x") + scale_x_continuous(breaks = L(kmb), labels = kmb) +
  coord_cartesian(ylim = c(.30, .60)) +
  labs(x = "Distance from the riding centroid to the nearest reserve of that kind, km (log scale)", y = "Predicted Indigenous resentment (0-1)",
       caption = wrap(paste0("Linear predictions from M1 (left, N = ", format(nobs(M1), big.mark = ","), ") and M2 (right, N = ",
         format(nobs(M2), big.mark = ","), "), other covariates at their sample means, province fixed effects averaged; ",
         "observed range of distances only (ticks: one per riding). Band: 95% CI of the slope (riding-clustered SEs), centred on the sample mean of the distance. Unweighted.")))
save(p, "u15_predicted_privilege", h = 3.6)

hr("Descriptives quoted in the text")
cat("Mean priv3 main:", mean(main$priv3), " SD:", sd(main$priv3), " West mean:", mean(west$priv3), "\n")
cat("Q4 log distance IQR (main):", quantile(main$q4, c(.25, .75)), " km IQR:", quantile(main$km_q4, c(.25, .75)), "\n")
cat("Q1 log distance range (West):", range(west$q1), " km:", range(west$km_q1), "\n")

# ---- 11. Figures added under his figure rules (2026-12-14): scree, loadings, map, violins -> u16-u21; u02 and u12 (relabelled 2026-12-15)
source("stations/05b_figures.R", local = TRUE)

sessionInfo()
