# Station 5 (2026-12-13): results. Runs exactly the plan in stations/04c_analysis_plan.md (dated 2026-12-12).
# One command reruns everything, from the project root:
#     Rscript stations/05_results.R > stations/tables/05_results_log.txt 2>&1
# Inputs: the same as stations/scratch/17_univariate.R (data-clean/analysis_dataset.rds, data-clean/proximity_fed_v2.csv,
# data-clean/reserves_expanded.rds, the FED and CMA shapefiles). Read-only on data/ and data-clean/.
# Writes: stations/tables/ (CSV + Markdown + LaTeX; t05_row14_conditions.csv: row 14 under scenario A and without Montreal; t06_patterns_conditions.csv: row 13 and the Western b4 under the same checks) and stations/figures/u13-u15, plus u16-u21 via stations/05b_figures.R (PDF + PNG).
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
rule_b1 <- function(lo95, hi95) if (lo95 > 0) "H1b supported" else if (hi95 < 0) "H2 supported" else "inconclusive"
fmt <- function(x, k = 3) formatC(x, format = "f", digits = k)
fp  <- function(p) ifelse(p < .001, "<.001", sub("^0", "", formatC(p, format = "f", digits = 3)))

# ---- 5. Main models M1-M4 ---------------------------------------------------------------------------------
hr("Main models")
M1 <- fit("priv3", main); M2 <- fit("priv3", west); M3 <- fit("therm_cold", therm); M4 <- fit("therm_cold", westT)
mods <- list(M1 = M1, M2 = M2, M3 = M3, M4 = M4); dats <- list(M1 = main, M2 = west, M3 = therm, M4 = westT)
for (k in names(mods)) { cat("\n--", k, "--\n"); print(coeftable(mods[[k]])) ; cat("N", nobs(mods[[k]]), "ridings", nrid(mods[[k]], dats[[k]]), "R2", r2(mods[[k]], "r2"), "\n") }

key <- bind_rows(lapply(names(mods), function(k) bind_rows(
  row_of(mods[[k]], dats[[k]], "q4", "b4 (Q4, well-off)"), row_of(mods[[k]], dats[[k]], "q1", "b1 (Q1, poor)")) %>% mutate(model = k)))
key$outcome <- ifelse(key$model %in% c("M1", "M2"), "Perceived privilege", "Coldness (thermometer)")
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
cat("b1 (M2), H1b vs H2:", v1, if (length(v1_lab)) paste0("[", paste(v1_lab, collapse = "; "), "]"), "\n")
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
T1 <- do.call(rbind, rows); colnames(T1) <- c("", "M1 Privilege, national", "M2 Privilege, West", "M3 Coldness, national", "M4 Coldness, West")
md <- function(M, file, title, note) {
  con <- file(file, "w"); writeLines(c(paste0("**", title, "**"), "", paste("|", paste(colnames(M), collapse = " | "), "|"),
    paste("|", paste(rep("---", ncol(M)), collapse = " | "), "|"), apply(M, 1, function(r) paste("|", paste(r, collapse = " | "), "|")), "", note), con); close(con) }
md(T1, file.path(tab, "t1_main_models.md"), "Table: Distance to well-off and poor reserves, perceived privilege and coldness (OLS)",
   paste("OLS, unweighted. Standard errors clustered by riding (CR1) in parentheses. * p < .05, ** p < .01, *** p < .001 (two-sided).",
         "Outcomes 0-1: perceived privilege (higher = more privileged), coldness (1 - thermometer/100). Distances log(km + 1) from the riding centroid.",
         "H1a/H3 rest on b4 in M1; H1b/H2 on b1 in M2. M3 and M4 are reported, not tested. West = SK, AB, BC."))
write.csv(T1, file.path(tab, "t1_main_models.csv"), row.names = FALSE)
etable(M1, M2, M3, M4, tex = TRUE, file = file.path(tab, "t1_main_models.tex"), replace = TRUE, dict = lab,
       extralines = list("Ridings (clusters)" = unname(mapply(function(m, dd) nrid(m, dd), mods, dats))),
       headers = c("Privilege, national", "Privilege, West", "Coldness, national", "Coldness, West"),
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
cat("Row 1 (national b1) under the H1b/H2 rule:", rob$verdict[rob$row == 1], "\n")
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

# robustness table, Markdown
R <- rob %>% mutate(ci = paste0("[", fmt(lo95), ", ", fmt(hi95), "]"), ci90 = ifelse(grepl("^b4", term), paste0("[", fmt(lo90), ", ", fmt(hi90), "]"), ""),
                    Nf = format(N, big.mark = ","))
RT <- as.matrix(R %>% transmute(Row = ifelse(row == 0, "Main", row), Specification = spec, Coefficient = term, Estimate = fmt(b), SE = fmt(se),
                                p = fp(p), `95% CI` = ci, `90% CI` = ci90, N = Nf, Ridings = ridings, `Rule gives` = verdict, Note = note))
md(RT, file.path(tab, "t2_robustness.md"), "Table: Robustness rows 1-14 (04c §6), privilege outcome",
   paste("b4 from the national model (M1 version), b1 from the West model (M2 version), unless the row says otherwise.",
         "OLS with riding-clustered (CR1) SEs, unweighted, unless the row says otherwise. Decision rules of 04c §5 shown for information; they do not change any verdict.",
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

# ---- 10. Figures (grayscale, style of u01-u12) ------------------------------------------------------------
theme_set(theme_classic(base_size = 10) + theme(strip.background = element_blank(), strip.text = element_text(face = "bold"),
                                                plot.caption = element_text(hjust = 0, size = 8),
                                                plot.caption.position = "plot", plot.title.position = "plot"))
wrap <- function(x, w = 105) paste(strwrap(x, width = w), collapse = "\n")
save <- function(p, name, w = 6.5, h = 3.6) {
  ggsave(file.path(out, paste0(name, ".pdf")), p, width = w, height = h)
  ggsave(file.path(out, paste0(name, ".png")), p, width = w, height = h, dpi = 300); cat("wrote", name, "\n") }

# U13. Main distance coefficients, M1-M4, 95% (thin) and 90% (thick) CIs; band for b4
k13 <- key %>% mutate(side = ifelse(grepl("b4", term), "b4: well-off reserve (Q4)", "b1: poor reserve (Q1)"),
                      side = factor(side, c("b4: well-off reserve (Q4)", "b1: poor reserve (Q1)")),
                      who = factor(paste0(model, ", ", sample), rev(c("M1, National", "M2, West", "M3, National", "M4, West"))),
                      outcome = factor(outcome, c("Perceived privilege", "Coldness (thermometer)")))
p <- ggplot(k13, aes(b, who)) +
  geom_rect(data = data.frame(side = factor("b4: well-off reserve (Q4)", levels(k13$side))), inherit.aes = FALSE,
            aes(xmin = -BAND, xmax = BAND, ymin = -Inf, ymax = Inf), fill = "grey90") +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_errorbar(aes(xmin = lo95, xmax = hi95), width = 0, orientation = "y", linewidth = .4) +
  geom_errorbar(aes(xmin = lo90, xmax = hi90), width = 0, orientation = "y", linewidth = 1.1) +
  geom_point(aes(shape = outcome), size = 2.2, fill = "white") + scale_shape_manual(values = c(16, 21), name = NULL) +
  facet_wrap(~side, ncol = 2) + labs(x = "Coefficient on log(km + 1) (outcome 0-1; negative = higher closer to the reserve)", y = NULL,
  caption = wrap(paste0("OLS with province fixed effects and controls; riding-clustered SEs. Thin bars: 95% CI; thick bars: 90% CI. ",
    "Shaded: the H3 band (±.027). H1a/H3 rest on b4 in M1; H1b/H2 on b1 in M2; coldness models (M3, M4) are reported, not tested. ",
    "N: M1 ", format(nobs(M1), big.mark = ","), ", M2 ", format(nobs(M2), big.mark = ","), ", M3 ", format(nobs(M3), big.mark = ","),
    ", M4 ", format(nobs(M4), big.mark = ","), ". Unweighted."))) + theme(legend.position = "top")
save(p, "u13_main_coefficients", h = 3.8)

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
r14$lab[r14$row == 12] <- "12. Without pes21_ab_col"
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
  caption = wrap(paste0("Each line is one robustness row of the analysis plan (04c §6); square: main model; dotted line: main estimate. ",
    "Row 14: slopes for rural (urban = 0) and urban respondents; the interaction terms themselves are in the robustness table. Row 1 (b1 in the national sample) is in the table, not here. ",
    "Row 13 is estimated on the national model only, so its b1 is national. Shaded: the H3 band (±.027). Riding-clustered SEs except row 2.")))
save(p, "u14_robustness_coefficients", h = 6.2)

# U15. Predicted perceived privilege across distance, observed range only (other covariates at their means, province FE averaged)
pred_line <- function(m, dd, term, kmcol, side) {
  xs <- seq(min(dd[[term]]), max(dd[[term]]), length.out = 100); b <- coef(m)[term]; se <- se(m)[term]
  df <- fixest::degrees_freedom(m, "t"); base <- mean(fitted(m)); xbar <- mean(dd[[term]][obs(m)])
  data.frame(side = side, x = xs, fit = base + b * (xs - xbar), lo = base + b * (xs - xbar) - qt(.975, df) * se * abs(xs - xbar),
             hi = base + b * (xs - xbar) + qt(.975, df) * se * abs(xs - xbar)) }
s4l <- "Well-off reserve (Q4): national sample, M1"; s1l <- "Poor reserve (Q1): West, M2"
pl <- bind_rows(pred_line(M1, main, "q4", "km_q4", s4l), pred_line(M2, west, "q1", "km_q1", s1l)) %>% mutate(side = factor(side, c(s4l, s1l)))
rug <- bind_rows(data.frame(side = s4l, x = unique(main$q4)), data.frame(side = s1l, x = unique(west$q1))) %>% mutate(side = factor(side, c(s4l, s1l)))
kmb <- c(1, 5, 25, 100, 250, 500, 1000)
p <- ggplot(pl, aes(x, fit)) + geom_ribbon(aes(ymin = lo, ymax = hi), fill = "grey80") + geom_line(linewidth = .7) +
  geom_rug(data = rug, aes(x = x), inherit.aes = FALSE, sides = "b", alpha = .4, length = unit(.025, "npc")) +
  facet_wrap(~side, ncol = 2, scales = "free_x") + scale_x_continuous(breaks = L(kmb), labels = kmb) +
  coord_cartesian(ylim = c(.30, .60)) +
  labs(x = "Distance from the riding centroid to the nearest reserve of that kind, km (log scale)", y = "Predicted perceived privilege (0-1)",
       caption = wrap(paste0("Linear predictions from M1 (left, N = ", format(nobs(M1), big.mark = ","), ") and M2 (right, N = ",
         format(nobs(M2), big.mark = ","), "), other covariates at their sample means, province fixed effects averaged; ",
         "observed range of distances only (ticks: one per riding). Band: 95% CI of the slope (riding-clustered SEs), centred on the sample mean of the distance. Unweighted.")))
save(p, "u15_predicted_privilege", h = 3.6)

hr("Descriptives quoted in the text")
cat("Mean priv3 main:", mean(main$priv3), " SD:", sd(main$priv3), " West mean:", mean(west$priv3), "\n")
cat("Q4 log distance IQR (main):", quantile(main$q4, c(.25, .75)), " km IQR:", quantile(main$km_q4, c(.25, .75)), "\n")
cat("Q1 log distance range (West):", range(west$q1), " km:", range(west$km_q1), "\n")

# ---- 11. Figures added under his figure rules (2026-12-14): scree, loadings, map, violins -> u16-u21 ----------
source("stations/05b_figures.R", local = TRUE)

sessionInfo()
