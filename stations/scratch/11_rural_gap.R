# His question (2026-12-02): why are rural Canadians more negative towards Indigenous peoples? Four tests (his list):
#   1 composition (stepwise controls + Gelbach), 2 deservingness vs history (items), 3 visible poverty (CWB of the
#   nearest reserve among rural respondents), 4 specificity (other spending items and group thermometers).
# Station 1 evidence for choosing the question, NOT the paper's specification.
# Rural measure (main): pes21_rural_urban 1-3 = rural/town (rt), 4 = suburb (sub), 5 = city (reference).
#   Robustness: the 5 categories; the respondent's own log(km + 1) from the riding centroid to the nearest CMA
#   (2021 list on 2016 polygons), copied from scratch/10.
# Conventions as in 06/09/10: analysis_dataset.rds (no Indigenous respondents), "don't know" = NA, outcomes 0-1 with
#   higher = more negative, OLS, province FE, SE clustered by riding (feduid). Sample: respondents with a v2 riding
#   (drops xx999 and the territories, as in 06/10) and a rural_urban answer (a PES item, so PES respondents only).
# Deviation from the brief, forced by the data: cps21_income_cat was only asked of the 1,213 respondents who refused
#   the dollar amount (cps21_income_number == -99) or typed 0; everyone else gave only cps21_income_number. Income =
#   cps21_income_cat where asked, else the dollar amount cut at the same 8 brackets; implausible amounts (>= $10M,
#   17 respondents) and "don't know" = NA.
# Group thermometers (CES 2021 Technical Report and Codebook v2, public release 2023-11-01, PDF p. 175; Dataverse
#   doi:10.7910/DVN/XBZHKC): _1 racial minorities, _2 immigrants,
#   _3 francophones, _4 Indigenous peoples, _6 feminists, _7 Americans. No _5.
# Read-only on data-clean/. No plots (Rplots.pdf is tracked).
.libPaths(c('/home/ral/R/library', .libPaths()))
suppressMessages({library(dplyr); library(tidyr); library(haven); library(sandwich); library(lmtest); library(sf)})
sf_use_s2(FALSE)
setwd("/home/ral/Projects/urban_proximity")
set.seed(20261202)
options(width = 250)

# ---------------------------------------------------------------------------------------------------------
# 0. Own distance from the riding centroid to the nearest CMA: verbatim geometry from scratch/10 (sections 0 and 2).
fed <- st_read("data/dl_fed/shp/FED_CA_2_2_ENG.shp", quiet = TRUE) %>% st_transform(3347) %>% st_make_valid() %>%
  group_by(FEDUID = as.numeric(FEDNUM)) %>% summarise(geometry = st_union(geometry), .groups = "drop") %>%
  filter(FEDUID < 60000)
fc <- suppressWarnings(st_centroid(fed))
cmaca <- st_read("data/dl_commerce/cma/census_metropolitan_area_en.gdb", quiet = TRUE) %>% st_transform(3347) %>% st_make_valid()
cma21_extra <- c("320", "447", "830", "925", "930", "938", "507", "509", "557")   # see scratch/10
cma21 <- cmaca %>% filter(CMATYPE == "B" | CMAUID %in% cma21_extra)
own_km <- apply(matrix(as.numeric(st_distance(fc, cma21)), nrow(fc)) / 1000, 1, min)
v2 <- read.csv("data-clean/proximity_fed_v2.csv")
stopifnot(setequal(fc$FEDUID, v2$FEDUID))
riding <- data.frame(feduid = fc$FEDUID, log_own_cma = log(own_km + 1)) %>%
  left_join(v2 %>% transmute(feduid = FEDUID, near_name = nearest_reserve_name, near_cwb = nearest_reserve_cwb,
                             dist_res_km = dist_nearest_reserve_km, log_dist_res = log_dist_nearest_km), by = "feduid")
res <- readRDS("data-clean/reserves_expanded.rds")
q1_cut <- unname(quantile(res$CWB, .25, na.rm = TRUE))   # reserve-level Q1 cut, as in v2 / scratch/10
stopifnot(q1_cut == 50)

# ---------------------------------------------------------------------------------------------------------
# 1. Respondents.
ad <- readRDS("data-clean/analysis_dataset.rds")
inc_num <- as.numeric(ad$cps21_income_number); inc_cat <- as.numeric(zap_labels(ad$cps21_income_cat))
# The bracket question went to those who refused the amount (-99) or typed 0; nobody else has a bracket answer.
stopifnot(all(is.na(inc_cat) | inc_num %in% c(-99, 0)))
cat("Income: amount > 0 given", sum(inc_num > 0), "| typed 0", sum(inc_num == 0), "(bracket asked:", sum(inc_num == 0 & !is.na(inc_cat)),
    ", of whom DK", sum(inc_num == 0 & inc_cat %in% 9), ") | refused amount", sum(inc_num == -99), "(bracket DK:",
    sum(inc_num == -99 & inc_cat %in% 9), ") | amounts >= $10M set NA", sum(inc_num >= 1e7), "\n")
inc_from_num <- ifelse(inc_num == -99 | inc_num >= 1e7, NA,
                       as.numeric(cut(inc_num, c(-Inf, 0, 30000, 60000, 90000, 110000, 150000, 200000, Inf))))
income <- ifelse(!is.na(inc_cat), ifelse(inc_cat %in% 1:8, inc_cat, NA), inc_from_num)   # bracket where asked, else amount

rev01 <- function(x, dk) { x <- zap_labels(x); x[x == dk] <- NA; x }
spend <- function(x) { x <- rev01(x, 4); (3 - x) / 2 }                 # 1 less, 2 same, 3 more -> less = 1
therm <- function(x) { x <- rev01(x, -99); (100 - x) / 100 }          # colder = higher
relig_raw <- zap_labels(ad$cps21_religion)
d <- ad %>% transmute(
  favors  = { x <- rev01(pes21_ab_favors, 6);  (x - 1) / 4 },
  deserve = { x <- rev01(pes21_ab_deserve, 6); ((6 - x) - 1) / 4 },
  colon   = { x <- rev01(pes21_ab_col, 6);     ((6 - x) - 1) / 4 },
  discrim = { x <- rev01(cps21_groupdiscrim_1, 6); (x - 1) / 4 },
  th_indig = therm(cps21_groups_therm_4), th_racmin = therm(cps21_groups_therm_1), th_immig = therm(cps21_groups_therm_2),
  th_franco = therm(cps21_groups_therm_3), th_femin = therm(cps21_groups_therm_6), th_amer = therm(cps21_groups_therm_7),
  sp_rec_indi = spend(cps21_spend_rec_indi), sp_imm_min = spend(cps21_spend_imm_min), sp_educ = spend(cps21_spend_educ),
  sp_env = spend(cps21_spend_env), sp_just_law = spend(cps21_spend_just_law), sp_defence = spend(cps21_spend_defence),
  sp_afford_h = spend(cps21_spend_afford_h), sp_nation_c = spend(cps21_spend_nation_c),
  age = as.numeric(cps21_age),
  female = ifelse(zap_labels(cps21_genderid) == 2, 1, ifelse(zap_labels(cps21_genderid) == 1, 0, NA)),
  educ = ifelse(zap_labels(cps21_education) == 12, NA, zap_labels(cps21_education)),
  born_canada = ifelse(zap_labels(cps21_bornin_canada) == 1, 1, ifelse(zap_labels(cps21_bornin_canada) == 2, 0, NA)),
  income = income,
  relig = case_when(relig_raw %in% 1:2 ~ "none", relig_raw == 10 ~ "catholic",
                    relig_raw %in% c(8, 9, 13, 15:21) ~ "protestant",   # Anglican, Baptist, Lutheran, Evangelical, Presbyterian,
                    relig_raw %in% c(3:7, 11, 12, 14, 22) ~ "other"),  # Protestant, United, Chr. Reformed, Salvation Army, Mennonite
  union = ifelse(zap_labels(cps21_union) == 1, 1, ifelse(zap_labels(cps21_union) == 2, 0, NA)),
  lr = { x <- as.numeric(cps21_lr_scale_bef_1); x[x == -99] <- NA; x },
  party = c("LPC", "CPC", "NDP", "BQ", "green_other", "green_other", "none", NA)[zap_labels(cps21_fed_id)],
  lr_dk = { x <- as.numeric(cps21_lr_scale_bef_1); is.na(x) | x == -99 },
  party_dk = c("LPC", "CPC", "NDP", "BQ", "green_other", "green_other", "none", "DK")[zap_labels(cps21_fed_id)],
  urban = ifelse(zap_labels(pes21_rural_urban) %in% 1:5, zap_labels(pes21_rural_urban), NA),
  w = as.numeric(pes21_weight_general_all),
  province = zap_labels(cps21_province), feduid = as.numeric(feduid),
  is_indigenous = zap_labels(cps21_vismin_4) == 1) %>%
  mutate(scale3 = (favors + deserve + colon) / 3,
         rt = as.numeric(urban %in% 1:3), sub = as.numeric(urban == 4),
         u1 = as.numeric(urban == 1), u2 = as.numeric(urban == 2), u3 = as.numeric(urban == 3),
         lr_fill = ifelse(lr_dk, mean(lr, na.rm = TRUE), lr), lr_dk = as.numeric(lr_dk),
         id = row_number()) %>%
  filter(!is_indigenous %in% TRUE)
n0 <- nrow(d)
d <- d %>% filter(!is.na(urban))
n1 <- nrow(d)
d <- d %>% filter(feduid %in% v2$FEDUID) %>% left_join(riding, by = "feduid")
cat("Non-Indigenous respondents:", n0, "| with a rural_urban answer:", n1, "| and a v2 riding (analysis sample):", nrow(d), "\n")
cat("rural/town", sum(d$rt), "| suburb", sum(d$sub), "| city", sum(d$urban == 5), "\n")
cat("Raw 3-item scale by the 5 categories (check against the brief: .49 .47 .48 .44 .40):\n")
print(d %>% group_by(urban) %>% summarise(n = sum(!is.na(scale3)), mean = round(mean(scale3, na.rm = TRUE), 3)), row.names = FALSE)

# ---------------------------------------------------------------------------------------------------------
# Helpers.
CB <- "age + female + educ + born_canada"
CC <- paste(CB, "+ factor(income) + factor(relig) + union")
CD <- paste(CC, "+ lr + factor(party)")
vars_b <- c("age", "female", "educ", "born_canada")
vars_d <- c(vars_b, "income", "relig", "union", "lr", "party")
base_vars <- c("rt", "sub", "urban", "province", "feduid")
star <- function(p) ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .1, "+", "")))
fit <- function(y, rhs, data, wt = NULL) {
  m <- if (is.null(wt)) lm(as.formula(paste(y, "~", rhs)), data = data) else
    lm(as.formula(paste(y, "~", rhs)), data = data, weights = data[[wt]])
  list(m = m, V = vcovCL(m, cluster = ~ feduid))
}
co <- function(f, x) { b <- coef(f$m)[[x]]; se <- sqrt(f$V[x, x])
  c(b = b, se = se, lo = b - 1.96 * se, hi = b + 1.96 * se, p = 2 * pnorm(-abs(b / se))) }
cc_on <- function(data, vars) data %>% filter(if_all(all_of(vars), ~ !is.na(.)))
fmt <- function(b, se, p) sprintf("%+.3f (%.3f)%s", b, se, star(p))

# ---------------------------------------------------------------------------------------------------------
# TEST 1. Composition: rural/town - city gap on the 3-item scale, stepwise, one common sample.
cat("\n\n=================== TEST 1: composition ===================\n")
s1 <- cc_on(d, c("scale3", base_vars, vars_d))
sa_full <- cc_on(d, c("scale3", base_vars))
cat("Step (a) sample:", nrow(sa_full), "| common sample, complete on every step-(d) variable:", nrow(s1),
    sprintf("(%.0f%%)", 100 * nrow(s1) / nrow(sa_full)), "\n")
cat("Lost to: income", sum(is.na(sa_full$income)), "| religion", sum(is.na(sa_full$relig)), "| union", sum(is.na(sa_full$union)),
    "| left-right DK", sum(is.na(sa_full$lr)), "| party DK", sum(is.na(sa_full$party)), "| demographics",
    sum(!complete.cases(sa_full[, vars_b])), "\n")
steps <- list(a = "factor(province)", b = paste(CB, "+ factor(province)"), c = paste(CC, "+ factor(province)"),
              d = paste(CD, "+ factor(province)"))
t1 <- list()
add1 <- function(label, f, x = "rt") t1[[length(t1) + 1]] <<- data.frame(row = label, N = nobs(f$m), t(co(f, x)), check.names = FALSE)
add1("(a) province FE, full step-(a) sample", fit("scale3", paste("rt + sub +", steps$a), sa_full))
for (s in names(steps)) add1(paste0("(", s, ") common sample"), fit("scale3", paste("rt + sub +", steps[[s]]), s1))
for (s in names(steps)) add1(paste0("(", s, ") weighted (pes21_weight_general_all)"),
                             fit("scale3", paste("rt + sub +", steps[[s]]), s1 %>% filter(!is.na(w)), wt = "w"))
s1dk <- cc_on(d, c("scale3", base_vars, vars_b, "income", "relig", "union", "party_dk"))
add1("(d) DK on left-right and party kept as categories", fit("scale3",
     paste(CC, "+ lr_fill + lr_dk + factor(party_dk) + rt + sub + factor(province)"), s1dk))
t1 <- bind_rows(t1)
cat("\nRural/town minus city, 3-item scale (0-1). Suburb in every model. 95% CI clustered by riding.\n")
print(t1 %>% mutate(gap = fmt(b, se, p), CI = sprintf("[%+.3f, %+.3f]", lo, hi), pct_of_a = round(100 * b / b[2])) %>%
        select(row, N, gap, CI, pct_of_a), row.names = FALSE, right = FALSE)
cat("Suburb minus city, common sample: ", paste(sapply(names(steps), function(s) {
  f <- fit("scale3", paste("rt + sub +", steps[[s]]), s1); x <- co(f, "sub"); paste0("(", s, ") ", fmt(x[["b"]], x[["se"]], x[["p"]])) }),
  collapse = " | "), "\n")

cat("\nRobustness, the 5 categories (each vs large city), common sample:\n")
r5 <- bind_rows(lapply(c("a", "d"), function(s) {
  f <- fit("scale3", paste("u1 + u2 + u3 + sub +", steps[[s]]), s1)
  data.frame(step = s, t(sapply(c(village = "u1", small_town = "u2", middle_town = "u3", suburb = "sub"),
                                function(x) { z <- co(f, x); fmt(z[["b"]], z[["se"]], z[["p"]]) })))
}))
print(r5, row.names = FALSE)
cat("\nRobustness, own log(km + 1) to nearest CMA instead of the categories (per log-km), common sample:\n")
for (s in names(steps)) { z <- co(fit("scale3", paste("log_own_cma +", steps[[s]]), s1), "log_own_cma")
  cat(" (", s, ") ", fmt(z[["b"]], z[["se"]], z[["p"]]), sprintf("  -> city centre (0) vs 50 km out: %+.3f", z[["b"]] * log(51)), "\n", sep = "") }

# Gelbach (2016) decomposition of b_rt(a) - b_rt(d) on the common sample. Base = rt + sub + province FE.
# delta_j = Gamma_j * beta_j: Gamma_j = coefficient of rt in an OLS of covariate j on the base regressors,
# beta_j = coefficient of covariate j in the full (d) model. Blocks sum their dummies. Order-invariant, unlike steps.
X1 <- model.matrix(~ rt + sub + factor(province), s1)
X2 <- model.matrix(as.formula(paste("~", CD)), s1)[, -1]
block <- ifelse(grepl("^(age|female|educ|born_canada)$", colnames(X2)), "demographics (b)",
         ifelse(grepl("^(factor\\(income\\)|factor\\(relig\\)|union)", colnames(X2)), "income, religion, union (c)",
                "left-right + party ID (d)"))
gel <- function(rows) {
  y <- s1$scale3[rows]; A <- X1[rows, , drop = FALSE]; B <- X2[rows, , drop = FALSE]
  b_base <- qr.coef(qr(A), y)[["rt"]]
  full <- qr.coef(qr(cbind(A, B)), y); beta <- full[colnames(B)]; beta[is.na(beta)] <- 0
  G <- qr.coef(qr(A), B)["rt", ]; G[is.na(G)] <- 0
  dl <- tapply(G * beta, block, sum)
  c(base = b_base, full = full[["rt"]], explained = sum(dl), dl)
}
g0 <- gel(seq_len(nrow(s1)))
stopifnot(abs(g0[["base"]] - g0[["full"]] - g0[["explained"]]) < 1e-10)
cl <- split(seq_len(nrow(s1)), s1$feduid)
B_REPS <- 500
gb <- t(replicate(B_REPS, gel(unlist(cl[sample(length(cl), replace = TRUE)], use.names = FALSE))))
gt <- data.frame(term = names(g0), est = g0, boot_se = apply(gb, 2, sd), lo = apply(gb, 2, quantile, .025),
                 hi = apply(gb, 2, quantile, .975), pct_of_gap_a = 100 * g0 / g0[["base"]])
cat("\nGelbach decomposition of the rural/town gap, (a) -> (d), common sample, cluster bootstrap by riding,", B_REPS, "reps:\n")
print(gt %>% mutate(across(c(est, boot_se, lo, hi), ~ round(., 4)), pct_of_gap_a = round(pct_of_gap_a)), row.names = FALSE)
cat("Biggest single contributors (delta_j):\n")
G_all <- qr.coef(qr(X1), X2)["rt", ]; beta_all <- coef(lm(s1$scale3 ~ 0 + X1 + X2))[paste0("X2", colnames(X2))]
dj <- data.frame(term = colnames(X2), Gamma_rt = G_all, beta = beta_all, delta = G_all * beta_all)
print(dj %>% arrange(desc(abs(delta))) %>% head(8) %>% mutate(across(-term, ~ round(., 4))), row.names = FALSE)

# ---------------------------------------------------------------------------------------------------------
# Stacked models (tests 2 and 4): long data, one row per respondent x item; each item z-scored on the stacked sample;
# design = block-diagonal copy of [intercept, rt, sub, controls, province dummies] per item, i.e. the fully interacted
# model item x (everything), whose point estimates equal the separate regressions; SE clustered by respondent (main)
# and by riding (check). Contrasts are linear combinations of the item-specific rt coefficients.
stacked <- function(data, items, ctrl, contrasts) {
  X <- model.matrix(as.formula(paste("~ rt + sub +", ctrl, "+ factor(province)")), data)
  Z <- sapply(items, function(k) (data[[k]] - mean(data[[k]])) / sd(data[[k]]))
  long_y <- as.vector(Z); k_of <- rep(items, each = nrow(data))
  Xs <- do.call(cbind, lapply(items, function(k) { M <- X[rep(seq_len(nrow(X)), length(items)), , drop = FALSE] * (k_of == k)
    colnames(M) <- paste0(k, "::", colnames(X)); M }))
  m <- lm(long_y ~ 0 + Xs); names(m$coefficients) <- colnames(Xs)
  idv <- rep(data$id, length(items)); fedv <- rep(data$feduid, length(items))
  Vid <- vcovCL(m, cluster = idv); Vfd <- vcovCL(m, cluster = fedv)
  for (k in items) {   # sanity: equals the separate regression on the same sample
    sep <- coef(lm(as.formula(paste0("scale(", k, ") ~ rt + sub + ", ctrl, " + factor(province)")), data))[["rt"]]
    stopifnot(abs(sep - coef(m)[[paste0(k, "::rt")]]) < 1e-8)
  }
  bind_rows(lapply(names(contrasts), function(cn) {
    g <- setNames(rep(0, length(coef(m))), names(coef(m))); w <- contrasts[[cn]]
    g[paste0(names(w), "::rt")] <- w
    est <- sum(g * coef(m)); se_id <- sqrt(drop(t(g) %*% Vid %*% g)); se_fd <- sqrt(drop(t(g) %*% Vfd %*% g))
    data.frame(contrast = cn, N_resp = nrow(data), est = est, se_resp = se_id, p_resp = 2 * pnorm(-abs(est / se_id)),
               se_riding = se_fd, p_riding = 2 * pnorm(-abs(est / se_fd)))
  }))
}

# ---------------------------------------------------------------------------------------------------------
# TEST 2. Deservingness (favors, deserve) or history (colon)? Plus thermometer (affect) and discrim (subsample).
cat("\n\n=================== TEST 2: deservingness or history ===================\n")
items2 <- c(favors = "deservingness", deserve = "deservingness", colon = "history", th_indig = "affect (thermometer)",
            discrim = "discrimination (subsample)", scale3 = "3-item scale")
t2 <- bind_rows(lapply(names(items2), function(y) {
  s <- cc_on(d, c(y, base_vars, vars_d))
  bind_rows(lapply(c(b = CB, d = CD), function(ct) {
    z <- co(fit(y, paste("rt + sub +", ct, "+ factor(province)"), s), "rt")
    data.frame(b = z[["b"]], se = z[["se"]], p = z[["p"]], sd = sd(s[[y]]))
  }), .id = "ctrl") %>% mutate(item = y, type = items2[[y]], N = nrow(s), mean_city = mean(s[[y]][s$urban == 5]))
}))
cat("Rural/town minus city, each outcome on its own complete-case sample (same sample for (b) and (d)).\n",
    "raw = 0-1 units; z = raw / SD of the outcome on that sample. Clustered by riding.\n")
print(t2 %>% mutate(raw = fmt(b, se, p), z = sprintf("%+.3f", b / sd)) %>%
        select(item, type, N, mean_city, ctrl, raw, z) %>% pivot_wider(names_from = ctrl, values_from = c(raw, z)) %>%
        mutate(mean_city = round(mean_city, 3)), row.names = FALSE, right = FALSE)
s2 <- cc_on(d, c("favors", "deserve", "colon", base_vars, vars_d))
con2 <- list(`deservingness mean - history: (favors + deserve)/2 - colon` = c(favors = .5, deserve = .5, colon = -1),
             `favors - colon` = c(favors = 1, colon = -1), `deserve - colon` = c(deserve = 1, colon = -1),
             `favors - deserve` = c(favors = 1, deserve = -1))
cat("\nStacked test on respondents with all 3 items (z-scored on that sample), difference in the rural/town z-gap:\n")
for (ct in c(b = CB, d = CD)) {
  cat(" controls (", names(which(c(b = CB, d = CD) == ct)), ")\n", sep = "")
  print(stacked(s2, c("favors", "deserve", "colon"), ct, con2) %>% mutate(across(c(est, se_resp, se_riding), ~ round(., 3)),
        across(starts_with("p_"), ~ signif(., 2))), row.names = FALSE)
}
cat("Item gaps on that common sample (z):", paste(sapply(c("favors", "deserve", "colon"), function(k) sprintf("%s %+.3f", k,
    coef(lm(as.formula(paste0("scale(", k, ") ~ rt + sub + ", CD, " + factor(province)")), s2))[["rt"]])), collapse = ", "), "(controls d)\n")

# ---------------------------------------------------------------------------------------------------------
# TEST 3. Visible poverty: CWB of the respondent's (riding's) nearest reserve, v2 file.
cat("\n\n=================== TEST 3: visible poverty ===================\n")
d3 <- cc_on(d, c("scale3", base_vars, vars_b)) %>% mutate(cwb10 = near_cwb / 10, q1 = as.numeric(near_cwb <= q1_cut))
r3 <- d3 %>% filter(rt == 1)
cat("Rural/town respondents with the 3-item scale and (b) controls:", nrow(r3), "| with a scored nearest reserve:",
    sum(!is.na(r3$near_cwb)), sprintf("(%.0f%%)", 100 * mean(!is.na(r3$near_cwb))), "| in", n_distinct(r3$feduid[!is.na(r3$near_cwb)]),
    "ridings,", n_distinct(r3$near_name[!is.na(r3$near_cwb)]), "distinct nearest reserves\n")
cat("Unscored nearest reserves among rural/town respondents (top):\n")
print(head(sort(table(r3$near_name[is.na(r3$near_cwb)]), decreasing = TRUE), 8))
r3s <- r3 %>% filter(!is.na(near_cwb))
cat("Q1 (CWB <=", q1_cut, ", reserve-level quartile): rural/town respondents", sum(r3s$q1), "in", n_distinct(r3s$feduid[r3s$q1 == 1]),
    "ridings,", n_distinct(r3s$near_name[r3s$q1 == 1]), "reserves:", paste(unique(r3s$near_name[r3s$q1 == 1]), collapse = "; "), "\n")
cat("CWB of nearest reserve, rural/town: "); print(round(quantile(r3s$near_cwb, c(0, .1, .25, .5, .75, .9, 1)), 1))
cat("km to nearest reserve, rural/town: "); print(round(quantile(r3s$dist_res_km, c(0, .1, .25, .5, .75, .9, 1)), 1))
at_km <- c(10, 25, 50)
lc <- function(f, a, b, x) { g <- setNames(rep(0, nrow(f$V)), rownames(f$V)); g[a] <- 1; g[b] <- x
  est <- sum(g * coef(f$m)[names(g)]); se <- sqrt(drop(t(g) %*% f$V %*% g)); c(est = est, se = se, p = 2 * pnorm(-abs(est / se))) }
t3 <- list()
for (v in c("cwb10", "q1")) {
  f0 <- fit("scale3", paste(v, "+ log_dist_res +", CB, "+ factor(province)"), r3s)
  f1 <- fit("scale3", paste(v, "* log_dist_res +", CB, "+ factor(province)"), r3s)
  ix <- paste0(v, ":log_dist_res")
  row <- data.frame(term = v, N = nobs(f1$m), ridings = n_distinct(r3s$feduid), no_interaction = fmt(co(f0, v)[["b"]], co(f0, v)[["se"]], co(f0, v)[["p"]]),
                    interaction = fmt(co(f1, ix)[["b"]], co(f1, ix)[["se"]], co(f1, ix)[["p"]]))
  for (k in at_km) { z <- lc(f1, v, ix, log(k + 1)); row[[paste0("at_", k, "km")]] <- fmt(z[["est"]], z[["se"]], z[["p"]]) }
  t3[[v]] <- row
}
cat("\nRural/town only, 3-item scale ~ X * log(km to nearest reserve + 1) + (b) controls + province FE. X = CWB/10 or Q1.\n",
    "Prediction: near a poor reserve, more negative -> CWB effect < 0 near (Q1 effect > 0 near), fading with distance.\n")
print(bind_rows(t3), row.names = FALSE, right = FALSE)
a3 <- d3 %>% filter(!is.na(near_cwb))
cat("\nAll respondents with a scored nearest reserve (N =", nrow(a3), "): 3-item ~ X * (rt + sub) + log_dist_res + (b) + province FE\n")
for (v in c("cwb10", "q1")) {
  f <- fit("scale3", paste(v, "* (rt + sub) + log_dist_res +", CB, "+ factor(province)"), a3)
  ix <- paste0(v, ":rt"); z <- lc(f, v, ix, 1); c0 <- co(f, v); ci <- co(f, ix)
  cat(sprintf("  %s: city slope %s | rural/town slope %s | rural - city %s | Q1 respondents rural %d, all %d\n", v,
              fmt(c0[["b"]], c0[["se"]], c0[["p"]]), fmt(z[["est"]], z[["se"]], z[["p"]]), fmt(ci[["b"]], ci[["se"]], ci[["p"]]),
              sum(a3$q1 == 1 & a3$rt == 1), sum(a3$q1 == 1)))
}
cat("  Q1 suburb/city respondents:", sum(a3$q1 == 1 & a3$rt == 0), "in", n_distinct(a3$feduid[a3$q1 == 1 & a3$rt == 0]), "ridings, nearest reserves:",
    paste(names(sort(table(a3$near_name[a3$q1 == 1 & a3$rt == 0]), decreasing = TRUE)), collapse = "; "), "\n")

# ---------------------------------------------------------------------------------------------------------
# TEST 4. Specific to Indigenous peoples? Spending ("spend less" = 1, same = .5, more = 0) and group thermometers.
cat("\n\n=================== TEST 4: specificity ===================\n")
items4 <- c(sp_rec_indi = "spend: reconciliation w/ Indigenous", sp_imm_min = "spend: immigrants & minorities",
            sp_educ = "spend: education", sp_env = "spend: environment", sp_just_law = "spend: justice/law",
            sp_defence = "spend: defence", sp_afford_h = "spend: affordable housing (half)", sp_nation_c = "spend: childcare (half)",
            th_indig = "therm: Indigenous peoples", th_racmin = "therm: racial minorities", th_immig = "therm: immigrants",
            th_franco = "therm: francophones", th_femin = "therm: feminists", th_amer = "therm: Americans")
t4 <- bind_rows(lapply(names(items4), function(y) {
  s <- cc_on(d, c(y, base_vars, vars_d))
  r <- lapply(c(b = CB, d = CD), function(ct) co(fit(y, paste("rt + sub +", ct, "+ factor(province)"), s), "rt"))
  ref <- if (startsWith(y, "sp_")) "sp_rec_indi" else "th_indig"
  pr <- if (y == ref) NULL else lapply(c(b = CB, d = CD), function(ct)
    stacked(cc_on(d, c(y, ref, base_vars, vars_d)), c(ref, y), ct, list(diff = setNames(c(1, -1), c(ref, y)))))
  data.frame(item = items4[[y]], N = nrow(s), mean_city = round(mean(s[[y]][s$urban == 5]), 3),
             raw_b = fmt(r$b[["b"]], r$b[["se"]], r$b[["p"]]), z_b = sprintf("%+.3f", r$b[["b"]] / sd(s[[y]])),
             raw_d = fmt(r$d[["b"]], r$d[["se"]], r$d[["p"]]), z_d = sprintf("%+.3f", r$d[["b"]] / sd(s[[y]])),
             indig_minus_this_b = if (is.null(pr)) "" else fmt(pr$b$est, pr$b$se_resp, pr$b$p_resp),
             indig_minus_this_d = if (is.null(pr)) "" else fmt(pr$d$est, pr$d$se_resp, pr$d$p_resp),
             N_pair = if (is.null(pr)) NA else pr$d$N_resp,
             p_riding_d = if (is.null(pr)) NA else signif(pr$d$p_riding, 2))
}))
cat("Rural/town minus city. raw = 0-1 units (clustered by riding); z = raw / SD of the item.\n",
    "indig_minus_this = Indigenous item z-gap minus this item's z-gap, stacked on respondents who answered both (z-scored on\n",
    "that pair sample), SE clustered by respondent; p_riding_d = same contrast clustered by riding.\n")
print(t4, row.names = FALSE, right = FALSE)
cat("\nDone.\n")
