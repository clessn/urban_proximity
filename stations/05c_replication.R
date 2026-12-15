# Station 5c (2026-12-15): the replication check in another CES wave (fix 21 of stations/08_review_and_journal.md).
# From the project root:
#     Rscript stations/05c_replication.R > stations/tables/05c_replication_log.txt 2>&1
# Reads the raw CES files of 2019 (online, phone) and 2025 (online) in ~/globales-private/files/can/ces/, READ ONLY (his approval,
# 2026-12-15). No respondent-level row is written anywhere: the phone file is unzipped in R's temporary folder, deleted at the end.
# Writes aggregates only, all new files: stations/tables/t11_replication_inventory.csv, t12_replication_coefficients.csv,
# t13_replication_quantities.csv, t14_replication_models.md, t15_replication_regional.csv, t16_replication_density.csv. It does not run or source 05_results.R and changes none of its outputs.
#
# Fixed on 2026-12-15, after the inventory and before any model was run on 2025 data (the 2021 results were known):
#  - wave: 2025 online, the only one with the three items; same samples, M1, M2 and rules as 04c, same distances, same band (+-.027);
#  - clustering: riding (the plan) and nearest reserve (well-off for b4, poor for b1); as in 04b Table 1, H1a and H3 rest on the
#    nearest-well-off-reserve clusters and H1b on riding clusters;
#  - conditions: without Montreal, scenario A (b4), scenario B (b1);
#  - no data-quality filter and no weights, as in 2021;
#  - only the urban control differs: 2025 asks city / suburb / rural area; city or suburb = 1, rural area = 0. Because it differs,
#    both waves are also run without it;
#  - "differs between waves" is said only from a test of the difference (one stacked model, everything interacted with the wave).
# Section 11 (the regional pattern) was added on 2026-12-15, after its dated prediction was committed and pushed (commit 4131fc9,
# stations/notes/2026-12-15_regional_prediction_2025.md) and before any regional model was run on 2025. Fixed before that run, because the
# prediction leaves it open: its criteria 2 to 4 are judged on riding clusters, those of the 2021 slopes it quotes, with the
# nearest-reserve clusters printed beside them. Without Montreal, scenario A and the test between waves are run too, but outside the prediction.
# Section 12 (the riding's density, income and Indigenous share) was added on 2026-12-15, after every 2025 result of sections 7 to 11 was known and
# before any model with these covariates was run on 2025. Fixed before that run: the models are those of 05_results.R (item 9), with the same 2021
# census values for both waves (same ridings); the same three runs (main, without Montreal, scenario A) and both clusterings; the rule of
# section 4 is printed for the national b4, but, as in 2021, this is an additional check: it changes no verdict and is outside the dated prediction.
# Sections 1, 2 and 4 are copied from 05_results.R; section 3 stops the script unless they give the published 2021 estimates.
.libPaths(c('/home/ral/R/library', .libPaths()))
suppressMessages({library(dplyr); library(haven); library(sf); library(fixest)})
sf_use_s2(FALSE)
setwd("/home/ral/Projects/urban_proximity")
tab <- "stations/tables"; raw <- path.expand("~/globales-private/files/can/ces")
hr <- function(x) cat("\n==========", x, "==========\n")
BAND <- .027
ctl <- c("age", "female", "educ", "born_canada", "urban")
QY <- list(); qy <- function(quantity, value) { QY[[length(QY) + 1]] <<- data.frame(quantity = quantity, value = as.numeric(value)); cat(quantity, ":", value, "\n") }

# ---- 1. 2021 respondents (05_results.R, section 1) --------------------------------------------------------
scale3 <- function(d) { d <- d %>% mutate(favors = (favors_raw - 1) / 4, deserve = ((6 - deserve_raw) - 1) / 4, colon = ((6 - colon_raw) - 1) / 4)
  d$n_items <- rowSums(!is.na(d[, c("favors", "deserve", "colon")]))
  d$priv3 <- ifelse(d$n_items == 3, rowMeans(d[, c("favors", "deserve", "colon")]), NA); d }
no6 <- function(x) { x <- as.numeric(zap_labels(x)); x[x == 6] <- NA; x }
two <- function(x, one, zero) { x <- as.numeric(zap_labels(x)); ifelse(x %in% one, 1, ifelse(x %in% zero, 0, NA)) }
e12 <- function(x) { x <- as.numeric(zap_labels(x)); x[x == 12] <- NA; x }
d21 <- readRDS("data-clean/analysis_dataset.rds") %>% transmute(
  favors_raw = no6(pes21_ab_favors), deserve_raw = no6(pes21_ab_deserve), colon_raw = no6(pes21_ab_col),
  age = as.numeric(cps21_age), female = two(cps21_genderid, 2, 1), educ = e12(cps21_education), born_canada = two(cps21_bornin_canada, 1, 2),
  urban = two(pes21_rural_urban, 4:5, 1:3), feduid = as.numeric(feduid), french = Q_Language == "FR-CA",
  indig = zap_labels(cps21_vismin_4) == 1) %>% filter(!indig %in% TRUE) %>% scale3()

# ---- 2. Geometry and distances (05_results.R, section 2, and the nearest-reserve identities of its review checks) ----
fed <- st_read("data/dl_fed/shp/FED_CA_2_2_ENG.shp", quiet = TRUE) %>% st_transform(3347) %>% st_make_valid() %>%
  group_by(FEDUID = as.numeric(FEDNUM)) %>% summarise(geometry = st_union(geometry), .groups = "drop") %>% filter(FEDUID < 60000)
fc  <- suppressWarnings(st_centroid(fed))
fx <- read.csv("data-clean/riding_centroid_fixes.csv"); ix <- match(fx$FEDUID, fc$FEDUID)
st_geometry(fc)[ix] <- st_geometry(st_as_sf(fx, coords = c("x", "y"), crs = 3347))
res <- readRDS("data-clean/reserves_expanded.rds") %>% st_transform(3347)
rc  <- suppressWarnings(st_centroid(res))
D   <- matrix(as.numeric(st_distance(fc, rc)), nrow(fc)) / 1000
v2f <- read.csv("data-clean/proximity_fed_v2.csv"); v2 <- v2f[match(fc$FEDUID, v2f$FEDUID), ]
tr_idx <- which(is.na(res$CWB) & is.na(res$Pop)); d_tr <- apply(D[, tr_idx, drop = FALSE], 1, min)
L <- function(km) log(km + 1)
i4 <- which(!is.na(res$CWB) & res$CWB >= 65); i1 <- which(!is.na(res$CWB) & res$CWB <= 50); stopifnot(length(i4) == 175, length(i1) == 167)
id_of <- function(idx) idx[apply(D[, idx, drop = FALSE], 1, which.min)]
geo <- data.frame(feduid = fc$FEDUID, prov = fc$FEDUID %/% 1000, q4 = v2$log_dist_cwb_q4_km, q1 = v2$log_dist_cwb_q1_km,
                  q4_A = L(pmin(v2$dist_nearest_cwb_Q4_km, d_tr)), q1_B = L(pmin(v2$dist_nearest_cwb_Q1_km, d_tr)),
                  id4 = id_of(i4), id1 = id_of(i1), id4_A = id_of(c(i4, tr_idx)), id1_B = id_of(c(i1, tr_idx)))
mtl <- st_read("data/dl_commerce/cma/census_metropolitan_area_en.gdb", quiet = TRUE) %>% filter(CMAUID == "462") %>%
  st_transform(3347) %>% st_make_valid() %>% st_union() %>% st_sf(geometry = .)
fq <- fed %>% filter(FEDUID %/% 1000 == 24); ov <- suppressWarnings(st_intersection(fq, mtl))
share <- setNames(rep(0, nrow(fq)), fq$FEDUID)
share[as.character(ov$FEDUID)] <- as.numeric(st_area(ov)) / as.numeric(st_area(fq))[match(ov$FEDUID, fq$FEDUID)]
geo$montreal <- as.numeric(geo$feduid %in% as.numeric(names(share)[share > .5])); stopifnot(sum(geo$montreal) == 34)
WEST <- c(47, 48, 59)

# ---- 4. Model helpers and decision rules (05_results.R, section 4; 04c section 5) --------------------------
f_rhs <- function(d4 = "q4", d1 = "q1", controls = ctl) paste(c(d4, d1, controls), collapse = " + ")
fit <- function(data, rhs = f_rhs(), cl = "feduid") feols(as.formula(paste("priv3 ~", rhs, "| prov")), data = data, cluster = as.formula(paste0("~", cl)))
grab <- function(m, data, term, cl) { ct <- coeftable(m); c95 <- confint(m, parm = term, level = .95); c90 <- confint(m, parm = term, level = .90)
  data.frame(b = ct[term, 1], se = ct[term, 2], p = ct[term, 4], lo95 = c95[1, 1], hi95 = c95[1, 2], lo90 = c90[1, 1], hi90 = c90[1, 2],
             N = nobs(m), ridings = n_distinct(data$feduid[obs(m)]), clusters = n_distinct(data[[cl]][obs(m)])) }
rule_b4 <- function(lo95, hi95, lo90, hi90) {
  inside <- lo90 >= -BAND & hi90 <= BAND
  if (inside && hi95 < 0) return("H3 supported (H1a's direction, below the smallest association of interest)")
  if (inside) return("H3 supported")
  if (hi95 < 0) return("H1a supported")
  if (lo95 > 0) return("neither (opposite to H1a)")
  "inconclusive" }
rule_b1 <- function(lo95, hi95) if (lo95 > 0) "H1b supported" else if (hi95 < 0) "opposite to H1b" else "inconclusive"
runs <- function(main, wave) {                           # every run of one wave: M1 and M2, conditions, both clusterings, and without the urban control
  west <- main %>% filter(prov %in% WEST); nm <- main %>% filter(montreal == 0); nu <- setdiff(ctl, "urban"); o <- list()
  one <- function(model, run, data, coef, t4 = "q4", t1 = "q1", id4 = "id4", id1 = "id1", controls = ctl) for (k in c("riding", "nearest reserve")) {
    cl <- if (k == "riding") "feduid" else if (coef == "b4") id4 else id1; tm <- if (coef == "b4") t4 else t1
    r <- grab(fit(data, f_rhs(t4, t1, controls), cl), data, tm, cl)
    r$rule <- if (model == "M1" && coef == "b4") rule_b4(r$lo95, r$hi95, r$lo90, r$hi90) else if (model == "M2" && coef == "b1") rule_b1(r$lo95, r$hi95) else "(no test)"
    o[[length(o) + 1]] <<- cbind(data.frame(wave = wave, model = model, coef = coef, run = run, cluster = k), r) }
  one("M1", "main", main, "b4"); one("M1", "without Montreal", nm, "b4"); one("M1", "scenario A", main, "b4", t4 = "q4_A", id4 = "id4_A")
  one("M1", "without the urban control", main, "b4", controls = nu); one("M1", "main", main, "b1")
  one("M2", "main", west, "b1"); one("M2", "scenario B", west, "b1", t1 = "q1_B", id1 = "id1_B"); one("M2", "without the urban control", west, "b1", controls = nu)
  one("M2", "main", west, "b4"); bind_rows(o) }

# ---- 3. Self-check: this code must give the published 2021 estimates ----------------------------------------
hr("Self-check on 2021")
main21 <- d21 %>% filter(!is.na(priv3)) %>% inner_join(geo, by = "feduid") %>% filter(complete.cases(across(all_of(ctl))))
stopifnot(nrow(main21) == 12990, n_distinct(main21$feduid) == 334, sum(main21$prov %in% WEST) == 3255)
R21 <- runs(main21, 2021)
get <- function(R, m, cf, rn, cl) R %>% filter(model == m, coef == cf, run == rn, cluster == cl)
same <- function(a, b) stopifnot(isTRUE(all.equal(unname(unlist(a)), unname(unlist(b)), tolerance = 1e-8)))
cc <- c("b", "se", "lo95", "hi95", "lo90", "hi90")
old <- read.csv(file.path(tab, "t02_condition_runs.csv")); o7 <- read.csv(file.path(tab, "t07_review_checks.csv"))
for (z in list(c("M1", "b4", "main", "Main"), c("M1", "b4", "without Montreal", "(a) without Montreal"), c("M1", "b4", "scenario A", "(b) scenario A"), c("M1", "b1", "main", "Main"),
               c("M2", "b1", "main", "Main"), c("M2", "b1", "scenario B", "(c) scenario B"), c("M2", "b4", "main", "Main")))
  same(get(R21, z[1], z[2], z[3], "riding")[, cc], (old %>% filter(model == z[1], term == z[2], run == z[4]))[, cc])
same(get(R21, "M1", "b4", "main", "nearest reserve")[, cc], (o7 %>% filter(spec == "M1, SEs clustered by nearest Q4 community", term == "b4"))[, cc])
same(get(R21, "M2", "b1", "main", "nearest reserve")[, cc], (o7 %>% filter(spec == "M2 (West), SEs clustered by nearest Q1 community", term == "b1"))[, cc])
cat("2021 M1 and M2, conditions and both clusterings: identical to t02_condition_runs.csv and t07_review_checks.csv\n")

# ---- 5. Inventory of the waves ------------------------------------------------------------------------------
hr("Inventory")
tmp <- file.path(tempdir(), "ces19phone"); unzip(list.files(file.path(raw, "2019-phone"), "zip$", full.names = TRUE), exdir = tmp)
web19 <- read_sav(file.path(raw, "2019-web/CES-E-2019-online_F1.sav"), encoding = "latin1")
ph19  <- read_dta(list.files(tmp, "dta$", full.names = TRUE)); unlink(tmp, recursive = TRUE)
web25 <- read_dta(file.path(raw, "2025-web/2025 Canadian Election Study v1.dta"))
pat <- "aborig|indig|first nation|inuit|m.tis|autochton|special fav|less than they deserve|coloni"
hits <- function(x) { t <- sapply(names(x), function(v) paste(c(v, attr(x[[v]], "label"), names(attr(x[[v]], "labels"))), collapse = " ")); names(x)[grepl(pat, iconv(t, "", "UTF-8", sub = "?"), ignore.case = TRUE)] }
cat("Variables that name Indigenous peoples or carry the items' words, 2019 online:", hits(web19), "\n2019 phone:", hits(ph19), "\n2025 online (items and identity):",
    grep("indig_|vismin_4|spend_rec", hits(web25), value = TRUE), "\n")
it25 <- c("pes25_indig_favors", "pes25_indig_deserve", "pes25_indig_col"); stopifnot(all(it25 %in% names(web25)), !any(grepl("indig_|ab_fav|ab_des|ab_col", c(names(web19), names(ph19)))))
for (v in it25) { cat(v, "|", attr(web25[[v]], "label"), "\n"); print(attr(web25[[v]], "labels")) }
match_rate <- function(id) { id <- as.numeric(id); c(n = length(id), in_file = sum(id %in% v2f$FEDUID), codes = n_distinct(id[id %in% v2f$FEDUID])) }
m19w <- match_rate(web19$constituencynumber); m19p <- match_rate(ph19$feduid); m25 <- match_rate(web25$feduid)
ni19w <- sum(!(zap_labels(web19$cps19_ethnicity_23) %in% 1 | zap_labels(web19$cps19_ethnicity_33) %in% 1)); ni19p <- sum(!(zap_labels(ph19$q66a_15) %in% 1 | zap_labels(ph19$q66_16) %in% 1))

d25 <- web25 %>% transmute(
  favors_raw = no6(pes25_indig_favors), deserve_raw = no6(pes25_indig_deserve), colon_raw = no6(pes25_indig_col),
  age = as.numeric(zap_labels(cps25_age_in_years)), female = two(cps25_genderid, 2, 1), educ = e12(cps25_education), born_canada = two(cps25_bornin_canada, 1, 2),
  urban = two(pes25_place_live, 1:2, 3), feduid = as.numeric(feduid), french = pes25_UserLanguage == "FR-CA", pes = !is.na(pes25_indig_favors),
  indig = zap_labels(cps25_vismin_4) == 1) %>% filter(!indig %in% TRUE) %>% scale3()
inv <- data.frame(wave = c("2019 online", "2019 phone", "2025 online"), respondents = c(nrow(web19), nrow(ph19), nrow(web25)),
  items_present = c(0, 0, 3), variables = c("none", "none", paste(it25, collapse = "; ")), riding_variable = c("constituencynumber", "feduid", "feduid"),
  riding_codes_matched = c(m19w["codes"], m19p["codes"], m25["codes"]), respondents_matched = c(m19w["in_file"], m19p["in_file"], m25["in_file"]),
  non_indigenous = c(ni19w, ni19p, nrow(d25)), non_indigenous_all_three_items = c(0, 0, sum(!is.na(d25$priv3))))
print(inv, row.names = FALSE); write.csv(inv, file.path(tab, "t11_replication_inventory.csv"), row.names = FALSE)

cat("Labels only. The 2019 online codebook (pp. 310-311) also has an Aboriginal Peoples thermometer, pes19_groups1_1, whose label in the file is generic;\nit has none of the three items (nor do the English phone questionnaires) and says that researchers' modules are not in the file (pp. 18-19).\n")

# ---- 6. 2025: sample flow, ridings, scale -------------------------------------------------------------------
hr("2025 sample")
qy("2025 respondents", nrow(web25)); qy("2025 non-Indigenous", nrow(d25)); qy("2025 non-Indigenous in the post-election survey", sum(d25$pes))
qy("2025 answered at least one item", sum(d25$n_items >= 1)); s3 <- d25 %>% filter(!is.na(priv3)); qy("2025 answered all three", nrow(s3))
qy("2025 all three, riding code matches the project's file", sum(s3$feduid %in% v2f$FEDUID)); qy("2025 all three, match rate", mean(s3$feduid %in% v2f$FEDUID))
un <- s3$feduid[!s3$feduid %in% v2f$FEDUID]; qy("2025 unmatched: in a territory", sum(un >= 60000)); qy("2025 unmatched: riding unknown (xx999)", sum(un < 60000)); stopifnot(all(un[un < 60000] %% 1000 == 999))
g25 <- s3 %>% inner_join(geo, by = "feduid"); for (k in ctl) qy(paste("2025 missing on", k), sum(is.na(g25[[k]])))
main25 <- g25 %>% filter(complete.cases(across(all_of(ctl)))); w25 <- main25 %>% filter(prov %in% WEST)
qy("2025 main sample", nrow(main25)); qy("2025 main ridings", n_distinct(main25$feduid)); qy("2025 median respondents per riding", median(table(main25$feduid)))
qy("2025 West sample", nrow(w25)); qy("2025 West ridings", n_distinct(w25$feduid)); qy("2025 Montreal-area respondents", sum(main25$montreal)); qy("2025 share answering in French", mean(main25$french))
for (w in list(list("2021", main21), list("2025", main25))) { y <- w[[2]]; I <- y[, c("favors", "deserve", "colon")]; R <- cor(I)
  qy(paste(w[[1]], "scale mean"), mean(y$priv3)); qy(paste(w[[1]], "scale SD"), sd(y$priv3)); qy(paste(w[[1]], "alpha (raw)"), 3 / 2 * (1 - sum(apply(I, 2, var)) / var(rowSums(I))))
  for (j in 1:3) qy(paste(w[[1]], "eigenvalue", j), eigen(R)$values[j]); for (k in names(I)) qy(paste(w[[1]], "item mean,", k), mean(I[[k]]))
  for (k in ctl) qy(paste(w[[1]], "mean of", k), mean(y[[k]]))
  qy(paste(w[[1]], "distinct nearest well-off reserves"), n_distinct(y$id4)); qy(paste(w[[1]], "distinct nearest poor reserves, West"), n_distinct(y$id1[y$prov %in% WEST]))
  qy(paste(w[[1]], "interquartile range of log distance to a well-off reserve"), IQR(y$q4)) }
# are the 2025 codes the same ridings? urban share and French share by riding, 2021 against 2025 (all non-Indigenous respondents with the answer)
rs <- function(d) d %>% filter(feduid %in% v2f$FEDUID) %>% group_by(feduid) %>% summarise(u = mean(urban, na.rm = TRUE), f = mean(french, na.rm = TRUE), y = mean(priv3, na.rm = TRUE), n = sum(!is.na(urban)), .groups = "drop")
j <- inner_join(rs(d21), rs(d25 %>% filter(pes)), by = "feduid", suffix = c("21", "25")); qy("ridings compared across waves", nrow(j))
qy("r of riding urban shares, 2021 and 2025", cor(j$u21, j$u25, use = "complete.obs")); q <- j %>% filter(feduid %/% 1000 == 24)
qy("r of riding French shares in Quebec, 2021 and 2025", cor(q$f21, q$f25, use = "complete.obs")); qy("r of riding mean resentment, 2021 and 2025", cor(j$y21, j$y25, use = "complete.obs"))

# ---- 7. The dated models on 2025 ----------------------------------------------------------------------------
hr("M1 and M2 on 2025")
M1 <- fit(main25); M2 <- fit(w25); print(coeftable(M1)); print(coeftable(M2))
R25 <- runs(main25, 2025); R <- bind_rows(R21, R25)
print(R %>% select(wave, model, coef, run, cluster, b, se, p, lo95, hi95, lo90, hi90, N, clusters, rule) %>% mutate(across(b:hi90, ~round(.x, 4))), row.names = FALSE, width = 220)
for (w in c(2021, 2025)) for (z in list(c("M1", "b4"), c("M2", "b1"))) for (k in c("riding", "nearest reserve")) { r <- get(R %>% filter(wave == w), z[1], z[2], "main", k)
  qy(paste(w, z[1], z[2], k, "clusters: smallest coefficient detectable at 80% power"), (qt(.975, r$clusters - 1) + qt(.8, r$clusters - 1)) * r$se) }

# ---- 8. Is the difference between waves distinguishable from zero? --------------------------------------------
hr("2025 minus 2021 (one stacked model, all terms by wave, province-by-wave fixed effects)")
S <- bind_rows(main21 %>% mutate(w = 0), main25 %>% mutate(w = 1)) %>% mutate(pw = paste(prov, w))
dif <- function(data, model, coef, cls, run = "main", controls = ctl) bind_rows(lapply(names(cls), function(k) {
  v <- if (coef == "b4") "q4" else "q1"; x <- c("q4", "q1", controls)
  m <- feols(as.formula(paste("priv3 ~", paste(x, collapse = " + "), "+", paste0("w:", x, collapse = " + "), "| pw")), data, cluster = as.formula(paste0("~", cls[[k]])))
  tn <- intersect(c(paste0("w:", v), paste0(v, ":w")), names(coef(m))); stopifnot(length(tn) == 1)
  same(m$coefficients[[tn]], get(R25, model, coef, run, "riding")$b - get(R21, model, coef, run, "riding")$b)
  cbind(data.frame(wave = "2025 - 2021", model = model, coef = coef, run = run, cluster = k), grab(m, data, tn, cls[[k]]), rule = "(difference)") }))
coef <- stats::coef; nu <- setdiff(ctl, "urban"); SW <- S %>% filter(prov %in% WEST)
DF <- bind_rows(dif(S, "M1", "b4", c(riding = "feduid", `nearest reserve` = "id4")), dif(SW, "M2", "b1", c(riding = "feduid", `nearest reserve` = "id1")),
                dif(S, "M1", "b4", c(riding = "feduid", `nearest reserve` = "id4"), "without the urban control", nu), dif(SW, "M2", "b1", c(riding = "feduid", `nearest reserve` = "id1"), "without the urban control", nu))
print(DF %>% mutate(across(b:hi90, ~round(.x, 4))), row.names = FALSE, width = 220)
write.csv(bind_rows(R %>% mutate(wave = as.character(wave)), DF), file.path(tab, "t12_replication_coefficients.csv"), row.names = FALSE)

# ---- 9. Verdicts: H1a and H3 on nearest-reserve clusters, H1b on riding clusters (04b Table 1); the plan's clusters beside them ------
hr("VERDICTS")
sg <- function(x) paste(sign(x$b), x$p < .05)
verdict <- function(RR, k4) { a <- get(RR, "M1", "b4", "main", k4); m <- get(RR, "M1", "b4", "without Montreal", k4); A <- get(RR, "M1", "b4", "scenario A", k4)
  paste0(a$rule, if (grepl("supported", a$rule) && a$rule != m$rule) " [Montreal-dependent]", if (sg(a) != sg(A)) " [classification-sensitive]", " (without Montreal: ", m$rule, "; scenario A: ", A$rule, ")") }
vb1 <- function(RR, k) { a <- get(RR, "M2", "b1", "main", k); B <- get(RR, "M2", "b1", "scenario B", k); paste0(a$rule, if (sg(a) != sg(B)) " [classification-sensitive]", " (scenario B: ", B$rule, ")") }
for (w in list(list("2021", R21), list("2025", R25))) for (k in c("riding", "nearest reserve")) cat(w[[1]], "| clusters:", k, "\n   b4, H1a against H3:", verdict(w[[2]], k), "\n   b1, H1b:", vb1(w[[2]], k), "\n")

# ---- 10. Table and quantities --------------------------------------------------------------------------------
fmt <- function(x, k = 3) formatC(x, format = "f", digits = k)
lab <- c(q4 = "Log distance, nearest well-off reserve, β₄", q1 = "Log distance, nearest poor reserve, β₁", age = "Age (years)", female = "Woman", educ = "Education (1-11)", born_canada = "Born in Canada", urban = "Urban")
ms <- list(fit(main21), M1, fit(main21 %>% filter(prov %in% WEST)), M2)
cell <- function(m, t) { ct <- coeftable(m); p <- ct[t, 4]; paste0(fmt(ct[t, 1]), if (p < .001) "***" else if (p < .01) "**" else if (p < .05) "*" else "", " (", fmt(ct[t, 2]), ")") }
rows <- c(sapply(names(lab), function(t) paste("|", lab[[t]], "|", paste(sapply(ms, cell, t = t), collapse = " | "), "|")),
  paste("| Respondents (N) |", paste(sapply(ms, function(m) format(nobs(m), big.mark = ",")), collapse = " | "), "|"),
  paste("| Ridings (clusters) |", paste(c(n_distinct(main21$feduid), n_distinct(main25$feduid), n_distinct(main21$feduid[main21$prov %in% WEST]), n_distinct(w25$feduid)), collapse = " | "), "|"),
  paste("| R² |", paste(sapply(ms, function(m) fmt(r2(m, "r2"))), collapse = " | "), "|"))
writeLines(c("| | M1, 2021 | M1, 2025 | M2 (West), 2021 | M2 (West), 2025 |", "|---|---|---|---|---|", rows), file.path(tab, "t14_replication_models.md"))
cat(readLines(file.path(tab, "t14_replication_models.md")), sep = "\n")
write.csv(bind_rows(QY), file.path(tab, "t13_replication_quantities.csv"), row.names = FALSE)

# ---- 11. The regional pattern: the dated prediction of 2026-12-15 (commit 4131fc9) ------------------------------
# The model of 05_results.R (additional check 2): b4 by region in one model, b1, the controls and province fixed effects common.
hr("The regional pattern in 2025, against its dated prediction")
REG <- c("Atlantic", "Quebec", "Ontario", "Prairies", "BC")
reg <- function(d) { d$region <- factor(ifelse(d$prov %in% 10:13, "Atlantic", ifelse(d$prov == 24, "Quebec", ifelse(d$prov == 35, "Ontario",
  ifelse(d$prov %in% 46:48, "Prairies", "BC")))), REG); stopifnot(!anyNA(d$region)); d }
regional <- function(data, wave, run, t4 = "q4", id4 = "id4", extra = NULL) bind_rows(lapply(c("riding", "nearest well-off community"), function(k) {
  cl <- if (k == "riding") "feduid" else id4; v <- as.formula(paste0("~", cl)); rest <- paste(c("q1", ctl, extra), collapse = " + ")
  m <- feols(as.formula(paste0("priv3 ~ i(region, ", t4, ") + ", rest, " | prov")), data, cluster = v)
  tn <- paste0("region::", REG, ":", t4); ct <- coeftable(m)[tn, ]; ci <- confint(m)[tn, ]; df2 <- fixest::degrees_freedom(m, "t")
  C <- cbind(-1, diag(4)); dd <- C %*% ct[, 1]; Fs <- as.numeric(t(dd) %*% solve(C %*% vcov(m)[tn, tn] %*% t(C)) %*% dd) / 4
  # Quebec minus British Columbia: from the covariance matrix, and again as a coefficient with British Columbia as the reference
  w <- c(0, 1, 0, 0, -1); b <- sum(w * ct[, 1]); se <- sqrt(as.numeric(t(w) %*% vcov(m)[tn, tn] %*% w))
  m2 <- feols(as.formula(paste0("priv3 ~ ", t4, " + i(region, ", t4, ", ref = 'BC') + ", rest, " | prov")), data, cluster = v); q <- paste0("region::Quebec:", t4)
  same(c(b, se, b + c(-1, 1) * qt(.975, df2) * se), c(coeftable(m2)[q, 1:2], confint(m2)[q, ]))
  data.frame(wave = wave, run = run, cluster = k, region = c(REG, "Quebec - BC"), b = c(ct[, 1], b), se = c(ct[, 2], se), lo95 = c(ci[, 1], b - qt(.975, df2) * se),
    hi95 = c(ci[, 2], b + qt(.975, df2) * se), p = c(ct[, 4], 2 * pt(-abs(b / se), df2)), holm5 = c(p.adjust(ct[, 4], "holm"), NA),
    respondents = c(table(data$region), NA), ridings = c(tapply(data$feduid, data$region, n_distinct), NA), clusters_region = c(tapply(data[[cl]], data$region, n_distinct), NA),
    N = nobs(m), clusters = n_distinct(data[[cl]]), equal_slopes_F = Fs, df1 = 4, df2 = df2, equal_slopes_p = pf(Fs, 4, df2, lower.tail = FALSE), row.names = NULL) }))
three <- function(d, wave, extra = NULL) bind_rows(regional(d, wave, "Main", extra = extra), regional(d %>% filter(montreal == 0), wave, "(a) without Montreal", extra = extra),
  regional(d, wave, "(b) scenario A", "q4_A", "id4_A", extra = extra))
main21 <- reg(main21); main25 <- reg(main25)
G21 <- three(main21, "2021"); t8 <- read.csv(file.path(tab, "t08_regional_conditions.csv")); g8 <- G21 %>% filter(region != "Quebec - BC")
stopifnot(identical(g8$run, t8$run), identical(g8$cluster, t8$cluster), identical(g8$region, t8$region)); same(g8[, names(t8)[4:17]], t8[, 4:17])
cat("2021 regional slopes and Wald tests, three runs, both clusterings: identical to t08_regional_conditions.csv\n\n")
G25 <- three(main25, "2025")
# 2025 minus 2021, by region: one stacked model, every term free to differ between waves
S <- reg(S); for (g in REG) { S[[paste0("s_", g)]] <- S$q4 * (S$region == g); S[[paste0("d_", g)]] <- S[[paste0("s_", g)]] * S$w }
GD <- bind_rows(lapply(c("riding", "nearest well-off community"), function(k) { cl <- if (k == "riding") "feduid" else "id4"; x <- c("q1", ctl); dn <- paste0("d_", REG)
  m <- feols(as.formula(paste("priv3 ~", paste(c(paste0("s_", REG), dn, x, paste0("w:", x)), collapse = " + "), "| pw")), S, cluster = as.formula(paste0("~", cl)))
  ct <- coeftable(m)[dn, ]; ci <- confint(m)[dn, ]; df2 <- fixest::degrees_freedom(m, "t"); W <- fixest::wald(m, keep = "^d_", print = FALSE); stopifnot(W$df1 == 5)
  same(ct[, 1], G25$b[G25$run == "Main" & G25$cluster == k][1:5] - G21$b[G21$run == "Main" & G21$cluster == k][1:5])
  cat("All five slopes equal across waves,", k, "clusters: F(", W$df1, ",", W$df2, ") =", round(W$stat, 2), ", p =", signif(W$p, 3), "\n")
  data.frame(wave = "2025 - 2021", run = "Main", cluster = k, region = REG, b = ct[, 1], se = ct[, 2], lo95 = ci[, 1], hi95 = ci[, 2], p = ct[, 4], holm5 = p.adjust(ct[, 4], "holm"),
    N = nobs(m), clusters = n_distinct(S[[cl]]), df2 = df2, row.names = NULL) }))
G <- bind_rows(G21, G25, GD)
print(G %>% transmute(wave, run, cluster, region, b = round(b, 4), se = round(se, 4), lo95 = round(lo95, 4), hi95 = round(hi95, 4), p = signif(p, 3), holm5 = signif(holm5, 3), respondents, ridings, clusters_region), row.names = FALSE, width = 220)
print(G %>% filter(!is.na(equal_slopes_F)) %>% distinct(wave, run, cluster, N, clusters, F = round(equal_slopes_F, 2), df1, df2, p = signif(equal_slopes_p, 3)), row.names = FALSE, width = 220)
# the four criteria and the verdict, as the prediction words them
judge <- function(k) { x <- G25 %>% filter(run == "Main"); r <- x %>% filter(cluster == k); g <- function(n) r[r$region == n, ]; pF <- unique(x$equal_slopes_p); stopifnot(length(pF) == 2)
  a <- c(`1. equal slopes rejected, both clusterings` = all(pF < .05), `2. Quebec negative, 95% CI excludes zero` = g("Quebec")$hi95 < 0,
         `3. British Columbia positive, 95% CI excludes zero` = g("BC")$lo95 > 0, `4. Quebec - British Columbia negative, 95% CI excludes zero` = g("Quebec - BC")$hi95 < 0)
  cat("\nCriteria 2 to 4 on", k, "clusters\n"); for (i in names(a)) cat("  ", i, ":", if (a[[i]]) "MET" else "NOT MET", "\n")
  cat("   VERDICT:", if (all(a)) "replicated" else if (a[[1]] && a[[4]]) "partly replicated" else "not replicated", "\n") }
judge("riding"); judge("nearest well-off community")
write.csv(G, file.path(tab, "t15_replication_regional.csv"), row.names = FALSE)

# ---- 12. The riding's density, income and Indigenous share (05_results.R, remaining checks, item 9), on both waves ------------------
hr("The census covariates of the riding, 2021 and 2025")
cx <- read.csv("data-clean/riding_context_2021.csv"); cx <- cx[match(geo$feduid, cx$FEDUID), ]; stopifnot(!anyNA(cx$FEDUID), all(v2$FEDUID == geo$feduid))
gx <- data.frame(feduid = geo$feduid, indshare = cx$indig_share, logdens = log(cx$pop21 / v2$LANDAREA), loginc = log(cx$med_hh_inc))
cv <- c("indshare", "logdens", "loginc"); X21 <- main21 %>% left_join(gx, by = "feduid"); X25 <- main25 %>% left_join(gx, by = "feduid")
stopifnot(nrow(X21) == 12990, nrow(X25) == 11661, !anyNA(X21[, cv]), !anyNA(X25[, cv]))
forms <- list(`one national density slope` = cv, `one density slope per region` = c("i(region, logdens)", "indshare", "loginc"))
KL <- c("riding", "nearest well-off community")
nat <- function(d, wave) { nm <- d %>% filter(montreal == 0); we <- d %>% filter(prov %in% WEST); o <- list()      # M1 with the covariates, three runs; M2 (West), not a test of b4
  one <- function(model, coef, run, data, t4, term, ids) for (k in seq_along(ids)) { r <- grab(fit(data, f_rhs(t4, "q1", c(ctl, cv)), ids[k]), data, term, ids[k])
    r$rule <- if (model == "M1" && coef == "b4") rule_b4(r$lo95, r$hi95, r$lo90, r$hi90) else if (coef == "b1") rule_b1(r$lo95, r$hi95) else "(no test)"
    o[[length(o) + 1]] <<- cbind(data.frame(wave = wave, model = model, density = names(forms)[1], run = run, cluster = if (k == 1) "riding" else if (coef == "b1") "nearest poor community" else KL[2], coef = coef), r) }
  i4 <- c("feduid", "id4"); iA <- c("feduid", "id4_A")
  one("M1", "b4", "Main", d, "q4", "q4", i4); one("M1", "b4", "(a) without Montreal", nm, "q4", "q4", i4); one("M1", "b4", "(b) scenario A", d, "q4_A", "q4_A", iA)
  one("M1", "log density", "Main", d, "q4", "logdens", i4)
  one("M2 (West)", "b1", "Main", we, "q4", "q1", c("feduid", "id1")); one("M2 (West)", "b4", "Main", we, "q4", "q4", i4); bind_rows(o) }
byreg <- function(d, wave) bind_rows(lapply(names(forms), function(f) three(d, wave, forms[[f]]) %>% mutate(model = "M1, b4 by region", density = f, coef = paste0("b4, ", region)) %>% select(-region)))
N21 <- nat(X21, "2021"); B21 <- byreg(X21, "2021")
# self-check, before anything is run on 2025: the 2021 runs must be those of t09 and t10
t9 <- read.csv(file.path(tab, "t09_remaining_checks.csv")); t10 <- read.csv(file.path(tab, "t10_remaining_quantities.csv")); rl <- c(Main = "main", `(a) without Montreal` = "without Montreal", `(b) scenario A` = "scenario A")
old9 <- function(sp, tm, k) { r <- t9 %>% filter(spec == sp, term == tm, cluster == k); stopifnot(nrow(r) == 1); r }; nc <- 0
for (i in seq_len(nrow(N21))) { r <- N21[i, ]; sp <- if (r$model == "M1") paste0("M1 + riding census covariates", if (r$run != "Main") paste0(", ", rl[[r$run]])) else "M2 (West) + riding census covariates"
  if (r$coef == "log density" && r$cluster != "riding") next
  same(r[, cc], old9(sp, if (r$coef == "log density") "logdens" else if (r$model != "M1" && r$coef == "b4") "b4 (Western)" else r$coef, r$cluster)[, cc]); nc <- nc + 1 }
for (i in seq_len(nrow(B21))) { r <- B21[i, ]; if (r$coef == "b4, Quebec - BC") next
  sp <- paste0(if (r$density == names(forms)[1]) "M1 + riding census covariates by region, " else "Regional b4 with regional density slopes, ", rl[[r$run]])
  same(r[, cc[1:4]], old9(sp, r$coef, r$cluster)[, cc[1:4]]); kl <- if (r$cluster == "riding") "riding" else "nearest-reserve"
  q <- function(x) { v <- t10$value[t10$quantity == paste0(sp, ": ", x, ", ", kl, " clusters")]; stopifnot(length(v) == 1); v }
  same(c(r$equal_slopes_F, r$df2, r$equal_slopes_p), c(q("F, equal slopes"), q("df2"), q("p"))); nc <- nc + 1 }
cat("2021 with the covariates:", nc, "estimates and their tests of equal slopes identical to t09_remaining_checks.csv and t10_remaining_quantities.csv\n\n")
N25 <- nat(X25, "2025"); B25 <- byreg(X25, "2025")
# 2025 minus 2021: stacked models, every term free to differ between waves (national b4; b4 by region under each form of density)
S <- S %>% left_join(gx, by = "feduid"); for (g in REG) S[[paste0("l_", g)]] <- S$logdens * (S$region == g)
stk <- function(lead, rest, k) { cl <- if (k == "riding") "feduid" else "id4"; x <- c(lead, rest)
  for (v in x) S[[paste0("D_", v)]] <- S[[v]] * S$w
  m <- feols(as.formula(paste("priv3 ~", paste(c(x, paste0("D_", x)), collapse = " + "), "| pw")), S, cluster = as.formula(paste0("~", cl)))
  bind_rows(lapply(paste0("D_", lead), function(t) cbind(data.frame(wave = "2025 - 2021", run = "Main", cluster = k), grab(m, S, t, cl), rule = "(difference)"))) }
DD <- bind_rows(lapply(KL, function(k) { a <- stk("q4", c("q1", ctl, cv), k) %>% mutate(model = "M1", density = names(forms)[1], coef = "b4")
  same(a$b, N25$b[N25$model == "M1" & N25$coef == "b4" & N25$run == "Main" & N25$cluster == k] - N21$b[N21$model == "M1" & N21$coef == "b4" & N21$run == "Main" & N21$cluster == k])
  b <- bind_rows(lapply(names(forms), function(f) { z <- stk(paste0("s_", REG), c("q1", ctl, "indshare", "loginc", if (f == names(forms)[1]) "logdens" else paste0("l_", REG)), k) %>%
    mutate(model = "M1, b4 by region", density = f, coef = paste0("b4, ", REG))
    pk <- function(B) B$b[B$density == f & B$run == "Main" & B$cluster == k][1:5]; same(z$b, pk(B25) - pk(B21)); z$holm5 <- p.adjust(z$p, "holm"); z }))
  bind_rows(a, b) }))
K <- bind_rows(N21, N25, B21, B25, DD) %>% select(wave, model, density, run, cluster, coef, b, se, p, lo95, hi95, lo90, hi90, rule, holm5, N, clusters, equal_slopes_F, df1, df2, equal_slopes_p)
print(K %>% filter(model != "M1, b4 by region") %>% select(wave, model, run, cluster, coef, b, se, p, lo95, hi95, lo90, hi90, rule) %>% mutate(across(b:hi90, ~round(.x, 4))), row.names = FALSE, width = 220)
print(K %>% filter(model == "M1, b4 by region") %>% select(wave, density, run, cluster, coef, b, se, p, lo95, hi95, holm5) %>% mutate(across(b:holm5, ~round(.x, 4))), row.names = FALSE, width = 220)
print(K %>% filter(!is.na(equal_slopes_F)) %>% distinct(wave, density, run, cluster, N, clusters, F = round(equal_slopes_F, 2), df1, df2, p = signif(equal_slopes_p, 3)), row.names = FALSE, width = 220)
write.csv(K, file.path(tab, "t16_replication_density.csv"), row.names = FALSE)
sessionInfo()
