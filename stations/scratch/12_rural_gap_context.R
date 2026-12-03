# His question (2026-12-02): why are rural Canadians more negative towards Indigenous peoples? Step 1: riding context from
#   outside data. Builds data-clean/riding_context_2021.csv (one row per 2013-order FEDUID), then asks how much of the
#   rural/town gap on the 3-item scale the riding context explains. Station 1 evidence, NOT the paper's specification.
# Downloads: stations/scratch/12a_download_context.sh (official links; what was refused is listed there and in the notes).
# Read-only on data-clean/ except the one output CSV. No plots (Rplots.pdf is tracked). Runtime ~10 min.
#
# CROSSWALK (deviation from the brief, forced by the downloads). The 2021 Geographic Attribute File (2021 blocks with
#   2021 populations) is refused to scripts. Used instead: the Proximity Measures Database (PMD, StatCan/CMHC 2020 release,
#   NRCan mirror), which has one row per 2016 dissemination block (DB) with its 2013-order riding name and polygon.
#   - 2016 DBs nest in the 2013 ridings, so DB -> riding is exact (from the PMD's fed_name).
#   - DB -> 2016 CSD and DB -> 2016 census tract (CT): PMD centroid points in the NRCan 2016 CSD / CT polygons.
#   - 2016 CSD codes equal 2021 CSD codes wherever a CSD exists in both (checked on ISC's CWB time series file).
#   - Weights. PMD's db_pop is truncated at 999 (no block has 1,000+; 32.4M in total vs 35.2M in 2016), so blocks with
#     high-rises are lost. Fix: (1) for each 2016 DA whose code exists among 2021 DAs (table 98-10-0015), rescale its
#     blocks to the 2021 DA population, proportional to db_pop (equal shares if all are 0); (2) calibrate each riding to
#     its 2021 population (table 98-10-0010). So: 2021 populations, 2016 block geometry.
# CENSUS 2021 values (Census Profile on the 2013 ridings, GEONO=010, is refused): the data tables on www150.
#   - Indigenous identity: 98-10-0266, CSD only (no CT table exists). Shares of the private-household population.
#   - Median household total income 2020: 98-10-0058 (CT) where the block is in a 2016 CT with data, else 98-10-0057 (CSD).
#   - Low income (LIM-AT, 2020): 98-10-0104 (CT) / 98-10-0103 (CSD), same rule.
#   - 2016 CTs that were split by 2021 take the household- / universe-weighted mean of their 2021 parts (same 7-digit base).
#   - Riding value = population-weighted mean over its blocks of the block's CT or CSD value. Big cities are a single CSD,
#     so Indigenous share is flat across, e.g., Toronto's ridings (reported below).
# REMOTENESS: StatCan Index of Remoteness 2016 (17-10-0143, CSD 2016); 2021 not downloadable by script. Pop-weighted mean.
# SERVICES: PMD gravity scores (0-1, 0 = no such service within its distance threshold; blocks flagged "N/A" = NA) for
#   employment, pharmacy, childcare, health care, grocery, primary school, secondary school. Each block's score is turned
#   into its national population-weighted percentile (mid-rank, ties shared, populated blocks); riding value =
#   population-weighted mean percentile; services index = mean of the 7 riding values (0-1, higher = closer to services).
# CWB GAP (ISC Community Well-Being, 2021 and 2016, CSD): for each riding,
#   - nonind_cwb = population-weighted mean CWB of the non-Indigenous CSD parts inside the riding;
#   - fn_cwb_50km = UNWEIGHTED mean CWB of the scored First Nations CSDs within 50 km of the riding boundary (polygon to
#     polygon distance, so CSDs inside the riding count); Inuit communities excluded from both;
#   - gap = nonind_cwb - fn_cwb_50km (NA if no scored First Nations CSD within 50 km). Also the within-riding version.
# MODELS: script 11's respondents and conventions (copied verbatim), 3-item scale, rural/town + suburb (city ref.),
#   OLS, province FE, SE clustered by riding. Context variables standardized by their SD across the 335 provincial ridings
#   (unweighted). A = step (b); B = A + one block; C = A + all blocks; D = C + left-right + party ID (literal);
#   D' = C + script 11's full step (d) (adds income, religion, union). Missing CWB gap: filled with the mean + indicator.
.libPaths(c('/home/ral/R/library', .libPaths()))
suppressMessages({library(dplyr); library(tidyr); library(haven); library(sandwich); library(lmtest); library(sf); library(data.table)})
sf_use_s2(FALSE)
setwd("/home/ral/Projects/urban_proximity")
set.seed(20261202)
options(width = 250)
DL <- "data/dl_context"
num <- function(x) suppressWarnings(as.numeric(x))   # suppressed cells (.., x, F, empty) -> NA

# =========================================================================================================
# PART 1. BUILD THE RIDING CONTEXT FILE
# =========================================================================================================
cat("=================== PART 1: build riding context ===================\n")
# ---- 1a. Blocks: PMD attributes (no geometry) + centroids.
pmd_gdb <- file.path(DL, "pmd/proximity_measures_database_en.gdb")
svc <- c("employment", "pharma", "childcare", "health", "grocery", "educpri", "educsec")
db <- st_read(pmd_gdb, quiet = TRUE, query = paste("SELECT db_uid, db_pop, fed_name, cma_name, cs_name,",
              paste0(svc, "_prox", collapse = ", "), ",", paste0(svc, "_exists", collapse = ", "), "FROM proximity_measures_database")) %>%
  st_drop_geometry()
for (s in svc) db[[paste0(s, "_prox")]][db[[paste0(s, "_exists")]] == "N/A"] <- NA   # "N/A" blocks: score stored as 0
db <- db %>% select(-ends_with("_exists"))
cat("PMD blocks:", nrow(db), "| db_pop total", sum(db$db_pop), "| max db_pop", max(db$db_pop), "(truncated at 999)\n")
cen <- st_read(pmd_gdb, layer = "proximity_measures_database_centroids", quiet = TRUE) %>% select(db_uid)
stopifnot(nrow(cen) == nrow(db), setequal(cen$db_uid, db$db_uid))

# ---- 1b. DB -> riding (2013 order) from fed_name.
fed <- st_read("data/dl_fed/shp/FED_CA_2_2_ENG.shp", quiet = TRUE) %>% st_make_valid()
fed_nm <- st_drop_geometry(fed) %>% distinct(FEDUID = as.numeric(FEDNUM), ENNAME, FRNAME)
key <- trimws(sub(" ?/.*$", "", db$fed_name))   # English part (or French, e.g. "Mont-Royal / Mount Royal")
db$FEDUID <- fed_nm$FEDUID[match(key, fed_nm$ENNAME)]
db$FEDUID[is.na(db$FEDUID)] <- fed_nm$FEDUID[match(key[is.na(db$FEDUID)], fed_nm$FRNAME)]
stopifnot(!anyNA(db$FEDUID), n_distinct(db$FEDUID) == 338)
stopifnot(all(tapply(db$fed_name, db$FEDUID, n_distinct) == 1))

# ---- 1c. DB -> 2016 CSD and 2016 CT (centroid in polygon).
csd16 <- st_read(list.files(file.path(DL, "csd2016"), pattern = "gdb$", include.dirs = TRUE, full.names = TRUE), quiet = TRUE) %>%
  select(CSDUID, CSDNAME)
ct16 <- st_read(list.files(file.path(DL, "ct"), pattern = "gdb$", include.dirs = TRUE, full.names = TRUE), quiet = TRUE) %>% select(CTUID)
stopifnot(st_crs(csd16) == st_crs(cen), st_crs(ct16) == st_crs(cen))
j1 <- st_join(cen, csd16, join = st_intersects, left = TRUE) %>% st_drop_geometry() %>% distinct(db_uid, .keep_all = TRUE)
j2 <- st_join(cen, ct16, join = st_intersects, left = TRUE) %>% st_drop_geometry() %>% distinct(db_uid, .keep_all = TRUE)
db <- db %>% left_join(j1, by = "db_uid") %>% left_join(j2, by = "db_uid")
cat("Blocks without a CSD:", sum(is.na(db$CSDUID)), "| CSD name agrees with PMD cs_name:", sprintf("%.4f", mean(db$CSDNAME == db$cs_name, na.rm = TRUE)),
    "| blocks in a 2016 CT:", sum(!is.na(db$CTUID)), "\n")
# Blocks with no CSD hit (centroid on a boundary / coast): nearest CSD.
if (any(is.na(db$CSDUID))) {
  miss <- which(is.na(db$CSDUID)); pts <- cen[match(db$db_uid[miss], cen$db_uid), ]
  db$CSDUID[miss] <- csd16$CSDUID[st_nearest_feature(pts, csd16)]
}

# ---- 1d. Weights: 2021 populations on 2016 blocks.
t15 <- fread(file.path(DL, "statcan/98100015.csv"), select = c(3, 5), col.names = c("DGUID", "pop21"))[grepl("^2021S0512", DGUID)]
t15[, dauid := substr(DGUID, 10, 17)]
t10 <- fread(file.path(DL, "statcan/98100010.csv"), select = c(3, 5, 7), col.names = c("DGUID", "pop21", "pop16"))[grepl("^2013A0004", DGUID)]
t10[, FEDUID := as.numeric(substr(DGUID, 10, 14))]
stopifnot(nrow(t10) == 338, setequal(t10$FEDUID, db$FEDUID))
db <- db %>% mutate(dauid = substr(db_uid, 1, 8)) %>% group_by(dauid) %>%
  mutate(da_pmd = sum(db_pop), n_db = n()) %>% ungroup() %>%
  left_join(t15[, .(dauid, da21 = pop21)], by = "dauid") %>%
  mutate(w = ifelse(is.na(da21), db_pop, ifelse(da_pmd > 0, da21 * db_pop / da_pmd, da21 / n_db)))
cat("2016 DAs:", n_distinct(db$dauid), "| matched to a 2021 DA code:", n_distinct(db$dauid[!is.na(db$da21)]),
    "| unmatched DAs keep db_pop (", sum(db$db_pop[is.na(db$da21)]), "people )\n")
cal <- db %>% group_by(FEDUID) %>% summarise(w_sum = sum(w)) %>% left_join(t10, by = "FEDUID") %>% mutate(f = pop21 / w_sum)
cat("Riding calibration factor (2021 pop / rescaled block sum): "); print(round(quantile(cal$f, c(0, .05, .25, .5, .75, .95, 1)), 3))
cat("  for comparison, raw PMD db_pop / 2021 pop: "); print(round(quantile((db %>% group_by(FEDUID) %>% summarise(p = sum(db_pop)) %>%
    left_join(t10, by = "FEDUID") %>% mutate(r = p / pop21))$r, c(0, .05, .5, .95, 1)), 3))
db <- db %>% left_join(cal %>% select(FEDUID, f), by = "FEDUID") %>% mutate(w = w * f) %>% select(-f)
stopifnot(abs(sum(db$w) - sum(t10$pop21)) < 1)

# ---- 1e. Census 2021 tables.
# Indigenous identity (CSD). Pre-filter the 530 MB file to the total rows.
f266 <- file.path(DL, "statcan/98100266.csv")
ind <- fread(cmd = sprintf("(head -1 %s; grep -E '2021A0005[0-9]{7},Total - Registered or Treaty Indian status,Total - Gender,Count,Total - Age,' %s)", f266, f266))
stopifnot(all(ind$`Statistics (3)` == "Count"), all(ind$`Age (20)` == "Total - Age"))
cn <- names(ind)
pick <- function(k) { j <- grep(paste0("\\[", k, "\\]$"), cn); stopifnot(length(j) == 1); num(ind_raw[[j]]) }   # column by its [k] index
ind_raw <- ind
ind <- data.table(CSDUID = substr(ind_raw$DGUID, 10, 16))   # vectors built from ind_raw (data.table() cannot see `ind` while rebuilding it)
stopifnot(grepl("Total - Indigenous identity", cn[grep("\\[1\\]$", cn)]), grepl("First Nations", cn[grep("\\[4\\]$", cn)]),
          grepl("Inuk", cn[grep("\\[6\\]$", cn)]))
ind[, `:=`(ind_tot = pick(1), ind_n = pick(2), fn_n = pick(4), metis_n = pick(5), inuit_n = pick(6))]   # [3] single responses, [4]-[6] single FN/Metis/Inuk
ind <- ind[!is.na(ind_tot) & ind_tot > 0]; rm(ind_raw)
ind[, `:=`(indig_share = ind_n / ind_tot, fn_share = fn_n / ind_tot, metis_share = metis_n / ind_tot, inuit_share = inuit_n / ind_tot)]
cat("Indigenous identity: CSDs with data", nrow(ind), "\n")

# Household income: median household total income (2020), all household sizes and types.
read_inc <- function(f, geo_re) {
  x <- fread(f, encoding = "UTF-8"); names(x) <- sub("^﻿", "", names(x))
  x <- x[grepl(geo_re, DGUID) & grepl("^Total", x[[4]]) & grepl("^Total", x[[5]])]
  data.table(DGUID = x$DGUID, hh_n = num(x[[grep("Number of households \\(2021\\)", names(x))]]),
             med_hh_inc = num(x[[grep("Median household total income \\(2020\\)", names(x))]]))
}
read_li <- function(f, geo_re) {
  x <- fread(f, encoding = "UTF-8"); names(x) <- sub("^﻿", "", names(x))
  x <- x[grepl(geo_re, DGUID) & grepl("^Total", `Gender (3a)`) & `Year (2)` == 2020 & grepl("^Total", `Age (8)`)]
  data.table(DGUID = x$DGUID, li_univ = num(x[[grep("Total - Individual low-income status based on low-income measure, after tax", names(x))]]),
             li_n = num(x[[grep("In low income \\(LIM-AT\\)", names(x))]]))
}
inc_csd <- read_inc(file.path(DL, "statcan/98100057.csv"), "^2021A0005")[, CSDUID := substr(DGUID, 10, 16)]
li_csd  <- read_li(file.path(DL, "statcan/98100103.csv"), "^2021A0005")[, CSDUID := substr(DGUID, 10, 16)]
inc_ct  <- read_inc(file.path(DL, "statcan/98100058.csv"), "^2021S0507")[, CT21 := substr(DGUID, 10, 19)]
li_ct   <- read_li(file.path(DL, "statcan/98100104.csv"), "^2021S0507")[, CT21 := substr(DGUID, 10, 19)]
stopifnot(!anyDuplicated(inc_csd$CSDUID), !anyDuplicated(li_csd$CSDUID), !anyDuplicated(inc_ct$CT21), !anyDuplicated(li_ct$CT21))
cat("Income: CSDs", sum(!is.na(inc_csd$med_hh_inc)), "| CTs", sum(!is.na(inc_ct$med_hh_inc)), "| low income: CSDs", sum(!is.na(li_csd$li_n)),
    "| CTs", sum(!is.na(li_ct$li_n)), "\n")
# 2016 CT -> 2021 CT: exact code, else the 2021 CTs with the same 7-character base (CMA + 4 digits), weighted.
ct_map <- function(ct16_codes) {
  ct16_codes <- unique(na.omit(ct16_codes))
  ic <- inc_ct[!is.na(med_hh_inc) & !is.na(hh_n)]; lc <- li_ct[!is.na(li_n) & !is.na(li_univ)]
  ex_i <- ic[match(ct16_codes, CT21)]; ex_l <- lc[match(ct16_codes, CT21)]
  base <- substr(ct16_codes, 1, 7)
  agg_i <- ic[, .(med = sum(med_hh_inc * hh_n) / sum(hh_n)), by = .(b = substr(CT21, 1, 7))]
  agg_l <- lc[, .(li = sum(li_n) / sum(li_univ)), by = .(b = substr(CT21, 1, 7))]
  data.table(CTUID = ct16_codes,
             ct_med = ifelse(!is.na(ex_i$med_hh_inc), ex_i$med_hh_inc, agg_i$med[match(base, agg_i$b)]),
             ct_li = ifelse(!is.na(ex_l$li_n), ex_l$li_n / ex_l$li_univ, agg_l$li[match(base, agg_l$b)]),
             ct_how = ifelse(!is.na(ex_i$med_hh_inc), "exact", ifelse(base %in% agg_i$b, "base", "none")))
}
ctv <- ct_map(db$CTUID)
cat("2016 CTs with blocks:", nrow(ctv), "| value from exact 2021 code:", sum(ctv$ct_how == "exact"), "| from 2021 parts:", sum(ctv$ct_how == "base"),
    "| none:", sum(ctv$ct_how == "none"), "\n")

# Remoteness 2016 (CSD 2016).
ir <- fread(file.path(DL, "statcan/17100143.csv"))[grepl("^2016A0005", DGUID) & Characteristics == "Index of remoteness",
                                                  .(CSDUID = substr(DGUID, 10, 16), ir = num(VALUE))]
# CWB 2021 and 2016 (CSD).
cwb21 <- fread(file.path(DL, "cwb/CWB_2021.csv"), encoding = "UTF-8")
cwb21 <- data.table(CSDUID = sprintf("%07d", cwb21$`CSD Code 2021`), csd_name21 = cwb21$`CSD Name 2021`, cwb21 = num(cwb21$`CWB 2021`),
                    type21 = cwb21$`Community Type 2021`)
cwb16 <- fread(file.path(DL, "cwb/CWB_2016_DATA_eng.csv"), encoding = "Latin-1")
cwb16 <- data.table(CSDUID = sprintf("%07d", cwb16[[1]]), cwb16 = num(cwb16[[8]]), type16 = sub(" /.*$", "", cwb16[[9]]))
cat("CWB community types 2021:"); print(table(cwb21$type21)); cat("CWB community types 2016:"); print(table(cwb16$type16))

# ---- 1f. Attach to blocks and aggregate to ridings.
db <- db %>% left_join(ind[, .(CSDUID, indig_share, fn_share, metis_share, inuit_share)], by = "CSDUID") %>%
  left_join(inc_csd[, .(CSDUID, csd_med = med_hh_inc)], by = "CSDUID") %>%
  left_join(li_csd[, .(CSDUID, csd_li = li_n / li_univ)], by = "CSDUID") %>%
  left_join(ctv, by = "CTUID") %>%
  mutate(med_inc = ifelse(!is.na(ct_med), ct_med, csd_med), lowinc = ifelse(!is.na(ct_li), ct_li, csd_li),
         inc_level = ifelse(!is.na(ct_med), "CT", ifelse(!is.na(csd_med), "CSD", NA))) %>%
  left_join(ir, by = "CSDUID") %>%
  left_join(cwb21[, .(CSDUID, cwb21, type21)], by = "CSDUID") %>% left_join(cwb16[, .(CSDUID, cwb16, type16)], by = "CSDUID") %>%
  mutate(outside_cmaca = as.numeric(is.na(cma_name) | cma_name %in% c("", "N/A")))   # PMD codes "outside CMA/CA" as "N/A"
# Services: national population-weighted mid-rank percentile among populated blocks.
wpct <- function(x, w) { ok <- !is.na(x) & w > 0; out <- rep(NA_real_, length(x))
  o <- order(x[ok]); xs <- x[ok][o]; ws <- w[ok][o]; cw <- cumsum(ws) / sum(ws)
  hi <- cw[findInterval(x[ok], xs)]                 # share with value <= x
  lo <- c(0, cw)[findInterval(x[ok], xs, left.open = TRUE) + 1]   # share with value < x
  out[ok] <- (lo + hi) / 2; out }
for (s in svc) db[[paste0("pct_", s)]] <- wpct(db[[paste0(s, "_prox")]], db$w)
wm <- function(x, w) { ok <- !is.na(x) & w > 0; if (!any(ok)) NA_real_ else sum(x[ok] * w[ok]) / sum(w[ok]) }
wcov <- function(x, w) sum(w[!is.na(x)]) / sum(w)
rid <- db %>% group_by(FEDUID) %>% summarise(
  pop21 = sum(w),
  indig_share = wm(indig_share, w), fn_share = wm(fn_share, w), metis_share = wm(metis_share, w), inuit_share = wm(inuit_share, w),
  indig_cov = wcov(indig_share, w),
  med_hh_inc = wm(med_inc, w), lowinc_limat = wm(lowinc, w), inc_cov = wcov(med_inc, w), inc_ct_share = wcov(ifelse(inc_level == "CT", 1, NA), w),
  outside_cmaca = wm(outside_cmaca, w),
  remote_ir2016 = wm(ir, w), ir_cov = wcov(ir, w),
  across(starts_with("pct_"), ~ wm(.x, w), .names = "svc_{sub('pct_', '', .col)}"),
  nonind_cwb21 = wm(ifelse(type21 == "Non-Indigenous Community", cwb21, NA), w),
  nonind_cwb16 = wm(ifelse(type16 == "Non-Indigenous Community", cwb16, NA), w),
  n_csd = n_distinct(CSDUID), .groups = "drop") %>%
  mutate(services_index = rowMeans(across(all_of(paste0("svc_", svc)))))
# Ridings whose Indigenous share comes from a CSD that spans several ridings.
big <- db %>% group_by(CSDUID) %>% summarise(k = n_distinct(FEDUID)) %>% filter(k > 1)
main_csd <- db %>% group_by(FEDUID, CSDUID) %>% summarise(w = sum(w), .groups = "drop") %>% group_by(FEDUID) %>% slice_max(w, n = 1, with_ties = FALSE)
rid <- rid %>% left_join(main_csd %>% transmute(FEDUID, main_csd = CSDUID, main_csd_share = w / rid$pop21[match(FEDUID, rid$FEDUID)]), by = "FEDUID") %>%
  mutate(main_csd_spans = main_csd %in% big$CSDUID)

# ---- 1g. First Nations CSDs within 50 km (and inside) of each riding.
fedp <- fed %>% group_by(FEDUID = as.numeric(FEDNUM)) %>% summarise(geometry = st_union(geometry), .groups = "drop") %>% st_transform(st_crs(csd16))
fn21 <- csd16 %>% inner_join(cwb21[type21 == "First Nations Community", .(CSDUID, cwb21)], by = "CSDUID")
fn16 <- csd16 %>% inner_join(cwb16[type16 == "First Nations Community", .(CSDUID, cwb16)], by = "CSDUID")
cat("First Nations CSDs (CWB 2021):", sum(cwb21$type21 == "First Nations Community"), "| found in 2016 CSD polygons:", nrow(fn21),
    "| scored:", sum(!is.na(fn21$cwb21)), "\n")
cat("  2021 First Nations CSDs not in the 2016 polygons (dropped):", paste(cwb21[type21 == "First Nations Community" & !CSDUID %in% csd16$CSDUID,
    paste0(csd_name21, " (", CSDUID, ")")], collapse = "; "), "\n")
cat("  of these, with a CWB 2021 score:", cwb21[type21 == "First Nations Community" & !CSDUID %in% csd16$CSDUID, sum(!is.na(cwb21))], "\n")
fn_near <- function(fnp, val, dist) {
  hits <- st_is_within_distance(fedp, fnp, dist = dist)
  data.frame(FEDUID = fedp$FEDUID, n_all = lengths(hits), n_scored = sapply(hits, function(h) sum(!is.na(fnp[[val]][h]))),
             mean_cwb = sapply(hits, function(h) { v <- fnp[[val]][h]; if (all(is.na(v))) NA_real_ else mean(v, na.rm = TRUE) }))
}
fsimp <- function(x) st_simplify(x, dTolerance = 100, preserveTopology = TRUE)   # 100 m tolerance, speed only
fn21s <- fsimp(fn21); fn16s <- fsimp(fn16)
n50_21 <- fn_near(fn21s, "cwb21", 50000); in_21 <- fn_near(fn21s, "cwb21", 0); n50_16 <- fn_near(fn16s, "cwb16", 50000)
rid <- rid %>%
  left_join(n50_21 %>% transmute(FEDUID, n_fn_50km = n_all, n_fn_scored_50km = n_scored, fn_cwb21_50km = mean_cwb), by = "FEDUID") %>%
  left_join(in_21 %>% transmute(FEDUID, n_fn_in = n_all, fn_cwb21_in = mean_cwb), by = "FEDUID") %>%
  left_join(n50_16 %>% transmute(FEDUID, fn_cwb16_50km = mean_cwb), by = "FEDUID") %>%
  mutate(cwb_gap21_50km = nonind_cwb21 - fn_cwb21_50km, cwb_gap21_in = nonind_cwb21 - fn_cwb21_in,
         cwb_gap16_50km = nonind_cwb16 - fn_cwb16_50km)
stopifnot(nrow(rid) == 338, !anyDuplicated(rid$FEDUID))

# ---- 1h. Checks and save.
prov <- rid$FEDUID < 60000
cat("\nRidings:", nrow(rid), "(", sum(prov), "provincial ) | population check vs 98-10-0010:", all(abs(rid$pop21 - t10$pop21[match(rid$FEDUID, t10$FEDUID)]) < 1), "\n")
cat("Population share with: Indigenous identity data", sprintf("%.4f", weighted.mean(rid$indig_cov, rid$pop21)), "| income", sprintf("%.4f", weighted.mean(rid$inc_cov, rid$pop21)),
    "| income from a CT", sprintf("%.3f", weighted.mean(rid$inc_ct_share, rid$pop21)), "| remoteness", sprintf("%.4f", weighted.mean(rid$ir_cov, rid$pop21)), "\n")
cat("Ridings whose largest CSD spans several ridings (Indigenous share partly flat across them):", sum(rid$main_csd_spans & prov), "of", sum(prov),
    "; of these, the largest CSD holds >= 90% of the riding:", sum(rid$main_csd_spans & rid$main_csd_share >= .9 & prov), "\n")
cat("Provincial ridings with no scored First Nations CSD within 50 km (gap NA):", sum(is.na(rid$cwb_gap21_50km) & prov),
    "| with a First Nations CSD inside:", sum(rid$n_fn_in > 0 & prov), "\n")
cat("Indigenous share, national check (riding pop-weighted mean):", sprintf("%.4f", weighted.mean(rid$indig_share, rid$pop21, na.rm = TRUE)),
    "(98-10-0266 Canada: 1,807,250 / 36,328,475 = .0497)\n")
ctx_out <- rid %>% transmute(
  FEDUID, pop21 = round(pop21),
  indig_share, fn_share, metis_share, inuit_share, indig_data_cov = indig_cov,
  med_hh_inc, lowinc_limat, inc_data_cov = inc_cov, inc_from_ct = inc_ct_share,
  outside_cmaca, remote_ir2016, ir_data_cov = ir_cov,
  across(starts_with("svc_")), services_index,
  nonind_cwb21, fn_cwb21_50km, cwb_gap21_50km, n_fn_50km, n_fn_scored_50km, n_fn_in, fn_cwb21_in, cwb_gap21_in,
  nonind_cwb16, fn_cwb16_50km, cwb_gap16_50km,
  n_csd, main_csd, main_csd_share, main_csd_spans) %>%
  mutate(across(where(is.double) & !c(FEDUID, pop21, n_fn_50km, n_fn_scored_50km, n_fn_in, n_csd), ~ round(.x, 5))) %>% arrange(FEDUID)
fwrite(ctx_out, "data-clean/riding_context_2021.csv")
cat("Wrote data-clean/riding_context_2021.csv:", nrow(ctx_out), "rows,", ncol(ctx_out), "columns\n")
cat("\nRiding-level summary (335 provincial ridings):\n")
print(t(sapply(ctx_out %>% filter(FEDUID < 60000) %>% select(indig_share, med_hh_inc, lowinc_limat, outside_cmaca, remote_ir2016, services_index,
       nonind_cwb21, fn_cwb21_50km, cwb_gap21_50km, n_fn_50km, cwb_gap16_50km), function(x)
  round(c(n = sum(!is.na(x)), mean = mean(x, na.rm = TRUE), sd = sd(x, na.rm = TRUE), min = min(x, na.rm = TRUE), med = median(x, na.rm = TRUE),
          max = max(x, na.rm = TRUE)), 3))))
cat("Services: Cronbach alpha of the 7 riding-level percentiles:", round(psych::alpha(ctx_out %>% filter(FEDUID < 60000) %>%
    select(starts_with("svc_")), warnings = FALSE)$total$raw_alpha, 3), "\n")
rm(db, cen, j1, j2); invisible(gc())

# =========================================================================================================
# PART 2. MODELS
# =========================================================================================================
cat("\n\n=================== PART 2: models ===================\n")
# ---- 2a. Respondents: verbatim from scratch/11, section 1 (no riding-geometry columns needed here).
v2 <- read.csv("data-clean/proximity_fed_v2.csv")
ad <- readRDS("data-clean/analysis_dataset.rds")
inc_num <- as.numeric(ad$cps21_income_number); inc_cat <- as.numeric(zap_labels(ad$cps21_income_cat))
stopifnot(all(is.na(inc_cat) | inc_num %in% c(-99, 0)))
inc_from_num <- ifelse(inc_num == -99 | inc_num >= 1e7, NA,
                       as.numeric(cut(inc_num, c(-Inf, 0, 30000, 60000, 90000, 110000, 150000, 200000, Inf))))
income <- ifelse(!is.na(inc_cat), ifelse(inc_cat %in% 1:8, inc_cat, NA), inc_from_num)
rev01 <- function(x, dk) { x <- zap_labels(x); x[x == dk] <- NA; x }
relig_raw <- zap_labels(ad$cps21_religion)
d <- ad %>% transmute(
  favors  = { x <- rev01(pes21_ab_favors, 6);  (x - 1) / 4 },
  deserve = { x <- rev01(pes21_ab_deserve, 6); ((6 - x) - 1) / 4 },
  colon   = { x <- rev01(pes21_ab_col, 6);     ((6 - x) - 1) / 4 },
  age = as.numeric(cps21_age),
  female = ifelse(zap_labels(cps21_genderid) == 2, 1, ifelse(zap_labels(cps21_genderid) == 1, 0, NA)),
  educ = ifelse(zap_labels(cps21_education) == 12, NA, zap_labels(cps21_education)),
  born_canada = ifelse(zap_labels(cps21_bornin_canada) == 1, 1, ifelse(zap_labels(cps21_bornin_canada) == 2, 0, NA)),
  income = income,
  relig = case_when(relig_raw %in% 1:2 ~ "none", relig_raw == 10 ~ "catholic",
                    relig_raw %in% c(8, 9, 13, 15:21) ~ "protestant",
                    relig_raw %in% c(3:7, 11, 12, 14, 22) ~ "other"),
  union = ifelse(zap_labels(cps21_union) == 1, 1, ifelse(zap_labels(cps21_union) == 2, 0, NA)),
  lr = { x <- as.numeric(cps21_lr_scale_bef_1); x[x == -99] <- NA; x },
  party = c("LPC", "CPC", "NDP", "BQ", "green_other", "green_other", "none", NA)[zap_labels(cps21_fed_id)],
  urban = ifelse(zap_labels(pes21_rural_urban) %in% 1:5, zap_labels(pes21_rural_urban), NA),
  province = zap_labels(cps21_province), feduid = as.numeric(feduid),
  is_indigenous = zap_labels(cps21_vismin_4) == 1) %>%
  mutate(scale3 = (favors + deserve + colon) / 3, rt = as.numeric(urban %in% 1:3), sub = as.numeric(urban == 4)) %>%
  filter(!is_indigenous %in% TRUE, !is.na(urban), feduid %in% v2$FEDUID)

# ---- 2b. Context variables, standardized by their SD across the 335 provincial ridings (unweighted).
cx <- ctx_out %>% filter(FEDUID < 60000) %>% transmute(feduid = FEDUID,
  indig = indig_share, loginc = log(med_hh_inc), lowinc = lowinc_limat, remote = remote_ir2016, services = services_index,
  gap = cwb_gap21_50km)
raw_sd <- sapply(cx[-1], sd, na.rm = TRUE)
cx <- cx %>% mutate(across(-feduid, ~ (.x - mean(.x, na.rm = TRUE)) / sd(.x, na.rm = TRUE)),
                    nogap = as.numeric(is.na(gap)), gap_f = ifelse(is.na(gap), 0, gap))   # 0 = riding mean of the gap
stopifnot(!anyNA(cx %>% select(-gap)))
d <- d %>% left_join(cx, by = "feduid")
blocks <- list(`Indigenous share` = "indig", `Income / low income` = c("loginc", "lowinc"), Remoteness = "remote",
               `Services index` = "services", `CWB gap` = c("gap_f", "nogap"))
ctxv <- unlist(blocks, use.names = FALSE)

# ---- 2c. Helpers (as in 11).
CB <- "age + female + educ + born_canada"; CC <- paste(CB, "+ factor(income) + factor(relig) + union"); CD <- paste(CC, "+ lr + factor(party)")
vars_b <- c("age", "female", "educ", "born_canada"); vars_d <- c(vars_b, "income", "relig", "union", "lr", "party")
base_vars <- c("rt", "sub", "urban", "province", "feduid")
star <- function(p) ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .1, "+", "")))
fit <- function(y, rhs, data) { m <- lm(as.formula(paste(y, "~", rhs)), data = data); list(m = m, V = vcovCL(m, cluster = ~ feduid)) }
co <- function(f, x) { b <- coef(f$m)[[x]]; se <- sqrt(f$V[x, x]); c(b = b, se = se, p = 2 * pnorm(-abs(b / se))) }
cc_on <- function(data, vars) data %>% filter(if_all(all_of(vars), ~ !is.na(.)))
fmt <- function(b, se, p) sprintf("%+.3f (%.3f)%s", b, se, star(p))
fz <- function(z) fmt(z[["b"]], z[["se"]], z[["p"]])

# ---- 2d. Reproduce script 11, then the samples.
s11 <- cc_on(d, c("scale3", base_vars, vars_d))
cat("Script 11 common sample:", nrow(s11), "(11 reports 10,316) | (b)", fz(co(fit("scale3", paste("rt + sub +", CB, "+ factor(province)"), s11), "rt")),
    "(11: +.070) | (d)", fz(co(fit("scale3", paste("rt + sub +", CD, "+ factor(province)"), s11), "rt")), "(11: +.043)\n")
s <- cc_on(s11, ctxv)
cat("Context-complete common sample:", nrow(s), "respondents in", n_distinct(s$feduid), "ridings | with no scored First Nations CSD within 50 km:",
    sum(s$nogap), "respondents in", n_distinct(s$feduid[s$nogap == 1]), "ridings\n")
sb <- cc_on(d, c("scale3", base_vars, vars_b, ctxv))
cat("Step-(b)-complete sample (for reference):", nrow(sb), "\n")

# ---- 2e. Models A-D on the common sample.
A <- paste("rt + sub +", CB, "+ factor(province)")
mods <- c(list(A = A), setNames(lapply(blocks, function(b) paste(A, "+", paste(b, collapse = " + "))), paste0("B: + ", names(blocks))),
          list(C = paste(A, "+", paste(ctxv, collapse = " + ")),
               D = paste(A, "+", paste(ctxv, collapse = " + "), "+ lr + factor(party)"),
               `D': C + all step-(d) controls` = paste("rt + sub +", CD, "+ factor(province) +", paste(ctxv, collapse = " + "))))
fits <- lapply(mods, function(r) fit("scale3", r, s))
bA <- co(fits$A, "rt")[["b"]]
t_gap <- bind_rows(lapply(names(fits), function(k) { z <- co(fits[[k]], "rt"); zs <- co(fits[[k]], "sub")
  data.frame(model = k, N = nobs(fits[[k]]$m), rural_town = fz(z), CI = sprintf("[%+.3f, %+.3f]", z[["b"]] - 1.96 * z[["se"]], z[["b"]] + 1.96 * z[["se"]]),
             pct_of_A = round(100 * z[["b"]] / bA), suburb = fz(zs)) }))
cat("\nRural/town minus city, 3-item scale, common sample, SE clustered by riding:\n"); print(t_gap, row.names = FALSE, right = FALSE)
cat("Step (a) [province FE only] on this sample:", fz(co(fit("scale3", "rt + sub + factor(province)", s), "rt")),
    "| A on the step-(b)-complete sample:", fz(co(fit("scale3", A, sb), "rt")), "| C there:",
    fz(co(fit("scale3", paste(A, "+", paste(ctxv, collapse = " + ")), sb), "rt")), "\n")

# Context coefficients (per riding SD; nogap = riding has no scored First Nations CSD within 50 km).
t_ctx <- bind_rows(lapply(ctxv, function(v) {
  bk <- names(blocks)[sapply(blocks, function(b) v %in% b)]
  data.frame(variable = v, block = bk, B = fz(co(fits[[paste0("B: + ", bk)]], v)), C = fz(co(fits$C, v)), D = fz(co(fits$D, v)),
             Dprime = fz(co(fits[[length(fits)]], v)))
}))
# Is the services index a services effect or a riding-urbanness effect? Same model with the riding's share of population
# outside any CMA/CA (a riding-level copy of the rural treatment, deliberately NOT one of the five blocks).
urb <- ctx_out %>% filter(FEDUID < 60000) %>% transmute(feduid = FEDUID, outcma = (outside_cmaca - mean(outside_cmaca)) / sd(outside_cmaca))
s <- s %>% left_join(urb, by = "feduid")
cat("Check, riding urbanness: A + share outside CMA/CA (per SD):", fz(co(fit("scale3", paste(A, "+ outcma"), s), "rt")),
    "| A + services + outside CMA/CA:", fz(co(fit("scale3", paste(A, "+ services + outcma"), s), "rt")),
    "| C + outside CMA/CA:", fz(co(fit("scale3", paste(mods$C, "+ outcma"), s), "rt")), "\n")
fu <- fit("scale3", paste(mods$C, "+ outcma"), s)
cat("  in C + outside CMA/CA: services", fz(co(fu, "services")), "| outside CMA/CA", fz(co(fu, "outcma")),
    "| corr(services, outside CMA/CA) across ridings", round(cor(cx$services, urb$outcma[match(cx$feduid, urb$feduid)]), 2), "\n")

cat("\nContext coefficients (per 1 SD across provincial ridings; outcome 0-1). Raw SDs:",
    paste(sprintf("%s %.4g", names(raw_sd), raw_sd), collapse = ", "), "\n")
print(t_ctx, row.names = FALSE, right = FALSE)
cat("Joint Wald test of all context variables in C (clustered):")
wt <- waldtest(fits$A$m, fits$C$m, vcov = fits$C$V, test = "F"); cat(sprintf(" F = %.2f, p = %.3g\n", wt$F[2], wt$`Pr(>F)`[2]))

# ---- 2f. Gelbach: A -> C and A -> D. Base = A; blocks of added covariates. Cluster bootstrap by riding.
gel_setup <- function(added_rhs, blk_of) {
  X1 <- model.matrix(as.formula(paste("~", A)), s); X2 <- model.matrix(as.formula(paste("~", added_rhs)), s)[, -1, drop = FALSE]
  list(X1 = X1, X2 = X2, blk = blk_of(colnames(X2)))
}
blk_ctx <- function(cn) sapply(cn, function(x) { h <- names(blocks)[sapply(blocks, function(b) x %in% b)]; if (length(h)) h else "left-right + party ID" })
gel <- function(G, rows) {
  y <- s$scale3[rows]; Xa <- G$X1[rows, , drop = FALSE]; Xb <- G$X2[rows, , drop = FALSE]
  b_base <- qr.coef(qr(Xa), y)[["rt"]]
  full <- qr.coef(qr(cbind(Xa, Xb)), y); beta <- full[colnames(Xb)]; beta[is.na(beta)] <- 0
  Gm <- qr.coef(qr(Xa), Xb); Gm <- if (is.matrix(Gm)) Gm["rt", ] else Gm[["rt"]]; Gm[is.na(Gm)] <- 0
  dl <- tapply(Gm * beta, G$blk, sum)
  c(base = b_base, full = full[["rt"]], explained = sum(dl), dl)
}
cl <- split(seq_len(nrow(s)), s$feduid); B_REPS <- 500
run_gel <- function(added_rhs, label) {
  G <- gel_setup(added_rhs, blk_ctx); g0 <- gel(G, seq_len(nrow(s)))
  stopifnot(abs(g0[["base"]] - g0[["full"]] - g0[["explained"]]) < 1e-10)
  gb <- t(replicate(B_REPS, gel(G, unlist(cl[sample(length(cl), replace = TRUE)], use.names = FALSE))))
  out <- data.frame(term = names(g0), est = g0, boot_se = apply(gb, 2, sd), lo = apply(gb, 2, quantile, .025), hi = apply(gb, 2, quantile, .975),
                    pct_of_A_gap = 100 * g0 / g0[["base"]])
  cat("\nGelbach,", label, "(common sample; cluster bootstrap by riding,", B_REPS, "reps):\n")
  print(out %>% mutate(across(c(est, boot_se, lo, hi), ~ round(., 4)), pct_of_A_gap = round(pct_of_A_gap, 1)), row.names = FALSE)
  invisible(out)
}
g_AC <- run_gel(paste(ctxv, collapse = " + "), "A -> C (context blocks)")
g_AD <- run_gel(paste(paste(ctxv, collapse = " + "), "+ lr + factor(party)"), "A -> D (context blocks + left-right + party ID)")
cat("Rural/town - city differences in the riding context (Gamma: coefficient of rt in a regression of each variable on A's regressors):\n")
X1 <- model.matrix(as.formula(paste("~", A)), s); print(round(qr.coef(qr(X1), as.matrix(s[, ctxv]))["rt", ], 3))

# ---- 2g. Does the CWB gap moderate the rural gap?
cat("\nRural x CWB gap (gap per riding SD; ridings without a gap: gap_f = 0 and nogap = 1, both interacted):\n")
for (k in c("A", "C")) {
  f <- fit("scale3", paste(mods[[k]], if (k == "A") "+ gap_f + nogap", "+ rt:gap_f + sub:gap_f + rt:nogap + sub:nogap"), s)
  g <- setNames(rep(0, length(coef(f$m))), names(coef(f$m))); g[c("gap_f", "rt:gap_f")] <- 1
  rs <- c(b = sum(g * coef(f$m)), se = sqrt(drop(t(g) %*% f$V %*% g))); rs["p"] <- 2 * pnorm(-abs(rs[["b"]] / rs[["se"]]))
  cat(sprintf("  on %s: gap slope, city %s | rural/town slope %s | rt x gap %s | sub x gap %s | rural/town gap at mean CWB gap %s\n", k,
              fz(co(f, "gap_f")), fz(rs), fz(co(f, "rt:gap_f")), fz(co(f, "sub:gap_f")), fz(co(f, "rt"))))
}
sg <- s %>% filter(nogap == 0)
cat("Robustness, only ridings with a gap (N =", nrow(sg), "in", n_distinct(sg$feduid), "ridings):\n")
ctx_ng <- setdiff(ctxv, "nogap")
for (k in c("B", "C")) {
  rhs <- if (k == "B") paste(A, "+ gap_f") else paste(A, "+", paste(ctx_ng, collapse = " + "))
  f0 <- fit("scale3", rhs, sg); f1 <- fit("scale3", paste(rhs, "+ rt:gap_f + sub:gap_f"), sg)
  cat(sprintf("  %s: rural/town %s (A on this sample %s) | gap %s | rt x gap %s\n", if (k == "B") "A + gap" else "C", fz(co(f0, "rt")),
              fz(co(fit("scale3", A, sg), "rt")), fz(co(f0, "gap_f")), fz(co(f1, "rt:gap_f"))))
}
cat("Same with the 2016 CWB gap (A + gap16 + interaction, ridings with a 2016 gap):\n")
g16 <- ctx_out %>% filter(FEDUID < 60000) %>% transmute(feduid = FEDUID, gap16 = (cwb_gap16_50km - mean(cwb_gap16_50km, na.rm = TRUE)) / sd(cwb_gap16_50km, na.rm = TRUE))
s16 <- s %>% left_join(g16, by = "feduid") %>% filter(!is.na(gap16))
f16 <- fit("scale3", paste(A, "+ gap16 + rt:gap16 + sub:gap16"), s16)
cat(sprintf("  N = %d: gap16 %s | rt x gap16 %s\n", nobs(f16$m), fz(co(f16, "gap16")), fz(co(f16, "rt:gap16"))))

# ---- 2h. Multicollinearity.
cat("\nCorrelations among context variables, 335 provincial ridings (gap: ridings with a gap):\n")
print(round(cor(cx %>% select(indig, loginc, lowinc, remote, services, gap), use = "pairwise.complete.obs"), 2))
cat("Respondent-level correlation of rural/town with each context variable (common sample):\n")
print(round(sapply(s[, c("indig", "loginc", "lowinc", "remote", "services", "gap_f", "nogap")], function(x) cor(x, s$rt)), 2))
Xc <- model.matrix(fits$C$m)[, -1]
vif <- sapply(ctxv, function(v) { r2 <- summary(lm(Xc[, v] ~ Xc[, setdiff(colnames(Xc), v)]))$r.squared; 1 / (1 - r2) })
cat("VIF in model C (each context variable on all other regressors incl. rt, sub, controls, province FE):\n"); print(round(vif, 2))
cat("\nDone.\n")
