# Visible-commerce reserves (his reframing, 2026-12-02): what matters is not a reserve's measured wealth
# but whether it sells to the city (casinos / gaming halls, tobacco retail visible to non-Indigenous buyers).
# Station 1 evidence for choosing the question, NOT a model specification for the paper.
# Specification: identical to scratch/06 and 07 (= script 04): OLS, controls age + female + educ + born_canada,
# province FE, SE clustered by feduid, non-Indigenous respondents. Only the distance variable changes:
#   log_dist_com = log(km to nearest commerce reserve + 1); log_dist_non = same, nearest NON-commerce reserve.
# Inputs: data-clean/commerce_reserves.csv (built for this test, sources in the file), reserves_expanded.rds,
#   proximity_fed_v2.csv (baseline check only), analysis_dataset.rds; EC 2013 FED file (downloaded by 07);
#   NRCan mirror of StatCan's CMA boundary file (2016 vintage) for Montreal CMA, downloaded into data/ (gitignored).
# Read-only on data-clean/ except that commerce_reserves.csv is new. No plots (Rplots.pdf is tracked).
.libPaths(c('/home/ral/R/library', .libPaths()))
suppressMessages({library(dplyr); library(haven); library(sandwich); library(lmtest); library(sf)})
sf_use_s2(FALSE)
setwd("/home/ral/Projects/urban_proximity")

# ---------------------------------------------------------------------------------------------------------
# 0. Geometry: verbatim from scratch/07 (EC 2013 ridings, plain centroids in EPSG:3347, reserve centroids).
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
# 1. Baseline check: rebuild v2's distances; must reproduce scratch/07 (cor .992 / .995 / 1.000, 95.8% same nearest).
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

# ---------------------------------------------------------------------------------------------------------
# 2. Commerce reserves. One row per community x reserve CSD x type in the CSV; in_distance = TRUE when the venue
#    sits on (or the source places the retail on) a reserve CSD of reserves_expanded. Venues on sites not in the
#    file (urban reserves / additions, US side of Akwesasne, off-reserve) stay in the CSV with in_distance = FALSE.
#    Rule: a reserve split across CSDs ("(Part)" pairs) is flagged as a whole, otherwise the nearest
#    "non-commerce" reserve would be the other half of the same community.
com <- read.csv("data-clean/commerce_reserves.csv", colClasses = c(csduid = "character"))
com_in <- com %>% filter(in_distance)
stopifnot(all(com_in$csduid %in% res$CSDUID))
base_name <- function(x) trimws(sub("\\(Part\\)", "", x))
part_siblings <- function(ids) {   # add the other CSD(s) of any "(Part)" reserve (same base name, same PRUID or not)
  nm <- res$CSDNAME[res$CSDUID %in% ids]
  parts <- base_name(nm[grepl("\\(Part\\)", nm)])
  union(ids, res$CSDUID[grepl("\\(Part\\)", res$CSDNAME) & base_name(res$CSDNAME) %in% parts])
}
sets <- list(all = part_siblings(unique(com_in$csduid)),
             high = part_siblings(unique(com_in$csduid[com_in$match_confidence == "high"])))
cat("\nCommerce list:", nrow(com), "rows,", n_distinct(com$community), "communities;",
    "in distance:", nrow(com_in), "rows ->", length(sets$all), "reserve CSDs (high-confidence only:", length(sets$high), ")\n")
cat("Rows by province x type (all rows):\n"); print(table(com$province, com$type))
cat("Rows by province x type (in distance):\n"); print(table(com_in$province, com_in$type))
cat("Communities by province x type (in distance):\n")
print(with(distinct(com_in, community, province, type), table(province, type)))
added <- setdiff(sets$all, com_in$csduid)
if (length(added)) cat("Added as (Part) siblings:", paste(res$CSDNAME[res$CSDUID %in% added], added, collapse = "; "), "\n")
cat("Not in distance (site not in reserve file):\n")
print(com %>% filter(!in_distance) %>% select(community, venue, province, location_note), row.names = FALSE)

# ---------------------------------------------------------------------------------------------------------
# 3. Distances: nearest commerce reserve and nearest non-commerce reserve (all other reserves_expanded CSDs).
dist_for <- function(ids) {
  ic <- which(res$CSDUID %in% ids); inn <- setdiff(seq_len(nrow(res)), ic)
  data.frame(FEDUID = fc$FEDUID,
             d_com = apply(D[, ic, drop = FALSE], 1, min), com_name = res$CSDNAME[ic][apply(D[, ic, drop = FALSE], 1, which.min)],
             d_non = apply(D[, inn, drop = FALSE], 1, min)) %>%
    mutate(log_dist_com = log(d_com + 1), log_dist_non = log(d_non + 1))
}
dist <- lapply(sets, dist_for)
cat("\nRiding distance to nearest commerce reserve (km):\n"); print(summary(dist$all$d_com))
cat("... to nearest non-commerce reserve (km):\n"); print(summary(dist$all$d_non))
cat("Nearest commerce reserve, number of ridings (top 15):\n"); print(head(sort(table(dist$all$com_name), decreasing = TRUE), 15))

# ---------------------------------------------------------------------------------------------------------
# 4. Montreal CMA at riding level (respondent file has no postal code / CMA). A riding is in the Montreal CMA when
#    more than half its area lies inside the CMA polygon (CMAUID 462; NRCan mirror of StatCan's 2016 file).
cma_url <- "https://ftp.maps.canada.ca/pub/statcan_statcan/Census_Recensement/census_metropolitan_area/census_metropolitan_area_en.gdb.zip"
cma_gdb <- "data/dl_commerce/cma/census_metropolitan_area_en.gdb"
if (!dir.exists(cma_gdb)) {
  dir.create("data/dl_commerce", showWarnings = FALSE, recursive = TRUE)
  download.file(cma_url, "data/dl_commerce/census_metropolitan_area_en.gdb.zip", mode = "wb")
  unzip("data/dl_commerce/census_metropolitan_area_en.gdb.zip", exdir = "data/dl_commerce/cma")
}
mtl <- st_read(cma_gdb, quiet = TRUE) %>% filter(CMAUID == "462") %>% st_transform(3347) %>% st_make_valid() %>%
  st_union() %>% st_sf(geometry = .)
fq  <- fed %>% filter(FEDUID %/% 1000 == 24)
ov  <- suppressWarnings(st_intersection(fq, mtl))
share <- setNames(rep(0, nrow(fq)), fq$FEDUID)
share[as.character(ov$FEDUID)] <- as.numeric(st_area(ov)) / as.numeric(st_area(fq))[match(ov$FEDUID, fq$FEDUID)]
fed_names <- st_read(fed_shp, quiet = TRUE) %>% st_drop_geometry() %>% distinct(FEDUID = as.numeric(FEDNUM), ENNAME)
mtl_feds <- as.numeric(names(share)[share > .5])
cat("\nMontreal CMA ridings (area share > .5):", length(mtl_feds), "\n")
cat("Borderline ridings (share .3-.7):\n")
bd <- share[share > .3 & share < .7]
print(data.frame(FEDUID = as.numeric(names(bd)), riding = fed_names$ENNAME[match(as.numeric(names(bd)), fed_names$FEDUID)],
                 share = round(bd, 2)), row.names = FALSE)

# ---------------------------------------------------------------------------------------------------------
# 5. Data: script 04 / scratch 06-07 construction, verbatim; then the new distances and the Montreal flag.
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
dat <- lapply(dist, function(x) build(x %>% select(FEDUID, log_dist_com, log_dist_non)) %>%
                mutate(montreal = as.numeric(feduid %in% mtl_feds)))
d <- dat$all
stopifnot(all(d$province[d$feduid %/% 1000 == 24] == 11, na.rm = TRUE))   # cps21_province 11 = Quebec (value labels)
cat("\nRespondents in Montreal CMA ridings:", sum(d$montreal), "(urban:", sum(d$montreal & d$urban_binary %in% 1),
    ") | urban Quebec outside Montreal CMA:", sum(!d$montreal & d$province %in% 11 & d$urban_binary %in% 1), "\n")
cat("cor(log_dist_com, log_dist_non) across respondents:", round(cor(d$log_dist_com, d$log_dist_non, use = "complete"), 2), "\n")

# ---------------------------------------------------------------------------------------------------------
# 6. Models: scratch/06 loop. Commerce alone, non-commerce alone (placebo), both jointly;
#    full sample and without Montreal CMA respondents; main list and high-confidence matches only.
ctrl <- "age + female + educ + born_canada"
slope <- function(m, V, a, b) {   # urban slope = coef a + coef b, with clustered SE
  stopifnot(all(c(a, b) %in% colnames(V)))
  g <- setNames(rep(0, ncol(V)), colnames(V)); g[c(a, b)] <- 1
  est <- sum(g * coef(m)[colnames(V)]); se <- sqrt(drop(t(g) %*% V %*% g))
  c(est = est, se = se, p = 2 * pnorm(-abs(est / se)))
}
dvs <- c("dv_affect", "dv_discrim", "dv_resentment", "dv_perception", "ab_favors_neg", "ab_deserve_neg")
runs <- list(all = list(list = "all", sample = "full"), all_noMTL = list(list = "all", sample = "no_montreal"),
             high = list(list = "high", sample = "full"), high_noMTL = list(list = "high", sample = "no_montreal"),
             # East only (QC, ON, Atlantic: cps21_province 4 NB, 5 NL, 7 NS, 9 ON, 10 PE, 11 QC), where the list is closest
             # to complete; in the West the urban-market venues (SIGA city casinos, Winnipeg-area halls, BC Chances) are off-file.
             east = list(list = "all", sample = "east"), east_noMTL = list(list = "all", sample = "east_no_montreal"))
out <- list()
for (rn in names(runs)) {
  dd <- dat[[runs[[rn]]$list]]
  if (runs[[rn]]$sample %in% c("no_montreal", "east_no_montreal")) dd <- dd %>% filter(montreal == 0)
  if (runs[[rn]]$sample %in% c("east", "east_no_montreal")) dd <- dd %>% filter(province %in% c(4, 5, 7, 9, 10, 11))
  for (dv in dvs) {
    for (spec in c("com", "non", "joint")) {
      rhs <- switch(spec, com = "log_dist_com * urban_binary", non = "log_dist_non * urban_binary",
                    joint = "log_dist_com * urban_binary + log_dist_non * urban_binary")
      m <- lm(as.formula(paste(dv, "~", rhs, "+", ctrl, "+ factor(province)")), data = dd)
      V <- vcovCL(m, cluster = ~ feduid)
      for (q in intersect(c("com", "non"), if (spec == "joint") c("com", "non") else spec)) {
        x <- paste0("log_dist_", q); ct <- coeftest(m, vcov = V)
        xi <- intersect(c(paste0(x, ":urban_binary"), paste0("urban_binary:", x)), colnames(V))
        u <- slope(m, V, x, xi)
        out[[length(out) + 1]] <- data.frame(run = rn, dv = dv, spec = spec, reserve = q, N = nobs(m),
          rural_b = ct[x, 1], rural_p = ct[x, 4], int_b = ct[xi, 1], int_p = ct[xi, 4],
          urban_slope = u[["est"]], urban_se = u[["se"]], urban_p = u[["p"]])
      }
    }
  }
}
out <- bind_rows(out); rownames(out) <- NULL
stopifnot(all(tapply(out$N, paste(out$run, out$dv), function(n) length(unique(n)) == 1)))  # same N across specs
print(out %>% mutate(across(where(is.numeric), ~ signif(., 3))), width = 220)

fmt <- function(b, se, p) sprintf("%.4f (%.4f)%s", b, se, ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .1, "+", ""))))
tab <- out %>% mutate(cell = fmt(urban_slope, urban_se, urban_p), model = ifelse(spec == "joint", "joint", "alone"),
                      col = paste(reserve, model, sep = "_")) %>%
  select(dv, run, N, col, cell) %>% tidyr::pivot_wider(names_from = col, values_from = cell) %>%
  select(dv, run, N, com_alone, non_alone, com_joint, non_joint) %>%
  mutate(dv = factor(dv, dvs), run = factor(run, names(runs))) %>% arrange(dv, run)
cat("\nUrban slope of log distance, clustered SE. ** p<.01 * p<.05 + p<.1\n")
print(as.data.frame(tab), row.names = FALSE, right = FALSE)

# ---------------------------------------------------------------------------------------------------------
# 7. Is it just Montreal? Urban Quebec respondents only: dv ~ montreal + controls (province FE drops out), SE by riding.
qc <- d %>% filter(province == 11, urban_binary == 1)
mt <- bind_rows(lapply(dvs, function(dv) {
  m <- lm(as.formula(paste(dv, "~ montreal +", ctrl)), data = qc); ct <- coeftest(m, vcov = vcovCL(m, cluster = ~ feduid))
  data.frame(dv = dv, N = nobs(m), n_mtl = sum(model.frame(m)$montreal), mean_rest = mean(model.frame(m)[[dv]][model.frame(m)$montreal == 0]),
             b_montreal = ct["montreal", 1], se = ct["montreal", 2], p = ct["montreal", 4])
}))
cat("\nUrban Quebec: Montreal CMA minus rest of urban Quebec (same controls, SE clustered by riding)\n")
print(mt %>% mutate(across(where(is.numeric), ~ signif(., 3))), row.names = FALSE)
cat("Urban Quebec ridings: Montreal", n_distinct(qc$feduid[qc$montreal == 1]), "| rest", n_distinct(qc$feduid[qc$montreal == 0]), "\n")
