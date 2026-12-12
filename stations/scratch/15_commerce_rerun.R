# Commerce test rerun with the city-facing venues (his decision 2026-12-11, ticket urban-ju7.12, option 1).
# Same specification as scratch/08: OLS, controls age + female + educ + born_canada, province FE, SE clustered by
# riding, non-Indigenous respondents; distance * urban_binary; full sample and without Montreal CMA ridings.
# Outcomes: ab_favors, ab_deserve, and the 3-item scale (favors + deserve + colon, NA unless all three answered,
# as in scratch/10 and 11; his main DV since 2026-12-02). Run 15a_locate_venues.R first (writes the rerun columns).
# Specs (distance = riding centroid to the nearest location, km, log(km + 1)):
#   old    = scratch/08: commerce = CSDs of rows with in_distance (+ "(Part)" siblings); non-commerce = all other CSDs.
#   new    = MAIN. Commerce = old CSDs + file CSDs that host a new venue (Cowichan, Stawamus 24, Switsemalph,
#            Long Plain 6) + Nekaneet Cree Nation 4704802 (same reserve as the Swift Current parcel in CLSS: the
#            "(Part)" rule's logic, as for Six Nations) + the points of the new rows (parcel centroids; Gold Horse =
#            venue point). Non-commerce = all other CSDs.
#   new_robust = brief's robustness: the off-file urban reserves (all new points except Gold Horse, which is not a
#            reserve) also join the general reserve set. They all host a venue, so they join the commerce set only:
#            non-commerce distance is asserted identical to `new`.
#   new_csd = new, but file-CSD hosts enter by CSD centroid only (no parcel point): for Long Plain 6 that puts the
#            Portage la Prairie venue at the main reserve, 17 km away.
#   new_high = high-confidence matches only (old rows: match_confidence; new rows: rerun_match_confidence).
.libPaths(c('/home/ral/R/library', .libPaths()))
suppressMessages({library(dplyr); library(haven); library(sandwich); library(lmtest); library(sf)})
sf_use_s2(FALSE)
setwd("/home/ral/Projects/urban_proximity")

# ---- Geometry: as scratch/07-08 (EC 2013 ridings, plain centroids in EPSG:3347, reserve CSD centroids) ----------
fed_shp <- "data/dl_fed/shp/FED_CA_2_2_ENG.shp"; stopifnot(file.exists(fed_shp))   # downloaded by scratch/07-08
fed <- st_read(fed_shp, quiet = TRUE) %>% st_transform(3347) %>% st_make_valid() %>%
  group_by(FEDUID = as.numeric(FEDNUM)) %>% summarise(geometry = st_union(geometry), .groups = "drop") %>%
  filter(FEDUID < 60000)
fc  <- suppressWarnings(st_centroid(fed))
res <- readRDS("data-clean/reserves_expanded.rds") %>% st_transform(3347)
rc  <- suppressWarnings(st_centroid(res))
D   <- matrix(as.numeric(st_distance(fc, rc)), nrow(fc)) / 1000

com <- read.csv("data-clean/commerce_reserves.csv", colClasses = c(csduid = "character", rerun_csduid = "character"))
stopifnot("in_distance_rerun" %in% names(com))
new <- com %>% filter(in_distance_rerun & !in_distance)
cat("Rows in distance: old", sum(com$in_distance), "| rerun", sum(com$in_distance_rerun), "| added", nrow(new), "\n")
print(new %>% select(venue, province, rerun_site, rerun_csduid, lon, lat, rerun_match_confidence), row.names = FALSE)

base_name <- function(x) trimws(sub("\\(Part\\)", "", x))
part_siblings <- function(ids) {   # verbatim from 08
  nm <- res$CSDNAME[res$CSDUID %in% ids]
  parts <- base_name(nm[grepl("\\(Part\\)", nm)])
  union(ids, res$CSDUID[grepl("\\(Part\\)", res$CSDNAME) & base_name(res$CSDNAME) %in% parts])
}
nekaneet <- "4704802"; stopifnot(res$CSDNAME[res$CSDUID == nekaneet] == "Nekaneet Cree Nation")
old_in  <- com %>% filter(in_distance)
hosts   <- new$rerun_csduid[new$rerun_csduid != ""]
stopifnot(all(hosts %in% res$CSDUID), length(hosts) == 4)
pts_all <- new %>% filter(!is.na(lon))
mk_pts  <- function(d) if (nrow(d)) st_transform(st_as_sf(d, coords = c("lon", "lat"), crs = 4326), 3347) else NULL
Dp_all  <- matrix(as.numeric(st_distance(fc, mk_pts(pts_all))), nrow(fc)) / 1000
colnames(Dp_all) <- pts_all$venue

spec_sets <- list(
  old      = list(csd = part_siblings(unique(old_in$csduid)), pts = character(0), extra_res = character(0)),
  new      = list(csd = part_siblings(unique(c(old_in$csduid, hosts, nekaneet))), pts = pts_all$venue, extra_res = character(0)),
  new_robust = list(csd = part_siblings(unique(c(old_in$csduid, hosts, nekaneet))), pts = pts_all$venue,
                    extra_res = pts_all$venue[pts_all$rerun_csduid == "" & pts_all$rerun_match_confidence != "low"]),
  # Gold Horse is the one added row not on a reserve (no CLSS reserve at the venue): 08's on-reserve rule would drop it.
  new_nogh = list(csd = part_siblings(unique(c(old_in$csduid, hosts, nekaneet))),
                  pts = setdiff(pts_all$venue, "Gold Horse Casino (SIGA)"), extra_res = character(0)),
  new_csd  = list(csd = part_siblings(unique(c(old_in$csduid, hosts, nekaneet))), pts = pts_all$venue[pts_all$rerun_csduid == ""],
                  extra_res = character(0)),
  new_high = list(csd = part_siblings(unique(c(old_in$csduid[old_in$match_confidence == "high"],
                                               new$rerun_csduid[new$rerun_csduid != "" & new$rerun_match_confidence == "high"],
                                               nekaneet))),
                  pts = pts_all$venue[pts_all$rerun_match_confidence == "high"], extra_res = character(0)))
# Robustness: the general reserve set = file CSDs + extra_res points. A reserve point that hosts a venue is commerce, so
# extra_res points enter the commerce minimum (they already do via pts) and never the non-commerce one.
dist_for <- function(s) {
  ic <- which(res$CSDUID %in% s$csd); inn <- setdiff(seq_len(nrow(res)), ic)
  Dc <- cbind(D[, ic, drop = FALSE], Dp_all[, union(s$pts, s$extra_res), drop = FALSE])
  nm <- c(res$CSDNAME[ic], union(s$pts, s$extra_res))
  data.frame(FEDUID = fc$FEDUID, d_com = apply(Dc, 1, min), com_name = nm[apply(Dc, 1, which.min)],
             d_non = apply(D[, inn, drop = FALSE], 1, min), non_name = res$CSDNAME[inn][apply(D[, inn, drop = FALSE], 1, which.min)]) %>%
    mutate(log_dist_com = log(d_com + 1), log_dist_non = log(d_non + 1))
}
dist <- lapply(spec_sets, dist_for)
cat("\nCommerce CSDs per spec:", sapply(spec_sets, function(s) length(s$csd)), "| points:", sapply(spec_sets, function(s) length(s$pts)), "\n")
stopifnot(identical(dist$new$d_non, dist$new_robust$d_non), identical(dist$new$d_com, dist$new_robust$d_com))
cat("new_robust: d_com and d_non identical to new in all", nrow(fc), "ridings (the added urban reserves all host a venue).\n")

# What changed between old and new, riding by riding
ch <- data.frame(FEDUID = fc$FEDUID, prov = fc$FEDUID %/% 1000, com_old = dist$old$d_com, com_new = dist$new$d_com,
                 non_old = dist$old$d_non, non_new = dist$new$d_non, name_old = dist$old$com_name, name_new = dist$new$com_name,
                 nonname_old = dist$old$non_name, nonname_new = dist$new$non_name)
cat("\nRidings whose commerce distance changed:", sum(abs(ch$com_new - ch$com_old) > 1e-9), "of", nrow(ch), "\n")
print(ch %>% filter(abs(com_new - com_old) > 1e-9) %>% group_by(prov) %>%
        summarise(n = n(), median_old_km = round(median(com_old)), median_new_km = round(median(com_new)), .groups = "drop"))
cat("Ridings whose non-commerce distance changed:", sum(abs(ch$non_new - ch$non_old) > 1e-9), "\n")
print(ch %>% filter(abs(non_new - non_old) > 1e-9) %>% select(FEDUID, nonname_old, non_old, nonname_new, non_new) %>%
        mutate(across(where(is.numeric), ~ round(., 1))), row.names = FALSE)
cat("Ridings whose non-commerce distance changes only because of the Nekaneet flag:",
    sum(abs(dist_for(modifyList(spec_sets$new, list(csd = setdiff(spec_sets$new$csd, nekaneet))))$d_non - ch$non_new) > 1e-9), "\n")
cat("\nRidings whose nearest commerce site is Gold Horse (new):", sum(dist$new$com_name == "Gold Horse Casino (SIGA)"), "\n")
cat("\nNearest commerce location, number of ridings (top 15) -- old:\n"); print(head(sort(table(dist$old$com_name), decreasing = TRUE), 15))
cat("-- new:\n"); print(head(sort(table(dist$new$com_name), decreasing = TRUE), 15))
fed_names <- st_read(fed_shp, quiet = TRUE) %>% st_drop_geometry() %>% distinct(FEDUID = as.numeric(FEDNUM), ENNAME)
cat("\nBC ridings: nearest commerce old -> new (table):\n")
print(table(old = ch$name_old[ch$prov == 59], new = ch$name_new[ch$prov == 59]))
cat("Selected city ridings (km, old -> new):\n")
print(ch %>% left_join(fed_names, by = "FEDUID") %>%
        filter(grepl("Vancouver|Saskatoon|Regina|Winnipeg|Prince Albert|Battlefords|Yorkton|Cypress|Portage|Dauphin|Cowichan|Sea to Sky|Shuswap|Halifax|Calgary Centre|Edmonton Centre", ENNAME)) %>%
        transmute(ENNAME, com_old = round(com_old), name_old, com_new = round(com_new), name_new), row.names = FALSE)

# ---- Montreal CMA ridings: as 08 (NRCan mirror of StatCan's 2016 CMA file, area share > .5) -----------------------
cma_gdb <- "data/dl_commerce/cma/census_metropolitan_area_en.gdb"; stopifnot(dir.exists(cma_gdb))
mtl <- st_read(cma_gdb, quiet = TRUE) %>% filter(CMAUID == "462") %>% st_transform(3347) %>% st_make_valid() %>%
  st_union() %>% st_sf(geometry = .)
fq  <- fed %>% filter(FEDUID %/% 1000 == 24)
ov  <- suppressWarnings(st_intersection(fq, mtl))
share <- setNames(rep(0, nrow(fq)), fq$FEDUID)
share[as.character(ov$FEDUID)] <- as.numeric(st_area(ov)) / as.numeric(st_area(fq))[match(ov$FEDUID, fq$FEDUID)]
mtl_feds <- as.numeric(names(share)[share > .5]); stopifnot(length(mtl_feds) == 34)

# ---- Data: 08's construction + the 3-item scale of scratch/10 ----------------------------------------------------
ad <- readRDS("data-clean/analysis_dataset.rds")
build <- function(prox) {
  prox <- prox %>% rename(feduid = FEDUID) %>% mutate(feduid = as.numeric(feduid))
  ad %>% transmute(
    ab_col_neg       = { x <- zap_labels(pes21_ab_col);     x[x == 6] <- NA; ((6 - x) - 1) / 4 },
    ab_deserve_neg   = { x <- zap_labels(pes21_ab_deserve); x[x == 6] <- NA; ((6 - x) - 1) / 4 },
    ab_favors_neg    = { x <- zap_labels(pes21_ab_favors);  x[x == 6] <- NA; (x - 1) / 4 },
    scale3 = (ab_favors_neg + ab_deserve_neg + ab_col_neg) / 3,          # NA unless all 3 answered (scratch/10, 11)
    age = as.numeric(cps21_age),
    female = ifelse(zap_labels(cps21_genderid) == 2, 1, ifelse(zap_labels(cps21_genderid) == 1, 0, NA)),
    educ = ifelse(zap_labels(cps21_education) == 12, NA, zap_labels(cps21_education)),
    born_canada = ifelse(zap_labels(cps21_bornin_canada) == 1, 1, ifelse(zap_labels(cps21_bornin_canada) == 2, 0, NA)),
    urban = ifelse(zap_labels(pes21_rural_urban) %in% 1:5, zap_labels(pes21_rural_urban), NA),
    urban_binary = ifelse(urban %in% 4:5, 1, ifelse(urban %in% 1:3, 0, NA)),
    province = zap_labels(cps21_province), feduid = as.numeric(feduid),
    is_indigenous = zap_labels(cps21_vismin_4) == 1) %>%
    filter(!is_indigenous) %>% left_join(prox, by = "feduid") %>% mutate(montreal = as.numeric(feduid %in% mtl_feds))
}
dat <- lapply(dist, function(x) build(x %>% select(FEDUID, log_dist_com, log_dist_non)))
cat("\ncor(log_dist_com, log_dist_non) across respondents: old", round(cor(dat$old$log_dist_com, dat$old$log_dist_non, use = "complete"), 2),
    "| new", round(cor(dat$new$log_dist_com, dat$new$log_dist_non, use = "complete"), 2), "\n")

# ---- Models: 08's loop --------------------------------------------------------------------------------------------
ctrl <- "age + female + educ + born_canada"
slope <- function(m, V, a, b) {
  g <- setNames(rep(0, ncol(V)), colnames(V)); g[c(a, b)] <- 1
  est <- sum(g * coef(m)[colnames(V)]); se <- sqrt(drop(t(g) %*% V %*% g)); c(est = est, se = se, p = 2 * pnorm(-abs(est / se)))
}
dvs <- c("ab_favors_neg", "ab_deserve_neg", "scale3")
out <- list()
# "west" (AB 1, BC 2, MB 3, SK 12; cps21_province labels) is added for the question the rerun answers: the new venues
# are all in the West except Hammonds Plains, and 08 called the West test weak. Not one of 08's samples.
for (sp in c("old", "new", "new_nogh", "new_csd", "new_high")) for (smp in c("full", "no_montreal", "west")) {
  dd <- dat[[sp]]; if (smp == "no_montreal") dd <- dd %>% filter(montreal == 0)
  if (smp == "west") dd <- dd %>% filter(province %in% c(1, 2, 3, 12))
  for (dv in dvs) for (spec in c("com", "non", "joint")) {
    rhs <- switch(spec, com = "log_dist_com * urban_binary", non = "log_dist_non * urban_binary",
                  joint = "log_dist_com * urban_binary + log_dist_non * urban_binary")
    m <- lm(as.formula(paste(dv, "~", rhs, "+", ctrl, "+ factor(province)")), data = dd)
    V <- vcovCL(m, cluster = ~ feduid); ct <- coeftest(m, vcov = V)
    for (q in if (spec == "joint") c("com", "non") else spec) {
      x <- paste0("log_dist_", q); xi <- intersect(c(paste0(x, ":urban_binary"), paste0("urban_binary:", x)), colnames(V))
      u <- slope(m, V, x, xi)
      out[[length(out) + 1]] <- data.frame(spec_set = sp, sample = smp, dv = dv, model = ifelse(spec == "joint", "joint", "alone"),
        reserve = q, N = nobs(m), rural_b = ct[x, 1], rural_se = ct[x, 2], rural_p = ct[x, 4],
        int_b = ct[xi, 1], int_se = ct[xi, 2], int_p = ct[xi, 4], urban_b = u[["est"]], urban_se = u[["se"]], urban_p = u[["p"]])
    }
  }
}
out <- bind_rows(out)
# Old run must reproduce the note (08): urban slope, commerce alone, full sample
chk <- out %>% filter(spec_set == "old", sample == "full", model == "alone", reserve == "com")
stopifnot(abs(chk$urban_b[chk$dv == "ab_favors_neg"] - .0242) < .00006, abs(chk$urban_se[chk$dv == "ab_favors_neg"] - .0057) < .00006,
          abs(chk$urban_b[chk$dv == "ab_deserve_neg"] - .0270) < .00006, abs(chk$urban_se[chk$dv == "ab_deserve_neg"] - .0057) < .00006,
          chk$N[chk$dv == "ab_favors_neg"] == 13738, chk$N[chk$dv == "ab_deserve_neg"] == 13490)
cat("Old run reproduces 08 (ab_favors .0242 (.0057), N 13,738; ab_deserve .0270 (.0057), N 13,490).\n")

fmt <- function(b, se, p) sprintf("%+.4f (%.4f)%s", b, se, ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .1, "+", ""))))
cat("\nAll estimates. ** p<.01 * p<.05 + p<.1 (clustered SE by riding)\n")
print(out %>% transmute(spec_set, sample, dv, model, reserve, N, rural = fmt(rural_b, rural_se, rural_p),
                        interaction = fmt(int_b, int_se, int_p), urban = fmt(urban_b, urban_se, urban_p)),
      row.names = FALSE, right = FALSE)
write.csv(out, "data/dl_venues/run15_estimates.csv", row.names = FALSE)   # gitignored; for the note's tables
