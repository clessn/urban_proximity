# Station 1 scratch: settle the three April open issues from what is saved.
# Read-only on data-clean/. No new specification: models are either the saved
# objects or exact re-runs of the April specifications (03, 04) on saved data.
.libPaths(c('/home/ral/R/library', .libPaths()))
suppressMessages({library(dplyr); library(haven); library(sandwich); library(lmtest)})
setwd("/home/ral/Projects/urban_proximity")

M  <- readRDS("data-clean/models.rds")          # m1-m5, script 03
MR <- readRDS("data-clean/models_revised.rds")  # mA-mD, script 03b
ca <- readRDS("data-clean/ces2021_analysis.rds")
enh <- read.csv("data-clean/proximity_fed_enhanced.csv")
cor <- read.csv("data-clean/proximity_fed_corrected.csv")
v2  <- read.csv("data-clean/proximity_fed_v2.csv")

cat("\n### ISSUE 1: which proximity file fed which saved object\n")
chk <- function(name, p) {
  j <- ca %>% distinct(feduid, nearest_reserve_cwb, log_dist_nearest_km) %>%
    inner_join(p %>% select(FEDUID, cwb_p = nearest_reserve_cwb, ld_p = log_dist_nearest_km),
               by = c("feduid" = "FEDUID"))
  cat(sprintf("ces2021_analysis vs %-10s: CWB identical (NA-aware) %s | log dist max abs diff %.4g\n", name,
      isTRUE(all.equal(j$nearest_reserve_cwb, j$cwb_p)), max(abs(j$log_dist_nearest_km - j$ld_p), na.rm = TRUE)))
}
chk("enhanced", enh); chk("corrected", cor); chk("v2", v2)
rm_ <- readRDS("data-clean/riding_means.rds")
j <- rm_ %>% inner_join(cor %>% select(FEDUID, c2 = nearest_reserve_cwb), by = c("feduid" = "FEDUID"))
cat("riding_means (mC/mD) CWB == corrected:", isTRUE(all.equal(j$nearest_reserve_cwb, j$c2)), "\n")
cat("v2 ridings:", nrow(v2), "| missing FEDUIDs vs enhanced:", paste(setdiff(enh$FEDUID, v2$FEDUID), collapse = ", "), "\n")
cat("NA nearest CWB ridings: enhanced", sum(is.na(enh$nearest_reserve_cwb)),
    "| corrected", sum(is.na(cor$nearest_reserve_cwb)), "| v2", sum(is.na(v2$nearest_reserve_cwb)), "\n")

cat("\n### ISSUE 2a: saved models, interaction term\n")
summ <- function(nm, m) {
  ct <- summary(m)$coefficients; it <- grep(":", rownames(ct), value = TRUE)
  it <- it[!grepl("province", it)]
  if (length(it)) cat(sprintf("%s: N=%d R2=%.4f | %s b=%.5f se=%.5f p=%.3f (conventional SE)\n", nm, nobs(m),
      summary(m)$r.squared, it, ct[it, 1], ct[it, 2], ct[it, 4]))
  else cat(sprintf("%s: N=%d R2=%.4f | no interaction\n", nm, nobs(m), summary(m)$r.squared))
}
for (n in names(M)) summ(n, M[[n]]); for (n in names(MR)) summ(n, MR[[n]])
cat("Nested F-test m3 vs m2 (same sample):\n"); print(anova(M$m2, M$m3))

# Clustered SE for m3 and m5: rebuild the exact April sample from the saved ces_analysis
m3d <- ca %>% filter(!is.na(therm_indigenous), !is.na(log_dist_nearest_km), !is.na(nearest_reserve_cwb),
                     !is.na(ideology_lr), !is.na(educ_num), !is.na(age), !is.na(male))
m5d <- ca %>% filter(!is.na(resentment_index), !is.na(log_dist_nearest_km), !is.na(nearest_reserve_cwb),
                     !is.na(ideology_lr), !is.na(educ_num), !is.na(age), !is.na(male))
for (x in list(list("m3", M$m3, m3d), list("m5", M$m5, m5d))) {
  m <- x[[2]]; d <- x[[3]]
  stopifnot(nrow(d) == nobs(m))  # born_canada has no NA? check
  ct <- coeftest(m, vcov = vcovCL(m, cluster = d$feduid))
  cat(sprintf("%s clustered by riding: b=%.5f se=%.5f p=%.3f\n", x[[1]],
      ct["log_dist_nearest_km:nearest_reserve_cwb", 1], ct["log_dist_nearest_km:nearest_reserve_cwb", 2],
      ct["log_dist_nearest_km:nearest_reserve_cwb", 4]))
}

cat("\n### ISSUE 2b: exact re-run of script 04 Part 2 (urban x log dist to Q4 reserve), v1 vs v2 file\n")
ad <- readRDS("data-clean/analysis_dataset.rds")  # full CES columns, non-Indigenous only
build <- function(prox) {
  prox <- prox %>% rename(feduid = FEDUID) %>% mutate(feduid = as.numeric(feduid)) %>%
    select(feduid, log_dist_cwb_q4_km)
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
ctrl <- "age + female + educ + born_canada"
res <- list()
for (pv in list(list("v1 enhanced", enh), list("v2", v2))) {
  d <- build(pv[[2]])
  for (dv in c("dv_affect", "dv_discrim", "dv_resentment", "dv_perception")) {
    m1 <- lm(as.formula(paste(dv, "~ urban_binary +", ctrl, "+ factor(province)")), data = d)
    m <- lm(as.formula(paste(dv, "~ log_dist_cwb_q4_km * urban_binary +", ctrl, "+ factor(province)")), data = d)
    cu <- coeftest(m1, vcov = vcovCL(m1, cluster = ~ feduid))["urban_binary", ]
    ct <- coeftest(m, vcov = vcovCL(m, cluster = ~ feduid))
    ti <- "log_dist_cwb_q4_km:urban_binary"
    res[[length(res) + 1]] <- data.frame(file = pv[[1]], dv = dv, N = nobs(m),
      urban_b = cu[1], urban_p = cu[4],
      dist_b = ct["log_dist_cwb_q4_km", 1], dist_p = ct["log_dist_cwb_q4_km", 4],
      int_b = ct[ti, 1], int_se = ct[ti, 2], int_p = ct[ti, 4])
  }
}
res <- bind_rows(res); rownames(res) <- NULL
print(res %>% mutate(across(where(is.numeric), ~ signif(., 3))))

cat("\n### ISSUE 3: who drops when nearest-reserve CWB is missing (m1 -> m2/m3 sample, enhanced file)\n")
m1d <- ca %>% filter(!is.na(therm_indigenous), !is.na(log_dist_nearest_km), !is.na(ideology_lr),
                     !is.na(educ_num), !is.na(age), !is.na(male))
m1d <- m1d %>% mutate(kept = !is.na(nearest_reserve_cwb),
                      urban_b = ifelse(as.numeric(pes21_rural_urban) %in% 4:5, 1, ifelse(as.numeric(pes21_rural_urban) %in% 1:3, 0, NA)))
cat("m1 N:", nrow(m1d), "| kept:", sum(m1d$kept), "| dropped:", sum(!m1d$kept), "\n")
prov <- c(`10`="NL",`11`="PE",`12`="NS",`13`="NB",`24`="QC",`35`="ON",`46`="MB",`47`="SK",`48`="AB",`59`="BC",`60`="YT",`61`="NT",`62`="NU")
m1d$prov <- prov[as.character(m1d$PRUID)]
print(m1d %>% group_by(prov) %>% summarise(n = n(), share_dropped = round(mean(!kept), 2)) %>% arrange(desc(n)))
print(m1d %>% group_by(kept) %>% summarise(n = n(), therm = mean(therm_indigenous), ideology = mean(ideology_lr),
        educ = mean(educ_num), age = mean(age), urban = mean(urban_b, na.rm = TRUE),
        dist_km = median(dist_nearest_reserve_km), resent = mean(resentment_index, na.rm = TRUE)))
cat("Diff in thermometer, dropped vs kept, within province (lm with province FE, clustered):\n")
mm <- lm(therm_indigenous ~ I(!kept) + factor(PRUID), data = m1d)
print(coeftest(mm, vcov = vcovCL(mm, cluster = ~ feduid))[2, ])
# What are the nearest reserves with no CWB score?
na_r <- enh %>% filter(is.na(nearest_reserve_cwb))
cat("Ridings with NA CWB, nearest-reserve population summary:\n"); print(summary(na_r$nearest_reserve_pop))
cat("Top nearest reserves among NA-CWB ridings:\n"); print(head(sort(table(na_r$nearest_reserve_name), decreasing = TRUE), 15))
cat("Ridings with CWB, nearest-reserve population summary:\n"); print(summary(enh$nearest_reserve_pop[!is.na(enh$nearest_reserve_cwb)]))

cat("\n### Descriptive: Q1 vs Q4 distance (riding centroids, unweighted)\n")
cat(sprintf("enhanced: Q1 mean %.1f km, Q4 mean %.1f km, ratio %.2f | medians %.1f / %.1f\n",
  mean(enh$dist_nearest_cwb_Q1_lowest_km), mean(enh$dist_nearest_cwb_Q4_highest_km),
  mean(enh$dist_nearest_cwb_Q1_lowest_km) / mean(enh$dist_nearest_cwb_Q4_highest_km),
  median(enh$dist_nearest_cwb_Q1_lowest_km), median(enh$dist_nearest_cwb_Q4_highest_km)))
cat(sprintf("v2: Q1 mean %.1f km, Q4 mean %.1f km, ratio %.2f | medians %.1f / %.1f\n",
  mean(v2$dist_nearest_cwb_Q1_km, na.rm=TRUE), mean(v2$dist_nearest_cwb_Q4_km, na.rm=TRUE),
  mean(v2$dist_nearest_cwb_Q1_km, na.rm=TRUE) / mean(v2$dist_nearest_cwb_Q4_km, na.rm=TRUE),
  median(v2$dist_nearest_cwb_Q1_km, na.rm=TRUE), median(v2$dist_nearest_cwb_Q4_km, na.rm=TRUE)))
cat(sprintf("corrected: Q1 mean %.1f, Q4 mean %.1f, ratio %.2f\n", mean(cor$dist_q_Q1_lowest_km), mean(cor$dist_q_Q4_highest_km),
  mean(cor$dist_q_Q1_lowest_km) / mean(cor$dist_q_Q4_highest_km)))
# respondent-weighted (CES respondents as a rough population weight)
w <- m1d %>% summarise(q1 = mean(dist_nearest_cwb_Q1_lowest_km), q4 = mean(dist_nearest_cwb_Q4_highest_km))
cat(sprintf("respondent-weighted (m1 sample, enhanced): Q1 %.1f, Q4 %.1f, ratio %.2f\n", w$q1, w$q4, w$q1 / w$q4))
