# Tests asked by him on 2026-12-02 after station 1: (1) placebo, distance to a bottom-quartile (poor) reserve;
# (2) the urban slope itself (dist + dist:urban) with its own clustered SE. Same specification as script 04.
# Read-only on data-clean/. Only change from script 04: the distance variable(s).
.libPaths(c('/home/ral/R/library', .libPaths()))
suppressMessages({library(dplyr); library(haven); library(sandwich); library(lmtest)})
setwd("/home/ral/Projects/urban_proximity")
enh <- read.csv("data-clean/proximity_fed_enhanced.csv")
v2  <- read.csv("data-clean/proximity_fed_v2.csv")
ad  <- readRDS("data-clean/analysis_dataset.rds")
build <- function(prox) {
  prox <- prox %>% rename(feduid = FEDUID) %>% mutate(feduid = as.numeric(feduid)) %>%
    select(feduid, log_dist_cwb_q4_km, log_dist_cwb_q1_km)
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
ctrl <- "age + female + educ + born_canada"
slope <- function(m, V, a, b) {   # urban slope = coef a + coef b, with clustered SE
  stopifnot(all(c(a, b) %in% colnames(V)))
  g <- setNames(rep(0, ncol(V)), colnames(V)); g[c(a, b)] <- 1
  est <- sum(g * coef(m)[colnames(V)]); se <- sqrt(drop(t(g) %*% V %*% g))
  c(est = est, se = se, p = 2 * pnorm(-abs(est / se)))
}
out <- list()
for (pv in list(list("v1 enhanced", enh), list("v2", v2))) {
  d <- build(pv[[2]])
  for (dv in c("dv_affect", "dv_discrim", "dv_resentment", "dv_perception")) {
    for (spec in c("q4", "q1", "joint")) {
      rhs <- switch(spec, q4 = "log_dist_cwb_q4_km * urban_binary", q1 = "log_dist_cwb_q1_km * urban_binary",
                    joint = "log_dist_cwb_q4_km * urban_binary + log_dist_cwb_q1_km * urban_binary")
      m <- lm(as.formula(paste(dv, "~", rhs, "+", ctrl, "+ factor(province)")), data = d)
      V <- vcovCL(m, cluster = ~ feduid)
      for (q in intersect(c("q4", "q1"), if (spec == "joint") c("q4", "q1") else spec)) {
        x <- paste0("log_dist_cwb_", q, "_km"); ct <- coeftest(m, vcov = V)
        xi <- intersect(c(paste0(x, ":urban_binary"), paste0("urban_binary:", x)), colnames(V))
        u <- slope(m, V, x, xi)
        out[[length(out) + 1]] <- data.frame(file = pv[[1]], dv = dv, spec = spec, reserve = q, N = nobs(m),
          rural_b = ct[x, 1], rural_p = ct[x, 4], int_b = ct[xi, 1],
          int_p = ct[xi, 4], urban_slope = u[["est"]], urban_se = u[["se"]], urban_p = u[["p"]])
      }
    }
  }
}
out <- bind_rows(out); rownames(out) <- NULL
cat("cor(log dist q4, log dist q1) across respondents, v2:", round(with(build(v2), cor(log_dist_cwb_q4_km, log_dist_cwb_q1_km, use = "complete")), 2), "\n")
print(out %>% mutate(across(where(is.numeric), ~ signif(., 3))), width = 200)
