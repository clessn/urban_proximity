# His request (2026-12-02): one scale from the 4 attitude items toward Indigenous peoples (the two
# closest to perceived privilege + colonialism + discrimination), validated by factor analysis:
# first eigenvalue, Cronbach's alpha, all loadings > .30. Same coding as scripts 04/06: each item 0-1,
# higher = more negative; "don't know" (6) = NA; non-Indigenous respondents. Read-only on data-clean/.
# Note: analysis_dataset.rds already has no Indigenous respondents (cps21_vismin_4 is never 1 while other
# groups are, e.g. Asian 1,293), so the filter below changes nothing; no script in R/ writes that file.
# The discrimination item was asked to a subsample (5,577 of 20,335), hence N = 3,407 complete cases.
.libPaths(c('/home/ral/R/library', .libPaths()))
suppressMessages({library(dplyr); library(haven); library(psych)})
setwd("/home/ral/Projects/urban_proximity")
ad <- readRDS("data-clean/analysis_dataset.rds")
it <- ad %>% transmute(
  favors  = { x <- zap_labels(pes21_ab_favors);  x[x == 6] <- NA; (x - 1) / 4 },        # agree = "no special favours"
  deserve = { x <- zap_labels(pes21_ab_deserve); x[x == 6] <- NA; ((6 - x) - 1) / 4 },  # disagree = "got enough"
  colon   = { x <- zap_labels(pes21_ab_col);     x[x == 6] <- NA; ((6 - x) - 1) / 4 },  # disagree = colonialism not the cause
  discrim = { x <- zap_labels(cps21_groupdiscrim_1); x[x == 6] <- NA; (x - 1) / 4 },    # "none at all" = 1
  indig   = zap_labels(cps21_vismin_4) == 1) %>%
  filter(!indig %in% TRUE) %>% select(-indig)
cc <- na.omit(it)
cat("Non-Indigenous respondents:", nrow(it), " complete on all 4 items:", nrow(cc), "\n\n")
R <- cor(cc)
cat("Correlations (Pearson):\n"); print(round(R, 2))
ev <- eigen(R)$values
cat("\nEigenvalues:", round(ev, 3), "\n")
cat(sprintf("First eigenvalue %.2f = %.0f%% of variance; second %.2f (Kaiser: one factor if only the first > 1)\n",
            ev[1], 100 * ev[1] / 4, ev[2]))
f1 <- fa(cc, nfactors = 1, fm = "ml")
cat("\nOne-factor ML loadings:\n"); print(round(unclass(f1$loadings)[, 1], 3))
cat(sprintf("All loadings > .30: %s\n", all(abs(f1$loadings) > .30)))
cat(sprintf("Fit: RMSEA %.3f, TLI %.3f\n", f1$RMSEA[1], f1$TLI))
pc <- polychoric(cc * 4)$rho
fp <- fa(pc, nfactors = 1, fm = "ml", n.obs = nrow(cc))
cat("\nRobustness, polychoric loadings (ordinal items):\n"); print(round(unclass(fp$loadings)[, 1], 3))
a <- psych::alpha(cc)
cat(sprintf("\nCronbach's alpha: %.3f (standardized %.3f); ordinal alpha (polychoric): %.3f\n",
            a$total$raw_alpha, a$total$std.alpha, psych::alpha(pc)$total$raw_alpha))
cat("Alpha if item dropped:\n"); print(round(a$alpha.drop[, "raw_alpha", drop = FALSE], 3))
cat("Item-rest correlations:\n"); print(round(a$item.stats[, "r.drop", drop = FALSE], 3))

# --- Decision (him, 2026-12-02): main outcome = 3-item scale (favors, deserve, colon), mean of the 3.
# Mixing 4 items where asked and 3 elsewhere was checked and not kept: the discrimination split is random
# (3-item mean .428 asked vs .432 not asked, p = .53), but the discrimination item sits lower (.363 vs .424),
# so 4-item scores run ~.015 below 3-item ones for the same person: noise for a random subgroup, no gain in
# reliability, and a scale whose content differs by respondent. The 4-item scale stays as a robustness check.
cat("\n=== 3-item scale (main outcome), all respondents with the 3 items ===\n")
c3 <- na.omit(it[, c("favors", "deserve", "colon")])
e3 <- eigen(cor(c3))$values
f3 <- fa(c3, nfactors = 1, fm = "ml")
a3 <- psych::alpha(c3)
cat(sprintf("N = %d; eigenvalues %s (first = %.0f%% of variance)\n", nrow(c3),
            paste(round(e3, 2), collapse = " "), 100 * e3[1] / 3))
cat("Loadings:", paste(names(c3), round(unclass(f3$loadings)[, 1], 3), collapse = ", "), "\n")
cat(sprintf("Cronbach's alpha %.3f\n", a3$total$raw_alpha))
