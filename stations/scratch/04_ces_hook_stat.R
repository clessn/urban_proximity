# Station 1 scratch: CES 2021 descriptive used in hook 3 (non-Indigenous respondents, PES weights).
.libPaths(c('/home/ral/R/library', .libPaths()))
suppressMessages({library(dplyr); library(haven)})
setwd("/home/ral/Projects/urban_proximity")
ad <- readRDS("data-clean/analysis_dataset.rds")
for (v in c("pes21_ab_favors", "pes21_ab_col", "cps21_groupdiscrim_1", "cps21_spend_rec_indi")) {
  if (!v %in% names(ad)) { cat(v, "not found\n"); next }
  cat("\n==", v, ":", attr(ad[[v]], "label"), "\n"); print(attr(ad[[v]], "labels"))
  x <- zap_labels(ad[[v]]); w <- if (grepl("^pes", v)) ad$pes21_weight_general_all else ad$cps21_weight_general_all
  ok <- !is.na(x) & !is.na(w)
  print(round(tapply(w[ok], x[ok], sum) / sum(w[ok]), 3)); cat("unweighted n:", sum(ok), "\n")
}
cat("\nspend-related vars:\n"); print(grep("spend", names(ad), value = TRUE))
