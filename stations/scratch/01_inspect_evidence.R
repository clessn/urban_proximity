# Station 1 scratch: inspect saved models and processed data (read-only).
.libPaths(c('/home/ral/R/library', .libPaths()))
suppressMessages({library(dplyr)})
for (f in c("analysis_dataset","ces2021_analysis","ces2021_dv","ces2021_scale_items","riding_means","models","models_revised")) {
  x <- readRDS(file.path("data-clean", paste0(f, ".rds")))
  cat("\n==", f, "class:", class(x)[1], "\n")
  if (is.data.frame(x)) { cat("dim:", dim(x), "\n"); print(head(names(x), 60)) } else print(names(x))
}
