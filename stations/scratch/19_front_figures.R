# Station 1 and 4 (context): every number in the introduction's hook and the context section (descriptive only).
# Run from the project root: Rscript stations/scratch/19_front_figures.R
suppressMessages({library(dplyr); library(haven)})
wq <- function(x, w, p = .5) { ok <- !is.na(x) & !is.na(w); x <- x[ok]; w <- w[ok]; o <- order(x); x[o][which(cumsum(w[o]) / sum(w) >= p)[1]] }
sh <- function(c, w) { ok <- !is.na(c) & !is.na(w); 100 * sum(w[ok & c]) / sum(w[ok]) }

p  <- read.csv("data-clean/proximity_fed_v2.csv")
ad <- readRDS("data-clean/analysis_dataset.rds")
d  <- tibble(FEDUID = as.integer(as.character(zap_labels(ad$feduid))), w = as.numeric(ad$cps21_weight_general_all)) %>%
  inner_join(p, by = "FEDUID") %>% filter(!is.na(w))
cat("== A. Hook: adults in the file, weighted by cps21_weight_general_all, distance from the riding's centroid\n")
cat("rows in analysis_dataset:", nrow(ad), "| respondents with a riding in a province and a weight:", nrow(d), "\n")
for (v in c(any = "dist_nearest_reserve_km", well_off = "dist_nearest_cwb_Q4_km", poor = "dist_nearest_cwb_Q1_km"))
  cat(sprintf("%-24s weighted median %.1f km | within 50 km %.1f%% | within 100 km %.1f%%\n", v, wq(d[[v]], d$w), sh(d[[v]] <= 50, d$w), sh(d[[v]] <= 100, d$w)))
k <- ifelse(is.na(d$nearest_reserve_cwb), "unscored", ifelse(d$nearest_reserve_cwb >= 65, "well-off", ifelse(d$nearest_reserve_cwb <= 50, "poor", "middle")))
cat("Kind of the nearest reserve, weighted %:\n"); print(round(100 * tapply(d$w, k, sum) / sum(d$w), 1))
n50 <- d$dist_nearest_reserve_km <= 50
cat("Same, among those within 50 km of any reserve:\n"); print(round(100 * tapply(d$w[n50], k[n50], sum) / sum(d$w[n50]), 1))
cat(sprintf("Closer to a well-off reserve than to a poor one: %.1f%%\n", sh(d$dist_nearest_cwb_Q4_km < d$dist_nearest_cwb_Q1_km, d$w)))

cat("\n== B. Reserves in the project's file (2016 score, then 2021, then 2011)\n")
r <- as.data.frame(readRDS("data-clean/reserves_expanded.rds")) %>% select(CSDUID, CSDNAME, CSDTYPE, PRUID, CWB, CWB_source, Pop)
r$q <- ifelse(r$CWB >= 65, "well-off", ifelse(r$CWB <= 50, "poor", "middle"))
cat("communities:", nrow(r), "| scored:", sum(!is.na(r$CWB)), "| score range:", range(r$CWB, na.rm = TRUE), "| median:", median(r$CWB, na.rm = TRUE), "\n")
cat("by census subdivision type:\n"); print(table(r$CSDTYPE))
print(table(r$PRUID, r$q, useNA = "ifany"))
z <- as.data.frame(readRDS("data-clean/reserves_cwb.rds")) %>% select(CSDUID, urban_class)
m <- left_join(r, z, by = "CSDUID")
cat("by metropolitan location (reserves_cwb.rds; NA = community added later, no class):\n"); print(table(m$urban_class, m$q, useNA = "ifany"))

cat("\n== C. Official CWB 2021 file (Indigenous Services Canada)\n")
c21 <- read.csv("data/dl_context/cwb/CWB_2021.csv", fileEncoding = "latin1", check.names = FALSE)
ty <- trimws(c21[["Community Type 2021"]]); s <- c21[["CWB 2021"]]
print(sapply(split(s, ty), function(x) c(scored = sum(!is.na(x)), mean = round(mean(x, na.rm = TRUE), 1), min = min(x, na.rm = TRUE), max = max(x, na.rm = TRUE))))
s21 <- c21[!is.na(s), ]; o <- order(s21[["CWB 2021"]]); t21 <- trimws(s21[["Community Type 2021"]])[o]; v21 <- s21[["CWB 2021"]][o]
cat("100 lowest scores of 2021, by type (score at rank 100:", v21[100], "; at rank 101:", v21[101], "):\n"); print(table(t21[1:100]))
c16 <- read.csv("data/dl_context/cwb/CWB_2016_DATA_eng.csv", fileEncoding = "latin1", check.names = FALSE)
n16 <- grep("^CWB", names(c16), value = TRUE)[1]; y16 <- grep("Type", names(c16), value = TRUE)[1]
a16 <- tapply(suppressWarnings(as.numeric(c16[[n16]])), trimws(c16[[y16]]), function(x) c(scored = sum(!is.na(x)), mean = round(mean(x, na.rm = TRUE), 1))); print(a16)
non <- a16[[grep("^Non", names(a16))]]["mean"]
cat("well-off reserves in our file (2016 first) scoring above the 2016 non-Indigenous mean:", sum(r$CWB > non, na.rm = TRUE), "of", sum(r$CWB >= 65, na.rm = TRUE), "\n")

cat("\n== D. Algonquin communities in the project's file, by our split (names: NFB teaching guide, 2009)\n")
print(r %>% filter(PRUID == "24", grepl("Kitigan|Rapide|Kebaowek|Hunter|Winneway|Timiskaming|Pikogan|Kitcisakik|Lac Simon", CSDNAME)) %>% select(CSDNAME, CWB, CWB_source, q), row.names = FALSE)
