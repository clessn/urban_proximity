# Station 4b (2026-12-12): one univariate graph for every variable in the analysis plan, and the sample flow.
# DESCRIPTIVE ONLY: no model, no outcome against any predictor. Read-only on data/ and data-clean/.
# Sample and coding exactly as stations/scratch/16 (station 4a) and stations/04c_analysis_plan.md.
# Writes grayscale figures to stations/figures/ (PDF + PNG) and prints the counts the section quotes.
.libPaths(c('/home/ral/R/library', .libPaths()))
suppressMessages({library(dplyr); library(tidyr); library(haven); library(sf); library(ggplot2); library(patchwork)})
sf_use_s2(FALSE)
setwd("/home/ral/Projects/urban_proximity")
out <- "stations/figures"; dir.create(out, showWarnings = FALSE)
hr <- function(x) cat("\n==========", x, "==========\n")

# ---- 1. Respondents, items, controls (as scratch/16) -----------------------------------------------------
ad <- readRDS("data-clean/analysis_dataset.rds")
inc_cut <- c(0, 1, 30000, 60000, 90000, 110000, 150000, 200000, Inf)   # the CPS income brackets
d <- ad %>% transmute(
  favors_raw = { x <- zap_labels(pes21_ab_favors);  x[x == 6] <- NA; x },
  deserve_raw = { x <- zap_labels(pes21_ab_deserve); x[x == 6] <- NA; x },
  colon_raw  = { x <- zap_labels(pes21_ab_col);     x[x == 6] <- NA; x },
  favors  = (favors_raw - 1) / 4,
  deserve = ((6 - deserve_raw) - 1) / 4,
  colon   = ((6 - colon_raw) - 1) / 4,
  therm_raw = { r <- zap_labels(cps21_groups_therm_4); r[r < 0 | r > 100] <- NA; r },
  therm_cold = (100 - therm_raw) / 100,
  age = as.numeric(cps21_age),
  female = ifelse(zap_labels(cps21_genderid) == 2, 1, ifelse(zap_labels(cps21_genderid) == 1, 0, NA)),
  educ = ifelse(zap_labels(cps21_education) == 12, NA, zap_labels(cps21_education)),
  born_canada = ifelse(zap_labels(cps21_bornin_canada) == 1, 1, ifelse(zap_labels(cps21_bornin_canada) == 2, 0, NA)),
  urban5 = ifelse(zap_labels(pes21_rural_urban) %in% 1:5, zap_labels(pes21_rural_urban), NA),
  urban = ifelse(urban5 %in% 4:5, 1, ifelse(urban5 %in% 1:3, 0, NA)),
  income8 = { n <- as.numeric(cps21_income_number); n[n < 0] <- NA
              k <- as.numeric(cut(n, inc_cut, right = FALSE, labels = FALSE))
              cat <- zap_labels(cps21_income_cat); cat[cat == 9] <- NA
              ifelse(is.na(k), cat, k) },
  ideology = { x <- as.numeric(zap_labels(cps21_lr_scale_bef_1)); x[x < 0 | x > 10] <- NA; x },
  feduid = as.numeric(feduid),
  w_pes = pes21_weight_general_all,
  lang = ifelse(Q_Language == "FR-CA", "French", ifelse(Q_Language == "EN", "English", NA)),
  discrim_raw = { x <- zap_labels(cps21_groupdiscrim_1); x[x == 6] <- NA; x },   # 1 = a great deal ... 5 = none at all
  discrim = (discrim_raw - 1) / 4,                                                  # as scratch/09: none at all = 1
  indig = zap_labels(cps21_vismin_4) == 1) %>% filter(!indig %in% TRUE)
d$n_items <- rowSums(!is.na(d[, c("favors", "deserve", "colon")]))
d$priv3 <- ifelse(d$n_items == 3, rowMeans(d[, c("favors", "deserve", "colon")]), NA)

# ---- 2. Geometry: provincial ridings, Montreal CMA, scenarios A and B (as scratch/16) --------------------
fed <- st_read("data/dl_fed/shp/FED_CA_2_2_ENG.shp", quiet = TRUE) %>% st_transform(3347) %>% st_make_valid() %>%
  group_by(FEDUID = as.numeric(FEDNUM)) %>% summarise(geometry = st_union(geometry), .groups = "drop") %>%
  filter(FEDUID < 60000)
fc  <- suppressWarnings(st_centroid(fed))
res <- readRDS("data-clean/reserves_expanded.rds") %>% st_transform(3347)
rc  <- suppressWarnings(st_centroid(res))
D   <- matrix(as.numeric(st_distance(fc, rc)), nrow(fc)) / 1000
v2  <- read.csv("data-clean/proximity_fed_v2.csv"); v2 <- v2[match(fc$FEDUID, v2$FEDUID), ]
tr_idx <- which(is.na(res$CWB) & is.na(res$Pop)); d_tr <- apply(D[, tr_idx, drop = FALSE], 1, min)
geo <- data.frame(feduid = fc$FEDUID, prov = fc$FEDUID %/% 1000,
                  km_near = v2$dist_nearest_reserve_km, km_q4 = v2$dist_nearest_cwb_Q4_km, km_q1 = v2$dist_nearest_cwb_Q1_km,
                  km_q4_A = pmin(v2$dist_nearest_cwb_Q4_km, d_tr), km_q1_B = pmin(v2$dist_nearest_cwb_Q1_km, d_tr))
mtl <- st_read("data/dl_commerce/cma/census_metropolitan_area_en.gdb", quiet = TRUE) %>% filter(CMAUID == "462") %>%
  st_transform(3347) %>% st_make_valid() %>% st_union() %>% st_sf(geometry = .)
fq <- fed %>% filter(FEDUID %/% 1000 == 24); ov <- suppressWarnings(st_intersection(fq, mtl))
share <- setNames(rep(0, nrow(fq)), fq$FEDUID)
share[as.character(ov$FEDUID)] <- as.numeric(st_area(ov)) / as.numeric(st_area(fq))[match(ov$FEDUID, fq$FEDUID)]
geo$montreal <- as.numeric(geo$feduid %in% as.numeric(names(share)[share > .5]))
prov_lab <- c(`10` = "NL", `11` = "PE", `12` = "NS", `13` = "NB", `24` = "QC", `35` = "ON", `46` = "MB",
              `47` = "SK", `48` = "AB", `59` = "BC")
geo$prov_ab <- factor(prov_lab[as.character(geo$prov)], levels = prov_lab)
L <- function(km) log(km + 1)                          # v2's log_dist_* = log(km + 1)

# ---- 3. Sample flow ---------------------------------------------------------------------------------------
hr("Sample flow")
ctl <- c("age", "female", "educ", "born_canada", "urban")
s0 <- d %>% filter(n_items >= 1)
s1 <- d %>% filter(!is.na(priv3))
s2 <- s1 %>% inner_join(geo, by = "feduid")
s3 <- s2 %>% filter(complete.cases(age, female, educ, born_canada))
s4 <- s3 %>% filter(!is.na(urban))                     # main analysis sample
s5 <- s4 %>% filter(!is.na(therm_cold))
west <- s4 %>% filter(prov %in% c(47, 48, 59))
cat("Non-Indigenous respondents:", nrow(d), "\n")
cat("Answered >= 1 privilege item (PES):", nrow(s0), "\n")
cat("All three items:", nrow(s1), "\n")
cat("  + provincial riding:", nrow(s2), "\n")
cat("  + age, gender (man/woman), education, born in Canada:", nrow(s3), "\n")
cat("    missing per control in s2:"); print(sapply(s2[, ctl], function(x) sum(is.na(x))))
cat("  + urban/rural (MAIN SAMPLE):", nrow(s4), " ridings:", n_distinct(s4$feduid), "\n")
cat("  thermometer sample (main sample with thermometer):", nrow(s5), "\n")
cat("  thermometer, before the urban/rural item:", sum(!is.na(s3$therm_cold)), "\n")
cat("  West (SK, AB, BC):", nrow(west), " ridings:", n_distinct(west$feduid), " by province:"); print(table(west$prov_ab, useNA = "no")[c("SK", "AB", "BC")])
cat("  without Montreal CMA:", sum(s4$montreal == 0), " (Montreal:", sum(s4$montreal == 1), "in", n_distinct(s4$feduid[s4$montreal == 1]), "ridings)\n")
cat("  income known:", sum(!is.na(s4$income8)), " ideology known:", sum(!is.na(s4$ideology)), " both:", sum(complete.cases(s4[, c("income8", "ideology")])), "\n")
cat("  PES weight present:", sum(!is.na(s4$w_pes)), "\n")
cat("  survey language, main sample:"); print(table(s4$lang, useNA = "ifany"))
cat("  French share, main sample:", round(mean(s4$lang == "French"), 3), "\n")
cat("  French in the West:", sum(west$lang == "French"), " English in the West:", sum(west$lang == "English"), "\n")
cat("  French outside Quebec:", sum(s4$lang == "French" & s4$prov != 24), " English in Quebec:", sum(s4$lang == "English" & s4$prov == 24),
    " Quebec total:", sum(s4$prov == 24), "\n")
cat("  discrimination item (4th) answered, main sample:", sum(!is.na(s4$discrim)), "\n")
cat("CWB: scored communities", sum(!is.na(res$CWB)), "of", nrow(res), "; Q1 cut-off", quantile(res$CWB, .25, na.rm = TRUE),
    "; Q4 cut-off", quantile(res$CWB, .75, na.rm = TRUE), "; Q4 n", sum(res$CWB >= quantile(res$CWB, .75, na.rm = TRUE), na.rm = TRUE),
    "; Q1 n", sum(res$CWB <= quantile(res$CWB, .25, na.rm = TRUE), na.rm = TRUE), "\n")

hr("Descriptives, main sample")
desc <- function(x) sprintf("n %5d mean %.3f sd %.3f min %.2f p25 %.2f med %.2f p75 %.2f max %.2f", sum(!is.na(x)),
                            mean(x, na.rm = TRUE), sd(x, na.rm = TRUE), min(x, na.rm = TRUE), quantile(x, .25, na.rm = TRUE),
                            median(x, na.rm = TRUE), quantile(x, .75, na.rm = TRUE), max(x, na.rm = TRUE))
for (v in c("priv3", "favors", "deserve", "colon", "therm_cold", "age", "female", "educ", "born_canada", "urban", "income8", "ideology", "w_pes"))
  cat(sprintf("%-12s %s\n", v, desc(s4[[v]])))
for (v in c("km_q4", "km_q1", "km_near", "km_q4_A", "km_q1_B")) cat(sprintf("%-12s %s | log: %s\n", v, desc(s4[[v]]), desc(L(s4[[v]]))))
cat("Alpha (3 items, main sample):", {
  x <- s4[, c("favors", "deserve", "colon")]; k <- 3; round(k / (k - 1) * (1 - sum(apply(x, 2, var)) / var(rowSums(x))), 3) }, "\n")
cat("Item correlations:\n"); print(round(cor(s4[, c("favors", "deserve", "colon")]), 3))
ev <- eigen(cor(s4[, c("favors", "deserve", "colon")]))$values; cat("Eigenvalues:", round(ev, 3), "\n")

# ---- 4. Figures -------------------------------------------------------------------------------------------
theme_set(theme_classic(base_size = 10) + theme(strip.background = element_blank(), strip.text = element_text(face = "bold"),
                                                plot.caption = element_text(hjust = 0, size = 8),
                                                plot.caption.position = "plot", plot.title.position = "plot"))
wrap <- function(x, w = 105) paste(strwrap(x, width = w), collapse = "\n")   # captions never run past the edge
save <- function(p, name, w = 6.5, h = 3.6) {
  ggsave(file.path(out, paste0(name, ".pdf")), p, width = w, height = h)
  ggsave(file.path(out, paste0(name, ".png")), p, width = w, height = h, dpi = 300)
  cat("wrote", name, "\n") }
N <- nrow(s4)
cap <- function(extra = "", w = 105) wrap(paste0("Non-Indigenous CES 2021 respondents in the main analysis sample (N = ", format(N, big.mark = ","), ")", extra, ". Unweighted."), w)
hist_g <- function(df, x, bw, xl, b = NULL) ggplot(df, aes({{ x }})) +
  geom_histogram(binwidth = bw, boundary = 0, fill = "grey60", colour = "white", linewidth = .2) +
  labs(x = xl, y = "Respondents") + (if (!is.null(b)) scale_x_continuous(breaks = b) else NULL)

# U1. Perceived-privilege scale
p <- hist_g(s4, priv3, 1 / 12, "Perceived privilege (0 = least, 1 = most)", seq(0, 1, .25)) +
  geom_vline(xintercept = mean(s4$priv3), linetype = "dashed") +
  labs(caption = cap(". Dashed line: mean. Mean of three items, each 0-1"))
save(p, "u01_privilege_scale")

# U2. The three items, raw answers, in the direction scored (right = more perceived privilege)
lv <- c("Strongly\ndisagree", "Somewhat\ndisagree", "Neither", "Somewhat\nagree", "Strongly\nagree")
it <- bind_rows(
  tibble(item = "Without special favours (agree = privilege)", a = s4$favors_raw),
  tibble(item = "Gotten less than deserve (disagree = privilege)", a = s4$deserve_raw),
  tibble(item = "Colonialism created conditions (disagree = privilege)", a = s4$colon_raw)) %>%
  mutate(a = factor(lv[a], levels = lv), item = factor(item, levels = unique(item)))
p <- ggplot(it, aes(a)) + geom_bar(fill = "grey60", width = .7) + facet_wrap(~item, ncol = 1) +
  labs(x = NULL, y = "Respondents", caption = cap(". Raw answer categories")) + theme(axis.text.x = element_text(size = 8))
save(p, "u02_privilege_items", h = 6)

# U3. Thermometer (reversed)
p <- hist_g(s5, therm_cold, .05, "Coldness towards Indigenous peoples (1 - thermometer/100; 0 = warmest, 1 = coldest)", seq(0, 1, .25)) +
  geom_vline(xintercept = mean(s5$therm_cold), linetype = "dashed") +
  labs(caption = wrap(paste0("Main sample respondents who answered the thermometer (N = ", format(nrow(s5), big.mark = ","), "). Dashed line: mean. Unweighted.")))
save(p, "u03_thermometer")

# U4. The two main distances, log scale with km labels
kmb <- c(5, 10, 25, 50, 100, 250, 500)
dd <- bind_rows(tibble(v = "Nearest well-off reserve (Q4, CWB >= 65)", km = s4$km_q4),
                tibble(v = "Nearest poor reserve (Q1, CWB <= 50)", km = s4$km_q1)) %>% mutate(v = factor(v, levels = unique(v)))
p <- ggplot(dd, aes(L(km))) + geom_histogram(bins = 40, fill = "grey60", colour = "white", linewidth = .2) +
  facet_wrap(~v, ncol = 1) + scale_x_continuous(breaks = L(kmb), labels = kmb) +
  labs(x = "Distance from riding centroid, km (log scale: log(km + 1))", y = "Respondents", caption = cap())
save(p, "u04_distances_main", h = 4.8)

# U5. Q1 distance by province (why the poor side is tested on the West)
p <- ggplot(s4, aes(prov_ab, L(km_q1))) + geom_boxplot(fill = "grey85", outlier.size = .4, width = .6) +
  scale_y_continuous(breaks = L(kmb), labels = kmb) +
  labs(x = "Province of the riding", y = "Nearest poor (Q1) reserve, km (log scale)",
       caption = cap(". One box per province; no outcome involved"))
save(p, "u05_q1_by_province")

# U6. Robustness distances: nearest reserve of any kind; Q4 under scenario A; Q1 under scenario B
dr <- bind_rows(tibble(v = "Nearest reserve, any CWB", km = s4$km_near),
                tibble(v = "Nearest Q4, scenario A (12 unscored = Q4)", km = s4$km_q4_A),
                tibble(v = "Nearest Q1, scenario B (12 unscored = Q1)", km = s4$km_q1_B)) %>% mutate(v = factor(v, levels = unique(v)))
p <- ggplot(dr, aes(L(km))) + geom_histogram(bins = 40, fill = "grey60", colour = "white", linewidth = .2) +
  facet_wrap(~v, ncol = 1) + scale_x_continuous(breaks = L(kmb), labels = kmb) +
  labs(x = "Distance from riding centroid, km (log scale)", y = "Respondents", caption = cap(". Robustness measures only"))
save(p, "u06_distances_robustness", h = 6)

# U7. Urban/rural: the five answers, and the binary used as control
ul <- c("Rural area\nor village", "Small town\n(1K-15K)", "Middle-sized\ntown (15K-50K)", "Suburb of a\nlarge town/city", "Large town\nor city (50K+)")
p <- ggplot(s4 %>% mutate(u = factor(ul[urban5], levels = ul), b = ifelse(urban == 1, "Urban (coded 1)", "Rural or town (coded 0)")),
            aes(u, fill = b)) + geom_bar(width = .7) + scale_fill_manual(values = c("grey75", "grey35"), name = NULL) +
  labs(x = NULL, y = "Respondents", caption = cap()) + theme(legend.position = "top", axis.text.x = element_text(size = 8))
save(p, "u07_urban_rural")

# U8. Controls: age, gender, education, born in Canada, province
el <- c("No schooling", "Some elementary", "Elementary", "Some secondary", "Secondary", "Some college", "College/CEGEP",
        "Some university", "Bachelor's", "Master's", "Prof./doctorate")
pa <- hist_g(s4, age, 5, "Age (years)") + labs(title = "Age")
pg <- ggplot(s4, aes(factor(female, 0:1, c("Man", "Woman")))) + geom_bar(fill = "grey60", width = .6) + labs(x = NULL, y = "Respondents", title = "Gender")
pb <- ggplot(s4, aes(factor(born_canada, 1:0, c("Born in\nCanada", "Born\nelsewhere")))) + geom_bar(fill = "grey60", width = .6) +
  labs(x = NULL, y = "Respondents", title = "Born in Canada")
pe <- ggplot(s4, aes(factor(el[educ], levels = el))) + geom_bar(fill = "grey60", width = .7) + coord_flip() +
  labs(x = NULL, y = "Respondents", title = "Education (entered 1-11)")
pp <- ggplot(s4, aes(prov_ab)) + geom_bar(fill = "grey60", width = .7) + labs(x = NULL, y = "Respondents", title = "Province (fixed effects)") +
  theme(axis.text.x = element_text(size = 7.5))
p <- (pa | pg | pb) / ((pe | pp) + plot_layout(widths = c(1.4, 1))) +
  plot_annotation(caption = cap(". Education: highest level completed"))
save(p, "u08_controls", h = 6.5)

# U9. Robustness-only controls: income, ideology; and the PES weight
il <- c("None", "$1-30K", "$30-60K", "$60-90K", "$90-110K", "$110-150K", "$150-200K", "$200K+")
pi <- ggplot(s4 %>% filter(!is.na(income8)), aes(factor(il[income8], levels = il))) + geom_bar(fill = "grey60", width = .7) +
  labs(x = NULL, y = "Respondents", title = paste0("Household income (n = ", format(sum(!is.na(s4$income8)), big.mark = ","), ")")) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 7))
pl <- ggplot(s4 %>% filter(!is.na(ideology)), aes(factor(ideology, 0:10))) + geom_bar(fill = "grey60", width = .7) +
  labs(x = "0 = left, 10 = right", y = "Respondents", title = paste0("Left-right self-placement (n = ", format(sum(!is.na(s4$ideology)), big.mark = ","), ")"))
pw <- hist_g(s4 %>% filter(!is.na(w_pes)), w_pes, .1, "PES weight") + labs(title = "PES survey weight")
p <- (pi | pl) / pw + plot_annotation(caption = cap(". Robustness rows only"))
save(p, "u09_robustness_controls", h = 6)

# U10. Montreal flag (the Montreal rule)
p <- ggplot(s4 %>% mutate(m = ifelse(montreal == 1, "Montreal CMA ridings", "All other ridings")), aes(m)) +
  geom_bar(fill = "grey60", width = .5) + labs(x = NULL, y = "Respondents", caption = cap(". Montreal = riding more than half inside the Montreal CMA", w = 70))
save(p, "u10_montreal", w = 4.5, h = 3.2)

# U11. Survey language (robustness: the main model by language; the French ab_col item differs)
p <- ggplot(s4, aes(factor(lang, c("English", "French")))) + geom_bar(fill = "grey60", width = .5) +
  labs(x = "Language in which the survey was answered", y = "Respondents",
       caption = cap(paste0(". French: ", sprintf("%.1f", 100 * mean(s4$lang == "French")), "% of the sample, ",
                            format(sum(s4$lang == "French" & s4$prov == 24), big.mark = ","), " of them in Quebec"), w = 70))
save(p, "u11_survey_language", w = 4.5, h = 3.2)

# U12. The fourth item (four-item robustness scale): perceived discrimination, CPS, asked of a subsample.
# Raw answers in the direction scored (right = less discrimination perceived = more perceived privilege).
dl <- c("A great\ndeal", "A lot", "A moderate\namount", "A little", "None\nat all")
n12 <- sum(!is.na(s4$discrim_raw))
p <- ggplot(s4 %>% filter(!is.na(discrim_raw)), aes(factor(dl[discrim_raw], levels = dl))) +
  geom_bar(fill = "grey60", width = .7) +
  labs(x = "Discrimination against Indigenous peoples in Canada\n(right = less discrimination perceived = more perceived privilege)",
       y = "Respondents",
       caption = wrap(paste0("Main sample respondents who were asked and answered the item (n = ", format(n12, big.mark = ","),
                             " of ", format(N, big.mark = ","), "; the CPS asked it of a subsample only). ",
                             "\"Don't know\" excluded. Raw answer categories. Unweighted.")))
save(p, "u12_discrimination_item")
