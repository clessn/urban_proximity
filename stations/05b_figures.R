# Station 5b (2026-12-14): figures added under his general figure rules (2026-12-14).
# NOT run on its own: sourced at the end of stations/05_results.R, which builds `d`, `main`, `therm`, `west`, `fed`, `fc`,
# `res`, `rc`, `D`, `v2`, `tr_idx`, `L`, `save`, `wrap` (same samples and geometry as the models). One command reruns everything:
#     Rscript stations/05_results.R > stations/tables/05_results_log.txt 2>&1
# Writes stations/figures/u16-u21 (PDF + PNG). Grayscale, no heatmap, no fill by value. Read-only on data/ and data-clean/.
suppressMessages({library(psych); library(patchwork)})
save <- function(p, name, w = 6.5, h = 3.6) {             # cairo PDF so that the Greek letters print
  ggsave(file.path(out, paste0(name, ".pdf")), p, width = w, height = h, device = cairo_pdf)
  ggsave(file.path(out, paste0(name, ".png")), p, width = w, height = h, dpi = 300); cat("wrote", name, "\n") }
hr("05b figures")
Nm <- format(nrow(main), big.mark = ",")

# ---- U16. Scree plot of the three privilege items, with parallel analysis (model: C2T fig_scree_by_scale.R) ----------
set.seed(2025); options(mc.cores = 1)
items <- main[, c("favors", "deserve", "colon")]
pa <- psych::fa.parallel(items, fa = "pc", n.iter = 100, plot = FALSE)
scree <- bind_rows(tibble(component = 1:3, eigenvalue = pa$pc.values, line = "Observed"),
                   tibble(component = 1:3, eigenvalue = pa$pc.sim, line = "Random data (parallel analysis)"))
cat("Eigenvalues (observed):", round(pa$pc.values, 3), " random-data means:", round(pa$pc.sim, 3), " components retained:", pa$ncomp, "\n")
p <- ggplot(scree, aes(component, eigenvalue, linetype = line)) + geom_hline(yintercept = 1, colour = "grey75", linewidth = .3) +
  geom_line(linewidth = .7) + geom_point(data = filter(scree, line == "Observed"), size = 2.2) +
  scale_linetype_manual(values = c("Observed" = "solid", "Random data (parallel analysis)" = "dashed"), name = NULL) +
  scale_x_continuous(breaks = 1:3) + labs(x = "Component", y = "Eigenvalue",
  caption = wrap(paste0("Eigenvalues of the correlation matrix of the three perceived-privilege items ",
    "(special favours, less than deserved, colonialism), main analysis sample (N = ", Nm, "). Dashed line: mean eigenvalues of 100 random data sets of the same size ",
    "(parallel analysis). Grey line: eigenvalue of 1. Unweighted."), 90)) + theme(legend.position = "top")
save(p, "u16_privilege_scree", w = 5, h = 3.6)

# ---- U17. Loadings of the one-factor model, with alpha and the first eigenvalue (model: C2T fig_facanal_dumbell_12vars.R) -
fa1 <- psych::fa(items, nfactors = 1, fm = "ml")
alp <- psych::alpha(items)$total$raw_alpha; alps <- psych::alpha(items)$total$std.alpha   # raw .84495, standardised .8457: the text gives the standardised one, .85
lam1 <- fa1$e.values[1]
cat("One-factor ML loadings:", round(fa1$loadings[, 1], 3), " alpha:", round(alp, 3), " standardised alpha:", round(alps, 3), " lambda1:", round(lam1, 3), " model df:", fa1$dof, "\n")
ld <- tibble(item = c("Overcome prejudice without special favours\n(agree = privilege)",
                      "Have gotten less than they deserve\n(disagree = privilege)",
                      "Colonialism created conditions\n(disagree = privilege)"),
             loading = as.numeric(fa1$loadings[, 1])) %>% mutate(item = factor(item, rev(item)))
ttl <- paste0("Perceived-privilege scale\nα = ", formatC(alps, format = "f", digits = 2), " | λ₁ = ", formatC(lam1, format = "f", digits = 2))
p <- ggplot(ld, aes(loading, item)) + geom_vline(xintercept = .3, linetype = "dotted", linewidth = .6) +
  geom_vline(xintercept = 0, colour = "grey70", linetype = "dashed", linewidth = .3) +
  geom_point(size = 2.5) + geom_text(aes(label = sprintf("%.2f", loading)), hjust = -.6, size = 2.9) +
  scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, .25)) + facet_wrap(~"x", labeller = as_labeller(c(x = ttl))) +
  labs(x = "Factor loading", y = NULL, caption = wrap(paste0("One-factor model (maximum likelihood), main analysis sample (N = ", Nm,
    "); items scored so that higher = more perceived privilege. With three items the one-factor model is just-identified (0 df), so it has no fit test. ",
    "α: standardised Cronbach's alpha; λ₁: first eigenvalue of the item correlation matrix. Dotted line: loading of 0.3."), 95)) +
  theme(strip.text = element_text(face = "bold", lineheight = 1.1))
save(p, "u17_privilege_loadings", w = 6.5, h = 3.4)

# ---- U18. Map: riding centroids and scored reserves (Q4 well-off, Q1 poor), with the dense South ---------------------
q75 <- 65; q25 <- 50                                   # the cut-offs of 04b (top and bottom quarters of the 626 scored communities)
grp <- ifelse(seq_len(nrow(res)) %in% tr_idx, "Unscored (12; scenarios A and B)",
       ifelse(is.na(res$CWB), NA, ifelse(res$CWB >= q75, "Well-off (Q4)", ifelse(res$CWB <= q25, "Poor (Q1)", "Middle (Q2-Q3)"))))
# check: the reserves marked here give exactly the distances the models use
e4 <- abs(apply(D[, which(grp == "Well-off (Q4)"), drop = FALSE], 1, min) - v2$dist_nearest_cwb_Q4_km)
e1 <- abs(apply(D[, which(grp == "Poor (Q1)"), drop = FALSE], 1, min) - v2$dist_nearest_cwb_Q1_km)
eA <- abs(apply(D, 1, min) - v2$dist_nearest_reserve_km)
cat("ridings off by > .5 km: Q4", sum(e4 > .5), " Q1", sum(e1 > .5), " any", sum(eA > .5), "; of those in the main sample: Q4",
    sum(e4 > .5 & fc$FEDUID %in% main$feduid), "\n"); print(data.frame(FEDUID = fc$FEDUID, e4, e1, eA)[e4 > .5 | e1 > .5 | eA > .5, ])
cat("CWB scored:", sum(!is.na(res$CWB)), " >=65:", sum(res$CWB >= 65, na.rm = TRUE), " <=50:", sum(res$CWB <= 50, na.rm = TRUE), "\n")
# The reserve groups match 04b (175 well-off, 167 poor of 626 scored). The distances differ in ~87 ridings because the
# centroids here are of the unioned riding polygons, not the centroids R/02d used for proximity_fed_v2 (the "any" distance
# differs in the same ridings): a centroid difference, not a classification one. Reported to him (station 6 notes).
stopifnot(sum(grp == "Well-off (Q4)", na.rm = TRUE) == 175, sum(grp == "Poor (Q1)", na.rm = TRUE) == 167)
cat("Map check, median |recomputed - model distance| km: Q4", median(e4), " Q1", median(e1), " any", median(eA), "\n")
cat("Map: reserves by group:"); print(table(grp, useNA = "ifany"))
rpts <- rc %>% mutate(grp = factor(grp, c("Well-off (Q4)", "Poor (Q1)", "Middle (Q2-Q3)", "Unscored (12; scenarios A and B)"))) %>% filter(!is.na(grp))
fedl <- st_simplify(fed, dTolerance = 800, preserveTopology = TRUE)
inr <- fc %>% mutate(in_sample = FEDUID %in% main$feduid)
box <- function(lon, lat) st_bbox(st_transform(st_as_sfc(st_bbox(c(xmin = lon[1], xmax = lon[2], ymin = lat[1], ymax = lat[2]), crs = 4326)), 3347))
bS <- box(c(-83.5, -70.5), c(41.6, 47.4)); bW <- box(c(-124.6, -112.5), c(48.2, 52.3))
shp <- c("Well-off (Q4)" = 17, "Poor (Q1)" = 1, "Middle (Q2-Q3)" = 16, "Unscored (12; scenarios A and B)" = 4)
siz <- c("Well-off (Q4)" = 1.6, "Poor (Q1)" = 1.5, "Middle (Q2-Q3)" = .35, "Unscored (12; scenarios A and B)" = 1.6)
col <- c("Well-off (Q4)" = "black", "Poor (Q1)" = "black", "Middle (Q2-Q3)" = "grey65", "Unscored (12; scenarios A and B)" = "black")
mp <- function(b = NULL, title) {
  g <- ggplot() + geom_sf(data = fedl, fill = "white", colour = "grey80", linewidth = .12) +
    geom_sf(data = inr, shape = 21, size = .7, fill = "grey45", colour = "grey45", stroke = 0) +
    geom_sf(data = rpts, aes(shape = grp, size = grp, colour = grp), stroke = .5) +
    scale_shape_manual(values = shp, name = NULL, drop = FALSE) + scale_size_manual(values = siz, name = NULL, drop = FALSE) +
    scale_colour_manual(values = col, name = NULL, drop = FALSE) + labs(title = title) +
    theme_void(base_size = 9) + theme(plot.title = element_text(face = "bold", size = 9), legend.position = "bottom",
                                       panel.border = element_rect(fill = NA, colour = "grey50", linewidth = .3))
  if (!is.null(b)) g <- g + coord_sf(crs = 3347, xlim = b[c("xmin", "xmax")], ylim = b[c("ymin", "ymax")], expand = FALSE, datum = NA)
  else g <- g + coord_sf(crs = 3347, datum = NA)
  g }
pC <- mp(NULL, "A. Ten provinces") + annotate("rect", xmin = bS["xmin"], xmax = bS["xmax"], ymin = bS["ymin"], ymax = bS["ymax"], fill = NA, colour = "black", linetype = "dashed", linewidth = .3) +
  annotate("rect", xmin = bW["xmin"], xmax = bW["xmax"], ymin = bW["ymin"], ymax = bW["ymax"], fill = NA, colour = "black", linetype = "dashed", linewidth = .3)
p <- (pC / (mp(bW, "B. South-west: Vancouver to Calgary") | mp(bS, "C. Windsor to Quebec City"))) +
  plot_layout(heights = c(1.25, 1), guides = "collect") +
  plot_annotation(caption = wrap(paste0("Grey dots: centroids of the ", nrow(inr), " federal ridings in the ten provinces (2013 representation order; ", sum(inr$in_sample), " hold the main sample); outlines: ridings. ",
    "Reserves (community centroids) by Community Well-Being index (2016 score; where missing, 2021, then 2011): well-off = top quartile (CWB ≥ ", round(q75), "), poor = bottom quartile (CWB ≤ ", round(q25), "); ",
    "the 12 communities with neither a score nor a census population count as well-off in scenario A and as poor in scenario B; the other ", sum(is.na(grp)), " without a score (census population below 65) are not shown. Riding centroids here are from Elections Canada boundaries. Dashed boxes in A: panels B and C. Territories excluded."), 110)) &
  theme(legend.position = "bottom", plot.caption = element_text(hjust = 0, size = 7.5))
save(p, "u18_map_ridings_reserves", w = 7, h = 8.2)

# ---- U19-U21. Continuous variables as violins with a box inside (replace the u01, u03, u04, u06 histograms and the age panel of u08)
vb <- function(df, x, lab, w = .8) ggplot(df, aes({{ x }}, {{ lab }})) + geom_violin(fill = "grey85", colour = "grey30", linewidth = .3, scale = "width", width = w) +
  geom_boxplot(width = .12, outlier.shape = NA, fill = "white", linewidth = .3) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 2, fill = "black") + labs(y = NULL)
# U19: the scale and the thermometer, on the same 0-1 axis
o <- bind_rows(tibble(v = "Perceived privilege (three-item scale)", x = main$priv3),
               tibble(v = "Coldness (1 - thermometer/100)", x = therm$therm_cold)) %>% mutate(v = factor(v, rev(unique(v))))
p <- vb(o, x, v) + scale_x_continuous(breaks = seq(0, 1, .25)) + labs(x = "Score (0-1; higher = more perceived privilege / colder)",
  caption = wrap(paste0("Main analysis sample: perceived privilege N = ", Nm, "; coldness N = ", format(nrow(therm), big.mark = ","),
    " (respondents who answered the thermometer). Violin: distribution; box: quartiles and median; diamond: mean. Unweighted.")))
save(p, "u19_outcomes_violin", h = 2.8)
# U20: the distances, log(km + 1) axis with km labels (main measures and robustness measures)
km_any <- v2$dist_nearest_reserve_km[match(main$feduid, fc$FEDUID)]
kmA <- pmin(main$km_q4, d_tr[match(main$feduid, fc$FEDUID)]); kmB <- pmin(main$km_q1, d_tr[match(main$feduid, fc$FEDUID)])
dv <- bind_rows(tibble(v = "Nearest well-off reserve (Q4): main", km = main$km_q4),
                tibble(v = "Nearest poor reserve (Q1): main", km = main$km_q1),
                tibble(v = "Nearest poor reserve (Q1): West only", km = west$km_q1),
                tibble(v = "Nearest reserve, any CWB (row 4)", km = km_any),
                tibble(v = "Nearest Q4, scenario A", km = kmA),
                tibble(v = "Nearest Q1, scenario B", km = kmB)) %>% mutate(v = factor(v, rev(unique(v))))
kmb2 <- c(1, 5, 10, 25, 50, 100, 250, 500, 1000)
p <- vb(dv, L(km), v) + scale_x_continuous(breaks = L(kmb2), labels = kmb2) +
  labs(x = "Distance from the riding centroid, km (log scale)",
  caption = wrap(paste0("Respondents in the main analysis sample (N = ", Nm, "; West N = ", format(nrow(west), big.mark = ","),
    "), each given the distance of their riding. Axis: log(km + 1), the scale used in the models, labelled in km. ",
    "Violin: distribution; box: quartiles and median; diamond: mean. Unweighted."), 110)) +
  theme(plot.margin = margin(5.5, 20, 5.5, 5.5))         # room for the "1000" tick on the right
save(p, "u20_distances_violin", w = 7.5, h = 4)
# U21: age
p <- vb(main %>% mutate(v = "Age"), age, v, w = .6) + labs(x = "Age (years)",
  caption = wrap(paste0("Main analysis sample (N = ", Nm, "). Violin: distribution; box: quartiles and median; diamond: mean. Unweighted."))) +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
save(p, "u21_age_violin", h = 2.2)
