# Spatial statistics for the cover map: (1) uncertainty of the site-wide cover fractions from the
# spatial-block cross-validation errors, (2) semivariograms of the mapped cover, (3) spatial block
# bootstrap intervals on the Spearman correlations of cover with 1 m slope and elevation.
#
# Study area = cells with final_mask_reason == 0 (build-final-mask.R); chosen model = cover_grouped.tif
# (bands dead, live, sand), fitted and cross-validated by fit-coverage-model-grouped.R. Conventions
# (cell area, 1 m terrain resampled bilinear to the map grid) are those of complex-scale-stats.R.
#
# Part 1, site-wide fractions. The per-cell RMSE cannot be divided by sqrt(2.9 million) because map
# errors are spatially correlated. Instead this uses the held-out predictions of scheme B in
# fit-coverage-model-grouped.R (10 spatial blocks of quadrats, each at least 44.8 m from any other
# block, left out one at a time, lambda tuned inside by 9-fold block CV), saved in
# outputs/coverage_model_grouped/nested_cv_predictions.rds; nothing is refitted. The script first
# checks that these rows reproduce the reported block-CV RMSE (0.179 pooled, 0.175 blocks weighted
# equally = square root of the mean of the 10 block MSEs). Error = predicted - observed proportion
# at lambda_min (the primary choice). For each block and class: the mean error over its
# quarter-quadrats. Across the 10 blocks (each block one unit, whatever its size): mean (estimated
# bias), SD, SE = SD/sqrt(10), t(9) 95% interval. For comparison the same with quadrats as the unit:
# 50 quadrat mean errors from scheme A (whole quadrats held out, 20 repeats of 10-fold CV; a
# quadrat's error is its mean over its 4 quarters, averaged over the 20 repeats), t(49) interval.
# Translation to the site: block-level errors are treated as independent draws. The study area
# (31.5 ha) spans many areas the size of a block, so the block-to-block part of the error largely
# averages out over the site, and what remains is the uncertainty in the mean error. Hence
#   "systematic" interval: site mean - (bias +/- t(9) * SE)     (true site mean if the bias is all
#                           that does not average out)
#   "one block" interval:  site mean - (bias +/- t(9) * SD * sqrt(1 + 1/10))   (as if the whole site
#                           behaved like one block: a prediction interval for one new block's mean
#                           error; more conservative)
# Point estimate shown both as mapped and bias-corrected (site mean - bias).
# Limits, stated plainly: "observed" is photo-derived cover from the pixel classifier, not ground
# truth, so classifier error is not in these numbers; the quadrats were placed purposively, not at
# random, so their mean error need not equal the map's mean error over the study area; about 12% of
# the study area has at least one predictor outside the training range (n_out_of_range.tif), where
# the CV errors say little; the three classes' errors sum to zero in every row, so the three
# intervals are not independent; with 10 blocks of 2 to 13 quadrats the SD among blocks is itself
# rough.
#
# Part 2, semivariograms of the mapped proportions inside the study area. gstat is not installed on
# euler, so pairs are sampled directly: for each target lag L, random study-area cells are drawn
# with replacement and paired with the cell at distance L in a random direction (offset rounded to
# whole cells; the first lag is exactly one cell, a rook neighbour), and pairs whose far end is also
# in the study area are kept, at least PAIRS per lag. Semivariance = mean of (z1 - z2)^2 / 2; the lag
# reported is the mean actual pair distance. Monte Carlo SE from 5 equal sub-batches of the pairs.
# Total variance = variance of the class over all study-area cells (the sill marked on the figure).
# Nugget share = semivariance at one cell / variance. Practical ranges = first lag where the
# semivariance reaches 50% and 95% of the variance, by linear interpolation between lags (NA = not
# within 300 m). An exponential model with nugget, c0 + c1 (1 - exp(-h / a)), is fitted by nls with
# relative (1/gamma^2) weights; it is reported as fitting decently only if it converges and no lag is
# off by more than 10%, otherwise it is not used. The map's predictors come from 6 x 6 pixel cells,
# so adjacent map cells share no pixels, but model error and orthomosaic blur can still correlate
# neighbours. Directional check for sand: E-W pairs (direction within 22.5 deg of east or west)
# versus N-S pairs (within 22.5 deg of north or south); the shore runs about N-S.
#
# Part 3, block bootstrap of the terrain correlations. Slope and elevation as in complex-scale-stats.R
# (its dem_1m.tif and slope_1m.tif, bilinear onto the map grid). The study area is tiled with square
# blocks anchored at the map's lower-left corner. Block side from Part 2: the largest 95% practical
# range among the classes rounded up to a multiple of 25 m; if that exceeds 150 m or is not reached
# within 300 m, 100 m and 200 m are both used; otherwise that size and twice it. A fixed random
# subsample of SUB cells is drawn once; each replicate resamples whole blocks with replacement (as
# many as there are blocks holding study-area cells) and recomputes Spearman on the subsample cells
# in the chosen blocks. Percentile 2.5% and 97.5% intervals over BOOT replicates. Partial blocks at
# the edge enter as they are, so replicate sizes vary.
#
# Inputs:  outputs/cover_map/{cover_grouped,final_mask_reason,n_out_of_range}.tif,
#          outputs/cover_map/complex_scale/{dem_1m,slope_1m}.tif, outputs/cover_map/complex_scale/{site_cover,spearman}.csv,
#          outputs/cover_map/final_mask/cover_by_mask_reason.csv (check only),
#          outputs/coverage_model_grouped/{nested_cv_predictions.rds,quadrat_clusters.csv},
#          clean_data/quad-data-xgb_model_final.rds
# Outputs (new folder outputs/cover_map/spatial_uncertainty/):
#          cv_block_errors.csv, cv_quadrat_errors.csv, bias_summary.csv, site_cover_intervals.csv, cv_errors.png,
#          variogram.csv, variogram_directional.csv, variogram_summary.csv, variogram.png,
#          spearman_bootstrap.csv, bootstrap_blocks.csv, spearman_bootstrap.png, checks.csv, run_info.json
# Run from the project root on euler:  /opt/R/4.3.2/bin/Rscript code/src/spatial-uncertainty.R
# Settings (environment, 2026-12-13): CV_DIR (default outputs/coverage_model_grouped) = the grouped
# fit whose predictions are used; completeness is checked against the repeat counts saved with that
# fit (cv_config.json, or for fits made before 2026-12-13 the repeats in its nested_cv_summary.csv),
# not a typed number. SU_OUT redirects the outputs; SU_PART1_ONLY=1 stops after Part 1 (for tests).
suppressPackageStartupMessages({library(terra); library(dplyr); library(readr); library(jsonlite)
  library(tidyr); library(ggplot2); library(patchwork); library(parallel)})
out <- Sys.getenv("SU_OUT", "outputs/cover_map/spatial_uncertainty"); dir.create(out, showWarnings = FALSE, recursive = TRUE)
CV_DIR <- Sys.getenv("CV_DIR", "outputs/coverage_model_grouped")
source("code/src/coverage-cv.R")                                   # read_cv_config(), check_cv_complete()
SEED <- 20261211
CORES <- as.integer(Sys.getenv("CORES", "6"))
PAIRS <- 500000                     # kept pairs per lag (omnidirectional)
PAIRS_DIR <- 300000                 # kept pairs per lag and direction (sand check)
LAGS <- c(NA, 0.66, 1, 2, 3, 5, 7.5, 10, 15, 20, 30, 50, 75, 100, 150, 200, 300)   # NA = one cell
SUB <- 500000                       # cells in the fixed subsample for the bootstrap (200,000 put rho within 0.0047 of full data: too close to 0.005)
BOOT <- 1000
classes <- c("dead", "live", "sand")
titles  <- c(live = "Live vegetation", dead = "Dead vegetation", sand = "Sand")
line_col <- c(live = "#009E73", dead = "#D55E00", sand = "#0072B2")   # Okabe-Ito, as complex-scale-stats.R
theme_set(theme_bw(base_size = 9) + theme(panel.grid.minor = element_blank(), strip.background = element_blank(),
                                          strip.text = element_text(face = "bold", size = 9)))
checks <- tibble()
check <- function(quantity, expected, got, tol) {
  checks <<- bind_rows(checks, tibble(quantity, expected, got, match = abs(got - expected) <= tol))
}

# ---- study area -----------------------------------------------------------------------------------
reason_r <- rast("outputs/cover_map/final_mask_reason.tif"); cg_r <- rast("outputs/cover_map/cover_grouped.tif")
nout_r <- rast("outputs/cover_map/n_out_of_range.tif")
stopifnot(compareGeom(reason_r, cg_r), compareGeom(reason_r, nout_r))
cell <- prod(res(reason_r)); res_m <- res(reason_r)[1]; NR <- nrow(reason_r); NC <- ncol(reason_r)
reason <- values(reason_r)[, 1]; kept <- !is.na(reason) & reason == 0; rm(reason)
Z <- values(cg_r); colnames(Z) <- classes
stopifnot(!anyNA(Z[kept, ]))
kept_idx <- which(kept)
area_m2 <- length(kept_idx) * cell; area_ha <- area_m2 / 1e4
site_mean <- colMeans(Z[kept_idx, ])
share_oor <- mean(values(nout_r)[kept_idx, 1] >= 1); rm(nout_r)
sc <- read_csv("outputs/cover_map/complex_scale/site_cover.csv", show_col_types = FALSE) %>% filter(model == "alternative (chosen)")
for (k in classes) check(paste("site mean", k, "(vs complex_scale/site_cover.csv)"), sc$mean_proportion[sc$class == k], site_mean[[k]], 1e-9)
fm <- read_csv("outputs/cover_map/final_mask/cover_by_mask_reason.csv", show_col_types = FALSE) %>% filter(reason == "0 kept")
check("study-area m2 (vs final_mask table)", fm$area_m2, area_m2, 1)
check("share of study area with >= 1 predictor out of range (vs final_mask table)", fm$share_out_of_range, share_oor, 1e-9)
cat(sprintf("study area: %d cells, %.0f m2; site means dead %.3f live %.3f sand %.3f; out of range %.3f\n",
            length(kept_idx), area_m2, site_mean[1], site_mean[2], site_mean[3], share_oor))

# ---- Part 1: CV errors -----------------------------------------------------------------------------
raw <- readRDS("clean_data/quad-data-xgb_model_final.rds")
Yc <- as.matrix(raw[, c("dead", "grass", "sand")]); Yp <- Yc / rowSums(Yc)           # counts -> proportions
clus <- read_csv(file.path(CV_DIR, "quadrat_clusters.csv"), show_col_types = FALSE)
rows <- tibble(row = seq_len(nrow(raw)), quadrant_key = raw$quadrant_key,
               quadrat = as.integer(sub("_.*$", "", raw$quadrant_key))) %>% left_join(clus, by = "quadrat")
stopifnot(nrow(rows) == 200, !anyNA(rows$cluster), n_distinct(rows$cluster) == 10, n_distinct(rows$quadrat) == 50)
cv <- readRDS(file.path(CV_DIR, "nested_cv_predictions.rds"))
cv_cfg <- read_cv_config(CV_DIR)
check_cv_complete(cv, cv_cfg, n_rows = nrow(raw), folds = read_cv_folds(CV_DIR))
cat(sprintf("CV predictions complete against %s: scheme A %d repeats, scheme B %d\n", cv_cfg$source,
            cv_cfg$schemes$repeats[cv_cfg$schemes$scheme == "A"], cv_cfg$schemes$repeats[cv_cfg$schemes$scheme == "B"]))
err_tab <- function(lab) {
  x <- cv %>% filter(substr(label, 1, 1) == lab) %>% left_join(rows, by = "row")
  stopifnot(max(abs(x$obs_dead - Yp[x$row, 1]), abs(x$obs_grass - Yp[x$row, 2]), abs(x$obs_sand - Yp[x$row, 3])) < 1e-12)
  x %>% mutate(err_dead = min_dead - obs_dead, err_live = min_grass - obs_grass, err_sand = min_sand - obs_sand,
               sq = err_dead^2 + err_live^2 + err_sand^2)
}
B <- err_tab("B"); A <- err_tab("A")
stopifnot(cv_cfg$schemes$repeats[cv_cfg$schemes$scheme == "B"] == 1, nrow(B) == nrow(raw),
          n_distinct(A$rep) == cv_cfg$schemes$repeats[cv_cfg$schemes$scheme == "A"], nrow(A) == nrow(raw) * n_distinct(A$rep))
# each held-out fold of scheme B is exactly one spatial block
fb <- distinct(B, fold, cluster); stopifnot(nrow(fb) == 10, !anyDuplicated(fb$fold), !anyDuplicated(fb$cluster))
rmse_pooled <- sqrt(mean(B$sq)); rmse_blocks <- sqrt(mean(tapply(B$sq, B$fold, mean)))
check("block-CV RMSE pooled (reported 0.179)", 0.179, rmse_pooled, 0.0005)
check("block-CV RMSE, blocks weighted equally (reported 0.175)", 0.175, rmse_blocks, 0.0005)
check("quadrat-CV RMSE (scheme A, reported 0.176)", 0.176, mean(tapply(A$sq, A$rep, function(s) sqrt(mean(s)))), 0.0005)
cat(sprintf("block-CV RMSE pooled %.4f, blocks weighted equally %.4f\n", rmse_pooled, rmse_blocks))

ecols <- paste0("err_", classes)
blocks <- B %>% group_by(block = cluster) %>%
  summarise(n_quarter_quadrats = n(), n_quadrats = n_distinct(quadrat), centre_x = mean(x), centre_y = mean(y),
            across(all_of(ecols), mean), rmse = sqrt(mean(sq)), .groups = "drop") %>%
  rename_with(~ sub("^err_", "mean_error_", .x), starts_with("err_"))
cat("\n== Block mean errors (predicted - observed), scheme B ==\n"); print(as.data.frame(blocks), digits = 3)
write_csv(blocks, file.path(out, "cv_block_errors.csv"))
quads <- A %>% group_by(rep, quadrat, cluster) %>% summarise(across(all_of(ecols), mean), .groups = "drop") %>%
  group_by(quadrat, block = cluster) %>% summarise(across(all_of(ecols), mean), .groups = "drop") %>%
  rename_with(~ sub("^err_", "mean_error_", .x), starts_with("err_"))
stopifnot(nrow(quads) == 50)
write_csv(quads, file.path(out, "cv_quadrat_errors.csv"))

summ_unit <- function(df, unit, pooled) bind_rows(lapply(classes, function(k) {
  e <- df[[paste0("mean_error_", k)]]; n <- length(e); tq <- qt(.975, n - 1)
  tibble(unit = unit, class = k, units = n, bias = mean(e), sd_among_units = sd(e), se = sd(e) / sqrt(n),
         t = tq, bias_lo = mean(e) - tq * sd(e) / sqrt(n), bias_hi = mean(e) + tq * sd(e) / sqrt(n),
         pooled_row_mean_error = pooled[[k]])
}))
pooledB <- sapply(classes, function(k) mean(B[[paste0("err_", k)]])); pooledA <- sapply(classes, function(k) mean(A[[paste0("err_", k)]]))
bias <- bind_rows(summ_unit(blocks, "10 spatial blocks (scheme B, primary)", pooledB),
                  summ_unit(quads, "50 quadrats (scheme A, comparison)", pooledA))
cat("\n== Estimated bias (mean of unit mean errors) ==\n"); print(as.data.frame(bias), digits = 3)
write_csv(bias, file.path(out, "bias_summary.csv"))

site <- bias %>% mutate(map_mean = site_mean[class], corrected_mean = map_mean - bias,
                        systematic_lo = map_mean - bias_hi, systematic_hi = map_mean - bias_lo,
                        half_one_block = t * sd_among_units * sqrt(1 + 1 / units),
                        one_block_lo = corrected_mean - half_one_block, one_block_hi = corrected_mean + half_one_block) %>%
  transmute(unit, class, map_mean, bias, corrected_mean, systematic_lo, systematic_hi, one_block_lo, one_block_hi,
            map_ha = map_mean * area_ha, corrected_ha = corrected_mean * area_ha,
            systematic_lo_ha = systematic_lo * area_ha, systematic_hi_ha = systematic_hi * area_ha,
            one_block_lo_ha = one_block_lo * area_ha, one_block_hi_ha = one_block_hi * area_ha, study_area_ha = area_ha)
cat("\n== Site cover with intervals (systematic = uncertainty in the mean error; one block = as if the site were one block) ==\n")
print(as.data.frame(site), digits = 3)
write_csv(site, file.path(out, "site_cover_intervals.csv"))

pb <- blocks %>% pivot_longer(starts_with("mean_error_"), names_to = "class", values_to = "e", names_prefix = "mean_error_") %>%
  mutate(class = factor(titles[class], titles))
pq <- quads %>% pivot_longer(starts_with("mean_error_"), names_to = "class", values_to = "e", names_prefix = "mean_error_") %>%
  mutate(class = factor(titles[class], titles))
pbi <- bias %>% mutate(class = factor(titles[class], titles), unit = ifelse(grepl("block", unit), "10 blocks", "50 quadrats"))
p_err <- ggplot() + geom_hline(yintercept = 0, colour = "grey60") +
  geom_point(data = mutate(pq, unit = "50 quadrats"), aes(unit, e), position = position_jitter(width = .15, height = 0, seed = 1),
             colour = "grey55", size = .9) +
  geom_point(data = mutate(pb, unit = "10 blocks"), aes(unit, e, size = n_quadrats), position = position_jitter(width = .15, height = 0, seed = 1),
             shape = 21, fill = "grey80", colour = "grey30") +
  geom_errorbar(data = pbi, aes(unit, ymin = bias_lo, ymax = bias_hi, colour = class), width = .25, linewidth = .8) +
  geom_point(data = pbi, aes(unit, bias, colour = class), size = 2.2) +
  facet_wrap(~class, nrow = 1) + scale_colour_manual(values = setNames(line_col, titles), guide = "none") +
  scale_size_area(max_size = 3.5, breaks = c(2, 5, 10), name = "Quadrats in block") +
  labs(x = NULL, y = "Mean error, predicted - observed proportion") + theme(legend.position = "bottom")
ggsave(file.path(out, "cv_errors.png"), p_err, width = 6.5, height = 3.6, dpi = 300)

if (Sys.getenv("SU_PART1_ONLY") == "1") {
  cat("\n== Checks (Part 1 only) ==\n"); print(as.data.frame(checks), digits = 6)
  write_csv(checks, file.path(out, "checks.csv"))
  cat("SU_PART1_ONLY=1: stopping after Part 1\n"); quit(save = "no", status = 0)
}

# ---- Part 2: semivariograms -----------------------------------------------------------------------
# terra numbers cells row by row from the top-left; row increases southwards
set.seed(SEED)
pairs_at <- function(Lc, n, dir = c("omni", "EW", "NS")) {
  dir <- match.arg(dir)
  i <- kept_idx[sample.int(length(kept_idx), n, replace = TRUE)]
  if (Lc == 1) {
    th <- switch(dir, omni = sample(0:3, n, TRUE), EW = sample(c(0, 2), n, TRUE), NS = sample(c(1, 3), n, TRUE)) * pi / 2
  } else {
    th <- switch(dir, omni = runif(n, 0, 2 * pi),
                 EW = runif(n, -pi / 8, pi / 8) + pi * sample(0:1, n, TRUE),
                 NS = runif(n, -pi / 8, pi / 8) + pi / 2 + pi * sample(0:1, n, TRUE))
  }
  dc <- round(Lc * cos(th)); dr <- -round(Lc * sin(th))
  r1 <- (i - 1) %/% NC + 1 + dr; c1 <- (i - 1) %% NC + 1 + dc
  ok <- (dc != 0 | dr != 0) & r1 >= 1 & r1 <= NR & c1 >= 1 & c1 <= NC
  j <- (r1 - 1) * NC + c1; ok[ok] <- kept[j[ok]]
  list(i = i[ok], j = j[ok], h = sqrt(dc[ok]^2 + dr[ok]^2) * res_m, tried = n)
}
semivar <- function(L, target, dir, cls) {
  Lc <- if (is.na(L)) 1 else L / res_m
  got <- list(); n_kept <- 0; tried <- 0
  while (n_kept < target) {
    p <- pairs_at(Lc, 2 * target, dir); got[[length(got) + 1]] <- p; n_kept <- n_kept + length(p$i); tried <- tried + p$tried
    if (tried > 100 * target) stop("too few pairs at lag ", L)
  }
  i <- unlist(lapply(got, `[[`, "i")); j <- unlist(lapply(got, `[[`, "j")); h <- unlist(lapply(got, `[[`, "h"))
  grp <- rep_len(1:5, length(i))
  bind_rows(lapply(cls, function(k) {
    g2 <- (Z[i, k] - Z[j, k])^2 / 2; sub <- tapply(g2, grp, mean)
    tibble(direction = dir, class = k, target_lag_m = if (is.na(L)) res_m else L, lag_m = mean(h),
           pairs = length(i), share_pairs_kept = length(i) / tried, gamma = mean(g2), mc_se = sd(sub) / sqrt(5))
  }))
}
t0 <- Sys.time()
vg <- bind_rows(lapply(LAGS, semivar, target = PAIRS, dir = "omni", cls = classes))
vgd <- bind_rows(lapply(LAGS, function(L) bind_rows(semivar(L, PAIRS_DIR, "EW", "sand"), semivar(L, PAIRS_DIR, "NS", "sand"))))
cat("variograms took", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")
vars <- sapply(classes, function(k) var(Z[kept_idx, k]))
vg <- vg %>% mutate(variance = vars[class], gamma_over_variance = gamma / variance)
vgd <- vgd %>% mutate(variance = vars[class], gamma_over_variance = gamma / variance)
cat("\n== Semivariogram (omnidirectional) ==\n"); print(as.data.frame(vg), digits = 3)
cat("\n== Sand, E-W vs N-S ==\n"); print(as.data.frame(vgd), digits = 3)
write_csv(vg, file.path(out, "variogram.csv")); write_csv(vgd, file.path(out, "variogram_directional.csv"))

reach <- function(h, g, thr) {
  w <- which(g >= thr); if (!length(w)) return(NA_real_); w <- w[1]
  if (w == 1) return(h[1])
  h[w - 1] + (thr - g[w - 1]) * (h[w] - h[w - 1]) / (g[w] - g[w - 1])
}
fit_exp <- function(h, g, v) {
  f <- tryCatch(nls(g ~ c0 + c1 * (1 - exp(-h / a)), start = list(c0 = g[1] * .8, c1 = v, a = 20),
                    weights = 1 / g^2, algorithm = "port", lower = c(0, 0, 0.01), upper = c(v * 5, v * 5, 5000),
                    control = nls.control(maxiter = 500, warnOnly = FALSE)), error = function(e) NULL)
  if (is.null(f)) return(list(ok = FALSE, c0 = NA, c1 = NA, a = NA, max_rel = NA, note = "nls did not converge"))
  cf <- coef(f); rel <- abs(fitted(f) - g) / g
  list(ok = max(rel) <= 0.10, c0 = cf[["c0"]], c1 = cf[["c1"]], a = cf[["a"]], max_rel = max(rel),
       note = if (max(rel) <= 0.10) "fits within 10% at every lag" else sprintf("not used: off by up to %.0f%% at some lag", 100 * max(rel)))
}
vsum <- bind_rows(lapply(c(classes, "sand E-W", "sand N-S"), function(k) {
  v <- switch(k, "sand E-W" = filter(vgd, direction == "EW"), "sand N-S" = filter(vgd, direction == "NS"), filter(vg, class == k))
  cl <- if (k %in% classes) k else "sand"; va <- vars[[cl]]
  fe <- fit_exp(v$lag_m, v$gamma, va)
  tibble(class = k, variance = va, sd = sqrt(va), gamma_one_cell = v$gamma[1], nugget_share = v$gamma[1] / va,
         gamma_300m_over_variance = v$gamma[nrow(v)] / va,
         range50_m = reach(v$lag_m, v$gamma, .5 * va), range95_m = reach(v$lag_m, v$gamma, .95 * va),
         exp_fit_ok = fe$ok, exp_nugget = fe$c0, exp_partial_sill = fe$c1, exp_range_param_m = fe$a,
         exp_practical_range_m = 3 * fe$a, exp_nugget_share = fe$c0 / (fe$c0 + fe$c1), exp_max_rel_error = fe$max_rel, exp_note = fe$note)
}))
cat("\n== Variogram summary ==\n"); print(as.data.frame(vsum), digits = 3)
write_csv(vsum, file.path(out, "variogram_summary.csv"))

hseq <- exp(seq(log(res_m), log(320), length.out = 200))
fits <- bind_rows(lapply(classes, function(k) { s <- filter(vsum, class == k)
  if (!isTRUE(s$exp_fit_ok)) return(NULL)
  tibble(class = k, lag_m = hseq, gamma = s$exp_nugget + s$exp_partial_sill * (1 - exp(-hseq / s$exp_range_param_m))) }))
lab_f <- function(df) mutate(df, class = factor(titles[class], titles[c("dead", "live", "sand")]))
xbr <- c(0.33, 1, 3, 10, 30, 100, 300)
p_vg <- ggplot(lab_f(vg), aes(lag_m, gamma, colour = class)) +
  geom_hline(data = lab_f(tibble(class = classes, v = vars)), aes(yintercept = v, colour = class), linetype = "dashed", linewidth = .4) +
  { if (nrow(fits)) geom_line(data = lab_f(fits), linetype = "dotted", linewidth = .5) } +
  geom_line(linewidth = .5) + geom_point(aes(shape = class), size = 1.4) +
  scale_x_log10(breaks = xbr, labels = c("0.33", "1", "3", "10", "30", "100", "300")) +
  scale_colour_manual(values = setNames(line_col, titles), name = NULL) + scale_shape_manual(values = c(16, 17, 15), name = NULL) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, .05))) +
  labs(x = "Lag (m, log scale)", y = "Semivariance", title = "All directions",
       subtitle = paste0("Dashed: variance of the class over the study area", if (nrow(fits)) "; dotted: exponential fit" else "")) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold", size = 9), plot.subtitle = element_text(size = 7.5))
p_dir <- ggplot(mutate(vgd, direction = ifelse(direction == "EW", "East-west", "North-south")), aes(lag_m, gamma, linetype = direction)) +
  geom_hline(yintercept = vars[["sand"]], colour = line_col[["sand"]], linetype = "dashed", linewidth = .4) +
  geom_line(colour = line_col[["sand"]], linewidth = .5) + geom_point(aes(shape = direction), colour = line_col[["sand"]], size = 1.3) +
  scale_x_log10(breaks = xbr, labels = c("0.33", "1", "3", "10", "30", "100", "300")) +
  scale_linetype_manual(values = c("solid", "22"), name = NULL) + scale_shape_manual(values = c(15, 0), name = NULL) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, .05))) +
  labs(x = "Lag (m, log scale)", y = "Semivariance", title = "Sand by direction", subtitle = "Within 22.5 degrees of each axis") +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold", size = 9), plot.subtitle = element_text(size = 7.5))
ggsave(file.path(out, "variogram.png"), p_vg + p_dir + plot_layout(widths = c(1.6, 1)), width = 6.5, height = 3.6, dpi = 300)

# ---- Part 3: block bootstrap of Spearman correlations --------------------------------------------
elev <- values(resample(rast("outputs/cover_map/complex_scale/dem_1m.tif"), reason_r, method = "bilinear"))[kept_idx, 1]
slope <- values(resample(rast("outputs/cover_map/complex_scale/slope_1m.tif"), reason_r, method = "bilinear"))[kept_idx, 1]
M <- cbind(Z[kept_idx, ], slope = slope, elev = elev); rm(slope, elev)
okt <- complete.cases(M); M <- M[okt, ]; xyk <- xyFromCell(reason_r, kept_idx[okt])
rm(Z); invisible(gc())
spc <- read_csv("outputs/cover_map/complex_scale/spearman.csv", show_col_types = FALSE)
sp_full <- cor(M, method = "spearman")
tv <- c(slope = "slope (1 m DEM, deg)", elev = "elevation (1 m DEM, m)")
for (k in classes) for (v in names(tv))
  check(sprintf("full-data rho %s-%s (vs complex_scale/spearman.csv)", k, v), spc$rho[spc$class == k & spc$terrain == tv[[v]]], sp_full[k, v], 1e-6)
set.seed(SEED + 1)
s_idx <- sort(sample.int(nrow(M), SUB)); Ms <- M[s_idx, ]
sp_sub <- cor(Ms, method = "spearman")
for (k in classes) for (v in names(tv))
  check(sprintf("subsample rho %s-%s vs full data (within 0.005)", k, v), sp_full[k, v], sp_sub[k, v], 0.005)

r95 <- vsum$range95_m[vsum$class %in% classes]
if (anyNA(r95) || max(r95) > 150) {
  SIZES <- c(100, 200)
  size_note <- sprintf("largest 95%% practical range %s; above 150 m or not reached, so 100 m and 200 m both used",
                       if (anyNA(r95)) "not reached within 300 m for at least one class" else sprintf("%.0f m", max(r95)))
} else {
  S1 <- max(25, ceiling(max(r95) / 25) * 25); SIZES <- c(S1, 2 * S1)
  size_note <- sprintf("largest 95%% practical range %.0f m, rounded up to %d m; %d m as sensitivity", max(r95), S1, 2 * S1)
}
cat("\nblock sizes:", size_note, "\n")
e <- ext(reason_r)
boot_one <- function(S) {
  bid_full <- paste(floor((xyk[, 1] - e$xmin) / S), floor((xyk[, 2] - e$ymin) / S))
  fill <- table(bid_full) * cell / S^2                             # share of each block's area in the study area (with terrain)
  ids <- names(fill); nb <- length(ids)
  bid_s <- factor(bid_full[s_idx], levels = ids); members <- split(seq_len(nrow(Ms)), bid_s)
  RNGkind("L'Ecuyer-CMRG"); set.seed(SEED + S)
  reps <- mclapply(seq_len(BOOT), function(b) {
    idx <- unlist(members[sample.int(nb, nb, replace = TRUE)], use.names = FALSE)
    cc <- cor(Ms[idx, ], method = "spearman"); c(cc[classes, "slope"], cc[classes, "elev"])
  }, mc.cores = CORES, mc.set.seed = TRUE)
  RNGkind("Mersenne-Twister")
  R <- do.call(rbind, reps); colnames(R) <- c(paste0(classes, "|slope"), paste0(classes, "|elev"))
  blk <- tibble(block_m = S, blocks_with_study_area = nb, blocks_at_least_half_full = sum(fill >= .5),
                study_area_in_block_units = nrow(M) * cell / S^2, median_cells_in_subsample_per_block = median(lengths(members)))
  res <- bind_rows(lapply(colnames(R), function(cn) { kv <- strsplit(cn, "|", fixed = TRUE)[[1]]
    tibble(class = kv[1], terrain = tv[[kv[2]]], rho_full = sp_full[kv[1], kv[2]], rho_subsample = sp_sub[kv[1], kv[2]],
           boot_mean = mean(R[, cn]), boot_sd = sd(R[, cn]), q025 = quantile(R[, cn], .025, names = FALSE),
           q975 = quantile(R[, cn], .975, names = FALSE), block_m = S, n_blocks = nb, replicates = nrow(R)) }))
  list(res = res, blk = blk)
}
t0 <- Sys.time()
bt <- lapply(SIZES, boot_one)
cat("bootstrap took", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")
boot <- bind_rows(lapply(bt, `[[`, "res")); bblk <- bind_rows(lapply(bt, `[[`, "blk"))
cat("\n== Spearman with block-bootstrap intervals ==\n"); print(as.data.frame(boot), digits = 3)
cat("\n== Blocks ==\n"); print(as.data.frame(bblk), digits = 4)
write_csv(boot, file.path(out, "spearman_bootstrap.csv")); write_csv(bblk, file.path(out, "bootstrap_blocks.csv"))

pbt <- boot %>% mutate(class = factor(titles[class], titles), terrain = factor(ifelse(grepl("^slope", terrain), "Slope (1 m)", "Elevation (1 m)"), c("Slope (1 m)", "Elevation (1 m)")),
                       block = factor(paste0(block_m, " m blocks (", n_blocks, ")"), unique(paste0(block_m, " m blocks (", n_blocks, ")"))))
p_bt <- ggplot(pbt, aes(x = rho_full, y = class, colour = class, shape = block)) + geom_vline(xintercept = 0, colour = "grey60") +
  geom_pointrange(aes(xmin = q025, xmax = q975), position = position_dodge(width = .55), size = .25, linewidth = .5) +
  facet_wrap(~terrain, nrow = 1) + scale_colour_manual(values = setNames(line_col, titles), guide = "none") +
  scale_shape_manual(values = c(16, 1), name = "Bootstrap unit (number of blocks)") + scale_y_discrete(limits = rev) +
  labs(x = "Spearman correlation with terrain (95% block-bootstrap interval)", y = NULL) + theme(legend.position = "bottom")
ggsave(file.path(out, "spearman_bootstrap.png"), p_bt, width = 6.5, height = 3, dpi = 300)

# ---- checks and provenance -----------------------------------------------------------------------
cat("\n== Checks ==\n"); print(as.data.frame(checks), digits = 6)
write_csv(checks, file.path(out, "checks.csv"))
stopifnot(all(checks$match))
sha <- function(dir) tryCatch(system2("git", c("-C", dir, "rev-parse", "HEAD"), stdout = TRUE), error = function(e) NA)
dirty <- function(dir) length(system2("git", c("-C", dir, "status", "--porcelain", "--untracked-files=no"), stdout = TRUE)) > 0
write_json(list(script = "code/src/spatial-uncertainty.R", model_dune_commit = sha("."), model_dune_uncommitted = dirty("."),
                script_tracked = length(system2("git", c("ls-files", "code/src/spatial-uncertainty.R"), stdout = TRUE)) > 0,
                mask_provenance = fromJSON("outputs/cover_map/final_mask_reason.json"),
                study_area_m2 = area_m2, study_area_cells = length(kept_idx), cell_m2 = cell, seed = SEED,
                part1 = list(source = paste0(file.path(CV_DIR, "nested_cv_predictions.rds"), ", schemes B (blocks) and A (quadrats), lambda_min"),
                             cv_config_source = cv_cfg$source, cv_repeats = setNames(as.list(cv_cfg$schemes$repeats), cv_cfg$schemes$scheme),
                             error = "predicted - observed proportion", rmse_block_pooled = rmse_pooled, rmse_block_equal = rmse_blocks,
                             intervals = "systematic: t(9) * SD/sqrt(10); one block: t(9) * SD * sqrt(1 + 1/10)"),
                part2 = list(method = "direct random pair sampling, gstat not installed", pairs_per_lag = PAIRS, pairs_per_lag_directional = PAIRS_DIR,
                             lags_m = c(res_m, LAGS[-1]), direction_tolerance_deg = 22.5, exp_fit_rule = "nls, 1/gamma^2 weights, used only if every lag within 10%"),
                part3 = list(subsample_cells = SUB, replicates = BOOT, block_sizes_m = SIZES, block_size_rule = size_note,
                             block_origin = "map extent lower-left corner", interval = "percentile 2.5%, 97.5%"),
                cores = CORES, R = R.version.string, terra = as.character(packageVersion("terra")),
                date = format(Sys.time()), host = Sys.info()[["nodename"]]),
           file.path(out, "run_info.json"), auto_unbox = TRUE, pretty = TRUE, digits = NA)
cat("done\n")
