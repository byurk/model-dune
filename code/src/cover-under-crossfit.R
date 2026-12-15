# The cover map refitted on photo-held-out target fractions (written 2026-12-15).
#
# Why: the published grouped coverage model (fit-coverage-model-grouped.R -> coverage_model_grouped.rds
# -> build-cover-map.R -> cover_grouped.tif) was fitted to quarter-quadrat fractions from a pixel
# classifier that had seen pixels of the same photographs. nested-crossfit.R produced fractions from
# classifiers that never saw the photograph. This script asks what the MAP looks like if the grouped
# lasso is fitted to those fractions instead, on the frozen mask, and how many cells would change
# eligibility under mask rules 6 and 7 (astra_6_3_review_Dec_2027.md: keep the mask fixed for the
# paired comparison; count eligibility changes before deciding whether to update it). No mask is written.
#
# ---- Target construction ------------------------------------------------------------------------
# PRIMARY ("ref"): for each of the 200 quarter-quadrats, ref_* of predictions_by_quarter.csv: the
#   fractions from the reference classifier of the outer block in which that photograph was held out
#   (fitted on the polygons of every photograph outside that block, about 45 photographs; never on
#   this photograph or its block). One fraction per quarter-quadrat, all 200 exist.
# SENSITIVITY ("cfmean"): the mean over the 9 outer blocks in which the quarter-quadrat was outer
#   training of its cross-fitted fraction cf_* (crossfit_training_targets.csv; each from a classifier
#   fitted on the other photo folds of that block, so it also never saw the photograph).
# Published ("pub"): the fractions in clean_data/quad-data-xgb_model_final.rds (= old_* in both CSVs).
#
# ---- Stage 2 --------------------------------------------------------------------------------------
# fit_path, pred_path, sqdist, group_folds and tune are copied verbatim from
# fit-coverage-model-grouped.R; the final model there is set.seed(20261208); tune(X, Yp, Yp,
# raw$quadrat, k = 10, reps = 20), lambda_min. The same call is made here with Yp replaced by the
# target. Check: the same call on the published target must reproduce coverage_model_grouped.rds.
#
# ---- Map ------------------------------------------------------------------------------------------
# Predictors: the saved 20-band outputs/cover_map/predictors_6x.tif made by build-cover-map.R (nothing
# is recomputed from the orthomosaic). Prediction: predict_grouped() from cover-map-utils.R, in blocks
# of 1e6 cells, written as FLT4S like cover_grouped.tif. Check: the saved published model through this
# path must reproduce cover_grouped.tif. All statistics use the values as stored in the .tif files.
#
# ---- Statistics on the frozen mask (outputs/cover_map/final_mask_reason.tif, md5 0fa235f7..., code 0)
# Site cover, per-cell differences, terrain strata exactly as terrain-strata.R (2 m cells, slope
# classes 0-5-15 deg, 8 sectors; check: its strata_table.csv map_* columns are reproduced), steep SW and
# steep E sand and their difference, also on in-range cells (n_out_of_range == 0), and Spearman
# correlations with 1 m slope and elevation as complex-scale-stats.R (check: its spearman.csv).
#
# ---- Mask eligibility (no mask is written) -------------------------------------------------------
# build-final-mask.R is re-implemented here with the cover map as an argument; check: with
# cover_grouped.tif it reproduces the frozen reason raster cell for cell. Rule 7 reads the map's live
# cover directly. Rule 6 reads a polygon layer (lush_candidates.gpkg) that was made once on 12-11 from
# the map ("every kept patch of 25 m2 or more that the alternative model calls more than 75.1% live",
# map-rebuild.md) and then given verdicts by Brian; the code that made it is not in any repo. So:
#   A  literal: rule 6 polygons as they are; rules 1-8 re-applied with the new map's live cover.
#   B  rule 6 candidates regenerated from each map by the stated rule: map cells not masked by rules
#      1-5, live > THR, 8-connected patches of >= 25 m2. A candidate cell inside an existing lush piece
#      takes that piece's verdict; a candidate cell outside every piece is unreviewed. B masks
#      unreviewed cells (blank counts as not grass, as build-final-mask.R does); Bu keeps them.
#      THR = the most live published training row (0.751). Bthr uses the most live row of the
#      map's own target instead. Rule 7's candidate exclusion uses the regenerated rule 6 set.
#   B is compared with B on the published map (same reconstruction), not with the frozen mask; how
#   well the reconstruction matches the existing polygon layer on the published map is reported.
#
# Run from ~/repos/model-dune on euler:
#   OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 GDAL_NUM_THREADS=1 nice -n 10 \
#     /opt/R/4.3.2/bin/Rscript code/src/cover-under-crossfit.R > outputs/cover_under_crossfit/run_log.txt 2>&1
# Outputs: outputs/cover_under_crossfit/ (new folder). Resumable: fitted models (models.rds) and map
# rasters (cover_crossfit_*.tif) are reused if present; delete them to redo.
suppressPackageStartupMessages({library(tidyverse); library(glmnet); library(terra); library(data.table); library(jsonlite)})
source("code/src/cover-map-utils.R")
options(warn = 1)
terraOptions(progress = 0, threads = 1); setDTthreads(1)
OUT <- "outputs/cover_under_crossfit"; dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
CF  <- "outputs/coverage_model_crossfit"
GM  <- Sys.getenv("GRASS_MASK", "../grass-mask")
MASK_MD5 <- "0fa235f71b613552ccd4f53e577ab477"
SEED_FINAL <- 20261208
K <- 10
RESP <- c("dead", "grass", "sand"); classes <- c("dead", "live", "sand")
t_start <- Sys.time()
stamp <- function(...) { cat(format(Sys.time(), "%F %T "), sprintf(...), "\n", sep = ""); flush(stdout()) }
hdr <- function(x) cat("\n== ", x, " ==\n", sep = "")
md5 <- function(f) unname(tools::md5sum(f))
checks <- list()
chk <- function(name, value, tol, ok = value <= tol) {
  checks[[length(checks) + 1]] <<- tibble(check = name, value = value, tolerance = tol, pass = ok)
  stamp("check %s: %s (tolerance %s) %s", name, format(value, digits = 4), format(tol), if (ok) "PASS" else "FAIL")
  if (!ok) stop("check failed: ", name)
}

# =================================================================== 1. targets
raw <- readRDS("clean_data/quad-data-xgb_model_final.rds") %>%
  mutate(quadrat = as.integer(str_extract(quadrant_key, "^\\d+")))
P20 <- raw %>% select(-starts_with("ortho_6"), -ends_with("_n"), -matches("_p\\d$"),
                      -starts_with("ortho"), -ends_with("_min"), -ends_with("_max")) %>%
  select(-quadrant_key, -quadrat, -all_of(RESP)) %>% names()
stopifnot(length(P20) == 20, nrow(raw) == 200, n_distinct(raw$quadrat) == 50, !anyDuplicated(raw$quadrant_key))
X <- as.matrix(raw[, P20])
Yc <- as.matrix(raw[, RESP]); Y_pub <- Yc / rowSums(Yc)

pq <- read_csv(file.path(CF, "predictions_by_quarter.csv"), show_col_types = FALSE)
stopifnot(nrow(pq) == 200, !anyDuplicated(pq$quadrant_key), setequal(pq$quadrant_key, raw$quadrant_key))
pq <- pq[match(raw$quadrant_key, pq$quadrant_key), ]
chk("predictions_by_quarter old_* = published fractions", max(abs(as.matrix(pq[, paste0("old_", RESP)]) - Y_pub)), 1e-12)
Y_ref <- as.matrix(pq[, paste0("ref_", RESP)]); colnames(Y_ref) <- RESP
stopifnot(!anyNA(Y_ref), max(abs(rowSums(Y_ref) - 1)) < 1e-9)
# the held-out photograph's block must be the block it was held out of
clus <- read_csv("outputs/coverage_model_grouped/quadrat_clusters.csv", show_col_types = FALSE)
stopifnot(all(pq$block == clus$cluster[match(raw$quadrat, clus$quadrat)]))

tt <- read_csv(file.path(CF, "crossfit_training_targets.csv"), show_col_types = FALSE)
stopifnot(nrow(tt) == 1800, all(count(tt, quadrant_key)$n == 9), setequal(tt$quadrant_key, raw$quadrant_key),
          !anyDuplicated(tt[, c("block", "quadrant_key")]))
# a quarter-quadrat is never cross-fitted inside its own block
stopifnot(all(tt$block != clus$cluster[match(tt$quadrat, clus$quadrat)]))
cfm <- tt %>% group_by(quadrant_key) %>% summarise(across(c(cf_dead, cf_grass, cf_sand, old_dead, old_grass, old_sand), mean), .groups = "drop")
cfm <- cfm[match(raw$quadrant_key, cfm$quadrant_key), ]
chk("crossfit_training_targets old_* = published fractions", max(abs(as.matrix(cfm[, paste0("old_", RESP)]) - Y_pub)), 1e-12)
Y_cfm <- as.matrix(cfm[, paste0("cf_", RESP)]); colnames(Y_cfm) <- RESP
Y_cfm <- Y_cfm / rowSums(Y_cfm)

TARGETS <- list(pub = Y_pub, ref = Y_ref, cfmean = Y_cfm)
hdr("target fractions: difference from the published fractions (200 quarter-quadrats, equal weight)")
tdiff <- map_dfr(c("ref", "cfmean"), function(nm) {
  D <- TARGETS[[nm]] - Y_pub
  tibble(target = nm, class = c(classes, "all (distance)"),
         mean_diff = c(colMeans(D), NA), rms_diff = c(sqrt(colMeans(D^2)), sqrt(mean(rowSums(D^2)))),
         max_abs = c(apply(abs(D), 2, max), max(sqrt(rowSums(D^2)))),
         mean_target = c(colMeans(TARGETS[[nm]]), NA), mean_published = c(colMeans(Y_pub), NA))
})
print(as.data.frame(tdiff), digits = 3); write_csv(tdiff, file.path(OUT, "target_differences.csv"))
write_csv(tibble(quadrant_key = raw$quadrant_key, quadrat = raw$quadrat, block = pq$block,
                 pub_dead = Y_pub[, 1], pub_live = Y_pub[, 2], pub_sand = Y_pub[, 3],
                 ref_dead = Y_ref[, 1], ref_live = Y_ref[, 2], ref_sand = Y_ref[, 3],
                 cfmean_dead = Y_cfm[, 1], cfmean_live = Y_cfm[, 2], cfmean_sand = Y_cfm[, 3]),
          file.path(OUT, "targets_by_quarter.csv"))
MAXLIVE <- sapply(TARGETS, function(Y) max(Y[, 2]))
stamp("most live training row: %s", paste(names(MAXLIVE), sprintf("%.4f", MAXLIVE), collapse = ", "))

# =================================================================== 2. stage 2 (copied from fit-coverage-model-grouped.R)
fit_path <- function(X, Y, lambda = NULL) {
  ctr <- colMeans(X); scl <- apply(X, 2, sd); scl[scl == 0] <- 1
  g <- glmnet(scale(X, ctr, scl), Y, family = "multinomial", alpha = 1, lambda = lambda,
              standardize = FALSE, maxit = 1e6)
  list(g = g, ctr = ctr, scl = scl)
}
pred_path <- function(f, X, s) {                            # rows x 3 x length(s)
  p <- predict(f$g, newx = scale(X, f$ctr, f$scl), s = s, type = "response")
  array(p, dim = c(nrow(X), 3, length(s)))
}
sqdist <- function(obs, p) apply(p, 3, function(pp) rowSums((obs - pp)^2))   # rows x lambdas
group_folds <- function(g, k) { u <- unique(g); k <- min(k, length(u))
  f <- sample(rep_len(seq_len(k), length(u))); f[match(g, u)] }
tune <- function(X, Y, Yobs, g, k = K, reps = 3) {
  full <- fit_path(X, Y); lam <- full$g$lambda
  curves <- map(seq_len(reps), function(r) {
    fold <- group_folds(g, k)
    m <- sapply(sort(unique(fold)), function(j) {
      f <- fit_path(X[fold != j, , drop = FALSE], Y[fold != j, , drop = FALSE], lambda = lam)
      colMeans(sqdist(Yobs[fold == j, , drop = FALSE], pred_path(f, X[fold == j, , drop = FALSE], lam)))
    })
    w <- as.numeric(table(fold)) / length(fold)
    tibble(mean = as.numeric(m %*% w), se = apply(m, 1, sd) / sqrt(ncol(m)))
  })
  cv <- tibble(lambda = lam, mse = rowMeans(sapply(curves, `[[`, "mean")),
               se = rowMeans(sapply(curves, `[[`, "se")))
  i <- which.min(cv$mse)
  list(fit = full, cv = cv, lambda_min = lam[i],
       lambda_1se = max(lam[cv$mse <= cv$mse[i] + cv$se[i]]))
}
n_pred <- function(g, s) { cf <- coef(g, s = s); sum(Reduce(`|`, lapply(cf, function(z) as.matrix(z)[-1, 1] != 0))) }
fit_final <- function(Y) {
  set.seed(SEED_FINAL)
  t <- tune(X, Y, Y, raw$quadrat, k = K, reps = 20)
  list(glmnet = t$fit$g, center = t$fit$ctr, scale = t$fit$scl, predictors = P20,
       lambda_min = t$lambda_min, lambda_1se = t$lambda_1se, primary = "lambda_min", cv_curve = t$cv, seed = SEED_FINAL)
}
coef_mat <- function(m) { cf <- coef(m$glmnet, s = m$lambda_min); sapply(cf, function(z) as.matrix(z)[, 1]) }

m_saved <- readRDS("outputs/coverage_model_grouped.rds")
mfile <- file.path(OUT, "models.rds")
if (file.exists(mfile)) { MODELS <- readRDS(mfile); stamp("models reused from %s", mfile) } else {
  t0 <- Sys.time()
  MODELS <- map(TARGETS, fit_final)
  saveRDS(MODELS, mfile)
  stamp("three final fits (20 x 10-fold tuning each) in %.1f min", as.numeric(difftime(Sys.time(), t0, units = "mins")))
}
hdr("reproduction of the published model from the published target")
chk("refit lambda_min vs saved (relative)", abs(MODELS$pub$lambda_min / m_saved$lambda_min - 1), 1e-10)
chk("refit lambda path vs saved (max abs)", if (length(MODELS$pub$glmnet$lambda) == length(m_saved$glmnet$lambda))
      max(abs(MODELS$pub$glmnet$lambda - m_saved$glmnet$lambda)) else Inf, 1e-12)
chk("refit centre/scale vs saved", max(abs(c(MODELS$pub$center - m_saved$center, MODELS$pub$scale - m_saved$scale))), 1e-12)
chk("refit coefficients at lambda_min vs saved", max(abs(coef_mat(MODELS$pub) - coef_mat(m_saved))), 1e-10)
p_saved <- predict_grouped(m_saved, X); p_refit <- predict_grouped(MODELS$pub, X)
chk("refit predictions on the 200 rows vs saved", max(abs(p_saved - p_refit)), 1e-10)

lam_tab <- map_dfr(names(MODELS), function(nm) tibble(target = nm, lambda_min = MODELS[[nm]]$lambda_min,
  lambda_1se = MODELS[[nm]]$lambda_1se, n_predictors_min = n_pred(MODELS[[nm]]$glmnet, MODELS[[nm]]$lambda_min),
  cv_rmse_min = sqrt(min(MODELS[[nm]]$cv_curve$mse))))
print(as.data.frame(lam_tab), digits = 4); write_csv(lam_tab, file.path(OUT, "model_summary.csv"))
coefs <- map_dfr(names(MODELS), function(nm) { cm <- coef_mat(MODELS[[nm]])
  tibble(target = nm, predictor = rownames(cm), dead = cm[, "dead"], live = cm[, "grass"], sand = cm[, "sand"]) })
write_csv(coefs, file.path(OUT, "coefficients_lambda_min.csv"))
fitted200 <- map(MODELS, ~ predict_grouped(.x, X))
in_sample <- map_dfr(names(MODELS), function(nm) tibble(target = nm,
  rmse_vs_own_target = sqrt(mean(rowSums((fitted200[[nm]] - TARGETS[[nm]])^2))),
  rmse_vs_published = sqrt(mean(rowSums((fitted200[[nm]] - Y_pub)^2))),
  fitted_mean_dead = mean(fitted200[[nm]][, 1]), fitted_mean_live = mean(fitted200[[nm]][, 2]), fitted_mean_sand = mean(fitted200[[nm]][, 3])))
hdr("in-sample fit on the 200 rows (not a validation score)"); print(as.data.frame(in_sample), digits = 4)
write_csv(in_sample, file.path(OUT, "in_sample_fit.csv"))

# =================================================================== 3. the map
pr <- rast("outputs/cover_map/predictors_6x.tif")
stopifnot(identical(names(pr), PRED_NAMES))
cg_r <- rast("outputs/cover_map/cover_grouped.tif")
stopifnot(compareGeom(pr, cg_r))
GTIFF_OPT <- c("COMPRESS=DEFLATE", "PREDICTOR=3", "TILED=YES", "BIGTIFF=IF_SAFER")
predict_map <- function(m) {
  Xm <- values(pr, mat = TRUE); ok <- which(stats::complete.cases(Xm))
  P <- matrix(NA_real_, nrow(Xm), 3, dimnames = list(NULL, c("dead", "grass", "sand")))
  for (b in split(ok, ceiling(seq_along(ok) / 1e6))) P[b, ] <- predict_grouped(m, Xm[b, , drop = FALSE])
  stopifnot(max(abs(rowSums(P[ok, , drop = FALSE]) - 1)) < 1e-9)
  P
}
to_raster <- function(P, f) {
  r <- rast(pr, nlyrs = 3); names(r) <- c("dead", "grass", "sand"); values(r) <- P
  tmp <- sub("\\.tif$", ".tmp.tif", f)
  writeRaster(r, tmp, datatype = "FLT4S", gdal = GTIFF_OPT, names = c("dead", "grass", "sand"), overwrite = TRUE)
  stopifnot(file.rename(tmp, f))
}
hdr("reproduction of cover_grouped.tif through this prediction path")
cg_pub <- values(cg_r)
t0 <- Sys.time(); P <- predict_map(m_saved)
stopifnot(identical(is.na(P[, 1]), is.na(cg_pub[, 1])))
chk("saved model via predictors_6x.tif vs cover_grouped.tif (max abs, before float32)", max(abs(P - cg_pub), na.rm = TRUE), 1e-6)
f32 <- function(x) readBin(writeBin(as.numeric(x), raw(), size = 4), "numeric", size = 4, n = length(x))
okc <- !is.na(P[, 1])
chk("same, our values rounded to float32 vs stored (max abs)", max(abs(f32(P[okc, ]) - cg_pub[okc, ])), 1e-7)
n_f32_diff <- sum(f32(P[okc, ]) != cg_pub[okc, ])
stamp("cells x classes whose float32 value differs from cover_grouped.tif: %d of %d", n_f32_diff, 3 * sum(okc))
rm(P); invisible(gc())
stamp("published map reproduced in %.1f min", as.numeric(difftime(Sys.time(), t0, units = "mins")))
MAPS <- list(pub = cg_pub)
for (nm in c("ref", "cfmean")) {
  f <- file.path(OUT, sprintf("cover_crossfit_%s.tif", nm))
  if (!file.exists(f)) { t0 <- Sys.time(); to_raster(predict_map(MODELS[[nm]]), f)
    stamp("wrote %s in %.1f min", f, as.numeric(difftime(Sys.time(), t0, units = "mins"))) }
  MAPS[[nm]] <- values(rast(f))
  stopifnot(identical(is.na(MAPS[[nm]][, 1]), is.na(cg_pub[, 1])))
}
invisible(gc())

# =================================================================== 4. statistics on the frozen mask
stopifnot(md5("outputs/cover_map/final_mask_reason.tif") == MASK_MD5)
reason_r <- rast("outputs/cover_map/final_mask_reason.tif"); nout_r <- rast("outputs/cover_map/n_out_of_range.tif")
stopifnot(compareGeom(reason_r, cg_r), compareGeom(reason_r, nout_r))
cell_m2 <- prod(res(reason_r)); e <- ext(reason_r)
reason_frozen <- values(reason_r)[, 1]; kept <- !is.na(reason_frozen) & reason_frozen == 0
for (nm in names(MAPS)) stopifnot(!anyNA(MAPS[[nm]][kept, ]))
area_kept <- sum(kept) * cell_m2
stamp("frozen mask: %d kept cells, %.1f m2", sum(kept), area_kept)

hdr("site cover on kept ground")
site <- map_dfr(names(MAPS), function(nm) tibble(model = nm, class = classes, mean_proportion = colMeans(MAPS[[nm]][kept, ]),
                                                 area_ha = colMeans(MAPS[[nm]][kept, ]) * area_kept / 1e4, total_ha = area_kept / 1e4))
print(as.data.frame(site), digits = 4); write_csv(site, file.path(OUT, "site_cover.csv"))
cs <- read_csv("outputs/cover_map/complex_scale/site_cover.csv", show_col_types = FALSE) %>% filter(model == "alternative (chosen)")
chk("published site cover vs complex_scale/site_cover.csv", max(abs(cs$mean_proportion - site$mean_proportion[site$model == "pub"])), 1e-9)

hdr("per-cell differences on kept ground (model minus published)")
celld <- map_dfr(c("ref", "cfmean"), function(nm) map_dfr(1:3, function(k) {
  d <- MAPS[[nm]][kept, k] - cg_pub[kept, k]
  q <- quantile(d, c(0, .01, .05, .25, .5, .75, .95, .99, 1))
  tibble(model = nm, class = classes[k], mean = mean(d), sd = sd(d), mean_abs = mean(abs(d)),
         min = q[1], p01 = q[2], p05 = q[3], p25 = q[4], median = q[5], p75 = q[6], p95 = q[7], p99 = q[8], max = q[9],
         share_abs_gt_0.02 = mean(abs(d) > 0.02), share_abs_gt_0.05 = mean(abs(d) > 0.05), share_abs_gt_0.10 = mean(abs(d) > 0.10),
         cor_with_published = cor(MAPS[[nm]][kept, k], cg_pub[kept, k]))
}))
print(as.data.frame(celld), digits = 3); write_csv(celld, file.path(OUT, "cell_differences.csv"))
dominant <- map_dfr(names(MAPS), function(nm) { w <- max.col(MAPS[[nm]][kept, ], ties.method = "first")
  tibble(model = nm, class = classes, share_dominant = as.numeric(table(factor(w, 1:3))) / sum(kept)) })
write_csv(dominant, file.path(OUT, "dominant_class.csv"))
sw <- max.col(cg_pub[kept, ], ties.method = "first")
for (nm in c("ref", "cfmean")) stamp("cells whose dominant class differs from published (%s): %.2f%%", nm,
                                     100 * mean(max.col(MAPS[[nm]][kept, ], ties.method = "first") != sw))

# ---- terrain strata exactly as terrain-strata.R
sect <- c("N", "NE", "E", "SE", "S", "SW", "W", "NW"); slev <- c("< 5 deg", "5-15 deg", ">= 15 deg")
dem1 <- rast("outputs/cover_map/complex_scale/dem_1m.tif"); slope1 <- rast("outputs/cover_map/complex_scale/slope_1m.tif")
asp1 <- terrain(dem1, v = "aspect", unit = "degrees", neighbors = 8)
east1 <- sin(slope1 * pi / 180) * sin(asp1 * pi / 180)
north1 <- sin(slope1 * pi / 180) * cos(asp1 * pi / 180)
bil <- function(r) values(resample(r, reason_r, method = "bilinear"))[, 1]
xy <- xyFromCell(reason_r, seq_len(ncell(reason_r)))
slope_m <- bil(slope1)
dt <- data.table(cell = seq_len(ncell(reason_r)), i2 = floor((xy[, 1] - 561800) / 2), j2 = floor((4728600 - xy[, 2]) / 2),
                 kept, slope = slope_m, east = bil(east1), north = bil(north1))
rm(xy); invisible(gc())
g2 <- dt[, .(n_all = .N, n_kept = sum(kept), slope = mean(slope[kept]), east = mean(east[kept]), north = mean(north[kept])), by = .(i2, j2)]
assign_stratum <- function(s, ea, no) {
  asp <- (atan2(ea, no) * 180 / pi) %% 360
  list(aspect = asp, sector = factor(sect[floor(((asp + 22.5) %% 360) / 45) + 1], sect),
       slope_class = cut(s, c(0, 5, 15, Inf), labels = slev, right = FALSE, include.lowest = TRUE))
}
g2[, c("aspect", "sector", "slope_class") := assign_stratum(slope, east, north)]
K_ <- dt[kept == TRUE, .(cell, i2, j2)]
K_ <- merge(K_, g2[, .(i2, j2, slope_class, sector)], by = c("i2", "j2"))
setorder(K_, cell); stopifnot(nrow(K_) == sum(kept), identical(K_$cell, which(kept)))
K_[, oor := values(nout_r)[cell, 1] >= 1]
for (nm in names(MAPS)) for (k in 1:3) set(K_, j = paste0(nm, "_", classes[k]), value = MAPS[[nm]][K_$cell, k])
stamp("kept cells in 2 m cells with no terrain value: %d", K_[is.na(slope_class) | is.na(sector), .N])
strat_row <- function(m, sc, sec) {
  r <- data.table(slope_class = sc, sector = sec, area_ha = nrow(m) * cell_m2 / 1e4, share_oor = mean(m$oor))
  for (nm in names(MAPS)) for (k in classes) r[[paste0(nm, "_", k)]] <- mean(m[[paste0(nm, "_", k)]])
  for (nm in c("ref", "cfmean")) for (k in classes) r[[paste0("d_", nm, "_", k)]] <- r[[paste0(nm, "_", k)]] - r[[paste0("pub_", k)]]
  r
}
strata <- rbindlist(c(
  lapply(slev, function(s) rbindlist(lapply(sect, function(a) strat_row(K_[slope_class == s & sector == a], s, a)))),
  list(strat_row(K_[slope_class == "< 5 deg"], "< 5 deg", "all (pooled)"), strat_row(K_[!is.na(slope_class)], "all", "all (total)"))))
fwrite(strata, file.path(OUT, "strata_table.csv"))
st_old <- fread("outputs/cover_map/terrain_strata/strata_table.csv")
st_m <- merge(st_old[, .(slope_class, sector, area_ha, map_dead, map_live, map_sand)],
              strata[, .(slope_class, sector, a2 = area_ha, pub_dead, pub_live, pub_sand)], by = c("slope_class", "sector"))
stopifnot(nrow(st_m) == 26)
chk("strata: area and published map cover vs terrain_strata/strata_table.csv",
    with(st_m, max(abs(c(area_ha - a2, map_dead - pub_dead, map_live - pub_live, map_sand - pub_sand)))), 1e-9)
hdr("sand by stratum (published, ref, cfmean)")
print(dcast(strata[sector %in% sect], slope_class ~ sector, value.var = "pub_sand"), digits = 3)
print(dcast(strata[sector %in% sect], slope_class ~ sector, value.var = "ref_sand"), digits = 3)
print(dcast(strata[sector %in% sect], slope_class ~ sector, value.var = "cfmean_sand"), digits = 3)

swe <- rbindlist(lapply(c("all", "in range", "out of range"), function(w) {
  sub <- switch(w, all = K_, "in range" = K_[oor == FALSE], "out of range" = K_[oor == TRUE])
  rbindlist(lapply(names(MAPS), function(nm) {
    s_sw <- sub[slope_class == ">= 15 deg" & sector == "SW"]; s_e <- sub[slope_class == ">= 15 deg" & sector == "E"]
    data.table(cells = w, model = nm, steep_SW_ha = nrow(s_sw) * cell_m2 / 1e4, steep_E_ha = nrow(s_e) * cell_m2 / 1e4,
               sand_steep_SW = mean(s_sw[[paste0(nm, "_sand")]]), sand_steep_E = mean(s_e[[paste0(nm, "_sand")]]),
               live_steep_SW = mean(s_sw[[paste0(nm, "_live")]]), live_steep_E = mean(s_e[[paste0(nm, "_live")]]),
               dead_steep_SW = mean(s_sw[[paste0(nm, "_dead")]]), dead_steep_E = mean(s_e[[paste0(nm, "_dead")]]))
  }))
}))
swe[, sand_SW_minus_E := sand_steep_SW - sand_steep_E]
hdr("steep SW vs steep E"); print(swe, digits = 3); fwrite(swe, file.path(OUT, "steep_sw_e.csv"))

# ---- Spearman with slope and elevation as complex-scale-stats.R
elev_m <- values(resample(dem1, reason_r, method = "bilinear"))[, 1]
okT <- kept & !is.na(elev_m) & !is.na(slope_m)
spear <- rbindlist(lapply(names(MAPS), function(nm) {
  sp <- cor(cbind(MAPS[[nm]][okT, ], slope = slope_m[okT], elev = elev_m[okT]), method = "spearman")
  rbind(data.table(model = nm, class = classes, terrain = "slope (1 m DEM, deg)", rho = sp[1:3, "slope"], cells = sum(okT)),
        data.table(model = nm, class = classes, terrain = "elevation (1 m DEM, m)", rho = sp[1:3, "elev"], cells = sum(okT)))
}))
sp_old <- fread("outputs/cover_map/complex_scale/spearman.csv")[!grepl("sensitivity", terrain)]
sp_m <- merge(sp_old, spear[model == "pub"], by = c("class", "terrain"))
stopifnot(nrow(sp_m) == 6)
chk("Spearman (published) vs complex_scale/spearman.csv", max(abs(sp_m$rho.x - sp_m$rho.y)), 1e-9)
hdr("Spearman correlations on kept ground"); print(dcast(spear, class + terrain ~ model, value.var = "rho"), digits = 3)
fwrite(spear, file.path(OUT, "spearman.csv"))
rm(dt, east1, north1); invisible(gc())

# =================================================================== 5. mask eligibility (build-final-mask.R re-implemented)
HEIGHT_M <- 3; BUSH_LIVE <- 0.9; BUSH_HEIGHT_M <- 1; BUSH_MIN_M2 <- 5; BUSH_JOIN_M <- 3; LUSH_MIN_M2 <- 25
rev <- file.path(GM, "review")
gm_commit <- system2("git", c("-C", GM, "rev-parse", "HEAD"), stdout = TRUE)
gm_dirty <- system2("git", c("-C", GM, "status", "--porcelain", "--", "review"), stdout = TRUE)
stamp("grass-mask at %s; uncommitted changes in review/: %d", gm_commit, length(gm_dirty))
norm <- function(x) { x <- tolower(trimws(x)); ifelse(is.na(x) | x == "", "(blank)", x) }
hand  <- vect(file.path(rev, "hand_mask_utm.gpkg"))
big   <- vect(file.path(rev, "woodland_big_candidate.gpkg"))
patch <- vect(file.path(rev, "review_patches.gpkg"));            patch$v <- norm(patch$verdict)
small <- vect(file.path(rev, "woodland_small_candidates.gpkg")); small$v <- norm(small$verdict)
water <- vect(file.path(rev, "water_candidates.gpkg"));          water$v <- norm(water$verdict)
lush  <- vect(file.path(rev, "lush_candidates.gpkg"));           lush$v  <- norm(lush$verdict)
drawn <- vect(file.path(rev, "my_edits.gpkg"));                  drawn$v <- if (nrow(drawn)) norm(drawn$class) else character(0)
tmpl <- rast("outputs/cover_map/n_out_of_range.tif")
n_out <- values(tmpl)[, 1]; has <- !is.na(n_out); cell <- prod(res(tmpl))
inside <- function(x) if (nrow(x) == 0) rep(FALSE, ncell(tmpl)) else !is.na(values(rasterize(x, tmpl, field = 1))[, 1])
in_hand  <- inside(hand)
in_big   <- inside(big) & !inside(patch[patch$v == "grass", ])
in_small <- inside(small[small$v != "grass", ])
in_water <- inside(water[water$v != "grass", ])
chm <- rast(file.path(rev, "lidar_canopy_height_2m.tif"))
chm_e <- focal(chm, 3, min, na.rm = TRUE)
h <- values(resample(chm_e, tmpl, method = "near"))[, 1]
stopifnot(!anyNA(h[has]))
tall <- h >= HEIGHT_M
in_lush_poly <- inside(lush[lush$v != "grass", ])
in_drawn <- inside(drawn[drawn$v != "grass", ])
marked_grass <- inside(patch[patch$v == "grass", ]) | inside(small[small$v == "grass", ]) | inside(lush[lush$v == "grass", ])
h_grid <- values(resample(chm, tmpl, method = "near"))[, 1]
lush$pid <- seq_len(nrow(lush))
lush_id <- values(rasterize(lush, tmpl, field = "pid"))[, 1]
pre6 <- has & !(in_hand | in_big | in_small | in_water | tall); pre6[is.na(pre6)] <- FALSE

assemble <- function(live, in_lush) {      # rules 1-8 of build-final-mask.R, with rule 6 set and map live given
  bush_cell <- !is.na(live) & live > BUSH_LIVE & h_grid >= BUSH_HEIGHT_M & !marked_grass
  cand <- bush_cell & has & !(in_hand | in_big | in_small | in_water | tall | in_lush | in_drawn)
  cl <- disagg(aggregate(buffer(as.polygons(patches(setValues(tmpl, ifelse(cand, 1, NA)), directions = 8)), BUSH_JOIN_M)))
  cl$id <- seq_len(nrow(cl))
  cl_id <- values(rasterize(cl, tmpl, field = "id"))[, 1]
  stopifnot(!anyNA(cl_id[cand]))
  cl_m2 <- tapply(cand, factor(cl_id, levels = cl$id), sum) * cell
  bush <- cand & cl_m2[cl_id] >= BUSH_MIN_M2
  bush[is.na(bush)] <- FALSE
  reason <- ifelse(in_hand, 1L, ifelse(in_big, 2L, ifelse(in_small, 3L, ifelse(in_water, 4L, ifelse(tall, 5L,
            ifelse(in_lush, 6L, ifelse(bush, 7L, ifelse(in_drawn, 8L, 0L))))))))
  reason[!has] <- NA
  bc <- bush_cell; bc[is.na(bc)] <- FALSE; cd <- cand; cd[is.na(cd)] <- FALSE
  list(reason = reason, rule7_condition = bc & has, rule7_candidates = cd, rule7_masked_any = bush,
       n_clusters = nrow(cl), n_clusters_masked = sum(cl_m2 >= BUSH_MIN_M2, na.rm = TRUE))
}
lush_candidates <- function(live, thr, dirs = 8) {     # stated rule of 12-11; code not kept, reconstructed
  c6 <- pre6 & !is.na(live) & live > thr
  p <- values(patches(setValues(tmpl, ifelse(c6, 1, NA)), directions = dirs))[, 1]
  a <- tapply(p[c6], p[c6], length) * cell
  c6 & p %in% as.integer(names(a)[a >= LUSH_MIN_M2])
}
rule6_from <- function(cand6, unreviewed_masked) {
  v <- ifelse(is.na(lush_id), NA_character_, lush$v[lush_id])
  if (unreviewed_masked) cand6 & (is.na(v) | v != "grass") else cand6 & !is.na(v) & v != "grass"
}
LIVE <- map(MAPS, ~ .x[, 2])

hdr("mask: re-implementation reproduces the frozen mask")
t0 <- Sys.time()
R_frozen <- assemble(LIVE$pub, in_lush_poly)
chk("re-implemented mask vs frozen final_mask_reason.tif (cells differing)", sum(xor(is.na(R_frozen$reason), is.na(reason_frozen))) +
      sum(R_frozen$reason != reason_frozen, na.rm = TRUE), 0)
stamp("mask assembled in %.1f min", as.numeric(difftime(Sys.time(), t0, units = "mins")))

hdr("rule 6 reconstruction on the published map vs the existing lush polygons")
in_lush_any <- !is.na(lush_id) & has
THR <- MAXLIVE[["pub"]]
recon <- rbindlist(lapply(c(8, 4), function(dd) {
  c6 <- lush_candidates(LIVE$pub, THR, dd)
  data.table(directions = dd, threshold = THR, reconstructed_m2 = sum(c6) * cell, polygons_m2_on_map = sum(in_lush_any) * cell,
             both_m2 = sum(c6 & in_lush_any) * cell, reconstructed_only_m2 = sum(c6 & !in_lush_any) * cell,
             polygons_only_m2 = sum(!c6 & in_lush_any) * cell,
             reconstructed_only_now_kept_m2 = sum(c6 & !in_lush_any & kept) * cell,
             polygons_only_now_kept_m2 = sum(!c6 & in_lush_any & kept) * cell)
}))
print(recon, digits = 4); fwrite(recon, file.path(OUT, "rule6_reconstruction_check.csv"))

summarise_scn <- function(R, scenario, map_nm, base, base_name, cand6 = NULL) {
  rs <- R$reason; kp <- !is.na(rs) & rs == 0; kb <- !is.na(base) & base == 0
  M <- MAPS[[map_nm]]
  data.table(scenario = scenario, map = map_nm, compared_with = base_name,
             kept_cells = sum(kp), kept_m2 = sum(kp) * cell,
             kept_dead = mean(M[kp, 1]), kept_live = mean(M[kp, 2]), kept_sand = mean(M[kp, 3]),
             rule6_cells = sum(rs == 6, na.rm = TRUE), rule7_cells = sum(rs == 7, na.rm = TRUE),
             rule6_candidate_cells = if (is.null(cand6)) NA_integer_ else sum(cand6),
             rule7_condition_cells = sum(R$rule7_condition), rule7_clusters = R$n_clusters, rule7_clusters_masked = R$n_clusters_masked,
             enter_kept_cells = sum(kp & !kb), leave_kept_cells = sum(!kp & kb),
             enter_kept_m2 = sum(kp & !kb) * cell, leave_kept_m2 = sum(!kp & kb) * cell, net_change_m2 = (sum(kp) - sum(kb)) * cell)
}
trans <- function(R, scenario, map_nm, base, base_name) {
  a <- factor(base, 0:8); b <- factor(R$reason, 0:8)
  tb <- as.data.table(table(from = a, to = b)); tb <- tb[N > 0 & from != to]
  tb[, `:=`(scenario = scenario, map = map_nm, compared_with = base_name, m2 = N * cell)]
  setnames(tb, "N", "cells"); tb[, .(scenario, map, compared_with, from_reason = from, to_reason = to, cells, m2)]
}
SUM <- list(); TR <- list(); RULE <- list()
SUM[[1]] <- summarise_scn(R_frozen, "frozen (re-implemented)", "pub", reason_frozen, "frozen mask")
# A: polygons fixed, rule 7 on the new map
for (nm in c("ref", "cfmean")) {
  R <- assemble(LIVE[[nm]], in_lush_poly)
  SUM[[length(SUM) + 1]] <- summarise_scn(R, "A literal (rule 6 polygons fixed)", nm, reason_frozen, "frozen mask")
  TR[[length(TR) + 1]] <- trans(R, "A literal (rule 6 polygons fixed)", nm, reason_frozen, "frozen mask")
  RULE[[length(RULE) + 1]] <- data.table(scenario = "A", map = nm, rule = 7,
    condition_enter_cells = sum(R$rule7_condition & !R_frozen$rule7_condition), condition_leave_cells = sum(!R$rule7_condition & R_frozen$rule7_condition),
    masked7_enter_cells = sum(R$reason == 7 & reason_frozen != 7, na.rm = TRUE), masked7_leave_cells = sum(R$reason != 7 & reason_frozen == 7, na.rm = TRUE))
  stamp("scenario A, %s: done", nm)
}
# B: rule 6 regenerated from each map
for (variant in c("B", "Bu", "Bthr")) {
  um <- variant != "Bu"
  maps_v <- if (variant == "Bthr") c("ref", "cfmean") else c("pub", "ref", "cfmean")
  c6_pub <- lush_candidates(LIVE$pub, THR)
  r6_pub <- rule6_from(c6_pub, um); R_pubB <- assemble(LIVE$pub, r6_pub)
  base_nm <- sprintf("%s on the published map", if (variant == "Bthr") "B" else variant)
  for (nm in maps_v) {
    thr <- if (variant == "Bthr") MAXLIVE[[nm]] else THR
    c6 <- if (nm == "pub") c6_pub else lush_candidates(LIVE[[nm]], thr)
    r6 <- rule6_from(c6, um)
    R <- if (nm == "pub") R_pubB else assemble(LIVE[[nm]], r6)
    lab <- sprintf("%s (rule 6 regenerated, thr %.3f, unreviewed %s)", variant, thr, if (um) "masked" else "kept")
    SUM[[length(SUM) + 1]] <- summarise_scn(R, lab, nm, R_pubB$reason, base_nm, c6)
    SUM[[length(SUM) + 1]] <- summarise_scn(R, lab, nm, reason_frozen, "frozen mask", c6)
    if (nm != "pub") {
      TR[[length(TR) + 1]] <- trans(R, lab, nm, R_pubB$reason, base_nm)
      RULE[[length(RULE) + 1]] <- data.table(scenario = variant, map = nm, rule = 6,
        condition_enter_cells = sum(c6 & !c6_pub), condition_leave_cells = sum(!c6 & c6_pub),
        masked6_enter_cells = sum(r6 & !r6_pub), masked6_leave_cells = sum(!r6 & r6_pub),
        enter_unreviewed_cells = sum(c6 & !c6_pub & is.na(lush_id)))
      RULE[[length(RULE) + 1]] <- data.table(scenario = variant, map = nm, rule = 7,
        condition_enter_cells = sum(R$rule7_condition & !R_pubB$rule7_condition), condition_leave_cells = sum(!R$rule7_condition & R_pubB$rule7_condition),
        masked7_enter_cells = sum(R$reason == 7 & R_pubB$reason != 7, na.rm = TRUE), masked7_leave_cells = sum(R$reason != 7 & R_pubB$reason == 7, na.rm = TRUE))
    }
    stamp("scenario %s, %s: done", variant, nm)
  }
}
SUM <- rbindlist(SUM); TR <- rbindlist(TR); RULE <- rbindlist(RULE, fill = TRUE)
hdr("eligibility summary"); print(SUM, digits = 4)
hdr("rule-condition changes (cells)"); print(RULE)
hdr("reason transitions (cells, from -> to)"); print(TR)
fwrite(SUM, file.path(OUT, "eligibility_summary.csv")); fwrite(TR, file.path(OUT, "eligibility_transitions.csv"))
fwrite(RULE, file.path(OUT, "eligibility_rule_conditions.csv"))

# =================================================================== 6. figure
png(file.path(OUT, "sand_difference.png"), width = 2400, height = 1300, res = 200)
layout(matrix(1:2, 1), widths = c(1.15, 1))
d_sand <- rep(NA_real_, ncell(reason_r)); d_sand[kept] <- MAPS$ref[kept, 3] - cg_pub[kept, 3]
L <- ceiling(quantile(abs(d_sand[kept]), 0.99) * 20) / 20
dr <- aggregate(setValues(rast(reason_r), d_sand), 4, fun = "mean", na.rm = TRUE)
bg <- aggregate(setValues(rast(reason_r), ifelse(has & !kept, 1, NA)), 4, fun = "max", na.rm = TRUE)
bg <- mask(bg, dr, inverse = TRUE)
pal <- hcl.colors(101, "Blue-Red 3")
plot(clamp(dr, -L, L, values = TRUE), col = pal, range = c(-L, L), axes = FALSE, mar = c(1, 1, 3, 5),
     main = sprintf("Sand, held-out-photo target minus published\n(kept ground, 1.3 m blocks; colours clipped at +/-%.2f)", L),
     plg = list(cex = 0.8), cex.main = 0.85)
plot(bg, col = "grey85", add = TRUE, legend = FALSE)
par(mar = c(4.5, 4.5, 3, 1))
br <- seq(0, 1, by = 0.01)
ix <- findInterval(cg_pub[kept, 3], br, all.inside = TRUE); iy <- findInterval(MAPS$ref[kept, 3], br, all.inside = TRUE)
cnt <- matrix(tabulate((iy - 1) * 100 + ix, nbins = 100 * 100), 100, 100)   # [x bin, y bin]
z <- log10(cnt); z[cnt == 0] <- NA
image(br, br, z, col = hcl.colors(50, "Blues 3", rev = TRUE), xlab = "Sand, published model", ylab = "Sand, held-out-photo target model",
      main = sprintf("Per cell, %s kept cells (shade = log10 count)", format(sum(kept), big.mark = ",")), cex.main = 0.85, asp = 1)
abline(0, 1, lty = 2, col = "grey30")
zr <- range(z, na.rm = TRUE); lv <- 10^seq(0, floor(zr[2]))
legend("topleft", legend = format(lv, big.mark = ",", scientific = FALSE), title = "cells per bin",
       fill = hcl.colors(50, "Blues 3", rev = TRUE)[pmax(1, round(49 * (log10(lv) - zr[1]) / diff(zr)) + 1)], bty = "n", cex = 0.75)
dev.off()

# =================================================================== provenance
chk_tab <- bind_rows(checks); write_csv(chk_tab, file.path(OUT, "checks.csv"))
inputs <- c("clean_data/quad-data-xgb_model_final.rds", file.path(CF, "predictions_by_quarter.csv"), file.path(CF, "crossfit_training_targets.csv"),
            "outputs/coverage_model_grouped/quadrat_clusters.csv", "outputs/coverage_model_grouped.rds", "outputs/cover_map/predictors_6x.tif",
            "outputs/cover_map/cover_grouped.tif", "outputs/cover_map/final_mask_reason.tif", "outputs/cover_map/n_out_of_range.tif",
            "outputs/cover_map/complex_scale/dem_1m.tif", "outputs/cover_map/complex_scale/slope_1m.tif",
            "outputs/cover_map/complex_scale/site_cover.csv", "outputs/cover_map/complex_scale/spearman.csv",
            "outputs/cover_map/terrain_strata/strata_table.csv",
            file.path(rev, c("hand_mask_utm.gpkg", "woodland_big_candidate.gpkg", "review_patches.gpkg", "woodland_small_candidates.gpkg",
                             "water_candidates.gpkg", "lush_candidates.gpkg", "my_edits.gpkg", "lidar_canopy_height_2m.tif")))
write_json(list(script = "code/src/cover-under-crossfit.R", script_md5 = md5("code/src/cover-under-crossfit.R"),
                date = format(Sys.time()), host = Sys.info()[["nodename"]],
                model_dune_commit = system("git rev-parse HEAD", intern = TRUE),
                model_dune_status = system("git status --porcelain", intern = TRUE),
                grass_mask_commit = gm_commit, grass_mask_review_uncommitted = gm_dirty,
                seeds = list(final_fit = SEED_FINAL, note = "set.seed(20261208) before each tune(), as fit-coverage-model-grouped.R"),
                targets = list(primary = "ref_* of predictions_by_quarter.csv", sensitivity = "mean over 9 blocks of cf_* in crossfit_training_targets.csv"),
                lush_threshold_published = THR, max_live_by_target = as.list(MAXLIVE),
                inputs = setNames(as.list(md5(inputs)), inputs),
                outputs_tif_md5 = as.list(md5(list.files(OUT, "\\.tif$", full.names = TRUE))),
                checks = chk_tab, minutes = as.numeric(difftime(Sys.time(), t_start, units = "mins")),
                session = capture.output(sessionInfo())),
           file.path(OUT, "run_info.json"), auto_unbox = TRUE, pretty = TRUE, digits = NA)
stamp("done in %.1f min", as.numeric(difftime(Sys.time(), t_start, units = "mins")))
