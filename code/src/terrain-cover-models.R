# How much of the spatial pattern of mapped cover (dead, live, sand) do terrain and modelled wind
# explain, judged on held-out ground? Multi-variable additive and interaction models on 2 m cells,
# scored by spatial block cross-validation. Design fixed before any model was fitted (below); the
# script is meant to be run once as written.
#
# ---- Design (fixed in advance) -------------------------------------------------------------------
# Unit: 2 m cells on the shna_foam lidar grid (edges at even metres, EPSG:6345) with >= 75% of their
#   0.33 m map cells in the study area (final_mask_reason == 0): the 77,755 cells of the RANS first
#   look (see Inputs). Cover and terrain per 2 m cell = mean over its study-area map cells.
# Responses: sand (main), live, dead proportion. Primary score on the proportion scale. For sand a
#   quasi-binomial (logit-link) GAM is also fitted and scored on the proportion scale.
# Predictors (all from the 1 m photogrammetric SURFACE model dem_1m.tif / slope_1m.tif, which
#   include vegetation height, except distance and shear):
#   slope      degrees (slope_1m.tif, as complex-scale-stats.R)
#   east,north slope-weighted aspect: sin(slope) sin(aspect), sin(slope) cos(aspect), aspect from
#              terra::terrain(dem_1m, "aspect", 8 neighbours), clockwise from north. Computed at 1 m.
#   expo270    windward exposure to wind from 270 deg (west): sin(slope) cos(aspect - 270) = -east.
#   expo292    exposure to wind from 292.5 deg (WNW): -0.924 east + 0.383 north. 292.5 is the
#              onshore sector named in the RANS notes (DECISIONS.md: largest transport sectors 180,
#              292.5, 315 at 14.4, 14.3, 14.0%; 180 is shore-parallel, 292.5 is the onshore sector
#              with the fine-mesh run). Both exposures are linear in (east, north) after averaging,
#              so in additive models they add nothing beyond east and north; they are used in the
#              slope x exposure interaction model and in correlations. No search over theta.
#   elev       m (dem_1m.tif)
#   tpi        topographic position: elev minus the mean of dem_1m within a 25 m radius circle
#              (terra::focalMat "circle", NA-aware mean), at 1 m.
#   conv       convexity at ~5 m scale: dem_1m smoothed by a Gaussian kernel, sigma 2.5 m, truncated
#              at 7.5 m (focalMat "Gauss", NA-aware); then -(z_xx + z_yy)/2 by central second
#              differences on the 0.987 m grid (1/m; positive on crests and convex shoulders,
#              negative in hollows). Plan/profile curvature not used (undefined on flat ground).
#   dist       distance east of the study area's western edge (m): easting of a map cell minus the
#              easting of the westernmost study-area cell in the same map row (complex-scale-stats.R).
#   A          modelled transport potential, metric A_tp of the RANS first look (TP/TP_flat from
#              bare-equivalent u*, climate weighted). Enters GAMs as A^(1/3) (it spans four orders of
#              magnitude; transport ~ u*^3, so the cube root is roughly an effective u*). Trees use A.
#   Each 1 m layer is resampled bilinear onto the 0.33 m map grid and averaged over the study-area
#   map cells of each 2 m cell (same aggregation as grid2m.R); 2 m aspect angle = atan2(east, north).
# Models (each response): M0 intercept (training mean); M1 slope; M2 M1 + east + north; M3 M2 + elev
#   + tpi + conv; M4 M3 + dist; M5 M4 + A; S1 A alone; S2 A + dist.
# Families for M1-M5, S1, S2:
#   gam      mgcv::bam, s(x, bs = "cr", k = 6) per variable, Gaussian identity, fREML, discrete = TRUE
#   gam_qb   sand only: same with quasibinomial logit link (response clipped to [0, 1])
#   xgb      xgboost 1.x, fixed: max_depth 4, eta 0.05, 300 rounds, subsample 0.7, other settings
#            default (min_child_weight 1, colsample 1), reg:squarederror. No tuning.
#   xgb_add  same, but interaction_constraints put each variable in its own group, so every tree
#            uses one variable: an additive boosted model. xgb minus xgb_add isolates interactions
#            from the difference in flexibility between trees and splines (not for M1, S1).
#   (ranger is not installed on euler, so xgboost is used, as the brief allows.)
# Explicit interaction GAMs (sand, gam family): I1 te(slope, aspect angle; cr x cc, k = 6 x 8),
#   compare with M2; I2 M2 + ti(slope, expo270, k = 5 x 5), compare with M2; I3 M4 + ti(slope, dist,
#   k = 5 x 5), compare with M4.
# Validation: block CV, 100 m square blocks anchored at the map's lower-left corner (as
#   spatial-uncertainty.R), 2 m cell assigned by its centre; blocks shuffled with a fixed seed and
#   dealt round robin to 10 folds; whole blocks held out. Sensitivity: 200 m blocks, 5 folds. Also
#   random 10-fold CV over cells and in-sample fit, to show spatial leakage.
# Scores: held-out R2 = 1 - sum SSE / sum SST, SST about the TRAINING-fold mean (can be negative),
#   pooled over folds; RMSE pooled; Spearman of pooled predictions with observed; per-fold R2
#   (median, min, max, SD). In-sample: SST about the overall mean. Predictions are not clipped.
# Aids (sand): partial effects from the M5 GAM fitted on all cells (M5 holds every variable; the best
#   additive model by block CV is reported in the log); pointwise +-2 SE bands ignore spatial
#   correlation and are far too narrow. Table of mean sand by slope class (< 5, 5-15, >= 15 deg) x 8
#   aspect sectors (centred on N, NE, ...), weighted by study-area map cells, with area.
# Caveat built into the data: slope, aspect, tpi, conv and elev come from a surface model, so shrubs
#   and tall grass add local relief. A shrub is "live" and also creates slope/convexity at its edge,
#   which can manufacture a live-slope or sand-slope relationship that is not landform.
#
# Inputs (run from ~/repos/model-dune on euler):
#   outputs/cover_map/{cover_grouped,final_mask_reason}.tif,
#   outputs/cover_map/complex_scale/{dem_1m,slope_1m}.tif,
#   outputs/cover_map/terrain_models/input_cells_2m.csv = copy of out/cells_2m.csv from the RANS
#     first look of 2026-12-11 (scratchpad rans_look/, made by scripts/grid2m.R on euler, then
#     scripts/cfd_fields.py adding lidar and CFD columns; md5 7a2fd801a9b39403cf2b53e60cb1a223).
#     Columns used: i2, j2 (2 m cell index), n_all, n_kept, frac, dead, live, sand, elev, slope
#     (all re-derived here as a join check), E, N (cell centre), A_tp.
# Outputs (outputs/cover_map/terrain_models/):
#   cells_2m_terrain.csv, join_check.csv, predictor_spearman.csv, cv_scores.csv, cv_folds.csv,
#   interaction_tests.csv, sand_slope_aspect.csv, partial_effects_sand.png, cv_r2_sand.png,
#   cv_r2_live_dead.png, sand_slope_aspect.png, run_info.json, run_log.txt (from the run command)
# Run on euler from ~/repos/model-dune:
#   OMP_NUM_THREADS=1 nohup /opt/R/4.3.2/bin/Rscript code/src/terrain-cover-models.R \
#     > outputs/cover_map/terrain_models/run_log.txt 2>&1 &
suppressPackageStartupMessages({library(terra); library(data.table); library(mgcv); library(xgboost)
  library(ggplot2); library(patchwork); library(jsonlite); library(parallel)})
terraOptions(threads = 1)
out <- "outputs/cover_map/terrain_models"; dir.create(out, showWarnings = FALSE, recursive = TRUE)
SEED <- 20261211
CORES <- as.integer(Sys.getenv("CORES", "6"))
KS <- 6
XGB <- list(max_depth = 4, eta = 0.05, subsample = 0.7, objective = "reg:squarederror", nthread = 1)
NROUNDS <- 300
classes <- c("dead", "live", "sand")
titles  <- c(live = "Live vegetation", dead = "Dead vegetation", sand = "Sand")
theme_set(theme_bw(base_size = 9) + theme(panel.grid.minor = element_blank(), strip.background = element_blank(),
                                          strip.text = element_text(face = "bold", size = 9)))
t_start <- Sys.time()

# ---- terrain layers at 1 m --------------------------------------------------------------------
reason_r <- rast("outputs/cover_map/final_mask_reason.tif"); cg_r <- rast("outputs/cover_map/cover_grouped.tif")
stopifnot(compareGeom(reason_r, cg_r))
cell_m2 <- prod(res(reason_r))
dem1 <- rast("outputs/cover_map/complex_scale/dem_1m.tif"); slope1 <- rast("outputs/cover_map/complex_scale/slope_1m.tif")
L <- res(dem1)[1]
asp1 <- terrain(dem1, v = "aspect", unit = "degrees", neighbors = 8)
east1 <- sin(slope1 * pi / 180) * sin(asp1 * pi / 180)
north1 <- sin(slope1 * pi / 180) * cos(asp1 * pi / 180)
na_mean <- function(r, w) {                       # NA-aware weighted focal mean
  num <- focal(ifel(is.na(r), 0, r), w, fun = "sum", na.rm = TRUE)
  den <- focal(ifel(is.na(r), 0, 1), w, fun = "sum", na.rm = TRUE)
  mask(num / den, r)
}
tpi1 <- dem1 - na_mean(dem1, focalMat(dem1, 25, "circle"))
sm <- na_mean(dem1, focalMat(dem1, c(2.5, 7.5), "Gauss"))
zxx <- focal(sm, matrix(c(0, 0, 0, 1, -2, 1, 0, 0, 0), 3, byrow = TRUE), fun = "sum") / L^2
zyy <- focal(sm, matrix(c(0, 1, 0, 0, -2, 0, 0, 1, 0), 3, byrow = TRUE), fun = "sum") / L^2
conv1 <- -(zxx + zyy) / 2
cat(sprintf("1 m layers: dem cell %.4f m; Gaussian kernel %d x %d cells, circle kernel %d x %d cells\n",
            L, nrow(focalMat(dem1, c(2.5, 7.5), "Gauss")), ncol(focalMat(dem1, c(2.5, 7.5), "Gauss")),
            nrow(focalMat(dem1, 25, "circle")), ncol(focalMat(dem1, 25, "circle"))))

# ---- aggregate onto the 2 m cells (as grid2m.R) ---------------------------------------------------
reason <- values(reason_r)[, 1]; kept <- !is.na(reason) & reason == 0
bil <- function(r) values(resample(r, reason_r, method = "bilinear"))[, 1]
cg <- values(cg_r)
xy <- xyFromCell(reason_r, seq_len(ncell(reason_r)))
rowi <- rowFromCell(reason_r, seq_len(ncell(reason_r)))
dt <- data.table(i2 = floor((xy[, 1] - 561800) / 2), j2 = floor((4728600 - xy[, 2]) / 2), kept,
                 dead = cg[, 1], live = cg[, 2], sand = cg[, 3], elev = bil(dem1), slope = bil(slope1),
                 east = bil(east1), north = bil(north1), tpi = bil(tpi1), conv = bil(conv1), x = xy[, 1], row = rowi)
rm(cg, xy, rowi); invisible(gc())
dt[kept == TRUE, dist := x - min(x), by = row]
agg <- dt[, .(n_all = .N, n_kept = sum(kept),
              dead = mean(dead[kept]), live = mean(live[kept]), sand = mean(sand[kept]),
              elev = mean(elev[kept]), slope = mean(slope[kept]), east = mean(east[kept]), north = mean(north[kept]),
              tpi = mean(tpi[kept]), conv = mean(conv[kept]), dist = mean(dist[kept])), by = .(i2, j2)]
agg <- agg[n_kept > 0]
rm(dt); invisible(gc())

# ---- join with the RANS 2 m table and check -------------------------------------------------------
inp <- fread(file.path(out, "input_cells_2m.csv"))
cat("input table rows:", nrow(inp), "\n")
j <- merge(inp, agg, by = c("i2", "j2"), suffixes = c("", ".new"))
stopifnot(nrow(j) == nrow(inp))
jc <- rbindlist(lapply(c("n_all", "n_kept", "dead", "live", "sand", "elev", "slope"), function(v)
  data.table(column = v, rows = nrow(j), max_abs_diff = max(abs(j[[v]] - j[[paste0(v, ".new")]])))))
jc[, match := max_abs_diff < 1e-6]
jc <- rbind(jc, data.table(column = "frac vs n_kept/n_all", rows = nrow(j), max_abs_diff = max(abs(j$frac - j$n_kept / j$n_all)),
                           match = max(abs(j$frac - j$n_kept / j$n_all)) < 1e-9))
cat("\n== Join check: input table vs re-aggregation ==\n"); print(jc)
fwrite(jc, file.path(out, "join_check.csv"))
stopifnot(all(jc$match), min(j$frac) >= 0.75)
d <- j[, .(i2, j2, E, N, n_kept, frac, dead, live, sand, slope, east, north, elev, tpi, conv, dist, A = A_tp)]
d[, `:=`(expo270 = -east, expo292 = sin(292.5 * pi / 180) * east + cos(292.5 * pi / 180) * north,
         aspect = (atan2(east, north) * 180 / pi) %% 360, A3 = A^(1 / 3))]
na_rows <- d[!complete.cases(d), .N]
cat("cells with any missing predictor (dropped):", na_rows, "\n")
d <- d[complete.cases(d)]
n <- nrow(d)
fwrite(d, file.path(out, "cells_2m_terrain.csv"))

pv <- c("slope", "east", "north", "expo270", "expo292", "elev", "tpi", "conv", "dist", "A")
spm <- cor(as.matrix(d[, c(classes, pv), with = FALSE]), method = "spearman")
cat("\n== Spearman among cover and predictors ==\n"); print(round(spm, 3))
fwrite(data.table(variable = rownames(spm), round(spm, 4)), file.path(out, "predictor_spearman.csv"))

# ---- folds ----------------------------------------------------------------------------------------
e <- ext(reason_r)
block_folds <- function(S, K) {
  b <- paste(floor((d$E - e$xmin) / S), floor((d$N - e$ymin) / S))
  ids <- unique(b); set.seed(SEED + S); ids <- ids[sample.int(length(ids))]
  f <- setNames(rep_len(seq_len(K), length(ids)), ids)
  list(fold = unname(f[b]), n_blocks = length(ids))
}
b100 <- block_folds(100, 10); b200 <- block_folds(200, 5)
set.seed(SEED); rnd <- sample(rep_len(1:10, n))
schemes <- list(block100 = b100$fold, block200 = b200$fold, random10 = rnd, insample = rep(1L, n))
fold_info <- rbindlist(lapply(names(schemes)[1:3], function(s) d[, .(cells = .N), by = .(fold = schemes[[s]])][, scheme := s]))
cat(sprintf("\nblocks: 100 m %d, 200 m %d\n", b100$n_blocks, b200$n_blocks))
print(fold_info[, .(folds = .N, min_cells = min(cells), max_cells = max(cells)), by = scheme])

# ---- model specification --------------------------------------------------------------------------
vars <- list(M1 = "slope", M2 = c("slope", "east", "north"), M3 = c("slope", "east", "north", "elev", "tpi", "conv"),
             M4 = c("slope", "east", "north", "elev", "tpi", "conv", "dist"),
             M5 = c("slope", "east", "north", "elev", "tpi", "conv", "dist", "A"), S1 = "A", S2 = c("A", "dist"))
gvar <- function(v) ifelse(v == "A", "A3", v)
sm_terms <- function(vs) paste(sprintf("s(%s, bs = \"cr\", k = %d)", gvar(vs), KS), collapse = " + ")
inter <- list(I1 = "te(slope, aspect, bs = c(\"cr\", \"cc\"), k = c(6, 8))",
              I2 = paste(sm_terms(vars$M2), "+ ti(slope, expo270, bs = \"cr\", k = c(5, 5))"),
              I3 = paste(sm_terms(vars$M4), "+ ti(slope, dist, bs = \"cr\", k = c(5, 5))"))
tasks <- list()
add <- function(resp, model, family) tasks[[length(tasks) + 1]] <<- list(resp = resp, model = model, family = family)
for (r in classes) {
  add(r, "M0", "mean")
  for (m in names(vars)) {
    add(r, m, "gam"); add(r, m, "xgb")
    if (length(vars[[m]]) > 1) add(r, m, "xgb_add")
    if (r == "sand") add(r, m, "gam_qb")
  }
}
for (m in names(inter)) add("sand", m, "gam")

fit_predict <- function(tk, tr, te) {
  y <- d[[tk$resp]]
  if (tk$family == "mean") return(rep(mean(y[tr]), length(te)))
  if (tk$family %in% c("gam", "gam_qb")) {
    rhs <- if (tk$model %in% names(inter)) inter[[tk$model]] else sm_terms(vars[[tk$model]])
    dd <- d[tr]; dd$y <- y[tr]
    fam <- gaussian()
    if (tk$family == "gam_qb") { dd$y <- pmin(pmax(dd$y, 0), 1); fam <- quasibinomial() }
    kn <- if (grepl("aspect", rhs)) list(aspect = c(0, 360)) else NULL
    f <- bam(as.formula(paste("y ~", rhs)), data = dd, family = fam, method = "fREML", discrete = TRUE, nthreads = 1, knots = kn)
    return(as.numeric(predict(f, newdata = d[te], type = "response")))
  }
  vs <- vars[[tk$model]]
  X <- as.matrix(d[, vs, with = FALSE])
  p <- XGB
  if (tk$family == "xgb_add") p$interaction_constraints <- lapply(seq_along(vs) - 1, function(i) i)
  set.seed(SEED)
  b <- xgb.train(params = p, data = xgb.DMatrix(X[tr, , drop = FALSE], label = y[tr]), nrounds = NROUNDS, verbose = 0)
  predict(b, X[te, , drop = FALSE])
}

jobs <- list()
for (ti in seq_along(tasks)) for (s in names(schemes)) for (k in sort(unique(schemes[[s]])))
  jobs[[length(jobs) + 1]] <- list(task = ti, scheme = s, fold = k)
cat(sprintf("\n%d model configurations, %d fits, %d cores\n", length(tasks), length(jobs), CORES))
t0 <- Sys.time()
RNGkind("L'Ecuyer-CMRG"); set.seed(SEED)
res <- mclapply(jobs, function(jb) {
  f <- schemes[[jb$scheme]]
  if (jb$scheme == "insample") { tr <- seq_len(n); te <- tr } else { tr <- which(f != jb$fold); te <- which(f == jb$fold) }
  pr <- tryCatch(fit_predict(tasks[[jb$task]], tr, te), error = function(err) structure(conditionMessage(err), class = "fail"))
  if (inherits(pr, "fail")) return(list(err = as.character(pr)))
  y <- d[[tasks[[jb$task]]$resp]]
  list(te = te, pred = pr, ybar_tr = mean(y[tr]))
}, mc.cores = CORES, mc.preschedule = FALSE)
RNGkind("Mersenne-Twister")
cat("fitting took", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")
fails <- which(vapply(res, function(x) !is.null(x$err), logical(1)))
if (length(fails)) { cat("FAILED fits:", length(fails), "\n"); for (i in head(fails, 10)) { print(jobs[[i]][c("scheme", "fold")]); print(tasks[[jobs[[i]]$task]]); cat(res[[i]]$err, "\n") } }
stopifnot(!length(fails))

# ---- scores ---------------------------------------------------------------------------------------
fold_rows <- rbindlist(lapply(seq_along(jobs), function(i) {
  jb <- jobs[[i]]; tk <- tasks[[jb$task]]; r <- res[[i]]; y <- d[[tk$resp]][r$te]
  data.table(resp = tk$resp, model = tk$model, family = tk$family, scheme = jb$scheme, fold = jb$fold, cells = length(y),
             sse = sum((y - r$pred)^2), sst_tr = sum((y - r$ybar_tr)^2), r2 = 1 - sum((y - r$pred)^2) / sum((y - r$ybar_tr)^2))
}))
pooled <- rbindlist(lapply(seq_along(tasks), function(ti) rbindlist(lapply(names(schemes), function(s) {
  idx <- which(vapply(jobs, function(jb) jb$task == ti && jb$scheme == s, logical(1)))
  te <- unlist(lapply(res[idx], `[[`, "te")); pr <- unlist(lapply(res[idx], `[[`, "pred"))
  tk <- tasks[[ti]]; y <- d[[tk$resp]][te]
  fr <- fold_rows[resp == tk$resp & model == tk$model & family == tk$family & scheme == s]
  sp <- if (sd(pr) > 0) cor(pr, y, method = "spearman") else NA_real_
  data.table(resp = tk$resp, model = tk$model, family = tk$family, scheme = s,
             r2 = 1 - sum(fr$sse) / sum(fr$sst_tr), rmse = sqrt(sum(fr$sse) / length(y)), spearman = sp,
             fold_r2_median = median(fr$r2), fold_r2_min = min(fr$r2), fold_r2_max = max(fr$r2), fold_r2_sd = if (nrow(fr) > 1) sd(fr$r2) else NA_real_,
             folds = nrow(fr))
}))))
fwrite(fold_rows, file.path(out, "cv_folds.csv")); fwrite(pooled, file.path(out, "cv_scores.csv"))
wide <- dcast(pooled, resp + model + family ~ scheme, value.var = "r2")
wide[, leakage_random_minus_block100 := random10 - block100]
mlev <- c("M0", "M1", "M2", "M3", "M4", "M5", "S1", "S2", "I1", "I2", "I3")
wide[, model := factor(model, mlev)]; setorder(wide, resp, family, model)
cat("\n== R2 by scheme (held-out except insample) ==\n"); print(wide, digits = 3)
cat("\n== Sand, block100, all scores ==\n"); print(pooled[resp == "sand" & scheme == "block100"], digits = 3)

it <- rbindlist(lapply(c("block100", "block200", "random10"), function(s) {
  g <- function(m, fam = "gam") pooled[resp == "sand" & model == m & family == fam & scheme == s]
  rbind(data.table(scheme = s, test = "I1 te(slope, aspect) vs M2 additive", r2_interaction = g("I1")$r2, r2_base = g("M2")$r2),
        data.table(scheme = s, test = "I2 M2 + ti(slope, expo270) vs M2", r2_interaction = g("I2")$r2, r2_base = g("M2")$r2),
        data.table(scheme = s, test = "I3 M4 + ti(slope, dist) vs M4", r2_interaction = g("I3")$r2, r2_base = g("M4")$r2))
}))
it[, gain := r2_interaction - r2_base]
gap <- dcast(pooled[family %in% c("gam", "xgb", "xgb_add") & scheme %in% c("block100", "block200", "random10")],
             resp + model + scheme ~ family, value.var = "r2")
gap[, `:=`(xgb_minus_gam = xgb - gam, xgb_minus_xgb_add = xgb - xgb_add)]
cat("\n== Explicit interaction GAMs (sand) ==\n"); print(it, digits = 3)
cat("\n== Tree minus GAM, and tree minus additive tree ==\n"); print(gap, digits = 3)
fwrite(it, file.path(out, "interaction_tests.csv")); fwrite(gap, file.path(out, "tree_vs_additive_gap.csv"))
best <- pooled[resp == "sand" & family == "gam" & scheme == "block100" & model %in% names(vars)][which.max(r2)]
cat(sprintf("\nbest additive GAM for sand by block100 R2: %s (%.4f)\n", best$model, best$r2))

# ---- sand: slope class x aspect sector -------------------------------------------------------------
sect <- c("N", "NE", "E", "SE", "S", "SW", "W", "NW")
d[, sector := factor(sect[(floor(((aspect + 22.5) %% 360) / 45)) + 1], sect)]
d[, slope_class := cut(slope, c(0, 5, 15, Inf), labels = c("< 5 deg", "5-15 deg", ">= 15 deg"), right = FALSE, include.lowest = TRUE)]
tab <- d[, .(cells_2m = .N, area_m2 = sum(n_kept) * cell_m2, sand = weighted.mean(sand, n_kept),
             live = weighted.mean(live, n_kept), dead = weighted.mean(dead, n_kept)), by = .(slope_class, sector)]
tab[, share_of_area := area_m2 / sum(area_m2)]; setorder(tab, slope_class, sector)
cat("\n== Sand by slope class x facing direction ==\n"); print(tab, digits = 3)
print(dcast(tab, slope_class ~ sector, value.var = "sand"), digits = 2)
fwrite(tab, file.path(out, "sand_slope_aspect.csv"))
p_tab <- ggplot(tab, aes(sector, slope_class, fill = sand)) + geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.2f\n%.1f ha", sand, area_m2 / 1e4), colour = sand > .45), size = 2.4, lineheight = .9) +
  scale_colour_manual(values = c(`TRUE` = "black", `FALSE` = "white"), guide = "none") +
  scale_fill_viridis_c(limits = c(0, 1), name = "Mean sand") +
  labs(x = "Facing direction (2 m cell)", y = "Slope (2 m cell mean)") + theme(panel.grid = element_blank())
ggsave(file.path(out, "sand_slope_aspect.png"), p_tab, width = 6.5, height = 2.6, dpi = 300)

# ---- sand: partial effects from the M5 GAM on all cells -------------------------------------------
fM5 <- bam(as.formula(paste("sand ~", sm_terms(vars$M5))), data = d, method = "fREML", discrete = TRUE, nthreads = CORES)
cat("\nM5 sand GAM, all cells:\n"); print(summary(fM5)$s.table, digits = 3)
lab <- c(slope = "Slope (deg)", east = "Eastness", north = "Northness",
         elev = "Elevation (m)", tpi = "Topographic position (m)", conv = "Convexity, 5 m (1/m)",
         dist = "Distance inland (m)", A3 = "Shear A^(1/3)")
med <- d[, lapply(.SD, median), .SDcols = gvar(vars$M5)]
pe <- rbindlist(lapply(names(lab), function(v) {
  g <- seq(quantile(d[[v]], .01), quantile(d[[v]], .99), length.out = 100)
  nd <- med[rep(1, 100)]; nd[[v]] <- g
  p <- predict(fM5, nd, type = "terms", se.fit = TRUE)
  col <- grep(paste0("s\\(", v, "\\)"), colnames(p$fit))
  data.table(var = lab[[v]], x = g, fit = p$fit[, col], se = p$se.fit[, col])
}))
pe[, var := factor(var, lab)]
rug <- rbindlist(lapply(names(lab), function(v) data.table(var = lab[[v]], x = quantile(d[[v]], seq(.05, .95, .1)))))
rug[, var := factor(var, lab)]
p_pe <- ggplot(pe, aes(x, fit)) + geom_hline(yintercept = 0, colour = "grey70") +
  geom_ribbon(aes(ymin = fit - 2 * se, ymax = fit + 2 * se), fill = "#0072B2", alpha = .25) + geom_line(colour = "#0072B2") +
  geom_rug(data = rug, aes(x = x), inherit.aes = FALSE, sides = "b", length = unit(.04, "npc")) +
  facet_wrap(~var, scales = "free_x", ncol = 4) + scale_x_continuous(n.breaks = 5) +
  labs(x = "Predictor value (1st to 99th percentile; ticks at deciles)", y = "Partial effect on sand proportion",
       caption = paste0("M5 additive GAM fitted to all 2 m cells. Eastness = sin(slope) sin(aspect), northness = sin(slope) cos(aspect);\n",
                       "topographic position = elevation minus mean within 25 m.\nBands: pointwise +-2 SE, which ignore spatial correlation and are far too narrow.")) +
  theme(plot.caption = element_text(size = 7, hjust = 0), panel.spacing.x = unit(1.2, "lines"))
ggsave(file.path(out, "partial_effects_sand.png"), p_pe, width = 7.5, height = 4.2, dpi = 300)

# ---- R2 figures -------------------------------------------------------------------------------------
sl <- c(block100 = "Block CV, 100 m", block200 = "Block CV, 200 m", random10 = "Random 10-fold CV", insample = "In-sample")
fl <- c(gam = "Additive GAM", gam_qb = "GAM, logit link", xgb = "Boosted trees", xgb_add = "Boosted trees, additive", mean = "Intercept")
pr2 <- copy(pooled)[, `:=`(scheme = factor(sl[scheme], sl), family = factor(fl[family], fl), model = factor(model, rev(mlev)))]
r2plot <- function(dd) ggplot(dd, aes(r2, model, colour = family, shape = family)) + geom_vline(xintercept = 0, colour = "grey60") +
  geom_point(size = 1.6, position = position_dodge(width = .6)) + facet_grid(resp ~ scheme) +
  scale_colour_manual(values = setNames(c("#0072B2", "#56B4E9", "#D55E00", "#E69F00", "grey40"), fl), name = NULL) +
  scale_shape_manual(values = setNames(c(16, 1, 17, 2, 15), fl), name = NULL) +
  labs(x = expression(R^2~"(held out; SST about training mean)"), y = NULL) + theme(legend.position = "bottom")
ggsave(file.path(out, "cv_r2_sand.png"), r2plot(pr2[resp == "sand"]), width = 7.5, height = 4, dpi = 300)
ggsave(file.path(out, "cv_r2_live_dead.png"), r2plot(pr2[resp != "sand"]), width = 7.5, height = 5, dpi = 300)

# ---- provenance -------------------------------------------------------------------------------------
sha <- function(dir) tryCatch(system2("git", c("-C", dir, "rev-parse", "HEAD"), stdout = TRUE), error = function(e) NA)
dirty <- function(dir) length(system2("git", c("-C", dir, "status", "--porcelain", "--untracked-files=no"), stdout = TRUE)) > 0
write_json(list(script = "code/src/terrain-cover-models.R", model_dune_commit = sha("."), model_dune_uncommitted = dirty("."),
                script_tracked = length(system2("git", c("ls-files", "code/src/terrain-cover-models.R"), stdout = TRUE)) > 0,
                input_cells = list(path = file.path(out, "input_cells_2m.csv"), md5 = unname(tools::md5sum(file.path(out, "input_cells_2m.csv"))),
                                   rows = nrow(inp), provenance = "RANS first look 2026-12-11, out/cells_2m.csv (grid2m.R + cfd_fields.py)"),
                cells_used = n, cells_dropped_missing = na_rows, seed = SEED, cores = CORES, gam = list(basis = "cr", k = KS, method = "fREML", discrete = TRUE),
                xgb = c(XGB[c("max_depth", "eta", "subsample", "objective")], nrounds = NROUNDS),
                blocks = list(origin = c(e$xmin, e$ymin), b100 = b100$n_blocks, b200 = b200$n_blocks),
                terrain = list(tpi = "elev - NA-aware mean of dem_1m within 25 m circle", conv = "-(zxx+zyy)/2 on dem_1m Gaussian-smoothed sigma 2.5 m (radius 7.5 m)",
                               aspect = "terra terrain aspect, 8 neighbours, on dem_1m", expo292_deg = 292.5),
                best_additive_sand_block100 = best$model, minutes = as.numeric(difftime(Sys.time(), t_start, units = "mins")),
                R = R.version.string, mgcv = as.character(packageVersion("mgcv")), xgboost = as.character(packageVersion("xgboost")),
                terra = as.character(packageVersion("terra")), date = format(Sys.time()), host = Sys.info()[["nodename"]]),
           file.path(out, "run_info.json"), auto_unbox = TRUE, pretty = TRUE, digits = NA)
cat("done\n")
