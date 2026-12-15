# Terrain-only models of mapped cover (sand, live, dead) on 2 m cells of the frozen study-area mask,
# scored on held-out spatial blocks. Rerun of terrain-cover-models.R (12-11) asked for in the 12-13
# review (astra_6_3_review_Dec_2027.md: finding 4, code finding 1, closing note step 6). The old
# script is left as it was. Design fixed before any model was fitted; the script is run once as written.
#
# ---- What changed from terrain-cover-models.R ------------------------------------------------------
# - The 2 m cell table is built here from the cover map, the frozen mask and the terrain rasters.
#   No RANS / CFD table and no wind predictor (A, S1, S2, M5, expo270, expo292, interaction I2 gone).
# - The mask's md5 and kept-cell count are checked; the script stops if either differs.
# - Resultant-magnitude control (review finding 4): rmag = sqrt(east^2 + north^2) of the 2 m cell.
#   east and north are weighted by sin(slope), so after averaging over a cell their length carries
#   steepness and local agreement in direction as well as direction. Ladder M1 -> M1R (adds rmag
#   only) -> M2R (adds east, north): M2R minus M1R is the gain from direction net of magnitude.
# - The 20 m buffer (training cells within 20 m of a held-out block dropped) and the 2020 bare-earth
#   lidar slope and aspect are part of the script (methods of the 12-12 reviewers' cv_check.R and
#   rans_check.py). Paired per-fold gains are reported as R2 and RMSE differences with fold counts.
# - Steep ground table with 100 m block counts and top-three-block shares, photogrammetric and lidar
#   terrain, a block bootstrap of the SW minus E sand contrast, and a matched within-block comparison.
# - Random 10-fold and in-sample scores, the additive-tree family xgb_add and the partial-effects
#   figure are dropped. Boosted trees (xgb) are kept as a secondary line, with a location-only tree.
#
# ---- Design ----------------------------------------------------------------------------------------
# Unit: 2 m cells, edges at even metres (i2 = floor((x - 561800)/2), j2 = floor((4728600 - y)/2),
#   EPSG:6345), with >= 75% of their 0.329 m map cells in the study area (final_mask_reason == 0).
#   Cover and photogrammetric terrain per 2 m cell = mean over its study-area map cells. Cell centre
#   E = 561800 + 2 i2 + 1, N = 4728600 - 2 j2 - 1. Cells with any missing predictor are dropped (count
#   logged). Cell order: sorted by (i2, j2), as the 12-11 table, so the block folds come out the same
#   when the set of blocks is the same.
# Responses: sand (main), live, dead proportions (cover_grouped.tif bands 1-3 = dead, live, sand).
# Photogrammetric predictors (1 m surface model dem_1m.tif / slope_1m.tif, which include vegetation):
#   slope (deg); east = sin(slope) sin(aspect), north = sin(slope) cos(aspect), aspect from
#   terra::terrain(dem_1m, "aspect", 8 neighbours); rmag = sqrt(east^2 + north^2) after averaging;
#   elev; tpi = elev minus NA-aware mean within a 25 m circle; conv = -(zxx + zyy)/2 of dem_1m smoothed
#   by a Gaussian (sigma 2.5 m, radius 7.5 m); dist = eastward distance from the retained edge (easting
#   minus the westernmost kept easting in the same map row). All as terrain-cover-models.R.
# Lidar predictors: 2020-06-08 NCMP bare-earth ground on the same 2 m grid (shna_foam terrain.py:
#   mean of class-2 returns per 2 m cell, gaps filled, Gaussian sigma 0.7 cell), exported to
#   lidar_ground_2m_2020.asc. slope_l, aspect_l by terra::terrain with 4 neighbours (central
#   differences over 4 m, the same as numpy.gradient in the reviewers' rans_check.py); east_l,
#   north_l, rmag_l as above; read at the 2 m cell itself (no averaging over map cells).
# Models (each response), GAM family = mgcv::bam, s(x, bs = "cr", k = 6) per variable, Gaussian
#   identity, fREML, discrete = TRUE:
#   M0 intercept (training mean); M1 slope; M1R slope + rmag; M2 slope + east + north;
#   M2R slope + rmag + east + north; M3 M2 + elev + tpi + conv; M4 M3 + dist;
#   M4na M4 without east, north (aspect gain within the full ladder).
#   L1, L1R, L2, L2R: M1, M1R, M2, M2R with lidar slope and aspect.
#   Sand only: gam_qb (quasibinomial logit link) for M1, M2; I1 te(slope, aspect; cr x cc, 6 x 8)
#   compared with M2; I3 M4 + ti(slope, dist, 5 x 5) compared with M4.
#   Secondary: xgb (xgboost 1.x; max_depth 4, eta 0.05, 300 rounds, subsample 0.7, untuned) for
#   M1, M2, M3, M4, and LOC (easting and northing only, the reviewers' location-lookup check).
# Validation: 100 m square blocks anchored at the map's lower-left corner, cell by its centre, blocks
#   shuffled with seed SEED + 100 and dealt round robin to 10 folds; 200 m blocks, seed SEED + 200,
#   5 folds (as 12-11). Each also with a 20 m buffer: training cells whose centre is within 20 m of any
#   held-out block square are dropped (test cells unchanged).
# Scores: held-out R2 = 1 - sum SSE / sum SST, SST about each fold's TRAINING mean, pooled over folds;
#   RMSE pooled. Paired gain of model A over B on the same folds: R2 gain = sum(SSE_B - SSE_A) / sum
#   SST; RMSE reduction = RMSE_B - RMSE_A (pooled); per fold the same two quantities; number of folds
#   with a positive gain; range of the pooled R2 gain when each fold is left out in turn (no refit).
# Steep ground: slope >= 15 deg (2 m cell mean), 8 aspect sectors centred on N, NE, ...; area,
#   area-weighted mean sand/live/dead, number of 100 m blocks occupied, share of the class's area in
#   its three largest blocks, blocks needed for half the area. Domains: model cells (>= 75% kept) and
#   all 2 m cells with any kept map cell (areas add to the study area). Photogrammetric and lidar
#   terrain. SW minus E sand with a 100 m block bootstrap (1000 resamples, seed SEED). Matched
#   comparison: within each 100 m block x slope band (15-20, 20-25, >= 25 deg) holding both SW and E
#   model cells, SW minus E sand, averaged with weights = harmonic mean of the two areas.
#
# Inputs (run from ~/repos/model-dune on euler):
#   outputs/cover_map/{cover_grouped,final_mask_reason}.tif, outputs/cover_map/complex_scale/
#   {dem_1m,slope_1m}.tif, outputs/terrain_models_v2/input/lidar_ground_2m_2020.asc.
#   Optional, for comparison only (does not feed the models): outputs/cover_map/terrain_models/
#   cells_2m_terrain.csv (the 12-11 table).
# Outputs (outputs/terrain_models_v2/): cells_2m.csv, table_vs_1211.csv, predictor_spearman.csv,
#   cv_folds.csv, cv_scores.csv, paired_gains.csv, paired_gains_by_fold.csv, interaction_tests.csv,
#   steep_aspect.csv, slope_aspect_table.csv, sw_minus_e.csv, sw_e_matched.csv, cv_r2.png,
#   sand_slope_aspect.png, paired_gains_sand.png, run_info.json, run_log.txt (from the run command).
# Run on euler from ~/repos/model-dune:
#   CORES=6 OMP_NUM_THREADS=1 setsid nohup nice -n 10 /opt/R/4.3.2/bin/Rscript \
#     code/src/terrain-cover-models-v2.R > outputs/terrain_models_v2/run_log.txt 2>&1 < /dev/null &
suppressPackageStartupMessages({library(terra); library(data.table); library(mgcv); library(xgboost)
  library(ggplot2); library(patchwork); library(jsonlite); library(parallel)})
terraOptions(threads = 1); setDTthreads(1)
stopifnot(packageVersion("xgboost") < "2.0.0")
QUICK <- Sys.getenv("QUICK") == "1"           # smoke test: sand, GAMs only, separate folder
REUSE <- Sys.getenv("REUSE_FITS") == "1"      # skip fitting and read cv_folds.csv from an earlier run of this script
out <- if (QUICK) "outputs/terrain_models_v2/quick" else "outputs/terrain_models_v2"; dir.create(out, showWarnings = FALSE, recursive = TRUE)
SEED <- 20261211                     # same as 12-11, so the block folds can be compared
CORES <- as.integer(Sys.getenv("CORES", "6"))
MASK_MD5 <- "0fa235f71b613552ccd4f53e577ab477"; KEPT_CELLS <- 2909062L; KEPT_M2 <- 314949
LIDAR <- file.path("outputs/terrain_models_v2", "input", "lidar_ground_2m_2020.asc"); LIDAR_MD5 <- "09fff4a93c079f0375bd04ee8da210a2"
KS <- 6; BUF <- 20; NBOOT <- 1000
XGB <- list(max_depth = 4, eta = 0.05, subsample = 0.7, objective = "reg:squarederror", nthread = 1)
NROUNDS <- 300
classes <- c("sand", "live", "dead")
sect <- c("N", "NE", "E", "SE", "S", "SW", "W", "NW")
theme_set(theme_bw(base_size = 9) + theme(panel.grid.minor = element_blank(), strip.background = element_blank(),
                                          strip.text = element_text(face = "bold", size = 9)))
t_start <- Sys.time()
cat("terrain-cover-models-v2.R started", format(t_start), "on", Sys.info()[["nodename"]], "\n")

# ---- inputs and checks ------------------------------------------------------------------------------
f_mask <- "outputs/cover_map/final_mask_reason.tif"; f_cover <- "outputs/cover_map/cover_grouped.tif"
f_dem <- "outputs/cover_map/complex_scale/dem_1m.tif"; f_slope <- "outputs/cover_map/complex_scale/slope_1m.tif"
md5s <- tools::md5sum(c(f_mask, f_cover, f_dem, f_slope, LIDAR))
print(md5s)
if (unname(md5s[f_mask]) != MASK_MD5) stop("mask md5 differs from the frozen mask")
if (unname(md5s[LIDAR]) != LIDAR_MD5) stop("lidar ground grid md5 differs")
reason_r <- rast(f_mask); cg_r <- rast(f_cover)
stopifnot(compareGeom(reason_r, cg_r), nlyr(cg_r) == 3)
cell_m2 <- prod(res(reason_r)); e <- ext(reason_r)
reason <- values(reason_r)[, 1]; kept <- !is.na(reason) & reason == 0
cat(sprintf("kept map cells %d, %.1f m2\n", sum(kept), sum(kept) * cell_m2))
if (sum(kept) != KEPT_CELLS || abs(sum(kept) * cell_m2 - KEPT_M2) > 1) stop("kept area differs from the frozen mask")

# ---- photogrammetric terrain at 1 m (as terrain-cover-models.R) -------------------------------------
dem1 <- rast(f_dem); slope1 <- rast(f_slope); L <- res(dem1)[1]
asp1 <- terrain(dem1, v = "aspect", unit = "degrees", neighbors = 8)
east1 <- sin(slope1 * pi / 180) * sin(asp1 * pi / 180)
north1 <- sin(slope1 * pi / 180) * cos(asp1 * pi / 180)
na_mean <- function(r, w) {
  num <- focal(ifel(is.na(r), 0, r), w, fun = "sum", na.rm = TRUE)
  den <- focal(ifel(is.na(r), 0, 1), w, fun = "sum", na.rm = TRUE)
  mask(num / den, r)
}
tpi1 <- dem1 - na_mean(dem1, focalMat(dem1, 25, "circle"))
sm <- na_mean(dem1, focalMat(dem1, c(2.5, 7.5), "Gauss"))
zxx <- focal(sm, matrix(c(0, 0, 0, 1, -2, 1, 0, 0, 0), 3, byrow = TRUE), fun = "sum") / L^2
zyy <- focal(sm, matrix(c(0, 1, 0, 0, -2, 0, 0, 1, 0), 3, byrow = TRUE), fun = "sum") / L^2
conv1 <- -(zxx + zyy) / 2

# ---- aggregate onto 2 m cells -------------------------------------------------------------------------
bil <- function(r) values(resample(r, reason_r, method = "bilinear"))[, 1]
cg <- values(cg_r); xy <- xyFromCell(reason_r, seq_len(ncell(reason_r))); rowi <- rowFromCell(reason_r, seq_len(ncell(reason_r)))
dt <- data.table(i2 = floor((xy[, 1] - 561800) / 2), j2 = floor((4728600 - xy[, 2]) / 2), kept,
                 dead = cg[, 1], live = cg[, 2], sand = cg[, 3], elev = bil(dem1), slope = bil(slope1),
                 east = bil(east1), north = bil(north1), tpi = bil(tpi1), conv = bil(conv1), x = xy[, 1], row = rowi)
rm(cg, xy, rowi); invisible(gc())
stopifnot(!anyNA(dt[kept == TRUE, .(dead, live, sand)]))
dt[kept == TRUE, dist := x - min(x), by = row]
agg <- dt[, .(n_all = .N, n_kept = sum(kept),
              dead = mean(dead[kept]), live = mean(live[kept]), sand = mean(sand[kept]),
              elev = mean(elev[kept]), slope = mean(slope[kept]), east = mean(east[kept]), north = mean(north[kept]),
              tpi = mean(tpi[kept]), conv = mean(conv[kept]), dist = mean(dist[kept])), by = .(i2, j2)]
rm(dt); invisible(gc())
agg <- agg[n_kept > 0]; setorder(agg, i2, j2)
stopifnot(sum(agg$n_kept) == KEPT_CELLS, !anyDuplicated(agg[, .(i2, j2)]))
agg[, `:=`(frac = n_kept / n_all, E = 561800 + 2 * i2 + 1, N = 4728600 - 2 * j2 - 1)]
agg[, `:=`(rmag = sqrt(east^2 + north^2), aspect = (atan2(east, north) * 180 / pi) %% 360)]

# ---- lidar bare-earth slope and aspect at 2 m ----------------------------------------------------------
lg <- rast(LIDAR); crs(lg) <- crs(reason_r)
stopifnot(all(res(lg) == 2), (xmin(lg) - 561800) %% 2 == 0, (ymax(lg) - 4728600) %% 2 == 0)
slope_lr <- terrain(lg, v = "slope", unit = "degrees", neighbors = 4)
asp_lr <- terrain(lg, v = "aspect", unit = "degrees", neighbors = 4)
lc <- cellFromXY(lg, as.matrix(agg[, .(E, N)]))
stopifnot(!anyNA(lc), max(abs(xyFromCell(lg, lc) - as.matrix(agg[, .(E, N)]))) < 1e-6)
agg[, slope_l := values(slope_lr)[lc, 1]]
al <- values(asp_lr)[lc, 1]; al[is.na(al) & !is.na(agg$slope_l)] <- 0     # flat cells: direction irrelevant, weight sin(0) = 0
agg[, `:=`(east_l = sin(slope_l * pi / 180) * sin(al * pi / 180), north_l = sin(slope_l * pi / 180) * cos(al * pi / 180))]
agg[, `:=`(rmag_l = sqrt(east_l^2 + north_l^2), aspect_l = (atan2(east_l, north_l) * 180 / pi) %% 360)]
rm(lg, slope_lr, asp_lr, al); invisible(gc())

# ---- model cells -----------------------------------------------------------------------------------------
pv <- c("slope", "rmag", "east", "north", "elev", "tpi", "conv", "dist", "slope_l", "rmag_l", "east_l", "north_l")
elig <- agg[frac >= 0.75]
cat(sprintf("2 m cells with any kept map cell: %d (%.1f m2); >= 75%% kept: %d (%.1f m2)\n",
            nrow(agg), sum(agg$n_kept) * cell_m2, nrow(elig), sum(elig$n_kept) * cell_m2))
na_rows <- elig[!complete.cases(elig[, c(classes, pv), with = FALSE]), .N]
cat("eligible cells with a missing predictor (dropped):", na_rows, "\n")
d <- elig[complete.cases(elig[, c(classes, pv), with = FALSE])]
n <- nrow(d)
cat(sprintf("model cells: %d, kept ground %.1f m2\n", n, sum(d$n_kept) * cell_m2))
fwrite(d, file.path(out, "cells_2m.csv"))
cat(sprintf("drone vs lidar terrain on model cells: r(slope) %.3f, r(east) %.3f, r(north) %.3f, r(rmag) %.3f\n",
            cor(d$slope, d$slope_l), cor(d$east, d$east_l), cor(d$north, d$north_l), cor(d$rmag, d$rmag_l)))

# Comparison with the 12-11 table (not an input to anything below)
old_f <- "outputs/cover_map/terrain_models/cells_2m_terrain.csv"
if (file.exists(old_f)) {
  old <- fread(old_f)
  jo <- merge(old, d, by = c("i2", "j2"), suffixes = c(".old", ""))
  cmp <- data.table(item = c("cells 12-11", "cells now", "in both", "only 12-11", "only now"),
                    value = c(nrow(old), n, nrow(jo), nrow(old[!d, on = c("i2", "j2")]), nrow(d[!old, on = c("i2", "j2")])))
  for (v in c("sand", "live", "dead", "slope", "east", "north", "elev", "tpi", "conv", "dist"))
    cmp <- rbind(cmp, data.table(item = c(paste("max abs diff, shared cells:", v), paste("shared cells differing by > 1e-6:", v)),
                                 value = c(max(abs(jo[[v]] - jo[[paste0(v, ".old")]])), sum(abs(jo[[v]] - jo[[paste0(v, ".old")]]) > 1e-6))))
  cat("\n== New table vs 12-11 table ==\n"); print(cmp, digits = 4)
  fwrite(cmp, file.path(out, "table_vs_1211.csv"))
} else cat("12-11 table not found; no comparison\n")

spm <- cor(as.matrix(d[, c(classes, pv), with = FALSE]), method = "spearman")
cat("\n== Spearman among cover and predictors ==\n"); print(round(spm, 3))
fwrite(data.table(variable = rownames(spm), round(spm, 4)), file.path(out, "predictor_spearman.csv"))

# ---- folds, with and without the 20 m buffer ---------------------------------------------------------------
block_folds <- function(S, K) {
  bx <- floor((d$E - e$xmin) / S); by <- floor((d$N - e$ymin) / S); b <- paste(bx, by)
  ids <- unique(b); set.seed(SEED + S); ids <- ids[sample.int(length(ids))]
  f <- setNames(rep_len(seq_len(K), length(ids)), ids)
  list(fold = unname(f[b]), bx = bx, by = by, id = b, n_blocks = length(ids), S = S, K = K)
}
near_block <- function(bf, k, B) {           # cells within B m of any held-out block square (reviewers' method)
  tb <- unique(data.table(bx = bf$bx, by = bf$by)[bf$fold == k])
  x <- d$E - e$xmin; y <- d$N - e$ymin; near <- rep(FALSE, n)
  for (i in seq_len(nrow(tb))) {
    x0 <- tb$bx[i] * bf$S; y0 <- tb$by[i] * bf$S
    dx <- pmax(x0 - x, 0, x - (x0 + bf$S)); dy <- pmax(y0 - y, 0, y - (y0 + bf$S))
    near <- near | (sqrt(dx^2 + dy^2) < B)
  }
  near
}
b100 <- block_folds(100, 10); b200 <- block_folds(200, 5)
d[, `:=`(block100 = b100$id, block200 = b200$id)]
schemes <- list(b100 = list(bf = b100, B = 0), b200 = list(bf = b200, B = 0),
                b100_buf20 = list(bf = b100, B = BUF), b200_buf20 = list(bf = b200, B = BUF))
splits <- list()
for (s in names(schemes)) for (k in seq_len(schemes[[s]]$bf$K)) {
  bf <- schemes[[s]]$bf; te <- which(bf$fold == k)
  drop <- if (schemes[[s]]$B > 0) near_block(bf, k, schemes[[s]]$B) else rep(FALSE, n)
  splits[[paste(s, k)]] <- list(scheme = s, fold = k, te = te, tr = which(bf$fold != k & !drop))
}
fold_info <- rbindlist(lapply(splits, function(z) data.table(scheme = z$scheme, fold = z$fold, n_test = length(z$te), n_train = length(z$tr))))
cat(sprintf("\nblocks: 100 m %d, 200 m %d\n", b100$n_blocks, b200$n_blocks))
print(fold_info[, .(folds = .N, test_min = min(n_test), test_max = max(n_test), train_min = min(n_train), train_max = max(n_train)), by = scheme])
fwrite(fold_info, file.path(out, "fold_sizes.csv"))

# ---- models ------------------------------------------------------------------------------------------------
vars <- list(M1 = "slope", M1R = c("slope", "rmag"), M2 = c("slope", "east", "north"), M2R = c("slope", "rmag", "east", "north"),
             M3 = c("slope", "east", "north", "elev", "tpi", "conv"), M4 = c("slope", "east", "north", "elev", "tpi", "conv", "dist"),
             M4na = c("slope", "elev", "tpi", "conv", "dist"),
             L1 = "slope_l", L1R = c("slope_l", "rmag_l"), L2 = c("slope_l", "east_l", "north_l"), L2R = c("slope_l", "rmag_l", "east_l", "north_l"),
             LOC = c("E", "N"))
sm_terms <- function(vs) paste(sprintf("s(%s, bs = \"cr\", k = %d)", vs, KS), collapse = " + ")
inter <- list(I1 = "te(slope, aspect, bs = c(\"cr\", \"cc\"), k = c(6, 8))",
              I3 = paste(sm_terms(vars$M4), "+ ti(slope, dist, bs = \"cr\", k = c(5, 5))"))
tasks <- list()
add <- function(resp, model, family) tasks[[length(tasks) + 1]] <<- list(resp = resp, model = model, family = family)
for (r in classes) {
  add(r, "M0", "mean")
  for (m in c("M1", "M1R", "M2", "M2R", "M3", "M4", "M4na", "L1", "L1R", "L2", "L2R")) add(r, m, "gam")
  for (m in c("M1", "M2", "M3", "M4", "LOC")) add(r, m, "xgb")
}
for (m in c("M1", "M2")) add("sand", m, "gam_qb")
for (m in names(inter)) add("sand", m, "gam")
if (QUICK) tasks <- Filter(function(tk) tk$resp == "sand" && tk$family %in% c("mean", "gam"), tasks)

fit_predict <- function(tk, tr, te) {
  y <- d[[tk$resp]]
  if (tk$family == "mean") return(rep(mean(y[tr]), length(te)))
  if (tk$family %in% c("gam", "gam_qb")) {
    rhs <- if (tk$model %in% names(inter)) inter[[tk$model]] else sm_terms(vars[[tk$model]])
    dd <- d[tr]; dd$y <- y[tr]; fam <- gaussian()
    if (tk$family == "gam_qb") { dd$y <- pmin(pmax(dd$y, 0), 1); fam <- quasibinomial() }
    kn <- if (grepl("aspect", rhs)) list(aspect = c(0, 360)) else NULL
    f <- bam(as.formula(paste("y ~", rhs)), data = dd, family = fam, method = "fREML", discrete = TRUE, nthreads = 1, knots = kn)
    return(as.numeric(predict(f, newdata = d[te], type = "response")))
  }
  vs <- vars[[tk$model]]; X <- as.matrix(d[, vs, with = FALSE])
  set.seed(SEED)
  b <- xgb.train(params = XGB, data = xgb.DMatrix(X[tr, , drop = FALSE], label = y[tr]), nrounds = NROUNDS, verbose = 0)
  predict(b, X[te, , drop = FALSE])
}
jobs <- list()
for (ti in seq_along(tasks)) for (sp in names(splits)) jobs[[length(jobs) + 1]] <- list(task = ti, split = sp)
cat(sprintf("\n%d model configurations x %d splits = %d fits on %d cores\n", length(tasks), length(splits), length(jobs), CORES))
if (REUSE) {
  folds <- fread(file.path(out, "cv_folds.csv"))
  cat("REUSE_FITS=1: read", nrow(folds), "fold rows from cv_folds.csv\n")
  stopifnot(nrow(folds) == length(jobs))
} else {
t0 <- Sys.time()
RNGkind("L'Ecuyer-CMRG"); set.seed(SEED)
res <- mclapply(jobs, function(jb) {
  z <- splits[[jb$split]]; tk <- tasks[[jb$task]]
  pr <- tryCatch(fit_predict(tk, z$tr, z$te), error = function(err) structure(conditionMessage(err), class = "fail"))
  if (inherits(pr, "fail")) return(list(err = as.character(pr)))
  y <- d[[tk$resp]]; yt <- y[z$te]
  list(sse = sum((yt - pr)^2), sst_tr = sum((yt - mean(y[z$tr]))^2), n_te = length(z$te), n_tr = length(z$tr),
       sp = if (sd(pr) > 0) cor(pr, yt, method = "spearman") else NA_real_)
}, mc.cores = CORES, mc.preschedule = FALSE)
RNGkind("Mersenne-Twister")
cat("fitting took", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")
fails <- which(vapply(res, function(x) !is.null(x$err), logical(1)))
if (length(fails)) { cat("FAILED fits:", length(fails), "\n"); for (i in head(fails, 10)) { print(jobs[[i]]); print(tasks[[jobs[[i]]$task]]); cat(res[[i]]$err, "\n") } }
stopifnot(!length(fails))

# ---- scores ----------------------------------------------------------------------------------------------
folds <- rbindlist(lapply(seq_along(jobs), function(i) {
  jb <- jobs[[i]]; tk <- tasks[[jb$task]]; z <- splits[[jb$split]]; r <- res[[i]]
  data.table(resp = tk$resp, model = tk$model, family = tk$family, scheme = z$scheme, fold = z$fold, n_test = r$n_te, n_train = r$n_tr,
             sse = r$sse, sst_tr = r$sst_tr, r2 = 1 - r$sse / r$sst_tr, rmse = sqrt(r$sse / r$n_te), spearman = r$sp)
}))
}
fwrite(folds, file.path(out, "cv_folds.csv"))
pooled <- folds[, .(r2 = 1 - sum(sse) / sum(sst_tr), rmse = sqrt(sum(sse) / sum(n_test)),
                    fold_r2_median = median(r2), fold_r2_min = min(r2), fold_r2_max = max(r2), folds = .N),
                by = .(resp, model, family, scheme)]
fwrite(pooled, file.path(out, "cv_scores.csv"))
mlev <- c("M0", "M1", "M1R", "M2", "M2R", "M3", "M4", "M4na", "L1", "L1R", "L2", "L2R", "LOC", "I1", "I3")
rfit <- intersect(classes, unique(folds$resp))
for (r in rfit) {
  w <- dcast(pooled[resp == r], model + family ~ scheme, value.var = c("r2", "rmse"))
  w[, model := factor(model, mlev)]; setorder(w, family, model)
  cat(sprintf("\n== %s: held-out R2 and RMSE ==\n", r)); print(w[], digits = 3)
}

# ---- paired gains -----------------------------------------------------------------------------------------
pairs <- data.table(a = c("M2", "M1R", "M2R", "M2", "M4", "L2", "L1R", "L2R", "L2"),
                    b = c("M1", "M1", "M1R", "M1R", "M4na", "L1", "L1", "L1R", "L1R"),
                    what = c("aspect (east, north) over slope", "resultant magnitude over slope", "direction net of magnitude (M2R over M1R)",
                             "aspect over slope + magnitude (M2 over M1R)", "aspect within full ladder (M4 over M4 without aspect)",
                             "lidar: aspect over slope", "lidar: magnitude over slope", "lidar: direction net of magnitude",
                             "lidar: aspect over slope + magnitude"))
pg_fold <- rbindlist(lapply(seq_len(nrow(pairs)), function(i) rbindlist(lapply(rfit, function(r) rbindlist(lapply(names(schemes), function(s) {
  A <- folds[resp == r & model == pairs$a[i] & family == "gam" & scheme == s][order(fold)]
  B <- folds[resp == r & model == pairs$b[i] & family == "gam" & scheme == s][order(fold)]
  stopifnot(nrow(A) == nrow(B), all(A$fold == B$fold), all(A$sst_tr == B$sst_tr))
  data.table(resp = r, scheme = s, model = pairs$a[i], base = pairs$b[i], what = pairs$what[i], fold = A$fold,
             r2_gain = (B$sse - A$sse) / A$sst_tr, rmse_reduction = B$rmse - A$rmse, sse_a = A$sse, sse_b = B$sse, sst = A$sst_tr, n = A$n_test)
}))))))
pg <- pg_fold[, {
  g <- sum(sse_b - sse_a) / sum(sst)
  loo <- vapply(seq_len(.N), function(k) sum((sse_b - sse_a)[-k]) / sum(sst[-k]), numeric(1))
  .(r2_base = 1 - sum(sse_b) / sum(sst), r2_model = 1 - sum(sse_a) / sum(sst), r2_gain = g,
    rmse_base = sqrt(sum(sse_b) / sum(n)), rmse_model = sqrt(sum(sse_a) / sum(n)),
    rmse_reduction = sqrt(sum(sse_b) / sum(n)) - sqrt(sum(sse_a) / sum(n)),
    folds_r2_gain_pos = sum(r2_gain > 0), folds_rmse_red_pos = sum(rmse_reduction > 0), folds = .N,
    gain_drop1_min = min(loo), gain_drop1_max = max(loo), share_top_fold = max(sse_b - sse_a) / sum(sse_b - sse_a))
}, by = .(resp, scheme, model, base, what)]
fwrite(pg_fold, file.path(out, "paired_gains_by_fold.csv")); fwrite(pg, file.path(out, "paired_gains.csv"))
cat("\n== Paired gains (GAM), sand ==\n"); print(pg[resp == "sand", !"what"], digits = 3)
cat("\n== Paired gains (GAM), live and dead ==\n"); print(pg[resp != "sand", !"what"], digits = 3)
cat("\nPer-fold R2 gains, sand:\n")
for (i in seq_len(nrow(pairs))) for (s in names(schemes)) {
  x <- pg_fold[resp == "sand" & model == pairs$a[i] & base == pairs$b[i] & scheme == s]
  cat(sprintf("  %-4s over %-4s %-11s %s\n", pairs$a[i], pairs$b[i], s, paste(sprintf("%+.3f", x$r2_gain), collapse = " ")))
}

it <- rbindlist(lapply(names(schemes), function(s) {
  g <- function(m) pooled[resp == "sand" & model == m & family == "gam" & scheme == s]
  rbind(data.table(scheme = s, test = "I1 te(slope, aspect) vs M2 additive", r2_interaction = g("I1")$r2, r2_base = g("M2")$r2),
        data.table(scheme = s, test = "I3 M4 + ti(slope, dist) vs M4", r2_interaction = g("I3")$r2, r2_base = g("M4")$r2))
}))
it[, gain := r2_interaction - r2_base]
cat("\n== Interaction GAMs (sand) ==\n"); print(it[], digits = 3)
fwrite(it, file.path(out, "interaction_tests.csv"))
tg <- dcast(pooled[family %in% c("gam", "xgb") & model %in% c("M1", "M2", "M3", "M4")], resp + model + scheme ~ family, value.var = "r2")
if ("xgb" %in% names(tg)) {
  tg[, xgb_minus_gam := xgb - gam]
  cat("\n== Boosted trees minus GAM (secondary) ==\n"); print(tg[], digits = 3)
  cat("\nLocation-only trees (E, N):\n"); print(pooled[model == "LOC", .(resp, scheme, r2, rmse)], digits = 3)
}

# ---- steep ground and the slope x aspect table -------------------------------------------------------------
agg[, `:=`(block100 = paste(floor((E - e$xmin) / 100), floor((N - e$ymin) / 100)), in_model = FALSE)]
agg[d, in_model := TRUE, on = c("i2", "j2")]
sector_of <- function(a) factor(sect[floor(((a + 22.5) %% 360) / 45) + 1], sect)
scl <- function(s) cut(s, c(0, 5, 15, Inf), labels = c("< 5 deg", "5-15 deg", ">= 15 deg"), right = FALSE, include.lowest = TRUE)
terr <- list(photogrammetric = c(slope = "slope", aspect = "aspect"), lidar = c(slope = "slope_l", aspect = "aspect_l"))
doms <- list(model_cells = quote(in_model == TRUE), all_kept = quote(n_kept > 0))
mk <- function(src, dom) {
  x <- agg[eval(doms[[dom]])]
  x <- x[!is.na(x[[terr[[src]]["slope"]]]) & !is.na(x[[terr[[src]]["aspect"]]])]
  x[, `:=`(sector = sector_of(get(terr[[src]]["aspect"])), slope_class = scl(get(terr[[src]]["slope"])), sl = get(terr[[src]]["slope"]))]
  x[, `:=`(source = src, domain = dom)]
  x
}
cls_tab <- rbindlist(lapply(names(terr), function(src) rbindlist(lapply(names(doms), function(dom) {
  x <- mk(src, dom)
  x[, .(cells_2m = .N, area_ha = sum(n_kept) * cell_m2 / 1e4, sand = weighted.mean(sand, n_kept),
        live = weighted.mean(live, n_kept), dead = weighted.mean(dead, n_kept)), by = .(source, domain, slope_class, sector)]
}))))
setorder(cls_tab, source, domain, slope_class, sector)
fwrite(cls_tab, file.path(out, "slope_aspect_table.csv"))
steep <- rbindlist(lapply(names(terr), function(src) rbindlist(lapply(names(doms), function(dom) {
  x <- mk(src, dom)[slope_class == ">= 15 deg"]
  x[, {
    ba <- sort(tapply(n_kept, block100, sum), decreasing = TRUE)
    .(cells_2m = .N, area_ha = sum(n_kept) * cell_m2 / 1e4, sand = weighted.mean(sand, n_kept), live = weighted.mean(live, n_kept),
      dead = weighted.mean(dead, n_kept), blocks_100m = length(ba), top3_share = sum(head(ba, 3)) / sum(ba),
      blocks_for_half = which(cumsum(ba) / sum(ba) >= 0.5)[1])
  }, by = .(source, domain, sector)]
}))))
setorder(steep, source, domain, sector)
cat("\n== Steep ground (>= 15 deg) by facing direction ==\n"); print(steep[], digits = 3)
fwrite(steep, file.path(out, "steep_aspect.csv"))

# SW minus E with a 100 m block bootstrap
set.seed(SEED)
swe <- rbindlist(lapply(names(terr), function(src) rbindlist(lapply(names(doms), function(dom) {
  x <- mk(src, dom)[slope_class == ">= 15 deg" & sector %in% c("SW", "E")]
  bs <- x[, .(w = sum(n_kept), ws = sum(n_kept * sand)), by = .(block100, sector)]
  ub <- unique(x$block100)
  est <- function(bb) {
    m <- bs[data.table(block100 = bb), on = "block100", allow.cartesian = TRUE, nomatch = 0][, .(s = sum(ws) / sum(w)), by = sector]
    m[sector == "SW", s] - m[sector == "E", s]
  }
  boot <- replicate(NBOOT, { v <- est(sample(ub, replace = TRUE)); if (length(v)) v else NA_real_ })
  data.table(source = src, domain = dom, sand_sw = x[sector == "SW", weighted.mean(sand, n_kept)], sand_e = x[sector == "E", weighted.mean(sand, n_kept)],
             sw_minus_e = est(ub), boot_lo = quantile(boot, .025, na.rm = TRUE), boot_hi = quantile(boot, .975, na.rm = TRUE),
             boot_na = sum(is.na(boot)), blocks_any = length(ub))
}))))
cat("\n== Steep SW minus steep E sand, 100 m block bootstrap 95% ==\n"); print(swe, digits = 3)
fwrite(swe, file.path(out, "sw_minus_e.csv"))

# matched within block and slope band (model cells)
mt <- rbindlist(lapply(names(terr), function(src) {
  x <- mk(src, "model_cells")[slope_class == ">= 15 deg" & sector %in% c("SW", "E")]
  x[, band := cut(sl, c(15, 20, 25, Inf), right = FALSE, labels = c("15-20", "20-25", ">= 25"))]
  s <- x[, .(a = sum(n_kept), sand = weighted.mean(sand, n_kept)), by = .(block100, band, sector)]
  w <- dcast(s, block100 + band ~ sector, value.var = c("a", "sand"))[!is.na(a_SW) & !is.na(a_E)]
  w[, `:=`(diff = sand_SW - sand_E, wt = 2 / (1 / a_SW + 1 / a_E))]
  w[, source := src]
  w
}))
mts <- mt[, .(strata = .N, blocks = uniqueN(block100), matched_sw_ha = sum(a_SW) * cell_m2 / 1e4, matched_e_ha = sum(a_E) * cell_m2 / 1e4,
              weighted_mean_diff = weighted.mean(diff, wt), median_diff = median(diff), strata_sw_higher = sum(diff > 0)), by = source]
cat("\n== Matched SW minus E within 100 m block x slope band (model cells) ==\n"); print(mts, digits = 3)
fwrite(mt, file.path(out, "sw_e_matched.csv")); fwrite(mts, file.path(out, "sw_e_matched_summary.csv"))

# ---- figures ------------------------------------------------------------------------------------------------
sl <- c(b100 = "100 m blocks", b200 = "200 m blocks", b100_buf20 = "100 m, 20 m buffer", b200_buf20 = "200 m, 20 m buffer")
rowlab <- c(M1 = "Slope", M1R = "Slope + magnitude", M2 = "Slope + aspect", M2R = "Slope + magnitude + aspect",
            M3 = "+ elevation, TPI, convexity", M4 = "+ distance from edge", M4na = "M4 without aspect", LOC = "Easting, northing only")
lmap <- c(L1 = "M1", L1R = "M1R", L2 = "M2", L2R = "M2R")
pr <- copy(pooled[model != "M0" & family %in% c("gam", "xgb") & !model %in% c("I1", "I3")])
pr[, line := fifelse(family == "xgb", "Boosted trees (secondary)", fifelse(model %in% names(lmap), "GAM, lidar slope and aspect", "GAM, photogrammetric terrain"))]
pr[model %in% names(lmap), model := lmap[model]]
pr[, `:=`(row = factor(rowlab[model], rev(rowlab)), scheme = factor(sl[scheme], sl),
          resp = factor(resp, classes, c("Sand", "Live", "Dead")))]
cols <- c("GAM, photogrammetric terrain" = "#0072B2", "GAM, lidar slope and aspect" = "#009E73", "Boosted trees (secondary)" = "#D55E00")
p1 <- ggplot(pr, aes(r2, row, colour = line, shape = line)) + geom_vline(xintercept = 0, colour = "grey60") +
  geom_point(size = 1.7, position = position_dodge(width = .55)) + facet_grid(resp ~ scheme) +
  scale_colour_manual(values = cols, name = NULL) + scale_shape_manual(values = c("GAM, photogrammetric terrain" = 16, "GAM, lidar slope and aspect" = 17, "Boosted trees (secondary)" = 1), name = NULL) +
  labs(x = expression("Held-out" ~ R^2 ~ "(SST about the training-fold mean)"), y = NULL) +
  theme(legend.position = "bottom", panel.spacing.x = unit(.8, "lines"))
ggsave(file.path(out, "cv_r2.png"), p1, width = 8.5, height = 8, dpi = 300)

ct <- cls_tab[domain == "model_cells"]
ct[, source := factor(source, names(terr), c("Photogrammetric surface (2019)", "Bare-earth lidar (2020)"))]
st_lab <- steep[domain == "model_cells"][, .(source = factor(source, names(terr), levels(ct$source)), sector, blocks_100m)]
ct <- merge(ct, st_lab, by = c("source", "sector"), all.x = TRUE)
ct[, lab := fifelse(slope_class == ">= 15 deg", sprintf("%.2f\n%.2f ha\n%d bl", sand, area_ha, blocks_100m), sprintf("%.2f\n%.1f ha", sand, area_ha))]
p2 <- ggplot(ct, aes(sector, slope_class, fill = sand)) + geom_tile(colour = "white") +
  geom_text(aes(label = lab, colour = sand > .45), size = 2.2, lineheight = .85) +
  scale_colour_manual(values = c(`TRUE` = "black", `FALSE` = "white"), guide = "none") +
  scale_fill_viridis_c(limits = c(0, 1), name = "Mean sand") + facet_wrap(~source, ncol = 1) +
  labs(x = "Facing direction (2 m cell)", y = "Slope (2 m cell)",
       caption = "Cells with at least 75% of their area in the study area. Steep row: mean sand, area, number of 100 m blocks.") +
  theme(panel.grid = element_blank(), plot.caption = element_text(size = 7, hjust = 0))
ggsave(file.path(out, "sand_slope_aspect.png"), p2, width = 7, height = 5.4, dpi = 300)

gl <- c("M2 over M1" = "Aspect over slope", "M1R over M1" = "Magnitude over slope", "M2R over M1R" = "Direction net of magnitude",
        "M4 over M4na" = "Aspect in full model (M4)")
gf <- pg_fold[resp == "sand"]
gf[, lidar := model %like% "^L"]
gf[, key := paste(sub("^L", "M", model), "over", sub("^L", "M", base))]
gf <- gf[key %in% names(gl) & !(lidar & (key == "M4 over M4na" | grepl("buf", scheme)))]
gf[, `:=`(pair = factor(gl[key], rev(gl)), val = fifelse(lidar, paste(sl[scheme], "\n(lidar)"), sl[scheme]))]
gf[, val := factor(val, c(sl, paste(sl, "\n(lidar)")))]
gs <- pg[resp == "sand"][, `:=`(lidar = model %like% "^L", key = paste(sub("^L", "M", model), "over", sub("^L", "M", base)))]
gs <- gs[key %in% names(gl) & !(lidar & (key == "M4 over M4na" | grepl("buf", scheme)))]
gs[, `:=`(pair = factor(gl[key], rev(gl)), val = factor(fifelse(lidar, paste(sl[scheme], "\n(lidar)"), sl[scheme]), levels(gf$val)))]
gl2 <- rbind(gf[, .(pair, val, metric = "R2 gain", v = r2_gain)], gf[, .(pair, val, metric = "RMSE reduction", v = rmse_reduction)])
gs2 <- rbind(gs[, .(pair, val, metric = "R2 gain", v = r2_gain)], gs[, .(pair, val, metric = "RMSE reduction", v = rmse_reduction)])
p3 <- ggplot(gl2, aes(v, pair)) + geom_vline(xintercept = 0, colour = "grey60") +
  geom_point(size = 1, alpha = .55, colour = "grey30", position = position_jitter(height = .12, width = 0, seed = 1)) +
  geom_point(data = gs2, shape = 124, size = 4.5, colour = "#0072B2") +
  facet_grid(val ~ metric, scales = "free", space = "free_y") +
  labs(x = "Per-fold gain (dots); pooled gain (blue bar)", y = NULL,
       caption = "Sand, additive GAMs. R2 gain = (SSE base - SSE model) / SST about the training mean; RMSE reduction = RMSE base - RMSE model.") +
  theme(strip.text.y = element_text(angle = 0, hjust = 0, size = 7.5), plot.caption = element_text(size = 7, hjust = 0))
ggsave(file.path(out, "paired_gains_sand.png"), p3, width = 8, height = 8.5, dpi = 300)

# ---- provenance ---------------------------------------------------------------------------------------------
sha <- function() tryCatch(system2("git", c("rev-parse", "HEAD"), stdout = TRUE), error = function(e) NA)
scr <- "code/src/terrain-cover-models-v2.R"
write_json(list(script = scr, script_md5 = unname(tools::md5sum(scr)),
                script_tracked = length(suppressWarnings(system2("git", c("ls-files", scr), stdout = TRUE))) > 0,
                model_dune_commit = sha(),
                model_dune_uncommitted_tracked = length(system2("git", c("status", "--porcelain", "--untracked-files=no"), stdout = TRUE)) > 0,
                inputs = as.list(setNames(unname(md5s), names(md5s))),
                lidar_provenance = "shna_foam/data/terrain_2m.npz (md5 8d7d75ebabbfe2e844e2bae04d4a7f35), layer 'ground' (2020-06-08 NCMP class-2 returns, 2 m), cropped to E 564200-565100, N 4724000-4725200 and written as ESRI ASCII, 4 decimals",
                mask = list(md5 = MASK_MD5, kept_cells = KEPT_CELLS, kept_m2 = sum(kept) * cell_m2),
                cells = list(any_kept = nrow(agg), eligible_75 = nrow(elig), dropped_missing = na_rows, model_cells = n),
                seeds = list(base = SEED, folds_100 = SEED + 100, folds_200 = SEED + 200, mclapply = "L'Ecuyer-CMRG set.seed(SEED)",
                             xgb = SEED, bootstrap = SEED, nboot = NBOOT),
                cores = CORES, buffer_m = BUF, gam = list(basis = "cr", k = KS, method = "fREML", discrete = TRUE),
                xgb = c(XGB[c("max_depth", "eta", "subsample", "objective")], nrounds = NROUNDS),
                blocks = list(origin = c(e$xmin, e$ymin), b100 = b100$n_blocks, b200 = b200$n_blocks),
                minutes = as.numeric(difftime(Sys.time(), t_start, units = "mins")), date = format(Sys.time()), host = Sys.info()[["nodename"]],
                session_info = capture.output(sessionInfo())),
           file.path(out, "run_info.json"), auto_unbox = TRUE, pretty = TRUE, digits = NA)
cat("done in", round(difftime(Sys.time(), t_start, units = "mins"), 1), "min\n")
