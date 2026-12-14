# Resolution check: does the map's cell size (6 x 6 orthomosaic pixels, 0.329 m) change the predicted
# cover, compared with 5 x 5 pixel cells (0.274 m), closer to the training units (median 21 pixels
# across)? Asked for in the 12-13 review (astra_6_3_review_Dec_2027.md): repeat the 12-12 one-window
# check (map-rebuild/review_2026-12-12/map/d.R) on three windows: steep sand, dense vegetation, mixed.
# Written 2026-12-14 by Claude (subagent). Not read by a person.
#
# ---- Method -------------------------------------------------------------------------------------------
# Predictors: compute_cell_predictors(w, f, min_valid) from cover-map-utils.R, the function
#   build-cover-map.R calls, on the same ortho (raw_data/drone_sitched/ortho.tif), with
#   min_valid = ceiling(f^2 / 2) as d.R did: 18 of 36 for f = 6 (build-cover-map.R's MIN_VALID
#   default) and 13 of 25 for f = 5. Predictions: predict_grouped() with
#   outputs/coverage_model_grouped.rds (lambda_min), as build-cover-map.R. Cells of both sizes are
#   aligned to the ortho's upper-left corner, as in build-cover-map.R.
# Windows: squares of WIN = 570 x 570 map cells (3420 x 3420 px, 187.6 m, 3.52 ha), upper-left
#   corner on a lattice of STEP = 30 map cells, so every window edge is a multiple of 30 px from the
#   ortho origin and the 30 x 30 px common blocks are whole numbers of 6x and 5x cells.
#   Eligible: kept (final_mask_reason == 0) cells >= MIN_KEPT = 75% of the window. Chosen in order,
#   each from the eligible windows that do not overlap the windows already chosen; ties go to the
#   smallest row then column:
#     (a) steep sand: largest min(kept steep-SW area, kept steep-E area);
#     (b) dense vegetation: largest mean live (grass) cover over kept cells of cover_grouped.tif;
#     (c) mixed: largest min over dead / live / sand of the share of kept cells where that class has
#         the largest predicted fraction (cover_grouped.tif).
#   Terrain classes are terrain-strata.R's: 2 m cells (edges at even metres from 561800, 4728600),
#   slope / east / north from complex_scale/{dem_1m,slope_1m}.tif resampled bilinear to the map grid
#   and averaged over each 2 m cell's kept map cells; steep = slope >= 15 deg; 8 sectors of 45 deg.
#   Each kept map cell takes the class of the 2 m cell its centre falls in (as terrain-strata.R).
# Footprint: the kept area is defined on the 6x map grid by the frozen mask. A pixel is "kept" if
#   its 6x map cell is kept. All comparisons use the pixels that are kept AND have a prediction
#   under both cell sizes ("common pixels"); a cell's prediction counts once per common pixel it
#   holds (area weighting). The 5x cells that straddle the mask edge are used only for their
#   common pixels.
# Comparisons per window:
#   (i)   area-weighted dead / live / sand over common pixels, f = 6 and f = 5;
#   (ii)  30 x 30 px blocks (5 x 5 cells of 6, 6 x 6 cells of 5): block value = common-pixel-weighted
#         mean; blocks with >= 450 common pixels (half) and, separately, all 900; per class the
#         distribution of (f5 - f6): mean, SD, 5th / 95th percentile, max |.|;
#   (iii) mean sand on steep-SW and steep-E common pixels, where a pixel takes the terrain class of
#         its 6x map cell (so the footprint is the same under both cell sizes and equals the cells
#         terrain-strata.R counts); and, as a second rule, by 30 px block, each block taking the
#         class of the 2 m cell holding the block centre, mean of block values weighted by common
#         pixels, blocks >= 450 common pixels. SW minus E under each cell size.
#   (iv)  out of training range: a cell is out if any of its 20 predictors is below the minimum or
#         above the maximum of the 200 training rows (compare-range-mask.R's rule; build-cover-map.R
#         has no such calculation). Share of common-pixel area in out-of-range cells, each f.
# Checks: the f = 6 predictions are compared with cover_grouped.tif and the f = 6 out-of-range count
#   with n_out_of_range.tif over the window; steep SW / E area and sand over the whole study area are
#   compared with map-rebuild/terrain_strata/strata_table.csv.
#
# Inputs (run from ~/repos/model-dune on euler): raw_data/drone_sitched/ortho.tif,
#   outputs/cover_map/{final_mask_reason (md5 0fa235f7...),cover_grouped,n_out_of_range}.tif,
#   outputs/cover_map/complex_scale/{dem_1m,slope_1m}.tif, outputs/coverage_model_grouped.rds,
#   clean_data/quad-data-xgb_model_final.rds (training ranges)
# Outputs: outputs/resolution_check/ (windows.csv, candidates.csv, cover_by_window.csv,
#   block_differences.csv, steep_aspect.csv, out_of_range.csv, checks.csv, window_<k>.png,
#   run_info.json, session_info.txt, cache/*.rds)
# Run (detached, restartable: cached stages in cache/ are reused):
#   setsid nohup nice -n 10 /opt/R/4.3.2/bin/Rscript code/src/resolution-check.R \
#     > outputs/resolution_check/run_log.txt 2>&1 < /dev/null &
# Settings (environment): CORES (default 3, never more than 3).

# ---- keep BLAS / OpenMP / GDAL single-threaded (as build-cover-map.R)
if (Sys.getenv("OPENBLAS_NUM_THREADS") == "") {
  self <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  st <- system2(file.path(R.home("bin"), "Rscript"), shQuote(self),
                env = c("OPENBLAS_NUM_THREADS=1", "OMP_NUM_THREADS=1", "GDAL_NUM_THREADS=1"))
  quit(save = "no", status = st)
}
suppressPackageStartupMessages({
  library(terra); library(glmnet); library(data.table); library(jsonlite); library(parallel)
})
source("code/src/spatial-utils.R"); source("code/src/cover-map-utils.R")
terraOptions(progress = 0, threads = 1); setDTthreads(1)

OUT <- "outputs/resolution_check"; CACHE <- file.path(OUT, "cache")
dir.create(CACHE, recursive = TRUE, showWarnings = FALSE)
CORES <- min(as.integer(Sys.getenv("CORES", "3")), 3L)
WIN <- 570L; STEP <- 30L; MIN_KEPT <- 0.75; BLK <- 30L; FS <- c(6L, 5L)
MASK_MD5 <- "0fa235f71b613552ccd4f53e577ab477"
ORTHO <- "raw_data/drone_sitched/ortho.tif"
F_MASK <- "outputs/cover_map/final_mask_reason.tif"; F_CG <- "outputs/cover_map/cover_grouped.tif"
F_NOUT <- "outputs/cover_map/n_out_of_range.tif"; F_MOD <- "outputs/coverage_model_grouped.rds"
F_TRAIN <- "clean_data/quad-data-xgb_model_final.rds"
F_DEM <- "outputs/cover_map/complex_scale/dem_1m.tif"; F_SLOPE <- "outputs/cover_map/complex_scale/slope_1m.tif"
sect <- c("N", "NE", "E", "SE", "S", "SW", "W", "NW"); classes <- c("dead", "live", "sand")
say <- function(...) { cat(format(Sys.time(), "%H:%M:%S "), sprintf(...), "\n", sep = ""); flush.console() }
checks <- list(); chk <- function(name, value, expect, ok) {
  checks[[length(checks) + 1]] <<- data.table(check = name, value = as.character(value), expected = as.character(expect), pass = ok)
  say("CHECK %s: %s (expected %s) %s", name, value, expect, if (ok) "PASS" else "FAIL") }
t0 <- Sys.time()

stopifnot(unname(tools::md5sum(F_MASK)) == MASK_MD5)
mask_r <- rast(F_MASK); cg_r <- rast(F_CG); nout_r <- rast(F_NOUT)
stopifnot(compareGeom(mask_r, cg_r), compareGeom(mask_r, nout_r))
o <- rast(ORTHO); rx <- res(o)[1]; ry <- res(o)[2]; X0 <- xmin(o); Y0 <- ymax(o)
NR <- nrow(mask_r); NC <- ncol(mask_r)
stopifnot(NR == nrow(o) %/% 6, NC == ncol(o) %/% 6, abs(xmin(mask_r) - X0) < rx / 100, abs(ymax(mask_r) - Y0) < ry / 100)
cell_m2 <- prod(res(mask_r)); px_m2 <- rx * ry
say("map grid %d x %d cells; ortho %d x %d px; window %d cells = %.2f m = %.3f ha", NR, NC, nrow(o), ncol(o), WIN, WIN * 6 * rx, (WIN * 6 * rx)^2 / 1e4)

# ---- 1. terrain class of every kept map cell (terrain-strata.R's definitions) -------------------------
f1 <- file.path(CACHE, "cell_strata.rds")
if (!file.exists(f1)) {
  dem1 <- rast(F_DEM); slope1 <- rast(F_SLOPE)
  asp1 <- terrain(dem1, v = "aspect", unit = "degrees", neighbors = 8)
  east1 <- sin(slope1 * pi / 180) * sin(asp1 * pi / 180); north1 <- sin(slope1 * pi / 180) * cos(asp1 * pi / 180)
  bil <- function(r) values(resample(r, mask_r, method = "bilinear"))[, 1]
  reason <- values(mask_r)[, 1]; kept <- !is.na(reason) & reason == 0
  xy <- xyFromCell(mask_r, seq_len(ncell(mask_r)))
  dt <- data.table(cell = seq_len(ncell(mask_r)), i2 = floor((xy[, 1] - 561800) / 2), j2 = floor((4728600 - xy[, 2]) / 2),
                   kept, slope = bil(slope1), east = bil(east1), north = bil(north1))
  g2 <- dt[, .(n_kept = sum(kept), slope = mean(slope[kept]), east = mean(east[kept]), north = mean(north[kept])), by = .(i2, j2)]
  g2[, aspect := (atan2(east, north) * 180 / pi) %% 360]
  g2[, sector := sect[floor(((aspect + 22.5) %% 360) / 45) + 1]]
  g2[, steep := slope >= 15]
  dt <- merge(dt[, .(cell, i2, j2, kept)], g2[, .(i2, j2, steep, sector)], by = c("i2", "j2"), all.x = TRUE)
  setorder(dt, cell)
  cs <- list(kept = dt$kept, steep_sw = dt$kept & dt$steep %in% TRUE & dt$sector %in% "SW",
             steep_e = dt$kept & dt$steep %in% TRUE & dt$sector %in% "E",
             g2 = g2[n_kept > 0, .(i2, j2, steep, sector)])
  saveRDS(cs, f1); rm(dt, xy); invisible(gc())
}
cs <- readRDS(f1)
cg <- values(cg_r)                                                       # cells x 3 (dead, grass, sand)
ha <- function(x) sum(x) * cell_m2 / 1e4
chk("study area m2", round(sum(cs$kept) * cell_m2), "314949 (frozen mask)", abs(sum(cs$kept) * cell_m2 - 314949) < 1)
chk("steep SW ha, whole study area", round(ha(cs$steep_sw), 4), "0.5002 (strata_table.csv)", abs(ha(cs$steep_sw) - 0.500152) < 1e-3)
chk("steep E ha, whole study area", round(ha(cs$steep_e), 4), "0.7777 (strata_table.csv)", abs(ha(cs$steep_e) - 0.777656) < 1e-3)
chk("steep SW mapped sand, whole study area", round(mean(cg[cs$steep_sw, 3]), 4), "0.6030", abs(mean(cg[cs$steep_sw, 3]) - 0.602957) < 1e-3)
chk("steep E mapped sand, whole study area", round(mean(cg[cs$steep_e, 3]), 4), "0.1408", abs(mean(cg[cs$steep_e, 3]) - 0.140830) < 1e-3)

# ---- 2. window selection -------------------------------------------------------------------------------
tomat <- function(v) { v[is.na(v)] <- 0; matrix(as.numeric(v), NR, NC, byrow = TRUE) }
integ <- function(M) { I <- matrix(0, NR + 1, NC + 1); I[-1, -1] <- t(apply(apply(M, 2, cumsum), 1, cumsum)); I }
r0s <- seq(0L, NR - WIN, by = STEP); c0s <- seq(0L, NC - WIN, by = STEP)
cand <- CJ(r0 = r0s, c0 = c0s)
boxsum <- function(I) I[cbind(cand$r0 + WIN + 1, cand$c0 + WIN + 1)] - I[cbind(cand$r0 + 1, cand$c0 + WIN + 1)] -
  I[cbind(cand$r0 + WIN + 1, cand$c0 + 1)] + I[cbind(cand$r0 + 1, cand$c0 + 1)]
K <- cs$kept; dom <- max.col(cg, ties.method = "first"); dom[!K] <- 0L
lay <- list(kept = K, sw = cs$steep_sw, e = cs$steep_e, dead = ifelse(K, cg[, 1], 0), live = ifelse(K, cg[, 2], 0),
            sand = ifelse(K, cg[, 3], 0), dom_dead = dom == 1L, dom_live = dom == 2L, dom_sand = dom == 3L)
for (nm in names(lay)) set(cand, j = nm, value = boxsum(integ(tomat(lay[[nm]]))))
cand[, `:=`(kept_frac = kept / WIN^2, kept_ha = kept * cell_m2 / 1e4, sw_ha = sw * cell_m2 / 1e4, e_ha = e * cell_m2 / 1e4,
            mean_dead = dead / kept, mean_live = live / kept, mean_sand = sand / kept,
            share_dom_dead = dom_dead / kept, share_dom_live = dom_live / kept, share_dom_sand = dom_sand / kept)]
cand[, `:=`(score_steep = pmin(sw_ha, e_ha), score_veg = mean_live, score_mixed = pmin(share_dom_dead, share_dom_live, share_dom_sand))]
cand[, eligible := kept_frac >= MIN_KEPT]
say("%d candidate windows, %d eligible (kept >= %.0f%%)", nrow(cand), sum(cand$eligible), 100 * MIN_KEPT)
pick <- function(score, taken) {
  ok <- cand$eligible
  for (t in taken) ok <- ok & !(abs(cand$r0 - t$r0) < WIN & abs(cand$c0 - t$c0) < WIN)
  d <- cand[ok]; d[, s := d[[score]]]; setorder(d, -s, r0, c0); d[1] }
wa <- pick("score_steep", list()); wb <- pick("score_veg", list(wa)); wc <- pick("score_mixed", list(wa, wb))
wins <- rbindlist(list(wa, wb, wc), fill = TRUE)[, s := NULL]
wins[, `:=`(window = c("a_steep", "b_dense_veg", "c_mixed"),
            rule = c("max min(steep-SW kept ha, steep-E kept ha)", "max mean live over kept cells",
                     "max min share of kept cells dominated by dead / live / sand"))]
wins[, `:=`(xmin = X0 + c0 * 6 * rx, xmax = X0 + (c0 + WIN) * 6 * rx, ymin = Y0 - (r0 + WIN) * 6 * ry, ymax = Y0 - r0 * 6 * ry)]
setcolorder(wins, c("window", "rule", "r0", "c0", "xmin", "xmax", "ymin", "ymax"))
fwrite(wins, file.path(OUT, "windows.csv"))
fwrite(cand[eligible == TRUE, .(r0, c0, kept_frac, kept_ha, sw_ha, e_ha, mean_dead, mean_live, mean_sand,
                                share_dom_dead, share_dom_live, share_dom_sand, score_steep, score_veg, score_mixed)],
       file.path(OUT, "candidates.csv"))
print(wins[, .(window, r0, c0, xmin, ymax, kept_ha, sw_ha, e_ha, mean_dead, mean_live, mean_sand, score_mixed)])

# ---- 3. predictors and predictions per window and cell size -------------------------------------------
m2 <- readRDS(F_MOD); stopifnot(setequal(m2$predictors, PRED_NAMES))
train <- readRDS(F_TRAIN)[, m2$predictors]; stopifnot(nrow(train) == 200)
lo <- sapply(train, min); hi <- sapply(train, max)
jobs <- CJ(k = seq_len(nrow(wins)), f = FS)
jobs[, file := file.path(CACHE, sprintf("pred_%s_f%d_r%d_c%d.rds", wins$window[k], f, wins$r0[k], wins$c0[k]))]
run_job <- function(j) {
  t1 <- Sys.time(); k <- jobs$k[j]; f <- jobs$f[j]; W <- wins[k]
  oo <- rast(ORTHO)
  e <- ext(W$xmin, W$xmax, W$ymin, W$ymax)
  w <- crop(oo, e, snap = "near")
  stopifnot(nrow(w) == WIN * 6, ncol(w) == WIN * 6, abs(xmin(w) - W$xmin) < rx / 100, abs(ymax(w) - W$ymax) < ry / 100)
  w <- w * 1
  p <- compute_cell_predictors(w, f, ceiling(f^2 / 2)); rm(w); invisible(gc())
  X <- p[, PRED_NAMES]; ok <- stats::complete.cases(X)
  P <- matrix(NA_real_, nrow(X), 3, dimnames = list(NULL, c("dead", "grass", "sand")))
  P[ok, ] <- predict_grouped(m2, X[ok, , drop = FALSE])
  Xm <- X[, m2$predictors]
  n_out <- rowSums(sweep(Xm, 2, lo, "<") | sweep(Xm, 2, hi, ">")); n_out[!ok] <- NA
  res <- list(window = W$window, f = f, n_side = WIN * 6 / f, P = P, ok = ok, n_valid = p[, "n_valid"], n_out = n_out,
              min_valid = ceiling(f^2 / 2))
  tmp <- paste0(jobs$file[j], ".tmp"); saveRDS(res, tmp); file.rename(tmp, jobs$file[j])
  sprintf("%s f=%d: %d cells, %d with predictors, %.0f s", W$window, f, length(ok), sum(ok), as.numeric(difftime(Sys.time(), t1, units = "secs")))
}
todo <- which(!file.exists(jobs$file))
say("prediction jobs: %d, to do %d, cores %d", nrow(jobs), length(todo), CORES)
if (length(todo)) {
  rr <- mclapply(todo, function(j) tryCatch(run_job(j), error = function(e) structure(conditionMessage(e), class = "job_error")),
                 mc.cores = CORES, mc.preschedule = FALSE)
  bad <- vapply(rr, inherits, logical(1), "job_error")
  for (m in rr[!bad]) say("%s", m)
  if (any(bad)) stop(sum(bad), " jobs failed (rerun to retry): ", paste(unique(unlist(rr[bad])), collapse = "; "))
}

# ---- 4. comparisons -------------------------------------------------------------------------------------
NP <- WIN * 6L; NB <- NP %/% BLK
pxi <- 0:(NP - 1)
cellidx <- function(f) as.vector(outer((pxi %/% f) * (NP %/% f), pxi %/% f, "+")) + 1L   # [row, col] matrix, column-major
idx6 <- cellidx(6L); idx5 <- cellidx(5L)
qs <- function(x) c(n = length(x), mean = mean(x), sd = sd(x), p05 = unname(quantile(x, 0.05)), p95 = unname(quantile(x, 0.95)), max_abs = max(abs(x)))
cover_rows <- list(); blk_rows <- list(); asp_rows <- list(); oor_rows <- list()
cg_names <- c("dead", "grass", "sand")
for (k in seq_len(nrow(wins))) {
  W <- wins[k]; wn <- W$window
  kk <- k; R <- setNames(lapply(FS, function(ff) readRDS(jobs$file[jobs$k == kk & jobs$f == ff])), paste0("f", FS))
  # window cells of the map grid, row by row (same order as compute_cell_predictors)
  wc <- as.vector(t(outer((W$r0 + 0:(WIN - 1)) * NC, W$c0 + 1:WIN, "+")))
  keptc <- cs$kept[wc]; swc <- cs$steep_sw[wc]; ec <- cs$steep_e[wc]
  # reproduction of cover_grouped.tif
  cgw <- cg[wc, ]; P6 <- R$f6$P
  na_same <- identical(is.na(cgw[, 1]), !R$f6$ok)
  dmax <- max(abs(cgw - P6), na.rm = TRUE); dmax_k <- max(abs(cgw[keptc, ] - P6[keptc, ]))
  chk(sprintf("%s f6 vs cover_grouped.tif, max |diff| all window cells", wn), signif(dmax, 3), "< 1e-6 (float32 storage)", dmax < 1e-6)
  chk(sprintf("%s f6 vs cover_grouped.tif, max |diff| kept cells", wn), signif(dmax_k, 3), "< 1e-6", dmax_k < 1e-6)
  chk(sprintf("%s f6 NA pattern equals cover_grouped.tif", wn), na_same, TRUE, na_same)
  no_w <- values(nout_r)[wc, 1]
  # n_out_of_range.tif was computed from the float32-stored predictors_6x.tif; here predictors are double,
  # so a few cells sit on the other side of a training min / max (checked 12-14: recomputed from the
  # float32 predictors the tif is reproduced exactly). Tolerance: <= 0.05% of cells, flag share within 0.001.
  nd <- sum(no_w != R$f6$n_out, na.rm = TRUE); fs_diff <- abs(mean(no_w[keptc] >= 1) - mean(R$f6$n_out[keptc] >= 1))
  nout_ok <- identical(is.na(no_w), is.na(R$f6$n_out)) && nd <= 5e-4 * WIN^2 && fs_diff < 1e-3
  chk(sprintf("%s f6 out-of-range count vs n_out_of_range.tif (float32 inputs): cells differing / kept flag-share diff", wn),
      sprintf("%d / %.6f", nd, fs_diff), "<= 162 / < 0.001", nout_ok)
  chk(sprintf("%s all kept cells have f6 predictions", wn), all(R$f6$ok[keptc]), TRUE, all(R$f6$ok[keptc]))
  # common pixels
  keptpx <- keptc[idx6]
  common <- keptpx & R$f6$ok[idx6] & R$f5$ok[idx5]
  n_kept_px <- sum(keptpx); n_common <- sum(common)
  say("%s: kept px %d (%.4f ha), common px %d; kept px lost because the 5x cell has no prediction: %d", wn, n_kept_px,
      n_kept_px * px_m2 / 1e4, n_common, n_kept_px - n_common)
  wcell <- list(f6 = tabulate(idx6[common], WIN^2), f5 = tabulate(idx5[common], (NP %/% 5)^2))
  wmean <- function(P, w, sel = TRUE) { w <- w * sel; colSums(P * w, na.rm = TRUE) / sum(w) }
  # (i)
  for (fn in names(R)) {
    m <- wmean(R[[fn]]$P, wcell[[fn]])
    cover_rows[[length(cover_rows) + 1]] <- data.table(window = wn, cell_px = R[[fn]]$f, min_valid = R[[fn]]$min_valid,
      common_ha = n_common * px_m2 / 1e4, kept_ha = n_kept_px * px_m2 / 1e4, dead = m[1], live = m[2], sand = m[3])
  }
  # (ii) blocks: each cell of either size lies in exactly one block
  cblk <- function(f) { s <- NP %/% f; as.vector(t(outer(((0:(s - 1)) * f) %/% BLK * NB, ((0:(s - 1)) * f) %/% BLK, "+"))) + 1L }
  bval <- lapply(names(R), function(fn) {
    w <- wcell[[fn]]; b <- cblk(R[[fn]]$f); P <- R[[fn]]$P; P[w == 0, ] <- 0
    S <- rowsum(P * w, b, reorder = TRUE); n <- as.vector(rowsum(w, b, reorder = TRUE))
    list(v = S / n, n = n) })
  names(bval) <- names(R)
  stopifnot(identical(bval$f6$n, bval$f5$n), length(bval$f6$n) == NB^2)
  nb <- bval$f6$n
  for (thr in c(450L, 900L)) {
    sel <- nb >= thr
    for (ci in 1:3) {
      d <- bval$f5$v[sel, ci] - bval$f6$v[sel, ci]
      blk_rows[[length(blk_rows) + 1]] <- data.table(window = wn, min_common_px = thr, class = classes[ci], t(qs(d)))
    }
  }
  # (iii) steep SW / E, two rules
  g2 <- cs$g2
  bc <- (0:(NB - 1)) * BLK + BLK / 2                                         # block centres in px from window corner
  bx <- rep(W$xmin + bc * rx, times = NB); by <- rep(W$ymax - bc * ry, each = NB) # block id = row * NB + col + 1
  bt <- data.table(b = seq_len(NB^2), i2 = floor((bx - 561800) / 2), j2 = floor((4728600 - by) / 2))
  bt <- merge(bt, g2, by = c("i2", "j2"), all.x = TRUE); setorder(bt, b)
  for (fn in names(R)) {
    w <- wcell[[fn]]; f <- R[[fn]]$f
    # rule 1: pixel takes the class of its 6x cell; weights = common pixels of this f's cell in that class
    w_sw <- tabulate(if (f == 6L) idx6[common & swc[idx6]] else idx5[common & swc[idx6]], length(w))
    w_e  <- tabulate(if (f == 6L) idx6[common & ec[idx6]]  else idx5[common & ec[idx6]],  length(w))
    s_sw <- wmean(R[[fn]]$P, w_sw)[3]; s_e <- wmean(R[[fn]]$P, w_e)[3]
    asp_rows[[length(asp_rows) + 1]] <- data.table(window = wn, rule = "pixel takes class of its 6x map cell", cell_px = f,
      sw_ha = sum(w_sw) * px_m2 / 1e4, e_ha = sum(w_e) * px_m2 / 1e4, sand_sw = s_sw, sand_e = s_e, sw_minus_e = s_sw - s_e)
    # rule 2: 30 px block takes the class of the 2 m cell holding its centre; blocks >= 450 common px
    sel <- nb >= 450
    bsw <- sel & bt$steep %in% TRUE & bt$sector %in% "SW"; be <- sel & bt$steep %in% TRUE & bt$sector %in% "E"
    v <- bval[[fn]]$v[, 3]
    s_sw2 <- sum(v[bsw] * nb[bsw]) / sum(nb[bsw]); s_e2 <- sum(v[be] * nb[be]) / sum(nb[be])
    asp_rows[[length(asp_rows) + 1]] <- data.table(window = wn, rule = "30 px block takes class of 2 m cell at block centre (blocks >= 450 common px)",
      cell_px = f, sw_ha = sum(nb[bsw]) * px_m2 / 1e4, e_ha = sum(nb[be]) * px_m2 / 1e4, sand_sw = s_sw2, sand_e = s_e2, sw_minus_e = s_sw2 - s_e2)
  }
  # (iv) out of range, area share over common pixels
  for (fn in names(R)) {
    w <- wcell[[fn]]; oo <- R[[fn]]$n_out >= 1; oo[is.na(oo)] <- FALSE
    oor_rows[[length(oor_rows) + 1]] <- data.table(window = wn, cell_px = R[[fn]]$f,
      share_area_out = sum(w[oo]) / sum(w), share_cells_out_any_common = mean(oo[w > 0]),
      cells_with_common_px = sum(w > 0))
  }
  # figure
  pal_seq <- colorRampPalette(c("#f6f1e7", "#d9b36c", "#a0661b", "#5a3509"))(100)
  pal_div <- colorRampPalette(c("#1f5fa8", "#8fb3dc", "#f0f0f0", "#e0a36a", "#a3520f"))(101)
  mkr <- function(v, s) { r <- rast(nrows = s, ncols = s, xmin = W$xmin, xmax = W$xmax, ymin = W$ymin, ymax = W$ymax, crs = crs(mask_r)); values(r) <- v; r }
  s6 <- R$f6$P[, 3]; s6[wcell$f6 == 0] <- NA
  s5 <- R$f5$P[, 3]; s5[wcell$f5 == 0] <- NA
  dd <- bval$f5$v[, 3] - bval$f6$v[, 3]; dd[nb < 450] <- NA
  lim <- max(0.05, ceiling(100 * max(abs(dd), na.rm = TRUE)) / 100)
  png(file.path(OUT, sprintf("window_%s.png", wn)), width = 2400, height = 900, res = 150)
  par(mfrow = c(1, 3), oma = c(0, 0, 3, 0))
  plot(mkr(s6, WIN), range = c(0, 1), col = pal_seq, main = "Sand, 6 x 6 px cells (0.33 m)", axes = FALSE, colNA = "white")
  plot(mkr(s5, NP %/% 5), range = c(0, 1), col = pal_seq, main = "Sand, 5 x 5 px cells (0.27 m)", axes = FALSE, colNA = "white")
  plot(mkr(dd, NB), range = c(-lim, lim), col = pal_div, main = "Sand, 5x5 minus 6x6, 1.65 m blocks", axes = FALSE, colNA = "white")
  mtext(sprintf("Window %s: %.0f-%.0f E, %.0f-%.0f N (EPSG:6345). White = masked or block with < 450 common pixels.",
                wn, W$xmin, W$xmax, W$ymin, W$ymax), outer = TRUE, line = 0.8, cex = 0.9)
  dev.off()
}
cover <- rbindlist(cover_rows); blocks <- rbindlist(blk_rows); asp <- rbindlist(asp_rows); oor <- rbindlist(oor_rows)
fwrite(cover, file.path(OUT, "cover_by_window.csv")); fwrite(blocks, file.path(OUT, "block_differences.csv"))
fwrite(asp, file.path(OUT, "steep_aspect.csv")); fwrite(oor, file.path(OUT, "out_of_range.csv"))
fwrite(rbindlist(checks), file.path(OUT, "checks.csv"))
say("cover by window:"); print(cover)
say("block differences (5x - 6x):"); print(blocks)
say("steep aspect:"); print(asp)
say("out of range:"); print(oor)

# ---- 5. provenance --------------------------------------------------------------------------------------
git <- function(...) tryCatch(system2("git", c(...), stdout = TRUE, stderr = FALSE), error = function(e) NA_character_, warning = function(w) NA_character_)
md5 <- function(f) unname(tools::md5sum(f))
my_files <- c("code/src/resolution-check.R", "code/src/cover-map-utils.R", "code/src/spatial-utils.R")
inputs <- c(ORTHO, F_MASK, F_CG, F_NOUT, F_MOD, F_TRAIN, F_DEM, F_SLOPE)
info <- list(
  date = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), host = Sys.info()[["nodename"]], wd = getwd(),
  git_commit = git("rev-parse", "HEAD")[1], git_status_of_scripts = git("status", "--porcelain", "--", my_files),
  script_md5 = as.list(setNames(md5(my_files), my_files)),
  input_md5 = as.list(setNames(md5(inputs), inputs)),
  input_real_paths = as.list(setNames(normalizePath(inputs), inputs)),
  settings = list(window_cells = WIN, window_px = NP, window_m = WIN * 6 * rx, window_ha = (WIN * 6 * rx)^2 / 1e4,
                  lattice_step_cells = STEP, min_kept_frac = MIN_KEPT, block_px = BLK, cell_sizes_px = FS,
                  min_valid = list(f6 = 18, f5 = 13), cores = CORES, pixel_m = rx, model = F_MOD, lambda = m2$lambda_min),
  windows = lapply(seq_len(nrow(wins)), function(k) as.list(wins[k, .(window, rule, r0_cell = r0, c0_cell = c0, xmin, xmax, ymin, ymax,
                                                                       kept_ha, steep_sw_ha = sw_ha, steep_e_ha = e_ha, mean_dead, mean_live, mean_sand)])),
  n_candidates = nrow(cand), n_eligible = sum(cand$eligible),
  checks_all_pass = all(rbindlist(checks)$pass),
  seconds = as.numeric(difftime(Sys.time(), t0, units = "secs")))
write_json(info, file.path(OUT, "run_info.json"), auto_unbox = TRUE, digits = NA, pretty = TRUE)
writeLines(capture.output(sessionInfo()), file.path(OUT, "session_info.txt"))
say("done in %.0f s; all checks pass: %s", info$seconds, info$checks_all_pass)
