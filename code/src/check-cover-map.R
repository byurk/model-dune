# Independent checks of a tile made by build-cover-map.R (written 2026-12-08).
#   RUN_DIR=outputs/cover_map/tile_c1230_r2270_60x60_mv18 /opt/R/4.3.2/bin/Rscript code/src/check-cover-map.R
# Optional: N_CHECK (cells for check a, default 25), TRAIN_REPRO=0 to skip check c2 (about 1 minute).
#
# a. For sample cells: read the 36 raw pixels by coordinate (pixel centres), compute NDVI and HSV by
#    hand and the summaries with base R, compare with predictors_6x.tif; recompute the class
#    probabilities from the glmnet coefficients (no predict(), no bake()) and compare with the maps.
# b. Distribution of each predictor in the tile against the 200 training rows.
# c. Quantile type and NA handling. c2 rebuilds the 200 training rows from the ortho with the
#    training script's own polygon code and compares with the training table.
if (Sys.getenv("OPENBLAS_NUM_THREADS") == "") Sys.setenv(OPENBLAS_NUM_THREADS = "1")
suppressPackageStartupMessages({
  library(terra); library(glmnet); library(recipes); library(jsonlite)
  library(dplyr); library(tidyr); library(purrr); library(sf); library(stringr)
})
source("code/src/spatial-utils.R")
source("code/src/cover-map-utils.R")
RUN_DIR <- Sys.getenv("RUN_DIR"); stopifnot(dir.exists(RUN_DIR))
N_CHECK <- as.integer(Sys.getenv("N_CHECK", "25"))
meta <- fromJSON(file.path(RUN_DIR, "predictors_6x.json"))
MIN_VALID <- as.integer(sub(".*>= (\\d+) of.*", "\\1", meta$missing_data_rule))
pr  <- rast(file.path(RUN_DIR, "predictors_6x.tif"))
cnt <- rast(file.path(RUN_DIR, "valid_count_6x.tif"))
cov <- list(original = rast(file.path(RUN_DIR, "cover_original.tif")), grouped = rast(file.path(RUN_DIR, "cover_grouped.tif")))
o   <- rast("raw_data/drone_sitched/ortho.tif")
m1  <- readRDS("outputs/coverage_model_final.rds"); m2 <- readRDS("outputs/coverage_model_grouped.rds")
cls <- c("dead", "grass", "sand")
hr <- function(...) cat("\n==== ", ..., "\n", sep = "")

# ---------------------------------------------------------------- a. independent recomputation
hr("a. independent recomputation, ", RUN_DIR, " (MIN_VALID = ", MIN_VALID, ")")
nv <- values(cnt)[, 1]
set.seed(20261208)
pick <- function(v, k) v[sample.int(length(v), min(k, length(v)))]
sel <- c(pick(which(nv == 36), N_CHECK), pick(which(nv >= MIN_VALID & nv < 36), 8),
         pick(which(nv > 0 & nv < MIN_VALID), 4), pick(which(nv == 0), 2))
cat(sprintf("cells checked: %d (36 valid px: %d, %d-35: %d, 1-%d: %d, 0: %d)\n", length(sel), sum(nv[sel] == 36),
            MIN_VALID, sum(nv[sel] >= MIN_VALID & nv[sel] < 36), MIN_VALID - 1, sum(nv[sel] > 0 & nv[sel] < MIN_VALID), sum(nv[sel] == 0)))

hsv_by_hand <- function(r, g, b) {             # textbook RGB -> HSV, inputs on 0-255, outputs 0-1
  mx <- pmax(r, g, b); mn <- pmin(r, g, b); d <- mx - mn
  h <- ifelse(d == 0, 0, ifelse(mx == r, ((g - b) / d) %% 6, ifelse(mx == g, (b - r) / d + 2, (r - g) / d + 4))) / 6
  cbind(hue = h, saturation = ifelse(mx > 0, d / mx, 0), value = mx / 255)
}
off <- c(-2.5, -1.5, -0.5, 0.5, 1.5, 2.5)
rgb_check <- 0
indep <- t(sapply(sel, function(cell) {
  xy  <- xyFromCell(pr, cell)
  pts <- as.matrix(expand.grid(x = xy[1] + off * res(o)[1], y = xy[2] + off * res(o)[2]))
  B   <- as.matrix(terra::extract(o, pts))                    # 36 x 6 raw UInt16 values
  stopifnot(nrow(B) == 36, ncol(B) == 6, !anyNA(B))
  ndvi <- (B[, 5] - B[, 3]) / (B[, 5] + B[, 3])
  k <- 255 / 16383
  H <- hsv_by_hand(B[, 3] * k, B[, 2] * k, B[, 1] * k)
  inr <- apply(B[, 1:3] * k, 1, max) <= 255
  if (any(inr)) rgb_check <<- max(rgb_check, abs(t(grDevices::rgb2hsv(B[inr, 3] * k, B[inr, 2] * k, B[inr, 1] * k, maxColorValue = 255)) - H[inr, ]))
  ok <- apply(B != 65535, 1, all) & !is.na(ndvi)
  vals <- list(hue = H[ok, 1], saturation = H[ok, 2], value = H[ok, 3], ndvi = ndvi[ok])
  s <- unlist(lapply(PRED_VARS, function(v) { x <- vals[[v]]
    c(mean(x), sd(x), median(x), quantile(x, 0.25), quantile(x, 0.75)) }))
  if (sum(ok) < MIN_VALID) s[] <- NA
  c(n = sum(ok), setNames(s, PRED_NAMES))
}))
ras <- values(pr)[sel, PRED_NAMES, drop = FALSE]
cat(sprintf("valid-pixel counts agree with valid_count_6x.tif: %s\n", all(indep[, "n"] == nv[sel])))
cat(sprintf("NA pattern agrees (cells below MIN_VALID are NA in the raster, others are not): %s\n",
            identical(is.na(ras), is.na(indep[, PRED_NAMES]))))
cat(sprintf("hand HSV vs grDevices::rgb2hsv on in-range pixels: max abs diff %.2e\n", rgb_check))
d <- apply(abs(ras - indep[, PRED_NAMES]), 2, max, na.rm = TRUE)
cat("max |raster - independent| per predictor (raster stored as float32):\n"); print(signif(d, 3))
rel <- max(abs(ras - indep[, PRED_NAMES]) / pmax(abs(indep[, PRED_NAMES]), 1e-12), na.rm = TRUE)
cat(sprintf("overall max abs diff %.2e, max relative diff %.2e\n", max(d), rel))

# probabilities straight from the coefficients at the chosen lambda
direct_probs <- function(X, g, lam, ctr, scl) {
  j <- which(g$lambda == lam); stopifnot(length(j) == 1)        # exact grid/path value, no interpolation
  pn <- rownames(g$beta[[1]])
  Z <- sweep(sweep(X[, pn, drop = FALSE], 2, ctr[pn]), 2, scl[pn], "/")
  eta <- sapply(cls, function(k) g$a0[k, j] + as.vector(Z %*% as.numeric(g$beta[[k]][, j])))
  eta <- matrix(eta, ncol = 3, dimnames = list(NULL, cls))
  e <- exp(eta - apply(eta, 1, max)); e / rowSums(e)
}
stopifnot(inherits(m1$recipe$steps[[2]], "step_normalize"))
mdl <- list(original = list(g = m1$glmnet, lam = m1$best_lambda, ctr = m1$recipe$steps[[2]]$means, scl = m1$recipe$steps[[2]]$sds),
            grouped  = list(g = m2$glmnet, lam = m2$lambda_min, ctr = m2$center, scl = m2$scale))
allX <- values(pr, mat = TRUE); okc <- which(complete.cases(allX))
for (nm in names(mdl)) {
  M <- mdl[[nm]]; mp <- values(cov[[nm]], mat = TRUE)
  p_sel_indep <- direct_probs(indep[!is.na(indep[, 2]), PRED_NAMES, drop = FALSE], M$g, M$lam, M$ctr, M$scl)
  d1 <- max(abs(p_sel_indep - mp[sel[!is.na(indep[, 2])], cls]))
  p_all <- direct_probs(allX[okc, , drop = FALSE], M$g, M$lam, M$ctr, M$scl)
  d2 <- max(abs(p_all - mp[okc, cls]))
  cat(sprintf("%-8s probabilities: checked cells, independent predictors -> coefficients vs map: max abs diff %.2e\n", nm, d1))
  cat(sprintf("%-8s probabilities: all %d tile cells, raster predictors -> coefficients vs map:  max abs diff %.2e\n", nm, length(okc), d2))
  cat(sprintf("%-8s map rows sum to 1: max |sum - 1| = %.2e; NA cells in map = NA cells in predictors: %s\n", nm,
              max(abs(rowSums(mp[okc, ]) - 1)), identical(which(is.na(mp[, 1])), which(!complete.cases(allX)))))
}

# ---------------------------------------------------------------- b. distributions vs training
tr <- readRDS("clean_data/quad-data-xgb_model_final.rds")
dist_table <- function(rows, label) {
hr("b. predictor distributions: ", label, " (", length(rows), " cells) vs training table (200 quarter-quadrats)")
tab <- bind_rows(lapply(PRED_NAMES, function(p) {
  t <- tr[[p]]; m <- allX[rows, p]
  qt <- quantile(t, c(0, .25, .5, .75, 1)); qm <- quantile(m, c(0, .25, .5, .75, 1))
  tibble(predictor = p,
         train = sprintf("%.3f %.3f %.3f %.3f %.3f", qt[1], qt[2], qt[3], qt[4], qt[5]),
         tile  = sprintf("%.3f %.3f %.3f %.3f %.3f", qm[1], qm[2], qm[3], qm[4], qm[5]),
         below = mean(m < qt[1]), above = mean(m > qt[5]),
         lo_sd = (qt[1] - qm[1]) / sd(t), hi_sd = (qm[5] - qt[5]) / sd(t),   # how far past the training range, in training SDs
         mean_ratio = mean(m) / mean(t))
}))
tab <- tab %>% mutate(flag = ifelse(below + above > 0.05 | pmax(lo_sd, hi_sd) > 2, "<-- check", ""))
cat("columns: min q1 median q3 max; below/above = share of tile cells outside the training range;\n",
    "lo_sd/hi_sd = distance past the training min/max in training SDs\n")
print(as.data.frame(tab %>% mutate(across(c(below, above), ~ sprintf("%.3f", .x)), across(c(lo_sd, hi_sd, mean_ratio), ~ round(.x, 2)))),
      right = FALSE, row.names = FALSE)
tab
}
tab_all <- dist_table(okc, "all tile cells")
write.csv(tab_all, file.path(RUN_DIR, "check_distributions.csv"), row.names = FALSE)
# The paper's statistics (code/map-statistics.qmd:51,92) drop cells inside this mask (inverse = TRUE).
MASK <- "clean_data/ortho/grass-mask/mask_grass_paper.shp"
if (file.exists(MASK)) {
  mk <- terra::project(terra::vect(MASK), crs(pr))
  inside <- !is.na(terra::values(terra::rasterize(mk, pr, touches = FALSE))[, 1])
  out_rows <- okc[!inside[okc]]
  cat(sprintf("\n%d of %d tile cells with predictors lie outside %s (the area map-statistics.qmd analyses)\n",
              length(out_rows), length(okc), MASK))
  if (length(out_rows) > 0) {
    tab_m <- dist_table(out_rows, "tile cells outside the paper's mask")
    write.csv(tab_m, file.path(RUN_DIR, "check_distributions_outside_mask.csv"), row.names = FALSE)
  }
}

# ---------------------------------------------------------------- c. quantile type and NA handling
hr("c. quantile definition and NA handling")
cat("training script: quantile(.x, 0.25/0.75, na.rm = TRUE), median(.x, na.rm = TRUE), sd(.x, na.rm = TRUE)",
    "(create-multinomial-training-set.R:166-173): no `type`, so R's default type 7;\n",
    "pixels: values(dataframe = TRUE, na.rm = TRUE) (line 112) drops any pixel with an NA in any layer.\n")
# the vectorised summariser against base R on random columns with NAs and varied lengths
set.seed(1); Mt <- matrix(runif(36 * 500), 36); for (j in 1:500) Mt[sample.int(36, sample(0:30, 1)), j] <- NA
base <- t(apply(Mt, 2, function(x) { x <- x[!is.na(x)]; c(mean(x), sd(x), median(x), quantile(x, .25), quantile(x, .75)) }))
cat(sprintf("summarise_columns() vs base mean/sd/median/quantile on 500 random columns (6-36 values, NAs): max abs diff %.2e\n",
            max(abs(summarise_columns(Mt) - base))))

if (Sys.getenv("TRAIN_REPRO", "1") == "1") {
  # c2. Rebuild the training predictors from the ortho, with the training script's own code
  # (create-multinomial-training-set.R lines 9-10, 18-62, 88-113, copied verbatim in substance).
  ortho <- terra::rast("raw_data/drone_sitched/ortho.tif"); ortho_crs <- crs(ortho)
  corner_points_ortho <- st_read("raw_data/drone_sitched/coord_layer.shp", quiet = TRUE) |>
    rename(quadrat = id) |> mutate(quadrat = as.character(quadrat)) |> as_tibble()
  quadrants <- corner_points_ortho |>
    pivot_wider(names_from = corner, values_from = geometry, names_prefix = "corner_") |>
    rowwise() |>
    mutate(zero = create_quadrant_polygon(0, corner_c, corner_i, corner_ii),
           one = create_quadrant_polygon(1, corner_c, corner_i, corner_ii),
           two = create_quadrant_polygon(2, corner_c, corner_i, corner_ii),
           three = create_quadrant_polygon(3, corner_c, corner_i, corner_ii),
           total = create_quadrant_polygon('total', corner_c, corner_i, corner_ii)) |>
    dplyr::select(-c(corner_c, corner_i, corner_ii)) |>
    mutate(total = list(sanitize_polygon(total)), zero = list(sanitize_polygon(zero)), one = list(sanitize_polygon(one)),
           two = list(sanitize_polygon(two)), three = list(sanitize_polygon(three))) |>
    ungroup() |>
    mutate(quad_crop = map(total, .f = \(x) terra::crop(ortho, vect(x), mask = TRUE))) |>
    mutate(quad_crop = map(quad_crop, add_hsv)) |>
    mutate(quad_crop = map(quad_crop, add_ndvi)) |>
    mutate(quad_crop = map(quad_crop, .f = \(x) { crs(x) <- ortho_crs; x }))
  quad <- quadrants |>
    dplyr::select(c(quadrat, zero, one, two, three, quad_crop)) |>
    pivot_longer(cols = c(zero, one, two, three), names_to = "quadrant", values_to = "geometry") |>
    rowwise() |> mutate(geometry = list(sanitize_polygon(geometry))) |> ungroup() |>
    rename(polys = geometry) |> mutate(quadrant_key = paste(quadrat, quadrant, sep = "_")) |>
    dplyr::select(-c(quad_crop, )) |> nest(polys = c(polys, quadrat)) |> mutate(polys = map(polys, st_as_sf)) |>
    mutate(quadrat = str_extract(quadrant_key, "\\d+")) |> left_join(quadrants, by = 'quadrat') |>
    dplyr::select(-c(zero, one, two, three, total, )) |>
    mutate(vals = map2(quad_crop, polys, .f = \(x, y) {
      terra::crop(x, vect(y), mask = TRUE, touches = FALSE, snap = "in") %>% terra::values(dataframe = TRUE, na.rm = TRUE) }))
  # route T: the training script's own dplyr summary (lines 158-173, the five statistics used)
  rt <- quad %>% select(quadrat, quadrant, quadrant_key, vals) %>% unnest(vals) %>% group_by(quadrant_key) %>%
    summarize(across(c(hue, saturation, value, ndvi),
                     list(mean = ~ mean(.x, na.rm = TRUE), sd = ~ sd(.x, na.rm = TRUE), n = ~ sum(!is.na(.x)),
                          median = ~ median(.x, na.rm = TRUE), q1 = ~ quantile(.x, 0.25, na.rm = TRUE),
                          q3 = ~ quantile(.x, 0.75, na.rm = TRUE))))
  # route P: this project's vectorised summariser on the same pixels (NA-padded matrix)
  kmax <- max(map_int(quad$vals, nrow))
  rp <- sapply(PRED_VARS, function(v) {
    M <- sapply(quad$vals, function(d) c(d[[v]], rep(NA, kmax - nrow(d))))
    s <- summarise_columns(matrix(M, kmax)); colnames(s) <- paste0(v, "_", PRED_STATS); s }, simplify = FALSE)
  rp <- as_tibble(do.call(cbind, rp)) %>% mutate(quadrant_key = quad$quadrant_key)
  j <- tr %>% select(quadrant_key, all_of(PRED_NAMES), ndvi_n)
  cmp <- function(r) { x <- left_join(j, r, by = "quadrant_key", suffix = c("", ".new"))
    stopifnot(nrow(x) == 200, !anyNA(x[[paste0(PRED_NAMES[1], ".new")]]))
    sapply(PRED_NAMES, function(p) max(abs(x[[p]] - x[[paste0(p, ".new")]]))) }
  dT <- cmp(rt); dP <- cmp(rp)
  nn <- left_join(j, rt, by = "quadrant_key", suffix = c("", ".new"))
  cat(sprintf("c2. rebuilt 200 training rows from %s; pixel counts equal the table's ndvi_n in %d of 200 rows\n",
              normalizePath("raw_data/drone_sitched/ortho.tif"), sum(nn$ndvi_n == nn$ndvi_n.new)))
  cat(sprintf("    training's own summary code  vs table: max abs diff over the 20 predictors %.2e\n", max(dT)))
  cat(sprintf("    build-cover-map summariser   vs table: max abs diff over the 20 predictors %.2e\n", max(dP)))
  if (max(dT) > 1e-9) { cat("    per predictor (training code):\n"); print(signif(dT, 3)) }
  # which quantile types reproduce the table's q1 / q3?
  ty <- sapply(1:9, function(tp) {
    q <- quad %>% select(quadrant_key, vals) %>% unnest(vals) %>% group_by(quadrant_key) %>%
      summarize(across(c(hue, saturation, value, ndvi), list(q1 = ~ quantile(.x, .25, type = tp), q3 = ~ quantile(.x, .75, type = tp))))
    x <- left_join(j, q, by = "quadrant_key", suffix = c("", ".new"))
    max(sapply(grep("_q[13]$", PRED_NAMES, value = TRUE), function(p) max(abs(x[[p]] - x[[paste0(p, ".new")]]))))
  })
  cat("    max abs diff of q1/q3 vs table for quantile type 1..9:\n"); print(setNames(signif(ty, 3), paste0("type", 1:9)))
}
cat("\ndone\n")
