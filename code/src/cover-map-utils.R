# Helpers shared by build-cover-map.R and check-cover-map.R (written 2026-12-08).
#
# The per-cell predictors must be defined exactly as in the training set
# (code/src/create-multinomial-training-set.R):
#   * pixels: raw_data/drone_sitched/ortho.tif (line 9), 6 UInt16 bands ortho_1..ortho_6
#   * HSV: add_hsv() (line 54; code/src/spatial-utils.R:38-43): R,G,B = bands 3,2,1, each times
#     (2^8-1)/(2^14-1) = 255/16383, then terra::colorize(to = "hsv"); hue, saturation, value on 0-1
#   * NDVI: add_ndvi() (line 55; spatial-utils.R:32-36): (band5 - band3) / (band5 + band3)
#   * a pixel is used only if none of its 10 layers is NA (values(dataframe = TRUE, na.rm = TRUE),
#     line 112), so a pixel with NaN NDVI (band3 + band5 == 0) is dropped from all four variables
#   * per-unit summaries (lines 166-173): mean(na.rm), sd(na.rm) (n - 1 denominator),
#     median(na.rm), quantile(.x, 0.25 / 0.75, na.rm = TRUE) -- R's default type 7
# For the map we add one rule the training set never needed: 65535 in a band is the mosaic's fill
# value (no nodata flag is set in the file), so such pixels are treated as missing. In this ortho
# the fill is always 65535 in all six bands at once, and no training pixel is anywhere near 65535.

FILL_VALUE <- 65535
PRED_VARS  <- c("hue", "saturation", "value", "ndvi")
PRED_STATS <- c("mean", "sd", "median", "q1", "q3")
PRED_NAMES <- as.vector(t(outer(PRED_VARS, PRED_STATS, paste, sep = "_")))   # hue_mean, hue_sd, ...

# Summaries of each column of a k x n matrix, NA = no pixel. Returns n x 5 (mean, sd, median, q1, q3).
# Vectorised equivalent of mean / sd / median / quantile(type = 7) with na.rm = TRUE, written out so
# that millions of cells can be done without a per-cell R call. Columns with no values give NA;
# sd needs at least 2 values (as sd() does).
summarise_columns <- function(M) {
  k <- nrow(M); n <- ncol(M)
  cnt <- colSums(!is.na(M))
  mu  <- colSums(M, na.rm = TRUE) / cnt
  mu  <- mu + colSums(M - rep(mu, each = k), na.rm = TRUE) / cnt      # second pass, as mean.default does
  sdv <- sqrt(colSums((M - rep(mu, each = k))^2, na.rm = TRUE) / (cnt - 1))
  sdv[cnt < 2] <- NA
  # sort within each column, NA last
  o <- order(rep.int(seq_len(n), rep.int(k, n)), as.vector(M), method = "radix", na.last = TRUE)
  S <- matrix(as.vector(M)[o], k, n)
  cc <- pmax(cnt, 1L)                                                  # dummy index for empty columns
  j  <- seq_len(n)
  q7 <- function(p) {                                                  # stats:::quantile.default, type 7
    index <- 1 + (cc - 1) * p
    lo <- floor(index); hi <- ceiling(index)
    xl <- S[cbind(lo, j)]; xh <- S[cbind(hi, j)]
    q <- xl
    i <- which(index > lo & xh != xl)
    h <- (index - lo)[i]
    q[i] <- (1 - h) * xl[i] + h * xh[i]
    q
  }
  half <- (cc + 1L) %/% 2L                                             # stats::median.default
  med  <- S[cbind(half, j)]
  ev   <- which(cc %% 2L == 0L)
  med[ev] <- (S[cbind(half[ev], ev)] + S[cbind(half[ev] + 1L, ev)]) / 2
  out <- cbind(mean = mu, sd = sdv, median = med, q1 = q7(0.25), q3 = q7(0.75))
  out[cnt == 0, ] <- NA
  out
}

# x: values of a (f*nr) x (f*nc) pixel window in terra's cell order (row by row).
# Returns a (f*f) x (nr*nc) matrix: column = output cell (row by row), rows = its f*f pixels.
block_to_cells <- function(x, nr, nc, f) {
  stopifnot(length(x) == f * f * nr * nc)
  a <- array(x, dim = c(f, nc, f, nr))                                 # [pixel col in cell, cell col, pixel row in cell, cell row]
  matrix(aperm(a, c(1, 3, 2, 4)), f * f, nc * nr)
}

# w: SpatRaster with the 6 ortho bands, dimensions a multiple of f.
# Returns a (cells x 21) matrix: the 20 predictors (PRED_NAMES order) and n_valid.
# Cells with fewer than min_valid usable pixels get NA predictors.
compute_cell_predictors <- function(w, f, min_valid) {
  nr <- nrow(w) %/% f; nc <- ncol(w) %/% f
  stopifnot(nlyr(w) == 6, nrow(w) == f * nr, ncol(w) == f * nc)
  fe <- add_ndvi(add_hsv(w))                    # same functions and order as the training script (lines 54-55)
  v  <- terra::values(fe, mat = TRUE)
  stopifnot(identical(colnames(v)[7:10], c("hue", "saturation", "value", "ndvi")))
  valid <- rowSums(v[, 1:6, drop = FALSE] == FILL_VALUE) == 0 & !is.na(rowSums(v))
  n_valid <- colSums(block_to_cells(valid, nr, nc, f))
  out <- matrix(NA_real_, nr * nc, length(PRED_NAMES) + 1, dimnames = list(NULL, c(PRED_NAMES, "n_valid")))
  for (vn in PRED_VARS) {
    x <- v[, vn]; x[!valid] <- NA
    s <- summarise_columns(block_to_cells(x, nr, nc, f))
    out[, paste0(vn, "_", PRED_STATS)] <- s[, PRED_STATS]
  }
  out[n_valid < min_valid, PRED_NAMES] <- NA
  out[, "n_valid"] <- n_valid
  out
}

# ---- the two coverage models. X: matrix with columns named by the predictors. Returns n x 3.
predict_original <- function(m, X) {
  nd <- tibble::as_tibble(as.data.frame(X[, m$predictors, drop = FALSE]))
  nd$quadrant_key <- NA_character_                    # the prepped recipe insists on it, then removes it
  b <- recipes::bake(m$recipe, new_data = nd)
  bn <- rownames(m$glmnet$beta[[1]])                  # glmnet's own column order
  xb <- as.matrix(b[, bn])
  # glmnet's lambda interpolation warns "collapsing to unique 'x' values" because the grid runs to
  # 1e-20; best_lambda is a grid value, so the result is the exact fit at that lambda (check-cover-map.R tests this).
  p <- withCallingHandlers(
    predict(m$glmnet, newx = xb, s = m$best_lambda, type = "response"),
    warning = function(w) if (grepl("collapsing to unique", conditionMessage(w))) invokeRestart("muffleWarning"))
  p[, c("dead", "grass", "sand"), 1, drop = TRUE] |> matrix(ncol = 3, dimnames = list(NULL, c("dead", "grass", "sand")))
}

predict_grouped <- function(m, X) {
  pr <- m$predictors
  xs <- scale(X[, pr, drop = FALSE], center = m$center[pr], scale = m$scale[pr])
  stopifnot(identical(rownames(m$glmnet$beta[[1]]), pr))
  p <- predict(m$glmnet, newx = xs, s = m$lambda_min, type = "response")
  p[, c("dead", "grass", "sand"), 1, drop = TRUE] |> matrix(ncol = 3, dimnames = list(NULL, c("dead", "grass", "sand")))
}
