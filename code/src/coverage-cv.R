# One repeat configuration for the grouped coverage fit, and the building blocks of that fit
# (moved here unchanged from fit-coverage-model-grouped.R on 2026-12-13 so that checks can call
# them). Sourced by fit-coverage-model-grouped.R, spatial-uncertainty.R and code/src/tests/.
#
# Why (review of 2026-12-13): the fit defaulted to 10 outer repeats, the published run used 20 via
# OUT_REP=20, the final all-data tuning hard-coded 20, and spatial-uncertainty.R checked for a typed
# 20. Now the counts and seeds live in cv_config(), are saved with the fit as cv_config.json
# (with the fold IDs in cv_folds.csv, final_folds.csv and cv_inner_folds.rds), and downstream
# scripts check completeness against the saved file.
#
# Defaults = the published run of 2026-12-08 (outputs/coverage_model_grouped/run.log,
# nested_cv_summary.csv: 20 repeats for schemes A, C, D, E and 1 for B). The inner count (3) and
# the final count (20) were the script's values at that commit (9be2153); code/src/tests/
# test-cv-config.R reproduces one published outer fold and the published final model with them.

cv_config <- function(env = TRUE) {
  cfg <- list(
    outer_folds = 10L,          # K: outer folds of quadrats (schemes A, C, D, E)
    outer_repeats = 20L,        # repeats of the outer K-fold loop (published: OUT_REP=20)
    inner_folds = 10L,          # inner folds used to choose lambda
    inner_repeats = 3L,         # repeats of the inner loop (published: IN_REP default 3)
    block_inner_folds = 9L,     # scheme B: 10 blocks left out one at a time, lambda by 9-fold block CV
    block_inner_repeats = 1L,
    block_outer_repeats = 1L,
    final_folds = 10L,          # final all-data tuning (was hard-coded reps = 20)
    final_repeats = 20L,
    seeds = list(outer_folds_base = 5000L, outer_tuning_base = 9000L, final = 20261208L),
    seed_rules = c(outer_folds = "set.seed(outer_folds_base + rep) before drawing repeat rep's outer folds",
                   outer_tuning = "set.seed(outer_tuning_base + 100 * rep + fold) before tuning inside outer fold (rep, fold)",
                   final = "set.seed(final) before the final all-data tuning"))
  if (env) {                    # overrides, for short test runs only
    if (nzchar(Sys.getenv("OUT_REP")))   cfg$outer_repeats <- as.integer(Sys.getenv("OUT_REP"))
    if (nzchar(Sys.getenv("IN_REP")))    cfg$inner_repeats <- as.integer(Sys.getenv("IN_REP"))
    if (nzchar(Sys.getenv("FINAL_REP"))) cfg$final_repeats <- as.integer(Sys.getenv("FINAL_REP"))
  }
  stopifnot(cfg$outer_repeats >= 1, cfg$inner_repeats >= 1, cfg$final_repeats >= 1)
  cfg
}

# The schemes the fit runs: letter, unit held out, and how many outer repeats that implies.
cv_schemes <- function(cfg) {
  data.frame(scheme = c("A", "B", "C", "D", "E"),
             unit = c("quadrat", "cluster", "quadrat", "row", "quadrat"),
             repeats = c(cfg$outer_repeats, cfg$block_outer_repeats, cfg$outer_repeats, cfg$outer_repeats, cfg$outer_repeats))
}

write_cv_config <- function(cfg, dir, extra = list()) {
  x <- c(cfg, list(schemes = cv_schemes(cfg)), extra)
  jsonlite::write_json(x, file.path(dir, "cv_config.json"), auto_unbox = TRUE, digits = NA, pretty = TRUE)
}

# Read the configuration saved with a fit. Fits made before 2026-12-13 saved none; for those the
# repeat counts are taken from the saved nested_cv_summary.csv (its `repeats` column), and the
# inner and final counts are reported as not recorded.
read_cv_config <- function(dir) {
  f <- file.path(dir, "cv_config.json"); s <- file.path(dir, "nested_cv_summary.csv")
  summ <- if (file.exists(s)) utils::read.csv(s, stringsAsFactors = FALSE) else NULL
  if (file.exists(f)) {
    cfg <- jsonlite::fromJSON(f)
    cfg$schemes <- as.data.frame(cfg$schemes)
    cfg$source <- f
  } else {
    if (is.null(summ)) stop(dir, ": neither cv_config.json nor nested_cv_summary.csv")
    message(dir, ": no cv_config.json (fit made before 2026-12-13); repeat counts read from nested_cv_summary.csv")
    sch <- data.frame(scheme = substr(summ$label, 1, 1), unit = NA_character_, repeats = as.integer(summ$repeats))
    cfg <- list(outer_repeats = sch$repeats[sch$scheme == "A"], inner_repeats = NA_integer_, final_repeats = NA_integer_,
                schemes = sch, source = s)
  }
  if (!is.null(summ)) {                       # the summary written by the same run must agree
    rs <- setNames(as.integer(summ$repeats), substr(summ$label, 1, 1))
    cs <- setNames(as.integer(cfg$schemes$repeats), cfg$schemes$scheme)
    if (!setequal(names(rs), names(cs)) || any(rs[names(cs)] != cs))
      stop(dir, ": repeat counts in the configuration (", paste(names(cs), cs, collapse = ", "),
           ") disagree with nested_cv_summary.csv (", paste(names(rs), rs, collapse = ", "), ")")
  }
  cfg
}

# Completeness of the saved out-of-fold predictions against the configuration: every scheme has
# exactly repeats 1..R, one prediction per row per repeat, and (if fold IDs were saved) the same
# fold for every (scheme, repeat, row) as recorded.
check_cv_complete <- function(cv, cfg, n_rows, folds = NULL) {
  sch <- cfg$schemes
  got <- unique(substr(cv$label, 1, 1))
  if (!setequal(got, sch$scheme)) stop("schemes in the predictions (", paste(sort(got), collapse = ""),
                                       ") differ from the configuration (", paste(sort(sch$scheme), collapse = ""), ")")
  for (k in seq_len(nrow(sch))) {
    x <- cv[substr(cv$label, 1, 1) == sch$scheme[k], ]
    R <- sch$repeats[k]
    if (!setequal(unique(x$rep), seq_len(R)))
      stop("scheme ", sch$scheme[k], ": repeats ", paste(sort(unique(x$rep)), collapse = ","), " found, configuration says 1..", R)
    if (nrow(x) != n_rows * R || anyDuplicated(x[, c("rep", "row")]) || !all(x$row %in% seq_len(n_rows)))
      stop("scheme ", sch$scheme[k], ": ", nrow(x), " predictions, expected one per row per repeat (", n_rows * R, ")")
  }
  if (!is.null(folds)) {
    key <- function(d) paste(substr(d$label, 1, 1), d$rep, d$row)
    m <- match(key(cv), key(folds))
    if (anyNA(m) || nrow(folds) != nrow(cv) || any(folds$fold[m] != cv$fold))
      stop("held-out folds in the predictions differ from the saved fold IDs (cv_folds.csv)")
  }
  invisible(TRUE)
}
read_cv_folds <- function(dir) {
  f <- file.path(dir, "cv_folds.csv")
  if (file.exists(f)) utils::read.csv(f, stringsAsFactors = FALSE) else NULL
}

# ---------------------------------------------------------------- building blocks of the fit
# (unchanged from fit-coverage-model-grouped.R at 9be2153, except that tune() takes k and reps
# explicitly and also returns the inner fold IDs it drew; the random draws are the same.)
# Standardize with the training rows' means and SDs, fit the lasso path, predict compositions.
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
# K folds of whole groups; each group's rows stay together
group_folds <- function(g, k) { u <- unique(g); k <- min(k, length(u))
  f <- sample(rep_len(seq_len(k), length(u))); f[match(g, u)] }

# Choose lambda on a training set by repeated grouped CV. Returns the path, the CV curve and
# the two candidate choices. `se` is the fold-to-fold standard error, used only as the tolerance
# for the simpler one-SE choice; it is not an uncertainty interval for map error.
tune <- function(X, Y, Yobs, g, k, reps) {
  full <- fit_path(X, Y); lam <- full$g$lambda               # glmnet's own path on all training rows
  folds <- matrix(NA_integer_, nrow(X), reps)
  curves <- map(seq_len(reps), function(r) {
    fold <- group_folds(g, k)
    folds[, r] <<- fold
    m <- sapply(sort(unique(fold)), function(j) {            # lambdas x folds: mean squared distance
      f <- fit_path(X[fold != j, , drop = FALSE], Y[fold != j, , drop = FALSE], lambda = lam)
      colMeans(sqdist(Yobs[fold == j, , drop = FALSE], pred_path(f, X[fold == j, , drop = FALSE], lam)))
    })
    # Folds can differ in size (45 quadrats in 10 folds gives fours and fives), so weight each
    # fold's error by its rows: every quarter-quadrat then counts equally (review, 2026-12-08).
    w <- as.numeric(table(fold)) / length(fold)
    tibble(mean = as.numeric(m %*% w), se = apply(m, 1, sd) / sqrt(ncol(m)))
  })
  cv <- tibble(lambda = lam, mse = rowMeans(sapply(curves, `[[`, "mean")),
               se = rowMeans(sapply(curves, `[[`, "se")))
  i <- which.min(cv$mse)
  list(fit = full, cv = cv, lambda_min = lam[i],
       lambda_1se = max(lam[cv$mse <= cv$mse[i] + cv$se[i]]), folds = folds)
}
n_pred <- function(f, s) { cf <- coef(f$g, s = s); sum(Reduce(`|`, lapply(cf, function(z) as.matrix(z)[-1, 1] != 0))) }
