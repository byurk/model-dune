# Alternative tuning and assessment of the coverage model (multinomial lasso), written 2026-12-08
# for comparison with the paper's original in code/src/fit-coverage-model.R. The original script
# and its artifact (outputs/coverage_model_final.rds) are not touched by this one.
#
# What is the same as the original: the 200 quarter-quadrats, the 20 NDVI + HSV predictors, the
# model (multinomial lasso, glmnet), predictors standardized with training-set means and SDs, and
# the error measure (root mean squared distance between observed and predicted compositions).
#
# What is different:
#   1. Whole quadrats are held out together, in tuning and in testing (the original treats the
#      four quarters of a quadrat as independent rows).
#   2. Nested cross-validation replaces the single 148/52 split and the 30 bootstraps: an inner
#      loop chooses lambda, an outer loop of held-out quadrats measures error.
#   3. glmnet builds the lambda path from the data (the original grid is 10^0 ... 10^-20).
#   4. Each quarter-quadrat gets equal weight (the original passes pixel counts, which weights a
#      quarter-quadrat by how many photo pixels it had; see scheme "E" for that version).
#   5. The selection rule is fixed in advance: PRIMARY = lambda minimizing inner-CV error.
#      The one-standard-error choice is carried along and reported as a sensitivity check.
#
# Run from the project root:  Rscript code/src/fit-coverage-model-grouped.R
# Output: outputs/coverage_model_grouped.rds and outputs/coverage_model_grouped/*.csv
suppressMessages({library(tidyverse); library(glmnet); library(sf); library(parallel)})
CORES   <- as.integer(Sys.getenv("CORES", "12"))
OUT_REP <- as.integer(Sys.getenv("OUT_REP", "10"))   # repeats of the outer 10-fold loop
IN_REP  <- as.integer(Sys.getenv("IN_REP", "3"))     # repeats of the inner 10-fold loop
K       <- 10
dir.create("outputs/coverage_model_grouped", recursive = TRUE, showWarnings = FALSE)

# ---------------------------------------------------------------- data
raw <- readRDS("clean_data/quad-data-xgb_model_final.rds") %>%
  mutate(quadrat = as.integer(str_extract(quadrant_key, "^\\d+")))
resp <- c("dead", "grass", "sand")
# the paper's 20 predictors: same six exclusions as fit-coverage-model.R
P20 <- raw %>% select(-starts_with("ortho_6"), -ends_with("_n"), -matches("_p\\d$"),
                      -starts_with("ortho"), -ends_with("_min"), -ends_with("_max")) %>%
  select(-quadrant_key, -quadrat, -all_of(resp)) %>% names()
# every candidate except pixel counts and thermal, for the predictor-choice check (scheme C)
PALL <- raw %>% select(-starts_with("ortho_6"), -ends_with("_n")) %>%
  select(-quadrant_key, -quadrat, -all_of(resp)) %>% names()
PALL <- PALL[map_lgl(PALL, ~ is.numeric(raw[[.x]]) && all(is.finite(raw[[.x]])) && sd(raw[[.x]]) > 0)]
stopifnot(length(P20) == 20, nrow(raw) == 200, n_distinct(raw$quadrat) == 50)

# Spatial blocks of quadrats from their surveyed positions (centre corner of each quadrat).
# Quadrat numbers do not define clusters: consecutive fives span 11 to 144 m and quadrats from
# different fives lie as close as 4 m. Single-linkage grouping gives 10 blocks such that every
# quadrat is at least 44.8 m from any quadrat in another block (largest link inside a block: 34.5 m).
ctr <- st_read("raw_data/drone_sitched/coord_layer.shp", quiet = TRUE) %>% filter(corner == "c")
xy  <- st_coordinates(ctr); rownames(xy) <- ctr$id
hc  <- hclust(dist(xy), method = "single")
clus <- tibble(quadrat = as.integer(rownames(xy)), cluster = cutree(hc, k = 10), x = xy[, 1], y = xy[, 2])
gap <- sort(hc$height, decreasing = TRUE)
cat(sprintf("spatial blocks: quadrats per block %s; smallest gap between blocks %.1f m, largest link within %.1f m\n",
            paste(table(clus$cluster), collapse = " "), gap[9], gap[10]))
stopifnot(!anyDuplicated(clus$quadrat), setequal(clus$quadrat, raw$quadrat), !anyDuplicated(raw$quadrant_key))
raw <- raw %>% left_join(clus, by = "quadrat")
stopifnot(nrow(raw) == 200, !anyNA(raw$cluster), n_distinct(raw$cluster) == 10)
write_csv(clus, "outputs/coverage_model_grouped/quadrat_clusters.csv")

Yc <- as.matrix(raw[, resp]); Yp <- Yc / rowSums(Yc)       # counts, and proportions (rows sum to 1)

# ---------------------------------------------------------------- building blocks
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
tune <- function(X, Y, Yobs, g, k = K, reps = IN_REP) {
  full <- fit_path(X, Y); lam <- full$g$lambda               # glmnet's own path on all training rows
  curves <- map(seq_len(reps), function(r) {
    fold <- group_folds(g, k)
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
       lambda_1se = max(lam[cv$mse <= cv$mse[i] + cv$se[i]]))
}
n_pred <- function(f, s) { cf <- coef(f$g, s = s); sum(Reduce(`|`, lapply(cf, function(z) as.matrix(z)[-1, 1] != 0))) }

# Nested CV. unit = the grouping held out together ("row" means no grouping).
nested <- function(label, preds, unit, Y = Yp, reps = OUT_REP) {
  X <- as.matrix(raw[, preds])
  g <- switch(unit, row = seq_len(nrow(raw)), quadrat = raw$quadrat, cluster = raw$cluster)
  if (unit == "cluster") reps <- 1                           # 10 blocks: leave one out, once
  jobs <- do.call(rbind, lapply(seq_len(reps), function(r) {
    set.seed(5000 + r); data.frame(rep = r, row = seq_len(nrow(raw)), fold = group_folds(g, K)) }))
  todo <- unique(jobs[, c("rep", "fold")])
  res <- mclapply(seq_len(nrow(todo)), function(i) {
    set.seed(9000 + 100 * todo$rep[i] + todo$fold[i])
    te <- jobs$row[jobs$rep == todo$rep[i] & jobs$fold == todo$fold[i]]; tr <- setdiff(seq_len(nrow(raw)), te)
    t <- tune(X[tr, , drop = FALSE], Y[tr, , drop = FALSE], Yp[tr, , drop = FALSE], g[tr],
              k = if (unit == "cluster") 9 else K, reps = if (unit == "cluster") 1 else IN_REP)
    s <- c(t$lambda_min, t$lambda_1se); p <- pred_path(t$fit, X[te, , drop = FALSE], s)
    base <- matrix(colMeans(Yp[tr, ]), length(te), 3, byrow = TRUE)
    tibble(label = label, rep = todo$rep[i], fold = todo$fold[i], row = te,
           lambda_min = s[1], lambda_1se = s[2], npred_min = n_pred(t$fit, s[1]), npred_1se = n_pred(t$fit, s[2]),
           obs_dead = Yp[te, 1], obs_grass = Yp[te, 2], obs_sand = Yp[te, 3],
           min_dead = p[, 1, 1], min_grass = p[, 2, 1], min_sand = p[, 3, 1],
           se_dead = p[, 1, 2], se_grass = p[, 2, 2], se_sand = p[, 3, 2],
           base_dead = base[, 1], base_grass = base[, 2], base_sand = base[, 3])
  }, mc.cores = CORES)
  # A failed fold must stop the run: dropping it could flatter the score (review, 2026-12-08).
  bad <- !map_lgl(res, is_tibble)
  if (any(bad)) stop(label, ": ", sum(bad), " outer folds failed: ", paste(unique(map_chr(res[bad], ~ as.character(.x)[1])), collapse = "; "))
  out <- bind_rows(res)
  stopifnot(all(count(out, rep, row)$n == 1), all(count(out, rep)$n == nrow(raw)))   # one prediction per row per repeat
  stopifnot(all(map_lgl(seq_len(nrow(todo)), function(i) {                           # held-out groups never in training
    te <- jobs$row[jobs$rep == todo$rep[i] & jobs$fold == todo$fold[i]]
    length(intersect(g[te], g[-te])) == 0 })))
  out
}

# ---------------------------------------------------------------- check on how glmnet treats counts
w <- rowSums(Yc)
c1 <- coef(glmnet(scale(as.matrix(raw[, P20])), Yc, family = "multinomial", lambda = 0.0025, standardize = FALSE))
c2 <- coef(glmnet(scale(as.matrix(raw[, P20])), Yp, family = "multinomial", lambda = 0.0025, standardize = FALSE, weights = w))
cat(sprintf("counts as response = proportions weighted by pixel count: max coefficient difference %.2g\n",
            max(abs(unlist(map2(c1, c2, ~ as.matrix(.x - .y)))))))
cat(sprintf("pixel counts per quarter-quadrat range from %d to %d\n", min(w), max(w)))

# ---------------------------------------------------------------- the runs
t0 <- Sys.time()
runs <- bind_rows(
  nested("A  20 predictors, whole quadrats held out (primary)",  P20,  "quadrat"),
  nested("B  20 predictors, whole spatial blocks held out",      P20,  "cluster"),
  nested("C  all candidate predictors, whole quadrats held out", PALL, "quadrat"),
  nested("D  20 predictors, rows treated as independent",        P20,  "row"),
  nested("E  as A, but weighted by pixel count (counts as response)", P20, "quadrat", Y = Yc))
cat("nested CV took", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")
saveRDS(runs, "outputs/coverage_model_grouped/nested_cv_predictions.rds")

# RMSE pooled over all rows within a repeat, then mean and SD across repeats
rm3 <- function(d, pre) sqrt(mean((d$obs_dead - d[[paste0(pre, "_dead")]])^2 + (d$obs_grass - d[[paste0(pre, "_grass")]])^2 +
                                  (d$obs_sand - d[[paste0(pre, "_sand")]])^2))
rm1 <- function(d, pre, cl) sqrt(mean((d[[paste0("obs_", cl)]] - d[[paste0(pre, "_", cl)]])^2))
by_rep <- runs %>% group_by(label, rep) %>% group_modify(~ tibble(
  n = nrow(.x), rmse_min = rm3(.x, "min"), rmse_1se = rm3(.x, "se"), rmse_baseline = rm3(.x, "base"),
  dead = rm1(.x, "min", "dead"), live = rm1(.x, "min", "grass"), sand = rm1(.x, "min", "sand"),
  lambda_min = median(.x$lambda_min), lambda_1se = median(.x$lambda_1se),
  npred_min = median(.x$npred_min), npred_1se = median(.x$npred_1se))) %>% ungroup()
by_fold <- runs %>% group_by(label, rep, fold) %>% group_modify(~ tibble(rmse_min = rm3(.x, "min"))) %>%
  group_by(label) %>% summarise(fold_sd = sd(rmse_min), fold_min = min(rmse_min), fold_max = max(rmse_min))
summ <- by_rep %>% group_by(label) %>% summarise(repeats = n(), rows = mean(n),
  rmse_min = mean(rmse_min), sd_across_repeats = sd(by_rep$rmse_min[by_rep$label == label[1]]),
  rmse_1se = mean(rmse_1se), baseline = mean(rmse_baseline), dead = mean(dead), live = mean(live), sand = mean(sand),
  lambda_min = median(lambda_min), lambda_1se = median(lambda_1se),
  npred_min = median(npred_min), npred_1se = median(npred_1se)) %>% left_join(by_fold, by = "label")
write_csv(summ, "outputs/coverage_model_grouped/nested_cv_summary.csv")
print(as.data.frame(summ), digits = 3)

# ---------------------------------------------------------------- final model: all 200 rows
set.seed(20261208)
X <- as.matrix(raw[, P20])
final <- tune(X, Yp, Yp, raw$quadrat, k = K, reps = 20)
write_csv(final$cv %>% mutate(rmse = sqrt(mse)), "outputs/coverage_model_grouped/final_cv_curve.csv")
coef_tab <- function(s) { cf <- coef(final$fit$g, s = s)
  tibble(predictor = rownames(cf[[1]]), dead = as.numeric(cf$dead), grass = as.numeric(cf$grass), sand = as.numeric(cf$sand)) %>%
    filter(predictor == "(Intercept)" | dead != 0 | grass != 0 | sand != 0) }
write_csv(coef_tab(final$lambda_min), "outputs/coverage_model_grouped/final_coefficients_min.csv")
write_csv(coef_tab(final$lambda_1se), "outputs/coverage_model_grouped/final_coefficients_1se.csv")
cat(sprintf("final model: lambda_min = %.6f (%d predictors), lambda_1se = %.6f (%d predictors)\n",
            final$lambda_min, n_pred(final$fit, final$lambda_min), final$lambda_1se, n_pred(final$fit, final$lambda_1se)))

# how different are its predictions from the original model's, on the same 200 rows?
orig <- readRDS("outputs/coverage_model_final.rds")
suppressMessages(library(recipes))
xo <- bake(orig$recipe, new_data = raw %>% select(all_of(c("quadrant_key", resp, P20)))) %>% select(-all_of(resp)) %>% as.matrix()
po <- suppressWarnings(predict(orig$glmnet, newx = xo, s = orig$best_lambda, type = "response"))[, , 1]
pn <- pred_path(final$fit, X, final$lambda_min)[, , 1]
cmp <- tibble(quadrant_key = raw$quadrant_key, obs_dead = Yp[, 1], obs_grass = Yp[, 2], obs_sand = Yp[, 3],
              orig_dead = po[, 1], orig_grass = po[, 2], orig_sand = po[, 3],
              new_dead = pn[, 1], new_grass = pn[, 2], new_sand = pn[, 3])
write_csv(cmp, "outputs/coverage_model_grouped/original_vs_new_predictions.csv")
cat(sprintf("original vs new predictions on the 200 rows: RMS difference %.4f, largest difference in any class %.3f\n",
            sqrt(mean(rowSums((po - pn)^2))), max(abs(po - pn))))
co <- suppressWarnings(coef(orig$glmnet, s = orig$best_lambda))
write_csv(tibble(predictor = rownames(co[[1]]), dead = as.numeric(co$dead), grass = as.numeric(co$grass),
                 sand = as.numeric(co$sand)) %>%
            filter(predictor == "(Intercept)" | dead != 0 | grass != 0 | sand != 0),
          "outputs/coverage_model_grouped/original_coefficients.csv")

saveRDS(list(glmnet = final$fit$g, center = final$fit$ctr, scale = final$fit$scl, predictors = P20,
             lambda_min = final$lambda_min, lambda_1se = final$lambda_1se, primary = "lambda_min",
             cv_curve = final$cv, nested_cv_summary = summ, seed = 20261208,
             source = "code/src/fit-coverage-model-grouped.R",
             note = "Alternative to outputs/coverage_model_final.rds (the paper's original), for comparison. Predict with: predict(glmnet, newx = scale(X[, predictors], center, scale), s = lambda_min, type = 'response')."),
        "outputs/coverage_model_grouped.rds")
cat("saved outputs/coverage_model_grouped.rds\n")
