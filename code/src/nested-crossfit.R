# Nested cross-fit evaluation of the two-stage cover model (written 2026-12-13).
#
# Why: the published spatial-block score (scheme B of fit-coverage-model-grouped.R, RMSE 0.179)
# holds out blocks of quadrats at stage 2 only. The stage-1 pixel classifier that produced every
# "observed" quarter-quadrat fraction was trained on polygons from all 50 photographs, so the held-out
# quadrats were not held out of stage 1. This script closes that leak, following the design agreed in
# krebsbach_et_al_master/astra_6_3_review_Dec_2027.md (Astra's reply, section 1, and the closing note).
#
# For each of the 10 spatial blocks b (outputs/coverage_model_grouped/quadrat_clusters.csv):
#   1. Block b is held out before anything is fitted: its photographs' polygons and quarter-quadrats.
#   2. The outer-training photographs are split into K_PHOTO folds of whole photographs. Each fold's
#      photographs are classified by a pixel classifier fitted on the other folds' polygons; their
#      quarter fractions (cross-fitted) are the stage-2 target. The coverage lasso is tuned and fitted
#      on the outer-training quarter-quadrats exactly as scheme B's inner loop (20 predictors, equal
#      weight per quarter-quadrat, 9 inner folds = the other blocks, minimum-error lambda, same seed).
#   3. A pixel classifier fitted on all outer-training photographs classifies block b's photographs;
#      those fractions are block b's reference. The step-2 model predicts block b and is scored.
# The classifier specification (14 features, hyperparameters, recipe) is the saved one in
# outputs/xgb_model_final.rds, chosen earlier using all photographs (a stated limitation). Refits
# follow check-pixel-model-by-photo.R: same pixel sample (1,000 per polygon, seed 8675309), same recipe
# (re-prepped on each training set), same parsnip spec with only nthread changed.
#
# Quarter fractions are counted over every photo pixel whose centre lies in the quarter polygon, the
# same cells as create-multinomial-training-set.R (checked: the cached cells and the saved classifier
# reproduce the stored counts exactly). Each photograph's 14 features at those cells are extracted once
# into outputs/coverage_model_crossfit/feature_cache/ and reused by every classifier.
#
# Run from the repo root (renv):
#   OMP_THREAD_LIMIT=2 nice -n 10 /opt/R/4.3.2/bin/Rscript code/src/nested-crossfit.R
# Environment: THREADS (2), K_PHOTO (10), BLOCKS (e.g. "5" or "1,2"; default all ten),
#   TREES (default: the saved spec, 1000; a smaller value is for plumbing tests only and writes to a
#   separate folder), MODE = "run" (default) or "summary" (tables from finished blocks only).
# Resumable: finished (block, fold) classifications and finished blocks are kept and not redone.
suppressMessages({library(tidyverse); library(tidymodels); library(glmnet); library(terra); library(sf)})
suppressMessages(source("code/src/spatial-utils.R"))
options(warn = 1)

THREADS <- as.integer(Sys.getenv("THREADS", "2"))
K_PHOTO <- as.integer(Sys.getenv("K_PHOTO", "10"))
TREES   <- Sys.getenv("TREES", "")
MODE    <- Sys.getenv("MODE", "run")
BLOCKS  <- Sys.getenv("BLOCKS", "")
SEED_PIX   <- 8675309    # pixel sample, as ground-based-model-final.qmd and check-pixel-model-by-photo.R
SEED_FOLDS <- 20261213   # photo folds inside block b: set.seed(SEED_FOLDS + b)
SEED_FIT   <- 1000000    # classifier fit k of block b: set.seed(SEED_FIT + 1000 * b + k), k = 0 is the reference fit
CLASSES <- c("dead vegetation", "live vegetation", "sand")   # factor codes 1, 2, 3 = dead, grass, sand
RESP <- c("dead", "grass", "sand")

OUT_ROOT <- "outputs/coverage_model_crossfit"
OUT <- if (TREES == "") OUT_ROOT else file.path(OUT_ROOT, paste0("test_trees", TREES))
CACHE <- file.path(OUT_ROOT, "feature_cache")                # shared by real and test runs
dir.create(file.path(OUT, "blocks"), recursive = TRUE, showWarnings = FALSE)
dir.create(CACHE, recursive = TRUE, showWarnings = FALSE)
stamp <- function(...) { cat(format(Sys.time(), "%F %T"), ..., "\n"); flush(stdout()) }
mins <- function(t0) round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 2)
save_atomic <- function(x, path) { tmp <- paste0(path, ".tmp"); saveRDS(x, tmp, compress = FALSE)
  stopifnot(file.rename(tmp, path)) }

# ------------------------------------------------------------------ data shared by all blocks
raw <- readRDS("clean_data/quad-data-xgb_model_final.rds") %>%
  mutate(quadrat = as.integer(str_extract(quadrant_key, "^\\d+")))
P20 <- raw %>% select(-starts_with("ortho_6"), -ends_with("_n"), -matches("_p\\d$"),
                      -starts_with("ortho"), -ends_with("_min"), -ends_with("_max")) %>%
  select(-quadrant_key, -quadrat, -all_of(RESP)) %>% names()
clus <- read_csv("outputs/coverage_model_grouped/quadrat_clusters.csv", show_col_types = FALSE) %>%
  select(quadrat, cluster)
stopifnot(length(P20) == 20, nrow(raw) == 200, n_distinct(raw$quadrat) == 50, !anyDuplicated(raw$quadrant_key),
          setequal(clus$quadrat, 34:83), !anyDuplicated(clus$quadrat), setequal(raw$quadrat, 34:83))
raw <- raw %>% left_join(clus, by = "quadrat")
stopifnot(nrow(raw) == 200, !anyNA(raw$cluster), n_distinct(raw$cluster) == 10)
Yc_old <- as.matrix(raw[, RESP]); Yp_old <- Yc_old / rowSums(Yc_old)
X_all <- as.matrix(raw[, P20])

# scheme B as published: its outer fold label for each block (seeds its inner tuning) and its predictions
oldB <- readRDS("outputs/coverage_model_grouped/nested_cv_predictions.rds") %>% filter(substr(label, 1, 1) == "B")
stopifnot(nrow(oldB) == 200, setequal(oldB$row, 1:200), all(oldB$rep == 1))
oldB <- oldB %>% mutate(quadrant_key = raw$quadrant_key[row], cluster = raw$cluster[row])
stopifnot(max(abs(as.matrix(oldB[, c("obs_dead", "obs_grass", "obs_sand")]) - Yp_old[oldB$row, ])) < 1e-12)
foldB <- oldB %>% distinct(cluster, fold)
stopifnot(nrow(foldB) == 10, !anyDuplicated(foldB$cluster), !anyDuplicated(foldB$fold))
rmse_B <- with(oldB, sqrt(mean((obs_dead - min_dead)^2 + (obs_grass - min_grass)^2 + (obs_sand - min_sand)^2)))
stamp(sprintf("check: published scheme B RMSE from nested_cv_predictions.rds = %.6f", rmse_B))
stopifnot(abs(rmse_B - 0.179) < 0.0005)

# ------------------------------------------------------------------ stage 2: copied from fit-coverage-model-grouped.R
fit_path <- function(X, Y, lambda = NULL) {
  ctr <- colMeans(X); scl <- apply(X, 2, sd); scl[scl == 0] <- 1
  g <- glmnet(scale(X, ctr, scl), Y, family = "multinomial", alpha = 1, lambda = lambda,
              standardize = FALSE, maxit = 1e6)
  list(g = g, ctr = ctr, scl = scl)
}
pred_path <- function(f, X, s) {
  p <- predict(f$g, newx = scale(X, f$ctr, f$scl), s = s, type = "response")
  array(p, dim = c(nrow(X), 3, length(s)))
}
sqdist <- function(obs, p) apply(p, 3, function(pp) rowSums((obs - pp)^2))
group_folds <- function(g, k) { u <- unique(g); k <- min(k, length(u))
  f <- sample(rep_len(seq_len(k), length(u))); f[match(g, u)] }
tune <- function(X, Y, Yobs, g, k, reps) {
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
  list(fit = full, cv = cv, lambda_min = lam[i], lambda_1se = max(lam[cv$mse <= cv$mse[i] + cv$se[i]]))
}
# Scheme B's inner tuning for block b: rows te held out, target Ytr on the other rows, same seed.
stage2 <- function(b, Y) {
  te <- which(raw$cluster == b); tr <- setdiff(seq_len(nrow(raw)), te)
  stopifnot(length(intersect(raw$cluster[tr], b)) == 0, length(intersect(raw$quadrat[tr], raw$quadrat[te])) == 0)
  set.seed(9000 + 100 * 1 + foldB$fold[foldB$cluster == b])
  t <- tune(X_all[tr, , drop = FALSE], Y[tr, , drop = FALSE], Y[tr, , drop = FALSE], raw$cluster[tr], k = 9, reps = 1)
  s <- c(t$lambda_min, t$lambda_1se); p <- pred_path(t$fit, X_all[te, , drop = FALSE], s)
  list(te = te, lambda_min = s[1], lambda_1se = s[2], pmin = p[, , 1], p1se = p[, , 2])
}

if (MODE == "run") {
# ------------------------------------------------------------------ provenance and configuration
git_commit <- system("git rev-parse HEAD", intern = TRUE)
git_dirty <- system("git status --porcelain", intern = TRUE)
pk <- c("xgboost", "recipes", "parsnip", "workflows", "tidymodels", "glmnet", "terra", "sf", "dplyr")
config <- list(K_PHOTO = K_PHOTO, TREES = if (TREES == "") "saved spec" else as.integer(TREES),
               SEED_PIX = SEED_PIX, SEED_FOLDS = SEED_FOLDS, SEED_FIT = SEED_FIT,
               stage2_seed = "9000 + 100 + scheme-B fold label of block b (as fit-coverage-model-grouped.R)",
               classifier = "outputs/xgb_model_final.rds (spec and recipe; refitted)", predictors = P20)
if (file.exists(file.path(OUT, "config.rds"))) {
  old <- readRDS(file.path(OUT, "config.rds"))
  if (!identical(old, config)) stop("configuration differs from the one this folder was started with; refusing to mix runs")
} else saveRDS(config, file.path(OUT, "config.rds"))
writeLines(c(paste("started", format(Sys.time())), paste("git commit", git_commit),
             "git status --porcelain:", git_dirty,
             paste("script md5", tools::md5sum("code/src/nested-crossfit.R")),
             paste("R", R.version.string), paste("THREADS", THREADS, " OMP_THREAD_LIMIT", Sys.getenv("OMP_THREAD_LIMIT")),
             paste(pk, sapply(pk, function(p) as.character(packageVersion(p)))),
             capture.output(str(config))),
           file.path(OUT, sprintf("provenance_%s.txt", format(Sys.time(), "%Y%m%d-%H%M%S"))))

# ------------------------------------------------------------------ the classifier specification
m0 <- readRDS("outputs/xgb_model_final.rds")
NEED <- names(m0$pre$mold$predictors)
spec <- extract_spec_parsnip(m0); spec$eng_args$nthread <- rlang::quo(!!THREADS)
if (TREES != "") spec$args$trees <- rlang::quo(!!as.integer(TREES))
wf <- workflow() %>% add_model(spec) %>% add_recipe(extract_preprocessor(m0))
stopifnot(length(NEED) == 14)
rm(m0)

set.seed(SEED_PIX)
px <- readRDS("clean_data/labeled_pixels.rds") |>
  select(!contains("hsl") | contains("_3") | contains("_L3")) |>
  mutate(label = as.factor(label)) |> group_by(key) |> slice_sample(n = 1000) |> ungroup() |>
  mutate(photo = as.integer(str_extract(key, "^\\d+")))
stopifnot(identical(levels(px$label), CLASSES), setequal(unique(px$photo), 34:83), !anyNA(px$photo))
stamp("pixels", nrow(px), "polygons", n_distinct(px$key), "photos", n_distinct(px$photo))

# ------------------------------------------------------------------ feature cache (once per photograph)
quarter_polys_all <- function(qs) {      # same construction as create-multinomial-training-set.R:245-292
  data <- tibble(quadrat = as.character(qs), json_path = sprintf("raw_data/quadrats/quadrat%02d/points.json", qs)) |>
    rowwise() |> mutate(polygon = list(label_me_points_json_to_sf(json_path))) |> ungroup() |> unnest(cols = polygon)
  geometry <- data |> dplyr::select(quadrat, corner, points) |>
    pivot_wider(names_from = corner, values_from = points, names_prefix = "corner_")
  geometry |> rowwise() |>
    mutate(zero = create_quadrant_polygon(0, corner_c, corner_i, corner_ii),
           one = create_quadrant_polygon(1, corner_c, corner_i, corner_ii),
           two = create_quadrant_polygon(2, corner_c, corner_i, corner_ii),
           three = create_quadrant_polygon(3, corner_c, corner_i, corner_ii)) |> ungroup() |>
    dplyr::select(c(quadrat, zero, one, two, three)) |>
    pivot_longer(cols = c(zero, one, two, three), names_to = "quadrant", values_to = "geometry") |>
    mutate(quadrant_key = paste(quadrat, quadrant, sep = "_")) |>
    rowwise() |> mutate(polys = list(scale_polygon(geometry))) |> ungroup() |> dplyr::select(-geometry)
}
cache_path <- function(q) file.path(CACHE, sprintf("%d.rds", q))
todo <- (34:83)[!file.exists(cache_path(34:83))]
if (length(todo)) {
  QP <- suppressMessages(quarter_polys_all(todo))
  for (q in todo) {
    t0 <- Sys.time()
    d <- QP[QP$quadrat == as.character(q), ]
    P <- st_sf(quadrant_key = d$quadrant_key, geometry = st_sfc(d$polys))
    f <- list.files(sprintf("raw_data/quadrats/quadrat%02d", q), pattern = ".tif", full.names = TRUE)
    # as classify_image(); the photo rasters have no extent or CRS, hence terra's warnings
    st <- suppressWarnings(rast(lapply(f, function(x) { r <- rast(x); ext(r) <- c(0, 1, 0, 1); r }))[[NEED]])
    ex <- suppressWarnings(terra::extract(st, vect(P), cells = TRUE))   # "CRS do not match": both are unitless photo coordinates
    key <- P$quadrant_key[ex$ID]
    n_cells <- table(factor(key, levels = P$quadrant_key))
    n_old <- setNames(rowSums(Yc_old[match(P$quadrant_key, raw$quadrant_key), ]), P$quadrant_key)
    # same cells as the published counts: totals per quarter must agree exactly
    stopifnot(nrow(P) == 4, all(P$quadrant_key %in% raw$quadrant_key), all(as.numeric(n_cells) == n_old),
              !anyDuplicated(paste(ex$ID, ex$cell)))
    save_atomic(list(quadrat = q, key = key, cell = ex$cell, X = as.matrix(ex[, NEED]),
                     n_na_rows = sum(!complete.cases(ex[, NEED]))), cache_path(q))
    stamp("cached features for photo", q, "cells", nrow(ex), "rows with NA", sum(!complete.cases(ex[, NEED])), "minutes", mins(t0))
  }
}

# ------------------------------------------------------------------ stage 1 helpers
fit_pixel <- function(photos, excluded, seed) {
  d <- px[px$photo %in% photos, ]
  # the polygons of every excluded photograph must be absent from this training set
  stopifnot(setequal(unique(d$photo), photos), length(intersect(unique(d$photo), excluded)) == 0,
            length(intersect(photos, excluded)) == 0)
  set.seed(seed)
  list(fit = fit(wf, d), photos = sort(photos), n_pixels = nrow(d))
}
classify_counts <- function(cf, q) {
  stopifnot(!(q %in% cf$photos))        # never classify a photograph with a classifier that trained on it
  cc <- readRDS(cache_path(q))
  pr <- predict(cf$fit, as_tibble(as.data.frame(cc$X)))$.pred_class
  stopifnot(identical(levels(pr), CLASSES), length(pr) == length(cc$key), !anyNA(pr))
  keys <- unique(cc$key)
  tab <- table(factor(cc$key, levels = keys), factor(as.integer(pr), levels = 1:3))
  tibble(quadrant_key = keys, dead = as.integer(tab[, 1]), grass = as.integer(tab[, 2]), sand = as.integer(tab[, 3]))
}

# ------------------------------------------------------------------ the blocks
blocks <- if (BLOCKS == "") 1:10 else as.integer(strsplit(BLOCKS, ",")[[1]])
for (b in blocks) {
  bdir <- file.path(OUT, "blocks", sprintf("b%02d", b)); dir.create(bdir, showWarnings = FALSE)
  if (file.exists(file.path(bdir, "result.rds"))) { stamp("block", b, "already done; skipped"); next }
  tb <- Sys.time()
  test_q <- sort(clus$quadrat[clus$cluster == b]); train_q <- sort(setdiff(34:83, test_q))
  stopifnot(length(intersect(test_q, train_q)) == 0, length(c(test_q, train_q)) == 50)
  set.seed(SEED_FOLDS + b)
  folds <- tibble(block = b, photo = train_q, fold = sample(rep_len(seq_len(K_PHOTO), length(train_q))))
  stopifnot(setequal(folds$photo, train_q), !anyDuplicated(folds$photo))
  write_csv(folds, file.path(bdir, "photo_folds.csv"))
  stamp(sprintf("block %d: %d held-out photographs (%s), %d outer-training photographs in %d folds",
                b, length(test_q), paste(test_q, collapse = " "), length(train_q), K_PHOTO))

  cross <- list(); timing <- list()
  for (k in seq_len(K_PHOTO)) {
    fpath <- file.path(bdir, sprintf("crossfit_fold%02d.rds", k))
    hold <- folds$photo[folds$fold == k]
    if (file.exists(fpath)) {
      r <- readRDS(fpath); stopifnot(setequal(r$photos_classified, hold), identical(r$seed, SEED_FIT + 1000 * b + k))
      cross[[k]] <- r; stamp("block", b, "fold", k, "already done; reused"); next
    }
    t0 <- Sys.time()
    cf <- fit_pixel(setdiff(train_q, hold), excluded = c(test_q, hold), seed = SEED_FIT + 1000 * b + k)
    tf <- mins(t0); t1 <- Sys.time()
    cnt <- map_dfr(hold, ~ classify_counts(cf, .x))
    r <- list(block = b, fold = k, seed = SEED_FIT + 1000 * b + k, photos_trained = cf$photos, photos_classified = hold,
              n_pixels_trained = cf$n_pixels, counts = cnt, fit_minutes = tf, classify_minutes = mins(t1))
    save_atomic(r, fpath); cross[[k]] <- r; rm(cf); gc(verbose = FALSE)
    stamp(sprintf("block %d fold %d: fit %.1f min on %d photos (%d pixels); classified %d photos in %.1f min",
                  b, k, tf, length(r$photos_trained), r$n_pixels_trained, length(hold), r$classify_minutes))
  }
  rpath <- file.path(bdir, "reference.rds")
  if (file.exists(rpath)) { ref <- readRDS(rpath); stamp("block", b, "reference already done; reused") } else {
    t0 <- Sys.time()
    cf <- fit_pixel(train_q, excluded = test_q, seed = SEED_FIT + 1000 * b)
    tf <- mins(t0); t1 <- Sys.time()
    cnt <- map_dfr(test_q, ~ classify_counts(cf, .x))
    ref <- list(block = b, seed = SEED_FIT + 1000 * b, photos_trained = cf$photos, photos_classified = test_q,
                n_pixels_trained = cf$n_pixels, counts = cnt, fit_minutes = tf, classify_minutes = mins(t1))
    save_atomic(ref, rpath); rm(cf); gc(verbose = FALSE)
    stamp(sprintf("block %d reference: fit %.1f min on %d photos; classified %d held-out photos in %.1f min",
                  b, tf, length(ref$photos_trained), length(test_q), ref$classify_minutes))
  }
  stopifnot(setequal(ref$photos_trained, train_q), length(intersect(ref$photos_trained, test_q)) == 0)
  for (r in cross) stopifnot(length(intersect(r$photos_trained, c(test_q, r$photos_classified))) == 0)

  # assemble the stage-2 target: cross-fitted fractions for the outer-training rows, joined by key
  cc <- bind_rows(lapply(cross, function(r) mutate(r$counts, fold = r$fold)))
  stopifnot(!anyDuplicated(cc$quadrant_key),
            setequal(cc$quadrant_key, raw$quadrant_key[raw$cluster != b]),
            setequal(ref$counts$quadrant_key, raw$quadrant_key[raw$cluster == b]))
  allc <- bind_rows(cc %>% mutate(source = "crossfit"), ref$counts %>% mutate(fold = 0L, source = "reference"))
  i <- match(raw$quadrant_key, allc$quadrant_key); stopifnot(!anyNA(i))
  Yc_new <- as.matrix(allc[i, RESP])
  stopifnot(all(rowSums(Yc_new) == rowSums(Yc_old)))     # same cells counted as in the published fractions
  Yp_new <- Yc_new / rowSums(Yc_new)
  stopifnot(!anyNA(Yp_new), max(abs(rowSums(Yp_new) - 1)) < 1e-12)

  # stage 2 on the cross-fitted target, and a check that the same code reproduces scheme B on the old target
  t0 <- Sys.time()
  s_new <- stage2(b, Yp_new)
  s_old <- stage2(b, Yp_old)
  ob <- oldB %>% filter(cluster == b) %>% arrange(row)
  stopifnot(identical(ob$row, s_old$te),
            max(abs(as.matrix(ob[, c("min_dead", "min_grass", "min_sand")]) - s_old$pmin)) < 1e-8)
  te <- s_new$te
  res <- tibble(block = b, quadrant_key = raw$quadrant_key[te], quadrat = raw$quadrat[te],
                n_pixels = as.integer(rowSums(Yc_old[te, ])),
                old_dead = Yp_old[te, 1], old_grass = Yp_old[te, 2], old_sand = Yp_old[te, 3],
                ref_dead = Yp_new[te, 1], ref_grass = Yp_new[te, 2], ref_sand = Yp_new[te, 3],
                new_dead = s_new$pmin[, 1], new_grass = s_new$pmin[, 2], new_sand = s_new$pmin[, 3],
                new1se_dead = s_new$p1se[, 1], new1se_grass = s_new$p1se[, 2], new1se_sand = s_new$p1se[, 3],
                B_dead = ob$min_dead, B_grass = ob$min_grass, B_sand = ob$min_sand,
                lambda_min_new = s_new$lambda_min, lambda_min_B = ob$lambda_min)
  train_target <- tibble(block = b, quadrant_key = raw$quadrant_key[-te], quadrat = raw$quadrat[-te],
                         fold = allc$fold[i][-te],
                         cf_dead = Yp_new[-te, 1], cf_grass = Yp_new[-te, 2], cf_sand = Yp_new[-te, 3],
                         old_dead = Yp_old[-te, 1], old_grass = Yp_old[-te, 2], old_sand = Yp_old[-te, 3])
  save_atomic(list(block = b, rows = res, train_target = train_target, folds = folds,
                   fits = bind_rows(map_dfr(cross, ~ tibble(fold = .x$fold, seed = .x$seed, n_photos = length(.x$photos_trained),
                                                            n_pixels = .x$n_pixels_trained, fit_minutes = .x$fit_minutes,
                                                            classify_minutes = .x$classify_minutes, n_classified = length(.x$photos_classified))),
                                    tibble(fold = 0L, seed = ref$seed, n_photos = length(ref$photos_trained), n_pixels = ref$n_pixels_trained,
                                           fit_minutes = ref$fit_minutes, classify_minutes = ref$classify_minutes,
                                           n_classified = length(test_q))),
                   stage2_minutes = mins(t0), block_minutes = mins(tb)),
              file.path(bdir, "result.rds"))
  stamp(sprintf("block %d done in %.1f min: RMSE new %.4f, scheme B %.4f (rows %d)", b, mins(tb),
                sqrt(mean(rowSums((as.matrix(res[, c("new_dead", "new_grass", "new_sand")]) - as.matrix(res[, c("ref_dead", "ref_grass", "ref_sand")]))^2))),
                sqrt(mean(rowSums((as.matrix(res[, c("B_dead", "B_grass", "B_sand")]) - as.matrix(res[, c("old_dead", "old_grass", "old_sand")]))^2))),
                nrow(res)))
}
}

# ------------------------------------------------------------------ summary tables from finished blocks
done <- list.files(file.path(OUT, "blocks"), pattern = "^result\\.rds$", recursive = TRUE, full.names = TRUE)
if (!length(done)) { stamp("no finished blocks yet"); quit(save = "no") }
R <- map(done, readRDS)
rows <- bind_rows(map(R, "rows")) %>% arrange(block, quadrant_key)
stopifnot(!anyDuplicated(rows$quadrant_key), all(rows$quadrant_key %in% raw$quadrant_key))
complete <- n_distinct(rows$block) == 10 && nrow(rows) == 200
tag <- if (complete) "" else "_PARTIAL"
write_csv(rows, file.path(OUT, sprintf("predictions_by_quarter%s.csv", tag)))
write_csv(bind_rows(map(R, "folds")), file.path(OUT, sprintf("photo_folds%s.csv", tag)))
write_csv(bind_rows(map(R, ~ mutate(.x$fits, block = .x$block))), file.path(OUT, sprintf("classifier_fits%s.csv", tag)))
tt <- bind_rows(map(R, "train_target"))
write_csv(tt, file.path(OUT, sprintf("crossfit_training_targets%s.csv", tag)))

score <- function(d, pred, ref) {
  P <- as.matrix(d[, paste0(pred, "_", RESP)]); O <- as.matrix(d[, paste0(ref, "_", RESP)]); E <- P - O
  tibble(n = nrow(d), mse = mean(rowSums(E^2)), mse_dead = mean(E[, 1]^2), mse_live = mean(E[, 2]^2), mse_sand = mean(E[, 3]^2),
         bias_dead = mean(E[, 1]), bias_live = mean(E[, 2]), bias_sand = mean(E[, 3]))
}
comparisons <- tribble(~comparison, ~pred, ~ref,
  "i   new design: cross-fit-trained model vs new reference", "new", "ref",
  "ii  published scheme B vs published fractions",            "B",   "old",
  "iii-a published scheme B vs new reference",                "B",   "ref",
  "iii-b cross-fit-trained model vs published fractions",     "new", "old")
by_block <- pmap_dfr(comparisons, function(comparison, pred, ref)
  rows %>% group_by(block) %>% group_modify(~ score(.x, pred, ref)) %>% ungroup() %>% mutate(comparison = comparison, .before = 1))
fmt <- function(d) d %>% transmute(comparison, block, n, rmse = sqrt(mse), rmse_dead = sqrt(mse_dead), rmse_live = sqrt(mse_live),
                                   rmse_sand = sqrt(mse_sand), bias_dead, bias_live, bias_sand)
pooled_rows <- pmap_dfr(comparisons, function(comparison, pred, ref) score(rows, pred, ref) %>% mutate(comparison = comparison, block = "pooled, quarter-quadrats equal"))
pooled_blocks <- by_block %>% group_by(comparison) %>%
  summarise(block = "pooled, blocks equal", n = sum(n), across(c(mse, mse_dead, mse_live, mse_sand, bias_dead, bias_live, bias_sand), mean))
scores <- bind_rows(fmt(by_block %>% mutate(block = as.character(block))), fmt(pooled_rows), fmt(pooled_blocks))
write_csv(scores, file.path(OUT, sprintf("scores%s.csv", tag)))

# how far the reference fractions move (new held-out reference minus published), per class
mv <- function(d, a, b) { D <- as.matrix(d[, paste0(a, "_", RESP)]) - as.matrix(d[, paste0(b, "_", RESP)])
  tibble(class = c(RESP, "all (distance)"), mean_diff = c(colMeans(D), NA), rms_diff = c(sqrt(colMeans(D^2)), sqrt(mean(rowSums(D^2)))),
         max_abs = c(apply(abs(D), 2, max), max(sqrt(rowSums(D^2))))) }
moves <- bind_rows(mv(rows, "ref", "old") %>% mutate(what = "held-out reference vs published", .before = 1),
                   mv(tt, "cf", "old") %>% mutate(what = "cross-fitted training targets (all blocks pooled) vs published", .before = 1))
write_csv(moves, file.path(OUT, sprintf("reference_movement%s.csv", tag)))

# per photograph: pixel-weighted whole-quadrat fractions, published vs new reference, and the
# spread of that photograph's cross-fitted versions across the blocks where it was training data
per_photo <- rows %>% group_by(block, quadrat) %>%
  summarise(across(c(old_dead, old_grass, old_sand, ref_dead, ref_grass, ref_sand), ~ weighted.mean(.x, n_pixels)),
            max_quarter_shift = max(abs(c(ref_dead - old_dead, ref_grass - old_grass, ref_sand - old_sand))), .groups = "drop") %>%
  mutate(d_dead = ref_dead - old_dead, d_live = ref_grass - old_grass, d_sand = ref_sand - old_sand,
         distance = sqrt(d_dead^2 + d_live^2 + d_sand^2)) %>%
  left_join(tt %>% group_by(quadrat) %>% summarise(n_crossfits = n_distinct(block),
            cf_sand_min = min(cf_sand), cf_sand_max = max(cf_sand), cf_dead_min = min(cf_dead), cf_dead_max = max(cf_dead)), by = "quadrat") %>%
  arrange(desc(distance))
write_csv(per_photo, file.path(OUT, sprintf("per_photo%s.csv", tag)))
saveRDS(list(rows = rows, train_target = tt, scores = scores, moves = moves, per_photo = per_photo,
             blocks_done = sort(unique(rows$block))), file.path(OUT, sprintf("summary%s.rds", tag)))
stamp(sprintf("summary written from %d finished blocks (%d rows)%s", n_distinct(rows$block), nrow(rows), if (complete) "" else " -- PARTIAL"))
print(as.data.frame(scores %>% filter(grepl("pooled", block))), digits = 3)
print(as.data.frame(moves), digits = 3)
