# Test of the single repeat configuration (code/src/coverage-cv.R), added 2026-12-13.
#
#   p. The defaults are the published run's: with cv_config()'s seeds, the outer folds of all 20
#      repeats of scheme A equal the folds in outputs/coverage_model_grouped/nested_cv_predictions.rds;
#      one published outer fold (scheme A, repeat 1, fold 1) is reproduced exactly with 3 inner
#      repeats (and not with 1 or 2); the final all-data tuning with 20 repeats reproduces
#      final_cv_curve.csv and the saved model's lambda_min. Nothing in outputs/ is written.
#   s. A short run of fit-coverage-model-grouped.R (OUT_REP=2, IN_REP=1, FINAL_REP=2, CORES=1)
#      written to TEST_DIR; its cv_config.json is read back; spatial-uncertainty.R (Part 1 only)
#      accepts it, and stops when the configuration or the predictions are tampered with.
#   l. spatial-uncertainty.R (Part 1 only) on the published fit, which has no cv_config.json, reads
#      20 repeats from its nested_cv_summary.csv and passes.
# Run from the project root:  OPENBLAS_NUM_THREADS=1 /opt/R/4.3.2/bin/Rscript code/src/tests/test-cv-config.R
# PARTS=p,s,l selects parts. TEST_DIR default /tmp/safeguards/cv.
suppressMessages({ library(tidyverse); library(glmnet); library(jsonlite) })
source("code/src/coverage-cv.R")
TEST_DIR <- Sys.getenv("TEST_DIR", "/tmp/safeguards/cv")
PARTS <- strsplit(Sys.getenv("PARTS", "p,s,l"), ",")[[1]]
dir.create(TEST_DIR, recursive = TRUE, showWarnings = FALSE)
rscript <- file.path(R.home("bin"), "Rscript")
results <- list()
report <- function(name, ok) { results[[name]] <<- ok; cat(sprintf("RESULT %-78s %s\n", name, if (isTRUE(ok)) "PASS" else "FAIL")) }
run <- function(script, env, log) {
  t0 <- Sys.time()
  st <- system2(rscript, script, env = c("OPENBLAS_NUM_THREADS=1", "OMP_NUM_THREADS=1", env), stdout = log, stderr = log)
  cat(sprintf("  %s exit %d in %.1f min (log %s)\n", script, st, as.numeric(difftime(Sys.time(), t0, units = "mins")), log)); st
}
PUB <- "outputs/coverage_model_grouped"

if ("p" %in% PARTS) {
  cat("\n== p. defaults reproduce the published run ==\n")
  cfg <- cv_config(env = FALSE)
  print(str(cfg[c("outer_folds", "outer_repeats", "inner_folds", "inner_repeats", "final_folds", "final_repeats")]))
  raw <- readRDS("clean_data/quad-data-xgb_model_final.rds") %>% mutate(quadrat = as.integer(str_extract(quadrant_key, "^\\d+")))
  resp <- c("dead", "grass", "sand"); Yp <- as.matrix(raw[, resp]); Yp <- Yp / rowSums(Yp)
  m <- readRDS("outputs/coverage_model_grouped.rds"); P20 <- m$predictors; X <- as.matrix(raw[, P20])
  cv <- readRDS(file.path(PUB, "nested_cv_predictions.rds")); A <- cv %>% filter(substr(label, 1, 1) == "A")
  summ <- read.csv(file.path(PUB, "nested_cv_summary.csv"))
  report("p0 published summary: scheme A has cfg$outer_repeats repeats", summ$repeats[substr(summ$label, 1, 1) == "A"] == cfg$outer_repeats)
  same_folds <- all(sapply(seq_len(cfg$outer_repeats), function(r) {
    set.seed(cfg$seeds$outer_folds_base + r); f <- group_folds(raw$quadrat, cfg$outer_folds)
    a <- A %>% filter(rep == r) %>% arrange(row); identical(as.integer(a$fold), as.integer(f[a$row]))
  }))
  report("p1 outer folds of all 20 repeats of scheme A equal the published folds", same_folds)
  set.seed(cfg$seeds$outer_folds_base + 1); f1 <- group_folds(raw$quadrat, cfg$outer_folds)
  te <- which(f1 == 1); tr <- setdiff(seq_len(nrow(raw)), te)
  pub <- A %>% filter(rep == 1, fold == 1) %>% arrange(row)
  for (ir in 1:3) {
    set.seed(cfg$seeds$outer_tuning_base + 100 * 1 + 1)
    t <- tune(X[tr, ], Yp[tr, ], Yp[tr, ], raw$quadrat[tr], k = cfg$inner_folds, reps = ir)
    p <- pred_path(t$fit, X[te, , drop = FALSE], t$lambda_min)[, , 1]
    exact <- identical(t$lambda_min, pub$lambda_min[1]) && max(abs(p - as.matrix(pub[, c("min_dead", "min_grass", "min_sand")]))) == 0
    cat(sprintf("  inner repeats %d: lambda_min %.10g (published %.10g), exact match %s\n", ir, t$lambda_min, pub$lambda_min[1], exact))
    if (ir == cfg$inner_repeats) report("p2 scheme A rep 1 fold 1 reproduced exactly with the default inner repeats (3)", exact)
  }
  t0 <- Sys.time()
  set.seed(cfg$seeds$final)
  fin <- tune(X, Yp, Yp, raw$quadrat, k = cfg$final_folds, reps = cfg$final_repeats)
  curve <- read.csv(file.path(PUB, "final_cv_curve.csv"))
  cat(sprintf("  final tuning, %d repeats: %.1f min; lambda_min %.10g (saved model %.10g)\n", cfg$final_repeats,
              as.numeric(difftime(Sys.time(), t0, units = "mins")), fin$lambda_min, m$lambda_min))
  report("p3 final tuning with the default 20 repeats reproduces the saved model (lambda_min, lambda_1se, CV curve)",
         identical(fin$lambda_min, m$lambda_min) && identical(fin$lambda_1se, m$lambda_1se) &&
           isTRUE(all.equal(fin$cv$mse, curve$mse, tolerance = 1e-12)) && identical(fin$cv$mse, m$cv_curve$mse))
}

if ("s" %in% PARTS) {
  cat("\n== s. short run to", TEST_DIR, "==\n")
  fit_dir <- file.path(TEST_DIR, "fit"); unlink(fit_dir, recursive = TRUE)
  st <- run("code/src/fit-coverage-model-grouped.R",
            c("OUT_REP=2", "IN_REP=1", "FINAL_REP=2", "CORES=1", paste0("FIT_DIR=", fit_dir),
              paste0("MODEL_RDS=", file.path(TEST_DIR, "coverage_model_grouped_short.rds"))), file.path(TEST_DIR, "fit_short.log"))
  report("s0 short fit ran", st == 0)
  cfg <- read_cv_config(fit_dir)
  report("s1 saved cv_config.json read back: outer 2, inner 1, final 2, B 1",
         cfg$outer_repeats == 2 && cfg$inner_repeats == 1 && cfg$final_repeats == 2 &&
           identical(as.integer(cfg$schemes$repeats), c(2L, 1L, 2L, 2L, 2L)))
  cat("  files:", paste(list.files(fit_dir), collapse = " "), "\n")
  cv <- readRDS(file.path(fit_dir, "nested_cv_predictions.rds")); folds <- read_cv_folds(fit_dir)
  report("s2 check_cv_complete passes on the short run", isTRUE(check_cv_complete(cv, cfg, 200, folds)))
  m <- readRDS(file.path(TEST_DIR, "coverage_model_grouped_short.rds"))
  report("s3 model file carries the configuration", identical(m$cv_config$final_repeats, 2L))
  su <- file.path(TEST_DIR, "su_short")
  st <- run("code/src/spatial-uncertainty.R", c(paste0("CV_DIR=", fit_dir), paste0("SU_OUT=", su), "SU_PART1_ONLY=1", "CORES=1"),
            file.path(TEST_DIR, "su_short.log"))
  lg <- readLines(file.path(TEST_DIR, "su_short.log"))
  cat("  ", grep("CV predictions complete", lg, value = TRUE), "\n")
  report("s4 spatial-uncertainty.R Part 1 accepts the short run (2 repeats, from cv_config.json)",
         st == 0 && any(grepl("scheme A 2 repeats", lg)))
  # tampering: config says 3 repeats; a repeat removed from the predictions; a fold changed
  bad <- file.path(TEST_DIR, "fit_tampered"); unlink(bad, recursive = TRUE); dir.create(bad)
  file.copy(list.files(fit_dir, full.names = TRUE), bad)
  j <- fromJSON(file.path(bad, "cv_config.json")); j$outer_repeats <- 3L; j$schemes$repeats[j$schemes$scheme != "B"] <- 3L
  write_json(j, file.path(bad, "cv_config.json"), auto_unbox = TRUE, digits = NA, pretty = TRUE)
  e1 <- tryCatch({ read_cv_config(bad); NA }, error = conditionMessage)
  cat("  config says 3:", e1, "\n"); report("s5 configuration disagreeing with the run's summary stops", !is.na(e1))
  e2 <- tryCatch({ check_cv_complete(cv %>% filter(!(substr(label, 1, 1) == "A" & rep == 2)), cfg, 200, NULL); NA }, error = conditionMessage)
  cat("  repeat 2 of A missing:", e2, "\n"); report("s6 a missing repeat stops", !is.na(e2))
  cv2 <- cv; i <- which(substr(cv2$label, 1, 1) == "A")[1]; cv2$fold[i] <- cv2$fold[i] %% 10 + 1
  e3 <- tryCatch({ check_cv_complete(cv2, cfg, 200, folds); NA }, error = conditionMessage)
  cat("  one fold changed:", e3, "\n"); report("s7 a fold differing from cv_folds.csv stops", !is.na(e3))
  saveRDS(cv %>% filter(!(substr(label, 1, 1) == "A" & rep == 2)), file.path(bad, "nested_cv_predictions.rds"))
  file.copy(file.path(fit_dir, "cv_config.json"), bad, overwrite = TRUE)
  st <- run("code/src/spatial-uncertainty.R", c(paste0("CV_DIR=", bad), paste0("SU_OUT=", file.path(TEST_DIR, "su_tampered")), "SU_PART1_ONLY=1", "CORES=1"),
            file.path(TEST_DIR, "su_tampered.log"))
  cat("  ", tail(grep("Error|repeats", readLines(file.path(TEST_DIR, "su_tampered.log")), value = TRUE), 2), "\n")
  report("s8 spatial-uncertainty.R stops on predictions missing a repeat", st != 0)
}

if ("l" %in% PARTS) {
  cat("\n== l. published fit (no cv_config.json) ==\n")
  st <- run("code/src/spatial-uncertainty.R", c(paste0("SU_OUT=", file.path(TEST_DIR, "su_published")), "SU_PART1_ONLY=1", "CORES=1"),
            file.path(TEST_DIR, "su_published.log"))
  lg <- readLines(file.path(TEST_DIR, "su_published.log"))
  cat("  ", grep("CV predictions complete|no cv_config", lg, value = TRUE), sep = "\n  ")
  ck <- read.csv(file.path(TEST_DIR, "su_published", "checks.csv"))
  print(ck)
  report("l1 spatial-uncertainty.R Part 1 passes on the published fit, 20 repeats from nested_cv_summary.csv, all checks match",
         st == 0 && any(grepl("scheme A 20 repeats", lg)) && all(ck$match))
  old <- read.csv("outputs/cover_map/spatial_uncertainty/bias_summary.csv"); new <- read.csv(file.path(TEST_DIR, "su_published", "bias_summary.csv"))
  report("l2 its bias_summary.csv equals the published one", isTRUE(all.equal(old, new, tolerance = 0)))
}

cat("\nSUMMARY:", sum(unlist(results)), "of", length(results), "checks passed\n")
if (!all(unlist(results))) quit(status = 1)
