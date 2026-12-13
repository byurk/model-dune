# Test of the keyed joins added 2026-12-13 to sample-all-ground-pixels.R, spatial-utils.R and
# create-multinomial-training-set.R (review safeguard "pixel identity" / "class and quadrant identity").
#
#   a1. create-multinomial-training-set.R, run in full with its output sent to TEST_DIR, must
#       reproduce clean_data/quad-data-xgb_model_final.rds exactly (identical()).
#   a2. sample-all-ground-pixels.R, run on a subset of photos (QUADRATS, default 34,35,61,83: one
#       with a class change, two with removed polygons, the last one), must reproduce the rows of
#       clean_data/labeled_pixels.rds for those photos exactly. The full rebuild (50 photos x 125
#       layers) takes hours on one core, so it is not run here.
#   b.  Shuffle: one layer's extracted rows are permuted. The keyed path must give the same matrix;
#       the old positional bind gives a different one. A layer whose cells are shifted by one pixel,
#       a layer whose raster is shifted by one pixel and a layer one pixel narrower must each stop.
#
# Run from the project root (writes only under TEST_DIR, default /tmp/safeguards/keyed):
#   OPENBLAS_NUM_THREADS=1 /opt/R/4.3.2/bin/Rscript code/src/tests/test-keyed-joins.R
# PARTS=a1,a2,b selects parts.
suppressPackageStartupMessages({ library(sf); library(tidyverse) })
source("code/src/spatial-utils.R")
TEST_DIR <- Sys.getenv("TEST_DIR", "/tmp/safeguards/keyed")
QUADRATS <- Sys.getenv("QUADRATS", "34,35,61,83")
PARTS <- strsplit(Sys.getenv("PARTS", "a1,a2,b"), ",")[[1]]
dir.create(TEST_DIR, recursive = TRUE, showWarnings = FALSE)
rscript <- file.path(R.home("bin"), "Rscript")
results <- c()
report <- function(name, ok) { results[[name]] <<- ok; cat(sprintf("RESULT %-70s %s\n", name, if (ok) "PASS" else "FAIL")) }
run_script <- function(script, env, log) {
  t0 <- Sys.time()
  st <- system2(rscript, script, env = c("OPENBLAS_NUM_THREADS=1", env), stdout = log, stderr = log)
  cat(sprintf("  %s exit %d in %.1f min (log %s)\n", script, st, as.numeric(difftime(Sys.time(), t0, units = "mins")), log))
  st
}

if ("a1" %in% PARTS) {
  cat("\n== a1. create-multinomial-training-set.R, full run ==\n")
  out <- file.path(TEST_DIR, "quad-data-xgb_model_final.rds")
  st <- run_script("code/src/create-multinomial-training-set.R", paste0("QUAD_DATA_OUT=", out), file.path(TEST_DIR, "a1.log"))
  old <- readRDS("clean_data/quad-data-xgb_model_final.rds")
  ok <- st == 0 && file.exists(out) && identical(readRDS(out), old)
  if (st == 0 && file.exists(out) && !ok) { new <- readRDS(out); print(all.equal(new, old)) }
  report("a1 keyed training table identical to clean_data/quad-data-xgb_model_final.rds", ok)
  if (file.exists(sub("\\.rds$", "_class_lookup.csv", out))) print(read.csv(sub("\\.rds$", "_class_lookup.csv", out)))
}

if ("a2" %in% PARTS) {
  cat("\n== a2. sample-all-ground-pixels.R on photos", QUADRATS, "==\n")
  out <- file.path(TEST_DIR, "labeled_pixels_subset.rds")
  st <- run_script("code/src/sample-all-ground-pixels.R", c(paste0("QUADRATS=", QUADRATS), paste0("OUT=", out)),
                   file.path(TEST_DIR, "a2.log"))
  old <- readRDS("clean_data/labeled_pixels.rds")
  q <- as.integer(strsplit(QUADRATS, ",")[[1]])
  old <- old[as.integer(sub("_.*$", "", old$key)) %in% q, ]
  ok <- FALSE
  if (st == 0 && file.exists(out)) {
    new <- readRDS(out)
    cat(sprintf("  new %d x %d, saved rows for these photos %d x %d; same column names in order: %s\n",
                nrow(new), ncol(new), nrow(old), ncol(old), identical(names(new), names(old))))
    ok <- identical(new, old)
    if (!ok) print(all.equal(new, old))
  }
  report(sprintf("a2 keyed pixel table identical to labeled_pixels.rds rows for photos %s", QUADRATS), ok)
  rm(old); invisible(gc())
}

if ("b" %in% PARTS) {
  cat("\n== b. shuffled and shifted layers (photo 34) ==\n")
  d <- "raw_data/quadrats/quadrat34/"; pj <- paste0(d, "polygons.json")
  ims <- c("hsl.tif", "rgb.tif", "yuv.tif")
  raw <- setNames(lapply(ims, function(im) extract_polygon_pixels(paste0(d, im), pj, include_polygon_info = (im == "rgb.tif"),
                                                                  keep_keys = TRUE)), ims)
  bind_aligned <- function(al) bind_cols(lapply(al, function(t) { t$.pid <- NULL; t }))
  ref_matrix <- bind_aligned(align_layer_tables(raw, "rgb.tif", "34"))
  # the keyed path, unshuffled, equals the old positional path (old columns: no ID, no cell except rgb's)
  old_cols <- function(t, im) t[, setdiff(colnames(t), if (im == "rgb.tif") "ID" else c("ID", "cell")), drop = FALSE]
  positional <- function(tabs) bind_cols(lapply(names(tabs), function(im) old_cols(tabs[[im]], im)))
  report("b0 keyed = positional when nothing is shuffled", identical(as.data.frame(ref_matrix), as.data.frame(positional(raw))))
  set.seed(1)
  sh <- raw; sh[["hsl.tif"]] <- sh[["hsl.tif"]][sample.int(nrow(sh[["hsl.tif"]])), ]
  keyed <- bind_aligned(align_layer_tables(sh, "rgb.tif", "34"))
  pos <- positional(sh)
  report("b1 hsl.tif rows permuted: keyed path recovers the same matrix", identical(as.data.frame(keyed), as.data.frame(ref_matrix)))
  nd <- sum(rowSums(as.matrix(pos[, c("hsl_1", "hsl_2", "hsl_3")]) != as.matrix(ref_matrix[, c("hsl_1", "hsl_2", "hsl_3")])) > 0)
  cat(sprintf("  (old positional bind on the same input: %d of %d rows get another pixel's hsl values, no error)\n", nd, nrow(pos)))
  report("b1' old positional bind silently differs", nd > 0)
  expect_error <- function(name, expr) {
    msg <- tryCatch({ force(expr); NA_character_ }, error = function(e) conditionMessage(e))
    cat("  error message:", if (is.na(msg)) "(none)" else msg, "\n")
    report(name, !is.na(msg))
  }
  sh2 <- raw; sh2[["yuv.tif"]]$cell <- sh2[["yuv.tif"]]$cell + 1
  expect_error("b2 yuv.tif cells shifted by one pixel: keyed path stops", align_layer_tables(sh2, "rgb.tif", "34"))
  # a raster shifted by one pixel (same size) and one a pixel narrower, in a scratch photo folder
  for (case in c("shifted", "narrow")) {
    sd <- file.path(TEST_DIR, paste0("photo_", case), "quadrat34/"); dir.create(sd, recursive = TRUE, showWarnings = FALSE)
    for (f in c("rgb.tif", "polygons.json")) if (!file.exists(paste0(sd, f))) file.symlink(normalizePath(paste0(d, f)), paste0(sd, f))
    r <- terra::rast(paste0(d, "hsl.tif"))
    r <- if (case == "shifted") terra::shift(r, dx = 1) else terra::crop(r, terra::ext(0, terra::ncol(r) - 1, 0, terra::nrow(r)))
    terra::writeRaster(r, paste0(sd, "hsl.tif"), overwrite = TRUE, datatype = "INT1U")
    expect_error(sprintf("b3 hsl.tif %s: extract_quadrat_layers stops", case),
                 extract_quadrat_layers(sd, c("hsl.tif", "rgb.tif"), paste0(sd, "polygons.json")))
  }
  # class lookup: read from the model, as create-multinomial-training-set.R does when no file is saved
  lk <- class_lookup_from_model(readRDS("outputs/xgb_model_final.rds"))
  print(lk)
  report("b4 class lookup from the model is 1 dead / 2 live / 3 sand",
         identical(lk$class, c("dead vegetation", "live vegetation", "sand")) && identical(lk$code, 1:3))
  # quarter check catches a duplicated quarter
  sqr <- function(x, y) st_polygon(list(rbind(c(x, y), c(x + 1, y), c(x + 1, y + 1), c(x, y + 1), c(x, y))))
  qs <- list(sqr(0, 0), sqr(1, 0), sqr(0, 1), sqr(1, 1))
  report("b5 four true quarters pass check_quadrants", isTRUE(check_quadrants(rep("1", 4), c("zero", "one", "two", "three"), qs)))
  expect_error("b5' a repeated quarter stops check_quadrants",
               check_quadrants(rep("1", 4), c("zero", "one", "two", "three"), qs[c(1, 1, 3, 4)]))
}

cat("\nSUMMARY:", sum(unlist(results)), "of", length(results), "checks passed\n")
if (!all(unlist(results))) quit(status = 1)
