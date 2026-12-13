# Build the surface-cover map (dead vegetation, live vegetation "grass", sand) for the paper.
# Written 2026-12-08. Replaces the prediction route in code/map-creation.qmd, which used an older
# model (clean_data/mutlinomial_fit.rds), 5-pixel aggregation and a different input file.
#
# What it does
#   1. Reads the orthomosaic the training set was built from (raw_data/drone_sitched/ortho.tif,
#      create-multinomial-training-set.R:9).
#   2. Cuts it into cells of 6 x 6 source pixels (6 x 5.484 cm = 32.9 cm), aligned to the ortho's
#      upper-left corner, and computes the 20 predictors per cell with the training set's exact
#      definitions (see code/src/cover-map-utils.R for the definitions and file:line references).
#      Missing data: a pixel is unusable if it is fill (65535 in the bands; the file sets no nodata
#      value) or if any derived layer is NA (as in training). A cell gets predictors only if at least
#      MIN_VALID of its 36 pixels are usable (default 18, i.e. half; training units had 6 to 28 pixels).
#   3. Writes the 20-band predictor raster once (predictors_6x.tif) plus valid_count_6x.tif, then
#      predicts with both coverage models:
#        cover_original.tif  <- outputs/coverage_model_final.rds   (the paper's model)
#        cover_grouped.tif   <- outputs/coverage_model_grouped.rds (grouped-CV alternative)
#      Each has 3 bands (dead, grass, sand) summing to 1, and a .json sidecar.
#
# Run from the project root on euler (renv-pinned R):
#   tile test:  MODE=tile /opt/R/4.3.2/bin/Rscript code/src/build-cover-map.R
#               MODE=tile TILE=c0,r0,nc,nr ...   (window in output cells, 0-based; default 1230,2270,60,60)
#   full map:   MODE=full nohup /opt/R/4.3.2/bin/Rscript code/src/build-cover-map.R > /tmp/cover_map_full.log 2>&1 &
# Other settings (environment): CORES (default 6, never more than 6), MIN_VALID (18), CHUNK_ROWS
# (output rows per work unit, 30), OUT_DIR (outputs/cover_map), FORCE=1 to rebuild everything
# (chunks included).
# Restartable: each work unit is written to OUT_DIR/<run>/chunks/ by an atomic rename and is reused
# on a rerun; the final rasters are assembled from the chunks.
# Chunk invalidation (2026-12-13, after review). Chunks are reused only if chunks/params.json
# matches the current run on all of: settings, chunk geometry (CHUNK_ROWS and the window), the
# source raster's identity (path, size, md5 of the whole file, grid) and an md5 of the predictor
# code (the deparsed functions compute_cell_predictors, summarise_columns, block_to_cells,
# add_hsv, add_ndvi, the constants FILL_VALUE / PRED_*, and the terra version). Otherwise the run
# stops, or with FORCE=1 deletes the chunks and assembled rasters and rebuilds them. Chunk file
# names carry the params md5, each reused chunk's extent, size and band names are checked, every
# rename is checked, and the assembled rasters are rebuilt whenever a chunk was (re)made or differs
# from the md5s recorded at assembly; the cover maps likewise when the predictors or model changed.

# ---- keep BLAS / OpenMP / GDAL single-threaded (euler's OpenBLAS would otherwise use every core)
if (Sys.getenv("OPENBLAS_NUM_THREADS") == "") {
  self <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  st <- system2(file.path(R.home("bin"), "Rscript"), shQuote(self),
                env = c("OPENBLAS_NUM_THREADS=1", "OMP_NUM_THREADS=1", "GDAL_NUM_THREADS=1"))
  quit(save = "no", status = st)
}

suppressPackageStartupMessages({
  library(terra); library(glmnet); library(recipes); library(jsonlite); library(parallel)
})
md5_text <- function(x) digest::digest(paste(x, collapse = "\n"), algo = "md5", serialize = FALSE)
source("code/src/spatial-utils.R")           # add_hsv(), add_ndvi(): the training set's own definitions
source("code/src/cover-map-utils.R")

MODE       <- Sys.getenv("MODE", "tile")
CORES      <- min(as.integer(Sys.getenv("CORES", "6")), 6L)          # hard cap: other jobs share euler
MIN_VALID  <- as.integer(Sys.getenv("MIN_VALID", "18"))
CHUNK_ROWS <- as.integer(Sys.getenv("CHUNK_ROWS", "30"))
OUT_DIR    <- Sys.getenv("OUT_DIR", "outputs/cover_map")
FORCE      <- Sys.getenv("FORCE", "0") == "1"
FACT       <- 6L
ORTHO_PATH <- "raw_data/drone_sitched/ortho.tif"
MODELS <- list(
  original = list(file = "outputs/coverage_model_final.rds",   out = "cover_original"),
  grouped  = list(file = "outputs/coverage_model_grouped.rds", out = "cover_grouped"))
GTIFF_OPT <- c("COMPRESS=DEFLATE", "PREDICTOR=3", "TILED=YES", "BIGTIFF=IF_SAFER")
stopifnot(MODE %in% c("tile", "full"), MIN_VALID >= 2, MIN_VALID <= FACT^2, CORES >= 1)
terraOptions(progress = 0)

say <- function(...) { m <- sprintf(...); cat(format(Sys.time(), "%H:%M:%S "), m, "\n", sep = ""); flush.console() }

# ---- 1. the orthomosaic
ortho <- rast(ORTHO_PATH)
stopifnot(nlyr(ortho) == 6, all(datatype(ortho) == "INT2U"))
rx <- res(ortho)[1]; ry <- res(ortho)[2]
X0 <- xmin(ortho); Y0 <- ymax(ortho)
NR <- nrow(ortho) %/% FACT; NC <- ncol(ortho) %/% FACT     # leftover 3 rows / 2 cols are all fill (checked 2026-12-08)
ortho_info <- list(path = ORTHO_PATH, real_path = normalizePath(ORTHO_PATH), bytes = file.size(ORTHO_PATH),
                   mtime = format(file.mtime(ORTHO_PATH)), nrow = nrow(ortho), ncol = ncol(ortho), bands = names(ortho),
                   datatype = datatype(ortho)[1], res = c(rx, ry), crs = crs(ortho, describe = TRUE)$code,
                   extent = as.vector(ext(ortho)), nodata_flag_in_file = "none", fill_value_treated_as_missing = FILL_VALUE)
say("ortho %s: %d x %d px, %d bands, res %.7f m, EPSG:%s", ortho_info$real_path, nrow(ortho), ncol(ortho),
    nlyr(ortho), rx, ortho_info$crs)
ortho_info$md5 <- unname(tools::md5sum(ORTHO_PATH))          # about 20 s for the 3.9 GB file
say("ortho md5 %s", ortho_info$md5)

# identity of the code that computes the 20 predictors (comments and layout do not count)
dp <- function(f) deparse(get(f), control = c("keepNA", "keepInteger", "niceNames", "showAttributes"))
PRED_FUNS <- c("compute_cell_predictors", "summarise_columns", "block_to_cells", "add_hsv", "add_ndvi")
predictor_code_md5 <- md5_text(c(unlist(lapply(PRED_FUNS, function(f) c(f, dp(f)))),
                                 deparse(list(FILL_VALUE, PRED_VARS, PRED_STATS, PRED_NAMES)),
                                 paste("terra", packageVersion("terra"))))
say("predictor code md5 %s", predictor_code_md5)

# ---- window in output cells (0-based)
if (MODE == "full") {
  win <- c(c0 = 0, r0 = 0, nc = NC, nr = NR)
  run_dir <- OUT_DIR
  chunk_dir <- file.path(OUT_DIR, sprintf("chunks_full_mv%d", MIN_VALID))
} else {
  win <- as.integer(strsplit(Sys.getenv("TILE", "1230,2270,60,60"), ",")[[1]])
  stopifnot(length(win) == 4, !anyNA(win))
  run_dir <- file.path(OUT_DIR, sprintf("tile_c%d_r%d_%dx%d_mv%d", win[1], win[2], win[3], win[4], MIN_VALID))
  chunk_dir <- file.path(run_dir, "chunks")
}
win <- setNames(as.integer(win), c("c0", "r0", "nc", "nr"))
stopifnot(win["c0"] >= 0, win["r0"] >= 0, win["c0"] + win["nc"] <= NC, win["r0"] + win["nr"] <= NR)
dir.create(chunk_dir, recursive = TRUE, showWarnings = FALSE)
cell_ext <- function(c0, r0, nc, nr) {                   # extent of a block of output cells
  c0 <- unname(c0); r0 <- unname(r0); nc <- unname(nc); nr <- unname(nr)
  ext(X0 + c0 * FACT * rx, X0 + (c0 + nc) * FACT * rx, Y0 - (r0 + nr) * FACT * ry, Y0 - r0 * FACT * ry) }

# one run at a time per chunk directory
lock <- file.path(chunk_dir, "LOCK")
if (file.exists(lock)) {
  pid <- readLines(lock)[1]
  if (system2("kill", c("-0", pid), stdout = FALSE, stderr = FALSE) == 0)
    stop("another run (pid ", pid, ") is using ", chunk_dir)
}
writeLines(as.character(Sys.getpid()), lock)          # removed at the end; a stale lock (dead pid) is ignored

pred_file  <- file.path(run_dir, "predictors_6x.tif")
count_file <- file.path(run_dir, "valid_count_6x.tif")
model_files <- file.path(run_dir, paste0(vapply(MODELS, `[[`, "", "out"), ".tif"))
assembled <- c(pred_file, sub("\\.tif$", ".json", pred_file), count_file, model_files, sub("\\.tif$", ".json", model_files))
chunk_bands <- c(PRED_NAMES, "n_valid")

params <- list(fact = FACT, min_valid = MIN_VALID, window = as.list(win), chunk_rows = CHUNK_ROWS,
               ortho = ortho_info$real_path, ortho_bytes = ortho_info$bytes, ortho_md5 = ortho_info$md5,
               ortho_grid = list(nrow = ortho_info$nrow, ncol = ortho_info$ncol, res = ortho_info$res,
                                 extent = ortho_info$extent, crs = ortho_info$crs, bands = ortho_info$bands),
               chunk_bands = chunk_bands, predictor_code_md5 = predictor_code_md5)
params_json <- fromJSON(toJSON(params, auto_unbox = TRUE, digits = NA))
params_md5 <- md5_text(toJSON(params, auto_unbox = TRUE, digits = NA))
pfile <- file.path(chunk_dir, "params.json")
chunk_pattern <- "^pred_r\\d{5}.*\\.tif$|^all\\.vrt$"
wipe <- function(why) {
  say("FORCE=1: %s; deleting chunks in %s and the assembled rasters in %s", why, chunk_dir, run_dir)
  f <- c(list.files(chunk_dir, pattern = chunk_pattern, full.names = TRUE), pfile, assembled[file.exists(assembled)])
  ok <- file.remove(f[file.exists(f)])
  if (!all(ok)) stop("could not delete: ", paste(f[file.exists(f)][!ok], collapse = ", "))
}
if (file.exists(pfile)) {
  old <- fromJSON(pfile)
  differ <- union(setdiff(names(params_json), names(old)), setdiff(names(old), names(params_json)))
  differ <- c(differ, Filter(function(k) k %in% names(old) && !isTRUE(all.equal(old[[k]], params_json[[k]])), names(params_json)))
  if (length(differ)) {
    if (!FORCE) stop("chunks in ", chunk_dir, " were made with different settings, input or predictor code (",
                     paste(unique(differ), collapse = ", "), "); rerun with FORCE=1 to rebuild them, or move them away")
    wipe(paste("parameters differ:", paste(unique(differ), collapse = ", ")))
  } else if (FORCE) wipe("rebuild requested")
} else if (FORCE) wipe("rebuild requested")
if (!file.exists(pfile)) write_json(params, pfile, auto_unbox = TRUE, digits = NA, pretty = TRUE)

# ---- 2. predictors, one chunk of output rows per work unit
starts <- seq(win["r0"], win["r0"] + win["nr"] - 1, by = CHUNK_ROWS)
chunks <- data.frame(r0 = starts, nr = pmin(CHUNK_ROWS, win["r0"] + win["nr"] - starts))
chunks$file <- file.path(chunk_dir, sprintf("pred_r%05d_%s.tif", chunks$r0, substr(params_md5, 1, 10)))
stray <- setdiff(list.files(chunk_dir, pattern = "^pred_r\\d{5}.*\\.tif$", full.names = TRUE), chunks$file)
stray <- stray[!grepl("\\.tmp\\d+\\.tif$", stray)]
if (length(stray)) stop(length(stray), " chunk files in ", chunk_dir, " do not belong to this run (e.g. ", basename(stray[1]),
                        "); rerun with FORCE=1 or move them away")
# a reused chunk must have this run's extent, size, CRS and band names
chunk_problem <- function(i) {
  r <- tryCatch(rast(chunks$file[i]), error = function(e) NULL)
  if (is.null(r)) return("unreadable")
  e <- cell_ext(win["c0"], chunks$r0[i], win["nc"], chunks$nr[i])
  if (nrow(r) != chunks$nr[i] || ncol(r) != win["nc"]) return(sprintf("size %d x %d", nrow(r), ncol(r)))
  if (max(abs(as.vector(ext(r)) - as.vector(e))) > rx / 100) return("extent differs")
  if (!identical(names(r), chunk_bands)) return("band names differ")
  if (!terra::same.crs(r, ortho)) return("CRS differs")
  NA_character_
}
have <- which(file.exists(chunks$file))
probs <- vapply(have, chunk_problem, "")
if (any(!is.na(probs))) stop("existing chunks fail validation: ",
                             paste(basename(chunks$file[have][!is.na(probs)]), probs[!is.na(probs)], sep = ": ", collapse = "; "),
                             "; rerun with FORCE=1 to rebuild")
todo <- which(!file.exists(chunks$file))
say("%s mode: window c0=%d r0=%d, %d x %d cells; %d chunks, %d to do, %d cores, MIN_VALID=%d",
    MODE, win["c0"], win["r0"], win["nc"], win["nr"], nrow(chunks), length(todo), CORES, MIN_VALID)

do_chunk <- function(i) {
  t0 <- Sys.time()
  ch <- chunks[i, ]
  o  <- rast(ORTHO_PATH)                                       # fresh handle in each worker
  e  <- cell_ext(win["c0"], ch$r0, win["nc"], ch$nr)
  w  <- crop(o, e, snap = "near")
  stopifnot(nrow(w) == FACT * ch$nr, ncol(w) == FACT * win["nc"],
            abs(xmin(w) - xmin(e)) < rx / 100, abs(ymax(w) - ymax(e)) < ry / 100)
  w <- w * 1                                                   # into memory once
  p <- compute_cell_predictors(w, FACT, MIN_VALID)
  r <- rast(e, nrows = ch$nr, ncols = unname(win["nc"]), nlyrs = ncol(p), crs = crs(o))
  names(r) <- colnames(p)
  values(r) <- p
  tmp <- sub("\\.tif$", sprintf(".tmp%d.tif", Sys.getpid()), ch$file)
  writeRaster(r, tmp, datatype = "FLT4S", gdal = GTIFF_OPT, overwrite = TRUE)
  if (!file.rename(tmp, ch$file)) stop("could not rename ", tmp, " to ", ch$file)
  sprintf("chunk r%05d (%d rows) %.1f s", ch$r0, ch$nr, as.numeric(difftime(Sys.time(), t0, units = "secs")))
}

t_pred <- Sys.time()
if (length(todo)) {
  res <- mclapply(todo, function(i) tryCatch(do_chunk(i), error = function(e) structure(conditionMessage(e), class = "chunk_error")),
                  mc.cores = CORES, mc.preschedule = FALSE)
  bad <- vapply(res, inherits, logical(1), "chunk_error")
  for (m in res[!bad]) say("%s", m)
  if (any(bad)) stop(sum(bad), " chunks failed (rerun to retry): ", paste(unique(unlist(res[bad])), collapse = "; "))
}
secs_pred <- as.numeric(difftime(Sys.time(), t_pred, units = "secs"))
say("predictor chunks done in %.1f s", secs_pred)

# ---- assemble predictors_6x.tif (20 bands) and valid_count_6x.tif
atomic_write <- function(r, f, ...) {
  tmp <- sub("\\.tif$", ".tmp.tif", f); writeRaster(r, tmp, overwrite = TRUE, ...)
  if (!file.rename(tmp, f)) stop("could not rename ", tmp, " to ", f)
}
stopifnot(all(file.exists(chunks$file)))
chunk_md5 <- unname(tools::md5sum(chunks$file))
pred_json <- sub("\\.tif$", ".json", pred_file)
prev <- if (file.exists(pred_json)) tryCatch(fromJSON(pred_json), error = function(e) NULL) else NULL
why <- if (FORCE) "FORCE=1" else if (!file.exists(pred_file) || !file.exists(count_file)) "missing" else
  if (length(todo)) "chunks were (re)made" else if (is.null(prev$params_md5) || prev$params_md5 != params_md5) "made with other parameters" else
  if (!identical(prev$chunk_md5, chunk_md5)) "chunks differ from those it was assembled from" else NA_character_
rebuilt_predictors <- !is.na(why)
if (rebuilt_predictors) {
  # everything assembled from the old chunks goes first, so a failure cannot leave a stale pairing
  old_files <- assembled[file.exists(assembled)]
  if (length(old_files) && !all(file.remove(old_files))) stop("could not delete old assembled files in ", run_dir)
  v <- vrt(chunks$file, filename = file.path(chunk_dir, "all.vrt"), overwrite = TRUE)
  stopifnot(nrow(v) == win["nr"], ncol(v) == win["nc"])
  names(v) <- chunk_bands
  atomic_write(v[[PRED_NAMES]], pred_file, datatype = "FLT4S", gdal = GTIFF_OPT, names = PRED_NAMES)
  atomic_write(v[["n_valid"]], count_file, datatype = "INT1U", gdal = c("COMPRESS=DEFLATE", "TILED=YES"), names = "n_valid")
  say("wrote %s and %s (%s)", pred_file, count_file, why)
} else say("%s is up to date with its chunks; not rebuilt", pred_file)
pred_md5 <- unname(tools::md5sum(pred_file))

# ---- provenance shared by the sidecars
git <- function(...) tryCatch(system2("git", c(...), stdout = TRUE, stderr = FALSE), error = function(e) NA_character_, warning = function(w) NA_character_)
my_files <- c("code/src/build-cover-map.R", "code/src/cover-map-utils.R", "code/src/spatial-utils.R")
prov <- list(
  date = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), host = Sys.info()[["nodename"]], mode = MODE,
  git_commit = git("rev-parse", "HEAD")[1],
  scripts_uncommitted_changes = length(git("status", "--porcelain", "--", my_files)) > 0,
  script_md5 = as.list(tools::md5sum(my_files)),
  source_ortho = ortho_info,
  aggregation_factor = FACT, cell_size_m = FACT * rx, grid_origin = c(xmin = X0, ymax = Y0),
  full_grid_cells = c(ncol = NC, nrow = NR), window_cells_0based = as.list(win),
  missing_data_rule = sprintf(paste("pixel unusable if any band == %d (fill) or any of hue/saturation/value/ndvi is NA;",
                                    "cell predicted only if >= %d of %d pixels usable"), FILL_VALUE, MIN_VALID, FACT^2),
  predictor_definitions = "code/src/cover-map-utils.R header; same as code/src/create-multinomial-training-set.R",
  predictors_file = pred_file,
  software = list(R = R.version.string, terra = as.character(packageVersion("terra")),
                  glmnet = as.character(packageVersion("glmnet")), recipes = as.character(packageVersion("recipes"))))

# ---- 3. predict with both models
pr <- rast(pred_file)
stopifnot(identical(names(pr), PRED_NAMES))
X  <- values(pr, mat = TRUE)                 # cells x 20 (full map: ~7.7M x 20 doubles, ~1.2 GB)
ok <- which(stats::complete.cases(X))
say("%d of %d cells have predictors", length(ok), nrow(X))
for (nm in names(MODELS)) {
  spec <- MODELS[[nm]]
  out_file <- file.path(run_dir, paste0(spec$out, ".tif"))
  side_file <- sub("\\.tif$", ".json", out_file)
  prev_side <- if (file.exists(side_file)) tryCatch(fromJSON(side_file), error = function(e) NULL) else NULL
  if (!FORCE && !rebuilt_predictors && file.exists(out_file) && identical(prev_side$predictors_md5, pred_md5) &&
      identical(prev_side$model$md5, unname(tools::md5sum(spec$file)))) { say("%s is up to date; not rebuilt", out_file); next }
  m <- readRDS(spec$file)
  stopifnot(setequal(m$predictors, PRED_NAMES))
  f <- if (nm == "original") predict_original else predict_grouped
  P <- matrix(NA_real_, nrow(X), 3, dimnames = list(NULL, c("dead", "grass", "sand")))
  for (b in split(ok, ceiling(seq_along(ok) / 1e6))) P[b, ] <- f(m, X[b, , drop = FALSE])
  stopifnot(max(abs(rowSums(P[ok, , drop = FALSE]) - 1)) < 1e-9)
  r <- rast(pr, nlyrs = 3); names(r) <- c("dead", "grass", "sand"); values(r) <- P
  atomic_write(r, out_file, datatype = "FLT4S", gdal = GTIFF_OPT, names = c("dead", "grass", "sand"))
  lam <- if (nm == "original") m$best_lambda else m$lambda_min
  side <- c(list(output = out_file, bands = c("dead", "grass", "sand"),
                 model = list(name = nm, file = spec$file, md5 = unname(tools::md5sum(spec$file)),
                              lambda = lam, lambda_rule = if (nm == "original") "best_lambda (bootstrap one-SE-style rule)" else "lambda_min (grouped nested CV)",
                              predictor_order = rownames(m$glmnet$beta[[1]]),
                              standardisation = if (nm == "original") "bake(recipe): training-split means/SDs" else "scale(center, scale) stored in the model"),
                 cells_predicted = length(ok), predictors_md5 = pred_md5,
                 row_sum_max_abs_error_before_float32 = max(abs(rowSums(P[ok, , drop = FALSE]) - 1))), prov)
  write_json(side, sub("\\.tif$", ".json", out_file), auto_unbox = TRUE, digits = NA, pretty = TRUE)
  say("wrote %s (lambda %.6g)", out_file, lam)
}
if (rebuilt_predictors)
  write_json(c(list(output = pred_file, bands = PRED_NAMES, extra_file = count_file,
                    seconds_predictor_stage = secs_pred, cores = CORES, chunk_rows = CHUNK_ROWS,
                    params_md5 = params_md5, params = params, chunk_files = basename(chunks$file), chunk_md5 = chunk_md5,
                    predictors_md5 = pred_md5), prov),
             pred_json, auto_unbox = TRUE, digits = NA, pretty = TRUE)
unlink(lock)
say("done: %s", run_dir)
