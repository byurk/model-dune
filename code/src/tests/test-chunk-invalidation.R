# Test of chunk invalidation in build-cover-map.R (added 2026-12-13), on the 60 x 60 cell tile
# (TILE=1230,2270,60,60; CHUNK_ROWS=20 gives 3 chunks). Everything is written under TEST_DIR
# (default /tmp/safeguards/chunks); outputs/ is only read (ortho, models, the existing tile).
#
# Code roots under TEST_DIR/roots/, each with code/src and links to raw_data, clean_data, outputs:
#   old      code/src at OLD_COMMIT (before the safeguard)       new      this worktree's code/src
#   old_mod  old with one predictor changed trivially            new_mod  new with the same change
# The change: hue is multiplied by 1.001 inside compute_cell_predictors() (cover-map-utils.R).
#
#   o1-o3  old code: a resumed run after the change, even with FORCE=1, reuses the stale chunks and
#          its predictors equal the unchanged run, not a clean run of the changed code.
#   n0     new code, clean run: predictors and both cover maps equal the old code's and the existing
#          outputs/cover_map/tile_c1230_r2270_60x60_mv18 (no output changes).
#   n1     new_mod resumed on new's chunks: stops (predictor code md5 differs).
#   n2     new_mod resumed with FORCE=1: rebuilds, and equals a clean new_mod run (n3).
#   n4     new resumed on the new_mod chunks: stops.  n5  CHUNK_ROWS changed: stops.
#   n6     a chunk replaced by another chunk's file (wrong extent): stops.
#   n7     one chunk deleted: only it is rebuilt, the assembled rasters are rebuilt and equal n0.
#   n8     rerun with nothing changed: nothing rebuilt.
# Run from the project root:  /opt/R/4.3.2/bin/Rscript code/src/tests/test-chunk-invalidation.R
suppressPackageStartupMessages(library(terra))
TEST_DIR <- Sys.getenv("TEST_DIR", "/tmp/safeguards/chunks")
OLD_COMMIT <- Sys.getenv("OLD_COMMIT", "8ea3260")
TILE <- "1230,2270,60,60"; TILE_NAME <- "tile_c1230_r2270_60x60_mv18"
EXISTING <- file.path("outputs/cover_map", TILE_NAME)
stopifnot(!startsWith(normalizePath(TEST_DIR, mustWork = FALSE), normalizePath("outputs")))
unlink(TEST_DIR, recursive = TRUE); dir.create(file.path(TEST_DIR, "roots"), recursive = TRUE)
project <- normalizePath(".")
rscript <- file.path(R.home("bin"), "Rscript")
results <- list()
report <- function(name, ok) { results[[name]] <<- isTRUE(ok); cat(sprintf("RESULT %-86s %s\n", name, if (isTRUE(ok)) "PASS" else "FAIL")) }

modify <- function(file) {
  s <- readLines(file); i <- grep("x <- v[, vn]; x[!valid] <- NA", s, fixed = TRUE); stopifnot(length(i) == 1)
  s[i] <- paste0(s[i], "; if (vn == \"hue\") x <- x * 1.001   # TEST: trivial predictor change")
  writeLines(s, file)
}
mkroot <- function(name, from, mod) {
  r <- file.path(TEST_DIR, "roots", name); dir.create(file.path(r, "code", "src"), recursive = TRUE)
  for (d in c("raw_data", "clean_data", "outputs")) file.symlink(file.path(project, d), file.path(r, d))
  for (f in c("build-cover-map.R", "cover-map-utils.R", "spatial-utils.R")) {
    dst <- file.path(r, "code", "src", f)
    if (from == "old") writeLines(system2("git", c("-C", project, "show", paste0(OLD_COMMIT, ":code/src/", f)), stdout = TRUE), dst)
    else file.copy(file.path(project, "code", "src", f), dst)
  }
  if (mod) modify(file.path(r, "code", "src", "cover-map-utils.R"))
  r
}
roots <- list(old = mkroot("old", "old", FALSE), old_mod = mkroot("old_mod", "old", TRUE),
              new = mkroot("new", "new", FALSE), new_mod = mkroot("new_mod", "new", TRUE))
k <- 0
run <- function(root, out, env = character()) {
  k <<- k + 1; log <- file.path(TEST_DIR, sprintf("run%02d_%s.log", k, basename(root)))
  e <- c("MODE=tile", paste0("TILE=", TILE), "CHUNK_ROWS=20", "CORES=1", paste0("OUT_DIR=", out), env)
  cmd <- sprintf("cd %s && env %s %s code/src/build-cover-map.R > %s 2>&1", shQuote(root), paste(shQuote(e), collapse = " "),
                 shQuote(rscript), shQuote(log))
  st <- system(cmd)
  lg <- readLines(log)
  cat(sprintf("  run %02d %-8s OUT_DIR=%s %s -> exit %d\n", k, basename(root), sub(paste0(TEST_DIR, "/"), "", out), paste(env, collapse = " "), st))
  for (l in grep("Error|stop|FORCE=1:|wrote|not rebuilt|up to date|to do", lg, value = TRUE)) cat("      |", l, "\n")
  list(status = st, log = lg)
}
out <- function(name) file.path(TEST_DIR, "out", name)
tile <- function(o, f = "predictors_6x.tif") file.path(o, TILE_NAME, f)
vals <- function(f) values(rast(f))
same <- function(a, b) isTRUE(all.equal(vals(a), vals(b), tolerance = 0))
maps <- c("predictors_6x.tif", "valid_count_6x.tif", "cover_original.tif", "cover_grouped.tif")

cat("\n== old code ==\n")
r1 <- run(roots$old, out("old"))
report("o0 old code, clean run, equals the existing tile outputs (all 4 rasters)",
       r1$status == 0 && all(sapply(maps, function(m) same(tile(out("old"), m), file.path(EXISTING, m)))))
snap <- file.path(TEST_DIR, "snap"); dir.create(snap)
for (m in maps) file.copy(tile(out("old"), m), file.path(snap, m))
r2 <- run(roots$old_mod, out("old"), "FORCE=1")
r3 <- run(roots$old_mod, out("old_mod_clean"))
report("o1 the predictor change alters the predictors (clean runs differ)", !same(file.path(snap, maps[1]), tile(out("old_mod_clean"))))
report("o2 old code, changed predictor, resumed with FORCE=1: reuses stale chunks (equals unchanged run, all 4 rasters)",
       r2$status == 0 && any(grepl("0 to do", r2$log)) && !same(tile(out("old")), tile(out("old_mod_clean"))) &&
         all(sapply(maps, function(m) same(tile(out("old"), m), file.path(snap, m)))))

cat("\n== new code ==\n")
n0 <- run(roots$new, out("new"))
report("n0 new code, clean run, equals old code and the existing tile outputs (all 4 rasters)",
       n0$status == 0 && all(sapply(maps, function(m) same(tile(out("new"), m), file.path(EXISTING, m)) && same(tile(out("new"), m), file.path(snap, m)))))
n1 <- run(roots$new_mod, out("new"))
report("n1 changed predictor, resumed: stops (predictor_code_md5 differs)",
       n1$status != 0 && any(grepl("predictor_code_md5", n1$log)) && same(tile(out("new")), file.path(snap, maps[1])))
n2 <- run(roots$new_mod, out("new"), "FORCE=1")
n3 <- run(roots$new_mod, out("new_mod_clean"))
report("n2 changed predictor, resumed with FORCE=1: rebuilds, equals a clean run of the changed code (all 4 rasters)",
       n2$status == 0 && n3$status == 0 && all(sapply(maps, function(m) same(tile(out("new"), m), tile(out("new_mod_clean"), m)))) &&
         any(grepl("3 to do", n2$log)))
report("n2' and the changed code's maps differ from the unchanged code's", !same(tile(out("new")), file.path(snap, maps[1])))
n4 <- run(roots$new, out("new"))
report("n4 unchanged code resumed on the changed code's chunks: stops", n4$status != 0 && any(grepl("predictor_code_md5", n4$log)))
n0b <- run(roots$new, out("new_b"))
n5 <- run(roots$new, out("new_b"), "CHUNK_ROWS=25")
report("n5 CHUNK_ROWS changed on resume: stops", n0b$status == 0 && n5$status != 0 && any(grepl("chunk_rows", n5$log)))
# n6: a chunk replaced by another chunk's file (same name, wrong extent)
cd <- file.path(out("new_b"), TILE_NAME, "chunks"); ch <- sort(list.files(cd, "^pred_r.*\\.tif$", full.names = TRUE))
tmpcopy <- file.path(TEST_DIR, "chunk_backup.tif"); file.copy(ch[1], tmpcopy)
file.copy(ch[2], ch[1], overwrite = TRUE)
n6 <- run(roots$new, out("new_b"))
report("n6 a chunk with the wrong extent: stops", n6$status != 0 && any(grepl("fail validation", n6$log)))
file.copy(tmpcopy, ch[1], overwrite = TRUE)
# n7: one chunk deleted -> only it is rebuilt, assembled rasters rebuilt, equal to n0
file.remove(ch[2])
n7 <- run(roots$new, out("new_b"))
report("n7 one chunk deleted: 1 to do, assembled rasters rebuilt and equal the clean run",
       n7$status == 0 && any(grepl("1 to do", n7$log)) && any(grepl("chunks were \\(re\\)made", n7$log)) &&
         all(sapply(maps, function(m) same(tile(out("new_b"), m), file.path(EXISTING, m)))))
n8 <- run(roots$new, out("new_b"))
report("n8 rerun with nothing changed: nothing rebuilt",
       n8$status == 0 && any(grepl("0 to do", n8$log)) && sum(grepl("up to date", n8$log)) == 3)

cat("\nSUMMARY:", sum(unlist(results)), "of", length(results), "checks passed\n")
if (!all(unlist(results))) quit(status = 1)
