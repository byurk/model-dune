# Terrain strata: do the training quadrats cover the terrain that drives the slope x aspect result,
# and can a reader judge steep south-west versus steep east ground by eye? Two diagnostics asked for
# in the 12-13 review (astra_6_3_review_Dec_2027.md, finding 3 and reply sections 2 and 3).
#
# ---- Definitions ---------------------------------------------------------------------------------
# Terrain exactly as terrain-cover-models.R, at its scale:
#   dem_1m.tif / slope_1m.tif (outputs/cover_map/complex_scale; the photogrammetric SURFACE model
#   dem.tif averaged 9 x 9 cells to 0.987 m, slope in degrees by terra::terrain, 8 neighbours).
#   aspect_1m = terra::terrain(dem_1m, "aspect", 8 neighbours), clockwise from north.
#   east = sin(slope) sin(aspect), north = sin(slope) cos(aspect), at 1 m.
#   slope, east, north resampled bilinear onto the 0.329 m map grid and averaged over the study-area
#   map cells (final_mask_reason == 0) of each 2 m cell (edges at even metres: i2 = floor((x -
#   561800)/2), j2 = floor((4728600 - y)/2)). 2 m aspect = atan2(east, north), degrees mod 360.
#   Slope class: [0, 5), [5, 15), [15, Inf) degrees. Sector: 8 x 45 deg centred on N, NE, ... .
# Domain: every 2 m cell with at least one study-area map cell, so stratum areas add to the study
#   area. (terrain-cover-models.R kept only 2 m cells >= 75% in the study area; that subset is
#   used here only for the agreement check against its sand_slope_aspect.csv.)
#   Map statistics per stratum (cover, out-of-range share) are over study-area map cells.
# Quadrats: footprints from the surveyed corners (coord_layer.shp, corners c, i, ii; as
#   map-rebuild/review_2026-12-12/stats/check1.R). A quadrat is placed by its centre (c + iii)/2,
#   a quarter-quadrat by the centre of its quarter. Each centre takes the stratum of the 2 m cell it
#   falls in. If that 2 m cell has no study-area map cell, the point is reported as outside.
# Held-out predictions: nested_cv_predictions.rds, scheme B (whole spatial blocks held out), the
#   lambda_min predictions (min_*), observed obs_*; grass = live. Error = predicted - observed.
# Blocks: "spatial blocks" for quadrats = the 10 clusters of quadrat_clusters.csv. "100 m blocks"
#   for ground = 100 m squares anchored at the map's lower-left corner (as terrain-cover-models.R).
#
# Contact sheets: four classes by the stratum of the patch's centre 2 m cell (>= 75% study area):
#   steep SW (>= 15 deg, SW), steep E (>= 15 deg, E), steep other (>= 15 deg, other six sectors),
#   gentle (< 5 deg, any). Patch = 8 m x 8 m square on the 2 m cell centre, >= 80% of its map cells in
#   the study area, patches do not overlap. Per class: 100 m blocks shuffled (fixed seed), one patch
#   per block in that order, candidates within a block in random order; a second pass over blocks
#   only if fewer than 15 blocks qualify. All 60 shuffled with the same seed and numbered 1-60.
#   Imagery: ortho.tif full resolution (5.5 cm), true colour = bands 3, 2, 1; 65535 = fill, set to NA
#   before the stretch. One stretch for all tiles: per band, 1st and 99th percentile of all valid
#   pixels pooled over the 60 tiles, linear, clipped to [0, 1], then gamma 0.7 (x^0.7) to lift the
#   dark vegetation; the same for every tile.
#
# Inputs (run from ~/repos/model-dune on euler): outputs/cover_map/{cover_grouped,final_mask_reason,
#   n_out_of_range}.tif, outputs/cover_map/complex_scale/{dem_1m,slope_1m}.tif,
#   raw_data/drone_sitched/coord_layer.shp, raw_data/ortho/ortho.tif, clean_data/quad-data-xgb_model_final.rds,
#   outputs/coverage_model_grouped/{nested_cv_predictions.rds,quadrat_clusters.csv}
# Outputs (new folder outputs/cover_map/terrain_strata/):
#   strata_table.csv, footprint_vs_observed.csv, steep_sw_e_range_blocks.csv, quarter_quadrats.csv,
#   checks.csv, contact_key.csv, contact_scoring.csv, sheet_blind_{1..4}.png, sheet_key_{1..4}.png,
#   run_info.json, run_log.txt (from the run command)
# Run:  OMP_NUM_THREADS=1 nohup /opt/R/4.3.2/bin/Rscript code/src/terrain-strata.R \
#         > outputs/cover_map/terrain_strata/run_log.txt 2>&1 &
suppressPackageStartupMessages({library(terra); library(data.table); library(jsonlite); library(grid)})
terraOptions(threads = 1); setDTthreads(1)
out <- "outputs/cover_map/terrain_strata"; dir.create(out, showWarnings = FALSE, recursive = TRUE)
SEED <- 20261213
MASK_MD5 <- "0fa235f71b613552ccd4f53e577ab477"
PATCH <- 8; N_PER <- 15; MIN_KEPT <- 0.8; GAMMA <- 0.7
sect <- c("N", "NE", "E", "SE", "S", "SW", "W", "NW")
slev <- c("< 5 deg", "5-15 deg", ">= 15 deg")
classes <- c("dead", "live", "sand")
t_start <- Sys.time()

stopifnot(unname(tools::md5sum("outputs/cover_map/final_mask_reason.tif")) == MASK_MD5)
reason_r <- rast("outputs/cover_map/final_mask_reason.tif"); cg_r <- rast("outputs/cover_map/cover_grouped.tif")
nout_r <- rast("outputs/cover_map/n_out_of_range.tif")
stopifnot(compareGeom(reason_r, cg_r), compareGeom(reason_r, nout_r))
cell_m2 <- prod(res(reason_r)); e <- ext(reason_r)

# ---- terrain onto the map grid, then 2 m cells (as terrain-cover-models.R) -------------------------
dem1 <- rast("outputs/cover_map/complex_scale/dem_1m.tif"); slope1 <- rast("outputs/cover_map/complex_scale/slope_1m.tif")
asp1 <- terrain(dem1, v = "aspect", unit = "degrees", neighbors = 8)
east1 <- sin(slope1 * pi / 180) * sin(asp1 * pi / 180)
north1 <- sin(slope1 * pi / 180) * cos(asp1 * pi / 180)
bil <- function(r) values(resample(r, reason_r, method = "bilinear"))[, 1]
reason <- values(reason_r)[, 1]; kept <- !is.na(reason) & reason == 0
cg <- values(cg_r); xy <- xyFromCell(reason_r, seq_len(ncell(reason_r)))
dt <- data.table(cell = seq_len(ncell(reason_r)), i2 = floor((xy[, 1] - 561800) / 2), j2 = floor((4728600 - xy[, 2]) / 2),
                 kept, dead = cg[, 1], live = cg[, 2], sand = cg[, 3], oor = values(nout_r)[, 1] >= 1,
                 slope = bil(slope1), east = bil(east1), north = bil(north1))
rm(cg, xy); invisible(gc())
area_study <- sum(dt$kept) * cell_m2
cat(sprintf("study area: %d map cells, %.1f m2\n", sum(dt$kept), area_study))
stopifnot(!anyNA(dt[kept == TRUE, .(dead, live, sand, oor)]))
g2 <- dt[, .(n_all = .N, n_kept = sum(kept), slope = mean(slope[kept]), east = mean(east[kept]), north = mean(north[kept]),
             slope_all = mean(slope, na.rm = TRUE), east_all = mean(east, na.rm = TRUE), north_all = mean(north, na.rm = TRUE)),
         by = .(i2, j2)]
g2[, `:=`(E = 561800 + 2 * i2 + 1, N = 4728600 - 2 * j2 - 1, frac = n_kept / n_all)]
assign_stratum <- function(s, ea, no) {
  asp <- (atan2(ea, no) * 180 / pi) %% 360
  list(aspect = asp, sector = factor(sect[floor(((asp + 22.5) %% 360) / 45) + 1], sect),
       slope_class = cut(s, c(0, 5, 15, Inf), labels = slev, right = FALSE, include.lowest = TRUE))
}
g2[, c("aspect", "sector", "slope_class") := assign_stratum(slope, east, north)]
g2[, block100 := paste(floor((E - e$xmin) / 100), floor((N - e$ymin) / 100))]
dt <- merge(dt[kept == TRUE, .(cell, i2, j2, dead, live, sand, oor, slope_m = slope, east_m = east, north_m = north)],
            g2[, .(i2, j2, slope_class, sector, block100, frac)], by = c("i2", "j2"))
n_noterrain <- dt[is.na(slope_class) | is.na(sector), .N]
cat("study-area map cells in 2 m cells with no terrain value:", n_noterrain, "\n")

# ---- quadrats and quarter-quadrat footprints (as check1.R) ------------------------------------------
v <- vect("raw_data/drone_sitched/coord_layer.shp"); vd <- as.data.frame(v); gg <- geom(v)[, c("x", "y")]
polys <- list(); qq <- list(); qc <- list()
for (q in unique(vd$id)) {
  cc <- gg[vd$id == q & vd$corner == "c", ]; ii <- gg[vd$id == q & vd$corner == "i", ]; i2 <- gg[vd$id == q & vd$corner == "ii", ]
  if (det(rbind(i2 - cc, ii - cc)) < 0) { t <- ii; ii <- i2; i2 <- t }
  i3 <- ii + (i2 - cc); s1 <- (cc + ii) / 2; s2 <- (ii + i3) / 2; s3 <- (i2 + i3) / 2; s4 <- (cc + i2) / 2; m <- (cc + i3) / 2
  P <- list(zero = rbind(cc, s1, m, s4, cc), one = rbind(s1, ii, s2, m, s1), two = rbind(s4, m, s3, i2, s4), three = rbind(m, s2, i3, s3, m))
  for (nm in names(P)) {
    polys[[length(polys) + 1]] <- P[[nm]]
    ctr <- colMeans(P[[nm]][1:4, ])
    qq[[length(qq) + 1]] <- data.table(qkey = paste0(q, "_", nm), quadrat = q, x = ctr[1], y = ctr[2])
  }
  qc[[length(qc) + 1]] <- data.table(quadrat = q, x = m[1], y = m[2])
}
pv <- vect(do.call(rbind, lapply(seq_along(polys), function(j) cbind(object = j, part = 1, polys[[j]]))), type = "polygons", crs = crs(v))
qq <- rbindlist(qq); qc <- rbindlist(qc); pv$qkey <- qq$qkey
clus <- fread("outputs/coverage_model_grouped/quadrat_clusters.csv")
qc[, cluster := clus$cluster[match(quadrat, clus$quadrat)]]; qq[, cluster := clus$cluster[match(quadrat, clus$quadrat)]]
stopifnot(nrow(qc) == 50, nrow(qq) == 200, !anyNA(qc$cluster))
place <- function(p) {
  p <- copy(p); p[, `:=`(i2 = floor((x - 561800) / 2), j2 = floor((4728600 - y) / 2))]
  p <- merge(p, g2[, .(i2, j2, n_kept, frac, slope, east, north, slope_all, east_all, north_all)], by = c("i2", "j2"), all.x = TRUE, sort = FALSE)
  p[, in_study := !is.na(n_kept) & n_kept > 0]
  p[, c("aspect", "sector", "slope_class") := assign_stratum(slope, east, north)]
  # terrain of the 2 m cell from all its map cells, for points whose 2 m cell is outside the study area
  p[, c("aspect_all", "sector_all", "slope_class_all") := assign_stratum(slope_all, east_all, north_all)]
  p
}
qc <- place(qc); qq <- place(qq)
cat("quadrat centres outside the study area:", qc[in_study == FALSE, .N], "; quarter centres outside:", qq[in_study == FALSE, .N], "\n")

raw <- readRDS("clean_data/quad-data-xgb_model_final.rds")
cv <- readRDS("outputs/coverage_model_grouped/nested_cv_predictions.rds")
B <- as.data.table(cv[substr(cv$label, 1, 1) == "B", ])
stopifnot(nrow(B) == 200, !anyDuplicated(B$row))
B[, qkey := raw$quadrant_key[row]]
Yp <- as.matrix(raw[, c("dead", "grass", "sand")]); Yp <- Yp / rowSums(Yp)
stopifnot(max(abs(B$obs_dead - Yp[B$row, 1])) < 1e-6, max(abs(B$obs_sand - Yp[B$row, 3])) < 1e-6)
qq <- merge(qq, B[, .(qkey, obs_dead, obs_live = obs_grass, obs_sand, pred_dead = min_dead, pred_live = min_grass, pred_sand = min_sand)],
            by = "qkey", all.x = TRUE)
stopifnot(!anyNA(qq$obs_dead))

# ---- Table A1: strata --------------------------------------------------------------------------------
stratum_rows <- function(sc_filter, sector_filter, label_sc, label_sec) {
  m <- dt[slope_class %in% sc_filter & sector %in% sector_filter]
  qd <- qc[in_study & slope_class %in% sc_filter & sector %in% sector_filter]
  qr <- qq[in_study & slope_class %in% sc_filter & sector %in% sector_filter]
  r <- data.table(slope_class = label_sc, sector = label_sec, area_ha = nrow(m) * cell_m2 / 1e4,
                  n_quadrats = nrow(qd), n_quarters = nrow(qr), n_spatial_blocks = uniqueN(qd$cluster),
                  map_dead = mean(m$dead), map_live = mean(m$live), map_sand = mean(m$sand), share_oor = mean(m$oor),
                  n_heldout = nrow(qr))
  for (k in classes) {
    r[[paste0("obs_", k)]] <- if (nrow(qr)) mean(qr[[paste0("obs_", k)]]) else NA_real_
    r[[paste0("pred_", k)]] <- if (nrow(qr)) mean(qr[[paste0("pred_", k)]]) else NA_real_
    r[[paste0("err_", k)]] <- if (nrow(qr)) mean(qr[[paste0("pred_", k)]] - qr[[paste0("obs_", k)]]) else NA_real_
  }
  r
}
tabA <- rbindlist(c(
  lapply(slev, function(s) rbindlist(lapply(sect, function(a) stratum_rows(s, a, s, a)))),
  list(stratum_rows("< 5 deg", sect, "< 5 deg", "all (pooled)"),
       stratum_rows(slev, sect, "all", "all (total)"))))
tabA <- rbind(tabA[1:8], tabA[25], tabA[9:24], tabA[26])
cat("\n== Table A1: strata ==\n"); print(tabA, digits = 3)
fwrite(tabA, file.path(out, "strata_table.csv"))
fwrite(qq[, .(qkey, quadrat, cluster, x, y, in_study, frac_2m = frac, slope, aspect, sector, slope_class,
              slope_all, aspect_all, sector_all, slope_class_all,
              obs_dead, obs_live, obs_sand, pred_dead, pred_live, pred_sand)], file.path(out, "quarter_quadrats.csv"))
cat("\nquarter-quadrats by stratum (slope class x sector):\n"); print(dcast(qq[in_study == TRUE], slope_class ~ sector, fun.aggregate = length, value.var = "qkey"))
cat("\nquadrats by stratum:\n"); print(dcast(qc[in_study == TRUE], slope_class ~ sector, fun.aggregate = length, value.var = "quadrat"))
cat("\nquadrat centres per slope class, with 2 m slope of all quadrats: \n"); print(summary(qc$slope))

# ---- Table A2: map at the footprints vs observed vs study area ---------------------------------------
kept_r <- setValues(rast(reason_r), as.numeric(kept))
ex <- extract(c(cg_r, kept_r), pv, exact = TRUE, ID = TRUE)
names(ex) <- c("ID", "dead", "live", "sand", "kept", "fraction")
ex <- as.data.table(ex)
fp <- ex[, .(m_dead = weighted.mean(dead, fraction, na.rm = TRUE), m_live = weighted.mean(live, fraction, na.rm = TRUE),
             m_sand = weighted.mean(sand, fraction, na.rm = TRUE), kept_share = weighted.mean(kept, fraction),
             k_dead = if (any(kept == 1)) weighted.mean(dead[kept == 1], fraction[kept == 1]) else NA_real_,
             k_live = if (any(kept == 1)) weighted.mean(live[kept == 1], fraction[kept == 1]) else NA_real_,
             k_sand = if (any(kept == 1)) weighted.mean(sand[kept == 1], fraction[kept == 1]) else NA_real_), by = ID]
fp[, qkey := pv$qkey[ID]]
qq <- merge(qq, fp, by = "qkey")
stopifnot(nrow(qq) == 200)
site <- dt[, .(dead = mean(dead), live = mean(live), sand = mean(sand))]
tabB <- rbindlist(lapply(classes, function(k) {
  ob <- qq[[paste0("obs_", k)]]; mp <- qq[[paste0("m_", k)]]; sub <- !is.na(qq[[paste0("k_", k)]])
  data.table(class = k, n_all = 200L, observed = mean(ob), map_footprints = mean(mp), map_minus_obs = mean(mp - ob),
             cor_map_obs = cor(mp, ob), heldout_pred_B = mean(qq[[paste0("pred_", k)]]),
             n_with_kept = sum(sub), observed_sub = mean(ob[sub]), map_kept_cells_sub = mean(qq[[paste0("k_", k)]][sub]),
             study_area = site[[k]])
}))
cat("\n== Table A2: map over the 200 footprints vs observed vs study area ==\n"); print(tabB, digits = 4)
cat("footprints: mean study-area share", round(mean(qq$kept_share), 3), "; with none", sum(qq$kept_share == 0),
    "; fully inside", sum(qq$kept_share > 0.999), "\n")
fwrite(tabB, file.path(out, "footprint_vs_observed.csv"))

# ---- Table A3: steep SW and E by range, and 100 m blocks ---------------------------------------------
tabC <- rbindlist(lapply(c("SW", "E"), function(a) {
  m <- dt[slope_class == ">= 15 deg" & sector == a]
  bl <- m[, .N, by = block100][order(-N)]
  rbindlist(lapply(c("all", "in range", "out of range"), function(w) {
    mm <- switch(w, all = m, `in range` = m[oor == FALSE], `out of range` = m[oor == TRUE])
    data.table(stratum = paste(">= 15 deg", a), cells = w, area_m2 = nrow(mm) * cell_m2, share_of_stratum = nrow(mm) / nrow(m),
               map_sand = mean(mm$sand), map_dead = mean(mm$dead), map_live = mean(mm$live),
               n_blocks100 = uniqueN(mm$block100), share_top3_blocks = sum(head(mm[, .N, by = block100][order(-N)]$N, 3)) / nrow(mm))
  }))
}))
cat("\n== Table A3: steep SW and E, in and out of training range ==\n"); print(tabC, digits = 3)
fwrite(tabC, file.path(out, "steep_sw_e_range_blocks.csv"))
for (a in c("SW", "E")) { cat("\nblocks of >= 15 deg", a, "(m2):\n"); print(dt[slope_class == ">= 15 deg" & sector == a, .(m2 = round(.N * cell_m2)), by = block100][order(-m2)]) }

# ---- checks ------------------------------------------------------------------------------------------
ref_path <- "outputs/cover_map/terrain_models/sand_slope_aspect.csv"
g75 <- dt[frac >= 0.75 & !is.na(sector), .(area_m2 = .N * cell_m2, sand = mean(sand)), by = .(slope_class, sector)]
ref <- fread(ref_path)
cmp <- merge(ref[, .(slope_class, sector, area_ref = area_m2, sand_ref = sand)], g75[, .(slope_class = as.character(slope_class), sector = as.character(sector), area_m2, sand)],
             by = c("slope_class", "sector"))
cmp[, `:=`(d_area_m2 = area_m2 - area_ref, d_sand = sand - sand_ref)]
cat("\n== Agreement with terrain_models/sand_slope_aspect.csv (2 m cells >= 75% study area) ==\n"); print(cmp, digits = 4)
fwrite(cmp, file.path(out, "check_vs_sand_slope_aspect.csv"))
chk <- data.table(
  check = c("mask md5", "strata area sum = study area (m2)", "study area m2 (mask json kept_m2)",
            "map cells with no terrain value", "quarter-quadrats placed (in study area)", "quarter-quadrats outside study area",
            "quadrats placed (in study area)", "quadrats outside", "scheme B rows matched", "quarters counted in strata table",
            "max |d sand| steep SW/E vs sand_slope_aspect", "max |d area| steep SW/E vs sand_slope_aspect (m2)",
            "max |d sand| all strata", "max |d area| all strata (m2)"),
  value = c(MASK_MD5, sum(tabA[slope_class != "all" & sector != "all (pooled)", area_ha]) * 1e4, area_study,
            n_noterrain, qq[in_study == TRUE, .N], qq[in_study == FALSE, .N], qc[in_study == TRUE, .N], qc[in_study == FALSE, .N],
            nrow(B), sum(tabA[slope_class != "all" & sector != "all (pooled)", n_quarters]),
            max(abs(cmp[slope_class == ">= 15 deg" & sector %in% c("SW", "E"), d_sand])),
            max(abs(cmp[slope_class == ">= 15 deg" & sector %in% c("SW", "E"), d_area_m2])),
            max(abs(cmp$d_sand)), max(abs(cmp$d_area_m2))))
print(chk)
fwrite(chk, file.path(out, "checks.csv"))

# ---- B: contact-sheet patches --------------------------------------------------------------------------
cand <- g2[frac >= 0.75 & !is.na(sector)]
cand[, cls := fifelse(slope_class == ">= 15 deg" & sector == "SW", "steep SW",
              fifelse(slope_class == ">= 15 deg" & sector == "E", "steep E",
              fifelse(slope_class == ">= 15 deg", "steep other", fifelse(slope_class == "< 5 deg", "gentle", NA_character_))))]
cand <- cand[!is.na(cls)]
kept_share_win <- function(E, N) {
  w <- crop(reason_r, ext(E - PATCH / 2, E + PATCH / 2, N - PATCH / 2, N + PATCH / 2))
  vv <- values(w)[, 1]; mean(!is.na(vv) & vv == 0)
}
set.seed(SEED)
chosen <- data.table()
for (k in c("steep SW", "steep E", "steep other", "gentle")) {
  ck <- cand[cls == k]
  blocks <- sample(unique(ck$block100))
  got <- data.table(); pass <- 0
  while (nrow(got) < N_PER && pass < 5) {
    pass <- pass + 1
    for (b in blocks) {
      if (nrow(got) >= N_PER) break
      if (pass > 1 && nrow(got[block100 == b]) >= pass) next
      cb <- ck[block100 == b]; cb <- cb[sample.int(nrow(cb))]
      for (i in seq_len(nrow(cb))) {
        Ei <- cb$E[i]; Ni <- cb$N[i]
        allp <- rbind(chosen, got)
        if (nrow(allp) && any(abs(allp$E - Ei) < PATCH & abs(allp$N - Ni) < PATCH)) next
        ks <- kept_share_win(Ei, Ni)
        if (ks >= MIN_KEPT) { got <- rbind(got, cb[i][, kept_share := ks]); break }
      }
    }
  }
  cat(sprintf("%s: %d candidate 2 m cells in %d blocks; %d patches from %d blocks (%d passes)\n",
              k, nrow(ck), length(blocks), nrow(got), uniqueN(got$block100), pass))
  chosen <- rbind(chosen, got)
}
stopifnot(nrow(chosen) == 4 * N_PER)
set.seed(SEED + 1)
chosen <- chosen[sample.int(nrow(chosen))]; chosen[, number := seq_len(.N)]
# patch statistics over study-area map cells
pstat <- rbindlist(lapply(seq_len(nrow(chosen)), function(i) {
  w <- ext(chosen$E[i] - PATCH / 2, chosen$E[i] + PATCH / 2, chosen$N[i] - PATCH / 2, chosen$N[i] + PATCH / 2)
  cells <- cells(reason_r, w)
  m <- dt[cell %in% cells]
  ea <- mean(m$east_m); no <- mean(m$north_m)
  data.table(number = chosen$number[i], patch_kept_cells = nrow(m), patch_dead = mean(m$dead), patch_live = mean(m$live),
             patch_sand = mean(m$sand), patch_oor = mean(m$oor), patch_slope = mean(m$slope_m), patch_aspect = (atan2(ea, no) * 180 / pi) %% 360)
}))
key <- merge(chosen[, .(number, terrain_class = cls, centre_E = E, centre_N = N, block100, kept_share,
                        centre_slope = slope, centre_aspect = aspect, centre_sector = as.character(sector))], pstat, by = "number")
setorder(key, number)
fwrite(key, file.path(out, "contact_key.csv"))
fwrite(data.table(number = 1:60, what_i_see = "", notes = ""), file.path(out, "contact_scoring.csv"))
cat("\npatches per class and distinct blocks:\n"); print(key[, .(n = .N, blocks = uniqueN(block100)), by = terrain_class])

# ---- B: imagery --------------------------------------------------------------------------------------
orth <- rast("raw_data/ortho/ortho.tif")[[c(3, 2, 1)]]
tiles <- lapply(seq_len(nrow(key)), function(i) {
  w <- ext(key$centre_E[i] - PATCH / 2, key$centre_E[i] + PATCH / 2, key$centre_N[i] - PATCH / 2, key$centre_N[i] + PATCH / 2)
  a <- as.array(crop(orth, w)); a[a == 65535] <- NA; a
})
n_fill <- sum(vapply(tiles, function(a) sum(is.na(a)), numeric(1)))
lims <- sapply(1:3, function(b) quantile(unlist(lapply(tiles, function(a) a[, , b])), c(0.01, 0.99), na.rm = TRUE))
cat("\ntile size (px):", dim(tiles[[1]])[1:2], "; fill pixels:", n_fill, "\nstretch limits (R,G,B rows lo/hi):\n"); print(lims)
to_rgb <- function(a) {
  for (b in 1:3) a[, , b] <- pmin(pmax((a[, , b] - lims[1, b]) / (lims[2, b] - lims[1, b]), 0), 1)^GAMMA
  a[is.na(a)] <- 0.5; a
}
tiles <- lapply(tiles, to_rgb)
draw_sheet <- function(file, idx, page, keyed) {
  ncol <- 5; nrow <- 3; tw <- 600; lab_h <- if (keyed) 175 else 55; gap <- 30; head_h <- 80
  W <- ncol * tw + (ncol + 1) * gap; H <- head_h + nrow * (tw + lab_h + gap) + gap
  png(file, width = W, height = H, res = 150)
  grid.newpage(); grid.rect(gp = gpar(fill = "white", col = NA))
  pushViewport(viewport(xscale = c(0, W), yscale = c(0, H)))
  hdr <- sprintf("Sheet %d of 4%s, tiles %d-%d. Each tile 8 m x 8 m, north up; white bar = 2 m.",
                 page, if (keyed) " (key)" else "", min(idx), max(idx))
  grid.text(hdr, x = unit(gap, "native"), y = unit(H - head_h / 2, "native"), just = "left", gp = gpar(fontsize = 14))
  for (j in seq_along(idx)) {
    i <- idx[j]; r <- (j - 1) %/% ncol; cpos <- (j - 1) %% ncol
    x0 <- gap + cpos * (tw + gap); ytop <- H - head_h - r * (tw + lab_h + gap)
    grid.text(as.character(key$number[i]), x = unit(x0, "native"), y = unit(ytop - 25, "native"), just = c("left", "center"),
              gp = gpar(fontsize = 16, fontface = "bold"))
    if (keyed) {
      k <- key[i]
      txt <- paste(k$terrain_class,
                   sprintf("centre 2 m cell: slope %.0f deg, aspect %.0f (%s)", k$centre_slope, k$centre_aspect, k$centre_sector),
                   sprintf("patch: slope %.0f deg, aspect %.0f", k$patch_slope, k$patch_aspect),
                   sprintf("map dead %.2f  live %.2f  sand %.2f", k$patch_dead, k$patch_live, k$patch_sand),
                   sprintf("out of range %.0f%%  study area %.0f%%", 100 * k$patch_oor, 100 * k$kept_share), sep = "\n")
      grid.text(txt, x = unit(x0 + 60, "native"), y = unit(ytop - 8, "native"), just = c("left", "top"),
                gp = gpar(fontsize = 9.5, lineheight = 1.0))
    }
    ylab_bottom <- ytop - lab_h
    grid.raster(tiles[[i]], x = unit(x0, "native"), y = unit(ylab_bottom, "native"), width = unit(tw, "native"),
                height = unit(tw, "native"), just = c("left", "top"), interpolate = FALSE)
    bar <- tw * 2 / PATCH
    grid.rect(x = unit(x0 + tw - 15 - bar, "native"), y = unit(ylab_bottom - tw + 15, "native"), width = unit(bar, "native"),
              height = unit(8, "native"), just = c("left", "bottom"), gp = gpar(fill = "white", col = "black", lwd = 0.8))
  }
  popViewport(); invisible(dev.off())
}
for (p in 1:4) {
  idx <- ((p - 1) * 15 + 1):(p * 15)
  draw_sheet(file.path(out, sprintf("sheet_blind_%d.png", p)), idx, p, FALSE)
  draw_sheet(file.path(out, sprintf("sheet_key_%d.png", p)), idx, p, TRUE)
}

# ---- provenance --------------------------------------------------------------------------------------
sha <- function(dir) tryCatch(system2("git", c("-C", dir, "rev-parse", "HEAD"), stdout = TRUE), error = function(e) NA)
write_json(list(script = "code/src/terrain-strata.R", model_dune_commit = sha("."), mask_md5 = MASK_MD5, seed = SEED,
                study_area_m2 = area_study, patch_m = PATCH, patches_per_class = N_PER, min_kept = MIN_KEPT,
                stretch = list(bands = c(3, 2, 1), fill = 65535, quantiles = c(0.01, 0.99), limits = lims, gamma = GAMMA),
                minutes = as.numeric(difftime(Sys.time(), t_start, units = "mins")), R = R.version.string,
                terra = as.character(packageVersion("terra")), date = format(Sys.time()), host = Sys.info()[["nodename"]]),
           file.path(out, "run_info.json"), auto_unbox = TRUE, pretty = TRUE, digits = NA)
cat("done\n")
