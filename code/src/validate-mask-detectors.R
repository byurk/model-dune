# Score the mask-candidate detectors against Krebsbach's hand-labeled mask.
#
# WHY this had to be written: generate-mask-candidates.R ANDs every detector with `(mrast == 0)`
# — it suppresses all output inside the existing hand mask. Its saved shapefiles therefore
# contain, by construction, zero predictions anywhere the ground truth is positive, so no
# recall can be computed from them. Here the same three detectors run UNSUPPRESSED over the
# whole ortho, which makes per-class recall against the hand labels measurable.
#
# Run from the model-dune project root. On euler use the pinned R explicitly — bare `Rscript`
# resolves to 4.6.1, where renv cannot bootstrap and nothing loads:
#   nice -n 19 /opt/R/4.3.2/bin/Rscript code/src/validate-mask-detectors.R
#
# RESULTS (run 2026-07-25 on euler, full-resolution ndvi.tif; these are what the paper's mask
# discussion is based on). Recall = share of 1 m cells inside each hand-labelled class that the
# detector flags, with the `(mrast == 0)` suppression removed:
#
#   hand class          area m2     wood     tall    water      ANY
#   lake                   2530    10.2%     0.0%    82.8%    93.0%
#   lake_michigan         98616     0.0%     0.0%    89.2%    89.2%
#   vegetation            23170    84.9%     0.6%     2.0%    87.0%
#   wetland               32922    25.2%     0.0%    11.5%    36.7%   <- no detector aims at this
#   human_structure         377    19.6%     0.0%     0.5%    20.2%   <- nor this
#   (outside the mask)   679518    25.5%     0.9%     0.3%    26.6%
#
# Conclusions, all recorded in krebsbach_et_al_master/PROJECT_ORIENTATION.md §3:
#   * water detection is sound; vegetation recall is decent (92/125 polygons >= 50% covered)
#   * wetland (21% of the mask by area) and human structures are effectively undetected
#   * the `tall` column is meaningless — the DEM is bare earth, see generate-mask-candidates.R
#   * `wood` flags 25.5% of the unmasked study area, almost all of it one 160,377 m2 polygon
#     that is NOT homogeneous (~70% woodland, ~13% grass-like); see grass-mask/review/
#
# Also verifies that clean_data/ortho/ndvi.tif really is (b5-b3)/(b5+b3): max |diff| = 3e-08.
suppressMessages({library(terra); library(sf)})
terraOptions(memfrac = 0.25, progress = 0)
outdir <- "clean_data/ortho/mask-candidates-auto"

ndvi_src <- rast("clean_data/ortho/ndvi.tif")
ortho    <- rast("raw_data/drone_sitched/ortho.tif")
dem_src  <- rast("raw_data/ortho/dem.tif")

cat("=== inputs ===\n")
cat(sprintf("ndvi.tif  %s  res %.4f  nlyr %d\n",
            paste(dim(ndvi_src)[1:2], collapse=" x "), res(ndvi_src)[1], nlyr(ndvi_src)))
cat(sprintf("ortho     %s  res %.4f  nlyr %d\n",
            paste(dim(ortho)[1:2], collapse=" x "), res(ortho)[1], nlyr(ortho)))

# --- verify ndvi.tif really is (b5-b3)/(b5+b3), on a small window, before trusting it ---
win <- ext(ortho)
cx <- (xmin(win)+xmax(win))/2; cy <- (ymin(win)+ymax(win))/2
probe <- ext(cx-15, cx+15, cy-15, cy+15)
a <- crop(ortho[[c(3,5)]], probe); b <- crop(ndvi_src, probe)
ref <- (a[[2]] - a[[1]]) / (a[[2]] + a[[1]])
if (!all(dim(ref)[1:2] == dim(b)[1:2])) b <- resample(b, ref, method="near")
dif <- global(abs(ref - b), "max", na.rm=TRUE)[1,1]
cat(sprintf("ndvi.tif vs (b5-b3)/(b5+b3) on 30 m probe: max |diff| = %.3g\n", dif))
if (is.na(dif) || dif > 0.01) {
  cat("!! ndvi.tif does not match the script's NDVI; recomputing from the ortho instead\n")
  o1   <- aggregate(ortho[[c(3,5)]], fact = round(1/res(ortho)[1]), fun="mean", na.rm=TRUE)
  ndvi <- (o1[[2]] - o1[[1]]) / (o1[[2]] + o1[[1]])
} else {
  ndvi <- aggregate(ndvi_src, fact = round(1/res(ndvi_src)[1]), fun="mean", na.rm=TRUE)
}
names(ndvi) <- "ndvi"
d1 <- aggregate(dem_src, fact = round(1/res(dem_src)[1]), fun="mean", na.rm=TRUE) |>
      resample(ndvi, method="bilinear")
cat(sprintf("1 m working grid: %s  (%.0f x %.0f m)\n\n",
            paste(dim(ndvi)[1:2], collapse=" x "),
            xmax(ndvi)-xmin(ndvi), ymax(ndvi)-ymin(ndvi)))

# --- ground truth: hand mask rasterized BY CLASS on the same grid ---
msf <- st_read("clean_data/ortho/grass-mask/mask_grass_paper.shp", quiet=TRUE)
msf$class[is.na(msf$class)] <- "unlabeled"
msf <- st_make_valid(msf)                       # 4 vegetation polygons are self-intersecting
mv  <- vect(msf) |> project(crs(ndvi))
lv  <- sort(unique(mv$class))
mv$code <- match(mv$class, lv)
clsr <- rasterize(mv, ndvi, field="code", background=0)
names(clsr) <- "cls"

# --- the three detectors, UNSUPPRESSED (no `& mrast==0`) ---
det_wood  <- focal(ndvi, w=5, fun="mean", na.rm=TRUE) > 0.45
det_tall  <- ((d1 - focal(focal(d1, w=15, fun="min", na.rm=TRUE), w=15, fun="max", na.rm=TRUE)) > 1.5) &
             (ndvi > 0.25)
det_water <- ndvi < 0
names(det_wood) <- "wood"; names(det_tall) <- "tall"; names(det_water) <- "water"

v <- as.data.frame(c(clsr, det_wood, det_tall, det_water), na.rm=FALSE)
for (k in c("wood","tall","water")) v[[k]][is.na(v[[k]])] <- FALSE
v$any <- v$wood | v$tall | v$water
v <- v[!is.na(v$cls), ]
cellm2 <- prod(res(ndvi))

cat("=== PER-CLASS PIXEL RECALL (1 m cells inside each hand-labeled class) ===\n")
cat(sprintf("%-16s %8s %9s %8s %8s %8s %8s\n",
            "hand class","cells","area m2","wood","tall","water","ANY"))
for (i in seq_along(lv)) {
  s <- v$cls == i; n <- sum(s)
  if (n == 0) next
  cat(sprintf("%-16s %8d %9.0f %7.1f%% %7.1f%% %7.1f%% %7.1f%%\n", lv[i], n, n*cellm2,
              100*mean(v$wood[s]), 100*mean(v$tall[s]), 100*mean(v$water[s]), 100*mean(v$any[s])))
}
s <- v$cls == 0
cat(sprintf("%-16s %8d %9.0f %7.1f%% %7.1f%% %7.1f%% %7.1f%%   <- OUTSIDE mask (unlabeled)\n",
            "(not masked)", sum(s), sum(s)*cellm2,
            100*mean(v$wood[s]), 100*mean(v$tall[s]), 100*mean(v$water[s]), 100*mean(v$any[s])))

cat("\n=== PER-POLYGON RECALL (fraction of each polygon's cells flagged by ANY detector) ===\n")
pol <- terra::extract(det_wood | det_tall | det_water, mv, fun=mean, na.rm=TRUE)
mv$cover <- pol[,2]
for (cl in lv) {
  s <- mv$class == cl; cv <- mv$cover[s]; cv[is.na(cv)] <- 0
  cat(sprintf("%-16s n=%3d   median cover %5.1f%%   >=50%% covered: %2d/%-3d   0%% covered: %d\n",
              cl, sum(s), 100*median(cv), sum(cv >= 0.5), sum(s), sum(cv == 0)))
}

cat("\n=== FLAGGED AREA OUTSIDE THE HAND MASK (what a merge would ADD) ===\n")
o <- v$cls == 0
cat(sprintf("woodland raw : %8.0f m2\ntallveg raw  : %8.0f m2\nwater raw    : %8.0f m2\nunion        : %8.0f m2\n",
            sum(v$wood[o])*cellm2, sum(v$tall[o])*cellm2, sum(v$water[o])*cellm2, sum(v$any[o])*cellm2))
cat(sprintf("\nexisting hand mask: %.0f m2 over %d polygons\n", sum(v$cls>0)*cellm2, nrow(mv)))

# --- did the water detector fire anywhere at all? (its shapefile is missing from the outputs) ---
cat(sprintf("\nwater detector: %d cells total ortho-wide, %d of them inside lake/lake_michigan\n",
            sum(v$water), sum(v$water & v$cls %in% match(c("lake","lake_michigan"), lv))))

saveRDS(list(levels=lv, tab=v, cellm2=cellm2, poly=as.data.frame(mv)),
        file.path(outdir, "detector_validation.rds"))
cat("\nwrote", file.path(outdir, "detector_validation.rds"), "\n")
