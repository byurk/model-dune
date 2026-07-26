# ============================================================================================
# ⚠️  VALIDATED 2026-07-25 AND FOUND WANTING. Read this before trusting anything below.
#     Evidence: code/src/validate-mask-detectors.R. Discussion: grass-mask/review/README.md
#     and krebsbach_et_al_master/PROJECT_ORIENTATION.md §3.
#
#  1. DETECTOR 2 (tall vegetation) IS INVALID — DO NOT USE ITS OUTPUT. The comment below claims
#     the top-hat measures canopy height. It cannot: **the DEM is bare earth.** Surface roughness
#     inside the densest vegetation (0.044 m) is *lower* than over open sand (0.064 m); NDVI
#     correlates −0.17 with roughness and 0.003 with height-above-local-minimum; a 373 m² building
#     shows a 0.00 m top-hat. Its 115 "trees" are top-hat artefacts on steep dune slopes, which is
#     why open dune trips it more often (2.5% of cells > 1.5 m) than the hand-mask vegetation
#     polygons do (0.7%).
#
#  2. THE `& (mrast == 0)` CLAUSE MAKES THIS SCRIPT UNSCORABLE. Suppressing output inside the
#     existing mask means the candidates contain, by construction, zero predictions wherever the
#     ground truth is positive — so no recall can ever be computed from them. It is also why
#     water_candidates.shp was historically never written: both lakes are already masked, so the
#     water detector had nothing left to find. Drop the clause to evaluate; keep it to propose.
#
#  3. DETECTOR 1 DOES NOT SEPARATE COVER TYPES. NDVI > 0.45 merges genuine woodland (NDVI ~0.85)
#     with dense dune vegetation (~0.57) — and `dissolve` then welds them into a single
#     160,377 m² polygon, 97% of everything this script proposes and ~23% of the unmasked study
#     area. Splitting it needs image texture, not NDVI: crowns are optically rough (hand-mask
#     woodland ≈1512 sd of NIR over 3.5 m) where dune surfaces are smooth (≈314).
#
#  4. NOTHING HERE DETECTS WETLAND (36.7% recall, 21% of the mask by area) OR HUMAN STRUCTURES
#     (20.2%). Those gaps have to be closed some other way.
#
#  The intended replacement is a fitted classifier over the 6 Altum bands + NDVI + GLCM texture,
#  trained on the hand-mask classes plus the adjudicated verdicts from grass-mask/review/, with
#  the 196 quarter-quadrats as hard negatives and spatial block CV.
# ============================================================================================
#
# Generate candidate polygons to EXTEND the complex mask (clean_data/ortho/grass-mask/
# mask_grass_paper.shp) with the water / wetland / wooded / tree-and-bush areas the 3-class
# surface-composition model does not cover. These are PROPOSALS for human review in QGIS, not a
# finished mask. Three complementary detectors, because no single one catches everything:
#
#   1. dense canopy (woodland)  : sustained high NDVI over large contiguous patches. Catches the
#      big eastern woodland block that a canopy-height top-hat MISSES (its interior has no nearby
#      open ground to measure height against).
#   2. tall vegetation (trees)  : ⚠️ INVALID, see the header. The intent was a DEM top-hat
#      (surface minus a morphological opening) > 1.5 m AND high NDVI, to catch isolated
#      trees/bushes. That reasoning assumed a surface model; the DEM is bare earth, so this
#      measures dune topography, not vegetation.
#   3. water                    : NDVI < 0 (water absorbs NIR). Catches any missed lake/pond/shore.
#
# Run from the project root:  R -f code/src/generate-mask-candidates.R
library(terra)
library(sf)

ortho <- rast("raw_data/drone_sitched/ortho.tif")
dem   <- rast("raw_data/ortho/dem.tif")
mask  <- vect("clean_data/ortho/grass-mask/mask_grass_paper.shp") |> project(crs(ortho))
outdir <- "clean_data/ortho/mask-candidates-auto"
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)

# work at ~1 m (trees/water/woodland are all >> 1 m); NDVI from R = band 3, NIR = band 5
o1   <- aggregate(ortho[[c(3, 5)]], fact = round(1/res(ortho)[1]), fun = "mean", na.rm = TRUE)
ndvi <- (o1[[2]] - o1[[1]]) / (o1[[2]] + o1[[1]]); names(ndvi) <- "ndvi"
d1   <- aggregate(dem, fact = round(1/res(dem)[1]), fun = "mean", na.rm = TRUE) |>
        resample(ndvi, method = "bilinear")
mrast <- rasterize(mask, ndvi, field = 1, background = 0)   # 1 = already masked

# 1. woodland: smoothed NDVI > 0.45, large contiguous patches outside the mask
dense <- (focal(ndvi, w = 5, fun = "mean", na.rm = TRUE) > 0.45) & (mrast == 0)
dense[dense == 0] <- NA
wood <- as.polygons(dense, dissolve = TRUE) |> disagg()
wood <- wood[expanse(wood) >= 200]
writeVector(wood, file.path(outdir, "woodland_candidates.shp"), overwrite = TRUE)

# 2. isolated trees/bushes: DEM top-hat (open with ~15 m window) > 1.5 m AND NDVI > 0.25, outside mask
w      <- 15
ground <- focal(focal(d1, w = w, fun = "min", na.rm = TRUE), w = w, fun = "max", na.rm = TRUE)
canopy <- d1 - ground
tall   <- (canopy > 1.5) & (ndvi > 0.25) & (mrast == 0)
tall[tall == 0] <- NA
trees <- as.polygons(tall, dissolve = TRUE) |> disagg()
trees <- trees[expanse(trees) >= 4]
writeVector(trees, file.path(outdir, "tallveg_candidates.shp"), overwrite = TRUE)

# 3. water: NDVI < 0 outside the mask
wet <- (ndvi < 0) & (mrast == 0)
wet[wet == 0] <- NA
water <- as.polygons(wet, dissolve = TRUE) |> disagg()
water <- water[expanse(water) >= 10]
writeVector(water, file.path(outdir, "water_candidates.shp"), overwrite = TRUE)

cat(sprintf("woodland: %d patches, %d m^2 (largest %d m^2)\n",
            nrow(wood), round(sum(expanse(wood))), round(max(expanse(wood)))))
cat(sprintf("trees:    %d patches, %d m^2\n", nrow(trees), round(sum(expanse(trees)))))
cat(sprintf("water:    %d patches, %d m^2\n", nrow(water), round(sum(expanse(water)))))
cat("wrote candidates to", outdir, "— review in QGIS, merge into mask_grass_paper.shp\n")
