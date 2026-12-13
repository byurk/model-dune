# Build the study-area mask on the cover-map grid from the hand mask, Brian's verdicts and the
# lidar height rule, and report site-wide cover inside it for both coverage models.
#
# A map cell is masked (left out of the analysis) if its centre is
#   1  inside the hand mask                                  (grass-mask/review/hand_mask_utm.gpkg)
#   2  inside the big woodland candidate, unless a review patch piece there has verdict "grass"
#   3  inside a small woodland candidate piece whose verdict is not "grass"
#   4  inside a water candidate whose verdict is not "grass"
#   5  under lidar canopy 3 m or taller, with the grid's 3 x 3 maximum filter undone
#   6  inside a lush green candidate piece whose verdict is not "grass". The candidates are kept patches of
#      25 m2 or more that the alternative model calls more than 75.1% live, the most live training quadrat.
#   7  predicted more than 90% live (alternative model) where the lidar canopy, as gridded, is 1 m or taller,
#      unless the cell is in a piece Brian marked "grass" in any layer (bushes too small for the candidates).
#      Only clusters of 5 m2 or more count: such cells not already masked by rules 1 to 6 and not inside
#      a polygon Brian drew (rule 8) are grouped when
#      they lie within 6 m of each other (3 m buffers that touch), and a group is masked if its cells total
#      5 m2 or more. Brian looked at contact sheets of all 48 such clusters inside his boundary on 12-13 and
#      chose this limit; the scattered single cells it drops were mostly open grass beside a crown.
#   8  inside a polygon Brian drew in my_edits.gpkg, unless its class is "grass"
# The code written to final_mask_reason.tif is the first rule that applies; 0 means kept.
# A piece with a blank verdict counts as not grass, so it is masked.
#
# Inputs: outputs/cover_map/{n_out_of_range,cover_original,cover_grouped}.tif  (build-cover-map.R,
#         compare-range-mask.R) and a clone of the grass-mask repo (GRASS_MASK, default ../grass-mask).
# Outputs (new files): outputs/cover_map/final_mask_reason.tif + .json,
#                      outputs/cover_map/final_mask/*.csv, final_mask.png
# Run from the project root on euler:  /opt/R/4.3.2/bin/Rscript code/src/build-final-mask.R
suppressPackageStartupMessages({library(terra); library(dplyr); library(readr); library(jsonlite)})
gm  <- Sys.getenv("GRASS_MASK", "../grass-mask")
rev <- file.path(gm, "review")
out <- "outputs/cover_map/final_mask"; dir.create(out, showWarnings = FALSE, recursive = TRUE)
HEIGHT_M <- 3
BUSH_LIVE <- 0.9; BUSH_HEIGHT_M <- 1; BUSH_MIN_M2 <- 5; BUSH_JOIN_M <- 3

norm <- function(x) { x <- tolower(trimws(x)); ifelse(is.na(x) | x == "", "(blank)", x) }
hand  <- vect(file.path(rev, "hand_mask_utm.gpkg"))
big   <- vect(file.path(rev, "woodland_big_candidate.gpkg"))
patch <- vect(file.path(rev, "review_patches.gpkg"));            patch$v <- norm(patch$verdict)
small <- vect(file.path(rev, "woodland_small_candidates.gpkg")); small$v <- norm(small$verdict)
water <- vect(file.path(rev, "water_candidates.gpkg"));          water$v <- norm(water$verdict)
lush  <- vect(file.path(rev, "lush_candidates.gpkg"));           lush$v  <- norm(lush$verdict)
drawn <- vect(file.path(rev, "my_edits.gpkg"));                  drawn$v <- if (nrow(drawn)) norm(drawn$class) else character(0)
stopifnot(all(is.valid(drawn)))
ok <- c("grass", "woodland", "wetland", "water", "other", "unsure", "(blank)")
stopifnot(all(patch$v %in% ok), all(small$v %in% ok), all(water$v %in% ok), all(lush$v %in% ok),
          all(is.valid(lush)), all(is.valid(patch)), all(is.valid(small)), all(is.valid(water)), nrow(big) == 1)
verdicts <- bind_rows(
  tibble(layer = "review_patches", verdict = patch$v, m2 = expanse(patch)),
  tibble(layer = "woodland_small", verdict = small$v, m2 = expanse(small)),
  tibble(layer = "water_candidates", verdict = water$v, m2 = expanse(water)),
  tibble(layer = "lush_candidates", verdict = lush$v, m2 = expanse(lush)),
  tibble(layer = "my_edits", verdict = drawn$v, m2 = if (nrow(drawn)) expanse(drawn) else numeric(0))) %>%
  group_by(layer, verdict) %>% summarise(pieces = n(), area_m2 = sum(m2), .groups = "drop")
print(as.data.frame(verdicts)); write_csv(verdicts, file.path(out, "verdict_areas.csv"))

tmpl <- rast("outputs/cover_map/n_out_of_range.tif")
n_out <- values(tmpl)[, 1]; has <- !is.na(n_out); cell <- prod(res(tmpl))
inside <- function(x) if (nrow(x) == 0) rep(FALSE, ncell(tmpl)) else !is.na(values(rasterize(x, tmpl, field = 1))[, 1])
in_hand  <- inside(hand)
in_big   <- inside(big) & !inside(patch[patch$v == "grass", ])
in_small <- inside(small[small$v != "grass", ])
in_water <- inside(water[water$v != "grass", ])
chm <- rast(file.path(rev, "lidar_canopy_height_2m.tif"))
chm_e <- focal(chm, 3, min, na.rm = TRUE)                  # 3 x 3 minimum undoes the 3 x 3 maximum filter
h <- values(resample(chm_e, tmpl, method = "near"))[, 1]
stopifnot(!anyNA(h[has]))
tall <- h >= HEIGHT_M

in_lush  <- inside(lush[lush$v != "grass", ])
in_drawn <- inside(drawn[drawn$v != "grass", ])
cg <- values(rast("outputs/cover_map/cover_grouped.tif")); co <- values(rast("outputs/cover_map/cover_original.tif"))
marked_grass <- inside(patch[patch$v == "grass", ]) | inside(small[small$v == "grass", ]) | inside(lush[lush$v == "grass", ])
h_grid <- values(resample(chm, tmpl, method = "near"))[, 1]
bush_cell <- !is.na(cg[, 2]) & cg[, 2] > BUSH_LIVE & h_grid >= BUSH_HEIGHT_M & !marked_grass
cand <- bush_cell & has & !(in_hand | in_big | in_small | in_water | tall | in_lush | in_drawn)
cl <- disagg(aggregate(buffer(as.polygons(patches(setValues(tmpl, ifelse(cand, 1, NA)), directions = 8)), BUSH_JOIN_M)))
cl$id <- seq_len(nrow(cl))
cl_id <- values(rasterize(cl, tmpl, field = "id"))[, 1]
stopifnot(!anyNA(cl_id[cand]))
cl_m2 <- tapply(cand, factor(cl_id, levels = cl$id), sum) * cell
bush <- cand & cl_m2[cl_id] >= BUSH_MIN_M2
bush[is.na(bush)] <- FALSE
cat(sprintf("bush rule: %d candidate cells (%.0f m2) in %d clusters; %d clusters of %g m2 or more keep %.0f m2\n",
            sum(cand), sum(cand) * cell, nrow(cl), sum(cl_m2 >= BUSH_MIN_M2), BUSH_MIN_M2, sum(bush) * cell))
write_csv(tibble(cluster = cl$id, m2 = as.numeric(cl_m2), masked = as.numeric(cl_m2) >= BUSH_MIN_M2), file.path(out, "bush_clusters.csv"))

reason <- ifelse(in_hand, 1L, ifelse(in_big, 2L, ifelse(in_small, 3L, ifelse(in_water, 4L, ifelse(tall, 5L,
          ifelse(in_lush, 6L, ifelse(bush, 7L, ifelse(in_drawn, 8L, 0L))))))))
reason[!has] <- NA
r <- setValues(tmpl, reason); names(r) <- "mask_reason"
writeRaster(r, "outputs/cover_map/final_mask_reason.tif", overwrite = TRUE, datatype = "INT1U", NAflag = 255,
            gdal = c("COMPRESS=DEFLATE"))

labs <- c("0 kept", "1 hand mask", "2 big woodland candidate (not grass)", "3 small woodland candidate (not grass)",
          "4 water candidate (not grass)", "5 lidar canopy 3 m or taller",
          "6 lush green candidate (not grass)", "7 over 90% live with canopy 1 m or taller, clusters of 5 m2 or more", "8 drawn by Brian (my_edits)")
d <- tibble(reason, n_out, dead_g = cg[, 1], live_g = cg[, 2], sand_g = cg[, 3],
            dead_o = co[, 1], live_o = co[, 2], sand_o = co[, 3])[has, ]
by_reason <- d %>% group_by(reason) %>%
  summarise(area_m2 = n() * cell, dead_grouped = mean(dead_g), live_grouped = mean(live_g), sand_grouped = mean(sand_g),
            dead_original = mean(dead_o), live_original = mean(live_o), sand_original = mean(sand_o),
            share_out_of_range = mean(n_out >= 1), .groups = "drop") %>%
  mutate(reason = labs[reason + 1])
print(as.data.frame(by_reason), digits = 3); write_csv(by_reason, file.path(out, "cover_by_mask_reason.csv"))
cat(sprintf("mapped area %.0f m2; kept %.0f m2 (%.1f%%)\n", nrow(d) * cell, sum(d$reason == 0) * cell, 100 * mean(d$reason == 0)))

# no training quadrat should sit in the mask
ctr <- vect("raw_data/drone_sitched/coord_layer.shp"); ctr <- ctr[ctr$corner == "c", ]
q <- extract(r, project(ctr, crs(r)), ID = FALSE)[, 1]
cat("quadrat centres by mask reason:\n"); print(table(labs[q + 1], useNA = "ifany"))
write_csv(tibble(quadrat = ctr$id, mask_reason = q), file.path(out, "quadrat_centres.csv"))

sha <- function(dir) tryCatch(system2("git", c("-C", dir, "rev-parse", "HEAD"), stdout = TRUE), error = function(e) NA)
dirty <- function(dir) length(system2("git", c("-C", dir, "status", "--porcelain", "--untracked-files=no"), stdout = TRUE)) > 0
write_json(list(output = "outputs/cover_map/final_mask_reason.tif", codes = labs, height_rule_m = HEIGHT_M, bush_rule = list(live_above = BUSH_LIVE, lidar_as_gridded_m = BUSH_HEIGHT_M, min_cluster_m2 = BUSH_MIN_M2, join_buffer_m = BUSH_JOIN_M),
                height_source = "grass-mask/review/lidar_canopy_height_2m.tif, 3x3 minimum applied, nearest-cell resampling",
                rule = "cell centre; first rule that applies; blank verdict counts as not grass",
                grass_mask_commit = sha(gm), grass_mask_uncommitted = dirty(gm),
                model_dune_commit = sha("."), model_dune_uncommitted = dirty("."),
                kept_m2 = sum(d$reason == 0) * cell, md5 = unname(tools::md5sum("outputs/cover_map/final_mask_reason.tif")), date = format(Sys.time()), host = Sys.info()[["nodename"]]),
           "outputs/cover_map/final_mask_reason.json", auto_unbox = TRUE, pretty = TRUE)

png(file.path(out, "final_mask.png"), width = 1500, height = 1300, res = 150)
par(mfrow = c(1, 2), mar = c(1, 1, 2.5, 1))
cols <- c("#f2efe6", "#3b6ea5", "#1b5e20", "#66a61e", "#00bcd4", "#8e44ad", "#e6550d", "#d81b60", "#000000")
ra <- aggregate(r, 4, fun = "modal", na.rm = TRUE)
plot(ra, col = cols, type = "classes", axes = FALSE, main = "Why each cell is masked", legend = FALSE, mar = c(6, 1, 2.5, 4))
legend("bottom", legend = sub("^\\d ", "", labs), fill = cols, cex = 0.6, ncol = 2, bty = "n", xpd = NA, inset = -0.14)
live <- setValues(tmpl, { z <- rep(NA_real_, ncell(tmpl)); z[has] <- ifelse(d$reason == 0, d$live_g, NA); z })
plot(aggregate(live, 4, fun = "mean", na.rm = TRUE), col = hcl.colors(50, "YlGn", rev = TRUE), range = c(0, 1), axes = FALSE,
     main = "Live vegetation inside the mask", plg = list(cex = 0.7), mar = c(6, 1, 2.5, 4))
dev.off()
cat("done\n")
