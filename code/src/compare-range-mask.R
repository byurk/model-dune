# How does "number of predictors outside the training range" compare with the hand mask and the
# lidar 3 m height rule as a way of deciding where the coverage model may be applied?
#
# Inputs
#   outputs/cover_map/predictors_6x.tif, cover_original.tif, cover_grouped.tif  (build-cover-map.R)
#   clean_data/quad-data-xgb_model_final.rds   the 200 training rows (for the training ranges)
#   AUX dir (default /tmp/cover_mask_cmp) holding copies of
#     hand_mask_utm.gpkg        grass-mask/review  (140 hand polygons, EPSG:6345)
#     block_segmentation.tif    grass-mask/review  (1 woodland 2 grass_like 3 wetland 4 canopy_shadow)
#     chm_2m.asc, water_2m.asc  cropped from shna_foam/data/terrain_2m.npz (2020 lidar, 2 m)
# Outputs (new files only)
#   outputs/cover_map/n_out_of_range.tif      0-20 per cell, NA where no predictors
#   outputs/cover_map/range_mask_compare/*.csv, layers.png
#
# Run from the project root on euler:  /opt/R/4.3.2/bin/Rscript code/src/compare-range-mask.R
suppressPackageStartupMessages({library(terra); library(dplyr); library(tidyr); library(readr)})
aux <- Sys.getenv("AUX", "/tmp/cover_mask_cmp")
out <- "outputs/cover_map/range_mask_compare"
dir.create(out, showWarnings = FALSE, recursive = TRUE)

P   <- rast("outputs/cover_map/predictors_6x.tif")
grp <- readRDS("outputs/coverage_model_grouped.rds")
preds <- grp$predictors
stopifnot(setequal(names(P), preds), nlyr(P) == 20)
train <- readRDS("clean_data/quad-data-xgb_model_final.rds")[, preds]
stopifnot(nrow(train) == 200)
lo <- sapply(train, min); hi <- sapply(train, max)

X <- values(P[[preds]])                       # cells x 20
has <- stats::complete.cases(X)
below <- sweep(X, 2, lo, "<"); above <- sweep(X, 2, hi, ">")
n_out <- rowSums(below | above); n_out[!has] <- NA
# how far outside, in training SDs, for the worst predictor of each cell
sds <- sapply(train, sd)
excess <- pmax(sweep(-sweep(X, 2, lo, "-"), 2, sds, "/"), sweep(sweep(X, 2, hi, "-"), 2, sds, "/"), 0)
worst <- apply(excess, 1, max); worst[!has] <- NA
per_pred <- tibble(predictor = preds, train_min = lo, train_max = hi,
                   share_below = colMeans(below[has, ]), share_above = colMeans(above[has, ]))
write_csv(per_pred, file.path(out, "per_predictor.csv"))
rm(below, above, excess); gc()

tmpl <- P[[1]]
r_n <- setValues(tmpl, n_out); names(r_n) <- "n_out_of_range"
writeRaster(r_n, "outputs/cover_map/n_out_of_range.tif", overwrite = TRUE, datatype = "INT1U", NAflag = 255)

# --- the other layers on the same grid ---
hand_v <- vect(file.path(aux, "hand_mask_utm.gpkg"))
hand <- !is.na(values(rasterize(hand_v, tmpl, field = 1))[, 1])
chm <- rast(file.path(aux, "chm_2m.asc")); crs(chm) <- crs(tmpl)
chm <- values(resample(chm, tmpl, method = "near"))[, 1]
wat <- rast(file.path(aux, "water_2m.asc")); crs(wat) <- crs(tmpl)
wat <- values(resample(wat, tmpl, method = "near"))[, 1] == 1
seg <- rast(file.path(aux, "block_segmentation.tif"))
seg <- values(resample(seg, tmpl, method = "near"))[, 1]
co <- values(rast("outputs/cover_map/cover_original.tif"))
cg <- values(rast("outputs/cover_map/cover_grouped.tif"))
stopifnot(ncol(co) == 3, ncol(cg) == 3)
cat("cover band names:", names(rast("outputs/cover_map/cover_grouped.tif")), "\n")
cell_m2 <- prod(res(tmpl))

d <- tibble(n_out, worst, hand, tall = chm >= 3, chm, wat, seg,
            dead_g = cg[, 1], live_g = cg[, 2], sand_g = cg[, 3],
            dead_o = co[, 1], live_o = co[, 2], sand_o = co[, 3]) %>% filter(!is.na(n_out))
cat(sprintf("cells with predictors: %d  (%.0f m2)\n", nrow(d), nrow(d) * cell_m2))
stopifnot(!anyNA(d$tall))

d <- d %>% mutate(layer = case_when(hand & tall ~ "hand mask and tall",
                                    hand ~ "hand mask only",
                                    tall ~ "tall only (not hand masked)",
                                    TRUE ~ "neither (kept by both)"))
summ <- function(g) g %>% summarise(
  area_m2 = n() * cell_m2,
  out_ge1 = mean(n_out >= 1), out_ge2 = mean(n_out >= 2), out_ge3 = mean(n_out >= 3), out_ge5 = mean(n_out >= 5),
  worst_gt_half_sd = mean(worst > 0.5), worst_gt_1sd = mean(worst > 1),
  live_grouped = mean(live_g), dead_grouped = mean(dead_g), sand_grouped = mean(sand_g), .groups = "drop")
by_layer <- d %>% group_by(layer) %>% summ()
write_csv(by_layer, file.path(out, "by_layer.csv")); print(as.data.frame(by_layer), digits = 3)

seg_names <- c("woodland", "grass_like", "wetland", "canopy_shadow")
by_seg <- d %>% filter(!hand) %>% mutate(seg = ifelse(is.na(seg) | seg < 1, "outside big candidate", seg_names[seg])) %>%
  group_by(seg) %>% summ()
write_csv(by_seg, file.path(out, "by_segment_unmasked.csv")); print(as.data.frame(by_seg), digits = 3)

by_h <- d %>% filter(!hand) %>%
  mutate(height = cut(chm, c(-Inf, 0.3, 1, 3, 6, 10, Inf), right = FALSE)) %>% group_by(height) %>% summ()
write_csv(by_h, file.path(out, "by_height_unmasked.csv")); print(as.data.frame(by_h), digits = 3)

# the range count as a rule: what would each threshold remove, and from where
rule <- bind_rows(lapply(c(1, 2, 3, 5), function(k) d %>% mutate(flag = n_out >= k) %>%
  summarise(threshold = k, flagged_m2 = sum(flag) * cell_m2,
            hand_caught = mean(flag[hand]), tall_unmasked_caught = mean(flag[tall & !hand]),
            kept_by_both_removed = mean(flag[!tall & !hand]),
            kept_by_both_removed_m2 = sum(flag[!tall & !hand]) * cell_m2)))
rule_sd <- bind_rows(lapply(c(0.25, 0.5, 1), function(k) d %>% mutate(flag = worst > k) %>%
  summarise(threshold_sd = k, flagged_m2 = sum(flag) * cell_m2,
            hand_caught = mean(flag[hand]), tall_unmasked_caught = mean(flag[tall & !hand]),
            kept_by_both_removed = mean(flag[!tall & !hand]),
            kept_by_both_removed_m2 = sum(flag[!tall & !hand]) * cell_m2)))
write_csv(rule, file.path(out, "rule_by_count.csv")); print(as.data.frame(rule), digits = 3)
write_csv(rule_sd, file.path(out, "rule_by_sd.csv")); print(as.data.frame(rule_sd), digits = 3)

# what the flagged cells look like inside the area both masks keep
kept <- d %>% filter(!tall, !hand)
kept_tab <- kept %>% mutate(flag = ifelse(n_out >= 1, "out of range", "in range")) %>% group_by(flag) %>%
  summarise(area_m2 = n() * cell_m2, live = mean(live_g), dead = mean(dead_g), sand = mean(sand_g),
            sand_gt_95 = mean(sand_g > 0.95), live_gt_95 = mean(live_g > 0.95), water_lidar = mean(wat),
            median_chm = median(chm), .groups = "drop")
write_csv(kept_tab, file.path(out, "kept_area_in_vs_out.csv")); print(as.data.frame(kept_tab), digits = 3)

# site-wide cover under each mask choice, grouped and original model
masks <- list("no mask" = rep(TRUE, nrow(d)), "hand mask" = !d$hand, "hand + height" = !d$hand & !d$tall,
              "hand + height + range (n_out = 0)" = !d$hand & !d$tall & d$n_out == 0,
              "range only (n_out = 0)" = d$n_out == 0)
site <- bind_rows(lapply(names(masks), function(nm) { k <- d[masks[[nm]], ]
  tibble(mask = nm, area_m2 = nrow(k) * cell_m2,
         dead_grouped = mean(k$dead_g), live_grouped = mean(k$live_g), sand_grouped = mean(k$sand_g),
         dead_original = mean(k$dead_o), live_original = mean(k$live_o), sand_original = mean(k$sand_o)) }))
write_csv(site, file.path(out, "site_cover_by_mask.csv")); print(as.data.frame(site), digits = 3)

# --- picture: four panels on a 2 m-ish grid ---
f <- 6
agg <- function(v, fun = "mean") { r <- setValues(tmpl, v); aggregate(r, f, fun = fun, na.rm = TRUE) }
full <- function(v) { z <- rep(NA_real_, ncell(tmpl)); z[has] <- v; z }
png(file.path(out, "layers.png"), width = 2400, height = 1000, res = 150)
par(mfrow = c(1, 4), mar = c(1, 1, 2.5, 4))
plot(agg(full(d$live_g)), main = "Live vegetation (alternative model)", axes = FALSE, range = c(0, 1),
     col = hcl.colors(50, "YlGn", rev = TRUE))
plot(agg(pmin(n_out, 10)), main = "Predictors outside training range", axes = FALSE, col = hcl.colors(50, "Inferno"))
plot(agg(as.numeric(full(d$tall))), main = "Lidar canopy 3 m or taller", axes = FALSE, col = hcl.colors(50, "Blues", rev = TRUE))
lines(hand_v, col = "red", lwd = 0.4)
plot(agg(as.numeric(full(d$hand))), main = "Hand mask", axes = FALSE, col = hcl.colors(50, "Reds", rev = TRUE))
dev.off()
cat("done\n")
