# Complex-scale (site-wide) cover statistics and figures for the paper, from the rebuilt cover map
# and the final study-area mask.
#
# Study area = cells with final_mask_reason == 0 (build-final-mask.R). The chosen ("alternative")
# model is cover_grouped.tif; the paper's original model (cover_original.tif) appears only as a
# comparison row in site_cover.csv and cover_classes.csv. Band order in both: dead, live, sand.
#
# Terrain scale. raw_data/ortho/dem.tif is the 2019 photogrammetric surface model (10.97 cm cells,
# EPSG:6345, metres). Slope from 11 cm cells measures ripples, footprints and grass tussocks rather
# than dune form, so the DEM is first averaged over 9 x 9 cells (0.987 m), slope is computed from that
# (degrees, terra::terrain, 8 neighbours), and slope and elevation are resampled (bilinear) onto the
# 0.33 m map grid. About 1 m is close to the 1 m quadrats the model was trained on and still resolves
# dune faces. For comparison the old 11 cm slope (outputs/ortho/slope.tif, map-statistics.qmd),
# averaged onto the map grid, is also correlated with cover (sensitivity rows in spearman.csv).
# The DEM is a surface model, so it includes vegetation height; tall woody cover is masked out.
# Nothing under outputs/ortho is written; the 1 m DEM and slope go to the output folder.
#
# Position. Lake Michigan is to the west, and the beach is masked, so the western edge of the study
# area is the foot of the foredune along most of the site. Distance inland = easting of a cell minus
# the easting of the westernmost study-area cell in the same map row (an east-west distance, not a
# true distance perpendicular to the shore; the shore runs close to north-south here).
#
# Zoom windows (100 m) are chosen by rule from the map itself, not by hand: most sand (>= 90% of the window kept;
# no 100 m window of open sand lies wholly inside the study area, so this one is sparse cover on sand),
# most live and most evenly mixed (>= 97% kept), and a window across the masked woodland edge.
# True colour = ortho bands 3, 2, 1 (as in grass-mask/review/README.md), averaged to 0.22 m.
#
# Inputs:  outputs/cover_map/{cover_grouped,cover_original,final_mask_reason,n_out_of_range}.tif,
#          outputs/cover_map/final_mask_reason.json, raw_data/ortho/dem.tif, raw_data/ortho/ortho.tif,
#          outputs/ortho/slope.tif (sensitivity only), raw_data/drone_sitched/coord_layer.shp
# Outputs (new folder outputs/cover_map/complex_scale/):
#          site_cover.csv, cover_distribution.csv, cover_classes.csv, cover_distribution.png,
#          spearman.csv, cover_by_slope.csv, cover_by_elevation.csv, terrain_check.csv, cover_terrain.png,
#          cover_by_distance.csv, cover_by_distance.png, zoom_windows.csv, map_full.png, map_zooms.png,
#          dem_1m.tif, slope_1m.tif, run_info.json
# Run from the project root on euler:  /opt/R/4.3.2/bin/Rscript code/src/complex-scale-stats.R
suppressPackageStartupMessages({library(terra); library(dplyr); library(readr); library(jsonlite)
  library(tidyr); library(ggplot2); library(patchwork)})
out <- "outputs/cover_map/complex_scale"; dir.create(out, showWarnings = FALSE, recursive = TRUE)
DEM_AGG <- 9                     # 9 x 10.97 cm = 0.987 m
BAND_M <- 25; WIN_M <- 100
classes <- c("dead", "live", "sand")
titles  <- c(live = "Live vegetation", dead = "Dead vegetation", sand = "Sand")   # panel order
line_col <- c(live = "#009E73", dead = "#D55E00", sand = "#0072B2")   # Okabe-Ito, same order
pal <- hcl.colors(100, "viridis")
GREY <- "grey85"

# ---- study area and site cover ----------------------------------------------------------------
reason_r <- rast("outputs/cover_map/final_mask_reason.tif")
cg_r <- rast("outputs/cover_map/cover_grouped.tif"); co_r <- rast("outputs/cover_map/cover_original.tif")
nout_r <- rast("outputs/cover_map/n_out_of_range.tif")
stopifnot(compareGeom(reason_r, cg_r), compareGeom(reason_r, co_r), compareGeom(reason_r, nout_r))
cell <- prod(res(reason_r))
reason <- values(reason_r)[, 1]; has <- !is.na(reason); kept <- has & reason == 0
cg <- values(cg_r); co <- values(co_r); n_out <- values(nout_r)[, 1]
stopifnot(!anyNA(cg[kept, ]), !anyNA(co[kept, ]), all(abs(rowSums(cg[kept, ]) - 1) < 1e-4))
xy <- xyFromCell(reason_r, which(kept))
d <- tibble(cellid = which(kept), x = xy[, 1], y = xy[, 2], row = rowFromCell(reason_r, which(kept)),
            dead = cg[kept, 1], live = cg[kept, 2], sand = cg[kept, 3],
            dead_o = co[kept, 1], live_o = co[kept, 2], sand_o = co[kept, 3], n_out = n_out[kept])
rm(xy)
area_m2 <- nrow(d) * cell
site <- bind_rows(
  tibble(model = "alternative (chosen)", class = classes, mean_proportion = c(mean(d$dead), mean(d$live), mean(d$sand))),
  tibble(model = "original (comparison)", class = classes, mean_proportion = c(mean(d$dead_o), mean(d$live_o), mean(d$sand_o)))) %>%
  mutate(area_m2 = mean_proportion * area_m2, area_ha = area_m2 / 1e4) %>%
  bind_rows(tibble(model = "both", class = "study area total", mean_proportion = 1, area_m2 = area_m2, area_ha = area_m2 / 1e4))
cat("\n== Site cover inside the study area ==\n"); print(as.data.frame(site), digits = 4)
write_csv(site, file.path(out, "site_cover.csv"))

# self-check against the table build-final-mask.R wrote for the same mask (no numbers typed in here,
# so the check still holds after the mask is rebuilt)
share_oor <- mean(d$n_out >= 1)
fm <- read_csv("outputs/cover_map/final_mask/cover_by_mask_reason.csv", show_col_types = FALSE) %>% filter(reason == "0 kept")
stopifnot(nrow(fm) == 1)
chk <- tibble(quantity = c("kept area m2", paste("alternative", classes), paste("original", classes), "share with >=1 predictor out of range"),
              expected = c(fm$area_m2, fm$dead_grouped, fm$live_grouped, fm$sand_grouped,
                           fm$dead_original, fm$live_original, fm$sand_original, fm$share_out_of_range),
              got = c(area_m2, site$mean_proportion[1:6], share_oor)) %>%
  mutate(match = abs(got - expected) < 1e-6 * pmax(1, abs(expected)))
cat("\n== Self-check against build-final-mask.R ==\n"); print(as.data.frame(chk), digits = 6)
stopifnot(all(chk$match))

# ---- distribution of per-cell cover -------------------------------------------------------------
brk <- seq(0, 1, by = 0.02)
dist <- bind_rows(lapply(classes, function(k) {
  h <- hist(pmin(pmax(d[[k]], 0), 1), breaks = brk, plot = FALSE)
  tibble(class = k, bin_low = head(brk, -1), bin_high = brk[-1], cells = h$counts)
})) %>% mutate(area_m2 = cells * cell, share_of_area = cells / nrow(d))
write_csv(dist, file.path(out, "cover_distribution.csv"))
simple <- function(dd, ll, ss) case_when(ss > 0.5 ~ "sand > 50%", ll > 0.5 ~ "live > 50%", dd > 0.5 ~ "dead > 50%", TRUE ~ "mixed (none > 50%)")
lev <- c("sand > 50%", "live > 50%", "dead > 50%", "mixed (none > 50%)")
cls <- bind_rows(
  tibble(model = "alternative (chosen)", cls = simple(d$dead, d$live, d$sand)),
  tibble(model = "original (comparison)", cls = simple(d$dead_o, d$live_o, d$sand_o))) %>%
  count(model, cls, name = "cells") %>% group_by(model) %>%
  mutate(share_of_area = cells / sum(cells), area_m2 = cells * cell, area_ha = area_m2 / 1e4) %>% ungroup() %>%
  mutate(cls = factor(cls, lev)) %>% arrange(model, cls) %>% rename(cover_class = cls)
cat("\n== Simple cover classes ==\n"); print(as.data.frame(cls), digits = 3)
write_csv(cls, file.path(out, "cover_classes.csv"))
qs <- d %>% summarise(across(all_of(classes), list(q10 = ~quantile(.x, .1), median = median, q90 = ~quantile(.x, .9))))
cat("\nper-cell quantiles (alternative):\n"); print(as.data.frame(qs), digits = 3)

theme_set(theme_bw(base_size = 9) + theme(panel.grid.minor = element_blank(), strip.background = element_blank(),
                                          strip.text = element_text(face = "bold", size = 9)))
p_hist <- ggplot(mutate(dist, class = factor(titles[class], titles)),
                 aes(x = (bin_low + bin_high) / 2, y = 100 * share_of_area, fill = class)) +
  geom_col(width = 0.02, colour = NA) + facet_wrap(~class, nrow = 1) +
  scale_fill_manual(values = setNames(line_col, titles), guide = "none") +
  scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, .25), labels = c("0", ".25", ".5", ".75", "1")) +
  labs(x = "Proportion of cell", y = "% of study area")
p_cls <- ggplot(cls, aes(x = cover_class, y = 100 * share_of_area, fill = model)) +
  geom_col(position = position_dodge(width = .75), width = .7) +
  geom_text(aes(label = sprintf("%.0f%%", 100 * share_of_area)), position = position_dodge(width = .75), vjust = -0.3, size = 2.6) +
  scale_fill_manual(values = c("grey30", "grey70"), name = NULL) +
  scale_y_continuous(expand = expansion(mult = c(0, .12))) +
  labs(x = NULL, y = "% of study area") + theme(legend.position = "top")
ggsave(file.path(out, "cover_distribution.png"), p_hist / p_cls, width = 6.5, height = 5, dpi = 300)

# ---- terrain --------------------------------------------------------------------------------------
dem <- rast("raw_data/ortho/dem.tif")
stopifnot(same.crs(dem, reason_r), linearUnits(dem) == 1)
dem1 <- aggregate(dem, DEM_AGG, fun = "mean", na.rm = TRUE, filename = file.path(out, "dem_1m.tif"), overwrite = TRUE)
slope1 <- terrain(dem1, v = "slope", unit = "degrees", neighbors = 8, filename = file.path(out, "slope_1m.tif"), overwrite = TRUE)
elev_m <- values(resample(dem1, reason_r, method = "bilinear"))[, 1]
slope_m <- values(resample(slope1, reason_r, method = "bilinear"))[, 1]
dem_raw_m <- values(resample(dem, reason_r, method = "average"))[, 1]      # check only: raw DEM averaged to map cells
slope_old <- values(resample(rast("outputs/ortho/slope.tif"), reason_r, method = "average"))[, 1]
d <- d %>% mutate(elev = elev_m[cellid], slope = slope_m[cellid], slope_11cm = slope_old[cellid])
rm(elev_m, slope_m, slope_old)
tc <- tibble(check = c("study-area cells with a raw DEM value", "study-area cells with 1 m elevation", "study-area cells with 1 m slope",
                       "elevation min (m)", "elevation 1st percentile (m)", "elevation median (m)", "elevation 99th percentile (m)", "elevation max (m)",
                       "slope median (deg)", "slope 99th percentile (deg)", "raw DEM min over whole file (m)", "raw DEM max over whole file (m)"),
             value = c(mean(!is.na(dem_raw_m[d$cellid])), mean(!is.na(d$elev)), mean(!is.na(d$slope)),
                       quantile(d$elev, c(0, .01, .5, .99, 1), na.rm = TRUE),
                       quantile(d$slope, c(.5, .99), na.rm = TRUE), as.numeric(unlist(global(dem, c("min", "max"), na.rm = TRUE)))))
rm(dem_raw_m)
cat("\n== DEM check ==\n"); print(as.data.frame(tc), digits = 5); write_csv(tc, file.path(out, "terrain_check.csv"))

dt <- filter(d, !is.na(elev), !is.na(slope))
sp <- cor(as.matrix(dt[, c("dead", "live", "sand", "slope", "elev")]), method = "spearman")
dt_old <- filter(d, !is.na(slope_11cm))
sp_old <- cor(as.matrix(dt_old[, c("dead", "live", "sand", "slope_11cm")]), method = "spearman")
spear <- bind_rows(
  tibble(class = classes, terrain = "slope (1 m DEM, deg)", rho = sp[classes, "slope"], cells = nrow(dt)),
  tibble(class = classes, terrain = "elevation (1 m DEM, m)", rho = sp[classes, "elev"], cells = nrow(dt)),
  tibble(class = classes, terrain = "sensitivity: slope from 11 cm DEM, averaged to map cell", rho = sp_old[classes, "slope_11cm"], cells = nrow(dt_old)))
cat("\n== Spearman correlation, alternative model, study area ==\n"); print(as.data.frame(spear), digits = 3)
cat(sprintf("Spearman slope vs elevation (1 m): %.3f\n", sp["slope", "elev"]))
write_csv(spear, file.path(out, "spearman.csv"))

binned <- function(df, var, breaks, labels) {
  df %>% mutate(bin = cut(.data[[var]], breaks, labels = labels, right = FALSE, include.lowest = TRUE)) %>%
    group_by(bin, .drop = FALSE) %>%
    summarise(cells = n(), area_m2 = n() * cell, dead = mean(dead), live = mean(live), sand = mean(sand), .groups = "drop") %>%
    mutate(share_of_area = cells / sum(cells))
}
sbrk <- c(seq(0, 35, 5), 90); slab <- c(paste0(head(sbrk, -2), "-", sbrk[2:8]), "35+")
by_slope <- binned(dt, "slope", sbrk, slab) %>% mutate(mid = c(seq(2.5, 32.5, 5), 37.5))
e0 <- floor(min(dt$elev)); e1 <- ceiling(max(dt$elev)); ebrk <- seq(e0 - e0 %% 2, e1 + 2, by = 2)
by_elev <- binned(dt, "elev", ebrk, paste0(head(ebrk, -1), "-", ebrk[-1])) %>% mutate(mid = head(ebrk, -1) + 1) %>% filter(cells > 0)
cat("\n== Cover by slope bin (deg) ==\n"); print(as.data.frame(by_slope), digits = 3)
cat("\n== Cover by elevation bin (m) ==\n"); print(as.data.frame(by_elev), digits = 3)
write_csv(rename(by_slope, slope_deg = bin, slope_mid = mid), file.path(out, "cover_by_slope.csv"))
write_csv(rename(by_elev, elevation_m = bin, elevation_mid = mid), file.path(out, "cover_by_elevation.csv"))

long <- function(b) pivot_longer(b, all_of(classes), names_to = "class", values_to = "cover") %>% mutate(class = factor(titles[class], titles))
cover_lines <- function(b, xlim) ggplot(long(b), aes(mid, cover, colour = class, shape = class)) + geom_line() + geom_point(size = 1.4) +
  scale_colour_manual(values = setNames(line_col, titles), name = NULL) + scale_shape_manual(values = c(16, 17, 15), name = NULL) +
  scale_y_continuous(limits = c(0, 1)) + coord_cartesian(xlim = xlim) + labs(x = NULL, y = "Mean proportion") + theme(legend.position = "top")
area_bars <- function(b, xl, w, xlim) ggplot(b, aes(mid, area_m2 / 1e4)) + geom_col(width = w * .85, fill = "grey55") +
  coord_cartesian(xlim = xlim) + labs(x = xl, y = "Area (ha)")
xl_s <- c(0, 40); xl_e <- range(by_elev$mid) + c(-1, 1)
p_ter <- (cover_lines(by_slope, xl_s) + cover_lines(by_elev, xl_e)) /
  (area_bars(by_slope, "Slope (degrees, 1 m DEM; last bar 35+)", 5, xl_s) + area_bars(by_elev, "Elevation (m, DEM)", 2, xl_e)) +
  plot_layout(heights = c(2, 1), guides = "collect") & theme(legend.position = "top")
ggsave(file.path(out, "cover_terrain.png"), p_ter, width = 6.5, height = 4.5, dpi = 300)

# ---- shore-to-inland profile ----------------------------------------------------------------------
d <- d %>% group_by(row) %>% mutate(dist = x - min(x)) %>% ungroup()
by_dist <- d %>% mutate(band = floor(dist / BAND_M) * BAND_M) %>% group_by(band) %>%
  summarise(cells = n(), area_m2 = n() * cell, dead = mean(dead), live = mean(live), sand = mean(sand),
            elevation_m = mean(elev, na.rm = TRUE), slope_deg = mean(slope, na.rm = TRUE), .groups = "drop") %>%
  mutate(band_label = paste0(band, "-", band + BAND_M), mid = band + BAND_M / 2)
cat("\n== Cover by distance east of the study area's western edge (m) ==\n"); print(as.data.frame(by_dist), digits = 3)
edge <- d %>% mutate(band = cut(dist, c(0, 2, 5, 10, 25), right = FALSE)) %>% filter(!is.na(band)) %>% group_by(band) %>%
  summarise(area_m2 = n() * cell, dead = mean(dead), live = mean(live), sand = mean(sand), .groups = "drop")
cat("\nfirst 25 m in finer bands (beach left inside the study area along the western edge?):\n"); print(as.data.frame(edge), digits = 3)
write_csv(select(by_dist, distance_m = band_label, mid, everything(), -band), file.path(out, "cover_by_distance.csv"))
xl_d <- c(0, max(by_dist$band) + BAND_M)
p_d1 <- cover_lines(by_dist, xl_d) + labs(y = "Mean proportion")
p_d2 <- ggplot(by_dist, aes(mid, elevation_m)) + geom_line() + geom_point(size = 1) + coord_cartesian(xlim = xl_d) + labs(x = NULL, y = "Elevation (m)")
p_d3 <- area_bars(by_dist, "Distance east of the western (lakeward) edge of the study area (m)", BAND_M, xl_d)
ggsave(file.path(out, "cover_by_distance.png"), p_d1 / p_d2 / p_d3 + plot_layout(heights = c(2.2, 1, 1)), width = 6.5, height = 5.5, dpi = 300)

# ---- zoom windows (chosen by rule) ----------------------------------------------------------------
B <- round(25 / res(reason_r)[1])                 # 76 cells = 25.0 m blocks
nb <- WIN_M / 25
zr <- function(v) setValues(rast(reason_r), v)
agg_sum <- function(v) as.matrix(aggregate(zr(v), B, fun = "sum", na.rm = TRUE), wide = TRUE)
M <- list(has = agg_sum(as.numeric(has)), kept = agg_sum(as.numeric(kept)), wood = agg_sum(as.numeric(has & reason %in% 2:3)))
for (k in 1:3) M[[classes[k]]] <- agg_sum(ifelse(kept, cg[, k], 0))
win <- expand.grid(r = 1:(nrow(M$has) - nb + 1), c = 1:(ncol(M$has) - nb + 1))
wsum <- function(m) mapply(function(r, c) sum(m[r:(r + nb - 1), c:(c + nb - 1)], na.rm = TRUE), win$r, win$c)
full <- B^2 * nb^2
win <- win %>% mutate(has = wsum(M$has) / full, kept = wsum(M$kept) / full, wood = wsum(M$wood) / full,
                      dead = wsum(M$dead) / wsum(M$kept), live = wsum(M$live) / wsum(M$kept), sand = wsum(M$sand) / wsum(M$kept))
pick <- function(w, taken) {
  if (nrow(taken)) for (i in seq_len(nrow(taken))) w <- filter(w, abs(r - taken$r[i]) >= nb | abs(c - taken$c[i]) >= nb)
  w[1, ]
}
taken <- tibble()
rules <- list(
  "sparse cover on sand" = function(w) arrange(filter(w, has > .99, kept >= .9), desc(sand)),
  "dense grass"    = function(w) arrange(filter(w, has > .99, kept >= .97), desc(live)),
  "mixed"          = function(w) arrange(filter(w, has > .99, kept >= .97), desc(pmin(dead, live, sand))),
  "masked edge"    = function(w) arrange(filter(w, has > .99, kept > .4, kept < .7), desc(wood)))
for (nm in names(rules)) taken <- bind_rows(taken, mutate(pick(rules[[nm]](win), taken), window = nm))
e <- ext(reason_r); rs <- res(reason_r)[1]
taken <- taken %>% mutate(id = LETTERS[1:n()], xmin = e$xmin + (c - 1) * B * rs, xmax = xmin + nb * B * rs,
                          ymax = e$ymax - (r - 1) * B * rs, ymin = ymax - nb * B * rs)
zw <- taken %>% transmute(id, window, xmin, xmax, ymin, ymax, crs = "EPSG:6345", share_kept = kept, share_masked_woodland = wood,
                          mean_dead = dead, mean_live = live, mean_sand = sand)
cat("\n== Zoom windows ==\n"); print(as.data.frame(zw), digits = 7); write_csv(zw, file.path(out, "zoom_windows.csv"))

# ---- full-site map --------------------------------------------------------------------------------
AGG <- 4                                           # 1.32 m display cells, about one printed pixel
cgk <- cg; cgk[!kept, ] <- NA; cov_kept <- setValues(rast(cg_r), cgk); names(cov_kept) <- classes; rm(cgk)
ka <- aggregate(zr(as.numeric(kept)), AGG, fun = "mean", na.rm = TRUE)
ha <- aggregate(zr(as.numeric(has)), AGG, fun = "max", na.rm = TRUE)
ca <- aggregate(cov_kept, AGG, fun = "mean", na.rm = TRUE)
ca <- mask(mask(ca, ka), ka < 0.5, maskvalues = TRUE)   # show cover where most of the display cell is kept
bg <- as.data.frame(ha, xy = TRUE, na.rm = TRUE); names(bg)[3] <- "has"; bg <- filter(bg, has > 0)
mp <- as.data.frame(ca, xy = TRUE, na.rm = FALSE) %>% pivot_longer(all_of(classes), names_to = "class", values_to = "cover") %>%
  filter(!is.na(cover)) %>% mutate(class = factor(titles[class], titles))
ctr <- vect("raw_data/drone_sitched/coord_layer.shp"); ctr <- project(ctr[ctr$corner == "c", ], crs(reason_r))
qd <- as.data.frame(geom(ctr)[, c("x", "y")]) %>% mutate(class = factor(titles["live"], titles))
stopifnot(nrow(qd) == 50)
bx <- taken %>% mutate(class = factor(titles["sand"], titles))
sb_x <- e$xmax - 260; sb_y <- e$ymin + 40
lp <- data.frame(class = factor(titles["live"], titles))   # scale bar and north arrow on the first panel only
map_theme <- theme_void(base_size = 9) + theme(strip.text = element_text(face = "bold", size = 9, margin = margin(b = 3)),
                                               legend.position = "bottom", legend.key.width = unit(1.4, "cm"), legend.key.height = unit(.25, "cm"),
                                               legend.title = element_text(vjust = 1))
sbar <- function(x0, y0, len, lab, th, sz = 2.5) list(
  annotate("rect", xmin = x0, xmax = x0 + len, ymin = y0, ymax = y0 + th, fill = "black"),
  annotate("text", x = x0 + len / 2, y = y0 + th * 2.2, label = lab, size = sz, vjust = 0))
p_map <- ggplot() + geom_raster(data = bg, aes(x, y), fill = GREY) + geom_raster(data = mp, aes(x, y, fill = cover)) +
  facet_wrap(~class, nrow = 1) +
  geom_point(data = qd, aes(x, y), shape = 21, fill = "white", colour = "black", size = 1.1, stroke = .3) +
  geom_rect(data = bx, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax), fill = NA, colour = "white", linewidth = .5) +
  geom_text(data = bx, aes(x = xmin - 8, y = ymax, label = id), colour = "black", fontface = "bold", size = 2.6, hjust = 1, vjust = 1) +
  scale_fill_gradientn(colours = pal, limits = c(0, 1), name = "Proportion of cell") +
  geom_rect(data = lp, aes(xmin = sb_x, xmax = sb_x + 200, ymin = sb_y, ymax = sb_y + 8), fill = "black") +
  geom_text(data = lp, aes(x = sb_x + 100, y = sb_y + 18, label = "200 m"), size = 2.5, vjust = 0) +
  geom_segment(data = lp, aes(x = e$xmax - 40, xend = e$xmax - 40, y = e$ymax - 130, yend = e$ymax - 40),
               arrow = arrow(length = unit(.12, "cm"), type = "closed")) +
  geom_text(data = lp, aes(x = e$xmax - 40, y = e$ymax - 145, label = "N"), size = 2.8, vjust = 1) +
  coord_equal(expand = FALSE) + map_theme
ggsave(file.path(out, "map_full.png"), p_map, width = 7, height = 4.2, dpi = 300, bg = "white")

# ---- zoom figure ----------------------------------------------------------------------------------
ortho <- rast("raw_data/ortho/ortho.tif")[[c(3, 2, 1)]]
rgbs <- lapply(seq_len(nrow(taken)), function(i) {
  w <- taken[i, ]; ex <- ext(w$xmin, w$xmax, w$ymin, w$ymax)
  a <- aggregate(crop(ortho, ex), 4, fun = "mean", na.rm = TRUE)
  m <- as.data.frame(a, xy = TRUE, na.rm = TRUE); names(m) <- c("x", "y", "R", "G", "B"); m$id <- w$id; m
})
rgb_all <- bind_rows(rgbs)
lim <- sapply(c("R", "G", "B"), function(b) quantile(rgb_all[[b]][rgb_all[[b]] < 65535], c(.01, .99)))
st <- function(v, b) pmin(pmax((v - lim[1, b]) / (lim[2, b] - lim[1, b]), 0), 1)
rgb_all$hex <- rgb(st(rgb_all$R, "R"), st(rgb_all$G, "G"), st(rgb_all$B, "B"))
panels <- list()
for (i in seq_len(nrow(taken))) {
  w <- taken[i, ]; ex <- ext(w$xmin, w$xmax, w$ymin, w$ymax)
  rowlab <- sprintf("%s  %s", w$id, w$window)
  p0 <- ggplot(rgb_all[rgb_all$id == w$id, ], aes(x, y, fill = hex)) + geom_raster() + scale_fill_identity() +
    annotate("rect", xmin = w$xmin + 3, xmax = w$xmin + 34, ymin = w$ymin + 3, ymax = w$ymin + 17, fill = "white", alpha = .85) +
    sbar(w$xmin + 6, w$ymin + 5, 25, "25 m", 2, sz = 2.2) +
    coord_equal(expand = FALSE, xlim = c(w$xmin, w$xmax), ylim = c(w$ymin, w$ymax)) +
    labs(y = rowlab, title = if (i == 1) "True colour" else NULL)
  cv <- crop(c(cov_kept, zr(as.numeric(has))), ex); names(cv) <- c(classes, "has")
  cdf <- as.data.frame(cv, xy = TRUE, na.rm = FALSE)
  pz <- lapply(c("live", "dead", "sand"), function(k) {
    ggplot(cdf) + geom_raster(data = filter(cdf, has == 1), aes(x, y), fill = GREY) +
      geom_raster(data = filter(cdf, !is.na(.data[[k]])), aes(x, y, fill = .data[[k]])) +
      scale_fill_gradientn(colours = pal, limits = c(0, 1), name = "Proportion of cell") +
      coord_equal(expand = FALSE, xlim = c(w$xmin, w$xmax), ylim = c(w$ymin, w$ymax)) +
      labs(title = if (i == 1) titles[[k]] else NULL, y = NULL)
  })
  panels <- c(panels, list(p0), pz)
}
zoom_theme <- theme_void(base_size = 9) + theme(plot.title = element_text(face = "bold", hjust = .5, size = 9, margin = margin(b = 3)),
                                                axis.title.y = element_text(angle = 90, face = "bold", size = 8.5, margin = margin(r = 3)),
                                                plot.margin = margin(2, 2, 2, 2), legend.position = "bottom",
                                                legend.key.width = unit(1.4, "cm"), legend.key.height = unit(.25, "cm"),
                                                legend.title = element_text(vjust = 1))
p_zoom <- wrap_plots(panels, ncol = 4, guides = "collect") & zoom_theme
ggsave(file.path(out, "map_zooms.png"), p_zoom, width = 6.5, height = 7.3, dpi = 300, bg = "white")

# ---- provenance -----------------------------------------------------------------------------------
sha <- function(dir) tryCatch(system2("git", c("-C", dir, "rev-parse", "HEAD"), stdout = TRUE), error = function(e) NA)
dirty <- function(dir) length(system2("git", c("-C", dir, "status", "--porcelain", "--untracked-files=no"), stdout = TRUE)) > 0
write_json(list(script = "code/src/complex-scale-stats.R", model_dune_commit = sha("."), model_dune_uncommitted = dirty("."),
                script_tracked = length(system2("git", c("ls-files", "code/src/complex-scale-stats.R"), stdout = TRUE)) > 0,
                mask_provenance = fromJSON("outputs/cover_map/final_mask_reason.json"),
                study_area_m2 = area_m2, cell_m2 = cell,
                terrain = list(dem = "raw_data/ortho/dem.tif", dem_aggregation_cells = DEM_AGG, dem_cell_m = res(dem1)[1],
                               slope = "terra::terrain, degrees, 8 neighbours, on the aggregated DEM; bilinear to map grid",
                               elevation = "aggregated DEM, bilinear to map grid"),
                distance = "x minus easting of the westernmost study-area cell in the same map row", band_m = BAND_M,
                zoom_window_m = WIN_M, R = R.version.string, terra = as.character(packageVersion("terra")),
                date = format(Sys.time()), host = Sys.info()[["nodename"]]),
           file.path(out, "run_info.json"), auto_unbox = TRUE, pretty = TRUE, digits = NA)
cat("done\n")
