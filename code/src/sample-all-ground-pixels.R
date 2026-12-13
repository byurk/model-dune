library(sf)
library(tidyverse)
library(tictoc)
source("code/src/spatial-utils.R")

# Settings (environment), added 2026-12-13 so the script can be tested on a subset without
# touching clean_data/: QUADRATS (comma-separated numbers, default 34..83), OUT (default
# clean_data/labeled_pixels.rds).
QUADRATS <- if (Sys.getenv("QUADRATS") == "") seq(34, 83, 1) else as.integer(strsplit(Sys.getenv("QUADRATS"), ",")[[1]])
OUT <- Sys.getenv("OUT", "clean_data/labeled_pixels.rds")
stopifnot(!anyNA(QUADRATS), !anyDuplicated(QUADRATS))

tic()

## Check to ensure each directory has all the layers the first directory has
files <- list.files("raw_data/quadrats/quadrat34/", pattern = '.tif')
directories <- sprintf("raw_data/quadrats/quadrat%02d/", QUADRATS)

# (2026-12-13: a mismatch or an empty file now stops the run instead of only printing.)
for(directory in directories ){
  
  to_check <- list.files(directory, pattern = ".tif")
  
  if(!length(setdiff(files, to_check)) == 0 || !length(setdiff(to_check, files)) == 0){
    print(directory)
    print(setdiff(files, to_check))
    print(setdiff(to_check, files))
    stop("layer files differ from quadrat34 in ", directory)
  }
  
  for(file in list.files(directory, full.names = TRUE)){
    if(!file.size(file)){
      print(file)
      stop("empty file ", file)
    }
  }
}


directories <- tibble(directory = sprintf("raw_data/quadrats/quadrat%02d/", QUADRATS)) 

data <- directories |>
  mutate(image = map(directory, ~list.files(.x, pattern = '.tif'))) |>
  unnest(cols = image) |>
  mutate(image_path = paste0(directory, image)) |>
  mutate(polygon_path = paste0(directory, 'polygons.json')) |>
  mutate(include_polygon_data = case_when(
    image == 'rgb.tif' ~ TRUE,
    TRUE ~ FALSE
  )) 
  

# Keyed extraction (2026-12-13, after review). Before, each layer was extracted separately, the
# polygon ID and cell were dropped from every layer but rgb.tif, and the layers were bound side by
# side by row position, so a permuted or shifted layer could not be detected. Now each photo's
# layers are checked against the photo size in polygons.json and matched to rgb.tif on
# (quadrat, polygon ID, cell) (extract_quadrat_layers() in spatial-utils.R); the key travels as
# `.pid` through both binds below and is checked before it is dropped. Rows and columns come out
# in the original order, so the saved table is unchanged (code/src/tests/test-keyed-joins.R).
by_quadrat <- data |>
  group_by(directory) |>
  group_map(~ extract_quadrat_layers(.y$directory, .x$image, .x$polygon_path[1]), .keep = TRUE)
names(by_quadrat) <- sort(unique(data$directory))
data$pixels <- map2(data$directory, data$image, ~ by_quadrat[[.x]][[.y]])
rm(by_quadrat)

pixels <-  data |>
  group_by(image)  |>
  summarise(feature = list(bind_rows(pixels)))

# every image's rows must carry the same keys in the same order before binding side by side
pid <- pixels$feature[[1]]$.pid
for (k in seq_along(pixels$feature)) {
  if (!identical(pixels$feature[[k]]$.pid, pid)) stop("rows of ", pixels$image[k], " are not keyed like ", pixels$image[1])
  pixels$feature[[k]]$.pid <- NULL
}
stopifnot(!anyDuplicated(pid), length(pid) == sum(map_int(pixels$feature, nrow)) / nrow(pixels))
 
pixels <- bind_cols(pixels$feature) |>
  as_tibble() |>
  relocate(c(label, key, label, cell, area), .before = hsl_1) 

## After manually looking at the data set these changes need to be made
polygons_to_remove <- read_csv("clean_data/polygons_to_remove.csv", show_col_types = FALSE) |>
  mutate(key = paste0(quadrat, "_", poly_num)) |>
  select(key)

polygon_class_changes <- read_csv("clean_data/polygon_class_changes.csv", show_col_types = FALSE) |>
  mutate(key = paste0(quadrat, "_", poly_num)) |>
  select(c(key, class_to_change_to))

labeled_pixels  <- pixels |>
  filter(!(key %in% polygons_to_remove$key)) |>
  left_join(polygon_class_changes, by='key') |>
  mutate(label = case_when(
    !is.na(class_to_change_to) ~ class_to_change_to,
    TRUE ~ label
  )) |>
  select(-c(class_to_change_to)) |>
  dplyr::mutate(label = case_when(label == "live Marram grass" ~ "live vegetation", TRUE ~ label)) |>
  filter(is.element(label, c("live vegetation", "dead vegetation", "sand")))


# Save Data
saveRDS(labeled_pixels, OUT)
toc()

