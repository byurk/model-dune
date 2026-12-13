library(glcm)
library(sf)
library(glue)
library(stringr)
library(tidymodels)
library(terra)
library(jsonlite)


classify_image <- function(feature_path_directory, model_name, model, out_path = NULL, overwrite = FALSE){

  if(is.null(out_path)){
    quadrat_number <- gsub("\\D", "", feature_path_directory)
    out_path <- glue('clean_data/classified/{model_name}/{quadrat_number}.tif')
  }

  features <- list.files(feature_path_directory, pattern = '.tif', full.names = TRUE)

  layers <- features |>
    lapply(\(x){
      image <- terra::rast(x)
      ext(image) <- c(0,1,0,1)
      return(image)
    }) |>
    terra::rast()

  layers |>
    terra::predict(model, fun = \(...){ pull(predict(...), .pred_class) |> as.numeric() }, filename = out_path, overwrite = overwrite)
  return(out_path)
}

add_ndvi <- function(ortho, red_band = 3L, nir_band = 5L){
  ndvi <- (ortho[[nir_band]] - ortho[[red_band]]) / (ortho[[nir_band]] + ortho[[red_band]])
  names(ndvi) <- "ndvi"
  c(ortho, ndvi)
}

add_hsv <- function(ortho, red_band = 3L, green_band = 2L, blue_band = 1L){
  rgb <- ortho[[c(red_band, green_band, blue_band)]] * (2^8-1)/(2^14-1)
  RGB(rgb) <- c(1,2,3)
  hsv <- terra::colorize(rgb, to="hsv")
  c(ortho, hsv)
}

get_contrast <- function(ortho, layer = 7L, statistic = 'contrast', window = 5L){
  raster<- ortho[[layer]]
  layer_name <- names(ortho)[layer]
  
  texture <- glcm(
    raster,
    statistics = statistic,
    window = c(window, window),
    shift = list(c(0, 1), c(1, 1), c(1, 0), c(1, -1)),
  )
  
  names(texture) <- paste0(layer_name, '_', statistic, '_W', window)
  return(terra::rast(texture))
}

# quadrant (0-3) is a region within the quadrat
# See https://docs.google.com/document/d/1fZsO6068yEvLJnU3if5tpVF9bU1i7cqadtJvj_2KteU/edit

create_quadrant_polygon <- function(quadrant, c_coords, i_coords, ii_coords) {
  #print(c_coords)
  #print(i_coords)
  # quadrant <- 0
  # 
  # # Assign values to c_coords, i_coords, and ii_coords
  # c_coords <- first$corner_c[[1]]
  # i_coords <- first$corner_i[[1]]
  # ii_coords <- first$corner_ii[[1]] 
  
  # Check and flip corners if necessary using cross_product
  # if (!cross_product(ii_coords - c_coords, i_coords - c_coords)) {
  #   temp <- i_coords
  #   i_coords <- ii_coords
  #   ii_coords <- temp
  # }
  
  # check corner labeling
  ci <- i_coords - c_coords 
  cii <- ii_coords - c_coords
  z = rbind(unlist(cii), unlist(ci)) %>% det() #cross-product
  if(z < 0){ # corners in wrong order
    i_old <- i_coords
    i_coords <- ii_coords
    ii_coords <- i_old
  }
  
  
  # Computing all coordinates needed for the four quadrants
  iii_coords <- i_coords + (ii_coords - c_coords)
  s1 <- (c_coords + i_coords) / 2
  s2 <- (i_coords + iii_coords) / 2
  s3 <- (ii_coords + iii_coords) / 2
  s4 <- (c_coords + ii_coords) / 2
  m <- (c_coords + iii_coords) / 2
  
  # Create a matrix with the coordinates of the specified quadrant
  coords <- switch(as.character(quadrant),
                   "0" = rbind(c_coords, s1, m, s4, c_coords),
                   "1" = rbind(s1, i_coords, s2, m, s1),
                   "2" = rbind(s4, m, s3, ii_coords, s4),
                   "3" = rbind(m, s2, iii_coords, s3, m),
                   "total" = rbind(c_coords, i_coords, iii_coords, ii_coords, c_coords)) 
  
  
  coords <-  lapply(coords, st_coordinates)
  #print(coords)
  
  polygon <- st_polygon(coords)
  #print(polygon)
  
  return(list(polygon))
}

cross_product <- function(x, y) {
  z <- cross(to_3d(x), to_3d(y))
  return(z[3] > 0)
}

to_3d <- function(t) {
  return(c(t[1], t[2], 0))
}


#function that converts matrix to polygon
polygon_from_matrix <- function(point_matrix, image_height) {
  #transform y so origin is at bottom left corner of image
  point_matrix[, 2] <- image_height - point_matrix[, 2]
  
  #repeat first point at end
  point_matrix <- rbind(point_matrix, point_matrix[1,])
  point_matrix_list <- list(point_matrix)
  #create sf polygon
  poly <- st_polygon(point_matrix_list)
  return(poly)
}

label_me_json_to_sf <- function(json_path) {
  
  #read in json file from labelme
  labeled_polys_list <- read_json(json_path, simplifyVector = TRUE)
  labeled_polys_list$imageData <- NULL
  
  #get the shapes data frame with all the stuff we want
  labeled_polys_tib <-
    labeled_polys_list$shapes |>
    as_tibble() |>
    mutate(imagePath = labeled_polys_list$imagePath)
  
  image_width <- labeled_polys_list$imageWidth
  image_height <- labeled_polys_list$imageHeight
  
  # add polygons to the tibble
  labeled_polys_tib <- labeled_polys_tib |>
    mutate(polys = lapply(points, polygon_from_matrix, image_height = image_height)) |>
    dplyr::select(-points)
  
  # create the sf object and remove unneeded variables
  labeled_polys_sf <-
    labeled_polys_tib |> 
    st_as_sf(sf_column_name = "polys") |>
    dplyr::select(-c(flags, group_id, shape_type))
  
  labeled_polys_sf$area = st_area(labeled_polys_sf$polys)
  
  return(labeled_polys_sf)
}

label_me_points_json_to_sf <- function(json_path){
  json <- read_json(json_path,simplifyVector=TRUE)
  json$imageData <- NULL
  
  shapes <- json$shapes
  imagePath <- json$imagePath
  im_wid <- json$imageWidth
  im_ht <- json$imageHeight
  
  #convert points to sf object
  labeled_points_sf <- shapes |>
    filter(shape_type == "point") |>
    mutate(
      x = sapply(points, function(p) p[[1]]),
      y = sapply(points, function(p) im_ht - p[[2]])
    ) |>
    mutate(corner = label) |>
    dplyr::select(-c(flags,group_id,shape_type, points, label)) |>
    rowwise() |>
    mutate(points = list(st_point(x = c(as.numeric(x), as.numeric(y)) ))) |>
    ungroup() |>
    st_as_sf()
  
  
  return(labeled_points_sf)
}


# Width and height (pixels) that a labelme file says its photo has.
json_image_size <- function(json_path) {
  j <- read_json(json_path, simplifyVector = TRUE)
  c(width = as.integer(j$imageWidth), height = as.integer(j$imageHeight))
}

# Stop unless a photo raster has the stated pixel size and terra's default pixel-unit extent
# 0..width x 0..height. The labelme polygons are in pixel units with y flipped by the JSON's
# imageHeight (polygon_from_matrix), so they land on the right pixels only under these conditions.
# (Safeguard added 2026-12-13 after review; terra::extract() has no `extent` argument, so the
# old extent = c(0, 4032, 0, 3024) was silently ignored.)
check_photo_geometry <- function(image, width, height, what = "") {
  ok <- terra::ncol(image) == width && terra::nrow(image) == height &&
    isTRUE(all.equal(unname(as.vector(terra::ext(image))), c(0, width, 0, height)))
  if (!ok) stop(sprintf("photo geometry %s: raster is %d x %d with extent %s, expected %d x %d with extent 0,%d,0,%d",
                        what, terra::ncol(image), terra::nrow(image), paste(as.vector(terra::ext(image)), collapse = ","),
                        width, height, width, height))
  invisible(TRUE)
}

# keep_keys = TRUE (added 2026-12-13) keeps the polygon ID and the cell number in the output of
# every layer, so that layers can be matched on (photo, polygon ID, cell) instead of by row
# position. The default FALSE gives the original columns.
extract_polygon_pixels <- function(image_path, polygon, include_polygon_info = TRUE , extent = c(0, 4032, 0, 3024),
                                   keep_keys = FALSE) {

  image <- terra::rast(image_path)

  quadrat_number <- gsub("\\D", "", image_path)

  if(is.character(polygon)) {
    wh <- json_image_size(polygon)
    check_photo_geometry(image, wh[["width"]], wh[["height"]], image_path)
    polygon <- label_me_json_to_sf(polygon)
  } else {
    check_photo_geometry(image, extent[2] - extent[1], extent[4] - extent[3], image_path)
  }

  poly_info <- polygon |>
    st_drop_geometry() |>
    mutate(ID = row_number()) |>
    mutate(key = paste0(quadrat_number,"_", ID))

  pixels <- terra::extract(image, polygon, cells = TRUE)

  drop_cols <- if (include_polygon_info) c('ID', 'imagePath') else c('ID', 'cell')
  if (keep_keys) drop_cols <- setdiff(drop_cols, c('ID', 'cell'))
  if(include_polygon_info){
    pixels <- pixels |>
      left_join(poly_info, by = "ID") |>
      (\(x) x[, !colnames(x) %in% drop_cols, drop = FALSE])() |>
      as_tibble()
  } else {
    pixels <- pixels |>
      (\(x) x[, !colnames(x) %in% drop_cols, drop = FALSE])()
  }

  return(pixels)
}

# Extract every layer of one quadrat photo and line the layers up on (polygon ID, cell), with the
# reference layer's (rgb.tif) row order. Returns a named list, one table per image, each with the
# original columns plus a numeric key `.pid` for (quadrat, polygon ID, cell); the reference table also carries
# the polygon columns (label, key, cell, area). Stops if any layer's photo geometry, polygon set or
# cell set differs from the reference. (Safeguard added 2026-12-13 after review.)
extract_quadrat_layers <- function(directory, images, polygon_path, reference = "rgb.tif") {
  stopifnot(reference %in% images, !anyDuplicated(images),
            normalizePath(dirname(polygon_path)) == normalizePath(directory))   # polygons from the same photo
  quadrat_number <- gsub("\\D", "", basename(normalizePath(directory)))
  tabs <- lapply(images, function(im) {
    extract_polygon_pixels(paste0(directory, im), polygon_path, include_polygon_info = (im == reference), keep_keys = TRUE)
  })
  names(tabs) <- images
  align_layer_tables(tabs, reference, quadrat_number)
}

# The matching step on its own (also used by the shuffle test). `tabs`: named list of extract
# tables, each with ID and cell. Each non-reference table is reordered to the reference's
# (ID, cell) order; any missing, extra or duplicated key stops the run.
align_layer_tables <- function(tabs, reference, quadrat_number) {
  ref <- tabs[[reference]]
  # numeric key (quadrat * 1000 + polygon ID) * 1e8 + cell: exact in a double, cheaper than strings
  pid_of <- function(t) {
    stopifnot(all(c("ID", "cell") %in% colnames(t)), all(t$ID < 1000), all(t$cell < 1e8))
    (as.numeric(quadrat_number) * 1000 + t$ID) * 1e8 + t$cell
  }
  ref_pid <- pid_of(ref)
  if (anyDuplicated(ref_pid)) stop("quadrat ", quadrat_number, ": duplicated (polygon ID, cell) in ", reference)
  out <- lapply(names(tabs), function(im) {
    t <- tabs[[im]]
    pid <- pid_of(t)
    if (anyDuplicated(pid)) stop("quadrat ", quadrat_number, ": duplicated (polygon ID, cell) in ", im)
    j <- match(ref_pid, pid)
    if (anyNA(j) || length(pid) != length(ref_pid))
      stop(sprintf("quadrat %s: layer %s does not cover the same (polygon ID, cell) keys as %s: %d missing, %d extra",
                   quadrat_number, im, reference, sum(is.na(j)), length(setdiff(pid, ref_pid))))
    t <- t[j, , drop = FALSE]
    keep <- if (im == reference) setdiff(colnames(t), "ID") else setdiff(colnames(t), c("ID", "cell"))
    t <- t[, keep, drop = FALSE]
    t$.pid <- ref_pid
    rownames(t) <- NULL
    t
  })
  names(out) <- names(tabs)
  out
}

# Class codes in the classified photos: classify_image() writes as.numeric(.pred_class), i.e. the
# position of the predicted class among the outcome factor's levels. This returns that lookup from
# a fitted workflow, so the codes need not be assumed. (Added 2026-12-13.)
class_lookup_from_model <- function(model) {
  lev <- levels(hardhat::extract_mold(model)$blueprint$ptypes$outcomes[[1]])
  stopifnot(length(lev) > 0)
  tibble::tibble(code = seq_along(lev), class = lev)
}

# Short column names used in the training table for each classifier class.
CLASS_COLUMNS <- c("dead vegetation" = "dead", "live vegetation" = "grass", "sand" = "sand")

# Check that the four quarters of each quadrat are distinct, valid, non-overlapping and tile the
# whole quadrat. `quads`: data frame with columns quadrat, quadrant and an sfc/list of polygons in
# column `geom`; `totals`: named list (by quadrat) of the whole-quadrat polygons, or NULL to use the
# union of the four. The fourth corner (iii) is inferred in create_quadrant_polygon(), so this is a
# check that the inferred figure is consistent, not that the corner is right. (Added 2026-12-13.)
check_quadrants <- function(quadrat, quadrant, geom, totals = NULL, what = "") {
  geom <- sf::st_sfc(geom)
  d <- tibble::tibble(quadrat = quadrat, quadrant = quadrant, i = seq_along(quadrat))
  per <- dplyr::count(d, quadrat)
  if (any(per$n != 4)) stop(what, ": quadrats without exactly four quarters: ", paste(per$quadrat[per$n != 4], collapse = ", "))
  dq <- dplyr::count(d, quadrat, quadrant)
  if (any(dq$n != 1) || !all(dplyr::summarise(dplyr::group_by(d, quadrat), ok = setequal(quadrant, c("zero", "one", "two", "three")))$ok))
    stop(what, ": quarter labels are not zero/one/two/three once each in every quadrat")
  if (!all(sf::st_is_valid(geom))) stop(what, ": invalid quarter polygons")
  a <- as.numeric(sf::st_area(geom))
  if (any(!(a > 0))) stop(what, ": quarter polygons with zero area")
  for (q in unique(quadrat)) {
    ii <- d$i[d$quadrat == q]
    g <- geom[ii]
    tot_area <- if (is.null(totals)) as.numeric(sf::st_area(sf::st_union(g))) else as.numeric(sf::st_area(sf::st_sfc(totals[[q]])))
    ov <- 0
    for (x in 1:3) for (y in (x + 1):4) {
      it <- sf::st_intersection(g[x], g[y])
      if (length(it)) ov <- ov + sum(as.numeric(sf::st_area(it)))
    }
    # tolerance 1e-6 of the quadrat's area: shoelace areas at UTM coordinates (~5e6 m) carry relative
    # rounding of about 1e-9 for a 0.3 m2 quadrat
    if (ov > 1e-6 * tot_area) stop(what, ": quarters of quadrat ", q, " overlap (area ", signif(ov, 3), ")")
    if (abs(sum(a[ii]) - tot_area) > 1e-6 * tot_area) stop(what, ": quarters of quadrat ", q, " do not tile the quadrat")
  }
  invisible(TRUE)
}




scale_polygon <- function(polygon, old_xmin = 0, old_xmax = 4032, old_ymin = 0, old_ymax = 3024, new_xmin = 0, new_xmax= 1, new_ymin = 0, new_ymax = 1)  {
  # Extract coordinates
  coords <- st_coordinates(polygon)[,-3][,-3]
  
  # Scale the x-coordinates
  coords[, 1] <- (coords[, 1] - old_xmin) / (old_xmax - old_xmin) * (new_xmax - new_xmin) + new_xmin
  
  # Scale the y-coordinates
  coords[, 2] <- (coords[, 2] - old_ymin) / (old_ymax - old_ymin) * (new_ymax - new_ymin) + new_ymin
  
  # Create a new polygon with scaled coordinates
  new_polygon <- st_polygon(list(coords))
  
  return(new_polygon)
}

sanitize_polygon <- function(polygon)  {
  # Extract coordinates
  coords <- st_coordinates(polygon)[,-3][,-3]
  
  # Create a new polygon with scaled coordinates
  new_polygon <- st_polygon(list(coords))
  
  return(new_polygon)
}

#polygon <- ground_quadrants[2,]$geometry[[1]]
#scaled <- scale_polygon(polygon)
#scaled
