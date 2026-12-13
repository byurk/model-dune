library(tictoc)
source('code/src/spatial-utils.R')

directories <- sprintf("raw_data/quadrats/quadrat%02d", seq(34, 83, 1))

model_name <- "xgb_model_final"
model_path <- glue::glue("outputs/{model_name}.rds")
model <- readRDS(model_path)

out_directory <- glue::glue("clean_data/classified/{model_name}/")

if (!dir.exists(out_directory)) {
  dir.create(out_directory)
}

# Save what the class codes in the classified images mean (added 2026-12-13): classify_image()
# writes the position of the predicted class among the model's outcome levels.
write.csv(class_lookup_from_model(model), file.path(out_directory, "class_lookup.csv"), row.names = FALSE)

# dir <- directories[1]
# classify_image(dir, model_name, model)

directories |>
  map(\(x) {
    classify_image(x, model_name, model, overwrite = TRUE)
  })
