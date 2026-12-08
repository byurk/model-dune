# Model 1 check prompted by review: is the 96.0% accuracy inflated because polygons from the same
# photograph are on both sides of the split? Same data preparation, recipe and final
# hyperparameters as ground-based-model-final.qmd; 10-fold CV holding out (1) polygons, (2) whole photos.
suppressMessages({library(tidyverse); library(tidymodels)})
m <- readRDS("outputs/xgb_model_final.rds")
spec <- extract_spec_parsnip(m); spec$eng_args$nthread <- rlang::quo(6)
wf <- workflow() %>% add_model(spec) %>% add_recipe(extract_preprocessor(m))
set.seed(8675309)
px <- readRDS("clean_data/labeled_pixels.rds") |>
  select(!contains("hsl") | contains("_3") | contains("_L3")) |>
  mutate(label = as.factor(label)) |> group_by(key) |> slice_sample(n = 1000) |> ungroup() |>
  mutate(photo = str_extract(key, "^\\d+"))
cat("pixels", nrow(px), "polygons", n_distinct(px$key), "photos", n_distinct(px$photo), "\n")
out <- "outputs/coverage_model_grouped/photo_cv_predictions.rds"; res <- list()
for (scheme in c("photo", "polygon")) {
  set.seed(4242)
  folds <- group_vfold_cv(px, v = 10, group = !!sym(if (scheme == "photo") "photo" else "key"), balance = "observations")
  for (i in seq_len(nrow(folds))) {
    t0 <- Sys.time(); a <- analysis(folds$splits[[i]]); h <- assessment(folds$splits[[i]])
    f <- fit(wf, a)
    res[[length(res) + 1]] <- tibble(scheme = scheme, fold = i, photo = h$photo, key = h$key, label = h$label,
                                     pred = predict(f, h)$.pred_class)
    saveRDS(bind_rows(res), out)
    cat(format(Sys.time(), "%T"), scheme, "fold", i, "accuracy", round(mean(tail(res, 1)[[1]]$label == tail(res, 1)[[1]]$pred), 4),
        "minutes", round(difftime(Sys.time(), t0, units = "mins"), 1), "\n")
  }
}
r <- bind_rows(res); stopifnot(all(count(r, scheme)$n == nrow(px)))
cat("RESULT overall accuracy\n"); print(r %>% group_by(scheme) %>% summarise(accuracy = mean(label == pred)))
cat("RESULT recall by class\n"); print(r %>% group_by(scheme, label) %>% summarise(n = n(), recall = mean(label == pred), .groups = "drop"))
cat("RESULT per-photo accuracy (photo scheme)\n"); print(summary((r %>% filter(scheme == "photo") %>% group_by(photo) %>% summarise(a = mean(label == pred)))$a))
cat("RESULT confusion, photo scheme (rows = truth)\n"); print(with(filter(r, scheme == "photo"), table(label, pred)))
