# Train a giant kelp BRT on the Channel Islands only.
# Same data, predictors and train/test split as 03262026_GAMModel.R, so the
# two models can be compared directly.
# Run from the repo root. Writes new files only; nothing existing is overwritten.

library(tidyverse)
library(tidymodels)
library(xgboost)
library(mgcv)

set.seed(42)

# ---- 1. Settings ----
# Default extent = the box the current GAM was trained on.
# If you change it, refit the GAM on the same box and set gam_path to the new model.
lat_range <- c(33.8, 34.1)
lon_range <- c(-120.5, -119.5)
gam_path  <- "rds/giant_se_gam.rds"

# Alternative: the projection area (Santa Cruz + Anacapa)
# lat_range <- c(33.8, 34.1)
# lon_range <- c(-120, -119.3)

last_train_year <- 2015

predictors <- c("urchin_log", "depth",
                "taucross_surface_upwelling", "taualong_surface_upwelling",
                "temp_surface_upwelling", "no3_deepest_summer")

model_path  <- "rds/giant_ci_brt_train2015_poisson.rds"
tuning_path <- "csv/brt_predictions/giant_ci_brt_tuning_results.csv"
future_path <- "csv/brt_predictions/giant_ci_brt_train2015_future_predictions_300res.csv"
hist_path   <- "csv/brt_predictions/giant_ci_brt_train2015_historical_predictions_300res.csv"

# ---- 2. Data and temporal split ----
giant_ci <- read_csv("csv/gams_training/macpyr_gams_training_historical_roms_0-30_5year.csv",
                     guess_max = 20000) |>
  filter(between(latitude,  lat_range[1], lat_range[2]),
         between(longitude, lon_range[1], lon_range[2])) |>
  # Adjacent sub-sites (e.g. SCI_HAZARDS_CEN / _E / _W) share one location
  mutate(location = str_remove(site, "_(CEN|E|W|N|S)$")) |>
  select(site, location, year, latitude, longitude, macpyr_log, all_of(predictors)) |>
  drop_na()

train <- giant_ci |> filter(year <= last_train_year)
test  <- giant_ci |> filter(year >  last_train_year)

cat("Train:", nrow(train), "rows,", n_distinct(train$site), "sites,",
    n_distinct(train$location), "locations\n")
cat("Test: ", nrow(test), "rows,", n_distinct(test$site), "sites\n")

# ---- 3. Cross-validation, grouped by location ----
# Transects at one location share the same ROMS values, so random folds would
# put near-copies in both training and validation and favour overfit models.
folds <- group_vfold_cv(train, group = location,
                        v = min(10, n_distinct(train$location)))

# ---- 4. Model specification ----
brt_spec <- boost_tree(
  mtry        = tune(),
  trees       = tune(),
  min_n       = tune(),
  learn_rate  = tune(),
  tree_depth  = 4,
  sample_size = 0.8
) |>
  set_engine("xgboost", objective = "count:poisson") |>
  set_mode("regression")

brt_wf <- workflow() |>
  add_formula(reformulate(predictors, response = "macpyr_log")) |>
  add_model(brt_spec)

# With a Poisson objective, min_n is a minimum sum of weights in each leaf, not
# a row count. Each row here weighs roughly 0.2, so min_n = 10 is ~50 rows.
# min_n = 100 (the lab model's value) would allow almost no splits here.
brt_grid <- expand_grid(
  mtry       = c(2, 3, 4),
  min_n      = c(2, 5, 10, 20),
  learn_rate = c(0.005, 0.01, 0.05),
  trees      = c(50, 100, 250, 500, 1000, 2000)
)

# ---- 5. Tune ----
brt_tuned <- tune_grid(
  brt_wf,
  resamples = folds,
  grid      = brt_grid,
  metrics   = metric_set(rmse, mae),
  control   = control_grid(verbose = TRUE)
)

write_csv(collect_metrics(brt_tuned), tuning_path)
print(show_best(brt_tuned, metric = "rmse", n = 10))

# RMSE rather than MAE: about a third of rows are zero, and MAE rewards
# predicting the (low) median instead of the mean.
best_params <- select_best(brt_tuned, metric = "rmse")
print(best_params)   # <- report these in Methods

# ---- 6. Fit on all training years and save ----
brt_model <- brt_wf |>
  finalize_workflow(best_params) |>
  fit(data = train)

saveRDS(brt_model, model_path)

print(xgb.importance(model = extract_fit_parsnip(brt_model)$fit))

# ---- 7. Test performance, 2016+, BRT vs GAM vs training mean ----
gam_model <- readRDS(gam_path)

tweedie_dev <- function(y, mu, p = 1.297) {   # p from the fitted GAM
  sum(2 * (y^(2 - p) / ((1 - p) * (2 - p)) -
             y * mu^(1 - p) / (1 - p) +
             mu^(2 - p) / (2 - p)))
}

test_scores <- function(name, pred) {
  obs <- test$macpyr_log
  tibble(
    model = name,
    rmse  = sqrt(mean((obs - pred)^2)),
    mae   = mean(abs(obs - pred)),
    r2    = if (sd(pred) > 0) cor(obs, pred)^2 else NA_real_,
    dev_explained = 1 - tweedie_dev(obs, pred) /
      tweedie_dev(obs, rep(mean(train$macpyr_log), length(obs)))
  )
}

performance <- bind_rows(
  test_scores("BRT", predict(brt_model, new_data = test)$.pred),
  test_scores("GAM", as.numeric(predict(gam_model, newdata = test, type = "response"))),
  test_scores("Training mean", rep(mean(train$macpyr_log), nrow(test)))
)
print(performance)

# ---- 8. Projections (same area as the existing _ci files) ----
project <- function(in_path, out_path) {
  env <- readRDS(in_path) |>
    filter(latitude  >= 33.9, latitude  <= 34.08,
           longitude >= -120, longitude <= -119.3)
  env |>
    mutate(macpyr_log = predict(brt_model, new_data = env)$.pred) |>
    relocate(macpyr_log, .before = year) |>
    write_csv(out_path)
}

project("csv/brt_predictions/future_for_kelp_projections_300res_poisson.rds",     future_path)
project("csv/brt_predictions/historical_for_kelp_projections_300res_poisson.rds", hist_path)
