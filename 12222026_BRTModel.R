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
lat_range <- c(33.94, 34.08)
lon_range <- c(-119.95, -119.35)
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
  min_n      = c(2, 5, 10, 20, 30, 40, 60), 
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

