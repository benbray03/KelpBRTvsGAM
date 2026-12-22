# Train a giant kelp GAM on Santa Cruz + Anacapa only.
# Partner to 12222026_BRTModel.R: same area, data, predictors, train/test split,
# cross-validation folds and projection grid.
# Run from the repo root, after the BRT script has finished.
# Writes new files only; nothing existing is overwritten.

library(tidyverse)
library(tidymodels)
library(xgboost)
library(mgcv)

set.seed(42)   # same seed as the BRT script, so the folds are the same

# ---- 1. Settings (keep identical to 12222026_BRTModel.R) ----
lat_range <- c(33.94, 34.08)
lon_range <- c(-119.95, -119.35)

last_train_year <- 2015

predictors <- c("urchin_log", "depth",
                "taucross_surface_upwelling", "taualong_surface_upwelling",
                "temp_surface_upwelling", "no3_deepest_summer")

brt_path        <- "rds/giant_ci_brt_train2015_poisson.rds"
brt_tuning_path <- "csv/brt_predictions/giant_ci_brt_tuning_results.csv"

model_path  <- "rds/giant_ci_gam_train2015.rds"
perf_path   <- "csv/gam_predictions/giant_ci_brt_vs_gam_test_performance.csv"
future_path <- "csv/gam_predictions/giant_ci_gam_train2015_future_predictions_300res.csv"
hist_path   <- "csv/gam_predictions/giant_ci_gam_train2015_historical_predictions_300res.csv"

# ---- 2. Data and temporal split (same as BRT) ----
giant_ci <- read_csv("csv/gams_training/macpyr_gams_training_historical_roms_0-30_5year.csv",
                     guess_max = 20000) |>
  filter(between(latitude,  lat_range[1], lat_range[2]),
         between(longitude, lon_range[1], lon_range[2])) |>
  mutate(location = str_remove(site, "_(CEN|E|W|N|S)$")) |>
  select(site, location, year, latitude, longitude, macpyr_log, all_of(predictors)) |>
  drop_na()

train <- giant_ci |> filter(year <= last_train_year)
test  <- giant_ci |> filter(year >  last_train_year)

# Should match the BRT script: 2048 rows / 38 sites / 15 locations; 714 test rows
cat("Train:", nrow(train), "rows,", n_distinct(train$site), "sites,",
    n_distinct(train$location), "locations\n")
cat("Test: ", nrow(test), "rows,", n_distinct(test$site), "sites\n")

# ---- 3. Same cross-validation folds, grouped by location ----
folds <- group_vfold_cv(train, group = location,
                        v = min(10, n_distinct(train$location)))

# ---- 4. Model specification (same as 03262026_GAMModel.R) ----
make_formula <- function(vars) {
  as.formula(paste("macpyr_log ~",
                   paste0("s(", vars, ", k = 4, bs = 'cr')", collapse = " + ")))
}

fit_gam <- function(vars, data) {
  gam(make_formula(vars), data = data, method = "REML", family = tw())
}

predict_gam <- function(model, data) {
  as.numeric(predict(model, newdata = data, type = "response"))
}

# ---- 5. Cross-validated error ----
# The GAM has fixed settings, so nothing is tuned here. This gives an error
# measured on the same held-out locations as the BRT's tuning results.
gam_cv <- map_dfr(folds$splits, function(split) {
  held_out <- assessment(split)
  pred     <- predict_gam(fit_gam(predictors, analysis(split)), held_out)
  tibble(rmse = sqrt(mean((held_out$macpyr_log - pred)^2)),
         mae  = mean(abs(held_out$macpyr_log - pred)))
})

cat("GAM CV RMSE:", mean(gam_cv$rmse), " MAE:", mean(gam_cv$mae), "\n")

# The BRT value is the best of many settings, so it is slightly optimistic
read_csv(brt_tuning_path) |>
  filter(.metric == "rmse") |>
  slice_min(mean, n = 1, with_ties = FALSE) |>
  pull(mean) |>
  cat("<- best BRT CV RMSE\n")

# ---- 6. Fit on all training years and save ----
gam_model <- fit_gam(predictors, train)
saveRDS(gam_model, model_path)

print(summary(gam_model))                          # deviance explained (training)
tweedie_p <- gam_model$family$getTheta(TRUE)
cat("Tweedie p:", tweedie_p, "\n")                 # <- report in Methods

# Drop-one variable importance
full_dev <- summary(gam_model)$dev.expl
importance <- map_dfr(predictors, function(v) {
  reduced <- fit_gam(setdiff(predictors, v), train)
  tibble(variable = v, drop_in_dev_expl = full_dev - summary(reduced)$dev.expl)
}) |>
  arrange(desc(drop_in_dev_expl))
print(importance)

# ---- 7. Test performance, 2016+, BRT vs GAM vs training mean ----
# Use this table rather than section 7 of the BRT script, which loads the old GAM.
brt_model <- readRDS(brt_path)

tweedie_dev <- function(y, mu, p = tweedie_p) {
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
  test_scores("GAM", predict_gam(gam_model, test)),
  test_scores("Training mean", rep(mean(train$macpyr_log), nrow(test)))
)
print(performance)
write_csv(performance, perf_path)

# ---- 8. Projections, same area as training ----
project_gam <- function(in_path, out_path) {
  env <- readRDS(in_path) |>
    filter(between(latitude,  lat_range[1], lat_range[2]),
           between(longitude, lon_range[1], lon_range[2]))
  cat(n_distinct(paste(env$latitude, env$longitude)), "grid points\n")
  env |>
    mutate(macpyr_log = predict_gam(gam_model, env)) |>
    relocate(macpyr_log, .before = year) |>
    write_csv(out_path)
}

project_gam("csv/brt_predictions/future_for_kelp_projections_300res_poisson.rds",     future_path)
project_gam("csv/brt_predictions/historical_for_kelp_projections_300res_poisson.rds", hist_path)
