# Project the two Santa Cruz + Anacapa models onto the same grid.
# Uses the saved models, so nothing is retrained.
# Replaces the two giant_ci_gam_train2015_*_predictions files, which currently
# hold BRT predictions, and creates the missing BRT ones.
# Run from the repo root in a fresh R session.

library(tidyverse)
library(tidymodels)
library(xgboost)
library(mgcv)

lat_range <- c(33.94, 34.08)
lon_range <- c(-119.95, -119.35)

brt_model <- readRDS("rds/giant_ci_brt_train2015_poisson.rds")
gam_model <- readRDS("rds/giant_ci_gam_train2015.rds")

for (period in c("future", "historical")) {
  env <- readRDS(paste0("csv/brt_predictions/", period,
                        "_for_kelp_projections_300res_poisson.rds")) |>
    filter(between(latitude,  lat_range[1], lat_range[2]),
           between(longitude, lon_range[1], lon_range[2]))
  
  brt_pred <- predict(brt_model, new_data = env)$.pred
  gam_pred <- as.numeric(predict(gam_model, newdata = env, type = "response"))
  
  env |>
    mutate(macpyr_log = brt_pred) |>
    relocate(macpyr_log, .before = year) |>
    write_csv(paste0("csv/brt_predictions/giant_ci_brt_train2015_", period,
                     "_predictions_300res.csv"))
  
  env |>
    mutate(macpyr_log = gam_pred) |>
    relocate(macpyr_log, .before = year) |>
    write_csv(paste0("csv/gam_predictions/giant_ci_gam_train2015_", period,
                     "_predictions_300res.csv"))
  
  # Both should say 1607 grid points, and the two means should differ
  cat(period, "|", n_distinct(paste(env$latitude, env$longitude)), "grid points",
      "| BRT mean", round(mean(brt_pred), 4),
      "| GAM mean", round(mean(gam_pred), 4), "\n")
}
