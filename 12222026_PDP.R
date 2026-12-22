# Partial dependence plots for the comparable BRT and GAM (Santa Cruz + Anacapa).
# Replaces 04012026_PDP.R and 04122026_BRT_PDP.R.
#
# Both models are treated identically:
#   - same background data (the training rows) and same grid of values
#   - same method: set one predictor to a value for every row, predict, average
#   - same scale: predicted log kelp density (response), not the GAM's link scale
#   - centered on each model's own mean prediction, so 0 = that model's average
# Run from the repo root in a fresh R session. Nothing is retrained.

library(tidyverse)
library(tidymodels)
library(xgboost)
library(mgcv)

# ---- 1. Settings (same thresholds as the model scripts) ----
lat_range <- c(33.94, 34.08)
lon_range <- c(-119.95, -119.35)
last_train_year <- 2015
n_grid <- 100

labels <- c(
  urchin_log                 = "Urchin density (log)",
  depth                      = "Depth (m)",
  temp_surface_upwelling     = "Surface temperature,\nupwelling season (°C)",
  no3_deepest_summer         = "Bottom nitrate,\nsummer",
  taucross_surface_upwelling = "Cross-shore wind stress,\nupwelling season",
  taualong_surface_upwelling = "Alongshore wind stress,\nupwelling season"
)
predictors <- names(labels)

# ---- 2. Models and data ----
brt_model <- readRDS("rds/giant_ci_brt_train2015_poisson.rds")
gam_model <- readRDS("rds/giant_ci_gam_train2015.rds")

train <- read_csv("csv/gams_training/macpyr_gams_training_historical_roms_0-30_5year.csv",
                  guess_max = 20000) |>
  filter(between(latitude,  lat_range[1], lat_range[2]),
         between(longitude, lon_range[1], lon_range[2]),
         year <= last_train_year) |>
  select(macpyr_log, all_of(predictors)) |>
  drop_na()

cat(nrow(train), "training rows (should be 2048)\n")

# Projected conditions, used only to set how far each curve extends
projected <- read_csv("csv/gam_predictions/giant_ci_gam_train2015_future_predictions_300res.csv",
                      col_select = all_of(predictors))

predict_model <- list(
  BRT = function(data) predict(brt_model, new_data = data)$.pred,
  GAM = function(data) as.numeric(predict(gam_model, newdata = data, type = "response"))
)

# ---- 3. Partial dependence ----
pdp_one <- function(feature, model_name) {
  train_lim <- range(train[[feature]])
  full_lim  <- range(c(train_lim, range(projected[[feature]], na.rm = TRUE)))
  # Training limits are added so the solid line reaches exactly to the edge
  grid <- sort(unique(c(seq(full_lim[1], full_lim[2], length.out = n_grid), train_lim)))
  
  predict_fun <- predict_model[[model_name]]
  baseline    <- mean(predict_fun(train))
  
  yhat <- map_dbl(grid, function(value) {
    background <- train
    background[[feature]] <- value
    mean(predict_fun(background))
  })
  
  tibble(feature = feature, model = model_name, value = grid,
         yhat = yhat, effect = yhat - baseline,
         in_training = between(grid, train_lim[1], train_lim[2]))
}

pdp_all <- expand_grid(feature = predictors, model_name = names(predict_model)) |>
  pmap(pdp_one) |>
  list_rbind()

write_csv(pdp_all, "csv/giant_ci_pdp_brt_vs_gam.csv")

# ---- 4. Agreement summary, inside the training range only ----
# effect_size = highest minus lowest point of the curve (log kelp density)
# shape_agreement = rank correlation between the two curves (1 = same direction)
effect_size <- pdp_all |>
  filter(in_training) |>
  summarise(effect_size = max(effect) - min(effect), .by = c(feature, model)) |>
  pivot_wider(names_from = model, values_from = effect_size,
              names_prefix = "effect_size_")

shape <- pdp_all |>
  filter(in_training) |>
  select(feature, model, value, effect) |>
  pivot_wider(names_from = model, values_from = effect) |>
  summarise(shape_agreement = cor(BRT, GAM, method = "spearman"), .by = feature)

pdp_summary <- left_join(effect_size, shape, by = "feature") |>
  arrange(desc(effect_size_BRT))
print(pdp_summary)
write_csv(pdp_summary, "csv/giant_ci_pdp_summary.csv")

# ---- 5. Plot ----
add_label <- function(df) {
  mutate(df, panel = factor(labels[feature], levels = unname(labels)))
}

rug_data <- train |>
  select(all_of(predictors)) |>
  pivot_longer(everything(), names_to = "feature", values_to = "value") |>
  distinct() |>
  add_label()

p_pdp <- ggplot(add_label(pdp_all), aes(x = value, y = effect, color = model)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50", linewidth = 0.4) +
  # Dotted = beyond the training data, solid = within it
  geom_line(linetype = "dotted", linewidth = 0.8) +
  geom_line(data = \(d) filter(d, in_training), linewidth = 1) +
  geom_rug(data = rug_data, aes(x = value), sides = "b", alpha = 0.2,
           inherit.aes = FALSE) +
  facet_wrap(~ panel, scales = "free_x", ncol = 3, strip.position = "bottom") +
  scale_color_manual(values = c("BRT" = "#458D67", "GAM" = "#e66101")) +
  labs(x = NULL, y = "Partial response\n(change in log kelp density from model mean)",
       color = "Model") +
  theme_classic(base_size = 12) +
  theme(legend.position    = "top",
        strip.background   = element_blank(),
        strip.placement    = "outside",
        panel.grid.major.y = element_line(color = "gray92", linewidth = 0.3),
        panel.spacing      = unit(0.8, "cm"))

print(p_pdp)

ggsave("figures/giant_ci_pdp_brt_vs_gam.png",
       plot = p_pdp, width = 10, height = 7, dpi = 300, bg = "white")
