# Summary statistics for the BRT vs GAM projections (Santa Cruz + Anacapa).
# Replaces 04212026_SummaryStats.R. Writes every table to csv/summary_stats/.
# Run from the repo root, after 12222026_Projections.R.

library(tidyverse)

# ---- 1. Settings (same thresholds as the model scripts) ----
lat_range <- c(33.94, 34.08)
lon_range <- c(-119.95, -119.35)
last_train_year <- 2015

predictors <- c("urchin_log", "depth",
                "taucross_surface_upwelling", "taualong_surface_upwelling",
                "temp_surface_upwelling", "no3_deepest_summer")

out_dir <- "csv/summary_stats"
dir.create(out_dir, showWarnings = FALSE)

save_table <- function(table, name) {
  cat("\n----", name, "----\n")
  print(as.data.frame(table), digits = 4, row.names = FALSE)
  write_csv(table, file.path(out_dir, paste0(name, ".csv")))
}

# ---- 2. Load projections and pair them ----
keys <- c("longitude", "latitude", "year", "model")   # model = climate model (ESM)

brt <- read_csv("csv/brt_predictions/giant_ci_brt_train2015_future_predictions_300res.csv",
                col_select = all_of(c(keys, predictors, "macpyr_log")))
gam <- read_csv("csv/gam_predictions/giant_ci_gam_train2015_future_predictions_300res.csv",
                col_select = all_of(c(keys, "macpyr_log")))

# Both files come from the same grid in the same order; stop if they don't
stopifnot(nrow(brt) == nrow(gam),
          isTRUE(all.equal(as.data.frame(brt[keys]), as.data.frame(gam[keys]),
                           check.attributes = FALSE)))

period_labels <- c("2001-2025", "2026-2050", "2051-2075", "2076-2100")

paired <- brt |>
  rename(esm = model, BRT = macpyr_log) |>
  mutate(GAM    = gam$macpyr_log,
         period = cut(year, breaks = c(2000, 2025, 2050, 2075, 2100),
                      labels = period_labels))

long <- paired |>
  select(longitude, latitude, year, period, esm, depth, BRT, GAM) |>
  pivot_longer(c(BRT, GAM), names_to = "model", values_to = "kelp")

# ---- 3. Table 1: level and variability ----
# One mean per grid point across all years and ESMs
site_stats <- long |>
  summarise(mean = mean(kelp), sd = sd(kelp), depth = first(depth),
            .by = c(longitude, latitude, model))

table1 <- site_stats |>
  summarise(n_sites        = n(),
            mean_log_kelp  = mean(mean),
            between_sd     = sd(mean),
            cv             = between_sd / mean_log_kelp,
            within_site_sd = median(sd),
            lowest_site    = min(mean),
            highest_site   = max(mean),
            .by = model)
save_table(table1, "table1_level_and_variability")

# ---- 4. Table 2: paired comparison of site means (GAM minus BRT) ----
site_wide <- site_stats |>
  select(longitude, latitude, depth, model, mean) |>
  pivot_wider(names_from = model, values_from = mean) |>
  mutate(diff = GAM - BRT)

shapiro <- shapiro.test(site_wide$diff)
ttest   <- t.test(site_wide$GAM, site_wide$BRT, paired = TRUE)
wilcox  <- wilcox.test(site_wide$GAM, site_wide$BRT, paired = TRUE)

# Paired Cohen's d (mean difference / SD of differences), with a 95% CI from
# the noncentral t distribution
n_sites  <- nrow(site_wide)
t_value  <- unname(ttest$statistic)
cohens_d <- mean(site_wide$diff) / sd(site_wide$diff)
d_limit  <- function(prob) {
  uniroot(\(ncp) pt(t_value, df = n_sites - 1, ncp = ncp) - prob,
          interval = t_value + c(-6, 6), tol = 1e-8)$root / sqrt(n_sites)
}

# p-values print as 0 when below R's smallest reportable value; write < 2.2e-16
table2 <- tibble(
  test      = c("Shapiro-Wilk", "Paired t-test (mean difference)",
                "Wilcoxon signed-rank", "Cohen's d (paired)"),
  statistic = c(unname(shapiro$statistic), t_value,
                unname(wilcox$statistic), cohens_d),
  df        = c(NA, unname(ttest$parameter), NA, NA),
  p_value   = c(shapiro$p.value, ttest$p.value, wilcox$p.value, NA),
  estimate  = c(NA, unname(ttest$estimate), NA, cohens_d),
  ci_low    = c(NA, ttest$conf.int[1], NA, d_limit(0.975)),
  ci_high   = c(NA, ttest$conf.int[2], NA, d_limit(0.025))
)
save_table(table2, "table2_paired_tests")

# ---- 5. Change over time ----
period_means <- long |>
  summarise(kelp = mean(kelp), .by = c(model, period)) |>
  arrange(model, period) |>
  mutate(pct_change_from_first = 100 * (kelp / first(kelp) - 1), .by = model)
save_table(period_means, "period_means")

# Same, for each climate model: shows how far the ESMs disagree
period_means_esm <- long |>
  summarise(kelp = mean(kelp), .by = c(model, esm, period)) |>
  arrange(model, esm, period) |>
  mutate(pct_change_from_first = 100 * (kelp / first(kelp) - 1), .by = c(model, esm))
save_table(period_means_esm, "period_means_by_esm")

# Annual ensemble means, for the trend figure
annual_means <- long |>
  summarise(kelp = mean(kelp), .by = c(model, year)) |>
  arrange(model, year)
write_csv(annual_means, file.path(out_dir, "annual_means.csv"))

# ---- 6. Where the models differ: depth ----
depth_bins <- site_wide |>
  mutate(depth_bin = cut(depth, c(0, 5, 10, 15, 20, Inf), include.lowest = TRUE,
                         labels = c("0-5 m", "5-10 m", "10-15 m", "15-20 m", ">20 m"))) |>
  summarise(n_sites = n(), BRT = mean(BRT), GAM = mean(GAM),
            brt_minus_gam = mean(-diff), .by = depth_bin) |>
  arrange(depth_bin)
save_table(depth_bins, "difference_by_depth")

agreement <- tibble(
  measure = c("Percent of sites where BRT is higher",
              "Rank correlation, BRT vs GAM site means",
              "Rank correlation, depth vs BRT",
              "Rank correlation, depth vs GAM"),
  value   = c(100 * mean(site_wide$diff < 0),
              cor(site_wide$BRT,   site_wide$GAM, method = "spearman"),
              cor(site_wide$depth, site_wide$BRT, method = "spearman"),
              cor(site_wide$depth, site_wide$GAM, method = "spearman"))
)
save_table(agreement, "agreement")

# ---- 7. Hotspot overlap: share of top-10% sites both models pick ----
n_top <- round(0.10 * n_sites)

hotspots <- long |>
  summarise(kelp = mean(kelp), .by = c(model, period, longitude, latitude)) |>
  slice_max(kelp, n = n_top, by = c(model, period), with_ties = FALSE) |>
  count(period, longitude, latitude, name = "n_models") |>
  summarise(sites_in_top_10pct = n_top,
            shared_sites       = sum(n_models == 2),
            pct_overlap        = 100 * shared_sites / n_top, .by = period) |>
  arrange(period)
save_table(hotspots, "hotspot_overlap")

# ---- 8. Extrapolation: projected values outside the training range ----
train <- read_csv("csv/gams_training/macpyr_gams_training_historical_roms_0-30_5year.csv",
                  guess_max = 20000) |>
  filter(between(latitude,  lat_range[1], lat_range[2]),
         between(longitude, lon_range[1], lon_range[2]),
         year <= last_train_year)

extrapolation <- map(predictors, function(v) {
  limits <- range(train[[v]], na.rm = TRUE)
  paired |>
    summarise(pct_outside = 100 * mean(.data[[v]] < limits[1] | .data[[v]] > limits[2]),
              .by = period) |>
    mutate(predictor = v, train_min = limits[1], train_max = limits[2])
}) |>
  list_rbind() |>
  arrange(period) |>
  pivot_wider(names_from = period, values_from = pct_outside,
              names_prefix = "pct_outside_")
save_table(extrapolation, "extrapolation")
