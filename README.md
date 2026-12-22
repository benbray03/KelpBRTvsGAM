# Kelp BRT vs GAM

Do two common species distribution models, trained on the same data, give the same future for giant kelp?

This project compares a boosted regression tree (BRT) and a generalized additive model (GAM) of giant kelp (*Macrocystis pyrifera*) density at Santa Cruz and Anacapa Islands, California. Both models are projected to 2100 under three climate models.

**Contact:** Benjamin Bray, bebray01@gmail.com

## Main result

The two models predict held-out data about equally well, but project very different futures.

| | BRT | GAM |
|---|---|---|
| Test RMSE, 2016–2020 (training mean alone: 0.184) | 0.172 | 0.173 |
| Test deviance explained | 15.3% | 15.0% |
| Mean log kelp density, 2001–2025 | 0.089 | 0.076 |
| Mean log kelp density, 2076–2100 | 0.086 | 0.043 |
| **Change** | **−3%** | **−43%** |

**Read the projections with care.** Training temperatures stop at 15.7°C, and 94% of projected temperatures in 2076–2100 are outside the training range. There the BRT holds its last value and the GAM continues its curve, so much of the difference comes from how each model extrapolates. Neither projection can be validated. Test skill is also modest for both models.

## Study design

Both models use exactly the same data, predictors, split and projection grid.

| | |
|---|---|
| **Area** | 33.94 to 34.08°N, 119.35 to 119.95°W |
| **Response** | `macpyr_log`, log giant kelp density from PISCO subtidal surveys |
| **Training data** | 2000–2015: 2,048 rows, 38 sites, 15 locations |
| **Test data** | 2016–2020: 714 rows, 35 sites |
| **Projection grid** | 1,607 points at 300 m resolution |
| **Climate models** | GFDL, HADL and IPSL, downscaled with ROMS. Ensemble values are the mean of the three sets of predictions. |

**Predictors**

| Column | Meaning |
|---|---|
| `urchin_log` | Log purple urchin density. Future values come from a separate urchin BRT. |
| `depth` | Depth (m) |
| `temp_surface_upwelling` | Surface temperature, upwelling season (°C) |
| `no3_deepest_summer` | Bottom nitrate, summer |
| `taucross_surface_upwelling` | Cross-shore wind stress, upwelling season |
| `taualong_surface_upwelling` | Alongshore wind stress, upwelling season |

## Models

| | BRT | GAM |
|---|---|---|
| **Package** | `xgboost` via `tidymodels` | `mgcv` |
| **Distribution** | Poisson | Tweedie (p estimated, 1.359) |
| **Settings** | mtry 3, 500 trees, minimum node size 30, learning rate 0.01, depth 4, subsample 0.8 | Cubic regression splines, k = 4 per predictor, REML |
| **How chosen** | Grid search over 378 combinations, lowest cross-validated RMSE | Fixed in advance |

Cross-validation uses 10 folds grouped by survey location. Neighboring transects share the same ocean values, so random folds would put near-copies of the same data in both training and validation.

## How to run

Restore the package versions, then run the scripts from the repo root in this order. Start a fresh R session for each one.

```r
install.packages("renv")
renv::restore()
```

| Step | Script | What it does |
|---|---|---|
| 1 | `12222026_BRTModel.R` | Tunes and fits the BRT |
| 2 | `12222026_GAMModel.R` | Fits the GAM and scores both models on the test data |
| 3 | `12222026_Projections.R` | Projects both models, historical and future |
| 4 | `12222026_PDP.R` | Response curves for each predictor |
| 5 | `12222026_SummaryStats.R` | All tables and statistics |
| any time | `12222026_TrainingSitesMap.R` | Study area map |

Step 2 needs the BRT from step 1. If you change the BRT, rerun steps 2 to 5. If you change the study area, change `lat_range` and `lon_range` in every script.

## Outputs

| File | Contents |
|---|---|
| `rds/giant_ci_brt_train2015_poisson.rds` | Fitted BRT |
| `rds/giant_ci_gam_train2015.rds` | Fitted GAM |
| `csv/brt_predictions/giant_ci_brt_tuning_results.csv` | Error for every BRT setting tried |
| `csv/gam_predictions/giant_ci_brt_vs_gam_test_performance.csv` | Test scores for both models |
| `csv/brt_predictions/giant_ci_brt_train2015_*_predictions_300res.csv` | BRT projections |
| `csv/gam_predictions/giant_ci_gam_train2015_*_predictions_300res.csv` | GAM projections |
| `csv/giant_ci_pdp_*.csv` | Response curve values and summary |
| `csv/summary_stats/` | Report tables: variability, paired tests, change over time, depth, hotspots, extrapolation |
| `figures/giant_ci_*.png` | Figures |

## Input data

| File | Used by | In the repo? |
|---|---|---|
| `csv/gams_training/macpyr_gams_training_historical_roms_0-30_5year.csv` | Every script except Projections | Yes |
| `csv/brt_predictions/historical_for_kelp_projections_300res_poisson.rds` | Projections, GAM | Yes |
| `csv/brt_predictions/future_for_kelp_projections_300res_poisson.rds` | Projections, GAM | **No, too large.** Contact Benjamin Bray. |

The new projection files are also too large for GitHub. Recreate them by running step 3.

`shp/CA_hires_WGS.shp` is the coastline used in the map.

## Other files

- **`archive/`**: scripts, models and results from before the December 2026 rebuild. They used a different study area and training data, so don't mix them with current results. `archive/moved_files_log.csv` lists where each file came from.
- **`12222026_ArchiveOldFiles.R`**: the script that moved them.
- **`03282027_Ensemble_5_10.R`, `03242026_paraquetconversion.R`**: data preparation for the separate Kelp Forecasting Shiny app.
- **Other models in `rds/`** (bull kelp, urchin, stipes, `csw`): from the wider lab project. No script here loads them.

## To do

- Write the script for the trend, 1-to-1 and spatial map figures.
- Clean up `.gitignore`. It has leftover merge-conflict markers and ignores every `.csv` and `.rds`, including the small results tables.
