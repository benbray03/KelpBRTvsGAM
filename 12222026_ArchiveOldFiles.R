# Move files from before the 12/22/2026 rebuild into archive/.
# Folder structure is kept, so rds/x.rds becomes archive/rds/x.rds.
# Nothing is deleted or overwritten, and every move is logged so it can be undone.
#
# Run once with dry_run <- TRUE to see the list, then set it to FALSE and rerun.
# Run from the repo root.

dry_run <- FALSE

# FALSE keeps the bull kelp, urchin and stipes training data where it is
move_other_species <- TRUE

# ---- Safety check: right folder, and the current models exist ----
stopifnot(file.exists("rds/giant_ci_brt_train2015_poisson.rds"),
          file.exists("rds/giant_ci_gam_train2015.rds"))

# ---- 1. Old scripts, except the two that belong to the Shiny app ----
old_scripts <- setdiff(
  list.files(".", pattern = "^0[34][0-9]{6}_.*\\.R$"),
  c("03242026_paraquetconversion.R", "03282027_Ensemble_5_10.R")
)

# ---- 2. Old models ----
old_models <- c("rds/giant_se_gam.rds",
                "rds/giant_se_brt_deploy_poisson.rds")

# ---- 3. Old predictions ----
old_predictions <- list.files(c("csv/brt_predictions", "csv/gam_predictions"),
                              pattern = "^giant_se_", full.names = TRUE)

# ---- 4. Old figures (includes the figures/brt and figures/gam folders) ----
all_figures <- list.files("figures", full.names = TRUE)
old_figures <- c(all_figures[!startsWith(basename(all_figures), "giant_ci_")],
                 "spatial_extent.png")

# ---- 5. Training data not used by the current scripts ----
old_training <- setdiff(
  list.files("csv/gams_training", full.names = TRUE),
  "csv/gams_training/macpyr_gams_training_historical_roms_0-30_5year.csv"
)
if (!move_other_species) {
  old_training <- old_training[startsWith(basename(old_training), "macpyr_")]
}

# ---- 6. Other leftovers ----
other <- c("Dockerfile", "Claude outputs")

# ---- Build the list ----
from <- c(old_scripts, old_models, old_predictions, old_figures, old_training, other)
from <- from[file.exists(from)]          # skips anything already moved
to   <- file.path("archive", from)

# Never touch these, whatever the rules above matched
protected <- grepl("giant_ci_|_for_kelp_projections_|^12222026_", basename(from))
if (any(protected)) stop("Current files matched: ", paste(from[protected], collapse = ", "))

taken <- file.exists(to)
if (any(taken)) {
  message("Skipped, already in archive/: ", paste(from[taken], collapse = ", "))
  from <- from[!taken]
  to   <- to[!taken]
}

# ---- Preview or move ----
if (length(from) == 0) {
  cat("Nothing to move.\n")
} else if (dry_run) {
  cat("Would move", length(from), "items:\n")
  cat(paste0("  ", from), sep = "\n")
  cat("\nNothing has been moved. Set dry_run <- FALSE and rerun to move them.\n")
} else {
  for (folder in unique(dirname(to))) {
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  }
  moved <- file.rename(from, to)
  
  log_path <- "archive/moved_files_log.csv"
  has_log  <- file.exists(log_path)
  write.table(data.frame(from = from[moved], to = to[moved]), log_path, sep = ",",
              row.names = FALSE, append = has_log,
              col.names = !has_log)
  
  cat("Moved", sum(moved), "of", length(from), "items. Log:", log_path, "\n")
  if (any(!moved)) cat("NOT moved:", paste(from[!moved], collapse = ", "), "\n")
}

# ---- To undo everything, run these two lines ----
# log <- read.csv("archive/moved_files_log.csv")
# file.rename(log$to, log$from)