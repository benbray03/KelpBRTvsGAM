# Map of the survey sites used to train both models (Santa Cruz + Anacapa,
# 2000-2015). Replaces 04252026_CaliforniaMap.R for the report's Figure 1.
# Run from the repo root.

library(tidyverse)
library(sf)

# ---- Same thresholds as 12222026_BRTModel.R and 12222026_GAMModel.R ----
lat_range <- c(33.94, 34.08)
lon_range <- c(-119.95, -119.35)
last_train_year <- 2015

# ---- Training sites ----
train_sites <- read_csv("csv/gams_training/macpyr_gams_training_historical_roms_0-30_5year.csv",
                        guess_max = 20000) |>
  filter(between(latitude,  lat_range[1], lat_range[2]),
         between(longitude, lon_range[1], lon_range[2]),
         year <= last_train_year) |>
  count(site, longitude, latitude, name = "n_rows")

# Should be 38 sites and 2048 rows
cat(n_distinct(train_sites$site), "sites,", sum(train_sites$n_rows), "training rows\n")

# ---- Map ----
california <- st_read("shp/CA_hires_WGS.shp", quiet = TRUE)

island_labels <- tibble(
  name      = c("Santa Cruz Island", "Anacapa Island"),
  longitude = c(-119.73, -119.40),
  latitude  = c(34.01, 34.035)
)

p_sites <- ggplot() +
  geom_sf(data = california, fill = "gray85", color = "gray50", linewidth = 0.3) +
  geom_point(data = train_sites, aes(x = longitude, y = latitude),
             color = "darkblue", size = 2, alpha = 0.7) +
  geom_text(data = island_labels, aes(x = longitude, y = latitude, label = name),
            size = 3.5, color = "gray25") +
  # A little wider than the thresholds so no site sits on the edge
  coord_sf(xlim = c(-119.96, -119.32), ylim = c(33.92, 34.10),
           expand = FALSE, default_crs = sf::st_crs(4326)) +
  scale_x_continuous(breaks = seq(-119.9, -119.4, by = 0.1)) +
  scale_y_continuous(breaks = seq(33.95, 34.10, by = 0.05)) +
  labs(x = "Longitude", y = "Latitude") +
  theme_bw() +
  theme(panel.grid = element_line(color = "gray93", linewidth = 0.3))

print(p_sites)

ggsave("figures/giant_ci_training_sites_map.png",
       plot = p_sites, width = 8, height = 3.6, dpi = 300, bg = "white")
am 