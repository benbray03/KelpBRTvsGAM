library(sf)
library(ggplot2)
library(dplyr)

california <- st_read("shp/california.shp")

# Assign each year to a 25-year period
add_period <- function(df) {
  df %>%
    filter(year >= 2000, year <= 2100) %>%
    mutate(period = cut(
      year,
      breaks = c(1999, 2025, 2050, 2075, 2100),
      labels = c("2000–2025", "2026–2050", "2051–2075", "2076–2100")
    ))
}

site_means <- function(df, col_name) {
  df %>%
    add_period() %>%
    group_by(period, latitude, longitude) %>%
    summarise({{ col_name }} := mean(macpyr_log, na.rm = TRUE), .groups = "drop")
}

map_df <- site_means(gam, gam_mean) %>%
  left_join(site_means(brt, brt_mean),
            by = c("period", "latitude", "longitude")) %>%
  mutate(
    diff       = brt_mean - gam_mean,
    brt_higher = diff > 0
  )

ggplot(map_df) +
  geom_sf(data = california, fill = "grey85", color = "grey50", linewidth = 0.2) +
  geom_point(aes(x = longitude, y = latitude, color = brt_higher),
             alpha = 0.6, size = 1.5) +
  scale_color_manual(
    values = c("TRUE" = "#006E90", "FALSE" = "#F18F01"),
    labels = c("TRUE" = "BRT > GAM", "FALSE" = "GAM > BRT")
  ) +
  coord_sf(xlim = c(-120.0, -119.35), ylim = c(33.88, 34.10), expand = FALSE) +
  facet_wrap(~ period, ncol = 2) +
  labs(x = "Longitude", y = "Latitude", color = "Model Comparison") +
  theme_minimal() +
  theme(legend.position = "bottom")
