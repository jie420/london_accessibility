# ============================================================
# 04_visualisation.R
# Stage 4: Visualisation
# Produces five outputs:
#   1. Box plot: A45 by IMD decile (key finding)
#   2. Box plot: A60 by IMD decile
#   3. Choropleth: A45 accessibility scores across London
#   4. LISA cluster map
#   5. Scatter plot: IMD score vs A45 with regression line
# ============================================================

library(sf)
library(dplyr)
library(readr)
library(ggplot2)

# ---- 1. Load results from Stage 3 ----
analysis_df <- read_csv("output/analysis_results.csv") %>%
  mutate(imd_decile = factor(imd_decile, levels = 1:10))

if (!exists("analysis_sf")) {
  library(readxl)
  lsoa_boundaries <- st_read("data/boundaries/LSOA_2021_EW_BSC_V4.shp") %>%
    st_transform(4326) %>%
    st_make_valid()
  analysis_sf <- lsoa_boundaries %>%
    inner_join(analysis_df, by = "LSOA21CD")
}

# ---- 2. Box plot: A45 by IMD decile ----
p_box_A45 <- ggplot(analysis_df, aes(x = imd_decile, y = A45 / 1000,
                                     fill = imd_decile)) +
  geom_boxplot(outlier.size = 0.4, outlier.alpha = 0.4, linewidth = 0.4) +
  scale_fill_brewer(palette = "RdYlBu", direction = 1, guide = "none") +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Public transport accessibility to employment by deprivation decile",
    subtitle = "A45: jobs reachable within 45 minutes, AM peak (08:00 departure, 10-min sampling window)",
    x = "IMD Decile (1 = most deprived)",
    y = "Jobs reachable (thousands)",
    caption = "Source: r5r routing on BODS GTFS + OSM; Census 2021 WP001; MHCLG IMD 2019"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    panel.grid.minor = element_blank()
  )

p_box_A45
ggsave("output/boxplot_A45_by_imd.png", p_box_A45,
       width = 9, height = 5.5, dpi = 300)

# ---- 3. Box plot: A60 by IMD decile ----
p_box_A60 <- ggplot(analysis_df, aes(x = imd_decile, y = A60 / 1000,
                                     fill = imd_decile)) +
  geom_boxplot(outlier.size = 0.4, outlier.alpha = 0.4, linewidth = 0.4) +
  scale_fill_brewer(palette = "RdYlBu", direction = 1, guide = "none") +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Public transport accessibility to employment by deprivation decile",
    subtitle = "A60: jobs reachable within 60 minutes, AM peak (08:00 departure, 10-min sampling window)",
    x = "IMD Decile (1 = most deprived)",
    y = "Jobs reachable (thousands)",
    caption = "Source: r5r routing on BODS GTFS + OSM; Census 2021 WP001; MHCLG IMD 2019"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    panel.grid.minor = element_blank()
  )

p_box_A60
ggsave("output/boxplot_A60_by_imd.png", p_box_A60,
       width = 9, height = 5.5, dpi = 300)

# ---- 4. Choropleth: A45 accessibility scores across London ----
p_choro_A45 <- ggplot(analysis_sf) +
  geom_sf(aes(fill = A45 / 1000), color = NA) +
  scale_fill_viridis_c(
    name = "Jobs reachable\n(thousands)",
    option = "magma",
    direction = -1
  ) +
  labs(
    title = "Public transport accessibility to employment across London LSOAs",
    subtitle = "A45: jobs reachable within 45 minutes, AM peak",
    caption = "Source: r5r routing on BODS GTFS + OSM; Census 2021 WP001"
  ) +
  theme_void(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    legend.position = "right"
  )

p_choro_A45
ggsave("output/choropleth_A45.png", p_choro_A45,
       width = 9, height = 8, dpi = 300)

# ---- 4b. LISA cluster map ----
p_lisa <- ggplot(analysis_sf) +
  geom_sf(aes(fill = lisa_quadrant), color = NA) +
  scale_fill_manual(
    name = "LISA cluster",
    values = c(
      "High-High"      = "#d7191c",
      "Low-Low"        = "#2c7bb6",
      "High-Low"       = "#fdae61",
      "Low-High"       = "#abd9e9",
      "Not significant" = "grey85"
    )
  ) +
  labs(
    title = "Local spatial clustering of accessibility (LISA)",
    subtitle = "A45: significant High-High / Low-Low clusters, α = 0.05",
    caption = "Source: r5r routing on BODS GTFS + OSM; Census 2021 WP001; MHCLG IMD 2019"
  ) +
  theme_void(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    legend.position = "right"
  )

p_lisa
ggsave("output/lisa_cluster_A45.png", p_lisa,
       width = 9, height = 8, dpi = 300)

# ---- 5. Scatter plot: IMD score vs A45 ----
# Shows the overall relationship and highlights the non-linearity
p_scatter <- ggplot(analysis_df, aes(x = imd_score, y = A45 / 1000)) +
  geom_point(aes(colour = imd_decile), alpha = 0.3, size = 0.7) +
  geom_smooth(method = "lm", colour = "black", linewidth = 0.8, se = TRUE) +
  geom_smooth(method = "loess", colour = "red",
              linewidth = 0.8, se = FALSE, linetype = "dashed") +
  scale_colour_brewer(palette = "RdYlBu", direction = 1,
                      name = "IMD Decile\n(1 = most deprived)") +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "IMD deprivation score vs public transport accessibility (A45)",
    subtitle = "Black line: OLS regression. Red dashed: LOESS smoother",
    x = "IMD Score (higher = more deprived)",
    y = "Jobs reachable within 45 min (thousands)",
    caption = "Source: MHCLG IMD 2019; r5r routing on BODS GTFS + OSM"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    panel.grid.minor = element_blank()
  )

p_scatter
ggsave("output/scatter_imd_vs_A45.png", p_scatter,
       width = 9, height = 6, dpi = 300)

cat("\nStage 4 complete. Four plots saved to output/\n")
cat("  output/boxplot_A45_by_imd.png\n")
cat("  output/boxplot_A60_by_imd.png\n")
cat("  output/choropleth_A45.png\n")
cat("  output/scatter_imd_vs_A45.png\n")
cat("  output/lisa_cluster_A45.png\n")