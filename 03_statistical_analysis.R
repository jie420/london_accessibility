# ============================================================
# 03_statistical_analysis.R
# Stage 3: Statistical analysis
# Joins accessibility scores (A45/A60) with IMD deprivation
# deciles, tests for differences across deprivation groups
# (Kruskal-Wallis + Dunn), measures spatial autocorrelation
# (Moran's I), and fits OLS + spatial lag regression models.
# ============================================================

library(sf)
library(dplyr)
library(readr)
library(readxl)

# Kruskal-Wallis post-hoc Dunn test
library(dunn.test)

# Spatial autocorrelation + regression
library(spdep)
library(spatialreg)

# ---- 1. Load data ----
# Accessibility scores from Stage 2
accessibility <- read_csv("output/accessibility_scores.csv")

# IMD data
imd <- read_excel("data/imd/ID_2019_for_London.xlsx", sheet = "IMD 2019") %>%
  rename(
    lsoa_code  = `LSOA code (2011)`,
    imd_score  = `Index of Multiple Deprivation (IMD) Score`,
    imd_decile = `Index of Multiple Deprivation (IMD) Decile (where 1 is most deprived 10% of LSOAs)`
  ) %>%
  select(lsoa_code, imd_score, imd_decile)

# LSOA boundaries (needed for spatial analysis)
lsoa_boundaries <- st_read("data/boundaries/LSOA_2021_EW_BSC_V4.shp") %>%
  st_transform(4326) %>%
  st_make_valid()

# ---- 2. Join everything together ----
# Note: accessibility uses 2021 LSOA codes, IMD uses 2011 codes.
analysis_df <- accessibility %>%
  rename(lsoa_code = origin_id) %>%
  inner_join(imd, by = "lsoa_code") %>%
  mutate(imd_decile = factor(imd_decile, levels = 1:10))

cat("LSOAs in analysis:", nrow(analysis_df), "\n")

# Join to spatial object for later use
analysis_sf <- lsoa_boundaries %>%
  inner_join(analysis_df, by = c("LSOA21CD" = "lsoa_code"))

# ---- 3. Descriptive summary ----
# Mean A45 and A60 by IMD decile
analysis_df %>%
  group_by(imd_decile) %>%
  summarise(
    mean_A45 = mean(A45, na.rm = TRUE),
    mean_A60 = mean(A60, na.rm = TRUE),
    n = n()
  ) %>%
  print(n = 10)

# ---- 4. Kruskal-Wallis test ----
# Non-parametric test: do A45/A60 scores differ significantly across
# IMD decile groups?
kw_A45 <- kruskal.test(A45 ~ imd_decile, data = analysis_df)
kw_A60 <- kruskal.test(A60 ~ imd_decile, data = analysis_df)

cat("\nKruskal-Wallis test - A45:\n")
print(kw_A45)
cat("\nKruskal-Wallis test - A60:\n")
print(kw_A60)

# ---- 5. Post-hoc Dunn test ----
# If Kruskal-Wallis is significant, Dunn identifies WHICH pairs of
# deciles differ. Bonferroni correction applied for multiple comparisons.
dunn_A45 <- dunn.test(analysis_df$A45,
                      g = analysis_df$imd_decile,
                      method = "bonferroni",
                      kw = FALSE,
                      label = TRUE)

dunn_A60 <- dunn.test(analysis_df$A60,
                      g = analysis_df$imd_decile,
                      method = "bonferroni",
                      kw = FALSE,
                      label = TRUE)

# ---- 6. Moran's I (spatial autocorrelation) ----
# Tests whether accessibility scores cluster spatially (i.e. high-access
# LSOAs tend to be near other high-access LSOAs). Expected to be positive
# and significant given the polycentric structure of London's job market.

# Build spatial weights matrix (queen contiguity - shares edge or corner)
coords <- analysis_sf %>%
  st_centroid() %>%
  st_coordinates()

nb <- poly2nb(analysis_sf, queen = TRUE)
lw <- nb2listw(nb, style = "W", zero.policy = TRUE)

moran_A45 <- moran.test(analysis_sf$A45, lw, zero.policy = TRUE)
moran_A60 <- moran.test(analysis_sf$A60, lw, zero.policy = TRUE)

cat("\nMoran's I - A45:\n")
print(moran_A45)
cat("\nMoran's I - A60:\n")
print(moran_A60)

saveRDS(analysis_sf, "output/analysis_sf_after_moran.rds")

# ---- 6b. Local Moran's I (LISA) ----
# Complements the global Moran's I above by identifying WHERE spatial
# clusters occur, not just whether they exist.
local_moran_A45 <- localmoran(analysis_sf$A45, lw, zero.policy = TRUE)

analysis_sf <- analysis_sf %>%
  mutate(
    lisa_Ii = local_moran_A45[, "Ii"],
    lisa_p  = local_moran_A45[, "Pr(z != E(Ii))"],
    A45_scaled = as.numeric(scale(A45)),
    A45_lag_scaled = lag.listw(lw, A45_scaled, zero.policy = TRUE),
    lisa_quadrant = case_when(
      lisa_p >= 0.05 ~ "Not significant",
      A45_scaled > 0 & A45_lag_scaled > 0 ~ "High-High",
      A45_scaled < 0 & A45_lag_scaled < 0 ~ "Low-Low",
      A45_scaled > 0 & A45_lag_scaled < 0 ~ "High-Low",
      A45_scaled < 0 & A45_lag_scaled > 0 ~ "Low-High"
    )
  )

cat("\nLISA cluster counts (A45):\n")
print(table(analysis_sf$lisa_quadrant))

saveRDS(analysis_sf, "output/analysis_sf_after_lisa.rds")

# ---- 7. OLS regression ----
# Baseline model: how much of the variation in accessibility is
# explained by IMD score alone?
# imd_score used as continuous predictor (rather than decile) for regression.
library(sf)
library(dplyr)
library(spdep)
library(spatialreg)
library(readr)

analysis_sf <- readRDS("output/analysis_sf_after_lisa.rds")

nb <- poly2nb(analysis_sf, queen = TRUE)
lw <- nb2listw(nb, style = "W", zero.policy = TRUE)

ols_A45 <- lm(A45 ~ imd_score, data = analysis_sf)
ols_A60 <- lm(A60 ~ imd_score, data = analysis_sf)

cat("\nOLS - A45:\n")
summary(ols_A45)
cat("\nOLS - A60:\n")
summary(ols_A60)

# ---- 8. Spatial lag regression ----
# If Moran's I is significant, OLS residuals will be spatially
# autocorrelated (violating independence assumption). Spatial lag
# model adds a spatially lagged dependent variable (Wy) to account
# for this - neighbouring LSOAs' accessibility influences each other.
slag_A45 <- lagsarlm(A45 ~ imd_score, data = analysis_sf,
                     listw = lw, zero.policy = TRUE,
                     method = "Matrix")
slag_A60 <- lagsarlm(A60 ~ imd_score, data = analysis_sf,
                     listw = lw, zero.policy = TRUE,
                     method = "Matrix")

cat("\nSpatial lag model - A45:\n")
summary(slag_A45)
cat("\nSpatial lag model - A60:\n")
summary(slag_A60)

# ---- 9. Save results ----
# Save the joined analysis dataset for use in Stage 4 visualisation
write_csv(st_drop_geometry(analysis_sf), "output/analysis_results.csv")

cat("\nStage 3 complete. Results saved to output/analysis_results.csv\n")