library(sf)
library(dplyr)
library(stringr)
library(readxl)
library(ggplot2)

# ---- 1. Read data ----
lsoa_boundaries <- st_read("data/boundaries/LSOA_2021_EW_BSC_V4.shp")
imd <- read_excel("data/imd/ID_2019_for_London.xlsx", sheet = "IMD 2019")

# ---- 2. Filter boundaries to Greater London (33 boroughs + City of London) ----
london_33 <- c(
  "City of London", "Barking and Dagenham", "Barnet", "Bexley", "Brent",
  "Bromley", "Camden", "Croydon", "Ealing", "Enfield", "Greenwich",
  "Hackney", "Hammersmith and Fulham", "Haringey", "Harrow", "Havering",
  "Hillingdon", "Hounslow", "Islington", "Kensington and Chelsea",
  "Kingston upon Thames", "Lambeth", "Lewisham", "Merton", "Newham",
  "Redbridge", "Richmond upon Thames", "Southwark", "Sutton", "Tower Hamlets",
  "Waltham Forest", "Wandsworth", "Westminster"
)

lsoa_boundaries <- lsoa_boundaries %>%
  mutate(borough = str_replace(LSOA21NM, "\\s+\\d{3}[A-Z]$", "")) %>%
  filter(borough %in% london_33)

cat("London LSOAs (2021 boundaries, filtered to 33 boroughs):", nrow(lsoa_boundaries), "\n")

# ---- 2b. Save filtered London LSOA boundaries for downstream scripts ----
dir.create("data/boundaries", showWarnings = FALSE, recursive = TRUE)
st_write(
  lsoa_boundaries,
  "data/boundaries/london_lsoa_2021.gpkg",
  delete_dsn = TRUE
)

# ---- 3. Tidy column names ----
imd <- imd %>%
  rename(
    lsoa_code  = `LSOA code (2011)`,
    imd_decile = `Index of Multiple Deprivation (IMD) Decile (where 1 is most deprived 10% of LSOAs)`
  ) %>%
  select(lsoa_code, imd_decile)

# ---- 4. Join (2021 boundaries -> 2011 IMD codes) ----
# Note: IMD 2019 uses 2011 LSOA codes, boundaries are 2021 vintage.
london_imd <- lsoa_boundaries %>%
  inner_join(imd, by = c("LSOA21CD" = "lsoa_code"))

match_rate <- nrow(london_imd) / nrow(lsoa_boundaries)
cat("Match rate:", round(match_rate * 100, 1), "%\n")

# ---- 5. Map ----
p <- ggplot(london_imd) +
  geom_sf(aes(fill = factor(imd_decile)), color = NA) +
  scale_fill_brewer(
    palette = "RdYlBu",
    name = "IMD Decile\n(1 = most deprived)",
    direction = 1
  ) +
  labs(
    title = "Index of Multiple Deprivation across London LSOAs, 2019",
    caption = paste0("Source: MHCLG/ONS IMD 2019; ONS LSOA 2021 boundaries (n = ",
                     nrow(london_imd), " matched LSOAs, ",
                     round(match_rate * 100, 1), "% match rate)")
  ) +
  theme_void() +
  theme(legend.position = "right")

p

ggsave("output/imd_choropleth.png", p, width = 9, height = 8, dpi = 300)