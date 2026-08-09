# ============================================================
# 02_network_modelling.R
# Stage 2: Transport network modelling
# Build multimodal network (GTFS + OSM) in r5r, compute travel
# time matrix from LSOA centroids to employment destinations,
# derive A45 / A60 cumulative opportunity accessibility scores.
# ============================================================

# ---- 0. Java setup ----
options(java.parameters = "-Xmx6G")

library(r5r)
library(sf)
library(dplyr)
library(readr)

# ---- 1. Build the network ----
network_dir <- "data/network"
dir.create(network_dir, showWarnings = FALSE)

file.copy("data/gtfs/london_gtfs.zip", network_dir)
file.copy("data/osm/greater-london-latest.osm.pbf", network_dir)

list.files(network_dir)

r5r_core <- build_network(data_path = network_dir, verbose = TRUE)

# ---- 2. Prepare origins (LSOA centroids) and destinations ----
# Origins: all London LSOA centroids (from Stage 1 output)
lsoa_boundaries <- st_read("data/boundaries/london_lsoa_2021.gpkg") %>%
  st_transform(4326) %>%  # r5r requires WGS84 (EPSG:4326)
  st_make_valid()  # fixes invalid geometries (e.g. duplicate vertices) that
# would otherwise make st_centroid() fail under the s2 spherical engine.

origins <- lsoa_boundaries %>%
  st_centroid() %>%
  st_coordinates() %>%
  as.data.frame() %>%
  rename(lon = X, lat = Y) %>%
  mutate(id = lsoa_boundaries$LSOA21CD) %>%
  select(id, lon, lat)

# Destinations: for the full analysis this should also be all LSOA
# centroids (so cumulative opportunity scores can sum reachable
# workplace population).
destinations <- origins

# ---- 3. Compute the travel time matrix ----
# AM peak departure window, public transit + walk access/egress.
ttm <- travel_time_matrix(
  r5r_core = r5r_core,
  origins = origins,
  destinations = destinations,
  mode = c("WALK", "TRANSIT"),
  departure_datetime = as.POSIXct("2026-07-07 08:00:00", tz = "Europe/London"),  # representative Tuesday, AM peak
  max_trip_duration = 60,   # cap at 60 min - matches the largest threshold
  verbose = TRUE
)

write_csv(ttm, "output/travel_time_matrix.csv")

# ---- 4. Derive A45 / A60 accessibility scores ----
# Join workplace population (destination employment) to the matrix
workplace_pop <- read_csv("data/employment/WP001_lsoa.csv") %>%
  rename(destination_id = `Lower layer Super Output Areas Code`,
         jobs = Count)

ttm_with_jobs <- ttm %>%
  rename(origin_id = from_id, destination_id = to_id) %>%
  left_join(workplace_pop, by = "destination_id")

accessibility <- ttm_with_jobs %>%
  group_by(origin_id) %>%
  summarise(
    A45 = sum(jobs[travel_time_p50 <= 45], na.rm = TRUE),
    A60 = sum(jobs[travel_time_p50 <= 60], na.rm = TRUE)
  )

write_csv(accessibility, "output/accessibility_scores.csv")

summary(accessibility$A45)
summary(accessibility$A60)

# ---- 5. Stop r5r (frees Java memory) ----
r5r::stop_r5(r5r_core)