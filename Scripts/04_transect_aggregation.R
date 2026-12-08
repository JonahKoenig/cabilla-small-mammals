# ==============================================================================
# 04_transect_aggregation.R
# Collapse the camera-bin data to one row per transect (n = 20: 10 ancient,
# 10 secondary). All analyses in the manuscript are at this level.
# Reads   : Data/derived/mammal_data_complete.csv
# Writes  : Data/derived/final_transect_data.csv
# ==============================================================================
source("Scripts/00_config.R")

mam_full <- read.csv(file.path(dir_derived, "mammal_data_complete.csv"))

# ---- Camera-level vegetation / canopy values (one row per camera) ------------
camera_level <- mam_full %>%
  group_by(Location, Transect, id) %>%
  summarise(across(c(FC, CC, species_no, vegetation_height, total_tree,
                     starts_with("percent_"), total_percent_cover), first),
            .groups = "drop")

transect_vegetation <- camera_level %>%
  group_by(Location, Transect) %>%
  summarise(
    n_vegetation_cameras  = n(),
    mean_FC               = mean(FC),
    mean_CC               = mean(CC),
    mean_species_no       = mean(species_no),
    mean_vegetation_height = mean(vegetation_height),
    mean_total_tree       = mean(total_tree),
    across(starts_with("percent_"), mean, .names = "mean_{.col}"),
    mean_total_percent_cover = mean(total_percent_cover),
    .groups = "drop")

# ---- Weather: mean of the daily values over the DISTINCT dates sampled on each
# transect (each date counts once, however many cameras were running) ----------
transect_weather <- mam_full %>%
  distinct(Location, Transect, Date, illumination, moonPhase, precipitation_mm) %>%
  group_by(Location, Transect) %>%
  summarise(mean_illumination     = mean(illumination, na.rm = TRUE),
            mean_moonPhase        = mean(moonPhase, na.rm = TRUE),
            mean_precipitation_mm = mean(precipitation_mm, na.rm = TRUE),
            .groups = "drop")

# ---- Sampling effort and detections ------------------------------------------
# Detections = number of 15-minute bins in which a species was recorded.
transect_mammals <- mam_full %>%
  group_by(Location, Transect) %>%
  summarise(n_cameras      = n_distinct(id),
            n_dates        = n_distinct(Date),
            n_camera_bins  = n(),
            across(all_of(species_columns), sum),
            .groups = "drop")

# ---- Assemble ----------------------------------------------------------------
final_transect_data <- transect_mammals %>%
  left_join(transect_vegetation, by = c("Location", "Transect")) %>%
  left_join(transect_weather,    by = c("Location", "Transect")) %>%
  rowwise() %>%
  mutate(
    total_mammal_activity   = sum(c_across(all_of(diversity_species))),
    mammal_species_richness = sum(c_across(all_of(diversity_species)) > 0),
    mammal_species_shannon  = calculate_shannon(c_across(all_of(diversity_species)))) %>%
  ungroup() %>%
  mutate(
    activity_per_1000_camera_bins = total_mammal_activity / n_camera_bins * 1000,
    woodland = Location,
    siteID   = paste0(substr(Location, 1, 1), sub("T", "", Transect)),
    Transect_n = as.integer(sub("T", "", Transect))) %>%
  arrange(factor(woodland, levels = c("Ancient", "Secondary")), Transect_n) %>%
  dplyr::select(woodland, siteID, Transect, n_cameras, n_dates, n_camera_bins,
                all_of(species_columns), n_vegetation_cameras, mean_FC, mean_CC,
                mean_species_no, mean_vegetation_height, mean_total_tree,
                starts_with("mean_percent_"), mean_total_percent_cover,
                mean_illumination, mean_moonPhase, mean_precipitation_mm,
                total_mammal_activity, mammal_species_richness,
                mammal_species_shannon, activity_per_1000_camera_bins)

stopifnot(nrow(final_transect_data) == 20, all(final_transect_data$n_camera_bins > 0))
write.csv(final_transect_data, file.path(dir_derived, "final_transect_data.csv"), row.names = FALSE)
