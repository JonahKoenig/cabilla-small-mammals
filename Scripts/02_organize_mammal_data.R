# ==============================================================================
# 02_organize_mammal_data.R
# Convert photograph-level records into 15-minute bins and fill in empty bins.
# Needs   : mam (from script 01)
# Creates : mam_bin_complete  = one row per camera x date x 15-minute bin (96 per
#           camera-day); species columns are 1 if the species was recorded in
#           that bin, otherwise 0. Camera-day x 96 bins is the unit of sampling
#           effort used throughout (minus any bins removed by the options in 00_config.R).
# ==============================================================================
mam_bin <- mam %>%
  filter(!is.na(Date), Date != "", !is.na(Bin)) %>%       # drops 1 photo with no date/bin
  mutate(across(all_of(species_columns), ~ replace_na(as.numeric(.x), 0))) %>%  # unscored (NA) = 0
  group_by(Location, Transect, id, Date, Bin) %>%
  summarise(
    bin_start    = first(bin_start),
    bin_end      = first(bin_end),
    photos_in_bin = n(),
    across(all_of(species_columns), ~ as.integer(any(.x > 0))),   # presence/absence per bin
    .groups = "drop") %>%
  arrange(Location, Transect, id, Date, Bin)

mam_bin_complete <- mam_bin %>%
  group_by(Location, Transect, id, Date) %>%
  complete(Bin = 1:96) %>%                       # add the bins with no photographs
  mutate(
    photos_in_bin = replace_na(photos_in_bin, 0L),
    across(all_of(species_columns), ~ replace_na(.x, 0L)),
    bin_start = sprintf("%02d:%02d:00", ((Bin - 1) * 15) %/% 60, ((Bin - 1) * 15) %% 60),
    bin_end   = sprintf("%02d:%02d:59", ((Bin * 15 - 1) %/% 60), ((Bin * 15 - 1) %% 60))) %>%
  ungroup() %>%
  arrange(Location, Transect, id, Date, Bin)

# Sanity checks (stop the pipeline if any fails)
stopifnot(
  "duplicate camera-date-bins"      = nrow(count(mam_bin_complete, Location, Transect, id, Date, Bin) %>% filter(n > 1)) == 0,
  "camera-dates without 96 bins"    = nrow(mam_bin_complete %>% group_by(Location, Transect, id, Date) %>%
                                             summarise(n_bins = n_distinct(Bin), .groups = "drop") %>%
                                             filter(n_bins != 96)) == 0,
  "non-binary species values"       = all(unlist(mam_bin_complete[species_columns]) %in% c(0, 1))
)

# Optional: remove bins that cannot be observed because of black-screen photographs
# (see 00_config.R). Done after the checks above, so those bins are removed from
# both the detections and the sampling effort.
if (EXCLUDE_BLACK_SCREEN_BINS) {
  mam_bin_complete <- mam_bin_complete %>%
    left_join(black_screen_bins, by = c("Location", "Transect", "id", "Date", "Bin")) %>%
    mutate(black_screen = replace_na(black_screen, FALSE),
           any_species  = rowSums(across(all_of(species_columns))) > 0)
  message("Removing ", sum(mam_bin_complete$black_screen & !mam_bin_complete$any_species),
          " bins that contain black-screen photographs and no identified species")
  mam_bin_complete <- mam_bin_complete %>%
    filter(!(black_screen & !any_species)) %>%
    dplyr::select(-black_screen, -any_species)
}

# Optional: drop camera-days outside the fieldwork window (see 00_config.R)
if (EXCLUDE_DATES_OUTSIDE_FIELDWORK) {
  d <- as.Date(mam_bin_complete$Date, format = "%d/%b/%Y")
  message("Removing ", sum(d < FIELDWORK_START | d > FIELDWORK_END), " bins outside the fieldwork window")
  mam_bin_complete <- mam_bin_complete[d >= FIELDWORK_START & d <= FIELDWORK_END, ]
}
