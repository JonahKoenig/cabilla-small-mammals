# ==============================================================================
# 03_merge_data.R
# Attach moonlight, rainfall, canopy and vegetation data to every camera-bin.
# Needs   : mam_bin_complete, moon, rain, canopy, veg_clean (scripts 01-02)
# Writes  : Data/derived/mammal_data_complete.csv  (one row per camera x date x bin)
# ==============================================================================
# canopy and veg_clean must have exactly one row per camera, otherwise the joins
# below would silently duplicate bins.
stopifnot(
  "duplicate camera ids in canopy"     = !anyDuplicated(canopy$id),
  "duplicate camera ids in vegetation" = !anyDuplicated(veg_clean$id))

mam_full <- mam_bin_complete %>%
  left_join(moon,      join_by(Date == Date)) %>%
  left_join(rain,      join_by(Date == Date)) %>%
  left_join(canopy,    join_by(id == id)) %>%
  left_join(veg_clean, join_by(id == id))

stopifnot("a camera has no canopy or vegetation data" = !anyNA(mam_full$CC) && !anyNA(mam_full$total_percent_cover))
if (anyNA(mam_full$illumination)) {
  message("Note: ", sum(is.na(mam_full$illumination)),
          " bins have no moonlight/rain value (camera-date(s) outside the fieldwork window): ",
          paste(unique(mam_full$id[is.na(mam_full$illumination)]),
                unique(mam_full$Date[is.na(mam_full$illumination)]), collapse = "; "))
}

write.csv(mam_full, file.path(dir_derived, "mammal_data_complete.csv"), row.names = FALSE)
