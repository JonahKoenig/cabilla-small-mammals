# ==============================================================================
# 05_vegetation_analyses.R
# Vegetation structure and diversity: ancient vs secondary woodland.
# Reads   : Data/derived/final_transect_data.csv
# Writes  : Data/derived/analysis_data.csv
#           Outputs/Tables/model_results_vegetation.csv
# Models  : lm(response ~ woodland), ancient woodland = reference level.
#           (This is the specification reported in the manuscript, Table 1.
#           A sensitivity version that adds rainfall and moonlight is also
#           saved, for the supplement.)
# ==============================================================================
source("Scripts/00_config.R")

final_transect_data <- read.csv(file.path(dir_derived, "final_transect_data.csv")) %>%
  mutate(woodland = factor(woodland, levels = c("Ancient", "Secondary")))

# ---- Derived variables --------------------------------------------------------
analysis_data <- final_transect_data %>%
  rowwise() %>%
  mutate(vegetation_shannon = calculate_shannon(c_across(all_of(vegetation_cover_columns)))) %>%
  ungroup() %>%
  mutate(
    ground_cover_percent = mean_total_percent_cover,       # "understorey cover" (%)
    tree_density         = mean_total_tree,                # mean trees per survey area
    canopy_cover_percent = mean_CC * 100,                  # proportion -> percent
    rainfall_z           = as.numeric(scale(mean_precipitation_mm)),
    moonlight_z          = as.numeric(scale(mean_illumination)))

stopifnot(all(analysis_data$n_camera_bins > 0))
write.csv(analysis_data, file.path(dir_derived, "analysis_data.csv"), row.names = FALSE)

# ---- Models -------------------------------------------------------------------
veg_responses <- c("Vegetation Shannon diversity" = "vegetation_shannon",
                   "Understorey cover (%)"        = "ground_cover_percent",
                   "Tree density"                 = "tree_density",
                   "Canopy cover (%)"             = "canopy_cover_percent")

results <- map_dfr(names(veg_responses), function(label) {
  y <- veg_responses[[label]]
  m_main <- lm(reformulate("woodland", y), data = analysis_data)
  m_cov  <- lm(reformulate(c("woodland", "rainfall_z", "moonlight_z"), y), data = analysis_data)
  bind_rows(
    model_table(m_main, label, "woodland only (manuscript)", "Linear model"),
    model_table(m_cov,  label, "woodland + rainfall + moonlight (sensitivity)", "Linear model"))
})

write.csv(results, file.path(dir_tables, "model_results_vegetation.csv"), row.names = FALSE)

# Print the woodland-type effect for the manuscript specification
results %>%
  filter(term == "woodlandSecondary", startsWith(specification, "woodland only")) %>%
  dplyr::select(response, estimate, std_error, p_value) %>%
  print()

# Group means and SDs (as reported in the Results)
analysis_data %>%
  group_by(woodland) %>%
  summarise(across(c(vegetation_shannon, ground_cover_percent, tree_density,
                     canopy_cover_percent, mammal_species_shannon),
                   list(mean = mean, sd = sd))) %>%
  pivot_longer(-woodland, names_to = c("variable", ".value"), names_pattern = "(.*)_(mean|sd)") %>%
  write.csv(file.path(dir_tables, "group_means_sd.csv"), row.names = FALSE)
