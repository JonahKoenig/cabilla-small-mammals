# ==============================================================================
# run_all.R  -  rebuild everything from the raw data
# Usage: set the working directory to the repository root, then
#   source("Scripts/run_all.R")
# Runs in about a minute. Each script reads its inputs from Data/ so scripts
# 05-09 can also be run on their own once 01-04 have been run.
# ==============================================================================
steps <- c("01_organize_data", "02_organize_mammal_data", "03_merge_data",
           "04_transect_aggregation", "05_vegetation_analyses", "06_mammal_analyses",
           "07_figures_and_tables", "08_supplementary_tables", "09_sensitivity_checks",
           "99_check_manuscript_values")
# 01-03 share objects in the global environment, so they are sourced into it.
for (s in steps) {
  message("\n=== ", s, " ===")
  source(file.path("Scripts", paste0(s, ".R")), echo = FALSE)
}
writeLines(capture.output(sessionInfo()), file.path("Outputs", "sessionInfo.txt"))
