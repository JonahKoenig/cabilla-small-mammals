# ==============================================================================
# 09_sensitivity_checks.R
# Re-runs the pipeline (scripts 01-04 and 06) under different data-handling
# choices and compares the woodland-type effect in the mammal models (spec A).
# Each scenario runs in a separate R process with its own temporary output
# folders, so nothing in Data/derived or Outputs/Tables is overwritten.
# Writes Outputs/Tables/sensitivity_checks.csv
# ==============================================================================
source("Scripts/00_config.R")

scenarios <- tribble(
  ~scenario,                                              ~EXCLUDE_DATES, ~EXCLUDE_BLACK, ~INCLUDE_RANO,
  "1. First analysis (RANO left out, nothing removed)",   "FALSE",        "FALSE",        "FALSE",
  "2. + include RANO in diversity",                       "FALSE",        "FALSE",        "TRUE",
  "3. + remove unobservable black-screen bins",           "FALSE",        "TRUE",         "TRUE",
  "4. + remove stray 2023 camera-day (FINAL)",            "TRUE",         "TRUE",         "TRUE")

rscript <- file.path(R.home("bin"), "Rscript")
run_scenario <- function(i) {
  tmp <- file.path(tempdir(), paste0("scenario", i)); dir.create(tmp, showWarnings = FALSE)
  der <- file.path(tmp, "derived"); tab <- file.path(tmp, "tables"); dir.create(der); dir.create(tab)
  Sys.setenv(CABILLA_DERIVED = der, CABILLA_TABLES = tab,
             CABILLA_EXCLUDE_DATES = scenarios$EXCLUDE_DATES[i],
             CABILLA_EXCLUDE_BLACK = scenarios$EXCLUDE_BLACK[i],
             CABILLA_INCLUDE_RANO  = scenarios$INCLUDE_RANO[i])
  code <- 'for (s in c("01_organize_data","02_organize_mammal_data","03_merge_data","04_transect_aggregation","05_vegetation_analyses","06_mammal_analyses")) source(file.path("Scripts", paste0(s, ".R")))'
  status <- system2(rscript, c("-e", shQuote(code)), stdout = FALSE, stderr = FALSE)
  if (status != 0) stop("Scenario ", i, " failed")
  read.csv(file.path(tab, "model_results_mammals.csv")) %>%
    filter(term == "woodlandSecondary") %>%
    mutate(scenario = scenarios$scenario[i]) %>%
    dplyr::select(scenario, specification, response, estimate, p_value)
}
res <- map_dfr(seq_len(nrow(scenarios)), run_scenario)
Sys.unsetenv(c("CABILLA_DERIVED", "CABILLA_TABLES", "CABILLA_EXCLUDE_DATES",
               "CABILLA_EXCLUDE_BLACK", "CABILLA_INCLUDE_RANO"))

write.csv(res, file.path(dir_tables, "sensitivity_checks.csv"), row.names = FALSE)
res %>% filter(startsWith(specification, "A:")) %>%
  mutate(estimate = round(estimate, 3), p_value = round(p_value, 4)) %>%
  dplyr::select(-specification) %>% as.data.frame() %>% print()
