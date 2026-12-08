# ==============================================================================
# 06_mammal_analyses.R
# Small-mammal diversity and relative abundance; relationship with understorey.
# Reads   : Data/derived/analysis_data.csv
# Writes  : Outputs/Tables/model_results_mammals.csv
# Models  : * Shannon diversity: lm
#           * Species detections (wood mouse APSY, bank vole MYGL, common shrew
#             SOAR): negative-binomial GLM with log(sampling effort) offset.
#           Spec A (Table 2): woodland + rainfall_z + moonlight_z
#           Spec B (Fig. 10, section 4.3): spec A + understorey cover, where
#           understorey cover is standardised (ground_cover_z, 1 SD = about
#           20.8 percentage points), so its coefficient is per 1 SD.
#           Spec C (Figure 10 lines): spec B plus a woodland x understorey
#           interaction, used for the fitted lines and the interaction tests.
# ==============================================================================
source("Scripts/00_config.R")
suppressPackageStartupMessages(library(MASS))

analysis_data <- read.csv(file.path(dir_derived, "analysis_data.csv")) %>%
  mutate(woodland = factor(woodland, levels = c("Ancient", "Secondary")),
         ground_cover_z = as.numeric(scale(ground_cover_percent)))

species_models <- c("Wood mouse (APSY)"    = "APSY",
                    "Bank vole (MYGL)"      = "MYGL",
                    "Common shrew (SOAR)"   = "SOAR")

fit_set <- function(rhs, spec_label, rhs_text = paste(rhs, collapse = " + ")) {
  div <- lm(as.formula(paste("mammal_species_shannon ~", rhs_text)), data = analysis_data)
  out <- list(model_table(div, "Mammal Shannon diversity", spec_label, "Linear model"))
  for (nm in names(species_models)) {
    f <- as.formula(paste0(species_models[[nm]], " ~ ", rhs_text,
                           " + offset(log(n_camera_bins))"))
    m <- glm.nb(f, data = analysis_data)
    out[[nm]] <- model_table(m, paste(nm, "relative abundance"), spec_label, "Negative-binomial GLM")
  }
  bind_rows(out)
}

results <- bind_rows(
  fit_set(c("woodland", "rainfall_z", "moonlight_z"),
          "A: woodland + rainfall + moonlight (Table 2)"),
  fit_set(c("woodland", "ground_cover_z", "rainfall_z", "moonlight_z"),
          "B: A + understorey cover (Figure 10)"),
  fit_set(c("woodland", "ground_cover_z", "rainfall_z", "moonlight_z"),
          "C: B + woodland x understorey interaction (Figure 10 lines)",
          rhs_text = "woodland * ground_cover_z + rainfall_z + moonlight_z"))

write.csv(results, file.path(dir_tables, "model_results_mammals.csv"), row.names = FALSE)

results %>%
  filter(!term %in% c("(Intercept)", "rainfall_z", "moonlight_z"), !startsWith(specification, "C:") | grepl(":", term)) %>%
  dplyr::select(specification, response, term, estimate, std_error, p_value) %>%
  mutate(across(where(is.numeric), ~ signif(.x, 4))) %>%
  as.data.frame() %>% print()
