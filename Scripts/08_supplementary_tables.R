# ==============================================================================
# 08_supplementary_tables.R
# Supplementary Tables S1-S6 and Figure S1 (model diagnostics), written to
# Outputs/Tables and Outputs/Figures. Run after scripts 01-06.
# ==============================================================================
source("Scripts/00_config.R")
suppressPackageStartupMessages(library(MASS))

bins     <- read.csv(file.path(dir_derived, "mammal_data_complete.csv"))
transect <- read.csv(file.path(dir_derived, "final_transect_data.csv"))
analysis <- read.csv(file.path(dir_derived, "analysis_data.csv")) %>%
  mutate(woodland = factor(woodland, levels = c("Ancient", "Secondary")),
         ground_cover_z = as.numeric(scale(ground_cover_percent)))
veg_raw  <- read.csv(file.path(dir_raw, "Vegetation.csv"))

fmt_p <- function(p) ifelse(p < 0.001, "<0.001", sprintf("%.3f", p))
out_table <- function(df, name) write.csv(df, file.path(dir_tables, name), row.names = FALSE)

# ---- Table S1: sampling effort ------------------------------------------------
bins$date_parsed <- as.Date(bins$Date, format = "%d/%b/%Y")
bins$in_window <- bins$date_parsed >= FIELDWORK_START & bins$date_parsed <= FIELDWORK_END

s1_cam <- bins %>%
  group_by(woodland = Location, Transect, camera = id) %>%
  summarise(camera_days = n_distinct(Date),
            camera_bins = n(),
            bins_excluded_unobservable = n_distinct(Date) * 96 - n(),   # black-screen bins removed
            first_date  = format(min(date_parsed[in_window]), "%d %b %Y"),
            last_date   = format(max(date_parsed[in_window]), "%d %b %Y"),
            dates_outside_fieldwork = n_distinct(Date[!in_window]),
            .groups = "drop") %>%
  mutate(Transect_n = as.integer(sub("T", "", Transect))) %>%
  arrange(factor(woodland, levels = c("Ancient", "Secondary")), Transect_n, camera) %>%
  dplyr::select(-Transect_n)
out_table(s1_cam, "Table_S1b_sampling_effort_by_camera.csv")

s1 <- transect %>%
  dplyr::select(woodland, siteID, Transect, n_cameras, n_dates, n_camera_bins) %>%
  mutate(camera_day_equivalents = round(n_camera_bins / 96, 2)) %>%
  left_join(bins %>% group_by(woodland = Location, Transect) %>%
              summarise(first_date = format(min(date_parsed[in_window]), "%d %b %Y"),
                        last_date  = format(max(date_parsed[in_window]), "%d %b %Y"),
                        bins_outside_fieldwork = sum(!in_window), .groups = "drop"),
            by = c("woodland", "Transect"))
out_table(s1, "Table_S1_sampling_effort_by_transect.csv")

# ---- Table S2: detections by species and transect -----------------------------
species_key <- tribble(
  ~code,  ~species,                ~common_name,         ~meaning_confirmed_in_scripts,
  "APSY", "Apodemus sylvaticus",   "Wood mouse",         TRUE,
  "MIAG", "Microtus agrestis",     "Field vole",         FALSE,
  "MYGL", "Myodes glareolus",      "Bank vole",          TRUE,
  "SOAR", "Sorex araneus",         "Common shrew",       TRUE,
  "SOMI", "Sorex minutus",         "Pygmy shrew",        FALSE,
  "NEFO", "Neomys fodiens",        "Water shrew",        FALSE,
  "RANO", "Rattus norvegicus",     "Brown rat",          FALSE,
  "MUER", "Mustela erminea",       "Stoat",              FALSE,
  "SCCA", "Sciurus carolinensis",  "Grey squirrel",      FALSE)
# FALSE = inferred from the four-letter code; please confirm before submission.
out_table(species_key, "Table_S2_species_key.csv")

s2 <- transect %>%
  dplyr::select(woodland, siteID, Transect, n_camera_bins, all_of(species_columns), total_mammal_activity)
totals <- s2 %>%
  group_by(woodland) %>%
  summarise(siteID = "All transects", Transect = "", across(c(n_camera_bins, all_of(species_columns), total_mammal_activity), sum),
            .groups = "drop")
grand <- s2 %>% summarise(woodland = "Both", siteID = "All transects", Transect = "",
                          across(c(n_camera_bins, all_of(species_columns), total_mammal_activity), sum))
out_table(bind_rows(s2, totals, grand), "Table_S2_detections_by_species_and_transect.csv")

# ---- Table S3: vegetation composition ------------------------------------------
# Restricted to the cameras that contributed to the mammal analysis.
analysis_cameras <- unique(bins$id)
veg_cam <- veg_raw %>%
  filter(quadrat == "Q1", id %in% analysis_cameras) %>%     # tree counts are repeated in Q1 and Q2
  rename(hazel = hazle)
tree_cols <- c("oak", "ash", "sycamore", "hazel", "beech", "alder", "rowan", "holly",
               "willow", "elder", "hawthorn")
s3a <- veg_cam %>%
  pivot_longer(all_of(tree_cols), names_to = "tree_species", values_to = "stems") %>%
  group_by(tree_species, woodland = site) %>%
  summarise(total_stems = sum(stems, na.rm = TRUE),
            cameras_present = sum(stems > 0, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = woodland, values_from = c(total_stems, cameras_present), values_fill = 0) %>%
  arrange(desc(total_stems_Ancient + total_stems_Secondary))
out_table(s3a, "Table_S3a_tree_species_counts.csv")

ground_cols <- sub("mean_", "", vegetation_cover_columns)
s3b <- analysis %>%
  dplyr::select(woodland, all_of(vegetation_cover_columns)) %>%
  pivot_longer(-woodland, names_to = "category", values_to = "pct") %>%
  mutate(category = sub("mean_percent_", "", category)) %>%
  group_by(category, woodland) %>%
  summarise(mean_pct = round(mean(pct), 2), sd_pct = round(sd(pct), 2), .groups = "drop") %>%
  pivot_wider(names_from = woodland, values_from = c(mean_pct, sd_pct))
out_table(s3b, "Table_S3b_ground_cover_categories.csv")

# ---- Tables S4-S6: full model output ----------------------------------------------
fmt_models <- function(df) {
  df %>% mutate(across(c(estimate, std_error, statistic, ci_low, ci_high), ~ round(.x, 4)),
                p_value = fmt_p(p_value), theta = round(theta, 3))
}
out_table(fmt_models(read.csv(file.path(dir_tables, "model_results_vegetation.csv"))),
          "Table_S4_vegetation_models.csv")
mam_res <- read.csv(file.path(dir_tables, "model_results_mammals.csv"))
out_table(fmt_models(filter(mam_res, startsWith(specification, "A:"))), "Table_S5_mammal_models.csv")
out_table(fmt_models(filter(mam_res, startsWith(specification, "B:") | startsWith(specification, "C:"))), "Table_S6_understorey_models.csv")

# ---- Figure S1: model diagnostics ------------------------------------------------------
lm_list <- list(
  "Vegetation Shannon diversity" = lm(vegetation_shannon ~ woodland, analysis),
  "Understorey cover"            = lm(ground_cover_percent ~ woodland, analysis),
  "Tree density"                 = lm(tree_density ~ woodland, analysis),
  "Canopy cover"                 = lm(canopy_cover_percent ~ woodland, analysis),
  "Mammal Shannon diversity"     = lm(mammal_species_shannon ~ woodland + rainfall_z + moonlight_z, analysis))
png(file.path(dir_figures, "FIGURE S1a - linear model diagnostics.png"), width = 2400, height = 3600, res = 300)
par(mfrow = c(5, 2), mar = c(4, 4, 3, 1))
for (nm in names(lm_list)) {
  m <- lm_list[[nm]]
  plot(fitted(m), resid(m), main = paste(nm, "- residuals vs fitted"), xlab = "Fitted", ylab = "Residual", pch = 16); abline(h = 0, lty = 2)
  qqnorm(resid(m), main = paste(nm, "- normal Q-Q"), pch = 16); qqline(resid(m))
}
dev.off()

nb_list <- list(
  "Wood mouse"   = glm.nb(APSY ~ woodland + rainfall_z + moonlight_z + offset(log(n_camera_bins)), analysis),
  "Bank vole"    = glm.nb(MYGL ~ woodland + rainfall_z + moonlight_z + offset(log(n_camera_bins)), analysis),
  "Common shrew" = glm.nb(SOAR ~ woodland + rainfall_z + moonlight_z + offset(log(n_camera_bins)), analysis))
png(file.path(dir_figures, "FIGURE S1b - negative-binomial model diagnostics.png"), width = 2400, height = 2160, res = 300)
par(mfrow = c(3, 2), mar = c(4, 4, 3, 1))
for (nm in names(nb_list)) {
  m <- nb_list[[nm]]
  plot(log(fitted(m)), resid(m, type = "pearson"), main = paste(nm, "- Pearson residuals vs fitted"),
       xlab = "log(fitted detections)", ylab = "Pearson residual", pch = 16); abline(h = 0, lty = 2)
  qqnorm(resid(m, type = "deviance"), main = paste(nm, "- deviance residuals Q-Q"), pch = 16); qqline(resid(m, type = "deviance"))
}
dev.off()
message("Supplementary tables and diagnostics written to Outputs/.")
