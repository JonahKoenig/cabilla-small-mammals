# ==============================================================================
# 00_config.R
# Shared settings and helper functions. Every other script starts with
#   source("Scripts/00_config.R")
# so run all scripts from the repository root (the folder containing README.md).
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
})

# ---- Paths (relative to the repository root) ---------------------------------
dir_raw     <- file.path("Data", "raw")
dir_derived <- Sys.getenv("CABILLA_DERIVED", file.path("Data", "derived"))   # overridable: used by script 09
dir_tables  <- Sys.getenv("CABILLA_TABLES",  file.path("Outputs", "Tables"))
dir_figures <- file.path("Outputs", "Figures")

if (!file.exists(file.path(dir_raw, "Mammal_Data.csv"))) {
  stop("Cannot find Data/raw/Mammal_Data.csv. ",
       "Set the working directory to the repository root before running (getwd() = ",
       getwd(), ").")
}
for (d in c(dir_derived, dir_tables, dir_figures)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

# ---- Analysis options --------------------------------------------------------
# Data-handling decisions. They can be switched here, or overridden by environment
# variables (CABILLA_EXCLUDE_DATES, CABILLA_EXCLUDE_BLACK, CABILLA_INCLUDE_RANO),
# which is how script 09 compares scenarios.
opt <- function(name, default) {
  v <- Sys.getenv(paste0("CABILLA_", name), NA_character_)
  if (is.na(v)) default else as.logical(v)
}

# (1) Camera-days outside the fieldwork window. Camera A3Cam5 contains three test
# photographs stamped 07/Jan/2023 (camera clock not yet set). Left in, the pipeline
# turns that date into a full 96-bin camera-day with no detections, adding 96 bins
# of sampling effort that never happened to ancient transect T3. TRUE removes every
# camera-day outside the window below.
EXCLUDE_DATES_OUTSIDE_FIELDWORK <- opt("EXCLUDE_DATES", TRUE)
FIELDWORK_START <- as.Date("2026-06-04")
FIELDWORK_END   <- as.Date("2026-07-20")

# (2) "Black screen" photographs (A2Cam2 16-20 Jun, A4Cam4 26 and 28 Jun) are blank
# images in which it is impossible to tell whether an animal was present. TRUE
# treats every 15-minute bin that contains a black-screen photograph and no
# identified species as NOT OBSERVED: the bin is removed from the data, so it
# counts neither as a detection nor as sampling effort. Bins that also hold a
# normal photograph with an identified species are kept.
EXCLUDE_BLACK_SCREEN_BINS <- opt("EXCLUDE_BLACK", TRUE)

# (3) Brown rat (RANO). TRUE includes RANO in transect activity, richness and
# Shannon diversity. (An earlier version of the analysis left it out unintentionally:
# 3 detections, all on secondary transect T1.)
INCLUDE_RANO_IN_DIVERSITY <- opt("INCLUDE_RANO", TRUE)

# ---- Study constants ---------------------------------------------------------
# Species codes as used in the camera-trap scoring sheets.
# Confirmed in the analysis scripts: APSY, MYGL, SOAR. The remaining binomials
# are inferred from the codes and should be confirmed (see Data_Dictionary.csv).
species_columns <- c("APSY", "MIAG", "MYGL", "SOAR", "SOMI",
                     "NEFO", "RANO", "MUER", "SCCA")

# Species used for transect-level total activity, richness and Shannon diversity.
diversity_species <- if (INCLUDE_RANO_IN_DIVERSITY) species_columns else setdiff(species_columns, "RANO")

# Understorey / ground-cover categories used for vegetation Shannon diversity.
vegetation_cover_columns <- c(
  "mean_percent_bracken", "mean_percent_thorn", "mean_percent_reed",
  "mean_percent_juncus", "mean_percent_honey_suckle", "mean_percent_moss",
  "mean_percent_grass", "mean_percent_ivy", "mean_percent_wildflower",
  "mean_percent_oak_sapling", "mean_percent_bluebell", "mean_percent_other")

# ---- Helper functions --------------------------------------------------------
# Shannon diversity (natural log) of a vector of non-negative abundances.
calculate_shannon <- function(x) {
  x <- as.numeric(x)
  x <- x[!is.na(x) & x > 0]
  if (length(x) == 0) return(0)
  p <- x / sum(x)
  -sum(p * log(p))
}

# Tidy a fitted lm or glm.nb into one row per coefficient (Wald 95% intervals;
# t-based for lm, normal-based for glm.nb).
model_table <- function(model, response, specification, model_type) {
  cf <- summary(model)$coefficients
  df_resid <- if (inherits(model, "lm") && !inherits(model, "glm")) model$df.residual else Inf
  crit <- qt(0.975, df_resid)
  tibble(
    response      = response,
    specification = specification,
    model_type    = model_type,
    term          = rownames(cf),
    estimate      = cf[, 1],
    std_error     = cf[, 2],
    statistic     = cf[, 3],
    p_value       = cf[, 4],
    ci_low        = cf[, 1] - crit * cf[, 2],
    ci_high       = cf[, 1] + crit * cf[, 2],
    n             = nobs(model),
    theta         = if (inherits(model, "negbin")) model$theta else NA_real_
  )
}
