# ==============================================================================
# 01_organize_data.R
# Read the five raw files and tidy each one.
# Inputs : Data/raw/{Mammal_Data,Canopy,Moonlight,Precipitation,Vegetation}.csv
# Objects: mam, canopy, moon, rain, veg_clean  (used by scripts 02 and 03)
# ==============================================================================
source("Scripts/00_config.R")

mam    <- read.csv(file.path(dir_raw, "Mammal_Data.csv"))
canopy <- read.csv(file.path(dir_raw, "Canopy.csv"))
moon   <- read.csv(file.path(dir_raw, "Moonlight.csv"))
rain   <- read.csv(file.path(dir_raw, "Precipitation.csv"))
veg    <- read.csv(file.path(dir_raw, "Vegetation.csv"))

# ---- Mammal photo records ----------------------------------------------------
# One row per photograph. Pasture cameras were not part of this study.
# "Comments" is dropped after the black-screen bins have been recorded (above).
# Photographs flagged "wrong date" (A7Cam3) already carry corrected dates in the
# Date column and are used as normal.
mam <- mam %>% filter(Location != "Pasture")

# Record which camera-date-bins contain "black screen" photographs (used in script 02)
black_screen_bins <- mam %>%
  filter(Comments == "black screen") %>%
  distinct(Location, Transect, id, Date, Bin) %>%
  mutate(black_screen = TRUE)

mam <- mam %>%
  dplyr::select(-any_of(c("FilePath", "FileName", "Comments", "X", "X.1"))) %>%
  # One RANO entry in the raw sheet is the letter "v" (A5Cam4, 29/Jun/2026,
  # 21:16:38). It is recoded to 0 here, as in the original analysis.
  mutate(RANO = if_else(RANO == "v", "0", as.character(RANO)))

stopifnot(setequal(unique(mam$Location), c("Ancient", "Secondary")))

# ---- Canopy photographs (one row per camera) -------------------------------
canopy <- canopy %>% filter(Location != "")
stopifnot(setequal(unique(canopy$Location), c("Ancient", "Secondary")))
canopy <- canopy %>%
  dplyr::select(id = Photo, FC, CC)   # FC = foliage cover, CC = crown cover (proportions)

# ---- Moonlight (one row per date) -----------------------------------------
moon <- moon %>% dplyr::select(Date, illumination, moonPhase)

# ---- Vegetation (two quadrats per camera) ---------------------------------
# Species richness: maximum of Q1 and Q2. Everything else: mean of Q1 and Q2.
veg_clean <- veg %>%
  filter(quadrat %in% c("Q1", "Q2")) %>%
  group_by(site, transect, id) %>%
  summarise(
    species_no = max(species_no, na.rm = TRUE),
    across(c(total_tree, vegetation_height, percent_bracken, percent_thorn,
             percent_reed, percent_juncus, percent_honey_suckle, percent_moss,
             percent_grass, percent_ivy, percent_wildflower, percent_oak_sapling,
             percent_bluebell, percent_other, total_percent_cover),
           ~ mean(.x, na.rm = TRUE)),
    .groups = "drop") %>%
  mutate(transect = factor(transect, levels = paste0("T", 1:10))) %>%
  arrange(transect, site)

# ---- Rainfall (one row per date) -------------------------------------------
# The first column header in the raw file is damaged (it contains line breaks),
# so the column is renamed by position.
rain <- rain %>% rename(Date = 1)
