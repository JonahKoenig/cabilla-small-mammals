# cabilla-small-mammals

Data and R code for:

> Koenig, J. & Ramsden, R. *Comparing small-mammal communities between ancient and secondary woodland in a recovering Atlantic temperate rainforest in Cornwall.* Manuscript submitted to *Biological Conservation*. [DOI / citation to be added after publication]

The study compares vegetation structure and small-mammal communities (camera trapping, 15-minute detection bins) in one ancient and one long-established secondary woodland at Cabilla Woods, Cornwall, managed by the Thousand Year Trust. There are 10 transects per woodland type (n = 20 transects); all analyses are at the transect level. Fieldwork took place in summer 2026.

**Archive:** [https://doi.org/10.5281/zenodo.24985313]
             (https://doi.org/10.5281/zenodo.24985313)

## Reproducing the analysis

Requirements: R (tested with 4.3.3) and the packages `tidyverse` (dplyr, tidyr, ggplot2, stringr), `MASS`, `cowplot`. The optional package `gt` (plus a working `webshot2`/Chrome install) is only needed to export Tables 1-2 as images; the scripts skip them if `gt` is missing.

```r
# from the repository root (the folder containing this README)
source("Scripts/run_all.R")
```

This rebuilds every derived file, table and figure from `Data/raw/` in about a minute and finishes by checking that every number quoted in the manuscript is reproduced (`Scripts/99_check_manuscript_values.R`). Package versions are written to `Outputs/sessionInfo.txt`.

## Repository layout

```
Data/
  raw/       the five original files (never edited)
  derived/   files created by the scripts
Scripts/
  00_config.R                 paths, options, helper functions
  01_organize_data.R          read and tidy the raw files
  02_organize_mammal_data.R   photographs -> 15-minute detection bins
  03_merge_data.R             add moonlight, rainfall, canopy, vegetation   -> mammal_data_complete.csv
  04_transect_aggregation.R   one row per transect                          -> final_transect_data.csv
  05_vegetation_analyses.R    vegetation models                             -> analysis_data.csv
  06_mammal_analyses.R        diversity / abundance models, understorey models
  07_figures_and_tables.R     manuscript Tables 1-2 and Figures 4-10
  08_supplementary_tables.R   Tables S1-S6, Figure S1 (diagnostics)
  09_sensitivity_checks.R     effect of the two data decisions listed below
  99_check_manuscript_values.R  compares manuscript numbers with the code output
  run_all.R                   runs everything in order
  Archive/                    pre-processing script kept for provenance (not run)
Outputs/
  Tables/   model results, supplementary tables, checks
  Figures/  manuscript and supplementary figures
Data_Dictionary.csv           every column in every data file
```

Run the scripts from the repository root: all paths are relative to it.

## Data processing in brief

1. **Photographs to bins.** Each photograph is assigned to a 15-minute bin (96 per day). A species is recorded as present (1) or absent (0) in a bin, so a "detection" is an occupied bin, not an individual animal. Bins with no photographs are added as zeros, so every camera-day has 96 bins (apart from the unobservable bins described below); **number of bins = sampling effort**.
2. **Covariates.** Daily moonlight and rainfall are joined by date; canopy and vegetation values are joined by camera. Vegetation: richness is the maximum of two quadrats (Q1, Q2); all other variables are their mean.
3. **Transects.** Detections are summed per transect; vegetation, canopy, moonlight and rainfall are averaged (weather over the distinct dates sampled). Mammal Shannon diversity (natural log) is calculated from detections pooled over the transect; vegetation Shannon diversity from the 12 ground-cover categories.
4. **Models.** Vegetation: `lm(response ~ woodland)`. Mammal Shannon diversity: `lm(. ~ woodland + rainfall_z + moonlight_z)`. Species detections (wood mouse, bank vole, common shrew): negative-binomial GLM (`MASS::glm.nb`) with `offset(log(n_camera_bins))` and the same covariates. Understorey models add standardised understorey cover (`ground_cover_z`, so its coefficient is per 1 SD, about 20.8 percentage points). Ancient woodland is the reference level.

## Known data issues and decisions

These are documented here so users of the data can see exactly what the manuscript results include. None of them changes any conclusion; `Outputs/Tables/sensitivity_checks.csv` (script 09) shows the results under each choice.

- **Stray test photographs (A3Cam5, 07/Jan/2023).** Three photographs with the camera clock unset would create one empty 96-bin camera-day, adding effort that never happened to ancient transect T3. They are removed in the final analysis (`EXCLUDE_DATES_OUTSIDE_FIELDWORK <- TRUE` in `Scripts/00_config.R`).
- **Brown rat (RANO).** The 3 RANO detections (all on secondary transect T1) are included in transect activity, richness and Shannon diversity (`INCLUDE_RANO_IN_DIVERSITY`). One raw RANO entry is the letter "v" (A5Cam4, 29/Jun/2026, 21:16:38); it is a 0 and is recoded as such.
- **Black-screen photographs.** 102 blank photographs in 34 bins (A2Cam2, 16-20 Jun; A4Cam4, 26 and 28 Jun) cannot show whether an animal was present. The 30 bins that contain black-screen photographs and no identified species are treated as not observed: removed from both detections and sampling effort (so effort for those cameras is not a whole number of camera-days; see Table S1). The 4 bins that also hold an identified species are kept (`EXCLUDE_BLACK_SCREEN_BINS`).
- **Other unscored photographs.** Photographs with a blank species score (NA) on A1Cam3 (5-6 Jun) and S1Cam4 (4-11 Jun) are treated as no detection.
- **Corrected dates.** Photographs flagged "wrong date" (A7Cam3, 6-9 Jul 2026) carry manually corrected dates.
- **Camera coverage.** Cameras with usable data: 84 of the 100 planned (2-5 per transect; see Table S1). Camera data cover 4 June - 20 July 2026 (moonlight and rainfall tables start 18 May).
- **Tree counts.** One camera (A8Cam4) has `total_tree` = 16 but species counts summing to 15.
- **Coordinates.** `Moonlight.csv` contains one site-level latitude/longitude (used to model moonlight); no individual camera locations are included.

## Licence and permissions

Code: MIT licence (see `LICENSE`). Data: [CC BY 4.0 suggested - confirm before publishing]. Data were collected at Cabilla Woods with the permission of the Thousand Year Trust. [Confirm with co-author, the Trust and the University of Exeter that public release of the data is agreed.]

## Contact

Jonah Koenig (corresponding author), koenig.a.jonah@gmail.com
