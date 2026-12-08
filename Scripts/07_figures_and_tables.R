# ==============================================================================
# 07_figures_and_tables.R
# Manuscript Tables 1-2 and Figures 4-10.
# Reads   : Data/derived/analysis_data.csv
#           Outputs/Tables/model_results_vegetation.csv   (script 05)
#           Outputs/Tables/model_results_mammals.csv      (script 06)
# Writes  : Outputs/Figures/FIGURE 4-10.png, Outputs/Figures/TABLE 1-2.png
#
# Changes from the original Graphs script: file paths are relative; the numbers
# in Tables 1-2 are now read from the model output instead of being typed in;
# the tables are skipped (with a message) if the 'gt' package is not installed.
# Figure captions still contain typed-in numbers (kept in step with script 99).
# ==============================================================================
source("Scripts/00_config.R")
library(stringr)
has_gt <- requireNamespace("gt", quietly = TRUE)   # install.packages("gt") if FALSE
if (has_gt) library(gt) else message("Package 'gt' not installed: TABLE 1 and TABLE 2 will be skipped.")

graph_folder <- dir_figures
analysis_data <- read.csv(file.path(dir_derived, "analysis_data.csv"))

# Statistical results tables ----

# Formatting functions ----
format_estimate <- function(x) {
  sprintf("%.3f", x) }
format_p <- function(x) {
  ifelse(
    x < 0.001,
    "<0.001",
    sprintf("%.3f", x) ) }

if (has_gt) {
# TABLE 1: Vegetation analyses ----
veg_models <- read.csv(file.path(dir_tables, "model_results_vegetation.csv"))
vegetation_results <- veg_models %>%
  filter(term == "woodlandSecondary", startsWith(specification, "woodland only")) %>%
  transmute(Response = response, Predictor = "Woodland type", Model = model_type,
            Estimate = estimate, p_value = p_value)

vegetation_results_formatted <- vegetation_results %>%
  mutate(
    Estimate_display = format_estimate(Estimate),
    p_display = format_p(p_value) )

vegetation_results_table <- vegetation_results_formatted %>%
  dplyr::select(
    Response, Predictor, Model, Estimate_display, p_display, p_value ) %>%
  gt() %>%
  cols_label(
    Response = "Response variable",
    Predictor = "Predictor",
    Model = "Statistical model",
    Estimate_display = "Estimate",
    p_display = md("*p*-value") ) %>%
  cols_hide(
    columns = p_value ) %>%
  cols_align(
    align = "left", columns = c(Response, Predictor, Model) ) %>%
  cols_align(
    align = "right",
  columns = c(Estimate_display, p_display) ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_body(
      columns = p_display,
      rows = p_value < 0.05 )  ) %>%
  tab_source_note(
    source_note = md(
      "TABLE 1: Estimates are regression coefficients from linear models comparing secondary woodland with ancient woodland as the reference category. Bold *p*-values indicate *p* < 0.05."  ) ) %>%
  tab_options(
    table.font.size = px(15),
    column_labels.font.size = px(16),
    column_labels.font.weight = "bold",
    data_row.padding = px(7),
    table.width = pct(100),
    source_notes.font.size = px(16))
vegetation_results_table

gt::gtsave(
  vegetation_results_table,
  file.path(dir_figures, "TABLE 1.png"))

# TABLE 2: Mammal analyses ----
mammal_models <- read.csv(file.path(dir_tables, "model_results_mammals.csv"))
mammal_results <- mammal_models %>%
  filter(startsWith(specification, "A:"), term != "(Intercept)") %>%
  mutate(
    Response = case_when(
      response == "Mammal Shannon diversity"           ~ "Mammal Shannon diversity",
      startsWith(response, "Wood mouse")               ~ "Wood mouse relative abundance",
      startsWith(response, "Bank vole")                ~ "Bank vole relative abundance",
      startsWith(response, "Common shrew")             ~ "Common shrew relative abundance"),
    Predictor = recode(term, woodlandSecondary = "Woodland type",
                       rainfall_z = "Mean precipitation",
                       moonlight_z = "Moonlight illumination"),
    Response = factor(Response, levels = unique(Response)),
    Predictor = factor(Predictor, levels = c("Woodland type", "Mean precipitation", "Moonlight illumination"))) %>%
  arrange(Response, Predictor) %>%
  transmute(Response = as.character(Response), Predictor = as.character(Predictor),
            Model = model_type, Estimate = estimate, p_value = p_value)

mammal_results_formatted <- mammal_results %>%
  mutate(
    Estimate_display = format_estimate(Estimate),
    p_display = format_p(p_value) )

mammal_results_table <- mammal_results_formatted %>%
  dplyr::select(
    Response,
    Predictor,
    Model,
    Estimate_display,
    p_display,
    p_value
  ) %>%
  gt() %>%
  cols_label(
    Response = "Response variable",
    Predictor = "Predictor",
    Model = "Statistical model",
    Estimate_display = "Estimate",
    p_display = md("*p*-value") ) %>%
  cols_hide(
    columns = p_value) %>%
  cols_align(
    align = "left",
    columns = c(Response, Predictor, Model) ) %>%
  cols_align(
    align = "right",
    columns = c(Estimate_display, p_display) ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_body(
      columns = p_display,
      rows = p_value < 0.05  ) ) %>%
  tab_source_note(
    source_note = md(
      "TABLE 2: Estimates for mammal Shannon diversity are regression coefficients from a linear model. Species relative-abundance estimates are coefficients on the log scale from negative-binomial generalised linear models. Rainfall and moonlight illumination were standardised before analysis, and camera-trap sampling effort was included as an offset in species models. Ancient woodland was the reference category. Bold *p*-values indicate *p* < 0.05." )) %>%
  tab_options(
    table.font.size = px(15),
    heading.title.font.size = px(18),
    column_labels.font.size = px(15),
    column_labels.font.weight = "bold",
    data_row.padding = px(7),
    table.width = pct(100),
    source_notes.font.size = px(16) )

mammal_results_table

gt::gtsave(
  mammal_results_table,
  file.path(dir_figures, "TABLE 2.png"))

}  # end if (has_gt)

# Shared graph formatting ----
    figure_theme <- theme_classic(base_size = 14) +
      theme( plot.title = element_text(
          size = 18,
          hjust = 0.5,
          margin = margin(b = 10) ),
        axis.title = element_text(size = 15),
        axis.text = element_text(size = 13),
        axis.line = element_line(linewidth = 0.7),
        axis.ticks = element_line(linewidth = 0.7),
        plot.caption.position = "plot",
        plot.caption = element_text(
          size = 15,
          hjust = 0,
          lineheight = 1.15,
          margin = margin(t = 15) ),
        plot.margin = margin(
          t = 10,
          r = 12,
          b = 10,
          l = 12 )  )
    
    
# Vegetation figures ----
    ## Figure 4: Vegetation Shannon diversity ----
    figure4_caption <- stringr::str_wrap(
      "FIGURE 4: Vegetation Shannon diversity did not differ significantly between ancient and secondary woodland. Vegetation Shannon diversity measurements were aggregated at the transect level. Boxplots show the median, interquartile range, 1.5 × interquartile-range whiskers and outlying values across 10 transects per woodland type (n = 10; N = 20). Differences between woodland types were tested using a linear model. Vegetation Shannon diversity was estimated to be slightly higher in secondary woodland, but this difference was not statistically significant (β = 0.199, p = 0.242)."
      ,width = 90 )
    figure4 <- ggplot(
      analysis_data,
      aes(  x = woodland, y = vegetation_shannon )) +
      geom_boxplot(
        width = 0.60,
        fill = "white",
        linewidth = 0.7,
        outlier.size = 2.4 ) +
      scale_x_discrete(
        limits = c("Ancient", "Secondary") ) +
      labs(
        x = "Woodland Type",
        y = "Shannon Diversity",
        caption = figure4_caption  ) +
      figure_theme
    figure4
    
    ## Figure 5: Understorey cover ----
    figure5_caption <- stringr::str_wrap(
      "FIGURE 5: Understorey cover was significantly lower in secondary woodland than in ancient woodland. Percentage understorey cover measurements were averaged across cameras within each transect. Boxplots show the median, interquartile range and 1.5 × interquartile-range whiskers across 10 transects per woodland type (n = 10; N = 20). Differences between woodland types were tested using a linear model. Secondary woodland had an estimated 20.6 percentage points less understorey cover than ancient woodland (β = −20.603, p = 0.022).",
      width = 90)
    
    figure5 <- ggplot(
      analysis_data,
      aes(
        x = woodland,
        y = ground_cover_percent) ) +
      geom_boxplot(
        width = 0.60,
        fill = "white",
        linewidth = 0.7,
        outlier.size = 2.4 ) +
      scale_x_discrete(
        limits = c("Ancient", "Secondary") ) +
      labs(
        x = "Woodland",
        y = "% Understory Cover",
        caption = figure5_caption ) +
      figure_theme
    
    figure5
    
    ## Figure 6: Tree density ----
    figure6_caption <- stringr::str_wrap(
      "FIGURE 6: Tree density did not differ significantly between ancient and secondary woodland. Tree-density measurements were averaged across cameras within each transect. Boxplots show the median, interquartile range, 1.5 × interquartile-range whiskers and outlying values across 10 transects per woodland type (n = 10; N = 20). Differences between woodland types were tested using a linear model. Tree density was estimated to be higher in secondary woodland, but the difference was not statistically significant (β = 2.935, p = 0.145).",
      width = 90 )

    figure6 <- ggplot(
      analysis_data,
      aes(
        x = woodland,
        y = tree_density ) ) +
      geom_boxplot(
        width = 0.60,
        fill = "white",
        linewidth = 0.7,
        outlier.size = 2.4 ) +
      scale_x_discrete(
        limits = c("Ancient", "Secondary") ) +
      labs(
        x = "Woodland",
        y = "Mean Tree Density",
        caption = figure6_caption ) +
      figure_theme
    
    figure6
    
    ## Figure 7: Canopy cover ----
    figure7_caption <- stringr::str_wrap(
      "FIGURE 7: Percentage canopy cover did not differ significantly between ancient and secondary woodland. Canopy-cover measurements were averaged across cameras within each transect and expressed as percentages. Boxplots show the median, interquartile range, 1.5 × interquartile-range whiskers and outlying values across 10 transects per woodland type (n = 10; N = 20). Differences between woodland types were tested using a linear model. Canopy cover was estimated to be slightly higher in secondary woodland, but this difference was not statistically significant (β = 0.088, p = 0.986).",
      width = 90)
    
    figure7 <- ggplot(
      analysis_data,
      aes(
        x = woodland,
        y = canopy_cover_percent  ) ) +
      geom_boxplot(
        width = 0.60,
        fill = "white",
        linewidth = 0.7,
        outlier.size = 2.4 ) +
      scale_x_discrete(
        limits = c("Ancient", "Secondary") ) +
      labs(
        x = "Woodland",
        y = "% Canopy Cover",
        caption = figure7_caption ) +
      figure_theme
    
    figure7
    
# Mammal figures ----
    ## Figure 8: Mammal Shannon diversity ----
    
    figure8_caption <- stringr::str_wrap(
      "FIGURE 8: Mammal Shannon diversity was significantly lower in secondary woodland than in ancient woodland. For each transect, species detections were summed across all 15-minute sampling bins and pooled across cameras before Shannon diversity was calculated. Boxplots show the median, interquartile range, 1.5 × interquartile-range whiskers and outlying values across 10 transects per woodland type (n = 10; N = 20). Differences between woodland types were tested using a linear model that included mean precipitation and lunar illumination as covariates. Secondary woodland had significantly lower mammal Shannon diversity than ancient woodland (β = −0.228, p = 0.021).",
      width = 90 )
    
    figure8 <- ggplot(
      analysis_data,
      aes(
        x = woodland,
        y = mammal_species_shannon ) ) +
      geom_boxplot(
        width = 0.60,
        fill = "white",
        linewidth = 0.7,
        outlier.size = 2.4 ) +
      scale_x_discrete(
        limits = c("Ancient", "Secondary") ) +
      labs(
        x = "Woodland type",
        y = "Mammal Shannon diversity",
        caption = figure8_caption ) +
      figure_theme
    figure8
   
    ## Figure 9: Prepare mammal abundance data ----
    # NOTE: this figure plots the raw number of occupied 15-minute bins (detections)
    # per transect, NOT detections per 1,000 bins as in Figure 10. Sampling effort
    # differs among transects (768-3,648 bins) and is accounted for in the models
    # by an offset, but not in this plot. Consider plotting APSY / n_camera_bins * 1000
    # so the figure matches the models and Figure 10.
    # FIGURE 9: Mammal relative abundance ----
      mammal_abundance_long <- analysis_data %>%
      dplyr::select(
        woodland, APSY, MYGL, SOAR ) %>%
      pivot_longer(
        cols = c(
          APSY, MYGL, SOAR ),
        names_to = "Species",
        values_to = "Relative_abundance") %>%
      mutate(
        woodland = factor(
          woodland,
          levels = c("Ancient", "Secondary")),
        Species = factor(
          Species,
          levels = c(
            "APSY", "MYGL", "SOAR" ),
          labels = c(
            "Wood mouse", "Bank vole", "Common shrew" ) ) )
    
    figure9_caption <- stringr::str_wrap(
      "FIGURE 9: Wood mouse relative abundance was higher and common shrew relative abundance was lower in secondary woodland, whereas bank vole relative abundance did not differ significantly between woodland types. Relative abundance was calculated from the number of occupied 15-minute camera-trap bins recorded within each transect. Boxplots show the median, interquartile range, 1.5 × interquartile-range whiskers and outlying values across 10 transects per woodland type for each species (n = 10; N = 20 per species). Differences between woodland types were tested using species-specific negative-binomial generalised linear models, with mean precipitation and lunar illumination included as covariates and camera-trap sampling effort included as an offset. Wood mouse relative abundance was higher in secondary woodland (p < 0.001), bank vole relative abundance did not differ significantly between woodland types (p = 0.161), and common shrew relative abundance was lower in secondary woodland (p = 0.013).",
      width = 88 )   # narrower wrap so the caption is not clipped at the figure edge
    
    figure9_plot <- ggplot(
      mammal_abundance_long,
      aes(
        x = woodland,
        y = Relative_abundance ) ) +
      geom_boxplot(
        width = 0.60,
        fill = "white",
        linewidth = 0.7,
        outlier.size = 2.4 ) +
      facet_wrap(
        ~ Species,
        scales = "free_y",
        nrow = 1 ) +
      scale_x_discrete(
        limits = c(
          "Ancient", "Secondary") ) +
      labs(
        x = "Woodland type",
        y = "Relative Abundance" ) +
      figure_theme +
      theme(
        strip.background = element_rect(
          fill = "white",
          colour = "black",
          linewidth = 0.7 ),
        strip.text = element_text(
          size = 14,
          face = "bold",
          margin = margin(
            t = 5, r = 5, b = 5, l = 5 ) ),
        axis.title = element_text(
          size = 16 ),
        axis.text = element_text(
          size = 14 ),
        panel.spacing.x = grid::unit(
          0.35, "cm" ) )
    
    caption_panel <- cowplot::ggdraw() +
      cowplot::draw_label(
        figure9_caption,
        x = 0.01, y = 1,
        hjust = 0, vjust = 1,
        size = 14,
        lineheight = 1.15 )

    figure9 <- cowplot::plot_grid(
      figure9_plot,
      caption_panel,
      ncol = 1,
      rel_heights = c(
        1.55, 0.90 ) )
   
   figure9

   ggsave(
      filename = file.path(
        graph_folder,
        "FIGURE 9.png" ),
      plot = figure9,
      width = 11,
      height = 8.5,
      units = "in",
      dpi = 300,
      bg = "white" )

  ## Figure 10 - Understorey cover vs abundance
    analysis_long <- analysis_data %>%
      dplyr::select(
        woodland, mean_total_percent_cover, n_camera_bins, APSY, MYGL, SOAR ) %>%
      pivot_longer(
        cols = c(APSY, MYGL, SOAR),
        names_to = "species",
        values_to = "detections" ) %>%
      mutate(
        relative_abundance = detections / n_camera_bins * 1000,
        species = recode(
          species, APSY = "Wood mouse", MYGL = "Bank vole", SOAR = "Common shrew" ),
        species = factor(
          species,
          levels = c(
            "Wood mouse", "Bank vole", "Common shrew" ) ) )
    
    # Fitted lines: species-specific negative-binomial models that include a woodland x
    # understorey interaction (spec C in script 06), drawn within the observed
    # understorey range of each woodland type, with rainfall and moonlight at their mean.
    suppressPackageStartupMessages(library(MASS))
    fit_data <- analysis_data %>%
      mutate(woodland = factor(woodland, levels = c("Ancient", "Secondary")),
             ground_cover_z = as.numeric(scale(ground_cover_percent)))
    gc_mean <- mean(fit_data$ground_cover_percent); gc_sd <- sd(fit_data$ground_cover_percent)
    species_codes <- c("Wood mouse" = "APSY", "Bank vole" = "MYGL", "Common shrew" = "SOAR")
    interaction_p <- numeric(0)
    fitted_lines <- purrr::map_dfr(names(species_codes), function(sp) {
      m <- suppressWarnings(glm.nb(
        as.formula(paste0(species_codes[[sp]], " ~ woodland * ground_cover_z + rainfall_z + moonlight_z + offset(log(n_camera_bins))")),
        data = fit_data))
      interaction_p[sp] <<- summary(m)$coefficients["woodlandSecondary:ground_cover_z", 4]
      purrr::map_dfr(c("Ancient", "Secondary"), function(w) {
        rng <- range(fit_data$ground_cover_percent[fit_data$woodland == w])
        nd <- tibble(woodland = factor(w, levels = c("Ancient", "Secondary")),
                     mean_total_percent_cover = seq(rng[1], rng[2], length.out = 100),
                     rainfall_z = 0, moonlight_z = 0, n_camera_bins = 1000) %>%
          mutate(ground_cover_z = (mean_total_percent_cover - gc_mean) / gc_sd)
        nd$relative_abundance <- predict(m, newdata = nd, type = "response")
        nd$species <- sp
        nd
      })
    }) %>% mutate(species = factor(species, levels = c("Wood mouse", "Bank vole", "Common shrew")))
    fmt_p3 <- function(p) sprintf("%.3f", p)

    figure10_caption <- str_wrap(
      paste0("FIGURE 10: Relative abundance of wood mice, bank voles and common shrews in relation to mean understorey cover across 20 transects. Points represent individual transects, with 10 ancient and 10 secondary woodland transects for each species (n = 10 per woodland type; N = 20 per species). Relative abundance was calculated as the number of detections per 1,000 camera-trap bins. Lines show model-predicted relationships for ancient and secondary woodland from species-specific negative-binomial generalised linear models including an interaction between understorey cover and woodland type, with mean rainfall and lunar illumination included as covariates and camera-trap sampling effort included as an offset. The interaction between woodland type and understorey cover was not significant for wood mice (p = ",
             fmt_p3(interaction_p[["Wood mouse"]]), "), bank voles (p = ", fmt_p3(interaction_p[["Bank vole"]]),
             "), or common shrews (p = ", fmt_p3(interaction_p[["Common shrew"]]), ")."),
      width = 90 )
    
    figure10 <- ggplot(
      analysis_long,
      aes(
        x = mean_total_percent_cover,
        y = relative_abundance,
        colour = woodland ) ) +
      geom_point(
        size = 3,
        alpha = 0.8 ) +
      geom_line(
        data = fitted_lines,
        aes(linetype = woodland),
        linewidth = 1 ) +
      facet_wrap(
        ~ species,
        scales = "free_y",
        nrow = 1 ) +
      scale_colour_grey(
        start = 0.15,
        end = 0.65 ) +
      scale_linetype_manual(values = c(Ancient = "solid", Secondary = "dashed")) +
      guides(linetype = "none") +
      labs(
        x = "Mean understorey cover (%)",
        y = "Relative abundance\n(detections per 1,000 camera-trap bins)",
        colour = "Woodland type",
        caption = figure10_caption ) +
      figure_theme +
      theme(
        legend.position = "top",
        legend.title = element_text(size = 14),
        legend.text = element_text(size = 14),
        strip.text = element_text(size = 14, face = "bold"),
        plot.caption = element_text(
          size = 14, hjust = 0,
          lineheight = 1.15, margin = margin(t = 12)  )  )
    
    figure10
    
# Export figures ----
    # Figure 4 - Vegetation Shannon diversity
    ggsave(
      file.path(graph_folder, "FIGURE 4.png"),
      plot = figure4,
      width = 10, height = 8, units = "in",
      dpi = 300, bg = "white" )
    
    # Figure 5 - Understorey cover
    ggsave(
      file.path(graph_folder, "FIGURE 5.png"),
      plot = figure5,
      width = 10, height = 8, units = "in",
      dpi = 300, bg = "white" )
    
    # Figure 6 - Tree density
    ggsave(
      file.path(graph_folder, "FIGURE 6.png"),
      plot = figure6,
      width = 10, height = 8, units = "in",
      dpi = 300, bg = "white" )
    
    # Figure 7 - Canopy cover
    ggsave(
      file.path(graph_folder, "FIGURE 7.png"),
      plot = figure7,
      width = 10, height = 8, units = "in",
      dpi = 300, bg = "white" )
    
    # Figure 8 - Mammal Shannon diversity
    ggsave(
      file.path(graph_folder, "FIGURE 8.png"),
      plot = figure8,
      width = 10, height = 8, units = "in",
      dpi = 300, bg = "white" )
    
    # Figure 9 - Mammal relative abundance
    ggsave(
      file.path(graph_folder, "FIGURE 9.png"),
      plot = figure9,
      width = 10, height = 10, units = "in",
      dpi = 300, bg = "white" )
    
    # Figure 10 - Understorey cover vs abundance
    ggsave(
      file.path(graph_folder, "FIGURE 10.png"),
      plot = figure10,
      width = 10, height = 8, units = "in",
      dpi = 300, bg = "white" )
    