# ==============================================================================
# 99_check_manuscript_values.R
# Compares every number quoted in the manuscript (Results text, Tables 1-2,
# Figure 4-10 captions) with the values the code produces. Prints PASS/FAIL and
# writes Outputs/Tables/manuscript_value_check.csv. Run after scripts 01-06.
# The values below are the ones that should appear in the manuscript, rounded
# as reported there. A FAIL means the manuscript text/figure caption and the
# code output disagree. They are checked with the data-handling options set in
# 00_config.R (the final analysis uses the defaults).
# ==============================================================================
source("Scripts/00_config.R")

expected <- tribble(
  ~item, ~reported, ~tolerance,
  "Vegetation Shannon - beta", 0.199, 0.000500000001,
  "Vegetation Shannon - p", 0.242, 0.000500000001,
  "Understorey - beta", -20.603, 0.000500000001,
  "Understorey - p", 0.0218, 5.0000001000000005e-05,
  "Tree density - beta", 2.935, 0.000500000001,
  "Tree density - p", 0.145, 0.000500000001,
  "Canopy cover - beta", 0.088, 0.000500000001,
  "Canopy cover - p", 0.986, 0.000500000001,
  "Mammal Shannon ~ woodland - beta", -0.228, 0.000500000001,
  "Mammal Shannon ~ woodland - p", 0.0206, 5.0000001000000005e-05,
  "Mammal Shannon ~ rainfall - beta", 0.0293, 5.0000001000000005e-05,
  "Mammal Shannon ~ rainfall - p", 0.531, 0.000500000001,
  "Mammal Shannon ~ moonlight - beta", -0.0388, 5.0000001000000005e-05,
  "Mammal Shannon ~ moonlight - p", 0.409, 0.000500000001,
  "Wood mouse ~ woodland - beta", 0.428, 0.000500000001,
  "Wood mouse ~ woodland - p", 0.000585, 5.00001e-07,
  "Wood mouse ~ rainfall - beta", -0.107, 0.000500000001,
  "Wood mouse ~ rainfall - p", 0.0947, 5.0000001000000005e-05,
  "Wood mouse ~ moonlight - beta", 0.0942, 5.0000001000000005e-05,
  "Wood mouse ~ moonlight - p", 0.138, 0.000500000001,
  "Bank vole ~ woodland - beta", -0.393, 0.000500000001,
  "Bank vole ~ woodland - p", 0.161, 0.000500000001,
  "Bank vole ~ rainfall - beta", -0.0333, 5.0000001000000005e-05,
  "Bank vole ~ rainfall - p", 0.82, 0.0050000000010000005,
  "Bank vole ~ moonlight - beta", -0.227, 0.000500000001,
  "Bank vole ~ moonlight - p", 0.118, 0.000500000001,
  "Common shrew ~ woodland - beta", -1.457, 0.000500000001,
  "Common shrew ~ woodland - p", 0.0133, 5.0000001000000005e-05,
  "Common shrew ~ rainfall - beta", -0.77, 0.0050000000010000005,
  "Common shrew ~ rainfall - p", 0.0294, 5.0000001000000005e-05,
  "Common shrew ~ moonlight - beta", 0.0773, 5.0000001000000005e-05,
  "Common shrew ~ moonlight - p", 0.793, 0.000500000001,
  "Bank vole ~ understorey (Fig. 10) - beta", 0.482, 0.000500000001,
  "Bank vole ~ understorey (Fig. 10) - p", 0.0016, 5.0000001000000005e-05,
  "Wood mouse ~ understorey (Fig. 10) - beta", -0.083, 0.000500000001,
  "Wood mouse ~ understorey (Fig. 10) - p", 0.302, 0.000500000001,
  "Common shrew ~ understorey (Fig. 10) - beta", 0.638, 0.000500000001,
  "Common shrew ~ understorey (Fig. 10) - p", 0.0756, 5.0000001000000005e-05,
  "Wood mouse ~ interaction (Fig. 10) - p", 0.311, 0.0005,
  "Bank vole ~ interaction (Fig. 10) - p", 0.686, 0.0005,
  "Common shrew ~ interaction (Fig. 10) - p", 0.215, 0.0005,
  "vegetation_shannon Ancient mean", 1.16, 0.0050000000010000005,
  "vegetation_shannon Ancient SD", 0.38, 0.0050000000010000005,
  "vegetation_shannon Secondary mean", 1.35, 0.0050000000010000005,
  "vegetation_shannon Secondary SD", 0.36, 0.0050000000010000005,
  "ground_cover_percent Ancient mean", 58.6, 0.050000000001,
  "ground_cover_percent Ancient SD", 18.8, 0.050000000001,
  "ground_cover_percent Secondary mean", 38.0, 0.050000000001,
  "ground_cover_percent Secondary SD", 17.9, 0.050000000001,
  "tree_density Ancient mean", 9.72, 0.0050000000010000005,
  "tree_density Ancient SD", 3.19, 0.0050000000010000005,
  "tree_density Secondary mean", 12.65, 0.0050000000010000005,
  "tree_density Secondary SD", 5.2, 0.050000000001,
  "canopy_cover_percent Ancient mean", 91.44, 0.0050000000010000005,
  "canopy_cover_percent Ancient SD", 7.3, 0.050000000001,
  "canopy_cover_percent Secondary mean", 91.53, 0.0050000000010000005,
  "canopy_cover_percent Secondary SD", 13.76, 0.0050000000010000005,
  "mammal_species_shannon Ancient mean", 0.846, 0.000500000001,
  "mammal_species_shannon Ancient SD", 0.187, 0.000500000001,
  "mammal_species_shannon Secondary mean", 0.618, 0.000500000001,
  "mammal_species_shannon Secondary SD", 0.202, 0.000500000001
)

# ---- Values produced by the code ---------------------------------------------
veg     <- read.csv(file.path(dir_tables, "model_results_vegetation.csv"))
mam     <- read.csv(file.path(dir_tables, "model_results_mammals.csv"))
mean_sd <- read.csv(file.path(dir_tables, "group_means_sd.csv"))

get <- function(df, resp, trm, spec_prefix) {
  r <- df %>% filter(startsWith(response, resp), term == trm, startsWith(specification, spec_prefix))
  stopifnot(nrow(r) == 1); r
}
computed <- list()
add <- function(item, beta, p) {
  computed[[paste(item, "- beta")]] <<- beta; computed[[paste(item, "- p")]] <<- p
}
for (v in list(c("Vegetation Shannon", "Vegetation Shannon"), c("Understorey", "Understorey"),
               c("Tree density", "Tree density"), c("Canopy cover", "Canopy cover"))) {
  r <- get(veg, v[1], "woodlandSecondary", "woodland only"); add(v[2], r$estimate, r$p_value)
}
mm <- function(resp, trm, spec, nm) { r <- get(mam, resp, trm, spec); add(nm, r$estimate, r$p_value) }
for (sp in list(c("Mammal Shannon", "Mammal Shannon"), c("Wood mouse", "Wood mouse"),
                c("Bank vole", "Bank vole"), c("Common shrew", "Common shrew"))) {
  mm(sp[1], "woodlandSecondary", "A:", paste(sp[2], "~ woodland"))
  mm(sp[1], "rainfall_z",        "A:", paste(sp[2], "~ rainfall"))
  mm(sp[1], "moonlight_z",       "A:", paste(sp[2], "~ moonlight"))
  if (sp[1] != "Mammal Shannon") mm(sp[1], "ground_cover_z", "B:", paste(sp[2], "~ understorey (Fig. 10)"))
  if (sp[1] != "Mammal Shannon") { r <- get(mam, sp[1], "woodlandSecondary:ground_cover_z", "C:"); computed[[paste(sp[2], "~ interaction (Fig. 10) - p")]] <- r$p_value }
}
for (r in seq_len(nrow(mean_sd))) {
  computed[[paste(mean_sd$variable[r], mean_sd$woodland[r], "mean")]] <- mean_sd$mean[r]
  computed[[paste(mean_sd$variable[r], mean_sd$woodland[r], "SD")]]   <- mean_sd$sd[r]
}

res <- expected %>%
  mutate(computed = unlist(computed[item]),
         status   = ifelse(abs(reported - computed) <= tolerance, "PASS", "FAIL")) %>%
  dplyr::select(item, reported, computed, status)
stopifnot(!anyNA(res$computed))
write.csv(res, file.path(dir_tables, "manuscript_value_check.csv"), row.names = FALSE)
print(as.data.frame(res %>% mutate(computed = signif(computed, 5))), row.names = FALSE)
cat("\n", sum(res$status == "PASS"), "of", nrow(res), "reported values reproduced.\n")
if (any(res$status == "FAIL")) warning("Some reported values do not match - see the table above.")
