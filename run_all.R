source("R/utils.R")

assert_project_root()
prepare_output_directories()

required_packages <- c(
  "car", "emmeans", "ggforce", "ggrepel", "lme4", "lmerTest",
  "scales", "tidyverse", "vegan"
)
check_packages(required_packages)

scripts <- c(
  "R/01_physical_chemical_analysis.R",
  "R/02_zooplankton_summaries_figures.R",
  "R/03_multivariate_rda.R",
  "R/04_abundance_models.R",
  "R/05_spatial_zooplankton_plot.R"
)

for (script in scripts) {
  message("Running ", script)
  source(script, local = new.env(parent = globalenv()))
}

writeLines(capture.output(sessionInfo()), "outputs/sessionInfo.txt")
message("Analysis complete. Results are in outputs/.")

