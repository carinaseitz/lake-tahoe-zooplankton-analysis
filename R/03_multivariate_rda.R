source("R/utils.R")
assert_project_root()
check_packages(c("tidyverse", "vegan", "ggrepel"))
prepare_output_directories()

suppressPackageStartupMessages({
  library(tidyverse)
  library(vegan)
  library(ggrepel)
})

zoo <- read_csv(
  "data/raw/zooplankton_abundance.csv",
  na = c("", "NA"),
  show_col_types = FALSE
) %>%
  mutate(
    Environment = recode(Environment, "EB" = "Emerald Bay"),
    Location = str_squish(str_replace_all(Location, fixed("\u00A0"), " ")),
    Season = str_squish(Season),
    Time = str_squish(Time),
    Depth = round(as.numeric(Depth), 1)
  )

physical <- read_csv(
  "data/processed/physical_database_selected_depth.csv",
  na = c("", "NA"),
  show_col_types = FALSE
) %>%
  rename(Chl_a = `Chl a`) %>%
  mutate(
    Location = recode(Location, "EB" = "Emerald Bay"),
    Environment = recode(Environment, "EB" = "Emerald Bay"),
    Location = str_squish(str_replace_all(Location, fixed("\u00A0"), " ")),
    Season = str_squish(Season),
    Depth = round(as.numeric(Depth), 1),
    across(c(Temperature, DO, Chl_a), as.numeric)
  )

combined <- zoo %>%
  left_join(
    physical,
    by = c("Environment", "Location", "Season", "Depth")
  ) %>%
  filter(!is.na(Temperature), !is.na(DO), !is.na(Chl_a)) %>%
  mutate(
    Abundance = replace_na(Abundance, 0),
    SampleID = paste(Location, Season, Depth, Time, sep = "_")
  )

sample_metadata <- combined %>%
  distinct(SampleID, Environment, Location, Season, Depth, Time)

species_wide <- combined %>%
  group_by(SampleID, Species) %>%
  summarise(Abundance = mean(Abundance), .groups = "drop") %>%
  pivot_wider(names_from = Species, values_from = Abundance, values_fill = 0)

environment_wide <- combined %>%
  group_by(SampleID) %>%
  summarise(
    across(c(Temperature, DO, Chl_a), ~ mean(.x, na.rm = TRUE)),
    .groups = "drop"
  )

analysis_wide <- inner_join(species_wide, environment_wide, by = "SampleID")
environment_names <- c("Temperature", "DO", "Chl_a")
species_names <- setdiff(names(species_wide), "SampleID")

species_data <- analysis_wide %>%
  select(all_of(species_names)) %>%
  as.data.frame()

keep <- rowSums(species_data) > 0
species_data <- species_data[keep, , drop = FALSE]
analysis_wide <- analysis_wide[keep, , drop = FALSE]

environment_data <- analysis_wide %>%
  select(all_of(environment_names)) %>%
  scale() %>%
  as.data.frame()

species_hellinger <- decostand(species_data, method = "hellinger")

dca_model <- decorana(species_data)
dca_axis_lengths <- tibble(
  Axis = paste0("DCA", seq_along(dca_model$evals)),
  Eigenvalue = unname(dca_model$evals)
)
write_csv(dca_axis_lengths, "outputs/tables/dca_axis_eigenvalues.csv")

rda_model <- rda(
  species_hellinger ~ Temperature + DO + Chl_a,
  data = environment_data
)

set.seed(123)
rda_overall <- anova(rda_model, permutations = 999)
rda_terms <- anova(rda_model, by = "term", permutations = 999)
rda_axes <- anova(rda_model, by = "axis", permutations = 999)
rda_marginal <- anova(rda_model, by = "margin", permutations = 999)

anova_to_tibble <- function(result) {
  result %>%
    as.data.frame() %>%
    rownames_to_column("Term") %>%
    as_tibble()
}

write_csv(anova_to_tibble(rda_overall), "outputs/tables/rda_permutation_overall.csv")
write_csv(anova_to_tibble(rda_terms), "outputs/tables/rda_permutation_terms.csv")
write_csv(anova_to_tibble(rda_axes), "outputs/tables/rda_permutation_axes.csv")
write_csv(anova_to_tibble(rda_marginal), "outputs/tables/rda_permutation_marginal.csv")

r_squared <- RsquareAdj(rda_model)
write_csv(
  tibble(
    Metric = c("R_squared", "Adjusted_R_squared"),
    Value = c(r_squared$r.squared, r_squared$adj.r.squared)
  ),
  "outputs/tables/rda_r_squared.csv"
)

vif_values <- vif.cca(rda_model)
write_csv(
  enframe(vif_values, name = "Variable", value = "VIF"),
  "outputs/tables/rda_vif.csv"
)

write.csv(
  cor(environment_data, use = "complete.obs"),
  "outputs/tables/environmental_correlation_matrix.csv",
  row.names = TRUE
)

rda_sites <- scores(rda_model, display = "sites") %>%
  as.data.frame() %>%
  rownames_to_column("analysis_row") %>%
  mutate(SampleID = analysis_wide$SampleID)

rda_scores <- rda_sites %>%
  select(-analysis_row) %>%
  left_join(sample_metadata, by = "SampleID") %>%
  mutate(
    Season = factor(Season, levels = c("Spring", "Summer", "Fall", "Winter")),
    Depth = factor(Depth, levels = sort(unique(Depth)))
  )

rda_species <- scores(rda_model, display = "species") %>%
  as.data.frame() %>%
  rownames_to_column("Species")

environment_vectors <- scores(rda_model, display = "bp") %>%
  as.data.frame() %>%
  rownames_to_column("Variable")

depth_shapes <- setNames(
  c(16, 17, 15, 3, 7, 8, 18)[seq_along(levels(rda_scores$Depth))],
  levels(rda_scores$Depth)
)

rda_site_plot <- ggplot() +
  geom_point(
    data = rda_scores,
    aes(x = RDA1, y = RDA2, color = Environment, shape = Depth),
    size = 3,
    alpha = 0.85
  ) +
  geom_segment(
    data = environment_vectors,
    aes(x = 0, y = 0, xend = RDA1, yend = RDA2),
    arrow = arrow(length = grid::unit(0.22, "cm")),
    color = "gray25",
    linewidth = 0.7
  ) +
  geom_text_repel(
    data = environment_vectors,
    aes(x = RDA1, y = RDA2, label = Variable),
    fontface = "bold",
    color = "gray10",
    max.overlaps = Inf
  ) +
  geom_hline(yintercept = 0, color = "gray85", linewidth = 0.4) +
  geom_vline(xintercept = 0, color = "gray85", linewidth = 0.4) +
  scale_shape_manual(values = depth_shapes) +
  scale_color_brewer(palette = "Dark2") +
  facet_wrap(~ Season) +
  labs(color = "Environment", shape = "Depth (m)") +
  theme_classic(base_size = 12)

ggsave(
  filename = "outputs/figures/rda_sites_depth_environment.pdf",
  plot = rda_site_plot,
  width = 9,
  height = 6
)

rda_species_plot <- ggplot() +
  geom_point(
    data = rda_species,
    aes(x = RDA1, y = RDA2),
    color = "black",
    size = 1.8,
    alpha = 0.55
  ) +
  geom_text_repel(
    data = rda_species,
    aes(x = RDA1, y = RDA2, label = Species),
    size = 4,
    max.overlaps = 50
  ) +
  geom_segment(
    data = environment_vectors,
    aes(x = 0, y = 0, xend = RDA1, yend = RDA2),
    arrow = arrow(length = grid::unit(0.22, "cm")),
    color = "gray25",
    linewidth = 0.7
  ) +
  geom_text_repel(
    data = environment_vectors,
    aes(x = RDA1, y = RDA2, label = Variable),
    fontface = "bold",
    size = 5,
    max.overlaps = Inf
  ) +
  geom_hline(yintercept = 0, color = "gray85", linewidth = 0.4) +
  geom_vline(xintercept = 0, color = "gray85", linewidth = 0.4) +
  theme_classic(base_size = 12)

ggsave(
  filename = "outputs/figures/rda_species_environment.pdf",
  plot = rda_species_plot,
  width = 8,
  height = 6
)
