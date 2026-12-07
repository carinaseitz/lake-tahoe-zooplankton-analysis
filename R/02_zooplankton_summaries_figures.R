source("R/utils.R")
assert_project_root()
check_packages("tidyverse")
prepare_output_directories()

suppressPackageStartupMessages(library(tidyverse))

zoo <- read_csv(
  "data/raw/zooplankton_abundance.csv",
  na = c("", "NA"),
  show_col_types = FALSE
) %>%
  mutate(
    Season = factor(Season, levels = c("Spring", "Summer", "Fall", "Winter")),
    Time = factor(Time, levels = c("Day", "Night"))
  )

zoo_by_sample_taxon <- zoo %>%
  group_by(Environment, Location, Depth, Time, Season, Order, Species) %>%
  summarise(total_abundance = sum(Abundance, na.rm = TRUE), .groups = "drop")

zoo_total <- zoo_by_sample_taxon %>%
  group_by(Environment, Location, Depth, Time, Season) %>%
  summarise(
    total_abundance = sum(total_abundance, na.rm = TRUE),
    .groups = "drop"
  )

adult_summary <- zoo_total %>%
  group_by(Environment, Season, Time, Depth) %>%
  summarise(
    n = n(),
    mean_abundance = mean(total_abundance, na.rm = TRUE),
    sd_abundance = sd(total_abundance, na.rm = TRUE),
    min_abundance = min(total_abundance, na.rm = TRUE),
    max_abundance = max(total_abundance, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(adult_summary, "outputs/tables/adult_zooplankton_summary.csv")

zoo_env_avg <- zoo_by_sample_taxon %>%
  group_by(Environment, Order, Depth, Time, Season, Species) %>%
  summarise(
    mean_abundance = mean(total_abundance, na.rm = TRUE),
    sd_abundance = sd(total_abundance, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )

write_csv(zoo_env_avg, "outputs/tables/zooplankton_mean_abundance.csv")

species_order <- c(
  "Cyclopods", "Diaptomus", "Epischura",
  "Bosmina", "Chydoridae", "Daphnia", "Holopedium",
  "Conochilus unicornis", "Kellicotia", "Keretella Cochlearis",
  "Keretella heimalis", "Polyarthra", "Syncheata Kitina"
)

species_colors <- c(
  "Cyclopods" = "#9ECAE1",
  "Diaptomus" = "#4292C6",
  "Epischura" = "#08519C",
  "Bosmina" = "#C7E9C0",
  "Chydoridae" = "#74C476",
  "Daphnia" = "#31A354",
  "Holopedium" = "#006D2C",
  "Conochilus unicornis" = "#FDD49E",
  "Kellicotia" = "#FC8D59",
  "Keretella Cochlearis" = "#E6550D",
  "Keretella heimalis" = "#FD8D3C",
  "Polyarthra" = "#D7301F",
  "Syncheata Kitina" = "#990000"
)

composition_plot <- ggplot(
  zoo_env_avg,
  aes(
    x = mean_abundance,
    y = factor(Depth),
    fill = factor(Species, levels = species_order)
  )
) +
  geom_col() +
  facet_grid(rows = vars(Season), cols = vars(Environment, Time)) +
  scale_x_sqrt() +
  scale_fill_manual(values = species_colors, breaks = species_order, drop = FALSE) +
  labs(
    x = "Mean abundance (reported units; square-root scale)",
    y = "Depth (m)",
    fill = "Taxon"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    strip.text = element_text(face = "bold"),
    legend.position = "right"
  )

ggsave(
  filename = "outputs/figures/adult_zooplankton_composition.pdf",
  plot = composition_plot,
  width = 12,
  height = 10
)

dvm_summary <- zoo_total %>%
  group_by(Environment, Season, Time, Depth) %>%
  summarise(
    mean_abundance = mean(total_abundance, na.rm = TRUE),
    sd_abundance = sd(total_abundance, na.rm = TRUE),
    n = n(),
    se_abundance = sd_abundance / sqrt(n),
    .groups = "drop"
  )

dvm_plot <- ggplot(
  dvm_summary,
  aes(
    x = factor(Depth),
    y = mean_abundance,
    color = Time,
    group = Time
  )
) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  geom_errorbar(
    aes(
      ymin = mean_abundance - se_abundance,
      ymax = mean_abundance + se_abundance
    ),
    width = 0.15
  ) +
  facet_grid(Environment ~ Season) +
  labs(
    x = "Depth (m)",
    y = "Mean total abundance +/- SE (reported units)",
    color = "Time"
  ) +
  theme_bw(base_size = 11) +
  theme(panel.grid = element_blank(), legend.position = "top")

ggsave(
  filename = "outputs/figures/adult_zooplankton_dvm.pdf",
  plot = dvm_plot,
  width = 9,
  height = 6
)

total_abundance_plot <- ggplot(
  zoo_total,
  aes(x = Season, y = total_abundance, color = Environment)
) +
  geom_jitter(aes(shape = Time), width = 0.15, alpha = 0.6, size = 2) +
  stat_summary(
    fun = mean,
    geom = "line",
    aes(group = Environment),
    linewidth = 1
  ) +
  stat_summary(fun = mean, geom = "point", size = 3) +
  stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.2) +
  scale_shape_manual(values = c("Day" = 16, "Night" = 17)) +
  labs(y = "Total abundance (reported units)") +
  theme_classic(base_size = 12)

ggsave(
  filename = "outputs/figures/total_abundance_by_season_time_environment.pdf",
  plot = total_abundance_plot,
  width = 8,
  height = 6
)

