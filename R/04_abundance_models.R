source("R/utils.R")
assert_project_root()
check_packages(c("tidyverse", "lme4", "lmerTest", "emmeans", "car"))
prepare_output_directories()

suppressPackageStartupMessages({
  library(tidyverse)
  library(lme4)
  library(lmerTest)
  library(emmeans)
  library(car)
})

zoo <- read_csv(
  "data/raw/zooplankton_abundance.csv",
  na = c("", "NA"),
  show_col_types = FALSE
) %>%
  mutate(
    across(c(Location, Environment, Season, Time), as.character),
    Depth = as.numeric(Depth),
    Sample_ID = paste(Location, Environment, Season, Depth, Time, sep = "_")
  ) %>%
  filter(!is.na(Abundance))

metadata <- zoo %>%
  group_by(Sample_ID, Environment, Season, Depth, Time, Location) %>%
  summarise(total_abundance = sum(Abundance), .groups = "drop") %>%
  mutate(
    Season = factor(Season, levels = c("Spring", "Summer", "Fall", "Winter")),
    Time = factor(Time, levels = c("Day", "Night"))
  )

total_abundance_plot <- ggplot(
  metadata,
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

metadata_depth <- metadata %>%
  mutate(
    Depth_group = if_else(Depth <= 15, "Shallow_0_15m", "Deep_gt_15m"),
    Depth_group = factor(
      Depth_group,
      levels = c("Deep_gt_15m", "Shallow_0_15m")
    )
  )

depth_model <- lmerTest::lmer(
  total_abundance ~ Season * Depth_group + Time + (1 | Location),
  data = metadata_depth
)

writeLines(
  capture.output(summary(depth_model)),
  "outputs/tables/depth_mixed_model_summary.txt"
)

depth_emmeans <- emmeans(depth_model, ~ Depth_group | Season)
write_csv(
  as.data.frame(summary(depth_emmeans, infer = TRUE)),
  "outputs/tables/depth_group_emmeans.csv"
)
write_csv(
  as.data.frame(pairs(depth_emmeans, adjust = "tukey")),
  "outputs/tables/depth_group_pairwise_by_season.csv"
)

depth_plot <- ggplot(
  as.data.frame(summary(depth_emmeans, infer = TRUE)),
  aes(
    x = Season,
    y = emmean,
    color = Depth_group,
    group = Depth_group
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL), width = 0.15) +
  labs(
    y = "Estimated mean abundance",
    color = "Depth group"
  ) +
  theme_classic(base_size = 12)

ggsave(
  filename = "outputs/figures/abundance_by_season_depth.pdf",
  plot = depth_plot,
  width = 8,
  height = 6
)

paired_metadata <- metadata %>%
  group_by(Location, Environment, Season, Depth) %>%
  filter(n_distinct(Time) == 2) %>%
  ungroup()

diel_patterns <- paired_metadata %>%
  mutate(Depth_group = if_else(Depth <= 15, "Shallow 0-15 m", "Deep >15 m")) %>%
  group_by(Location, Season, Environment, Depth_group, Time) %>%
  summarise(mean_abundance = mean(total_abundance), .groups = "drop") %>%
  pivot_wider(names_from = Time, values_from = mean_abundance) %>%
  filter(!is.na(Day), !is.na(Night)) %>%
  mutate(
    percent_difference = 100 * (Night - Day) / (Day + 1e-6),
    Diel_pattern = case_when(
      percent_difference > 5 ~ "Night higher >5%",
      percent_difference < -5 ~ "Day higher >5%",
      TRUE ~ "No difference +/-5%"
    )
  ) %>%
  count(Season, Environment, Depth_group, Diel_pattern, name = "n") %>%
  group_by(Season, Environment, Depth_group) %>%
  mutate(
    Total_sites = sum(n),
    Percent = round(100 * n / Total_sites, 1)
  ) %>%
  ungroup()

write_csv(diel_patterns, "outputs/tables/diel_patterns_by_depth_group.csv")

five_m <- metadata %>% filter(Depth == 5)
abundance_exclusion_threshold <- 20000

write_csv(
  five_m %>% filter(total_abundance >= abundance_exclusion_threshold),
  "outputs/tables/excluded_5m_high_abundance.csv"
)

five_m_filtered <- five_m %>%
  filter(total_abundance < abundance_exclusion_threshold) %>%
  droplevels()

options(contrasts = c("contr.sum", "contr.poly"))

season_model <- lm(
  total_abundance ~ Environment + Season,
  data = five_m_filtered
)
interaction_model <- lm(
  total_abundance ~ Environment * Season,
  data = five_m_filtered
)

writeLines(
  capture.output(summary(season_model)),
  "outputs/tables/5m_season_model_summary.txt"
)
writeLines(
  capture.output(summary(interaction_model)),
  "outputs/tables/5m_interaction_model_summary.txt"
)

anova_to_tibble <- function(result) {
  result %>%
    as.data.frame() %>%
    rownames_to_column("Term") %>%
    as_tibble()
}

write_csv(
  anova_to_tibble(car::Anova(season_model, type = 3)),
  "outputs/tables/5m_season_model_type3_anova.csv"
)
write_csv(
  anova_to_tibble(car::Anova(interaction_model, type = 3)),
  "outputs/tables/5m_interaction_model_type3_anova.csv"
)

write_csv(
  as.data.frame(pairs(emmeans(season_model, ~ Season), adjust = "tukey")),
  "outputs/tables/5m_season_pairwise.csv"
)
write_csv(
  as.data.frame(
    pairs(emmeans(interaction_model, ~ Environment | Season), adjust = "tukey")
  ),
  "outputs/tables/5m_environment_pairwise_by_season.csv"
)

five_m_paired <- five_m %>%
  group_by(Location, Season) %>%
  filter(n_distinct(Time) == 2) %>%
  ungroup()

five_m_night_summary <- five_m_paired %>%
  group_by(Location, Season, Time) %>%
  summarise(mean_abundance = mean(total_abundance), .groups = "drop") %>%
  pivot_wider(names_from = Time, values_from = mean_abundance) %>%
  filter(!is.na(Day), !is.na(Night)) %>%
  mutate(
    percent_difference = 100 * (Night - Day) / (Day + 1e-6),
    Night_higher = percent_difference > 0
  ) %>%
  group_by(Season) %>%
  summarise(
    n_sites = n(),
    percent_night_higher = 100 * mean(Night_higher),
    median_increase_when_night_higher = median(
      percent_difference[Night_higher],
      na.rm = TRUE
    ),
    iqr_increase_when_night_higher = IQR(
      percent_difference[Night_higher],
      na.rm = TRUE
    ),
    .groups = "drop"
  )

write_csv(five_m_night_summary, "outputs/tables/5m_night_higher_summary.csv")

