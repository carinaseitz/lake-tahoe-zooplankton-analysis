source("R/utils.R")
assert_project_root()
check_packages("tidyverse")
prepare_output_directories()

suppressPackageStartupMessages(library(tidyverse))

physical <- read_csv(
  "data/raw/physical_database.csv",
  na = c("", "NA"),
  show_col_types = FALSE
) %>%
  mutate(
    Depth = as.numeric(Depth),
    Temperature = as.numeric(Temperature),
    Chla = as.numeric(Chla),
    DO = as.numeric(DO),
    Season = factor(Season, levels = c("Spring", "Summer", "Fall", "Winter"))
  )

physical_long <- physical %>%
  pivot_longer(
    cols = c(Temperature, Chla, DO),
    names_to = "Parameter",
    values_to = "Value"
  )

physical_plot <- ggplot(physical_long, aes(x = Value, y = Depth, color = Parameter)) +
  geom_point(alpha = 0.65, size = 1.2, na.rm = TRUE) +
  facet_grid(
    rows = vars(Season),
    cols = vars(Site, Parameter),
    scales = "free_x"
  ) +
  scale_y_reverse() +
  scale_color_brewer(palette = "Dark2", guide = "none") +
  labs(x = "Observed value", y = "Depth (m)") +
  theme_bw(base_size = 10) +
  theme(strip.text = element_text(size = 9, face = "bold"))

ggsave(
  filename = "outputs/figures/physical_profiles.pdf",
  plot = physical_plot,
  width = 14,
  height = 10
)

max_chla <- physical %>%
  filter(!is.na(Depth), !is.na(Chla)) %>%
  group_by(Site, Season) %>%
  slice_max(order_by = Chla, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  transmute(
    Site,
    Season,
    MaxChlaDepth_m = Depth,
    MaxChla = Chla
  )

write_csv(max_chla, "outputs/tables/max_chla_depths.csv")

estimate_epilimnion <- function(profile) {
  profile <- profile %>%
    filter(!is.na(Depth), !is.na(Temperature)) %>%
    group_by(Depth) %>%
    summarise(Temperature = mean(Temperature), .groups = "drop") %>%
    arrange(Depth)

  if (nrow(profile) < 2) {
    return(tibble(
      EpilimnionDepth_m = NA_real_,
      IntervalLowerDepth_m = NA_real_,
      MaxGradient_C_per_m = NA_real_
    ))
  }

  gradients <- diff(profile$Temperature) / diff(profile$Depth)
  max_gradient_index <- which.max(abs(gradients))

  tibble(
    EpilimnionDepth_m = profile$Depth[max_gradient_index],
    IntervalLowerDepth_m = profile$Depth[max_gradient_index + 1],
    MaxGradient_C_per_m = gradients[max_gradient_index]
  )
}

epilimnion_results <- physical %>%
  select(Site, Season, Depth, Temperature) %>%
  group_by(Site, Season) %>%
  group_modify(~ estimate_epilimnion(.x)) %>%
  ungroup()

write_csv(
  epilimnion_results,
  "outputs/tables/epilimnion_depth_by_site_season.csv"
)

