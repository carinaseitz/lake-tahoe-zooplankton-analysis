source("R/utils.R")
assert_project_root()
check_packages(c("tidyverse", "ggforce", "scales"))
prepare_output_directories()

suppressPackageStartupMessages({
  library(tidyverse)
  library(ggforce)
  library(scales)
})

spatial_data <- read_csv(
  "data/processed/zooplankton_density_epilimnion.csv",
  na = c("", "NA"),
  show_col_types = FALSE
)

prepare_pies <- function(data, maximum_density, scale_factor = 0.04) {
  data %>%
    group_by(Season, Time, Location) %>%
    mutate(total = sum(Abundance, na.rm = TRUE)) %>%
    filter(!is.na(total), total > 0) %>%
    mutate(
      proportion = Abundance / total,
      angle = proportion * 2 * pi,
      radius = sqrt(total / maximum_density) * scale_factor
    ) %>%
    group_by(Season, Time, Location) %>%
    mutate(
      end = cumsum(angle),
      start = end - angle,
      radius = first(radius),
      x0 = first(Lon),
      y0 = first(Lat)
    ) %>%
    ungroup()
}

maximum_density <- max(spatial_data$Total_density, na.rm = TRUE)
pie_data <- prepare_pies(spatial_data, maximum_density)

size_breaks <- c(500, 1000, 5000, 10000, 20000, 30000)

spatial_plot <- ggplot() +
  geom_arc_bar(
    data = pie_data,
    aes(
      x0 = x0,
      y0 = y0,
      r0 = 0,
      r = radius,
      start = start,
      end = end,
      fill = Order
    ),
    color = "black",
    linewidth = 0.2
  ) +
  geom_point(
    data = pie_data,
    aes(x = x0, y = y0, size = total),
    alpha = 0,
    show.legend = TRUE
  ) +
  coord_fixed(1.3) +
  scale_fill_brewer(palette = "Set1", name = "Zooplankton order") +
  scale_size_continuous(
    name = "Total density (ind/m^3)",
    breaks = size_breaks,
    labels = comma(size_breaks),
    range = c(1.6, 30)
  ) +
  guides(
    size = guide_legend(
      override.aes = list(alpha = 1, fill = "grey70", color = "black")
    )
  ) +
  facet_grid(Time ~ Season) +
  labs(x = "Longitude", y = "Latitude") +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold")
  )

ggsave(
  filename = "outputs/figures/epilimnetic_zooplankton_spatial.pdf",
  plot = spatial_plot,
  width = 14,
  height = 8
)

