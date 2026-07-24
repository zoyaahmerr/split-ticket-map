# Written by Codex

# Packages ----
library(fourthirtyfive)
library(haven)
library(patchwork)
library(sf)
library(tidyverse)

# Data ----
ticket_estimates <- read_dta("data/ticket_splitting_estimates.dta") |>
  mutate(
    split_direction = factor(
      split_direction,
      levels = c(
        "R presidential vote → D House vote",
        "D presidential vote → R House vote"
      )
    )
  )

sample_summary <- read_dta("data/ticket_splitting_sample_summary.dta")

presidential_years <- sort(unique(ticket_estimates$year))

national_split_labels <- sample_summary |>
  filter(!is.na(year)) |>
  transmute(
    year = as.character(as.integer(year)),
    label = glue::glue(
      "(Overall: {scales::percent(national_split_share, accuracy = 0.1)})"
    )
  ) |>
  deframe()

# Map data ----
geographic_map_data <- bind_rows(lapply(
  presidential_years,
  \(election_year) {
    load_cd_shps(
      year = election_year + 1L,
      epsg = 5070
    ) |>
      select(cd, geometry) |>
      left_join(
        filter(ticket_estimates, year == election_year),
        by = c("cd" = "cd_up"),
        relationship = "one-to-many"
      ) |>
      mutate(year = as.integer(election_year))
  }
))

hex_map_data <- bind_rows(lapply(
  presidential_years,
  \(election_year) {
    load_shp_hex(year = election_year + 1L) |>
      select(cd, geometry) |>
      left_join(
        filter(ticket_estimates, year == election_year),
        by = c("cd" = "cd_up"),
        relationship = "one-to-many"
      ) |>
      mutate(year = as.integer(election_year))
  }
))

hex_state_boundaries <- hex_map_data |>
  select(year, cd, geometry) |>
  distinct(year, cd, .keep_all = TRUE) |>
  mutate(state = str_sub(cd, 1, 2)) |>
  group_by(year, state) |>
  summarize(
    geometry = st_union(geometry),
    .groups = "drop"
  )

# Map helpers ----
scale_limits <- c(0, 0.25)
scale_breaks <- c(0, 0.025, 0.05, 0.075, 0.10, 0.15, 0.20, 0.25)
scale_labels <- c("0%", "", "5%", "", "10%", "15%", "20%", "25%")
blue_palette <- c("grey96", "#c6dbef", "#6baed6", "#3182bd", "#08519c")
red_palette <- c("#fff5eb", "#fdd0a2", "#fd8d3c", "#e6550d", "#a63603")

make_direction_map <- function(
  map_data,
  direction,
  palette,
  legend_position,
  state_boundaries = NULL,
  facet_labels = NULL,
  facet_text_size = 8,
  facet_text_face = "bold"
) {
  direction_map_data <- map_data |>
    filter(split_direction == direction)

  state_boundary_layer <- if (is.null(state_boundaries)) {
    NULL
  } else {
    geom_sf(
      data = state_boundaries,
      fill = NA,
      color = "black",
      linewidth = 0.1,
      inherit.aes = FALSE
    )
  }

  map_labeller <- if (is.null(facet_labels)) {
    label_value
  } else {
    as_labeller(facet_labels)
  }

  ggplot(direction_map_data, aes(fill = model_estimate)) +
    geom_sf(color = "white", linewidth = 0.05) +
    state_boundary_layer +
    scale_fill_stepsn(
      colors = palette,
      limits = scale_limits,
      breaks = scale_breaks,
      labels = scale_labels,
      oob = scales::squish,
      na.value = "white",
      name = direction,
      guide = guide_coloursteps(
        direction = "horizontal",
        title.position = "left",
        barwidth = 8,
        barheight = 0.4,
        ticks = FALSE,
        even.steps = FALSE
      )
    ) +
    ggh4x::facet_wrap2(
      ~year,
      nrow = 1,
      axes = TRUE,
      remove_labels = "all",
      labeller = map_labeller
    ) +
    coord_sf(
      datum = NA,
      expand = FALSE
    ) +
    theme_void(base_size = 8) +
    theme(
      legend.position = legend_position,
      legend.box.margin = margin(0, 0, 0, 0),
      legend.margin = margin(0, 0, 0, 0),
      legend.title = element_text(
        size = 7,
        face = "bold",
        margin = margin(r = 4)
      ),
      legend.text = element_text(size = 5.5, color = "grey30"),
      panel.spacing.x = grid::unit(0.08, "lines"),
      plot.margin = margin(0, 0, 0, 0),
      strip.text = element_text(
        size = facet_text_size,
        hjust = 0.5,
        face = facet_text_face,
        margin = margin(b = 0)
      )
    )
}

make_combined_map <- function(
  map_data,
  state_boundaries = NULL
) {
  map_rd <- make_direction_map(
    map_data = map_data,
    direction = "R presidential vote → D House vote",
    palette = blue_palette,
    legend_position = "top",
    state_boundaries = state_boundaries
  )
  map_dr <- make_direction_map(
    map_data = map_data,
    direction = "D presidential vote → R House vote",
    palette = red_palette,
    legend_position = "bottom",
    state_boundaries = state_boundaries,
    facet_labels = national_split_labels,
    facet_text_size = 7,
    facet_text_face = "plain"
  )

  map_rd / map_dr
}

# Maps ----
hex_map <- make_combined_map(
  map_data = hex_map_data,
  state_boundaries = hex_state_boundaries
)
geographic_map <- make_combined_map(geographic_map_data)

# Raw versus partially pooled estimates ----
scatter_limit <- max(
  ticket_estimates$raw_estimate,
  ticket_estimates$model_estimate,
  na.rm = TRUE
)

comparison_plot <- ggplot(
  ticket_estimates,
  aes(
    x = raw_estimate,
    y = model_estimate,
    color = split_direction
  )
) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "grey70",
    linewidth = 0.35
  ) +
  geom_point(size = 0.8, alpha = 0.4) +
  scale_color_manual(
    values = c(
      "R presidential vote → D House vote" = "#2171b5",
      "D presidential vote → R House vote" = "#cb181d"
    ),
    guide = guide_legend(
      title = NULL,
      override.aes = list(size = 1.5, alpha = 1)
    )
  ) +
  scale_x_continuous(
    limits = c(0, scatter_limit),
    labels = scales::label_percent(accuracy = 1),
    expand = expansion(mult = c(0, 0.02))
  ) +
  scale_y_continuous(
    limits = c(0, scatter_limit),
    labels = scales::label_percent(accuracy = 1),
    expand = expansion(mult = c(0, 0.02))
  ) +
  coord_equal() +
  labs(
    x = "Raw district estimate",
    y = "Partially pooled estimate"
  ) +
  theme_minimal(base_size = 8) +
  theme(
    legend.position = "top",
    legend.text = element_text(size = 6),
    panel.grid.minor = element_blank(),
    plot.margin = margin(4, 4, 4, 4)
  )

# Output ----
dir.create("maps", showWarnings = FALSE)

ggsave(
  "maps/map_ticket_splitting_hex.png",
  plot = hex_map,
  width = 8,
  height = 3.2,
  dpi = 300
)
ggsave(
  "maps/map_ticket_splitting_geographic.png",
  plot = geographic_map,
  width = 10,
  height = 3.2,
  dpi = 300
)
ggsave(
  "maps/raw_vs_partially_pooled.pdf",
  plot = comparison_plot,
  width = 4,
  height = 4,
  units = "in",
  device = grDevices::cairo_pdf
)
