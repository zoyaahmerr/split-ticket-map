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

remove_polygon_holes <- function(geometry) {
  geometry_without_holes <- map(
    st_geometry(geometry),
    \(feature) {
      if (inherits(feature, "POLYGON")) {
        st_polygon(list(feature[[1]]))
      } else if (inherits(feature, "MULTIPOLYGON")) {
        st_multipolygon(map(feature, \(polygon) list(polygon[[1]])))
      } else {
        rlang::abort("State boundary geometry must be polygonal.")
      }
    }
  )

  st_sfc(
    geometry_without_holes,
    crs = st_crs(geometry)
  )
}

hex_state_boundaries <- hex_map_data |>
  select(year, cd, geometry) |>
  distinct(year, cd, .keep_all = TRUE) |>
  mutate(state = str_sub(cd, 1, 2)) |>
  group_by(year, state) |>
  summarize(
    geometry = st_union(geometry),
    .groups = "drop"
  ) |>
  mutate(
    geometry = remove_polygon_holes(geometry)
  )

# Map helpers ----
scale_limits <- c(0, 0.15)
scale_breaks <- seq(0, 0.15, by = 0.025)
scale_labels <- scales::label_percent(accuracy = 0.1)
blue_palette <- c("#e8f1f8", "#cfe3f2", "#9ecae1", "#4292c6", "#2171b5")
red_palette <- c("#fce9df", "#fbd2b8", "#fca66b", "#f47735", "#c94d1b")

make_direction_map <- function(
  map_data,
  direction,
  palette,
  state_boundaries = NULL,
  facet_labels = NULL,
  facet_text_size = 10,
  facet_text_face = "bold",
  district_border_color = "white",
  district_border_width = 0.05,
  state_border_width = 0.1
) {
  direction_map_data <- map_data |>
    filter(split_direction == direction)

  legend_title <- if (direction == "R presidential vote → D House vote") {
    "R for President\n→ D for House"
  } else {
    "D for President\n→ R for House"
  }

  state_boundary_layer <- if (is.null(state_boundaries)) {
    NULL
  } else {
    geom_sf(
      data = state_boundaries,
      fill = NA,
      color = "black",
      linewidth = state_border_width,
      linejoin = "round",
      inherit.aes = FALSE
    )
  }

  map_labeller <- if (is.null(facet_labels)) {
    label_value
  } else {
    as_labeller(facet_labels)
  }

  ggplot(direction_map_data, aes(fill = model_estimate)) +
    geom_sf(
      color = district_border_color,
      linewidth = district_border_width,
      linejoin = "round"
    ) +
    state_boundary_layer +
    scale_fill_stepsn(
      colors = palette,
      limits = scale_limits,
      breaks = scale_breaks,
      labels = scale_labels,
      oob = scales::squish,
      na.value = "white",
      name = legend_title,
      guide = guide_coloursteps(
        direction = "vertical",
        title.position = "top",
        label.position = "right",
        barwidth = 0.38,
        barheight = 3.8,
        ticks = FALSE,
        even.steps = TRUE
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
      legend.position = "left",
      legend.justification = "center",
      legend.box.margin = margin(0, 0, 0, 0),
      legend.margin = margin(0, 0, 0, 0),
      legend.title = element_text(
        size = 7.5,
        face = "bold",
        hjust = 0.5,
        margin = margin(b = 3)
      ),
      legend.text = element_text(size = 6.25, color = "grey30"),
      legend.spacing.x = grid::unit(0.05, "lines"),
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
  state_boundaries = NULL,
  district_border_color = "white",
  district_border_width = 0.05,
  state_border_width = 0.1
) {
  map_rd <- make_direction_map(
    map_data = map_data,
    direction = "R presidential vote → D House vote",
    palette = blue_palette,
    state_boundaries = state_boundaries,
    district_border_color = district_border_color,
    district_border_width = district_border_width,
    state_border_width = state_border_width
  )
  map_dr <- make_direction_map(
    map_data = map_data,
    direction = "D presidential vote → R House vote",
    palette = red_palette,
    state_boundaries = state_boundaries,
    facet_labels = national_split_labels,
    facet_text_size = 7.5,
    facet_text_face = "plain",
    district_border_color = district_border_color,
    district_border_width = district_border_width,
    state_border_width = state_border_width
  )

  map_rd / map_dr
}

# Maps ----
hex_map <- make_combined_map(
  map_data = hex_map_data,
  state_boundaries = hex_state_boundaries,
  district_border_color = "grey85",
  district_border_width = 0.03,
  state_border_width = 0.055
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
  "maps/ticketsplit-ests_hex.png",
  plot = hex_map,
  width = 8,
  height = 3,
  dpi = 400
)
ggsave(
  "maps/ticketsplit-ests_geo.png",
  plot = geographic_map,
  width = 10,
  height = 3,
  dpi = 400
)
ggsave(
  "maps/raw_vs_partially_pooled.pdf",
  plot = comparison_plot,
  width = 4,
  height = 4,
  units = "in",
  device = grDevices::cairo_pdf
)
