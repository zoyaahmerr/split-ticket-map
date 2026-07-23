# Written by Codex

# Options ----
use_hex <- FALSE # TRUE = hex map; FALSE = geographic congressional district map
use_glmer <- FALSE # TRUE = glmer predictions; FALSE = raw proportions

# Packages ----
library(arrow)
library(fourthirtyfive)
library(ggtext)
library(haven)
library(lme4)
library(patchwork)
library(sf)
library(tidyverse)

options(tigris_use_cache = TRUE)

# Data ----
survey_data_raw <- read_feather("data/cumulative_2006-2024.feather")
candidate_data_raw <- read_dta("data/candidates_2006-2024.dta")

# Hex shapes are available from 2005; both map modes begin in 2008.
presidential_years <- c(2008, 2012, 2016, 2020, 2024)

# Split-ticket proportions ----
if (use_glmer) {
  individual_rd <- survey_data_raw |>
    filter(year %in% presidential_years, !is.na(cd_up)) |>
    mutate(
      president = case_when(
        voted_pres_party == "Democratic" ~ "D",
        voted_pres_party == "Republican" ~ "R"
      ),
      house = case_when(
        voted_rep_party == "Democratic" ~ "D",
        voted_rep_party == "Republican" ~ "R"
      )
    ) |>
    filter(president == "R", !is.na(house)) |>
    mutate(split_rd = as.integer(house == "D"))

  individual_dr <- survey_data_raw |>
    filter(year %in% presidential_years, !is.na(cd_up)) |>
    mutate(
      president = case_when(
        voted_pres_party == "Democratic" ~ "D",
        voted_pres_party == "Republican" ~ "R"
      ),
      house = case_when(
        voted_rep_party == "Democratic" ~ "D",
        voted_rep_party == "Republican" ~ "R"
      )
    ) |>
    filter(president == "D", !is.na(house)) |>
    mutate(split_dr = as.integer(house == "R"))

  model_rd <- glmer(
    split_rd ~ factor(year) + (1 | cd_up),
    data = individual_rd,
    family = binomial
  )
  model_dr <- glmer(
    split_dr ~ factor(year) + (1 | cd_up),
    data = individual_dr,
    family = binomial
  )

  prediction_rd_keys <- individual_rd |>
    distinct(year, cd_up)
  prediction_dr_keys <- individual_dr |>
    distinct(year, cd_up)

  prediction_rd <- prediction_rd_keys |>
    mutate(
      fill_rd = predict(
        model_rd,
        newdata = prediction_rd_keys,
        type = "response",
        re.form = ~(1 | cd_up),
        allow.new.levels = TRUE
      )
    )
  prediction_dr <- prediction_dr_keys |>
    mutate(
      fill_dr = predict(
        model_dr,
        newdata = prediction_dr_keys,
        type = "response",
        re.form = ~(1 | cd_up),
        allow.new.levels = TRUE
      )
    )

  split_data_base <- survey_data_raw |>
    filter(year %in% presidential_years, !is.na(cd_up)) |>
    distinct(year, cd_up) |>
    left_join(
      prediction_rd,
      by = c("year", "cd_up"),
      relationship = "one-to-one"
    ) |>
    left_join(
      prediction_dr,
      by = c("year", "cd_up"),
      relationship = "one-to-one"
    )
} else {
  split_data_base <- survey_data_raw |>
    filter(year %in% presidential_years, !is.na(cd_up)) |>
    mutate(
      president = case_when(
        voted_pres_party == "Democratic" ~ "D",
        voted_pres_party == "Republican" ~ "R"
      ),
      house = case_when(
        voted_rep_party == "Democratic" ~ "D",
        voted_rep_party == "Republican" ~ "R"
      )
    ) |>
    filter(!is.na(president), !is.na(house)) |>
    group_by(year, st, cd_up) |>
    summarize(
      n = n(),
      fill_rd = mean(president == "R" & house == "D") / mean(president == "R"),
      fill_dr = mean(president == "D" & house == "R") / mean(president == "D"),
      .groups = "drop"
    )
}

# Candidate data ----
# inc: 0 = challenger/open seat; 1 = incumbent; 2 = special-election incumbent.
candidate_data <- candidate_data_raw |>
  filter(office == "H") |>
  mutate(cd = glue::glue("{state}-{str_pad(dist, 2, pad = '0')}")) |>
  group_by(year, cd) |>
  summarize(
    contested = any(party == "D") & any(party == "R"),
    inc_d = any(party == "D" & inc >= 1),
    inc_r = any(party == "R" & inc >= 1),
    .groups = "drop"
  )

split_data <- split_data_base |>
  left_join(
    candidate_data,
    by = c("year", "cd_up" = "cd"),
    relationship = "many-to-one"
  ) |>
  mutate(
    fill_rd = if_else(contested, fill_rd, NA_real_),
    fill_dr = if_else(contested, fill_dr, NA_real_)
  )

# Map shapes ----
if (use_hex) {
  # Use the first year of the Congress represented by each election.
  # The 2012 election uses the first post-2010-redistricting Congress.
  hex_years <- c(
    "2008" = 2007L,
    "2012" = 2013L,
    "2016" = 2015L,
    "2020" = 2019L,
    "2024" = 2023L
  )

  map_sf <- bind_rows(lapply(
    presidential_years,
    \(election_year) {
      load_shp_hex(year = hex_years[as.character(election_year)]) |>
        st_transform(4326) |>
        select(cd, geometry) |>
        left_join(
          filter(split_data, year == election_year),
          by = c("cd" = "cd_up"),
          relationship = "one-to-one"
        ) |>
        mutate(year = election_year)
    }
  ))
} else {
  map_sf <- bind_rows(lapply(
    presidential_years,
    \(election_year) {
      load_cd_shps(year = election_year) |>
        left_join(
          filter(split_data, year == election_year),
          by = c("cd" = "cd_up"),
          relationship = "one-to-one"
        ) |>
        mutate(year = election_year)
    }
  ))
}

# Scale parameters ----
scale_breaks <- seq(0, 0.15, by = 0.025)
scale_labels <- scales::label_percent(accuracy = 0.1)
bar_guide <- guide_coloursteps(
  direction = "horizontal",
  title.position = "left",
  barwidth = 10,
  barheight = 0.5,
  ticks = FALSE
)

blue_title <- "Split/Switch: Republican President to <span style='color:#2171b5'>Democratic</span> House, % of Respondents"
red_title <- "Split/Switch: Democratic President to <span style='color:#cb181d'>Republican</span> House, % of Respondents"

# Plot ----
if (use_hex) {
  blue_palette <- c("grey96", "#c6dbef", "#6baed6", "#2171b5", "#084594")
  red_palette <- c("#fff5eb", "#fdd0a2", "#fd8d3c", "#d94801", "#7f2704")

  panels_blue <- wrap_plots(
    lapply(
      presidential_years,
      \(election_year) {
        ggplot(
          filter(map_sf, year == election_year),
          aes(fill = fill_rd)
        ) +
          geom_sf(color = "white", linewidth = 0.1) +
          scale_fill_stepsn(
            colors = blue_palette,
            limits = c(0, 0.15),
            breaks = scale_breaks,
            labels = scale_labels,
            na.value = "white",
            name = blue_title,
            guide = bar_guide
          ) +
          ggtitle(election_year) +
          coord_sf(datum = NA) +
          theme_void(base_size = 8) +
          theme(
            plot.title = element_text(
              size = 8,
              hjust = 0.5,
              face = "bold",
              margin = margin(b = 2)
            ),
            legend.title = element_markdown(
              size = 6,
              hjust = 0.5,
              face = "bold"
            ),
            legend.text = element_text(size = 5.5, color = "grey30")
          )
      }
    ),
    nrow = 1
  ) +
    plot_layout(guides = "collect") &
    theme(
      legend.position = "top",
      plot.margin = margin(0, 2, 0, 2)
    )

  panels_red <- wrap_plots(
    lapply(
      presidential_years,
      \(election_year) {
        ggplot(
          filter(map_sf, year == election_year),
          aes(fill = fill_dr)
        ) +
          geom_sf(color = "white", linewidth = 0.1) +
          scale_fill_stepsn(
            colors = red_palette,
            limits = c(0, 0.15),
            breaks = scale_breaks,
            labels = scale_labels,
            na.value = "white",
            name = red_title,
            guide = bar_guide
          ) +
          ggtitle(election_year) +
          coord_sf(datum = NA) +
          theme_void(base_size = 8) +
          theme(
            plot.title = element_text(
              size = 8,
              hjust = 0.5,
              face = "bold",
              margin = margin(b = 2)
            ),
            legend.title = element_markdown(
              size = 6,
              hjust = 0.5,
              face = "bold"
            ),
            legend.text = element_text(size = 5.5, color = "grey30")
          )
      }
    ),
    nrow = 1
  ) +
    plot_layout(guides = "collect") &
    theme(
      legend.position = "bottom",
      plot.margin = margin(0, 2, 0, 2)
    )
} else {
  panels_blue <- ggplot(map_sf, aes(fill = fill_rd)) +
    geom_sf(color = "white", linewidth = 0.05) +
    scale_fill_fermenter(
      palette = "Blues",
      direction = 1,
      breaks = scale_breaks,
      labels = scale_labels,
      na.value = "white",
      name = blue_title,
      guide = bar_guide
    ) +
    ggh4x::facet_wrap2(
      ~year,
      nrow = 1,
      axes = TRUE,
      remove_labels = "all"
    ) +
    coord_sf(datum = NA) +
    theme_void(base_size = 8) +
    theme(
      legend.position = "top",
      legend.title = element_markdown(size = 6, hjust = 0.5, face = "bold"),
      legend.text = element_text(size = 5.5, color = "grey30"),
      strip.text = element_text(
        size = 8,
        hjust = 0.5,
        face = "bold",
        margin = margin(b = 2)
      )
    )

  panels_red <- ggplot(map_sf, aes(fill = fill_dr)) +
    geom_sf(color = "white", linewidth = 0.05) +
    scale_fill_fermenter(
      palette = "Reds",
      direction = 1,
      breaks = scale_breaks,
      labels = scale_labels,
      na.value = "white",
      name = red_title,
      guide = bar_guide
    ) +
    ggh4x::facet_wrap2(
      ~year,
      nrow = 1,
      axes = TRUE,
      remove_labels = "all"
    ) +
    coord_sf(datum = NA) +
    theme_void(base_size = 8) +
    theme(
      legend.position = "bottom",
      legend.title = element_markdown(size = 6, hjust = 0.5, face = "bold"),
      legend.text = element_text(size = 5.5, color = "grey30"),
      strip.text = element_text(
        size = 8,
        hjust = 0.5,
        face = "bold",
        margin = margin(b = 2)
      )
    )
}

combined_plot <- panels_blue / panels_red

# Output ----
dir.create("maps", showWarnings = FALSE)

hex_suffix <- if (use_hex) "-hex" else ""
model_suffix <- if (use_glmer) "-glmer" else ""
output_file <- glue::glue(
  "maps/map-cumulative{hex_suffix}{model_suffix}.png"
)

ggsave(
  output_file,
  plot = combined_plot,
  width = if (use_hex) 8 else 10,
  height = if (use_hex) 3.5 else 4,
  dpi = 300
)
