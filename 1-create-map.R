# options
use_hex   <- FALSE  # TRUE = hexmap, FALSE = geographic CD map
use_glmer <- FALSE  # TRUE = glmer predictions, FALSE = raw proportions

# load libraries
library(tidyverse)
library(stringr)
library(sf)
library(arrow)
library(haven)
library(scales)
library(patchwork)
library(ggtext)
library(fourthirtyfive)  # devtools::install_github("kuriwaki/fourthirtyfive") to update
library(lme4)
options(tigris_use_cache = TRUE)

# load data
dat  <- read_feather("data/cumulative_2006-2024.feather")
cand <- read_dta("data/candidates_2006-2024.dta")

# hex shapes available from 2005 (shp_hex_2005); both modes go back to 2008
pres_years <- c(2008, 2012, 2016, 2020, 2024)

# split proportions
if (use_glmer) {

  indiv_RD <- dat |>
    filter(year %in% pres_years, !is.na(cd_up)) |>
    mutate(
      pres  = case_when(voted_pres_party == "Democratic" ~ "D",
                        voted_pres_party == "Republican" ~ "R"),
      house = case_when(voted_rep_party  == "Democratic" ~ "D",
                        voted_rep_party  == "Republican" ~ "R")
    ) |>
    filter(pres == "R", !is.na(house)) |>
    mutate(split_RD = as.integer(house == "D"))

  indiv_DR <- dat |>
    filter(year %in% pres_years, !is.na(cd_up)) |>
    mutate(
      pres  = case_when(voted_pres_party == "Democratic" ~ "D",
                        voted_pres_party == "Republican" ~ "R"),
      house = case_when(voted_rep_party  == "Democratic" ~ "D",
                        voted_rep_party  == "Republican" ~ "R")
    ) |>
    filter(pres == "D", !is.na(house)) |>
    mutate(split_DR = as.integer(house == "R"))

  m_RD <- glmer(split_RD ~ factor(year) + (1 | cd_up), data = indiv_RD, family = binomial)
  m_DR <- glmer(split_DR ~ factor(year) + (1 | cd_up), data = indiv_DR, family = binomial)

  pred_RD <- indiv_RD |> distinct(year, cd_up)
  pred_DR <- indiv_DR |> distinct(year, cd_up)
  pred_RD$fill_RD <- predict(m_RD, newdata = pred_RD, type = "response", re.form = ~(1 | cd_up), allow.new.levels = TRUE)
  pred_DR$fill_DR <- predict(m_DR, newdata = pred_DR, type = "response", re.form = ~(1 | cd_up), allow.new.levels = TRUE)

  split_dat <- dat |>
    filter(year %in% pres_years, !is.na(cd_up)) |>
    distinct(year, cd_up) |>
    left_join(pred_RD, by = c("year", "cd_up")) |>
    left_join(pred_DR, by = c("year", "cd_up"))

} else {

  split_dat <- dat |>
    filter(year %in% pres_years, !is.na(cd_up)) |>
    mutate(
      pres  = case_when(voted_pres_party == "Democratic" ~ "D",
                        voted_pres_party == "Republican" ~ "R"),
      house = case_when(voted_rep_party  == "Democratic" ~ "D",
                        voted_rep_party  == "Republican" ~ "R")
    ) |>
    filter(!is.na(pres), !is.na(house)) |>
    group_by(year, st, cd_up) |>
    summarize(
      n       = n(),
      fill_RD = mean(pres == "R" & house == "D") / mean(pres == "R"),
      fill_DR = mean(pres == "D" & house == "R") / mean(pres == "D"),
      .groups = "drop"
    )

}

# uncontested fix + CD-level candidate incumbency
# inc: 0 = challenger/open-seat, 1 = incumbent, 2 = special-election incumbent
cand_fix <- cand |>
  filter(office == "H") |>
  mutate(cd = paste(state, str_pad(dist, 2, pad = "0"), sep = "-")) |>
  group_by(year, cd) |>
  summarize(
    contested = any(party == "D") & any(party == "R"),
    inc_D     = any(party == "D" & inc >= 1),  # D House candidate is (any form of) incumbent
    inc_R     = any(party == "R" & inc >= 1),  # R House candidate is (any form of) incumbent
    .groups   = "drop"
  )

split_dat <- split_dat |>
  left_join(cand_fix, by = c("year", "cd_up" = "cd")) |>
  mutate(
    fill_RD = if_else(contested, fill_RD, NA_real_),
    fill_DR = if_else(contested, fill_DR, NA_real_)
  )

# map shapes
if (use_hex) {
  # election year -> congress first year for the hex shape
  # 2012 uses 2013 (first congress with post-2010 redistricting); others use sitting congress
  hex_year <- c("2008" = 2007L, "2012" = 2013L, "2016" = 2015L, "2020" = 2019L, "2024" = 2023L)
  map_sf <- bind_rows(lapply(pres_years, \(yr)
    left_join(
      load_shp_hex(year = hex_year[as.character(yr)]) |> st_transform(4326) |> select(cd, geometry),
      filter(split_dat, year == yr),
      by = c("cd" = "cd_up")
    ) |> mutate(year = yr)
  ))
} else {
  map_sf <- bind_rows(lapply(pres_years, \(yr)
    left_join(load_cd_shps(year = yr),
              filter(split_dat, year == yr),
              by = c("cd" = "cd_up")) |>
      mutate(year = yr)
  ))
}

# scale parameters
scale_breaks <- seq(0, 0.15, by = 0.025)
scale_labels <- c("0%", "2.5%", "5%", "7.5%", "10%", "12.5%", "15%")
bar_guide    <- guide_coloursteps(direction = "horizontal", title.position = "left",
                                  barwidth = 10, barheight = 0.5, ticks = FALSE)

blue_title <- "Split/Switch: Republican President to <span style='color:#2171b5'>Democratic</span> House, % of Respondents"
red_title  <- "Split/Switch: Democratic President to <span style='color:#cb181d'>Republican</span> House, % of Respondents"

# plot
if (use_hex) {

  blue_pal <- c("grey96", "#c6dbef", "#6baed6", "#2171b5", "#084594")
  red_pal  <- c("#fff5eb", "#fdd0a2", "#fd8d3c", "#d94801", "#7f2704")

  panels_blue <- wrap_plots(lapply(pres_years, \(yr)
    ggplot(filter(map_sf, year == yr), aes(fill = fill_RD)) +
      geom_sf(color = "white", linewidth = 0.1) +
      scale_fill_stepsn(
        colors = blue_pal, limits = c(0, 0.15),
        breaks = scale_breaks, labels = scale_labels,
        na.value = "white", name = blue_title, guide = bar_guide) +
      ggtitle(yr) +
      coord_sf(datum = NA) + theme_void(base_size = 8) +
      theme(plot.title   = element_text(size = 8, hjust = 0.5, face = "bold",
                                        margin = margin(b = 2)),
            legend.title = element_markdown(size = 6, hjust = 0.5, face = "bold"),
            legend.text  = element_text(size = 5.5, color = "grey30"))
  ), nrow = 1) + plot_layout(guides = "collect") &
    theme(legend.position = "top", plot.margin = margin(0, 2, 0, 2))

  panels_red <- wrap_plots(lapply(pres_years, \(yr)
    ggplot(filter(map_sf, year == yr), aes(fill = fill_DR)) +
      geom_sf(color = "white", linewidth = 0.1) +
      scale_fill_stepsn(
        colors = red_pal, limits = c(0, 0.15),
        breaks = scale_breaks, labels = scale_labels,
        na.value = "white", name = red_title, guide = bar_guide) +
      ggtitle(yr) +
      coord_sf(datum = NA) + theme_void(base_size = 8) +
      theme(plot.title   = element_text(size = 8, hjust = 0.5, face = "bold",
                                        margin = margin(b = 2)),
            legend.title = element_markdown(size = 6, hjust = 0.5, face = "bold"),
            legend.text  = element_text(size = 5.5, color = "grey30"))
  ), nrow = 1) + plot_layout(guides = "collect") &
    theme(legend.position = "bottom", plot.margin = margin(0, 2, 0, 2))

} else {

  panels_blue <- ggplot(map_sf, aes(fill = fill_RD)) +
    geom_sf(color = "white", linewidth = 0.05) +
    scale_fill_fermenter(
      palette = "Blues", direction = 1,
      breaks = scale_breaks, labels = scale_labels,
      na.value = "white", name = blue_title, guide = bar_guide) +
    facet_wrap(~year, nrow = 1) +
    coord_sf(datum = NA) + theme_void(base_size = 8) +
    theme(legend.position = "top",
          legend.title = element_markdown(size = 6, hjust = 0.5, face = "bold"),
          legend.text  = element_text(size = 5.5, color = "grey30"),
          strip.text   = element_text(size = 8, hjust = 0.5, face = "bold",
                                      margin = margin(b = 2)))

  panels_red <- ggplot(map_sf, aes(fill = fill_DR)) +
    geom_sf(color = "white", linewidth = 0.05) +
    scale_fill_fermenter(
      palette = "Reds", direction = 1,
      breaks = scale_breaks, labels = scale_labels,
      na.value = "white", name = red_title, guide = bar_guide) +
    facet_wrap(~year, nrow = 1) +
    coord_sf(datum = NA) + theme_void(base_size = 8) +
    theme(legend.position = "bottom",
          legend.title = element_markdown(size = 6, hjust = 0.5, face = "bold"),
          legend.text  = element_text(size = 5.5, color = "grey30"),
          strip.text   = element_text(size = 8, hjust = 0.5, face = "bold",
                                      margin = margin(b = 2)))

}

p <- panels_blue / panels_red

# save
dir.create("maps", showWarnings = FALSE)
out_file <- paste0("maps/map-cumulative",
                   if (use_hex) "-hex" else "",
                   if (use_glmer) "-glmer" else "",
                   ".png")
ggsave(out_file, plot = p,
       width  = if (use_hex) 8 else 10,
       height = if (use_hex) 3.5 else 4,
       dpi = 300)
