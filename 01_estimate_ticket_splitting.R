# Written by Codex

# Packages ----
library(arrow)
library(haven)
library(lme4)
library(tidyverse)

# Data ----
survey_data_raw <- read_feather("data/cumulative_2006-2024.feather")
candidate_data_raw <- read_dta("data/candidates_2006-2024.dta")

presidential_years <- c(2008, 2012, 2016, 2020, 2024)

# Candidate data ----
# inc >= 1 includes regular and special-election incumbents.
candidate_data <- candidate_data_raw |>
  filter(office == "H", year %in% presidential_years) |>
  mutate(cd = glue::glue("{state}-{str_pad(dist, 2, pad = '0')}")) |>
  group_by(year, cd) |>
  summarize(
    contested = any(party == "D") & any(party == "R"),
    inc_d = any(party == "D" & inc >= 1),
    inc_r = any(party == "R" & inc >= 1),
    .groups = "drop"
  )

# Analysis data ----
analysis_data_base <- survey_data_raw |>
  filter(year %in% presidential_years, !is.na(cd_up)) |>
  mutate(
    president_party = case_when(
      voted_pres_party == "Democratic" ~ "D",
      voted_pres_party == "Republican" ~ "R"
    ),
    house_party = case_when(
      voted_rep_party == "Democratic" ~ "D",
      voted_rep_party == "Republican" ~ "R"
    )
  ) |>
  filter(!is.na(president_party), !is.na(house_party)) |>
  left_join(
    candidate_data,
    by = c("year", "cd_up" = "cd"),
    relationship = "many-to-one"
  ) |>
  mutate(
    split_ticket = as.integer(president_party != house_party),
    target_incumbent = case_when(
      president_party == "R" ~ inc_d,
      president_party == "D" ~ inc_r
    ),
    split_direction = case_when(
      president_party == "R" ~ "R presidential vote → D House vote",
      president_party == "D" ~ "D presidential vote → R House vote"
    ),
    redistricting_era = case_when(
      year <= 2008 ~ "2000s",
      year <= 2020 ~ "2010s",
      year >= 2024 ~ "2020s"
    )
  )

analysis_data <- analysis_data_base |>
  filter(contested %in% TRUE, !is.na(target_incumbent)) |>
  mutate(
    split_direction = factor(
      split_direction,
      levels = c(
        "R presidential vote → D House vote",
        "D presidential vote → R House vote"
      )
    ),
    incumbency_status = if_else(
      target_incumbent,
      "incumbent",
      "nonincumbent"
    ),
    district_party = interaction(
      redistricting_era,
      cd_up,
      president_party,
      drop = TRUE,
      sep = ":"
    ),
    year_party = interaction(
      year,
      president_party,
      drop = TRUE,
      sep = ":"
    ),
    year_incumbency = interaction(
      year,
      incumbency_status,
      drop = TRUE,
      sep = ":"
    )
  )

# Combined partial-pooling model ----
# The district-party effect permits different geographic patterns for RD and DR
# splitting. The other two terms partially pool year-party and
# year-incumbency cells in a single binary-response model.
ticket_model <- glmer(
  split_ticket ~
    1 +
    (1 | district_party) +
    (1 | year_party) +
    (1 | year_incumbency),
  data = analysis_data,
  family = binomial,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

print(summary(ticket_model))

# District estimates ----
raw_estimates <- analysis_data |>
  group_by(
    year,
    cd_up,
    redistricting_era,
    president_party,
    split_direction,
    target_incumbent,
    incumbency_status,
    district_party,
    year_party,
    year_incumbency
  ) |>
  summarize(
    n = n(),
    raw_estimate = mean(split_ticket),
    .groups = "drop"
  )

partially_pooled_estimates <- raw_estimates |>
  mutate(
    model_estimate = predict(
      ticket_model,
      newdata = raw_estimates,
      type = "response",
      re.form = NULL,
      allow.new.levels = FALSE
    )
  )

# Output ----
dir.create("data", showWarnings = FALSE)

final_estimates <- partially_pooled_estimates |>
  mutate(
    split_direction = as.character(split_direction),
    target_incumbent = as.integer(target_incumbent),
    district_party = as.character(district_party),
    year_party = as.character(year_party),
    year_incumbency = as.character(year_incumbency)
  )

write_rds(
  ticket_model,
  "data/ticket_splitting_model.rds",
  compress = "gz"
)
write_dta(
  final_estimates,
  "data/ticket_splitting_estimates.dta",
  version = 14
)
