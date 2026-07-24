# Written by Codex

# Packages ----
library(arrow)
library(haven)
library(lme4)
library(tidyverse)

# Data ----
survey_data_raw <- read_feather("data/cumulative_2006-2024.feather")
candidate_tenure_raw <- read_dta("data/house_candidate_tenure.dta")
cd_presidential_vote_raw <- read_dta("data/cd_presidential_vote.dta")

presidential_years <- c(2008, 2012, 2016, 2020, 2024)

# Helpers ----
max_or_missing <- function(value) {
  if (all(is.na(value))) {
    return(NA_real_)
  }

  max(value, na.rm = TRUE)
}

mean_or_zero <- function(value) {
  if (all(is.na(value))) {
    return(0)
  }

  mean(value, na.rm = TRUE)
}

# Candidate data ----
candidate_data <- candidate_tenure_raw |>
  mutate(cd = glue::glue("{state}-{str_pad(dist, 2, pad = '0')}")) |>
  group_by(year, cd) |>
  summarize(
    contested = any(party == "D") & any(party == "R"),
    inc_d = any(party == "D" & current_incumbent == 1),
    inc_r = any(party == "R" & current_incumbent == 1),
    tenure_d = max_or_missing(house_service_years[party == "D"]),
    tenure_r = max_or_missing(house_service_years[party == "R"]),
    first_elected_year_d = if (
      any(party == "D" & current_incumbent == 1)
    ) {
      max(
        first_elected_year[party == "D" & current_incumbent == 1],
        na.rm = TRUE
      )
    } else {
      NA_real_
    },
    first_elected_year_r = if (
      any(party == "R" & current_incumbent == 1)
    ) {
      max(
        first_elected_year[party == "R" & current_incumbent == 1],
        na.rm = TRUE
      )
    } else {
      NA_real_
    },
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
  left_join(
    cd_presidential_vote_raw,
    by = c("year", "cd_up" = "cd"),
    relationship = "many-to-one"
  ) |>
  mutate(
    split_ticket = as.integer(president_party != house_party),
    target_incumbent = case_when(
      president_party == "R" ~ inc_d,
      president_party == "D" ~ inc_r
    ),
    target_tenure_years = case_when(
      president_party == "R" ~ tenure_d,
      president_party == "D" ~ tenure_r
    ),
    target_first_elected_year = case_when(
      president_party == "R" ~ first_elected_year_d,
      president_party == "D" ~ first_elected_year_r
    ),
    target_pres_share = case_when(
      president_party == "R" ~ dem_pres_two_party_share,
      president_party == "D" ~ rep_pres_two_party_share
    ),
    split_direction = case_when(
      president_party == "R" ~ "R presidential vote → D House vote",
      president_party == "D" ~ "D presidential vote → R House vote"
    ),
    cd_cycle = case_when(
      year <= 2008 ~ "2000s",
      year <= 2020 ~ "2010s",
      year >= 2024 ~ "2020s"
    )
  )

# Tenure imputation ----
# Calculate the means across candidate-district cells rather than weighting
# districts by their number of survey respondents.
tenure_imputation_values <- analysis_data_base |>
  filter(
    contested %in% TRUE,
    !is.na(target_incumbent)
  ) |>
  distinct(
    year,
    cd_up,
    president_party,
    target_incumbent,
    target_tenure_years
  ) |>
  group_by(target_incumbent) |>
  summarize(
    target_tenure_group_mean = mean_or_zero(target_tenure_years),
    .groups = "drop"
  )

analysis_data <- analysis_data_base |>
  filter(
    contested %in% TRUE,
    !is.na(target_incumbent),
    !is.na(target_pres_share)
  ) |>
  left_join(
    tenure_imputation_values,
    by = "target_incumbent",
    relationship = "many-to-one"
  ) |>
  mutate(
    target_tenure_imputed = is.na(target_tenure_years),
    target_tenure_years_imputed = coalesce(
      target_tenure_years,
      target_tenure_group_mean
    ),
    log_target_tenure = log1p(target_tenure_years_imputed),
    target_pres_share_centered = target_pres_share - 0.5,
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
      cd_cycle,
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
# splitting. The fixed effects adjust for whether the target House candidate is
# an incumbent, that candidate's continuous log tenure, and the district's
# presidential vote share for the target candidate's party. The other two
# random effects partially pool year-party and year-incumbency cells.
ticket_model <- glmer(
  split_ticket ~
    target_incumbent +
    log_target_tenure +
    target_pres_share_centered +
    (1 | district_party) +
    (1 | year_party) +
    (1 | year_incumbency),
  data = analysis_data,
  family = binomial(link = "logit"),
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

print(summary(ticket_model))
print(isSingular(ticket_model, tol = 1e-4))

# District estimates ----
raw_estimates <- analysis_data |>
  group_by(
    year,
    cd_up,
    cd_cycle,
    president_party,
    split_direction,
    target_incumbent,
    target_tenure_years,
    target_tenure_group_mean,
    target_tenure_imputed,
    target_tenure_years_imputed,
    target_first_elected_year,
    log_target_tenure,
    target_pres_share,
    target_pres_share_centered,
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
    target_tenure_imputed = as.integer(target_tenure_imputed),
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
