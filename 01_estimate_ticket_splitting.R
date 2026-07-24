# Written by Codex

# Packages ----
library(arrow)
library(haven)
library(lme4)
library(tidyverse)

# Data ----
survey_data_raw <- read_feather(
  "data/cumulative_2006-2024.feather",
  col_select = c(
    year,
    cd_up,
    voted_pres_party,
    voted_rep_party,
    weight,
    vv_turnout_gvm
  )
)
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
    two_party_contested = any(party == "D") & any(party == "R"),
    inc_d = any(party == "D" & current_incumbent == 1),
    inc_r = any(party == "R" & current_incumbent == 1),
    tenure_d = max_or_missing(house_service_years[party == "D"]),
    tenure_r = max_or_missing(house_service_years[party == "R"]),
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
    two_party_contested %in% TRUE,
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
    two_party_contested %in% TRUE,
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
    year_district_party = interaction(
      year,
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
    ),
    year_party_incumbency = interaction(
      year,
      president_party,
      incumbency_status,
      drop = TRUE,
      sep = ":"
    )
  )

# Sample statistics ----
candidate_data_presidential <- candidate_data |>
  filter(year %in% presidential_years)

excluded_no_dr_summary_by_year <- candidate_data_presidential |>
  group_by(year) |>
  summarize(
    total_cds = n(),
    no_dr_contest_cds = sum(!two_party_contested),
    no_dr_contest_cd_share = mean(!two_party_contested),
    .groups = "drop"
  )

imputation_summary_by_year <- analysis_data |>
  group_by(year) |>
  summarize(
    model_rows = n(),
    imputed_rows = sum(target_tenure_imputed),
    imputed_row_share = mean(target_tenure_imputed),
    .groups = "drop"
  )

national_split_summary_by_year <- analysis_data_base |>
  # `weight` is comparable across all five elections; `vvweight` begins later.
  filter(
    two_party_contested %in% TRUE,
    vv_turnout_gvm == "Voted",
    !is.na(weight),
    weight > 0
  ) |>
  group_by(year) |>
  summarize(
    validated_rows = n(),
    validated_weight_sum = sum(weight),
    national_split_share = weighted.mean(split_ticket, weight),
    .groups = "drop"
  )

sample_summary_by_year <- excluded_no_dr_summary_by_year |>
  left_join(
    imputation_summary_by_year,
    by = "year",
    relationship = "one-to-one"
  ) |>
  left_join(
    national_split_summary_by_year,
    by = "year",
    relationship = "one-to-one"
  ) |>
  mutate(summary_scope = as.character(year), .before = year)

sample_summary_overall <- tibble(
  summary_scope = "Overall",
  year = NA_integer_,
  total_cds = nrow(candidate_data_presidential),
  no_dr_contest_cds = sum(
    candidate_data_presidential$two_party_contested %in% FALSE
  ),
  no_dr_contest_cd_share = no_dr_contest_cds / total_cds,
  model_rows = nrow(analysis_data),
  imputed_rows = sum(analysis_data$target_tenure_imputed),
  imputed_row_share = imputed_rows / model_rows,
  validated_rows = NA_integer_,
  validated_weight_sum = NA_real_,
  national_split_share = NA_real_
)

sample_summary <- bind_rows(
  sample_summary_overall,
  sample_summary_by_year
)

print(sample_summary)
write_dta(
  sample_summary,
  "data/ticket_splitting_sample_summary.dta",
  version = 14
)

# Combined partial-pooling model ----
# Fixed effects allow incumbency, continuous log tenure, and the nonlinear
# district presidential-vote relationship to vary by split-ticket direction.
# Presidential vote also interacts with incumbency and tenure. Random effects
# distinguish persistent district-party patterns, election-specific
# district-party deviations, and additive and interacted year-party-incumbency
# variation.
ticket_model <- glmer(
  split_ticket ~
    president_party * (
      target_incumbent +
        log_target_tenure +
        splines::ns(target_pres_share_centered, df = 3)
    ) +
    (
      target_incumbent +
        log_target_tenure
    ):splines::ns(target_pres_share_centered, df = 3) +
    (1 | district_party) +
    (1 | year_district_party) +
    (1 | year_party) +
    (1 | year_incumbency) +
    (1 | year_party_incumbency),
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
    log_target_tenure,
    target_pres_share,
    target_pres_share_centered,
    incumbency_status,
    district_party,
    year_district_party,
    year_party,
    year_incumbency,
    year_party_incumbency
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
final_estimates <- partially_pooled_estimates |>
  mutate(
    split_direction = as.character(split_direction),
    target_incumbent = as.integer(target_incumbent),
    target_tenure_imputed = as.integer(target_tenure_imputed),
    district_party = as.character(district_party),
    year_district_party = as.character(year_district_party),
    year_party = as.character(year_party),
    year_incumbency = as.character(year_incumbency),
    year_party_incumbency = as.character(year_party_incumbency)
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
