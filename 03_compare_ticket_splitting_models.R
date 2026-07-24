# Written by Codex

# Packages ----
library(haven)
library(lme4)
library(tidyverse)

# Data ----
main_model <- read_rds("data/ticket_splitting_model.rds")
main_estimates_raw <- read_dta("data/ticket_splitting_estimates.dta")
previous_model_data <- model.frame(main_model)

# Previous specification ----
# This recreates the previous model in which party and incumbency entered only
# through their year interactions.
previous_model <- glmer(
  split_ticket ~
    1 +
    (1 | district_party) +
    (1 | year_party) +
    (1 | year_incumbency),
  data = previous_model_data,
  family = binomial(link = "logit"),
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

print(summary(previous_model))
print(isSingular(previous_model, tol = 1e-4))

# Comparison data ----
model_comparison <- main_estimates_raw |>
  mutate(
    previous_model_estimate = predict(
      previous_model,
      newdata = main_estimates_raw,
      type = "response",
      re.form = NULL,
      allow.new.levels = FALSE
    ),
    model_difference = model_estimate - previous_model_estimate,
    absolute_model_difference = abs(model_difference)
  )

comparison_summary <- model_comparison |>
  group_by(split_direction) |>
  summarize(
    n = n(),
    correlation = cor(previous_model_estimate, model_estimate),
    mean_difference = mean(model_difference),
    mean_absolute_difference = mean(absolute_model_difference),
    root_mean_squared_difference = sqrt(mean(model_difference^2)),
    maximum_absolute_difference = max(absolute_model_difference),
    .groups = "drop"
  )

print(comparison_summary)

# Comparison scatterplot ----
comparison_plot_data <- model_comparison |>
  mutate(
    split_direction = factor(
      split_direction,
      levels = c(
        "R presidential vote → D House vote",
        "D presidential vote → R House vote"
      )
    )
  )

comparison_limit <- max(
  model_comparison$previous_model_estimate,
  model_comparison$model_estimate,
  na.rm = TRUE
)

comparison_plot <- ggplot(
  comparison_plot_data,
  aes(
    x = previous_model_estimate,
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
    limits = c(0, comparison_limit),
    labels = scales::label_percent(accuracy = 1),
    expand = expansion(mult = c(0, 0.02))
  ) +
  scale_y_continuous(
    limits = c(0, comparison_limit),
    labels = scales::label_percent(accuracy = 1),
    expand = expansion(mult = c(0, 0.02))
  ) +
  coord_equal() +
  labs(
    x = "Previous interaction-only estimate",
    y = "Incumbency + tenure + presidential vote estimate"
  ) +
  theme_minimal(base_size = 8) +
  theme(
    legend.position = "top",
    legend.text = element_text(size = 6),
    panel.grid.minor = element_blank(),
    plot.margin = margin(4, 4, 4, 4)
  )

# Output ----
dir.create("data", showWarnings = FALSE)
dir.create("maps", showWarnings = FALSE)

write_rds(
  previous_model,
  "data/ticket_splitting_model_previous_specification.rds",
  compress = "gz"
)
write_dta(
  model_comparison,
  "data/ticket_splitting_model_comparison.dta",
  version = 14
)
write_dta(
  comparison_summary,
  "data/ticket_splitting_model_comparison_summary.dta",
  version = 14
)
ggsave(
  "maps/previous_vs_main_model.pdf",
  plot = comparison_plot,
  width = 4,
  height = 4,
  units = "in",
  device = grDevices::cairo_pdf
)
