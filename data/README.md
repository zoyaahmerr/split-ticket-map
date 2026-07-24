# Data

Place the following local input files in this directory:

- `candidates_2006-2024.dta`
- `cumulative_2006-2024.feather`

`00_prepare_model_covariates.R` writes:

- `house_member_tenure.dta`, containing each sitting House member's exact
  service tenure and first-election year at each presidential election
- `house_candidate_tenure.dta`, matching those service records to the
  general-election candidates
- `cd_presidential_vote.dta`, containing Republican and Democratic
  presidential two-party vote shares by congressional district and year

`01_estimate_ticket_splitting.R` also writes:

- `ticket_splitting_model.rds`, containing the fitted mixed model
- `ticket_splitting_estimates.dta`, containing the final district-level table

`03_compare_ticket_splitting_models.R` writes:

- `ticket_splitting_model_previous_specification.rds`, temporarily preserving
  the previous interaction-only mixed model
- `ticket_splitting_model_comparison.dta`, containing district-level estimates
  and differences from both specifications
- `ticket_splitting_model_comparison_summary.dta`, containing comparison
  diagnostics by split-ticket direction

The figure script reads the smaller Stata table rather than loading the fitted
model.

Data files in this directory are ignored by Git. This README is tracked so that
the directory exists in a fresh clone.
