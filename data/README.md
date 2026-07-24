# Data

The first two scripts generate the large, Git-ignored source inputs:

- `00a_download_cces_cumulative.R` writes
  `cumulative_2006-2024.feather` from version 11.0 of
  [DOI 10.7910/DVN/II2DB6](https://doi.org/10.7910/DVN/II2DB6)
- `00b_download_candidates.R` writes `candidates_2006-2024.dta` from version
  4.1 of
  [DOI 10.7910/DVN/DGDRDT](https://doi.org/10.7910/DVN/DGDRDT)

Both scripts use the `dataverse` R package and verify the downloaded file's MD5
checksum and required columns.

`00c_prepare_model_covariates.R` writes:

- `house_member_tenure.dta`, containing each sitting House member's exact
  service tenure and first-election year at each presidential election
- `house_candidate_tenure.dta`, matching those service records to the
  general-election candidates
- `cd_presidential_vote.dta`, containing Republican and Democratic
  presidential two-party vote shares by congressional district and year

`01_estimate_ticket_splitting.R` also writes:

- `ticket_splitting_model.rds`, containing the fitted mixed model
- `ticket_splitting_estimates.dta`, containing the final district-level table
- `ticket_splitting_sample_summary.dta`, containing model-row imputation,
  uncontested-district exclusion, and validated-voter national ticket-splitting
  statistics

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
