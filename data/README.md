# Data

Place the following local input files in this directory:

- `candidates_2006-2024.dta`
- `cumulative_2006-2024.feather`

`01_estimate_ticket_splitting.R` also writes:

- `ticket_splitting_model.rds`, containing the fitted mixed model
- `ticket_splitting_estimates.dta`, containing the final district-level table

The figure script reads the smaller Stata table rather than loading the fitted
model.

Data files in this directory are ignored by Git. This README is tracked so that
the directory exists in a fresh clone.
