# Split Ticket Map

Congressional-district maps of Republican-to-Democratic (RD) and
Democratic-to-Republican (DR) ticket splitting in the 2008–2024 CCES cumulative
file.

## Scripts

- `00a_download_cces_cumulative.R` downloads the pinned 2006–2024 cumulative
  CCES/CES Feather file from Harvard Dataverse.
- `00b_download_candidates.R` downloads the original 2006–2024 CAGE candidate
  Stata file from Harvard Dataverse.
- `00c_prepare_model_covariates.R` downloads exact House service histories,
  identifies the incumbent candidate in each general election, calculates
  continuous years of House service and first-election years, and assembles
  congressional-district presidential two-party vote shares.
- `01_estimate_ticket_splitting.R` fits one combined binomial mixed model for
  both split-ticket directions. Its fixed effects are target-candidate
  incumbency, continuous log tenure, and the district presidential vote share
  for the target House party. Its random effects are district-party,
  year-party, and year-incumbency. Missing tenure is imputed with the separate
  incumbent or nonincumbent candidate-cell mean. It saves the fitted model as
  an RDS file and the final district estimates as a Stata file.
- `02_create_ticket_splitting_figures.R` reads those estimates and creates the
  hex map, geographic map, and raw-versus-partially-pooled scatterplot.
- `03_compare_ticket_splitting_models.R` recreates the previous
  interaction-only model, saves it temporarily as an RDS file, and compares its
  district estimates with the main specification in a 4-by-4-inch scatterplot
  and Stata tables.

Run the scripts in alphanumeric order. The Dataverse scripts verify pinned
dataset versions and MD5 checksums and leave an existing mismatched file
untouched. The three `00` scripts honor `SPLIT_TICKET_DATA_DIR`, which permits
testing the complete preparation stage in a directory other than `data/`.

## Data sources

The cumulative CCES/CES input is version 11.0 of
[DOI 10.7910/DVN/II2DB6](https://doi.org/10.7910/DVN/II2DB6). Version 11.0 is
pinned because version 12 adds 2025 respondents and changes the source
filename.

The candidate input is version 4.1 of the
[Candidates in American General Elections dataset](https://doi.org/10.7910/DVN/DGDRDT).
The script requests the original Stata file rather than Dataverse's ingested
tab-delimited representation.

The tenure script uses exact House term start and end dates from the
[`unitedstates/congress-legislators`](https://github.com/unitedstates/congress-legislators)
project, keyed by Bioguide ID. This handles special elections and interrupted
service more accurately than treating each Congress as two full years.

Congressional-district presidential vote shares come from the yearly
`cd_info_*` tables in
[`ccesMRPprep`](https://www.shirokuriwaki.com/ccesMRPprep/reference/cd_info.html).
Each election is matched to the congressional-district boundaries used in that
election. Version 0.1.14 or newer is required because that release added 2024
presidential-election results.

## Project directories

- `data/` contains downloaded inputs and generated model files.
- `maps/` contains generated maps and the comparison plot.

The contents of both directories are ignored by Git, apart from their
`README.md` files. This keeps the required directory structure in a fresh clone
without tracking source data or generated output.

## Shapefiles

The
[`fourthirtyfive`](https://github.com/kuriwaki/fourthirtyfive)
package provides `load_cd_shps()` for geographic boundaries and
`load_shp_hex()` for equal-area hex maps:

```r
remotes::install_github("kuriwaki/fourthirtyfive")
```

The scripts select the Congress represented by each election. In particular,
each election uses the district map for the Congress beginning the following
year, including the 2025/119th-Congress map for the 2024 election.
