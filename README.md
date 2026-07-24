# Split Ticket Map

![Equal-area hex maps of congressional-district ticket splitting](maps/map_ticket_splitting_hex.png)

![Geographic maps of congressional-district ticket splitting](maps/map_ticket_splitting_geographic.png)

Congressional-district maps of Republican-to-Democratic (RD) and
Democratic-to-Republican (DR) ticket splitting in the 2008–2024 CCES cumulative
file.

## Project scope

- **Modeled sample:** 162,287 CCES respondents in U.S. House general elections
  with both Democratic and Republican candidates, producing 3,877
  district-year-direction estimates.
- **Election years:** 2008, 2012, 2016, 2020, and 2024. The downloadable
  cumulative input covers 2006–2024, but the model uses presidential-election
  years only.
- **Outcome:** `split_ticket` equals one when a respondent voted for one major
  party for president and the other major party for the House.
- **Target candidate:** The House candidate from the party opposite the
  respondent's presidential vote. Candidate covariates are current incumbency
  and `log1p()` years of House service.
- **District covariate:** The target House party's presidential two-party vote
  share, centered at 50% and represented by a three-degree natural spline.
- **Fixed-effect interactions:** Incumbency, tenure, and the presidential-vote
  spline vary by split-ticket direction; the spline also interacts with
  incumbency and tenure.
- **Partial pooling:** Random intercepts are included for district-direction
  within redistricting cycle, year-district-direction, year-direction,
  year-incumbency, and year-direction-incumbency.
- **Geography:** Geographic and equal-area hex congressional-district
  boundaries come from the
  [`fourthirtyfive`](https://github.com/kuriwaki/fourthirtyfive) package. Each
  election uses the district plan for the Congress beginning the following
  year.
- **Model type:** This is a respondent-level binomial mixed model estimated
  with `lme4::glmer()`, not conventional MRP: the repository has no
  poststratification table.
- **Missing covariates:** Missing tenure is replaced with the candidate-cell
  mean calculated separately for incumbents and nonincumbents. The current
  input data require imputation for 0 of 162,287 modeled rows (0.0%).
- **No Democratic–Republican contest:** The model excludes 232 of 2,175
  district-election cells (10.7%) because the House race lacks either a
  Democratic or a Republican candidate. The yearly counts and percentages are
  shown below.
- **Saved outputs:** The fitted model is stored as RDS; district estimates and
  sample/comparison tables are stored as Stata files; the maps are saved as
  PNGs and the comparison plots as 4-by-4-inch PDFs.

| Election | CDs without D–R contest | Share of 435 CDs | Validated national split |
|:---------|------------------------:|-----------------:|-------------------------:|
| 2008 | 55 | 12.6% | 10.9% |
| 2012 | 46 | 10.6% | 8.0% |
| 2016 | 65 | 14.9% | 8.7% |
| 2020 | 28 | 6.4% | 3.6% |
| 2024 | 38 | 8.7% | 3.7% |

The red map facets report each year's national ticket-splitting percentage.
These are descriptive estimates, not model predictions: the script takes the
`weight`-weighted mean among validated general-election voters with major-party
presidential and House votes in districts with both major-party candidates. The
[cumulative CCES guide](https://github.com/kuriwaki/cces_cumulative/blob/main/guide/guide_cumulative_2006-2025.qmd)
documents `weight` as the comparable year-specific weight; `vvweight` begins
later and is not available across all five elections.

The main specification in R syntax is:

```r
lme4::glmer(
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
  control = lme4::glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)
```

The current fit returns optimizer code zero with no convergence message.
`lme4::isSingular()` is nevertheless true because the year-incumbency variance
is estimated at zero after adding year-direction-incumbency; both terms remain
in the specification above.

## Scripts

- `00a_download_cces_cumulative.R` downloads the pinned 2006–2024 cumulative
  CCES/CES Feather file from Harvard Dataverse.
- `00b_download_candidates.R` downloads the original 2006–2024 CAGE candidate
  Stata file from Harvard Dataverse.
- `00c_prepare_model_covariates.R` downloads exact House service histories,
  identifies the incumbent candidate in each general election, calculates
  continuous years of House service and first-election years, and assembles
  congressional-district presidential two-party vote shares.
- `01_estimate_ticket_splitting.R` fits the combined binomial mixed model shown
  above, saves the fitted model as RDS, and saves the district estimates and
  sample statistics as Stata.
- `02_create_ticket_splitting_figures.R` reads those estimates and creates the
  hex map, geographic map, and raw-versus-partially-pooled scatterplot.
- `03_compare_ticket_splitting_models.R` recreates the previous
  interaction-only model, saves it temporarily as an RDS file, and compares its
  district estimates with the main specification in a 4-by-4-inch scatterplot
  and Stata tables.
- `website_footer.html` contains a paste-ready description of the banner
  figure's data, model, and sources.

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
