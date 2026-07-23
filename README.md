# Split Ticket Map

Congressional-district maps of Republican-to-Democratic (RD) and
Democratic-to-Republican (DR) ticket splitting in the 2008–2024 CCES cumulative
file.

## Scripts

- `01_estimate_ticket_splitting.R` fits one combined binomial mixed model for
  both split-ticket directions. It includes district-party, year-party, and
  year-incumbency random effects. It saves the fitted model as an RDS file and
  the final district estimates as a Stata file.
- `02_create_ticket_splitting_figures.R` reads those estimates and creates the
  hex map, geographic map, and raw-versus-partially-pooled scatterplot.

Run the scripts in numeric order.

## Project directories

- `data/` contains the local CCES and candidate input files.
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
