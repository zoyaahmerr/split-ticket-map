# Split Ticket Map

Congressional-district maps of Republican-to-Democratic (RD) and
Democratic-to-Republican (DR) ticket splitting in the 2008–2024 CCES cumulative
file.

## Scripts

- `01_create-map.R` produces raw proportions or mixed-model predictions. Set
  `use_hex` and `use_glmer` at the top of the script to choose the map and
  estimate types.
- `02_map-with-cov.R` fits mixed models that control for House candidate
  incumbency as a fixed effect.

## Project directories

- `data/` contains the local CCES and candidate input files.
- `maps/` contains generated PNG maps.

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
the 2012 election uses the first post-2010-redistricting Congress.
