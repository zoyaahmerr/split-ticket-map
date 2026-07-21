# split-ticket-map

CD-level maps of ticket splitting (RD and DR) from the CCES cumulative file (2008–2024).

**`1-create-map.R`** — raw proportions or glmer predictions; change `use_hex` and `use_glmer` at the top to change map type (hex vs. geographic CD map and glmer predictions vs. raw proportions).

**`2-map-with-cov.R`** — glmer model controlling for House candidate incumbency as a fixed effect.

Output PNGs are saved to `maps/`.

## `fourthirtyfive`

```r
devtools::install_github("kuriwaki/fourthirtyfive")
```

Provides the CD shapefiles used for plotting: `load_cd_shps(year)` for geographic boundaries and `load_shp_hex(year)` for equal-area hexmaps. The `year` argument maps to the Congress in effect for that election (e.g., 2012 uses the post-2010 redistricting maps).
