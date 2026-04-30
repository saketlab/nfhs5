# nfhs5

Query [NFHS-5](https://rchiips.org/nfhs/nfhs5.shtml) (National Family
Health Survey, Round 5) unit-level microdata from R using DuckDB and
Parquet.

NFHS-5 covers 636,699 households across India’s 36 states/UTs and 707
districts, with 1.27 million women, 724,000 children under 5, and
101,000 men interviewed in 2019–21. The raw data ships as Stata DTA
files. This package converts them to Parquet, attaches variable and
value labels via a small DuckDB metadata database, and exposes the whole
thing through a tidy R API.

## Installation

``` r
# install.packages("pak")
pak::pak("saketkc/nfhs5")
```

## Data setup

Download the NFHS-5 DTA files from [DHS
Program](https://dhsprogram.com/data/dataset_admin/index.cfm) (free
registration required), then build the Parquet backend once:

``` r
library(nfhs5)

nfhs5_build(
  dta_root   = "~/data/IAIR7EFL",   # folder containing Births/, Children/, etc.
  output_dir = "~/data/nfhs5"
)
```

This writes one Parquet file per table plus `labels.duckdb` to
`output_dir`. Takes ~5 minutes; subsequent queries run in seconds.

## Quick start

``` r
library(nfhs5)
library(dplyr)

con <- nfhs5_connect("~/data/nfhs5")

# What tables are available?
nfhs5_tables(con)

# Pull the individual recode as a lazy tbl
nfhs5_table(con, "individual")

# Use a curated analytical domain (variables pre-selected, decoded)
nfhs5_domain(con, "nutrition")

nfhs5_disconnect(con)
```

## Core concepts

**Tables** are the 8 NFHS-5 recodes (individual, births, children,
household, …). Each is a Parquet file registered as a DuckDB view —
queries run lazily until you call
[`collect()`](https://dplyr.tidyverse.org/reference/compute.html).

**Pre-joined views** combine tables that are commonly analysed together.
Five are registered automatically on connect:

| View            | Tables joined                |
|-----------------|------------------------------|
| `mother_child`  | individual + children        |
| `mother_birth`  | individual + births          |
| `mother_couple` | individual + couples         |
| `hh_individual` | household + individual       |
| `hh_member`     | household + household_member |

**Domains** are curated variable sets within a view. Call
[`nfhs5_domains()`](https://saketkc.github.io/nfhs5/reference/nfhs5_domains.md)
to list them, then `nfhs5_domain(con, "nutrition")` to get a
ready-to-analyse tbl.

## Finding variables

``` r
# Substring search across all variable labels
nfhs5_find(con, "anemia")

# Fuzzy search (handles typos)
nfhs5_find(con, "anemea", fuzzy = TRUE)

# Browse the full codebook in the RStudio viewer
nfhs5_codebook(con)

# Export to a self-contained HTML file
nfhs5_render_codebook(con, "~/nfhs5_codebook.html")
```

## Analysis examples

### Stunting prevalence by state

``` r
library(dplyr)

nfhs5_domain(con, "nutrition", decode = FALSE) |>
  nfhs5_by_state() |>
  summarise(pct_stunted = mean(hw5 < -200L, na.rm = TRUE) * 100, n = n()) |>
  collect() |>
  nfhs5_decode(con, v024, table = "individual") |>
  arrange(desc(pct_stunted))
```

### Gender birth sequences

``` r
# National parity-2 breakdown: MM / MF / FM / FF
nfhs5_birth_sequences(con) |>
  filter(parity == 2)

# State-level, with decoded state names
nfhs5_birth_sequences(con, by = "state") |>
  filter(parity == 2) |>
  nfhs5_decode(con, v024, table = "individual")
```

### CMC date helpers

DHS stores dates as Century-Month Codes. Convert them after
[`collect()`](https://dplyr.tidyverse.org/reference/compute.html):

``` r
nfhs5_table(con, "births") |>
  select(caseid, b3) |>
  collect() |>
  mutate(
    birth_year  = nfhs5_cmc_year(b3),
    birth_month = nfhs5_cmc_month(b3),
    birth_date  = nfhs5_cmc_date(b3)
  )
```

### District maps

Attach geometry from maps in
[bharatviz](https://github.com/saketkc/bharatviz) or your own
shapefiles/geojson and plot with
[`ggplot2::geom_sf()`](https://ggplot2.tidyverse.org/reference/ggsf.html):

``` r
library(ggplot2)

edu_dist <- nfhs5_domain(con, "education", decode = FALSE) |>
  nfhs5_by_district() |>
  summarise(mean_schooling = mean(v133, na.rm = TRUE)) |>
  collect()

map_sf <- nfhs5_attach_geometry(edu_dist, level = "district")

ggplot(map_sf, aes(fill = mean_schooling)) +
  geom_sf(colour = "white", linewidth = 0.2) +
  scale_fill_distiller(palette = "Blues", direction = 1) +
  theme_nfhs5()
```
