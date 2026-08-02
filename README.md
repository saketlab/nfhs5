# nfhs5

<!-- badges: start -->
[![pkgdown](https://img.shields.io/badge/docs-nfhs5.saketlab.org-blue)](https://nfhs5.saketlab.org)
[![License: MIT](https://img.shields.io/badge/license-MIT-green.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

Query [NFHS-5](https://rchiips.org/nfhs/nfhs5.shtml) (National Family Health Survey, Round 5) unit-level microdata from R using DuckDB and Parquet.


NFHS-5 covers 636,699 households across India's 36 states/UTs and 707 districts, with 1.27 million women, 724,000 children under 5, and 101,000 men interviewed in 2019-21. The raw data ships as Stata DTA files. This package converts them to Parquet, attaches variable and value labels via a small DuckDB metadata database, and exposes the whole thing through a tidy R API.

## Installation

```r
# install.packages("pak")
pak::pak("saketkc/nfhs5")
```

## Data setup

Download the NFHS-5 DTA files from [DHS Program](https://dhsprogram.com/data/dataset_admin/index.cfm) (free registration required), then build the Parquet backend once:

```r
library(nfhs5)

nfhs5_build(
  dta_root   = "~/data/IAIR7EFL",   # folder containing Births/, Children/, etc.
  output_dir = "~/data/nfhs5"
)
```

This writes one Parquet file per table plus `labels.duckdb` to `output_dir`. Takes ~5 minutes; subsequent queries run in seconds.

## Quick start

```r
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

**Tables** are the 8 NFHS-5 recodes (individual, births, children, household, ...). Each is a Parquet file registered as a DuckDB view - queries run lazily until you call `collect()`.

**Pre-joined views** combine tables that are commonly analysed together. Five are registered automatically on connect:

| View | Tables joined |
|---|---|
| `mother_child` | individual + children |
| `mother_birth` | individual + births |
| `mother_couple` | individual + couples |
| `hh_individual` | household + individual |
| `hh_member` | household + household_member |

**Domains** are curated variable sets within a view. Call `nfhs5_domains()` to list them, then `nfhs5_domain(con, "nutrition")` to get a ready-to-analyse tbl.

## Finding variables

```r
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

```r
library(dplyr)

nfhs5_domain(con, "nutrition", decode = FALSE) |>
  nfhs5_by_state() |>
  summarise(pct_stunted = mean(hw5 < -200L, na.rm = TRUE) * 100, n = n()) |>
  collect() |>
  nfhs5_decode(con, v024, table = "individual") |>
  arrange(desc(pct_stunted))
```

### Gender birth sequences

```r
# National parity-2 breakdown: MM / MF / FM / FF
nfhs5_birth_sequences(con) |>
  filter(parity == 2)

# State-level, with decoded state names
nfhs5_birth_sequences(con, by = "state") |>
  filter(parity == 2) |>
  nfhs5_decode(con, v024, table = "individual")
```

### CMC date helpers

DHS stores dates as Century-Month Codes. Convert them after `collect()`:

```r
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

Attach geometry from maps in [bharatviz](https://github.com/saketkc/bharatviz) or your own shapefiles/geojson and plot with `ggplot2::geom_sf()`:

```r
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

## Full question wording

Recode variable labels are abbreviated (Stata caps them at 80 chars). For the **verbatim survey questions** behind the variables, the NFHS-5 questionnaire instruments are bundled and searchable:

```r
nfhs5_question_forms()                 # household / woman / man / biomarker (as available)
nfhs5_questions(form = "woman")        # all woman's-questionnaire questions
nfhs5_questions("drinking water")      # full wording + response codes for a topic
```

Each row gives `question_no`, `question_text`, and coded `response_options`. Question numbers are not a 1:1 key to recode `v###` codes, so search by topic.
## Memory

Queries run in well under 2GB. `nfhs5_connect()` caps DuckDB with
`memory_limit = "1GB"`, gives it a `temp_directory` to spill to, and bounds
`threads`. Filters, joins, `nfhs5_domain()` and every grouped summary therefore
run in a few hundred MB regardless of table size: scanning every table and
every pre-joined view peaks at ~690 MB on the full data.

`nfhs5_build()` sizes each chunk it reads by *cells* rather than rows
(`chunk_bytes`), because the recodes vary enormously in width, and writes
Parquet through **Arrow rather than DuckDB**. DuckDB's Parquet writer allocates
per-column state outside its buffer manager, so on a wide recode it overruns
`memory_limit` no matter how the row group is sized — on NFHS-3's
4347-column recode that COPY peaked at 2.0–2.4GB versus ~0.8GB for Arrow.

Measured build peak: **~2.9 GB**, 14.8 min for the 6482-column `household`
recode alone -- the widest table in the family. NFHS-4 and NFHS-5 are the two
rounds whose builds exceed 2GB at the default `chunk_bytes`; NFHS-1, -2 and -3
all build in ~1.1-1.2GB.

Smaller row groups are the cost of the bounded writer: on this round's widest
recodes the Parquet output grows (roughly 218 MB -> 359 MB) because each row
group compresses independently. Raise `chunk_bytes` to trade memory back for
file size.

`chunk_bytes` (default `300e6`) is the knob: lower it for less memory and a
larger output file, raise it for the reverse. On the widest recode here
(`household`, 6482 columns) `100e6` roughly halves peak memory while roughly
doubling the file.

The one thing no setting can bound is a result you pull into R. `collect()`
materialises into R's heap, and `household` is 636,699 x 6482 — 4,127,082,918 cells, so
collecting it in full needs several GB. Aggregate in DuckDB, or `select()`
the columns you need first:

```r
nfhs5_table(con, "household") |> collect()                 # several GB
nfhs5_table(con, "household") |> nfhs5_by_state() |>
  dplyr::summarise(n = dplyr::n()) |> collect()     # a few hundred MB
```

