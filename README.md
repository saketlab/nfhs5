# nfhs5 <img src="man/figures/logo.png" align="right" height="139" alt="nfhs5 logo" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/saketlab/nfhs5/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/saketlab/nfhs5/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://img.shields.io/badge/docs-nfhs5.saketlab.org-blue)](https://nfhs5.saketlab.org)
[![License: MIT](https://img.shields.io/badge/license-MIT-green.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

nfhs5 is an R package for analysis of the unit-level data of the fifth
[National Family Health Survey](https://dhsprogram.com/methodology/survey/survey-display-541.cfm)
of India (NFHS-5, 2019-21). Builds and analyses run on a laptop with 8 GB of
RAM. The survey covers all states, union territories and districts. The package
finds variables, decodes value labels, sets up the survey design, reproduces the
official NFHS-5 Fact Sheets, and maps results by state and district.

## Installation

```r
install.packages("nfhs5")

# Or the development version
pak::pak("saketlab/nfhs5")
```

## Get the data

The DHS Program gives NFHS-5 only to registered users. Register at the
[DHS Program](https://dhsprogram.com/data/dataset_admin/login_main.cfm) and
request the India 2019-21 datasets. Then download and build in one step (or
call `nfhs5_build()` if you already have the Stata DTA files):

```r
library(nfhs5)

# One-time guided DHS login setup inside R (no terminal needed; shared by nfhs1..nfhs5)
setup_dhsrc()

# One-step download (via DHS login) + build to Parquet and labels.duckdb
nfhs5_setup("~/data/nfhs5_dta", "~/data/nfhs5")

# Or if you already downloaded the Stata DTA files manually:
nfhs5_build(
  dta_root   = "~/data/NFHS5",   # folder with the DTA files (any layout)
  output_dir = "~/data/nfhs5"
)

# Inspect what is built
nfhs5_status("~/data/nfhs5")

# Download the official public questionnaire PDFs and India National Fact Sheet (no DHS login needed)
nfhs5_download_questionnaires("~/docs/nfhs5")
nfhs5_download_factsheet("~/docs/nfhs5")
```

All five packages (`nfhs1` through `nfhs5`) share one DHS login file by default,
so you only enter your DHS credentials once. `vignette("data-preparation")`
gives the folder layout and the options.

## New to survey data?

If you know what a mean and a confidence interval are, read
[The NFHS-5 Sample Design and Survey Weights](https://nfhs5.saketlab.org/articles/getting-started.html)
(`vignette("getting-started")`). It uses diagrams to explain strata, clusters,
survey weights and design-based standard errors. It also shows the line of
code for each one.

## Quickstart

Anemia prevalence in women by state, with survey weights, 95% confidence
intervals and a map:

```r
library(nfhs5)
library(dplyr)

con <- nfhs5_connect("~/data/nfhs5")

design <- nfhs5_domain(con, "anemia") |>
  filter(v457 %in% 1:4) |>                # women with a valid test
  collect() |>
  mutate(anemic = nfhs5_anemic(v457)) |>
  nfhs5_svydesign()

by_state <- nfhs5_svyby(design, ~anemic, ~v024) |>
  nfhs5_decode(con, v024, table = "individual")

nfhs5_plot_ranked_bar(by_state, anemic) + scale_y_percent()
nfhs5_plot_map(by_state, anemic, name = "% anaemic")

nfhs5_disconnect(con)
```

## Find variables

Variables have DHS recode names (`v457` is the anemia level of a woman, `hw70`
is the height-for-age z-score of a child). Search their labels:

```r
nfhs5_find(con, "anemia")
nfhs5_find(con, "anemea", fuzzy = TRUE)     # accepts misspellings
nfhs5_val_labels(con, "v457", table = "individual")
nfhs5_codebook(con)                         # all variables, with search
nfhs5_questions("drinking water")           # full questionnaire wording
```

## Command-line interface (CLI)

Install the `nfhs5` command one time from R. The directory must be on your `PATH`:

```r
nfhs5::nfhs5_install_cli("~/.local/bin")
```

Then search indicators, calculate estimates and export tables from a shell:

```bash
# Search indicators and questionnaires offline (no DHS data required)
nfhs5 indicators anemea --fuzzy
nfhs5 explain stunting
nfhs5 questions "drinking water" --limit 5

# Analyses (reads $NFHS5_DATA_DIR or ~/data/nfhs5)
nfhs5 estimate stunting --sort desc --top 10
nfhs5 estimate stunting --level district --state Bihar --top 10
nfhs5 fertility --by state --tfr-only --sort desc --top 10
nfhs5 mortality --by residence --measure IMR,U5MR
nfhs5 summary anemia v457 --by v025 --weighted

# Inspect local variables, value codes, and environment health
nfhs5 vars anemia --limit 10
nfhs5 labels v457 --table individual
nfhs5 state

# Export any command to CSV, TSV, JSON, Parquet, or DuckDB
nfhs5 estimate stunting --out stunting_states.parquet
nfhs5 fertility --by state --out nfhs5_out.duckdb --table fertility

# Download DHS microdata or public PDFs and build Parquet tables
nfhs5 setup ~/data/nfhs5_dta ~/data/nfhs5
nfhs5 questionnaires ~/docs/nfhs5
```

## Other rounds and surveys

[bharatverse](https://bharatverse.saketlab.org) joins nfhs5 with `nfhs1` to `nfhs4`,
the Longitudinal Ageing Study in India and the National Sample Surveys. It tells you which
indicators are comparable. It also pools the NFHS rounds on common state borders:

```r
library(bharatverse)

cons <- connect_nfhs(base_dir = "~/data")
compare_nfhs(cons, indicators = "stunting")

pooled <- pool_nfhs(cons, "nutrition", era = "nfhs1")
nfhs5_svyby(nfhs5_svydesign(pooled), ~stunted, ~round)
disconnect_nfhs(cons)
```

## Ask an AI assistant

AI assistants that support the Model Context Protocol, such as Claude, can
send queries to NFHS-5 through the server at `https://nfhs5.saketlab.org/mcp`.
The server gives only aggregate statistics. It suppresses estimates from
fewer than 25 respondents. `vignette("using-mcp")` gives the setup.

## Memory

- **Queries (`nfhs5_connect()`)** run lazily in DuckDB with
  `memory_limit = "1GB"` and spill to `temp_directory`. Results stay in DuckDB
  until you call `collect()`.
- **Builds (`nfhs5_build()`)** read the Stata files in chunks
  (`chunk_bytes = 1e9`) and stop if the estimate exceeds `max_memory = "6GB"`.
  `tagged_na = "drop"` lowers peak memory. Keep the default `chunk_bytes`: on
  wide tables, small chunks make builds slower.
