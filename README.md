# nfhs5 <img src="man/figures/logo.png" align="right" height="139" alt="nfhs5 logo" />

<!-- badges: start -->
[![pkgdown](https://img.shields.io/badge/docs-nfhs5.saketlab.org-blue)](https://nfhs5.saketlab.org)
[![License: MIT](https://img.shields.io/badge/license-MIT-green.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

nfhs5 is an R package for analysis of the unit-level data of the fifth
[National Family Health Survey](https://dhsprogram.com/methodology/survey/survey-display-541.cfm)
of India (NFHS-5, 2019-21). The survey covers all states, union territories
and districts. The package finds variables, decodes value labels, sets up the
survey design, calculates standard indicators and maps results by state and
district.

## Installation

```r
install.packages("nfhs5")
```

## Get the data

The DHS Program gives NFHS-5 only to registered users. Register at the
[DHS Program](https://dhsprogram.com/data/dataset_admin/login_main.cfm),
request the India 2019-21 datasets, and download the Stata files. Then
convert them one time:

```r
library(nfhs5)

nfhs5_build(
  dta_root   = "~/data/NFHS5",   # folder with the DTA files (any layout)
  output_dir = "~/data/nfhs5"
)
```

`vignette("data-preparation")` gives the folder layout and the options.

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

## Ask an AI assistant

AI assistants that support the Model Context Protocol, such as Claude, can
send queries to NFHS-5 through the server at `https://nfhs5.saketlab.org/mcp`.
The server gives only aggregate statistics. It suppresses estimates from
fewer than 25 respondents. `vignette("using-mcp")` gives the setup.

## Memory

Queries run in DuckDB. `nfhs5_connect()` sets a `memory_limit` (1GB by
default) and lets DuckDB write temporary data to disk. Thus summaries and
joins work on a standard laptop.

`nfhs5_build()` needs approximately 4GB of free memory for the widest
recodes, household and individual. With `tagged_na = "drop"`, it needs
approximately 3GB, but it does not record which answers are missing. Keep the
default `chunk_bytes`. On these wide tables, smaller chunks make the build
slower and use more memory.
