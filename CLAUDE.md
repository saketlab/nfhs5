# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working
with code in this repository.

## Commands

``` r
# Install dependencies
pak::pak(".")        # or: install.packages(".", repos = NULL, type = "source")

# Run all tests
devtools::test()

# Run a single test file
devtools::test(filter = "labels")   # matches tests/testthat/test-labels.R
devtools::test(filter = "connect")

# Document (regenerate NAMESPACE and man/)
devtools::document()

# Check the package
devtools::check()

# Build parquet files from raw DTA sources (one-time setup)
Rscript inst/scripts/build_nfhs5.R \
  --dta_root /path/to/NFHS5 \
  --output_dir ~/data/nfhs5
```

The global option `nfhs5.data_dir` sets the default data directory so
callers can omit it:

``` r
options(nfhs5.data_dir = "~/data/nfhs5")
```

## Architecture

### Data pipeline

The package separates two concerns:

1.  **Build** (`R/build.R`): one-time ETL that reads Stata `.DTA` files
    with
    [`haven::read_dta()`](https://haven.tidyverse.org/reference/read_dta.html),
    writes per-table Parquet files via
    [`arrow::write_parquet()`](https://arrow.apache.org/docs/r/reference/write_parquet.html),
    and persists all variable/value labels to `labels.duckdb`. The 8
    tables are: `births`, `children`, `couples`, `fieldworker`,
    `household`, `household_member`, `individual`, `men`.

2.  **Query** (`R/connect.R`): opens an in-memory DuckDB connection,
    registers each Parquet file as a view, and attaches `labels.duckdb`
    as a read-only schema named `labels`. All label lookups go through
    `labels.meta_variable_labels` and `labels.meta_value_labels`.

### Pre-joined views

`R/joins.R` defines `NFHS5_JOINS`, a static list of five SQL views that
are registered at connect time - no data is copied. Views:
`mother_child`, `mother_birth`, `mother_couple`, `hh_individual`,
`hh_member`. `NFHS5_VIEW_NAMES` is used by
[`nfhs5_tables()`](https://saketkc.github.io/nfhs5/reference/nfhs5_tables.md)
to exclude views from raw-table listings.

### API layers (low to high)

| Layer               | Functions                                                                  | File           |
|---------------------|----------------------------------------------------------------------------|----------------|
| Connection          | `nfhs5_connect`, `nfhs5_disconnect`                                        | `R/connect.R`  |
| Table access        | `nfhs5_table`, `nfhs5_tables`, `nfhs5_views`                               | `R/tables.R`   |
| Label lookup        | `nfhs5_var_label`, `nfhs5_val_labels`, `nfhs5_decode`, `nfhs5_search_vars` | `R/labels.R`   |
| Variable search     | `nfhs5_find`, `nfhs5_cross` (auto-join)                                    | `R/find.R`     |
| Domain shortcut     | `nfhs5_domain`, `nfhs5_domains`                                            | `R/domains.R`  |
| Geographic grouping | `nfhs5_by_state`, `nfhs5_by_district`                                      | `R/utils.R`    |
| Birth analysis      | `nfhs5_birth_sequences`                                                    | `R/utils.R`    |
| CMC date helpers    | `nfhs5_cmc_year`, `nfhs5_cmc_month`, `nfhs5_cmc_date`                      | `R/utils.R`    |
| Codebook            | `nfhs5_codebook`, `nfhs5_render_codebook`                                  | `R/codebook.R` |

### Lazy vs. collected data

Functions return a lazy `tbl_dbi` by default (DuckDB handles
aggregation). Call
[`dplyr::collect()`](https://dplyr.tidyverse.org/reference/compute.html)
before using CMC helpers or
[`nfhs5_decode()`](https://saketkc.github.io/nfhs5/reference/nfhs5_decode.md) -
both operate on in-memory data only. The `decode = TRUE` default on
[`nfhs5_domain()`](https://saketkc.github.io/nfhs5/reference/nfhs5_domain.md)
collects automatically.

### Domain registry

`R/domains.R` contains `NFHS5_DOMAINS`, a curated list mapping domain
names (`"nutrition"`, `"anemia"`, `"births"`, etc.) to a specific
view/table, the variables to SELECT, and the variables that should be
decoded. Adding a new domain means extending this list.

### Variable resolution (`nfhs5_find` / `nfhs5_cross`)

[`nfhs5_find()`](https://saketkc.github.io/nfhs5/reference/nfhs5_find.md)
performs substring or Jaro-Winkler fuzzy search against
`labels.meta_variable_labels` and adds a `join_hint` column showing
which pre-joined views cover the result.
[`nfhs5_cross()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cross.md)
calls `.resolve_view()` to automatically select the correct view for a
set of variables, removing the need to know the join topology.

### Tests

Tests in `tests/testthat/` use lightweight in-memory DuckDB fixtures
rather than real NFHS-5 data. The `labels` schema prefix used in
production queries is not present in test fixtures; tests directly query
the table without the prefix.
