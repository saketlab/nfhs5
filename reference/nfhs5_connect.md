# Connect to the NFHS-5 data directory

Opens a DuckDB in-memory connection and registers each Parquet file as a
view, then attaches `labels.duckdb` as a read-only schema named
`labels`.

## Usage

``` r
nfhs5_connect(data_dir = getOption("nfhs5.data_dir"), read_only = TRUE)
```

## Arguments

- data_dir:

  Directory containing `*.parquet` files and `labels.duckdb`. Can be set
  globally via `options(nfhs5.data_dir = "...")`.

- read_only:

  Logical. Default `TRUE`. Passed to
  [`DBI::dbConnect()`](https://dbi.r-dbi.org/reference/dbConnect.html).

## Value

A `DBIConnection` object. Pass to all other `nfhs5_*` functions.

## Examples

``` r
if (FALSE) { # \dontrun{
con <- nfhs5_connect("~/data/nfhs5")
nfhs5_table(con, "individual")
nfhs5_disconnect(con)
} # }
```
