# List raw data tables

One table per Parquet file. For pre-joined views see
[`nfhs5_views()`](https://saketkc.github.io/nfhs5/reference/nfhs5_views.md).

## Usage

``` r
nfhs5_tables(con)
```

## Arguments

- con:

  Connection from
  [`nfhs5_connect()`](https://saketkc.github.io/nfhs5/reference/nfhs5_connect.md).

## Value

Character vector of table names.
