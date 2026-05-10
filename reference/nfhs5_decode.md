# Decode a numeric variable to its value labels

Adds a character column next to a coded numeric column. Works on both
in-memory data frames and lazy `tbl_dbi` objects. When the input is lazy
the decoding is performed as a DuckDB LEFT JOIN (no
[`collect()`](https://dplyr.tidyverse.org/reference/compute.html)
needed).

## Usage

``` r
nfhs5_decode(df, con, variable, table, suffix = "_label")
```

## Arguments

- df:

  A collected data frame **or** a lazy `tbl_dbi` from DuckDB.

- con:

  Connection from
  [`nfhs5_connect()`](https://saketkc.github.io/nfhs5/reference/nfhs5_connect.md).

- variable:

  Unquoted column name to decode.

- table:

  Table name used to look up the correct value labels.

- suffix:

  Suffix appended to the new column name. Default `"_label"`.

## Value

`df` with an additional `<variable>_label` column. If `df` was lazy, the
result is still lazy.

## Examples

``` r
if (FALSE) { # \dontrun{
# In-memory (existing usage)
ind_small <- nfhs5_table(con, "individual") |>
  dplyr::select(caseid, v025) |>
  dplyr::collect()
nfhs5_decode(ind_small, con, v025, table = "individual")

# Lazy (DuckDB-native, no collect needed)
nfhs5_table(con, "individual") |>
  dplyr::select(caseid, v025) |>
  nfhs5_decode(con, v025, table = "individual") |>
  head(5) |>
  dplyr::collect()
} # }
```
