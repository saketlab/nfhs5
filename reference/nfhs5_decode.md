# Decode a numeric variable to its value labels

Adds a character column next to a coded numeric column in a collected
data frame.

## Usage

``` r
nfhs5_decode(df, con, variable, table, suffix = "_label")
```

## Arguments

- df:

  A collected (in-memory) data frame.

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

`df` with an additional `<variable>_label` column.

## Examples

``` r
if (FALSE) { # \dontrun{
ind_small <- nfhs5_table(con, "individual") |>
  dplyr::select(caseid, v025) |>
  dplyr::collect()

nfhs5_decode(ind_small, con, v025, table = "individual")
} # }
```
