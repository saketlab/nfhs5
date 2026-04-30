# Get a lazy tbl for a table or pre-joined view

Accepts raw data tables (`"individual"`, `"children"`, ...) and
pre-joined views (`"mother_child"`, `"hh_member"`, ...). See
[`nfhs5_tables()`](https://saketkc.github.io/nfhs5/reference/nfhs5_tables.md)
and
[`nfhs5_views()`](https://saketkc.github.io/nfhs5/reference/nfhs5_views.md).

## Usage

``` r
nfhs5_table(con, table)
```

## Arguments

- con:

  Connection from
  [`nfhs5_connect()`](https://saketkc.github.io/nfhs5/reference/nfhs5_connect.md).

- table:

  Table or view name.

## Value

Lazy `tbl_dbi`.

## Examples

``` r
if (FALSE) { # \dontrun{
con <- nfhs5_connect("~/data/nfhs5")

# Raw table
ind <- nfhs5_table(con, "individual")

# Pre-joined view
mc <- nfhs5_table(con, "mother_child")
mc |>
  dplyr::select(caseid, v024, v457, hw5) |>
  dplyr::collect()
} # }
```
