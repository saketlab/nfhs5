# Get a pre-selected variable set for a research domain

Returns a tbl with the key variables for a topic area. `decode = TRUE`
(default) collects and adds `_label` columns for factor variables.
`decode = FALSE` returns a lazy `tbl_dbi` for grouped summaries where
you want DuckDB to do the aggregation before collecting.

## Usage

``` r
nfhs5_domain(con, domain, decode = TRUE)
```

## Arguments

- con:

  Connection from
  [`nfhs5_connect()`](https://saketkc.github.io/nfhs5/reference/nfhs5_connect.md).

- domain:

  One of
  [`nfhs5_domains()`](https://saketkc.github.io/nfhs5/reference/nfhs5_domains.md).

- decode:

  If `TRUE`, collects and decodes factor variables. If `FALSE`, returns
  a lazy `tbl_dbi` with raw numeric codes.

## Value

`decode = FALSE`: lazy `tbl_dbi`. `decode = TRUE`: in-memory tibble with
`_label` columns. For grouped summaries, use `decode = FALSE` and call
[`nfhs5_decode()`](https://saketkc.github.io/nfhs5/reference/nfhs5_decode.md)
after [`collect()`](https://dplyr.tidyverse.org/reference/compute.html).

## Details

Every domain includes the three survey design variables (`v005`, `v021`,
`v022`) so you can pass the result directly to
[`nfhs5_svydesign()`](https://saketkc.github.io/nfhs5/reference/nfhs5_svydesign.md).

## Examples

``` r
if (FALSE) { # \dontrun{
# Weighted anemia prevalence
anemia <- nfhs5_domain(con, "anemia", decode = FALSE) |>
  dplyr::filter(v457 %in% 1:4) |>
  dplyr::collect() |>
  dplyr::mutate(anemic = as.integer(v457 < 4L))

design <- nfhs5_svydesign(anemia)
survey::svymean(~anemic, design)

# Stunting rate by mother's anemia status
nfhs5_domain(con, "nutrition", decode = FALSE) |>
  dplyr::filter(!is.na(hw5), !is.na(v457)) |>
  dplyr::group_by(v457) |>
  dplyr::summarise(pct_stunted = mean(as.integer(hw5 < -200L), na.rm = TRUE)) |>
  dplyr::collect() |>
  nfhs5_decode(con, v457, table = "individual")
} # }
```
