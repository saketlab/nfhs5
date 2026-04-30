# Group a tbl by state

Adds `v024` to the grouping of a lazy or in-memory tbl. Call
`nfhs5_decode(con, v024, table = "individual")` after
[`collect()`](https://dplyr.tidyverse.org/reference/compute.html) to add
state name labels.

## Usage

``` r
nfhs5_by_state(tbl)
```

## Arguments

- tbl:

  A lazy `tbl_dbi` or collected data frame.

## Value

The same tbl with `v024` added to the grouping.

## Examples

``` r
if (FALSE) { # \dontrun{
nfhs5_domain(con, "nutrition", decode = FALSE) |>
  nfhs5_by_state() |>
  dplyr::summarise(
    pct_stunted = mean(as.integer(hw5 < -200L), na.rm = TRUE),
    n = dplyr::n()
  ) |>
  dplyr::collect() |>
  nfhs5_decode(con, v024, table = "individual")
} # }
```
