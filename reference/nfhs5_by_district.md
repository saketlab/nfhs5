# Group a tbl by district (within state)

Adds `v024` and `sdist` to the grouping. `sdist` values are globally
unique DHS district codes (matching `REGCODE` in the bharatviz GeoJSON),
but `v024` is included so downstream summaries carry the state
identifier.

## Usage

``` r
nfhs5_by_district(tbl)
```

## Arguments

- tbl:

  A lazy `tbl_dbi` or collected data frame.

## Value

The same tbl with `v024` and `sdist` added to the grouping.

## Details

After [`collect()`](https://dplyr.tidyverse.org/reference/compute.html),
decode both:

    |> nfhs5_decode(con, v024,  table = "individual")
    |> nfhs5_decode(con, sdist, table = "individual")

## Examples

``` r
if (FALSE) { # \dontrun{
nfhs5_domain(con, "education", decode = FALSE) |>
  nfhs5_by_district() |>
  dplyr::summarise(
    mean_schooling = mean(v133, na.rm = TRUE),
    n = dplyr::n()
  ) |>
  dplyr::collect() |>
  nfhs5_decode(con, v024, table = "individual") |>
  nfhs5_decode(con, sdist, table = "individual")
} # }
```
