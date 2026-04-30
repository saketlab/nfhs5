# List pre-joined views

SQL views registered at connect time. Each joins two NFHS-5 tables on
`caseid`; no data is copied. Returns `character(0)` if a source table
was missing at connect.

## Usage

``` r
nfhs5_views(con)
```

## Arguments

- con:

  Connection from
  [`nfhs5_connect()`](https://saketkc.github.io/nfhs5/reference/nfhs5_connect.md).

## Value

Character vector of view names.

## Examples

``` r
if (FALSE) { # \dontrun{
nfhs5_views(con)
# [1] "mother_child"  "mother_birth"  "mother_couple"
#     "hh_individual" "hh_member"
} # }
```
