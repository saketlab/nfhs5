# Extract calendar year from a DHS century-month code

DHS stores dates as "century-month codes" (CMC): months elapsed since
January 1900. Example CMC variables: `v508` (first cohabitation), `v509`
(marriage), `b3` (child's date of birth).

## Usage

``` r
nfhs5_cmc_year(cmc)
```

## Arguments

- cmc:

  Integer or numeric vector of CMC values.

## Value

Integer vector of calendar years.

## Examples

``` r
nfhs5_cmc_year(1404) # => 2017
#> [1] 2016
nfhs5_cmc_year(NA) # => NA
#> [1] NA
```
