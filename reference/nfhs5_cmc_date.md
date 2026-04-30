# Convert a DHS century-month code to a Date

Convert a DHS century-month code to a Date

## Usage

``` r
nfhs5_cmc_date(cmc)
```

## Arguments

- cmc:

  Integer or numeric vector of CMC values.

## Value

`Date` vector, set to the first of each month.

## Examples

``` r
nfhs5_cmc_date(1404) # => "2017-12-01"
#> [1] "2016-12-01"
```
