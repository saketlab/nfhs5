# Extract calendar month from a DHS century-month code

Extract calendar month from a DHS century-month code

## Usage

``` r
nfhs5_cmc_month(cmc)
```

## Arguments

- cmc:

  Integer or numeric vector of CMC values.

## Value

Integer vector of months (1 = January, 12 = December).

## Examples

``` r
nfhs5_cmc_month(1404) # => 12 (December)
#> [1] 12
nfhs5_cmc_month(1405) # => 1  (January)
#> [1] 1
```
