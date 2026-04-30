# Look up value labels for a variable

Look up value labels for a variable

## Usage

``` r
nfhs5_val_labels(con, variable, table = NULL, as_vector = FALSE)
```

## Arguments

- con:

  Connection from
  [`nfhs5_connect()`](https://saketkc.github.io/nfhs5/reference/nfhs5_connect.md).

- variable:

  Variable name (case-insensitive).

- table:

  Optional table name filter.

- as_vector:

  If `TRUE`, returns a named character vector
  (`c("1" = "Urban", "2" = "Rural")`). Useful for quick lookups.

## Value

A tibble with columns `value` and `label`, or a named character vector
if `as_vector = TRUE`.

## Examples

``` r
if (FALSE) { # \dontrun{
nfhs5_val_labels(con, "v025") # tibble
nfhs5_val_labels(con, "v025", as_vector = TRUE) # named vector
} # }
```
