# Search variable labels by keyword

Search variable labels by keyword

## Usage

``` r
nfhs5_search_vars(con, pattern, table = NULL)
```

## Arguments

- con:

  Connection from
  [`nfhs5_connect()`](https://saketkc.github.io/nfhs5/reference/nfhs5_connect.md).

- pattern:

  Case-insensitive string to search in variable labels.

- table:

  Optional table name filter.

## Value

A tibble of matching variables.

## Examples

``` r
if (FALSE) { # \dontrun{
nfhs5_search_vars(con, "egg")
nfhs5_search_vars(con, "education", table = "individual")
} # }
```
