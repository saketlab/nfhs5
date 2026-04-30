# Look up the label for a variable

Look up the label for a variable

## Usage

``` r
nfhs5_var_label(con, variable, table = NULL)
```

## Arguments

- con:

  Connection from
  [`nfhs5_connect()`](https://saketkc.github.io/nfhs5/reference/nfhs5_connect.md).

- variable:

  Variable name (case-insensitive), e.g. `"v024"`.

- table:

  Optional table name to disambiguate variables that appear in multiple
  tables. If `NULL` returns all matches.

## Value

A tibble with columns `table_name`, `variable`, `variable_label`.

## Examples

``` r
if (FALSE) { # \dontrun{
nfhs5_var_label(con, "v024")
nfhs5_var_label(con, "v024", table = "individual")
} # }
```
