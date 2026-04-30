# Cross-table lazy tbl from variable names

Looks up which tables the requested variables live in, picks the correct
pre-joined view, and returns a lazy `tbl` selecting those columns. No
join code required.

## Usage

``` r
nfhs5_cross(con, variables, extra_vars = c("caseid", "v024", "v025"))
```

## Arguments

- con:

  Connection from
  [`nfhs5_connect()`](https://saketkc.github.io/nfhs5/reference/nfhs5_connect.md).

- variables:

  Character vector of variable names (case-insensitive).

- extra_vars:

  Variables always included in the SELECT regardless of lookup (default:
  `caseid`, `v024`, `v025`).

## Value

Lazy `tbl_dbi` selecting the requested columns.

## Examples

``` r
if (FALSE) { # \dontrun{
# Child stunting + mother anemia, auto-joined via mother_child
nfhs5_cross(con, c("hw5", "v457")) |>
  dplyr::filter(!is.na(hw5), !is.na(v457)) |>
  dplyr::collect()

# Add state + residence to the same query
nfhs5_cross(con, c("hw5", "v457", "v024", "v025")) |>
  dplyr::collect()
} # }
```
