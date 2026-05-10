# Build a codebook tibble

Returns one row per variable with its label and value labels collapsed
into a readable string. Use `table` to restrict to one table; omit for
all tables.

## Usage

``` r
nfhs5_codebook(con, table = NULL, browse = interactive())
```

## Arguments

- con:

  Connection from
  [`nfhs5_connect()`](https://saketkc.github.io/nfhs5/reference/nfhs5_connect.md).

- table:

  Table name, or `NULL` for all tables.

- browse:

  Open the result in the RStudio viewer
  ([`DT::datatable()`](https://rdrr.io/pkg/DT/man/datatable.html)) or
  fall back to [`utils::View()`](https://rdrr.io/r/utils/View.html).
  Default `TRUE` in interactive sessions.

## Value

Tibble with columns `table`, `variable`, `variable_label`, `n_values`,
`value_labels`. `value_labels` is a semicolon-separated string
(`"1=Urban; 2=Rural"`); empty for continuous or CMC variables.

## Examples

``` r
if (FALSE) { # \dontrun{
# All variables, interactive viewer
nfhs5_codebook(con)

# One table, returned as a tibble
nfhs5_codebook(con, table = "individual", browse = FALSE)

# Search within the result
nfhs5_codebook(con, browse = FALSE) |>
  dplyr::filter(grepl("anemia", variable_label, ignore.case = TRUE))
} # }
```
