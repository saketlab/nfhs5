# Search for variables by keyword

Searches variable labels and names. Returns the variable's table, label,
and which pre-joined view covers it (`join_hint`). Prints a domain tip
if the keyword matches a known topic.

## Usage

``` r
nfhs5_find(con, keyword, table = NULL, fuzzy = FALSE, fuzzy_threshold = 0.75)
```

## Arguments

- con:

  Connection from
  [`nfhs5_connect()`](https://saketkc.github.io/nfhs5/reference/nfhs5_connect.md).

- keyword:

  Case-insensitive string to search.

- table:

  Table name to restrict the search.

- fuzzy:

  If `TRUE`, uses Jaro-Winkler similarity instead of substring matching.
  Results are sorted by similarity score (descending) and include a
  `similarity` column.

- fuzzy_threshold:

  Minimum Jaro-Winkler score to return (0-1). Default `0.75`. Raise to
  tighten, lower to widen.

## Value

Tibble with columns `variable`, `table`, `variable_label`, `join_hint`
(plus `similarity` when `fuzzy = TRUE`).

## Details

Set `fuzzy = TRUE` to match near-spellings using Jaro-Winkler similarity
(powered by DuckDB). Useful for typos or partial words: `"anemea"` still
finds `"anemia level"`.

## Examples

``` r
if (FALSE) { # \dontrun{
nfhs5_find(con, "anemia")
nfhs5_find(con, "anemea", fuzzy = TRUE) # typo still works
nfhs5_find(con, "stuntng", fuzzy = TRUE)
} # }
```
