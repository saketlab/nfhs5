# Write an HTML codebook file

Renders the codebook to a self-contained HTML file, grouped by table,
with one section per variable showing its label and value labels.

## Usage

``` r
nfhs5_render_codebook(
  con,
  file = "nfhs5_codebook.html",
  table = NULL,
  open = interactive()
)
```

## Arguments

- con:

  Connection from
  [`nfhs5_connect()`](https://saketkc.github.io/nfhs5/reference/nfhs5_connect.md).

- file:

  Output path. Default `"nfhs5_codebook.html"` in the working directory.

- table:

  Table name to include, or `NULL` for all tables.

- open:

  Open the file in the default browser after writing. Default `TRUE` in
  interactive sessions.

## Value

`file` invisibly.

## Examples

``` r
if (FALSE) { # \dontrun{
nfhs5_render_codebook(con, "~/nfhs5_codebook.html")
nfhs5_render_codebook(con, table = "individual")
} # }
```
