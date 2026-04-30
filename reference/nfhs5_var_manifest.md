# Variable manifest: all indicators, ready for embedding

Returns one row per variable with its label and questionnaire section
topic. Use this as the input to a text-embedding and
dimensionality-reduction pipeline. The `topic` column lets you colour an
embedding plot by section without needing to cluster first.

## Usage

``` r
nfhs5_var_manifest(con, table = NULL)
```

## Arguments

- con:

  Connection from
  [`nfhs5_connect()`](https://saketkc.github.io/nfhs5/reference/nfhs5_connect.md).

- table:

  Table name to restrict to, or `NULL` for all tables.

## Value

Tibble with columns `table_name`, `variable`, `variable_label`, `topic`.
`topic` labels come from the NFHS-5 Women's Questionnaire section
headings (verified from the questionnaire PDF). Marriage variables
appear under "Marriage and cohabitation" even though they map to the 5xx
variable range; this is the DHS standard recode convention.

## Details

### Embedding workflow

    library(nfhs5)
    library(uwot)    # umap()
    library(ggplot2)
    library(ggrepel)

    manifest <- nfhs5_var_manifest(con, table = "individual")

    # Compute text embeddings
    # With {rollama} (local Ollama):
    # emb_mat <- rollama::embed_text(manifest$variable_label)
    #
    # With {text} (HuggingFace sentence-transformers):
    # emb_mat <- text::textEmbed(
    #   manifest$variable_label,
    #   model = "sentence-transformers/all-MiniLM-L6-v2"
    # )$texts$variable_label

    # 2-D layout
    coords <- umap(emb_mat, n_neighbors = 15, min_dist = 0.1)

    # Plot coloured by questionnaire section
    manifest |>
      dplyr::mutate(x = coords[, 1], y = coords[, 2]) |>
      ggplot(aes(x, y, colour = topic, label = variable)) +
      geom_point(alpha = 0.6, size = 1.5) +
      ggrepel::geom_text_repel(size = 2, max.overlaps = 30) +
      theme_nfhs5() +
      labs(title = "NFHS-5 variables by questionnaire section", colour = "section")

    # Inspect one section
    manifest |>
      dplyr::filter(topic == "Reproductive history") |>
      dplyr::pull(variable_label)

## Examples

``` r
if (FALSE) { # \dontrun{
manifest <- nfhs5_var_manifest(con)
nrow(manifest) # ~3 000 variables across all tables

# Individual recode only
nfhs5_var_manifest(con, table = "individual")

# Count variables per section
dplyr::count(manifest, topic, sort = TRUE)
} # }
```
