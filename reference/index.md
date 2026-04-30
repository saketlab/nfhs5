# Package index

## Setup

Connect to the NFHS-5 DuckDB + Parquet backend

- [`nfhs5_connect()`](https://saketkc.github.io/nfhs5/reference/nfhs5_connect.md)
  : Connect to the NFHS-5 data directory
- [`nfhs5_disconnect()`](https://saketkc.github.io/nfhs5/reference/nfhs5_disconnect.md)
  : Disconnect from NFHS-5
- [`nfhs5_build()`](https://saketkc.github.io/nfhs5/reference/nfhs5_build.md)
  : Build NFHS-5 Parquet files and labels database from Stata DTA
  sources

## Data Access

Query tables and pre-built analytical domains

- [`nfhs5_table()`](https://saketkc.github.io/nfhs5/reference/nfhs5_table.md)
  : Get a lazy tbl for a table or pre-joined view
- [`nfhs5_tables()`](https://saketkc.github.io/nfhs5/reference/nfhs5_tables.md)
  : List raw data tables
- [`nfhs5_domain()`](https://saketkc.github.io/nfhs5/reference/nfhs5_domain.md)
  : Get a pre-selected variable set for a research domain
- [`nfhs5_domains()`](https://saketkc.github.io/nfhs5/reference/nfhs5_domains.md)
  : List available research domains
- [`nfhs5_views()`](https://saketkc.github.io/nfhs5/reference/nfhs5_views.md)
  : List pre-joined views
- [`nfhs5_cross()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cross.md)
  : Cross-table lazy tbl from variable names

## Variable Discovery

Search and browse variables and value labels

- [`nfhs5_find()`](https://saketkc.github.io/nfhs5/reference/nfhs5_find.md)
  : Search for variables by keyword
- [`nfhs5_search_vars()`](https://saketkc.github.io/nfhs5/reference/nfhs5_search_vars.md)
  : Search variable labels by keyword
- [`nfhs5_codebook()`](https://saketkc.github.io/nfhs5/reference/nfhs5_codebook.md)
  : Build a codebook tibble
- [`nfhs5_render_codebook()`](https://saketkc.github.io/nfhs5/reference/nfhs5_render_codebook.md)
  : Write an HTML codebook file
- [`nfhs5_var_label()`](https://saketkc.github.io/nfhs5/reference/nfhs5_var_label.md)
  : Look up the label for a variable
- [`nfhs5_val_labels()`](https://saketkc.github.io/nfhs5/reference/nfhs5_val_labels.md)
  : Look up value labels for a variable
- [`nfhs5_decode()`](https://saketkc.github.io/nfhs5/reference/nfhs5_decode.md)
  : Decode a numeric variable to its value labels
- [`nfhs5_var_manifest()`](https://saketkc.github.io/nfhs5/reference/nfhs5_var_manifest.md)
  : Variable manifest: all indicators, ready for embedding

## Survey Analysis

Create design-aware survey objects for weighted estimates and models

- [`nfhs5_svydesign()`](https://saketkc.github.io/nfhs5/reference/nfhs5_svydesign.md)
  : Create a survey design from NFHS-5 data

## Geographic Grouping

Group by state or district, attach map geometry

- [`nfhs5_by_state()`](https://saketkc.github.io/nfhs5/reference/nfhs5_by_state.md)
  : Group a tbl by state
- [`nfhs5_by_district()`](https://saketkc.github.io/nfhs5/reference/nfhs5_by_district.md)
  : Group a tbl by district (within state)
- [`nfhs5_attach_geometry()`](https://saketkc.github.io/nfhs5/reference/nfhs5_attach_geometry.md)
  : Attach NFHS-5 geometry to a summarised data frame

## Date Utilities

Convert DHS Century-Month Codes to calendar dates

- [`nfhs5_cmc_year()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cmc_year.md)
  : Extract calendar year from a DHS century-month code
- [`nfhs5_cmc_month()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cmc_month.md)
  : Extract calendar month from a DHS century-month code
- [`nfhs5_cmc_date()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cmc_date.md)
  : Convert a DHS century-month code to a Date

## Birth Sequence Analysis

Tabulate child gender sequences by parity

- [`nfhs5_birth_sequences()`](https://saketkc.github.io/nfhs5/reference/nfhs5_birth_sequences.md)
  : Tabulate child gender sequences by parity

## Visualization

Theme, colour palettes, and ggplot2 scales for NFHS-5 plots

- [`theme_nfhs5()`](https://saketkc.github.io/nfhs5/reference/theme_nfhs5.md)
  : ggplot2 theme for NFHS-5 plots
- [`nfhs5_colours`](https://saketkc.github.io/nfhs5/reference/nfhs5_colours.md)
  : Colorblind-safe named colours for NFHS-5 plots
- [`nfhs5_palettes`](https://saketkc.github.io/nfhs5/reference/nfhs5_palettes.md)
  : Curated palettes for NFHS-5 visualisations
- [`scale_fill_nfhs5()`](https://saketkc.github.io/nfhs5/reference/scale_fill_nfhs5.md)
  : Discrete fill scale using the NFHS-5 qualitative palette
- [`scale_colour_nfhs5()`](https://saketkc.github.io/nfhs5/reference/scale_colour_nfhs5.md)
  : Discrete colour scale using the NFHS-5 qualitative palette
- [`scale_fill_nfhs5_c()`](https://saketkc.github.io/nfhs5/reference/scale_fill_nfhs5_c.md)
  : Continuous fill scale using an NFHS-5 sequential or diverging
  palette
- [`scale_colour_nfhs5_c()`](https://saketkc.github.io/nfhs5/reference/scale_colour_nfhs5_c.md)
  : Continuous colour scale using an NFHS-5 sequential or diverging
  palette
- [`scale_fill_nfhs5_diverging()`](https://saketkc.github.io/nfhs5/reference/scale_fill_nfhs5_diverging.md)
  : Diverging fill scale centered at a midpoint
- [`scale_x_percent()`](https://saketkc.github.io/nfhs5/reference/scale_x_percent.md)
  : Percentage-formatted x axis
- [`scale_y_percent()`](https://saketkc.github.io/nfhs5/reference/scale_y_percent.md)
  : Percentage-formatted y axis
