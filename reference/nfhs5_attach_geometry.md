# Attach NFHS-5 geometry to a summarised data frame

Joins state or district boundaries from the
[bharatviz](https://bharatviz.org) GeoJSON files to a data frame
produced by
[`nfhs5_by_state()`](https://saketkc.github.io/nfhs5/reference/nfhs5_by_state.md)
or
[`nfhs5_by_district()`](https://saketkc.github.io/nfhs5/reference/nfhs5_by_district.md).
Returns an `sf` object ready for
[`ggplot2::geom_sf()`](https://ggplot2.tidyverse.org/reference/ggsf.html)
or `tmap`.

## Usage

``` r
nfhs5_attach_geometry(df, level = c("state", "district"), bharatviz_dir = NULL)
```

## Arguments

- df:

  Data frame with a `v024` column (state) or `sdist` column (district).
  Typically the result of a
  [`collect()`](https://dplyr.tidyverse.org/reference/compute.html) +
  [`nfhs5_by_state()`](https://saketkc.github.io/nfhs5/reference/nfhs5_by_state.md)
  or
  [`nfhs5_by_district()`](https://saketkc.github.io/nfhs5/reference/nfhs5_by_district.md)
  pipeline.

- level:

  `"state"` or `"district"`.

- bharatviz_dir:

  Optional path to the root of a local bharatviz clone. Falls back to
  `getOption("nfhs5.bharatviz_dir")`, then to fetching from
  `https://bharatviz.org/`.

## Value

An `sf` data frame: one row per geographic unit, geometry column
attached, columns from `df` added. Units without a match in `df` have
`NA` for the data columns (so every map feature is drawn).

## Details

### Join keys

- state: joins on `v024` (DHS state code, `OTHREGCO` in the GeoJSON).
  Your data frame must contain a `v024` column.

- district: joins on `sdist` (DHS district code, `REGCODE` in the
  GeoJSON). Your data frame must contain an `sdist` column.

### Geometry source

By default the function fetches pre-simplified GeoJSON files from
`https://bharatviz.org/`:

- `India_NFHS5_states_simplified.geojson`

- `India_NFHS5_districts_simplified.geojson`

Pass `bharatviz_dir` (or set `options(nfhs5.bharatviz_dir = ...)`) to
load from a local bharatviz clone instead. Useful for offline use or to
pin a specific version.

## Examples

``` r
if (FALSE) { # \dontrun{
con <- nfhs5_connect("~/data/nfhs5")

# State map of stunting prevalence (GeoJSON fetched from bharatviz.org)
pct_stunted <- nfhs5_domain(con, "nutrition", decode = FALSE) |>
  nfhs5_by_state() |>
  dplyr::summarise(pct_stunted = mean(hw5 < -200L, na.rm = TRUE) * 100) |>
  dplyr::collect()

map_sf <- nfhs5_attach_geometry(pct_stunted, level = "state")

ggplot2::ggplot(map_sf, ggplot2::aes(fill = pct_stunted)) +
  ggplot2::geom_sf(colour = "white", linewidth = 0.3) +
  ggplot2::scale_fill_distiller(palette = "YlOrRd", direction = 1) +
  theme_nfhs5()

# District map
edu_dist <- nfhs5_domain(con, "education", decode = FALSE) |>
  nfhs5_by_district() |>
  dplyr::summarise(mean_schooling = mean(v133, na.rm = TRUE)) |>
  dplyr::collect()

map_sf <- nfhs5_attach_geometry(edu_dist, level = "district")
} # }
```
