# Continuous fill scale using an NFHS-5 sequential or diverging palette

Wraps
[`ggplot2::scale_fill_gradientn()`](https://ggplot2.tidyverse.org/reference/scale_gradient.html).
For choropleth maps and heatmaps.

## Usage

``` r
scale_fill_nfhs5_c(palette = "sequential_blue", ...)
```

## Arguments

- palette:

  Name from
  [nfhs5_palettes](https://saketkc.github.io/nfhs5/reference/nfhs5_palettes.md)
  or a character vector of colours. Default `"sequential_blue"`.
  Diverging options: `"diverging"`, `"diverging_spectral"`,
  `"diverging_rdylbu"`, `"diverging_piyg"`, `"diverging_prgn"`,
  `"diverging_brbg"`.

- ...:

  Passed to
  [`ggplot2::scale_fill_gradientn()`](https://ggplot2.tidyverse.org/reference/scale_gradient.html).

## Value

A ggplot2 scale.

## Details

`palette` takes any name from
[nfhs5_palettes](https://saketkc.github.io/nfhs5/reference/nfhs5_palettes.md)
or a character vector of hex colours.

## See also

[`scale_fill_nfhs5()`](https://saketkc.github.io/nfhs5/reference/scale_fill_nfhs5.md),
[`scale_colour_nfhs5_c()`](https://saketkc.github.io/nfhs5/reference/scale_colour_nfhs5_c.md),
[nfhs5_palettes](https://saketkc.github.io/nfhs5/reference/nfhs5_palettes.md)

## Examples

``` r
if (FALSE) { # \dontrun{
ggplot(map_sf, aes(fill = pct_anemic)) +
  geom_sf() +
  scale_fill_nfhs5_c("sequential_warm")

ggplot(map_sf, aes(fill = change)) +
  geom_sf() +
  scale_fill_nfhs5_c("diverging_spectral", midpoint = 0)

scale_fill_nfhs5_c(c("#ffffff", "#08519C"))
} # }
```
