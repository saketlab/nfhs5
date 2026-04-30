# Continuous colour scale using an NFHS-5 sequential or diverging palette

Continuous colour scale using an NFHS-5 sequential or diverging palette

## Usage

``` r
scale_colour_nfhs5_c(palette = "sequential_blue", ...)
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

## Examples

``` r
if (FALSE) { # \dontrun{
ggplot(df, aes(x, y, colour = value)) +
  geom_point() +
  scale_colour_nfhs5_c("diverging_spectral")
} # }
```
