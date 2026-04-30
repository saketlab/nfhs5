# Discrete colour scale using the NFHS-5 qualitative palette

Discrete colour scale using the NFHS-5 qualitative palette

## Usage

``` r
scale_colour_nfhs5(palette = "qualitative", ...)
```

## Arguments

- palette:

  Name from
  [nfhs5_palettes](https://saketkc.github.io/nfhs5/reference/nfhs5_palettes.md)
  or a character vector of colours. Default `"qualitative"`.

- ...:

  Passed to
  [`ggplot2::scale_fill_manual()`](https://ggplot2.tidyverse.org/reference/scale_manual.html).

## Value

A ggplot2 scale.

## Examples

``` r
if (FALSE) { # \dontrun{
ggplot(df, aes(x, y, colour = group)) +
  geom_point() +
  scale_colour_nfhs5()
} # }
```
