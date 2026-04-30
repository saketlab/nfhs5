# Discrete fill scale using the NFHS-5 qualitative palette

Applies the Okabe-Ito colorblind-safe palette to discrete fill
aesthetics. `palette` may be any name in
[nfhs5_palettes](https://saketkc.github.io/nfhs5/reference/nfhs5_palettes.md)
or a raw character vector of hex colours.

## Usage

``` r
scale_fill_nfhs5(palette = "qualitative", ...)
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

## See also

[`scale_colour_nfhs5()`](https://saketkc.github.io/nfhs5/reference/scale_colour_nfhs5.md),
[`scale_fill_nfhs5_c()`](https://saketkc.github.io/nfhs5/reference/scale_fill_nfhs5_c.md),
[nfhs5_palettes](https://saketkc.github.io/nfhs5/reference/nfhs5_palettes.md)

## Examples

``` r
if (FALSE) { # \dontrun{
ggplot(df, aes(x, y, fill = group)) +
  geom_col() +
  scale_fill_nfhs5()
} # }
```
