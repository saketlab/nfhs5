# Diverging fill scale centered at a midpoint

Wraps
[`ggplot2::scale_fill_gradient2()`](https://ggplot2.tidyverse.org/reference/scale_gradient.html)
using the three anchor colours from `nfhs5_palettes$diverging`
(blue-white-red). Use for choropleth maps where the colour ramp should
be centred at a specific data value, such as the national mean.

## Usage

``` r
scale_fill_nfhs5_diverging(midpoint = 0, ...)
```

## Arguments

- midpoint:

  Data value mapped to the mid colour (`"#F7F7F7"`). Default `0`.

- ...:

  Passed to
  [`ggplot2::scale_fill_gradient2()`](https://ggplot2.tidyverse.org/reference/scale_gradient.html).

## Value

A ggplot2 scale.

## Details

Unlike
[`scale_fill_nfhs5_c()`](https://saketkc.github.io/nfhs5/reference/scale_fill_nfhs5_c.md),
which wraps
[`scale_fill_gradientn()`](https://ggplot2.tidyverse.org/reference/scale_gradient.html),
this function supports a `midpoint` argument that pins the neutral
colour to a specific data value.

## See also

[`scale_fill_nfhs5_c()`](https://saketkc.github.io/nfhs5/reference/scale_fill_nfhs5_c.md),
[nfhs5_palettes](https://saketkc.github.io/nfhs5/reference/nfhs5_palettes.md)

## Examples

``` r
if (FALSE) { # \dontrun{
national_mean <- mean(state_df$prevalence)

ggplot(map_sf, aes(fill = prevalence)) +
  geom_sf(colour = "white", linewidth = 0.25) +
  scale_fill_nfhs5_diverging(
    midpoint = national_mean,
    name     = "% prevalence",
    na.value = "grey85",
    labels   = scales::label_number(suffix = "%")
  )
} # }
```
