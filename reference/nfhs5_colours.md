# Colorblind-safe named colours for NFHS-5 plots

A named character vector drawn from the Wong (2011) colorblind-safe
palette. Names cover the demographic groups and socioeconomic categories
that appear most often in NFHS-5 analyses.

## Usage

``` r
nfhs5_colours
```

## Format

A named character vector.

## Value

A named character vector of hex colour codes.

## Details

Use with `ggplot2::scale_colour_manual(values = nfhs5_colours[...])` or
`ggplot2::scale_fill_manual(values = nfhs5_colours[...])`.

## See also

[nfhs5_palettes](https://saketkc.github.io/nfhs5/reference/nfhs5_palettes.md),
[`scale_fill_nfhs5()`](https://saketkc.github.io/nfhs5/reference/scale_fill_nfhs5.md),
[`scale_colour_nfhs5()`](https://saketkc.github.io/nfhs5/reference/scale_colour_nfhs5.md)

## Examples

``` r
nfhs5_colours["Urban"]
#>     Urban 
#> "#0072B2" 
nfhs5_colours[c("Poorest", "Richest")]
#>   Poorest   Richest 
#> "#1A9850" "#D73027" 
```
