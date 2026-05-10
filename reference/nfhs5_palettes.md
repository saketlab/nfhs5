# Curated palettes for NFHS-5 visualisations

A named list of character vectors, each a ready-to-use colour ramp.

## Usage

``` r
nfhs5_palettes
```

## Format

A named list of character vectors.

## Value

A named list of character vectors of hex colour codes.

## Details

**Sequential**

|                    |               |                                                  |
|--------------------|---------------|--------------------------------------------------|
| Name               | Stops         | Use                                              |
| `qualitative`      | 8 (Okabe-Ito) | Unordered categories (state, district, religion) |
| `sequential_blue`  | 5             | Continuous variables on a white background       |
| `sequential_warm`  | 5             | Prevalence / risk maps                           |
| `sequential_green` | 5             | Positive outcomes (coverage, access)             |

**Diverging** (all 7-stop ColorBrewer ramps, light midpoint)

|                      |                                  |                              |
|----------------------|----------------------------------|------------------------------|
| Name                 | Colours                          | Best for                     |
| `diverging`          | Blue-white-red (RdBu)            | Generic change-from-baseline |
| `diverging_spectral` | Red-yellow-green-blue (Spectral) | Multi-class divergence       |
| `diverging_rdylbu`   | Red-yellow-blue                  | Temperature / index maps     |
| `diverging_piyg`     | Pink-white-green                 | Binary contrast              |
| `diverging_prgn`     | Purple-white-green               | Binary contrast (alt)        |
| `diverging_brbg`     | Brown-white-teal                 | Land-use / environment       |

Pass any name to
[`scale_fill_nfhs5_c()`](https://saketkc.github.io/nfhs5/reference/scale_fill_nfhs5_c.md)
or
[`scale_colour_nfhs5_c()`](https://saketkc.github.io/nfhs5/reference/scale_colour_nfhs5_c.md),
or a raw character vector of hex colours.

## See also

[nfhs5_colours](https://saketkc.github.io/nfhs5/reference/nfhs5_colours.md),
[`scale_fill_nfhs5()`](https://saketkc.github.io/nfhs5/reference/scale_fill_nfhs5.md),
[`scale_fill_nfhs5_c()`](https://saketkc.github.io/nfhs5/reference/scale_fill_nfhs5_c.md)

## Examples

``` r
nfhs5_palettes$qualitative
#> [1] "#E69F00" "#56B4E9" "#009E73" "#F0E442" "#0072B2" "#D55E00" "#CC79A7"
#> [8] "#000000"
nfhs5_palettes$diverging_spectral
#> [1] "#D53E4F" "#F46D43" "#FDAE61" "#FFFFBF" "#E6F598" "#ABDDA4" "#3288BD"
```
