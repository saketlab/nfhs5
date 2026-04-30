# ggplot2 theme for NFHS-5 plots

Built on
[`ggplot2::theme_minimal()`](https://ggplot2.tidyverse.org/reference/ggtheme.html).
Left-aligned bold titles, muted subtitles and captions, light major
gridlines, no minor grid.

## Usage

``` r
theme_nfhs5(base_size = 12, base_family = "Arial")
```

## Arguments

- base_size:

  Base font size in points. Default `12`.

- base_family:

  Base font family. Default `"Arial"`.

## Value

A [ggplot2::theme](https://ggplot2.tidyverse.org/reference/theme.html)
object.

## Examples

``` r
if (FALSE) { # \dontrun{
library(ggplot2)
ggplot(mtcars, aes(wt, mpg)) +
  geom_point() +
  labs(title = "Example") +
  theme_nfhs5()
} # }
```
