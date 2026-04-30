# Percentage-formatted y axis

Shorthand for
`scale_y_continuous(labels = scales::label_number(suffix = "%"))`. Use
wherever a y axis shows percentages (0-100 scale, not 0-1).

## Usage

``` r
scale_y_percent(...)
```

## Arguments

- ...:

  Passed to
  [`ggplot2::scale_y_continuous()`](https://ggplot2.tidyverse.org/reference/scale_continuous.html).

## Value

A ggplot2 scale.

## See also

[`scale_x_percent()`](https://saketkc.github.io/nfhs5/reference/scale_x_percent.md)

## Examples

``` r
if (FALSE) { # \dontrun{
ggplot(df, aes(rice_pct, diabetes_prev)) +
  geom_point() +
  scale_x_percent() +
  scale_y_percent()
} # }
```
