# Birth Month Seasonality: Children and Parents

``` r
library(nfhs5)
library(dplyr)
#> 
#> Attaching package: 'dplyr'
#> The following objects are masked from 'package:stats':
#> 
#>     filter, lag
#> The following objects are masked from 'package:base':
#> 
#>     intersect, setdiff, setequal, union
library(ggplot2)

con <- nfhs5_connect("~/data/nfhs5")
#> ✔ Connected. 8 table(s): births, children, couples, fieldworker, household_member, household, individual, men
```

## Finding the right variables

[`nfhs5_find()`](https://saketkc.github.io/nfhs5/reference/nfhs5_find.md)
searches variable labels across all tables:

``` r
nfhs5_find(con, "date of birth")
#> # A tibble: 95 × 4
#>    variable table    variable_label      join_hint    
#>    <chr>    <chr>    <chr>               <chr>        
#>  1 b3       births   date of birth (cmc) mother_birth 
#>  2 v011     births   date of birth (cmc) mother_birth 
#>  3 b3       children date of birth (cmc) mother_child 
#>  4 v011     children date of birth (cmc) mother_child 
#>  5 b3_01    couples  date of birth (cmc) mother_couple
#>  6 b3_02    couples  date of birth (cmc) mother_couple
#>  7 b3_03    couples  date of birth (cmc) mother_couple
#>  8 b3_04    couples  date of birth (cmc) mother_couple
#>  9 b3_05    couples  date of birth (cmc) mother_couple
#> 10 b3_06    couples  date of birth (cmc) mother_couple
#> # ℹ 85 more rows
```

Three variables matter:

- `b3` in `births` - child’s date of birth
- `v011` in `individual` - mother’s date of birth
- `mv011` in `men` - father’s date of birth

All three are raw CMC integers.
[`nfhs5_val_labels()`](https://saketkc.github.io/nfhs5/reference/nfhs5_val_labels.md)
returns 0 rows for each, so use `nfhs5_cmc_*()` rather than
[`nfhs5_decode()`](https://saketkc.github.io/nfhs5/reference/nfhs5_decode.md).

``` r
nfhs5_val_labels(con, "b3", table = "births") # 0 rows: raw integer
#> # A tibble: 0 × 2
#> # ℹ 2 variables: value <dbl>, label <chr>
nfhs5_val_labels(con, "v011", table = "individual") # 0 rows: raw integer
#> # A tibble: 0 × 2
#> # ℹ 2 variables: value <dbl>, label <chr>
nfhs5_val_labels(con, "mv011", table = "men") # 0 rows: raw integer
#> # A tibble: 0 × 2
#> # ℹ 2 variables: value <dbl>, label <chr>
```

## Collect birth months

`b3`, `v011`, and `mv011` are CMC values. We normalise to percentage
within each group so the three series are comparable despite different
sample sizes (1.27M births, 724K mothers, 102K men).

``` r
month_labels <- c(
  "Jan", "Feb", "Mar", "Apr", "May", "Jun",
  "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"
)

child_months <- nfhs5_domain(con, "births", decode = FALSE) |>
  select(b3) |>
  collect() |>
  mutate(month = nfhs5_cmc_month(b3)) |>
  filter(!is.na(month)) |>
  count(month) |>
  mutate(pct = n / sum(n) * 100, group = "Children")

mother_months <- nfhs5_table(con, "individual") |>
  select(v011) |>
  collect() |>
  mutate(month = nfhs5_cmc_month(v011)) |>
  filter(!is.na(month)) |>
  count(month) |>
  mutate(pct = n / sum(n) * 100, group = "Mothers")

father_months <- nfhs5_table(con, "men") |>
  select(mv011) |>
  collect() |>
  mutate(month = nfhs5_cmc_month(mv011)) |>
  filter(!is.na(month)) |>
  count(month) |>
  mutate(pct = n / sum(n) * 100, group = "Fathers")

births <- bind_rows(child_months, mother_months, father_months) |>
  mutate(
    month_label = factor(month_labels[month], levels = month_labels),
    group       = factor(group, levels = c("Children", "Mothers", "Fathers"))
  )
```

## National seasonality

A uniform distribution would put 8.33 % in every month. The dashed line
marks that baseline.

``` r
ggplot(births, aes(x = month_label, y = pct, colour = group, group = group)) +
  geom_hline(
    yintercept = 100 / 12, linetype = "dashed",
    colour = "#aaaaaa", linewidth = 0.5
  ) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.5, shape = 21, fill = "white", stroke = 1.4) +
  scale_colour_manual(values = nfhs5_colours) +
  scale_y_continuous(
    labels = scales::label_number(suffix = "%"),
    expand = expansion(mult = c(0.04, 0.06))
  ) +
  labs(
    x = NULL,
    y = "Share of births (%)",
    title = "Birth month seasonality, NFHS-5",
    caption = paste0(
      "Source: NFHS-5 (2019-21)  |  ",
      "Children n=", scales::comma(sum(child_months$n)),
      "  Mothers n=", scales::comma(sum(mother_months$n)),
      "  Fathers n=", scales::comma(sum(father_months$n))
    )
  ) +
  theme_nfhs5()
```

![Birth month distribution for children, mothers, and fathers. Dashed
line = uniform 8.33 % (12 equal
months).](birth-month-seasonality_files/figure-html/plot-national-1.png)

Birth month distribution for children, mothers, and fathers. Dashed line
= uniform 8.33 % (12 equal months).

## Deviation from uniform

The seasonal signal is clearer when you plot percentage-point deviation
from 8.33 %.

``` r
uniform <- 100 / 12

ggplot(births, aes(
  x    = month_label,
  y    = pct - uniform,
  fill = pct - uniform > 0
)) +
  geom_col(width = 0.72, show.legend = FALSE) +
  geom_hline(yintercept = 0, linewidth = 0.4, colour = "#333333") +
  facet_wrap(~group, ncol = 1, strip.position = "left") +
  scale_fill_manual(values = c("TRUE" = nfhs5_colours[["Urban"]], "FALSE" = nfhs5_colours[["Mothers"]])) +
  scale_y_continuous(
    labels = scales::label_number(suffix = "%", style_positive = "plus"),
    expand = expansion(mult = c(0.06, 0.06))
  ) +
  labs(
    x       = NULL,
    y       = "pp vs. uniform (8.33%)",
    title   = "Seasonal birth surplus/deficit, NFHS-5",
    caption = "Source: NFHS-5 (2019-21)"
  ) +
  theme_nfhs5() +
  theme(strip.placement = "outside")
```

![Percentage-point deviation from a uniform monthly distribution (8.33
%). Blue bars = surplus months; orange bars = deficit
months.](birth-month-seasonality_files/figure-html/plot-deviation-1.png)

Percentage-point deviation from a uniform monthly distribution (8.33 %).
Blue bars = surplus months; orange bars = deficit months.

## Children’s birth months by state

``` r
state_months <- nfhs5_domain(con, "births", decode = FALSE) |>
  select(v024, b3) |>
  collect() |>
  mutate(month = nfhs5_cmc_month(b3)) |>
  filter(!is.na(month)) |>
  nfhs5_decode(con, v024, table = "individual") |>
  count(v024_label, month) |>
  group_by(v024_label) |>
  mutate(pct = n / sum(n) * 100) |>
  ungroup() |>
  mutate(month_label = factor(month_labels[month], levels = month_labels))

ggplot(state_months, aes(x = month_label, y = v024_label, fill = pct)) +
  geom_tile(colour = "white", linewidth = 0.5) +
  scale_fill_distiller(
    palette = "YlOrRd",
    direction = 1,
    name = "% of state\nbirths",
    labels = scales::label_number(suffix = "%"),
    guide = guide_colourbar(
      barwidth = 0.7,
      barheight = 10,
      ticks.linewidth = 0.4
    )
  ) +
  labs(
    x       = NULL,
    y       = NULL,
    title   = "Children's birth month by state, NFHS-5",
    caption = "Source: NFHS-5 (2019-21)"
  ) +
  theme_nfhs5(base_size = 10) +
  theme(
    axis.text.y     = element_text(size = 8),
    panel.grid      = element_blank(),
    legend.position = "right"
  )
```

![Heatmap of children's monthly births by state. Colour intensity shows
each state's share of births in that month; warmer = more
births.](birth-month-seasonality_files/figure-html/state-heatmap-1.png)

Heatmap of children’s monthly births by state. Colour intensity shows
each state’s share of births in that month; warmer = more births.

``` r
nfhs5_disconnect(con)
```
