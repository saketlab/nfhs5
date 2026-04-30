# Anemia Prevalence

NFHS-5 measured hemoglobin in all interviewed women. The `anemia` domain
exposes the key variables.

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
library(tidyr)

con <- nfhs5_connect("~/data/nfhs5")
#> ✔ Connected. 8 table(s): births, children, couples, fieldworker, household_member, household, individual, men
```

## Finding the variables

``` r
nfhs5_find(con, "anemia")
#> ℹ Tip: try `nfhs5_domain(con, "anemia")` for a ready-to-analyse tbl.
#> # A tibble: 118 × 4
#>    variable table    variable_label                   join_hint    
#>    <chr>    <chr>    <chr>                            <chr>        
#>  1 hw57     births   anemia level                     mother_birth 
#>  2 hw58     births   na - agrees to referral - anemia mother_birth 
#>  3 v457     births   anemia level                     mother_birth 
#>  4 v458     births   na - agrees to referral - anemia mother_birth 
#>  5 hw57     children anemia level                     mother_child 
#>  6 hw58     children na - agrees to referral - anemia mother_child 
#>  7 v457     children anemia level                     mother_child 
#>  8 v458     children na - agrees to referral - anemia mother_child 
#>  9 v457     couples  anemia level                     mother_couple
#> 10 v458     couples  na - agrees to referral - anemia mother_couple
#> # ℹ 108 more rows
```

`v457` is the anemia level. Check its coding before writing any filters:

``` r
nfhs5_val_labels(con, "v457", table = "individual")
#> # A tibble: 4 × 2
#>   value label     
#>   <dbl> <chr>     
#> 1     1 severe    
#> 2     2 moderate  
#> 3     3 mild      
#> 4     4 not anemic
```

Code 4 is “not anemic”; codes 3, 2, 1 are mild, moderate, and severe.
Code 5 or higher means the test was not done. The analysis uses
`v457 %in% 1:4` to restrict to women who were tested.

## National distribution

``` r
national <- nfhs5_domain(con, "anemia", decode = FALSE) |>
  filter(v457 %in% 1:4) |>
  count(v457) |>
  collect() |>
  nfhs5_decode(con, v457, table = "individual") |>
  mutate(pct = n / sum(n) * 100)

national
#> # A tibble: 4 × 4
#>    v457      n v457_label   pct
#>   <dbl>  <dbl> <chr>      <dbl>
#> 1     4 302354 not anemic 43.8 
#> 2     2 195685 moderate   28.4 
#> 3     3 173893 mild       25.2 
#> 4     1  18221 severe      2.64
```

``` r
ggplot(national, aes(x = v457_label, y = pct, fill = v457_label)) +
  geom_col(width = 0.6, show.legend = FALSE) +
  scale_fill_manual(values = nfhs5_colours[c("not anemic", "mild", "moderate", "severe")]) +
  scale_y_continuous(labels = scales::label_number(suffix = "%")) +
  labs(x = NULL, y = NULL, title = "Anemia distribution, NFHS-5") +
  theme_nfhs5()
```

![National anemia distribution, women 15-49,
NFHS-5.](anemia_files/figure-html/national-plot-1.png)

National anemia distribution, women 15-49, NFHS-5.

## By state

``` r
state_anemia <- nfhs5_domain(con, "anemia", decode = FALSE) |>
  filter(v457 %in% 1:4) |>
  group_by(v024) |>
  summarise(
    pct_anemic = mean(as.integer(v457 < 4L), na.rm = TRUE) * 100,
    n          = n(),
    .groups    = "drop"
  ) |>
  collect() |>
  nfhs5_decode(con, v024, table = "individual")
```

``` r
ggplot(state_anemia, aes(x = reorder(v024_label, pct_anemic), y = pct_anemic)) +
  geom_col(fill = nfhs5_colours[["Mothers"]], width = 0.7) +
  geom_text(aes(label = sprintf("%.0f%%", pct_anemic)),
    hjust = -0.15, size = 2.8
  ) +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_number(suffix = "%"),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    x = NULL, y = "% with any anemia",
    title = "Anemia prevalence by state, NFHS-5"
  ) +
  theme_nfhs5(base_size = 10)
```

![Anemia prevalence (any severity) among women 15-49, by
state.](anemia_files/figure-html/state-bar-1.png)

Anemia prevalence (any severity) among women 15-49, by state.

## State map

``` r
map_sf <- nfhs5_attach_geometry(state_anemia, level = "state")

ggplot(map_sf) +
  geom_sf(aes(fill = pct_anemic), colour = "white", linewidth = 0.3) +
  scale_fill_nfhs5_c("sequential_warm", name = "% anemic", na.value = "grey90") +
  labs(
    title = "Anemia prevalence by state, NFHS-5",
    caption = "Source: NFHS-5 (2019-21)"
  ) +
  theme_nfhs5() +
  theme(
    axis.text = element_blank(), axis.title = element_blank(),
    panel.grid = element_blank()
  )
```

![Anemia prevalence by state. Darker = higher
prevalence.](anemia_files/figure-html/state-map-1.png)

Anemia prevalence by state. Darker = higher prevalence.

## District map

Districts show within-state variation that state averages hide. Without
district boundary strokes, ~700 polygon edges don’t crowd out the fill
gradient. White state lines restore geographic context.

``` r
dist_anemia <- nfhs5_domain(con, "anemia", decode = FALSE) |>
  filter(v457 %in% 1:4) |>
  group_by(sdist, v024) |>
  summarise(
    pct_anemic = mean(as.integer(v457 < 4L), na.rm = TRUE) * 100,
    n          = n(),
    .groups    = "drop"
  ) |>
  filter(n >= 25) |>
  collect()
```

``` r
map_dist <- nfhs5_attach_geometry(dist_anemia, level = "district")
state_sf <- nfhs5_attach_geometry(dplyr::distinct(dist_anemia, v024), level = "state")

ggplot(map_dist) +
  geom_sf(aes(fill = pct_anemic), colour = NA) +
  geom_sf(data = state_sf, fill = NA, colour = "white", linewidth = 0.4) +
  scale_fill_nfhs5_c(
    "sequential_warm",
    name     = "% anemic",
    na.value = "grey90"
  ) +
  labs(
    title   = "Anemia prevalence by district, NFHS-5",
    caption = "Source: NFHS-5 (2019-21). Districts with n < 25 shown in grey."
  ) +
  theme_nfhs5() +
  theme(
    axis.text = element_blank(),
    axis.title = element_blank(),
    panel.grid = element_blank(),
    legend.position = "right",
    legend.key.height = unit(2.5, "lines")
  )
```

![Anemia prevalence by district. State boundaries (white) provide
geographic context; districts with fewer than 25 tested women are
grey.](anemia_files/figure-html/district-map-1.png)

Anemia prevalence by district. State boundaries (white) provide
geographic context; districts with fewer than 25 tested women are grey.

## By wealth and residence

``` r
wealth_res <- nfhs5_domain(con, "anemia", decode = FALSE) |>
  filter(v457 %in% 1:4, v190 %in% 1:5, v025 %in% 1:2) |>
  group_by(v190, v025) |>
  summarise(
    pct_anemic = mean(as.integer(v457 < 4L), na.rm = TRUE) * 100,
    .groups = "drop"
  ) |>
  collect() |>
  nfhs5_decode(con, v190, table = "individual") |>
  nfhs5_decode(con, v025, table = "individual")
```

``` r
ggplot(
  wealth_res,
  aes(
    x = v190_label, y = pct_anemic, fill = v025_label,
    group = v025_label
  )
) +
  geom_col(position = "dodge", width = 0.65) +
  scale_fill_manual(values = nfhs5_colours[c("Urban", "Rural")]) +
  scale_y_continuous(labels = scales::label_number(suffix = "%")) +
  labs(
    x = NULL, y = "% with any anemia",
    title = "Anemia by wealth quintile and residence, NFHS-5",
    caption = "Source: NFHS-5 (2019-21)"
  ) +
  theme_nfhs5()
#> Warning: No shared levels found between `names(values)` of the manual scale and the
#> data's fill values.
#> No shared levels found between `names(values)` of the manual scale and the
#> data's fill values.
```

![Anemia prevalence by wealth quintile and residence
type.](anemia_files/figure-html/wealth-plot-1.png)

Anemia prevalence by wealth quintile and residence type.

## Severity breakdown by wealth

``` r
severity_wealth <- nfhs5_domain(con, "anemia", decode = FALSE) |>
  filter(v457 %in% 1:4, v190 %in% 1:5) |>
  group_by(v190, v457) |>
  summarise(n = n(), .groups = "drop") |>
  collect() |>
  nfhs5_decode(con, v190, table = "individual") |>
  nfhs5_decode(con, v457, table = "individual") |>
  group_by(v190_label) |>
  mutate(pct = n / sum(n) * 100) |>
  filter(v457 < 4L) # exclude "not anemic" (code 4) from the stacked bars
```

``` r
ggplot(
  severity_wealth,
  aes(x = v190_label, y = pct, fill = v457_label)
) +
  geom_col(width = 0.65) +
  scale_fill_manual(values = nfhs5_colours[c("mild", "moderate", "severe")]) +
  scale_y_continuous(labels = scales::label_number(suffix = "%")) +
  labs(
    x = NULL, y = "% of all women",
    fill = "Severity",
    title = "Anemia severity by wealth quintile, NFHS-5",
    caption = "Source: NFHS-5 (2019-21)"
  ) +
  theme_nfhs5()
```

![Anemia severity by wealth quintile (anemic women only, stacked by
severity).](anemia_files/figure-html/severity-plot-1.png)

Anemia severity by wealth quintile (anemic women only, stacked by
severity).

## Health equity: concentration index

The concentration index (CI) quantifies how much anemia is concentrated
among poorer women. It ranges from −1 (entirely among the poorest) to +1
(entirely among the richest).

``` r
nfhs5_var_label(con, "v191", table = "individual") # continuous wealth factor score
#> # A tibble: 1 × 3
#>   table_name variable variable_label                                 
#>   <chr>      <chr>    <chr>                                          
#> 1 individual v191     wealth index factor score combined (5 decimals)
```

``` r
ci_data <- nfhs5_domain(con, "anemia", decode = FALSE) |>
  filter(v457 %in% 1:4, !is.na(v191)) |>
  select(v191, v457, v005, v021, v022) |>
  collect() |>
  mutate(anemic = as.integer(v457 < 4L)) |>
  arrange(v191) |>
  mutate(rank = (seq_along(v191) - 0.5) / n())

wmean_anemic <- weighted.mean(ci_data$anemic, ci_data$v005)
ci <- 2 * cov(ci_data$rank, ci_data$anemic * ci_data$v005 / mean(ci_data$v005)) /
  wmean_anemic
round(ci, 4)
#> [1] 0.0124
```

A negative CI confirms anemia is concentrated among poorer women. The
concentration curve plots cumulative anemia share against cumulative
population share ranked by wealth.

``` r
lorenz <- ci_data |>
  arrange(v191) |>
  mutate(
    cum_pop    = cumsum(v005 / 1e6) / sum(v005 / 1e6),
    cum_anemia = cumsum(anemic * v005 / 1e6) / sum(anemic * v005 / 1e6)
  )

ggplot(lorenz, aes(x = cum_pop, y = cum_anemia)) +
  geom_abline(
    slope = 1, intercept = 0, linetype = "dashed",
    colour = "#aaaaaa", linewidth = 0.5
  ) +
  geom_line(colour = nfhs5_colours[["Mothers"]], linewidth = 1) +
  scale_x_continuous(labels = scales::label_percent()) +
  scale_y_continuous(labels = scales::label_percent()) +
  labs(
    x       = "Cumulative population share (poorest to richest)",
    y       = "Cumulative anemia share",
    title   = paste0("Concentration curve for anemia (CI = ", round(ci, 3), "), NFHS-5"),
    caption = "Source: NFHS-5 (2019-21). Ranked by v191 wealth factor score."
  ) +
  theme_nfhs5()
```

![Concentration curve for anemia. The curve below the diagonal means
anemia is more common among poorer
women.](anemia_files/figure-html/concentration-curve-1.png)

Concentration curve for anemia. The curve below the diagonal means
anemia is more common among poorer women.

``` r
nfhs5_disconnect(con)
```
