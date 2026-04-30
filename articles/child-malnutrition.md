# Child malnutrition

NFHS-5 measured height and weight for children under five. The three WHO
anthropometry indices are stored in the `nutrition` domain: stunting
(`hw5`, height-for-age z-score × 100), underweight (`hw8`), and wasting
(`hw11`). Values ≥ 9996 are flagged or missing and must be excluded.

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
library(survey)
#> Loading required package: grid
#> Loading required package: Matrix
#> Loading required package: survival
#> 
#> Attaching package: 'survey'
#> The following object is masked from 'package:graphics':
#> 
#>     dotchart

con <- nfhs5_connect("~/data/nfhs5")
#> ✔ Connected. 8 table(s): births, children, couples, fieldworker, household_member, household, individual, men
```

## Variables

``` r
nfhs5_find(con, "stunting")
#> # A tibble: 0 × 4
#> # ℹ 4 variables: variable <chr>, table <chr>, variable_label <chr>,
#> #   join_hint <chr>
nfhs5_find(con, "wasting")
#> # A tibble: 0 × 4
#> # ℹ 4 variables: variable <chr>, table <chr>, variable_label <chr>,
#> #   join_hint <chr>
nfhs5_var_label(con, "hw5", table = "children") # height-for-age z-score × 100
#> # A tibble: 1 × 3
#>   table_name variable variable_label               
#>   <chr>      <chr>    <chr>                        
#> 1 children   hw5      height/age standard deviation
nfhs5_var_label(con, "hw8", table = "children") # weight-for-age z-score × 100
#> # A tibble: 1 × 3
#>   table_name variable variable_label               
#>   <chr>      <chr>    <chr>                        
#> 1 children   hw8      weight/age standard deviation
nfhs5_var_label(con, "hw11", table = "children") # weight-for-height z-score × 100
#> # A tibble: 1 × 3
#>   table_name variable variable_label                  
#>   <chr>      <chr>    <chr>                           
#> 1 children   hw11     weight/height standard deviation
```

## National prevalence

``` r
nut <- nfhs5_domain(con, "nutrition", decode = FALSE) |>
  filter(hw5 < 9996, hw8 < 9996, hw11 < 9996) |>
  collect() |>
  mutate(
    stunted     = as.integer(hw5 < -200L),
    underweight = as.integer(hw8 < -200L),
    wasted      = as.integer(hw11 < -200L)
  )

design <- nfhs5_svydesign(nut)
svymean(~ stunted + underweight + wasted, design, na.rm = TRUE)
#>                mean     SE
#> stunted     0.30318 0.0017
#> underweight 0.35573 0.0018
#> wasted      0.16947 0.0016
```

A z-score below −2 SD defines each condition. Stunting reflects chronic
undernutrition; wasting reflects acute.

## By state

``` r
state_nut <- nut |>
  group_by(v024) |>
  summarise(
    pct_stunted = weighted.mean(stunted, v005, na.rm = TRUE) * 100,
    pct_wasted  = weighted.mean(wasted, v005, na.rm = TRUE) * 100,
    n           = n(),
    .groups     = "drop"
  ) |>
  nfhs5_decode(con, v024, table = "individual")
```

``` r
ggplot(state_nut, aes(x = reorder(v024_label, pct_stunted), y = pct_stunted)) +
  geom_col(fill = nfhs5_colours[["Rural"]], width = 0.7) +
  geom_text(aes(label = sprintf("%.0f%%", pct_stunted)),
    hjust = -0.1, size = 2.8
  ) +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_number(suffix = "%"),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    x = NULL, y = "% stunted",
    title = "Child stunting by state, NFHS-5",
    caption = "Source: NFHS-5 (2019-21). HAZ < -2 SD."
  ) +
  theme_nfhs5(base_size = 10)
```

![Stunting prevalence (HAZ \< -2 SD) among children under 5, by
state.](child-malnutrition_files/figure-html/state-bar-1.png)

Stunting prevalence (HAZ \< -2 SD) among children under 5, by state.

## District map

``` r
dist_nut <- nut |>
  group_by(sdist, v024) |>
  summarise(
    pct_stunted = weighted.mean(stunted, v005, na.rm = TRUE) * 100,
    n           = n(),
    .groups     = "drop"
  ) |>
  filter(n >= 25)

map_dist <- nfhs5_attach_geometry(dist_nut, level = "district")
state_sf <- nfhs5_attach_geometry(distinct(dist_nut, v024), level = "state")

ggplot(map_dist) +
  geom_sf(aes(fill = pct_stunted), colour = NA) +
  geom_sf(data = state_sf, fill = NA, colour = "white", linewidth = 0.35) +
  scale_fill_nfhs5_c("sequential_warm", name = "% stunted", na.value = "grey90") +
  labs(
    title   = "Child stunting by district, NFHS-5",
    caption = "Source: NFHS-5 (2019-21). Districts with n < 25 in grey."
  ) +
  theme_nfhs5() +
  theme(
    axis.text = element_blank(), axis.title = element_blank(),
    panel.grid = element_blank()
  )
```

![Stunting prevalence by district. Districts with fewer than 25 measured
children are
grey.](child-malnutrition_files/figure-html/district-map-1.png)

Stunting prevalence by district. Districts with fewer than 25 measured
children are grey.

## By wealth and residence

``` r
wr <- nut |>
  filter(v190 %in% 1:5, v025 %in% 1:2) |>
  group_by(v190, v025) |>
  summarise(
    pct_stunted = weighted.mean(stunted, v005, na.rm = TRUE) * 100,
    .groups = "drop"
  ) |>
  nfhs5_decode(con, v190, table = "individual") |>
  nfhs5_decode(con, v025, table = "individual")

ggplot(wr, aes(x = v190_label, y = pct_stunted, fill = v025_label)) +
  geom_col(position = "dodge", width = 0.65) +
  scale_fill_manual(values = nfhs5_colours[c("Urban", "Rural")]) +
  scale_y_continuous(labels = scales::label_number(suffix = "%")) +
  labs(
    x = NULL, y = "% stunted", fill = NULL,
    title = "Stunting by wealth quintile and residence, NFHS-5",
    caption = "Source: NFHS-5 (2019-21)"
  ) +
  theme_nfhs5()
#> Warning: No shared levels found between `names(values)` of the manual scale and the
#> data's fill values.
#> No shared levels found between `names(values)` of the manual scale and the
#> data's fill values.
```

![Stunting prevalence by wealth quintile and
residence.](child-malnutrition_files/figure-html/wealth-residence-1.png)

Stunting prevalence by wealth quintile and residence.

## Cross-table: stunting and maternal anemia

[`nfhs5_cross()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cross.md)
selects variables from different tables without writing a join. `hw5`
lives in `children`, `v457` in `individual`; the package routes both
through the `mother_child` view automatically.

``` r
nfhs5_var_label(con, "v457", table = "individual")
#> # A tibble: 1 × 3
#>   table_name variable variable_label
#>   <chr>      <chr>    <chr>         
#> 1 individual v457     anemia level
nfhs5_val_labels(con, "v457", table = "individual")
#> # A tibble: 4 × 2
#>   value label     
#>   <dbl> <chr>     
#> 1     1 severe    
#> 2     2 moderate  
#> 3     3 mild      
#> 4     4 not anemic
```

Code 4 is “not anemic”; codes 1-3 are severe, moderate, and mild. The
filter `v457 %in% 1:4` keeps only women with a valid test result.

``` r
nut_anemia <- nfhs5_cross(con, c("hw5", "v457", "v005", "v021", "v022")) |>
  filter(hw5 < 9996, v457 %in% 1:4) |>
  collect() |>
  mutate(
    stunted       = as.integer(hw5 < -200L),
    anemic_mother = as.integer(v457 < 4L)
  )

design2 <- nfhs5_svydesign(nut_anemia)
svyby(~stunted, ~anemic_mother, design2, svymean, na.rm = TRUE)
#>   anemic_mother   stunted          se
#> 0             0 0.2833219 0.002468605
#> 1             1 0.3165013 0.002190613
```

Children of anaemic mothers are consistently more likely to be stunted.
The association is observational; shared socioeconomic deprivation
drives both.

## Survey-weighted regression

``` r
fit <- svyglm(
  stunted ~ factor(v190) + factor(v025) + factor(v024),
  design = design,
  family = quasibinomial()
)
# Wealth gradient: odds ratios relative to poorest quintile
exp(coef(fit)[grep("v190", names(coef(fit)))])
#> factor(v190)2 factor(v190)3 factor(v190)4 factor(v190)5 
#>     0.7470189     0.5814730     0.4175300     0.3067614
```

``` r
nfhs5_disconnect(con)
```
