# Marriage and adolescent fertility

Child marriage (before age 18) is SDG indicator 5.3.1. Adolescent
fertility (any birth among women aged 15-19) tracks SDG 3.7.2. Both are
computed directly from the `marriage` domain using the CMC date helpers.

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
nfhs5_find(con, "age at first cohabitation")
#> # A tibble: 6 × 4
#>   variable table      variable_label            join_hint                       
#>   <chr>    <chr>      <chr>                     <chr>                           
#> 1 v511     births     age at first cohabitation mother_birth                    
#> 2 v511     children   age at first cohabitation mother_child                    
#> 3 mv511    couples    age at first cohabitation mother_couple                   
#> 4 v511     couples    age at first cohabitation mother_couple                   
#> 5 v511     individual age at first cohabitation mother_child, mother_birth, mot…
#> 6 mv511    men        age at first cohabitation men
nfhs5_var_label(con, "v501", table = "individual") # current marital status
#> # A tibble: 1 × 3
#>   table_name variable variable_label        
#>   <chr>      <chr>    <chr>                 
#> 1 individual v501     current marital status
nfhs5_val_labels(con, "v501", table = "individual")
#> # A tibble: 6 × 2
#>   value label                                                  
#>   <dbl> <chr>                                                  
#> 1     0 never in union  [includes: married gauna not performed]
#> 2     1 married                                                
#> 3     2 living with partner                                    
#> 4     3 widowed                                                
#> 5     4 divorced                                               
#> 6     5 no longer living together/separated
nfhs5_var_label(con, "v508", table = "individual")
#> # A tibble: 1 × 3
#>   table_name variable variable_label            
#>   <chr>      <chr>    <chr>                     
#> 1 individual v508     year of first cohabitation
nfhs5_var_label(con, "v011", table = "individual")
#> # A tibble: 1 × 3
#>   table_name variable variable_label     
#>   <chr>      <chr>    <chr>              
#> 1 individual v011     date of birth (cmc)
```

`v511` is age at first cohabitation already expressed in years. `v508`
and `v011` are CMC integers; their difference divided by 12 gives age at
marriage in years (used for women married after age 10 where `v511` may
be truncated).

## Age at first marriage

``` r
mar <- nfhs5_domain(con, "marriage", decode = FALSE) |>
  filter(v501 %in% 1:5, !is.na(v511), v511 < 50) |>
  collect() |>
  mutate(child_marriage = as.integer(v511 < 18 & v511 > 0))

design <- nfhs5_svydesign(mar)
svymean(~v511, design, na.rm = TRUE)
#>       mean     SE
#> v511 18.62 0.0108
```

``` r
state_age <- svyby(~v511, ~v024, design, svymean, na.rm = TRUE) |>
  as_tibble() |>
  nfhs5_decode(con, v024, table = "individual") |>
  arrange(v511)

head(state_age, 8)
#> # A tibble: 8 × 4
#>    v024  v511     se v024_label    
#>   <dbl> <dbl>  <dbl> <chr>         
#> 1    10  17.3 0.0304 bihar         
#> 2    19  17.5 0.0461 west bengal   
#> 3    36  17.6 0.0365 telangana     
#> 4    28  17.6 0.0514 andhra pradesh
#> 5    20  17.8 0.0399 jharkhand     
#> 6    23  18.0 0.0315 madhya pradesh
#> 7     8  18.3 0.0284 rajasthan     
#> 8    22  18.4 0.0413 chhattisgarh
```

## Child marriage (SDG 5.3.1)

`v511` records age at first cohabitation in single years. Women who were
married before age 18 are identified with `v511 < 18`.

``` r
svymean(~child_marriage, design, na.rm = TRUE)
#>                   mean     SE
#> child_marriage 0.41754 0.0012
```

``` r
cm_state <- svyby(~child_marriage, ~v024, design, svymean, na.rm = TRUE) |>
  as_tibble() |>
  mutate(pct = child_marriage * 100, se_pct = se * 100) |>
  nfhs5_decode(con, v024, table = "individual")

ggplot(cm_state, aes(x = reorder(v024_label, pct), y = pct)) +
  geom_col(fill = nfhs5_colours[["Mothers"]], width = 0.7) +
  geom_errorbar(
    aes(ymin = pct - 1.96 * se_pct, ymax = pct + 1.96 * se_pct),
    width = 0.4, linewidth = 0.5
  ) +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_number(suffix = "%"),
    expand = expansion(mult = c(0, 0.1))
  ) +
  labs(
    x = NULL, y = "% married before age 18",
    title = "Child marriage prevalence by state, NFHS-5",
    caption = "Source: NFHS-5 (2019-21). SDG 5.3.1."
  ) +
  theme_nfhs5(base_size = 10)
```

![Child marriage prevalence (married before age 18) by
state.](marriage-adolescent-fertility_files/figure-html/child-marriage-state-1.png)

Child marriage prevalence (married before age 18) by state.

## State map

``` r
map_sf <- nfhs5_attach_geometry(cm_state, level = "state")

ggplot(map_sf) +
  geom_sf(aes(fill = pct), colour = "white", linewidth = 0.3) +
  scale_fill_nfhs5_c("sequential_warm",
    name = "% married\nbefore 18",
    na.value = "grey90"
  ) +
  labs(
    title   = "Child marriage by state, NFHS-5",
    caption = "Source: NFHS-5 (2019-21). SDG 5.3.1."
  ) +
  theme_nfhs5() +
  theme(
    axis.text = element_blank(), axis.title = element_blank(),
    panel.grid = element_blank()
  )
```

![Child marriage prevalence by
state.](marriage-adolescent-fertility_files/figure-html/child-marriage-map-1.png)

Child marriage prevalence by state.

## Adolescent fertility (SDG 3.7.2)

Adolescent fertility is the share of women aged 15-19 who have had at
least one birth.

``` r
adol <- nfhs5_table(con, "individual") |>
  filter(v012 %in% 15:19) |>
  select(v012, v201, v024, v025, v005, v021, v022) |>
  collect() |>
  mutate(any_birth = as.integer(v201 >= 1L))

design_adol <- nfhs5_svydesign(adol)
svymean(~any_birth, design_adol, na.rm = TRUE)
#>               mean    SE
#> any_birth 0.044571 9e-04
```

``` r
adol_state <- svyby(~any_birth, ~v024, design_adol, svymean, na.rm = TRUE) |>
  as_tibble() |>
  mutate(pct = any_birth * 100, se_pct = se * 100) |>
  nfhs5_decode(con, v024, table = "individual")

ggplot(adol_state, aes(x = reorder(v024_label, pct), y = pct)) +
  geom_col(fill = nfhs5_colours[["Rural"]], width = 0.7) +
  geom_errorbar(
    aes(ymin = pct - 1.96 * se_pct, ymax = pct + 1.96 * se_pct),
    width = 0.4, linewidth = 0.5
  ) +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_number(suffix = "%"),
    expand = expansion(mult = c(0, 0.1))
  ) +
  labs(
    x = NULL, y = "% with any birth",
    title = "Adolescent fertility by state, NFHS-5",
    caption = "Source: NFHS-5 (2019-21). Women aged 15-19. SDG 3.7.2."
  ) +
  theme_nfhs5(base_size = 10)
```

![Share of women aged 15-19 with at least one birth, by
state.](marriage-adolescent-fertility_files/figure-html/adolescent-state-1.png)

Share of women aged 15-19 with at least one birth, by state.

## Urban-rural gap

``` r
ur_cm <- svyby(~child_marriage, ~ v024 + v025, design, svymean, na.rm = TRUE) |>
  as_tibble() |>
  mutate(pct = child_marriage * 100) |>
  nfhs5_decode(con, v025, table = "individual") |>
  nfhs5_decode(con, v024, table = "individual")

ggplot(ur_cm, aes(x = reorder(v024_label, pct), y = pct, colour = v025_label)) +
  geom_point(size = 2.5) +
  geom_line(aes(group = v024_label), colour = "grey70", linewidth = 0.5) +
  coord_flip() +
  scale_colour_manual(values = nfhs5_colours[c("Urban", "Rural")]) +
  scale_y_continuous(labels = scales::label_number(suffix = "%")) +
  labs(
    x = NULL, y = "% married before age 18",
    colour = NULL,
    title = "Child marriage: urban vs rural gap by state, NFHS-5",
    caption = "Source: NFHS-5 (2019-21)."
  ) +
  theme_nfhs5(base_size = 10)
#> Warning: No shared levels found between `names(values)` of the manual scale and the
#> data's colour values.
#> No shared levels found between `names(values)` of the manual scale and the
#> data's colour values.
```

![Child marriage and adolescent fertility: urban vs rural gap by
state.](marriage-adolescent-fertility_files/figure-html/urban-rural-1.png)

Child marriage and adolescent fertility: urban vs rural gap by state.

``` r
nfhs5_disconnect(con)
```
