# Child survival

NFHS-5 records survival status (`b5`, 0/1) and age at death in months
(`b7`) for every child in a woman’s birth history. Direct estimation of
under-5 and infant mortality restricts to births in the five years
before the interview, the standard DHS reference window.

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
nfhs5_find(con, "child is alive")
#> # A tibble: 42 × 4
#>    variable table    variable_label join_hint    
#>    <chr>    <chr>    <chr>          <chr>        
#>  1 b5       births   child is alive mother_birth 
#>  2 b5       children child is alive mother_child 
#>  3 b5_01    couples  child is alive mother_couple
#>  4 b5_02    couples  child is alive mother_couple
#>  5 b5_03    couples  child is alive mother_couple
#>  6 b5_04    couples  child is alive mother_couple
#>  7 b5_05    couples  child is alive mother_couple
#>  8 b5_06    couples  child is alive mother_couple
#>  9 b5_07    couples  child is alive mother_couple
#> 10 b5_08    couples  child is alive mother_couple
#> # ℹ 32 more rows
nfhs5_find(con, "age at death")
#> # A tibble: 126 × 4
#>    variable table    variable_label                 join_hint    
#>    <chr>    <chr>    <chr>                          <chr>        
#>  1 b13      births   flag for age at death          mother_birth 
#>  2 b6       births   age at death                   mother_birth 
#>  3 b7       births   age at death (months, imputed) mother_birth 
#>  4 b13      children flag for age at death          mother_child 
#>  5 b6       children age at death                   mother_child 
#>  6 b7       children age at death (months, imputed) mother_child 
#>  7 b13_01   couples  flag for age at death          mother_couple
#>  8 b13_02   couples  flag for age at death          mother_couple
#>  9 b13_03   couples  flag for age at death          mother_couple
#> 10 b13_04   couples  flag for age at death          mother_couple
#> # ℹ 116 more rows
nfhs5_val_labels(con, "b5", table = "births")
#> # A tibble: 2 × 2
#>   value label
#>   <dbl> <chr>
#> 1     0 no   
#> 2     1 yes
nfhs5_var_label(con, "b3", table = "births") # date of birth (CMC)
#> # A tibble: 1 × 3
#>   table_name variable variable_label     
#>   <chr>      <chr>    <chr>              
#> 1 births     b3       date of birth (cmc)
nfhs5_var_label(con, "b7", table = "births") # age at death in months
#> # A tibble: 1 × 3
#>   table_name variable variable_label                
#>   <chr>      <chr>    <chr>                         
#> 1 births     b7       age at death (months, imputed)
nfhs5_var_label(con, "v008", table = "individual") # date of interview (CMC)
#> # A tibble: 1 × 3
#>   table_name variable variable_label         
#>   <chr>      <chr>    <chr>                  
#> 1 individual v008     date of interview (cmc)
```

`b7` is continuous (months, imputed); it has no value labels. `b3` and
`v008` are Century-Month Codes (CMC): `v008 - b3` is the child’s age in
months at interview. Keeping only `v008 - b3 <= 60` restricts to the
standard DHS five-year reference window.

## Build the five-year birth cohort

`v008` is in the `individual` table; `b3`, `b5`, `b7` are in `births`.
[`nfhs5_cross()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cross.md)
joins them through the `mother_birth` view.

``` r
surv_raw <- nfhs5_cross(con, c("b3", "b5", "b7", "v008", "v005", "v021", "v022", "v190")) |>
  filter(!is.na(b3), !is.na(b5), v008 - b3 >= 0, v008 - b3 <= 60) |>
  collect() |>
  mutate(
    died_u5  = as.integer(b5 == 0L & (is.na(b7) | b7 < 60L)),
    died_inf = as.integer(b5 == 0L & (is.na(b7) | b7 < 12L))
  )

nrow(surv_raw)
#> [1] 235155
```

## National rates

``` r
design <- nfhs5_svydesign(surv_raw)
est <- svymean(~ died_u5 + died_inf, design, na.rm = TRUE)
# Express as per-1 000 live births
round(coef(est) * 1000, 1)
#>  died_u5 died_inf 
#>     37.5     34.3
```

## By state

``` r
state_surv <- svyby(~ died_u5 + died_inf, ~v024, design, svymean, na.rm = TRUE) |>
  as_tibble() |>
  mutate(
    u5mr  = died_u5 * 1000,
    imr   = died_inf * 1000,
    u5_se = se.died_u5 * 1000,
    im_se = se.died_inf * 1000
  ) |>
  nfhs5_decode(con, v024, table = "individual")
```

``` r
ggplot(state_surv, aes(x = reorder(v024_label, u5mr), y = u5mr)) +
  geom_col(fill = nfhs5_colours[["Mothers"]], width = 0.7) +
  geom_errorbar(
    aes(ymin = u5mr - 1.96 * u5_se, ymax = u5mr + 1.96 * u5_se),
    width = 0.4, linewidth = 0.5
  ) +
  coord_flip() +
  labs(
    x = NULL, y = "U5MR (per 1 000 live births)",
    title = "Under-5 mortality rate by state, NFHS-5",
    caption = "Source: NFHS-5 (2019-21). Births in 5-year reference window."
  ) +
  theme_nfhs5(base_size = 10)
```

![Under-5 mortality rate (per 1 000 live births) by state,
NFHS-5.](child-survival_files/figure-html/state-bar-1.png)

Under-5 mortality rate (per 1 000 live births) by state, NFHS-5.

## State map

``` r
map_sf <- nfhs5_attach_geometry(state_surv, level = "state")

ggplot(map_sf) +
  geom_sf(aes(fill = u5mr), colour = "white", linewidth = 0.3) +
  scale_fill_nfhs5_c("sequential_warm", name = "U5MR", na.value = "grey90") +
  labs(
    title   = "Under-5 mortality rate by state, NFHS-5",
    caption = "Source: NFHS-5 (2019-21). Per 1 000 live births."
  ) +
  theme_nfhs5() +
  theme(
    axis.text = element_blank(), axis.title = element_blank(),
    panel.grid = element_blank()
  )
```

![Under-5 mortality rate by
state.](child-survival_files/figure-html/state-map-1.png)

Under-5 mortality rate by state.

## By wealth quintile

``` r
wealth_surv <- svyby(~died_u5, ~v190, design, svymean, na.rm = TRUE) |>
  as_tibble() |>
  mutate(u5mr = died_u5 * 1000, se = se * 1000) |>
  nfhs5_decode(con, v190, table = "individual")

ggplot(wealth_surv, aes(x = v190_label, y = u5mr)) +
  geom_col(fill = nfhs5_colours[["Urban"]], width = 0.65) +
  geom_errorbar(
    aes(ymin = u5mr - 1.96 * se, ymax = u5mr + 1.96 * se),
    width = 0.3, linewidth = 0.6
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(
    x = NULL, y = "U5MR (per 1 000 live births)",
    title = "Under-5 mortality by wealth quintile, NFHS-5",
    caption = "Source: NFHS-5 (2019-21)."
  ) +
  theme_nfhs5()
```

![](child-survival_files/figure-html/by-wealth-1.png)

``` r
nfhs5_disconnect(con)
```
