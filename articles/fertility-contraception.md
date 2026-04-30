# Fertility and contraception

The `reproductive_health` domain exposes four core family-planning
variables: children ever born (`v201`), current contraceptive method
(`v312`), unmet need (`v626a`), and current pregnancy status (`v213`).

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
nfhs5_find(con, "children ever born")
#> # A tibble: 6 × 4
#>   variable table      variable_label           join_hint                        
#>   <chr>    <chr>      <chr>                    <chr>                            
#> 1 v201     births     total children ever born mother_birth                     
#> 2 v201     children   total children ever born mother_child                     
#> 3 mv201    couples    total children ever born mother_couple                    
#> 4 v201     couples    total children ever born mother_couple                    
#> 5 v201     individual total children ever born mother_child, mother_birth, moth…
#> 6 mv201    men        total children ever born men
nfhs5_var_label(con, "v012", table = "individual") # respondent's current age
#> # A tibble: 1 × 3
#>   table_name variable variable_label          
#>   <chr>      <chr>    <chr>                   
#> 1 individual v012     respondent's current age
nfhs5_val_labels(con, "v312", table = "individual")
#> # A tibble: 21 × 2
#>    value label               
#>    <dbl> <chr>               
#>  1     0 not using           
#>  2     1 pill                
#>  3     2 iud                 
#>  4     3 injections          
#>  5     4 diaphragm           
#>  6     5 male condom         
#>  7     6 female sterilization
#>  8     7 male sterilization  
#>  9     8 periodic abstinence 
#> 10     9 withdrawal          
#> # ℹ 11 more rows
nfhs5_val_labels(con, "v626a", table = "individual")
#> # A tibble: 8 × 2
#>   value label                                 
#>   <dbl> <chr>                                 
#> 1     0 never had sex                         
#> 2     1 unmet need for spacing                
#> 3     2 unmet need for limiting               
#> 4     3 using for spacing                     
#> 5     4 using for limiting                    
#> 6     7 no unmet need                         
#> 7     8 not married and no sex in last 30 days
#> 8     9 infecund, menopausal
```

## Children ever born by age group

``` r
rh <- nfhs5_domain(con, "reproductive_health", decode = FALSE) |>
  filter(v012 >= 15, v201 >= 0) |>
  collect() |>
  mutate(
    age_grp = cut(v012,
      breaks = c(15, 20, 25, 30, 35, 40, 45, 50),
      right  = FALSE,
      labels = c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49")
    ),
    method = case_when(
      v312 %in% c(1:7, 11, 13, 14) ~ "Modern",
      v312 %in% c(8, 9, 10) ~ "Traditional",
      v312 == 0 ~ "None",
      TRUE ~ NA_character_
    ),
    unmet = as.integer(v626a %in% 1:2),
    modern = as.integer(v312 %in% c(1:7, 11, 13, 14)),
    demand_denom = as.integer(v626a %in% 1:4 | modern == 1L)
  )

design <- nfhs5_svydesign(rh)

ceb_age <- svyby(~v201, ~age_grp, design, svymean, na.rm = TRUE)
ceb_age
#>       age_grp       v201          se
#> 15-19   15-19 0.05017063 0.001068786
#> 20-24   20-24 0.69026655 0.004069846
#> 25-29   25-29 1.66847398 0.005643619
#> 30-34   30-34 2.28355520 0.006969991
#> 35-39   35-39 2.62845219 0.006871724
#> 40-44   40-44 2.87094059 0.008572173
#> 45-49   45-49 3.09139742 0.009238052
```

``` r
as.data.frame(ceb_age) |>
  ggplot(aes(x = age_grp, y = v201)) +
  geom_col(fill = nfhs5_colours[["Urban"]], width = 0.65) +
  geom_errorbar(aes(ymin = v201 - 1.96 * se, ymax = v201 + 1.96 * se),
    width = 0.25, linewidth = 0.6
  ) +
  labs(
    x = "Age group", y = "Mean children ever born",
    title = "Cumulative fertility by age group, NFHS-5",
    caption = "Source: NFHS-5 (2019-21). Error bars: 95% CI."
  ) +
  theme_nfhs5()
```

![Mean children ever born by age group,
NFHS-5.](fertility-contraception_files/figure-html/ceb-plot-1.png)

Mean children ever born by age group, NFHS-5.

## Contraceptive prevalence rate

Modern methods: pill, IUD, injections, diaphragm, male condom, female
sterilization, male sterilization, implants. Traditional: periodic
abstinence, withdrawal, other traditional.

``` r
cpr <- svyby(~modern, ~v024, design, svymean, na.rm = TRUE) |>
  as_tibble() |>
  rename(cpr = modern) |>
  nfhs5_decode(con, v024, table = "individual") |>
  arrange(cpr)
```

``` r
ggplot(cpr, aes(x = reorder(v024_label, cpr), y = cpr * 100)) +
  geom_col(fill = nfhs5_colours[["Urban"]], width = 0.7) +
  geom_errorbar(
    aes(ymin = (cpr - 1.96 * se) * 100, ymax = (cpr + 1.96 * se) * 100),
    width = 0.4, linewidth = 0.5
  ) +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_number(suffix = "%"),
    expand = expansion(mult = c(0, 0.08))
  ) +
  labs(
    x = NULL, y = "Modern CPR (%)",
    title = "Modern contraceptive prevalence by state, NFHS-5",
    caption = "Source: NFHS-5 (2019-21). Error bars: 95% CI."
  ) +
  theme_nfhs5(base_size = 10)
```

![Modern contraceptive prevalence rate by
state.](fertility-contraception_files/figure-html/cpr-bar-1.png)

Modern contraceptive prevalence rate by state.

## Method mix

``` r
method_labels <- c(
  "1" = "Pill", "2" = "IUD", "3" = "Injections",
  "5" = "Male condom", "6" = "Female sterilization",
  "7" = "Male sterilization", "8" = "Periodic abstinence",
  "9" = "Withdrawal", "11" = "Implants"
)

rh |>
  filter(v312 %in% as.integer(names(method_labels))) |>
  mutate(method_lbl = method_labels[as.character(v312)]) |>
  count(method_lbl, wt = v005 / 1e6) |>
  mutate(pct = n / sum(n) * 100) |>
  ggplot(aes(x = reorder(method_lbl, pct), y = pct)) +
  geom_col(fill = nfhs5_colours[["Rural"]], width = 0.7) +
  coord_flip() +
  scale_y_continuous(labels = scales::label_number(suffix = "%")) +
  labs(
    x = NULL, y = "Share of users (%)",
    title = "Method mix among contraceptive users, NFHS-5",
    caption = "Source: NFHS-5 (2019-21). Weighted."
  ) +
  theme_nfhs5()
```

![Contraceptive method mix, currently married women using any
method.](fertility-contraception_files/figure-html/method-mix-1.png)

Contraceptive method mix, currently married women using any method.

## Unmet need

`v626a` codes 1 and 2 are unmet need for spacing and limiting
respectively. Total unmet need = `v626a %in% 1:2`. SDG 3.7.1 tracks
demand satisfied with modern methods = modern CPR / (modern CPR + unmet
need).

``` r
national_unmet <- svymean(~unmet, design, na.rm = TRUE)
national_unmet
#>           mean    SE
#> unmet 0.067926 5e-04
```

``` r
state_ds <- svyby(~ modern + unmet, ~v024, design, svymean, na.rm = TRUE) |>
  as_tibble() |>
  rename(cpr_m = modern, se_m = se.modern, unmet_prev = unmet, se_u = se.unmet) |>
  mutate(demand_satisfied = cpr_m / (cpr_m + unmet_prev) * 100) |>
  nfhs5_decode(con, v024, table = "individual")

head(arrange(state_ds, demand_satisfied))
#> # A tibble: 6 × 7
#>    v024 cpr_m unmet_prev    se_m    se_u demand_satisfied v024_label   
#>   <dbl> <dbl>      <dbl>   <dbl>   <dbl>            <dbl> <chr>        
#> 1    17 0.142     0.167  0.00537 0.00531             46.0 meghalaya    
#> 2    14 0.119     0.0794 0.00558 0.00443             60.0 manipur      
#> 3    15 0.181     0.105  0.00810 0.00504             63.3 mizoram      
#> 4    31 0.199     0.0829 0.0214  0.0111              70.6 lakshadweep  
#> 5    10 0.339     0.102  0.00341 0.00206             76.9 bihar        
#> 6     9 0.308     0.0866 0.00242 0.00123             78.0 uttar pradesh
```

``` r
nfhs5_disconnect(con)
```
