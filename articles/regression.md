# Regression Analysis

The code fits a survey-weighted logistic regression of anemia on
education, wealth, residence, and age using the individual recode.
NFHS-5 is a stratified multi-stage cluster sample, so we use the
`survey` package to account for the design.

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
library(broom)
library(survey) # svymean, svyby, svyglm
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

## Choosing the variables

### Outcome and predictors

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
nfhs5_find(con, "education level")
#> # A tibble: 4 × 4
#>   variable table      variable_label                    join_hint               
#>   <chr>    <chr>      <chr>                             <chr>                   
#> 1 v701     births     husband/partner's education level mother_birth            
#> 2 v701     children   husband/partner's education level mother_child            
#> 3 v701     couples    husband/partner's education level mother_couple           
#> 4 v701     individual husband/partner's education level mother_child, mother_bi…
nfhs5_find(con, "wealth index")
#> # A tibble: 84 × 4
#>    variable table  variable_label                                      join_hint
#>    <chr>    <chr>  <chr>                                               <chr>    
#>  1 awfactw  births all woman factor - wealth index                     mother_b…
#>  2 s190rs   births wealth index within state - rural                   mother_b…
#>  3 s190s    births wealth index within state                           mother_b…
#>  4 s190us   births wealth index within state - urban                   mother_b…
#>  5 s191rs   births wealth index factor score (5 decimals) withing sta… mother_b…
#>  6 s191s    births wealth index factor score (5 decimals) within state mother_b…
#>  7 s191us   births wealth index factor score (5 decimals) within stat… mother_b…
#>  8 v190     births wealth index combined                               mother_b…
#>  9 v190a    births wealth index for urban/rural                        mother_b…
#> 10 v191     births wealth index factor score combined (5 decimals)     mother_b…
#> # ℹ 74 more rows
nfhs5_find(con, "type of place")
#> # A tibble: 25 × 4
#>    variable table    variable_label                           join_hint    
#>    <chr>    <chr>    <chr>                                    <chr>        
#>  1 v025     births   type of place of residence               mother_birth 
#>  2 v102     births   type of place of residence               mother_birth 
#>  3 v105     births   na - type of place of previous residence mother_birth 
#>  4 v140     births   de jure type of place of residence       mother_birth 
#>  5 v025     children type of place of residence               mother_child 
#>  6 v102     children type of place of residence               mother_child 
#>  7 v105     children na - type of place of previous residence mother_child 
#>  8 v140     children de jure type of place of residence       mother_child 
#>  9 mv025    couples  type of place of residence               mother_couple
#> 10 mv102    couples  type of place of residence               mother_couple
#> # ℹ 15 more rows
```

`v457` (anemia level), `v106` (education), `v190` (wealth quintile),
`v025` (urban/rural). Check their coding before writing filters:

``` r
nfhs5_val_labels(con, "v457", table = "individual")
#> # A tibble: 4 × 2
#>   value label     
#>   <dbl> <chr>     
#> 1     1 severe    
#> 2     2 moderate  
#> 3     3 mild      
#> 4     4 not anemic
nfhs5_val_labels(con, "v106", table = "individual")
#> # A tibble: 4 × 2
#>   value label       
#>   <dbl> <chr>       
#> 1     0 no education
#> 2     1 primary     
#> 3     2 secondary   
#> 4     3 higher
nfhs5_val_labels(con, "v190", table = "individual")
#> # A tibble: 5 × 2
#>   value label  
#>   <dbl> <chr>  
#> 1     1 poorest
#> 2     2 poorer 
#> 3     3 middle 
#> 4     4 richer 
#> 5     5 richest
nfhs5_val_labels(con, "v025", table = "individual")
#> # A tibble: 2 × 2
#>   value label
#>   <dbl> <chr>
#> 1     1 urban
#> 2     2 rural
```

### Survey design variables

NFHS-5 is not a simple random sample. Include three variables from the
individual recode whenever you compute population estimates or standard
errors.

``` r
nfhs5_find(con, "sample weight")
#> # A tibble: 14 × 4
#>    variable table            variable_label                            join_hint
#>    <chr>    <chr>            <chr>                                     <chr>    
#>  1 sweight  births           sample weight (6 decimals) (state level)  mother_b…
#>  2 v005     births           women's individual sample weight (6 deci… mother_b…
#>  3 sweight  children         sample weight (6 decimals) (state level)  mother_c…
#>  4 v005     children         women's individual sample weight (6 deci… mother_c…
#>  5 mv005    couples          men's sample weight (6 decimals)          mother_c…
#>  6 smweight couples          sample weight (6 decimals) (state level)  mother_c…
#>  7 sweight  couples          sample weight (6 decimals) (state level)  mother_c…
#>  8 v005     couples          women's individual sample weight (6 deci… mother_c…
#>  9 hv005    household        household sample weight (6 decimals)      hh_indiv…
#> 10 hv005    household_member household sample weight (6 decimals)      hh_member
#> 11 sweight  individual       sample weight (6 decimals) (state level)  mother_c…
#> 12 v005     individual       women's individual sample weight (6 deci… mother_c…
#> 13 mv005    men              men's sample weight (6 decimals)          men      
#> 14 smweight men              sample weight (6 decimals) (state level)  men
nfhs5_find(con, "primary sampling unit")
#> # A tibble: 8 × 4
#>   variable table            variable_label        join_hint                     
#>   <chr>    <chr>            <chr>                 <chr>                         
#> 1 v021     births           primary sampling unit mother_birth                  
#> 2 v021     children         primary sampling unit mother_child                  
#> 3 mv021    couples          primary sampling unit mother_couple                 
#> 4 v021     couples          primary sampling unit mother_couple                 
#> 5 hv021    household        primary sampling unit hh_individual, hh_member      
#> 6 hv021    household_member primary sampling unit hh_member                     
#> 7 v021     individual       primary sampling unit mother_child, mother_birth, m…
#> 8 mv021    men              primary sampling unit men
nfhs5_find(con, "sample strata")
#> # A tibble: 6 × 4
#>   variable table            variable_label                    join_hint         
#>   <chr>    <chr>            <chr>                             <chr>             
#> 1 v022     births           sample strata for sampling errors mother_birth      
#> 2 v022     children         sample strata for sampling errors mother_child      
#> 3 v022     couples          sample strata for sampling errors mother_couple     
#> 4 hv022    household        sample strata for sampling errors hh_individual, hh…
#> 5 hv022    household_member sample strata for sampling errors hh_member         
#> 6 v022     individual       sample strata for sampling errors mother_child, mot…
```

``` r
nfhs5_var_label(con, "v005", table = "individual")
#> # A tibble: 1 × 3
#>   table_name variable variable_label                               
#>   <chr>      <chr>    <chr>                                        
#> 1 individual v005     women's individual sample weight (6 decimals)
nfhs5_var_label(con, "v021", table = "individual")
#> # A tibble: 1 × 3
#>   table_name variable variable_label       
#>   <chr>      <chr>    <chr>                
#> 1 individual v021     primary sampling unit
nfhs5_var_label(con, "v022", table = "individual")
#> # A tibble: 1 × 3
#>   table_name variable variable_label                   
#>   <chr>      <chr>    <chr>                            
#> 1 individual v022     sample strata for sampling errors
```

`v005` is the probability weight stored as an integer; divide by
1,000,000 to get the actual weight. Women in smaller states and rural
areas are over-sampled, so they carry smaller weights in national
estimates.

`v021` is the primary sampling unit (PSU), a village in rural areas or a
census enumeration block in urban areas. Women within the same PSU are
neighbours; their responses are correlated. Ignoring PSU clustering
produces standard errors that are too narrow.

`v022` is the sampling stratum: each state split into urban and rural
halves, giving roughly 72 strata. Sampling was independent within each
stratum. Because PSU IDs restart at 1 within each stratum,
[`nfhs5_svydesign()`](https://saketkc.github.io/nfhs5/reference/nfhs5_svydesign.md)
sets `nest = TRUE`.

## Pulling the data

``` r
raw <- nfhs5_table(con, "individual") |>
  select(caseid, v024, v025, v106, v190, v457, v012, v005, v021, v022) |>
  filter(
    v457 %in% 1:4, # tested women only (4=not anemic, 1-3=severe/moderate/mild)
    v106 %in% 0:3, # known education level
    v190 %in% 1:5, # valid wealth quintile
    v025 %in% 1:2 # urban or rural
  ) |>
  collect()

nrow(raw)
#> [1] 690153
```

## Preparing the data

``` r
model_data <- raw |>
  mutate(
    anemic = as.integer(v457 < 4L),
    education = factor(v106,
      levels = 0:3,
      labels = c("None", "Primary", "Secondary", "Higher")
    ),
    wealth = factor(v190,
      levels = 1:5,
      labels = c("Poorest", "Poorer", "Middle", "Richer", "Richest")
    ),
    residence = factor(v025, levels = 1:2, labels = c("Urban", "Rural")),
    age = v012
  )
```

## Survey design

``` r
design <- nfhs5_svydesign(model_data)
```

Several NFHS-5 strata have one PSU (small states and Union Territories
with a single sampling cluster).
[`nfhs5_svydesign()`](https://saketkc.github.io/nfhs5/reference/nfhs5_svydesign.md)
sets `options(survey.lonely.psu = "adjust")`: the lone PSU is treated as
deviating zero from the stratum mean, contributing nothing to the
variance estimate for that stratum.

Weighted national prevalence with design-based standard error:

``` r
svymean(~anemic, design, na.rm = TRUE)
#>           mean     SE
#> anemic 0.57032 0.0012
```

Weighted prevalence by education group:

``` r
svyby(~anemic, ~education, design, svymean, na.rm = TRUE)
#>           education    anemic          se
#> None           None 0.5942394 0.001875776
#> Primary     Primary 0.5923811 0.002577595
#> Secondary Secondary 0.5735257 0.001462488
#> Higher       Higher 0.5069670 0.002634031
```

## Fitting the model

[`quasibinomial()`](https://rdrr.io/r/stats/family.html) is the right
family here. Unlike [`binomial()`](https://rdrr.io/r/stats/family.html),
it does not assume the variance is fully determined by the mean, which
matters when the design effect inflates variability beyond what a simple
binomial would predict.

``` r
fit_svy <- svyglm(
  anemic ~ education + wealth + residence + age,
  design = design,
  family = quasibinomial()
)

summary(fit_svy)
#> 
#> Call:
#> svyglm(formula = anemic ~ education + wealth + residence + age, 
#>     design = design, family = quasibinomial())
#> 
#> Survey design:
#> survey::svydesign(ids = ~v021, strata = ~v022, weights = ~I(v005/1e+06), 
#>     data = df, nest = TRUE)
#> 
#> Coefficients:
#>                      Estimate Std. Error t value Pr(>|t|)    
#> (Intercept)         0.6320014  0.0219263  28.824  < 2e-16 ***
#> educationPrimary    0.0275731  0.0124160   2.221   0.0264 *  
#> educationSecondary -0.0031869  0.0105600  -0.302   0.7628    
#> educationHigher    -0.1742068  0.0147120 -11.841  < 2e-16 ***
#> wealthPoorer       -0.1693813  0.0118472 -14.297  < 2e-16 ***
#> wealthMiddle       -0.2648631  0.0126300 -20.971  < 2e-16 ***
#> wealthRicher       -0.3482406  0.0142726 -24.399  < 2e-16 ***
#> wealthRichest      -0.4455127  0.0159132 -27.996  < 2e-16 ***
#> residenceRural      0.0075840  0.0123372   0.615   0.5387    
#> age                -0.0025934  0.0004175  -6.211 5.33e-10 ***
#> ---
#> Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
#> 
#> (Dispersion parameter for quasibinomial family taken to be 0.9999904)
#> 
#> Number of Fisher Scoring iterations: 4
```

## Odds ratios

[`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html)
extracts coefficients from `svyglm` objects. Clustering and
stratification are already baked into the standard errors, so Wald 95%
CIs on the log-odds scale are appropriate here.

``` r
or_table <- tidy(fit_svy, exponentiate = FALSE, conf.int = FALSE) |>
  filter(term != "(Intercept)") |>
  mutate(
    conf.low = exp(estimate - 1.96 * std.error),
    conf.high = exp(estimate + 1.96 * std.error),
    estimate = exp(estimate),
    term = gsub("^education|^wealth|^residence", "", term),
    sig = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01 ~ "**",
      p.value < 0.05 ~ "*",
      TRUE ~ ""
    )
  )

or_table |>
  select(term, estimate, conf.low, conf.high, p.value, sig) |>
  mutate(across(where(is.numeric), round, 3))
#> Warning: There was 1 warning in `mutate()`.
#> ℹ In argument: `across(where(is.numeric), round, 3)`.
#> Caused by warning:
#> ! The `...` argument of `across()` is deprecated as of dplyr 1.1.0.
#> Supply arguments directly to `.fns` through an anonymous function instead.
#> 
#>   # Previously
#>   across(a:b, mean, na.rm = TRUE)
#> 
#>   # Now
#>   across(a:b, \(x) mean(x, na.rm = TRUE))
#> # A tibble: 9 × 6
#>   term      estimate conf.low conf.high p.value sig  
#>   <chr>        <dbl>    <dbl>     <dbl>   <dbl> <chr>
#> 1 Primary      1.03     1.00      1.05    0.026 "*"  
#> 2 Secondary    0.997    0.976     1.02    0.763 ""   
#> 3 Higher       0.84     0.816     0.865   0     "***"
#> 4 Poorer       0.844    0.825     0.864   0     "***"
#> 5 Middle       0.767    0.749     0.787   0     "***"
#> 6 Richer       0.706    0.686     0.726   0     "***"
#> 7 Richest      0.64     0.621     0.661   0     "***"
#> 8 Rural        1.01     0.984     1.03    0.539 ""   
#> 9 age          0.997    0.997     0.998   0     "***"
```

## Forest plot

``` r
or_table <- or_table |>
  mutate(
    group = case_when(
      grepl("^Primary|^Secondary|^Higher", term) ~ "Education",
      grepl("^Poorer|^Middle|^Richer|^Richest", term) ~ "Wealth",
      grepl("^Rural", term) ~ "Residence",
      term == "age" ~ "Age (per year)",
      TRUE ~ "Other"
    )
  )

ggplot(or_table, aes(
  x = estimate, y = reorder(term, estimate),
  colour = group
)) +
  geom_vline(
    xintercept = 1, linetype = "dashed",
    colour = "#aaaaaa", linewidth = 0.5
  ) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
    height = 0.25, linewidth = 0.7
  ) +
  geom_point(size = 3) +
  scale_colour_manual(
    values = c(
      "Education"      = nfhs5_palettes$qualitative[2],
      "Wealth"         = nfhs5_palettes$qualitative[3],
      "Residence"      = nfhs5_palettes$qualitative[6],
      "Age (per year)" = nfhs5_palettes$qualitative[7]
    )
  ) +
  scale_x_log10() +
  labs(
    x = "Odds ratio (log scale)",
    y = NULL,
    colour = NULL,
    title = "Predictors of anemia, NFHS-5",
    caption = paste0(
      "Survey-weighted logistic regression, n = ", scales::comma(nrow(model_data)),
      ". Reference: no education, poorest, urban."
    )
  ) +
  theme_nfhs5() +
  theme(legend.position = "top")
#> Warning: `geom_errorbarh()` was deprecated in ggplot2 4.0.0.
#> ℹ Please use the `orientation` argument of `geom_errorbar()` instead.
#> This warning is displayed once per session.
#> Call `lifecycle::last_lifecycle_warnings()` to see where this warning was
#> generated.
#> `height` was translated to `width`.
```

![Odds ratios from survey-weighted logistic regression of any anemia on
education, wealth, residence, and age. Reference: no education, poorest
wealth, urban. Error bars are 95% Wald
CI.](regression_files/figure-html/forest-plot-1.png)

Odds ratios from survey-weighted logistic regression of any anemia on
education, wealth, residence, and age. Reference: no education, poorest
wealth, urban. Error bars are 95% Wald CI.

## Going further

Add state fixed effects to absorb geographic confounding:

``` r
fit_fe <- svyglm(
  anemic ~ education + wealth + residence + age + factor(v024),
  design = design,
  family = quasibinomial()
)
```

State-level weighted prevalence using the same design object:

``` r
svyby(~anemic, ~v024, design, svymean, na.rm = TRUE)
```

Cross-tabulate anemia by education and residence:

``` r
svytable(~anemic + education + residence, design)
```

[`nfhs5_cross()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cross.md)
selects variables that span multiple tables without writing a join:

``` r
nfhs5_cross(con, c("v457", "hw5")) |>
  collect()
```

``` r
nfhs5_disconnect(con)
```
