# nfhs5 for Stata Users

Stata handles DHS labeled data well. `svyset` is one line. `svy: logit`
just works.

## Why switch?

The NFHS-5 Individual Recode DTA file is about 2 GB. Loading it in Stata
ties up that RAM for the whole session. nfhs5 stores the data as Parquet
and queries it through DuckDB, pulling only the columns and rows you
request. A typical anemia query collects under 20 MB from the full
1.27M-row file.

nfhs5 also stores variable and value labels in a metadata database, so
`nfhs5_val_labels(con, "v457")` replaces opening the codebook PDF.

Stata requires a paid license. R is free.

------------------------------------------------------------------------

## Side-by-side: common tasks

### Load data

#### Stata

``` stata
use "~/data/IAIR7EFL.DTA", clear
```

The full 2 GB file loads into RAM. To add births data you merge.

#### nfhs5

``` r
library(nfhs5)
library(survey)
#> Loading required package: grid
#> Loading required package: Matrix
#> Loading required package: survival
#> 
#> Attaching package: 'survey'
#> The following object is masked from 'package:graphics':
#> 
#>     dotchart
library(ggplot2)
con <- nfhs5_connect("~/data/nfhs5")
#> ✔ Connected. 8 table(s): births, children, couples, fieldworker, household_member, household, individual, men
```

All tables are lazy DuckDB views. Nothing loads until you call
[`collect()`](https://dplyr.tidyverse.org/reference/compute.html). You
never write a merge; pre-built views like `mother_birth` join individual
to births on connect.

------------------------------------------------------------------------

### Find a variable

#### Stata

``` stata
lookfor anemia
```

Searches labels in memory. You need the right file loaded first.

#### nfhs5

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

Searches all tables at once, regardless of what is loaded.

------------------------------------------------------------------------

### Check value labels

#### Stata

``` stata
label list V457
```

You need the file loaded first.

#### nfhs5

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

Works any time. No file needs to be in memory.

------------------------------------------------------------------------

### Set up the survey design

NFHS-5 is a stratified two-stage cluster sample. In Stata you configure
`svyset` once per session. In nfhs5, one function call handles it.

#### Stata

``` stata
svyset caseid [pweight=v005], psu(v021) strata(v022) singleunit(centered)
```

#### nfhs5

``` r
design <- nfhs5_svydesign(df) # df must contain v005, v021, v022
```

[`nfhs5_svydesign()`](https://saketkc.github.io/nfhs5/reference/nfhs5_svydesign.md)
sets `ids = ~v021`, `strata = ~v022`, and `weights = ~I(v005 / 1e6)`. It
also sets `nest = TRUE`, which matters: PSU IDs restart at 1 within each
stratum (state x urban/rural), so without it, the design assigns PSUs
across strata incorrectly.

Every
[`nfhs5_domain()`](https://saketkc.github.io/nfhs5/reference/nfhs5_domain.md)
result already includes `v005`, `v021`, and `v022`.

------------------------------------------------------------------------

### Weighted prevalence

#### Stata

``` stata
gen anemic = (v457 < 4) if v457 >= 1 & v457 <= 4
svy: mean anemic
```

#### nfhs5

``` r
anemia <- nfhs5_table(con, "individual") |>
  dplyr::select(v024, v025, v106, v190, v457, v012, v005, v021, v022) |>
  dplyr::filter(v457 %in% 1:4) |>
  dplyr::collect() |>
  dplyr::mutate(anemic = as.integer(v457 < 4L))

design <- nfhs5_svydesign(anemia)
svymean(~anemic, design)
#>           mean     SE
#> anemic 0.57032 0.0012
```

------------------------------------------------------------------------

### Weighted prevalence by subgroup

#### Stata

``` stata
svy: mean anemic, over(v106)
```

#### nfhs5

``` r
svyby(~anemic, ~v106, design, svymean)
#>   v106    anemic          se
#> 0    0 0.5942394 0.001875776
#> 1    1 0.5923811 0.002577595
#> 2    2 0.5735257 0.001462488
#> 3    3 0.5069670 0.002634031
```

------------------------------------------------------------------------

### Survey-weighted logistic regression

#### Stata

``` stata
svy: logit anemic i.v106 i.v190 i.v025 v012
```

#### nfhs5

``` r
fit <- svyglm(
  anemic ~ factor(v106) + factor(v190) + factor(v025) + v012,
  design = design,
  family = quasibinomial()
)
summary(fit)
#> 
#> Call:
#> svyglm(formula = anemic ~ factor(v106) + factor(v190) + factor(v025) + 
#>     v012, design = design, family = quasibinomial())
#> 
#> Survey design:
#> survey::svydesign(ids = ~v021, strata = ~v022, weights = ~I(v005/1e+06), 
#>     data = df, nest = TRUE)
#> 
#> Coefficients:
#>                 Estimate Std. Error t value Pr(>|t|)    
#> (Intercept)    0.6320014  0.0219263  28.824  < 2e-16 ***
#> factor(v106)1  0.0275731  0.0124160   2.221   0.0264 *  
#> factor(v106)2 -0.0031869  0.0105600  -0.302   0.7628    
#> factor(v106)3 -0.1742068  0.0147120 -11.841  < 2e-16 ***
#> factor(v190)2 -0.1693813  0.0118472 -14.297  < 2e-16 ***
#> factor(v190)3 -0.2648631  0.0126300 -20.971  < 2e-16 ***
#> factor(v190)4 -0.3482406  0.0142726 -24.399  < 2e-16 ***
#> factor(v190)5 -0.4455127  0.0159132 -27.996  < 2e-16 ***
#> factor(v025)2  0.0075840  0.0123372   0.615   0.5387    
#> v012          -0.0025934  0.0004175  -6.211 5.33e-10 ***
#> ---
#> Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
#> 
#> (Dispersion parameter for quasibinomial family taken to be 0.9999904)
#> 
#> Number of Fisher Scoring iterations: 4
```

Use [`quasibinomial()`](https://rdrr.io/r/stats/family.html) rather than
[`binomial()`](https://rdrr.io/r/stats/family.html). The design effect
inflates variance beyond what a pure binomial model assumes. Stata’s
`svy: logit` makes the same adjustment internally.

------------------------------------------------------------------------

### Table 10.1 - Nutritional status of children under 5

This replicates a standard DHS tabulation using the household member
recode (`hc70` = height-for-age z-score × 100, `hc72` =
weight-for-height z-score × 100, `hv103` = slept in household last
night). Values ≥ 9996 are flagged/missing and must be excluded.

#### Stata

``` stata
label define yesno 0 "No" 1 "Yes"

// Severely stunted (HAZ < -3 SD)
gen sev_stunt = 0 if hv103 == 1
replace sev_stunt = . if hc70 >= 9996
replace sev_stunt = 1 if hc70 < -300 & hv103 == 1
label values sev_stunt yesno
tab sev_stunt [iw=wt]

// Stunted (HAZ < -2 SD)
gen stunt = 0 if hv103 == 1
replace stunt = . if hc70 >= 9996
replace stunt = 1 if hc70 < -200 & hv103 == 1
label values stunt yesno
tab stunt [iw=wt]

// Mean HAZ
gen haz = hc70 / 100 if hc70 < 996
summarize haz if hv103 == 1 [iw=wt]

// Severely wasted (WHZ < -3 SD)
gen sev_wast = 0 if hv103 == 1
replace sev_wast = . if hc72 >= 9996
replace sev_wast = 1 if hc72 < -300 & hv103 == 1
label values sev_wast yesno
tab sev_wast [iw=wt]

// Wasted (WHZ < -2 SD)
gen wast = 0 if hv103 == 1
replace wast = . if hc72 >= 9996
replace wast = 1 if hc72 < -200 & hv103 == 1
label values wast yesno
tab wast [iw=wt]
```

#### nfhs5

``` r
nut_hh <- nfhs5_table(con, "household_member") |>
  dplyr::select(hv103, hc70, hc72, hv005, hv021, hv022) |>
  dplyr::filter(hv103 == 1) |>
  dplyr::mutate(
    sev_stunt = dplyr::case_when(
      hc70 >= 9996 ~ NA_integer_,
      hc70 < -300L ~ 1L, TRUE ~ 0L
    ),
    stunt = dplyr::case_when(
      hc70 >= 9996 ~ NA_integer_,
      hc70 < -200L ~ 1L, TRUE ~ 0L
    ),
    haz = dplyr::if_else(hc70 < 996, hc70 / 100, NA_real_),
    sev_wast = dplyr::case_when(
      hc72 >= 9996 ~ NA_integer_,
      hc72 < -300L ~ 1L, TRUE ~ 0L
    ),
    wast = dplyr::case_when(
      hc72 >= 9996 ~ NA_integer_,
      hc72 < -200L ~ 1L, TRUE ~ 0L
    )
  ) |>
  dplyr::collect()

# Household member recode uses hv005/hv021/hv022 (not v005/v021/v022)
design_hh <- survey::svydesign(
  ids     = ~hv021,
  strata  = ~hv022,
  weights = ~ I(hv005 / 1e6),
  data    = nut_hh,
  nest    = TRUE
)

survey::svymean(~ sev_stunt + stunt + sev_wast + wast + haz, design_hh, na.rm = TRUE)
#>                mean     SE
#> sev_stunt  0.150849 0.0013
#> stunt      0.359029 0.0018
#> sev_wast   0.075907 0.0012
#> wast       0.192002 0.0017
#> haz       -1.388266 0.0072
```

Key translation differences from the Stata code:

- Stata’s three-step `gen` / `replace missing` / `replace = 1` becomes a
  single
  [`case_when()`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html)
  that handles all cases at once.
- `[iw=wt]` (importance weights) maps to the full `svydesign` with
  `hv005 / 1e6` as probability weights; importance weights do not
  account for clustering or stratification, so
  [`svymean()`](https://rdrr.io/pkg/survey/man/surveysummary.html) gives
  correct standard errors while `tab [iw=wt]` does not.
- The household member recode uses `hv005`/`hv021`/`hv022`; the
  individual recode uses `v005`/`v021`/`v022`.
  [`nfhs5_svydesign()`](https://saketkc.github.io/nfhs5/reference/nfhs5_svydesign.md)
  is a convenience wrapper for the individual recode only; use
  [`svydesign()`](https://rdrr.io/pkg/survey/man/svydesign.html)
  directly for household data as above.

------------------------------------------------------------------------

## What nfhs5 does that Stata does not

### Query without loading

DuckDB reads only the columns you select and applies your
[`filter()`](https://dplyr.tidyverse.org/reference/filter.html) before
pulling anything into R. Aggregating anemia prevalence by state touches
maybe 10 columns out of several hundred and returns a 36-row summary.

``` r
anemia_state <- nfhs5_domain(con, "anemia", decode = FALSE) |>
  dplyr::filter(v457 %in% 1:4) |>
  dplyr::group_by(v024) |>
  dplyr::summarise(pct_anemic = mean(as.integer(v457 < 4L)) * 100) |>
  dplyr::collect()
#> Warning: Missing values are always removed in SQL aggregation functions.
#> Use `na.rm = TRUE` to silence this warning
#> This warning is displayed once every 8 hours.
```

### District maps

[`nfhs5_attach_geometry()`](https://saketkc.github.io/nfhs5/reference/nfhs5_attach_geometry.md)
joins pre-matched NFHS-5 district boundaries to any summarised data
frame and returns an `sf` object for
[`ggplot2::geom_sf()`](https://ggplot2.tidyverse.org/reference/ggsf.html).

``` r
map_sf <- nfhs5_attach_geometry(anemia_state, level = "state")
#> ✔ Geometry attached: 36 state feature(s), 36 matched to data.

ggplot2::ggplot(map_sf) +
  ggplot2::geom_sf(aes(fill = pct_anemic), colour = "white", linewidth = 0.3) +
  scale_fill_nfhs5_c("sequential_warm", name = "% anemic") +
  theme_nfhs5()
```

![](for-stata-users_files/figure-html/unnamed-chunk-9-1.png)

Stata can produce maps but requires manual shapefile management and
external plugins. The join between NFHS district codes and geographic
boundaries has to be done by hand.

### Gender sequence analysis

Detecting sex-selective stopping behaviour requires looping over each
woman’s birth history.
[`nfhs5_birth_sequences()`](https://saketkc.github.io/nfhs5/reference/nfhs5_birth_sequences.md)
does it in one call across all 1.27M birth records.

``` r
seqs <- nfhs5_birth_sequences(con, by = "state")

# Parity-2 families ending on a girl, by state
seqs |>
  dplyr::filter(parity == 2, sequence == "FF") |>
  dplyr::arrange(desc(n))
#> # A tibble: 36 × 4
#>     v024 parity sequence     n
#>    <dbl>  <int> <chr>    <int>
#>  1     9      2 FF        2143
#>  2    33      2 FF        1815
#>  3    36      2 FF        1702
#>  4    29      2 FF        1492
#>  5    18      2 FF        1489
#>  6    27      2 FF        1349
#>  7    23      2 FF        1262
#>  8    21      2 FF        1245
#>  9    19      2 FF        1076
#> 10    24      2 FF        1029
#> # ℹ 26 more rows
```

### Reproducible reports

R Markdown and Quarto produce self-contained HTML or PDF documents with
embedded code and plots. Every collaborator runs the same file and gets
the same output. Stata `.do` files generate output you copy into a
document separately.

------------------------------------------------------------------------

## Getting started

If you have not used R before:

1.  Install R from [r-project.org](https://www.r-project.org/) and
    RStudio from [posit.co](https://posit.co).

2.  Install the package:

    ``` r
    install.packages("pak")
    pak::pak("saketkc/nfhs5")
    ```

3.  Download NFHS-5 DTA files from the DHS Program (free registration).

4.  Build the Parquet backend once:

    ``` r
    library(nfhs5)
    nfhs5_build(dta_root = "~/data/IAIR7EFL", output_dir = "~/data/nfhs5")
    ```

5.  Connect and run your first query:

    ``` r
    con <- nfhs5_connect("~/data/nfhs5")
    nfhs5_find(con, "anemia") # search for variables
    nfhs5_domain(con, "anemia") # pull the anemia domain, decoded
    ```

For survey-weighted analysis see
[`vignette("regression")`](https://saketkc.github.io/nfhs5/articles/regression.md).
For district maps see
[`vignette("anemia")`](https://saketkc.github.io/nfhs5/articles/anemia.md).

``` r
nfhs5_disconnect(con)
```
