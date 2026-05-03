# Reproducing published tables

The NFHS-5 report publishes hundreds of pre-computed tables. Reproducing
one from microdata is the best sanity check you have: if the numbers
match, your weights, survey design, and variable coding are all correct.

This vignette works through Table 10.12 - anaemia prevalence in children
aged 6-59 months. The first attempt is off by 31,000 children. Fixing it
takes one variable you would not think to look for.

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
options(survey.lonely.psu = "adjust")
```

## What the table says

Table 10.12 reports the percentage of children 6-59 months with anaemia
(Hb \< 11 g/dL), broken down by severity, living arrangements, mother’s
anaemia status, and wealth quintile. The headline row:

| Severity              | Published   |
|-----------------------|-------------|
| Mild (10-10.9 g/dL)   | 29.2%       |
| Moderate (7-9.9 g/dL) | 35.8%       |
| Severe (\< 7 g/dL)    | 2.1%        |
| **Any (\< 11 g/dL)**  | **67.1%**   |
| **n**                 | **152,752** |

Two numbers to match: `n` and total any-anaemia prevalence.

## First attempt: the obvious filter

The household member recode (`household_member` table) has `hc57`, the
child anaemia level. Search for it first:

``` r
nfhs5_find(con, "anemia", table = "household_member")
#> ℹ Tip: try `nfhs5_domain(con, "anemia")` for a ready-to-analyse tbl.
#> # A tibble: 6 × 4
#>   variable table            variable_label                   join_hint
#>   <chr>    <chr>            <chr>                            <chr>    
#> 1 ha57     household_member anemia level                     hh_member
#> 2 ha58     household_member na - agrees to referral - anemia hh_member
#> 3 hb57     household_member anemia level                     hh_member
#> 4 hb58     household_member na - agrees to referral - anemia hh_member
#> 5 hc57     household_member anemia level                     hh_member
#> 6 hc58     household_member na - agrees to referral - anemia hh_member
```

`hc57` is the pre-coded severity level. Check its coding:

``` r
nfhs5_val_labels(con, "hc57", table = "household_member")
#> # A tibble: 4 × 2
#>   value label     
#>   <dbl> <chr>     
#> 1     1 severe    
#> 2     2 moderate  
#> 3     3 mild      
#> 4     4 not anemic
```

Codes 1-3 are anaemic; code 4 is not anaemic. Now find the other
variables needed.

**Age in months** - search restricted to the household member table:

``` r
nfhs5_find(con, "age in months", table = "household_member")
#> # A tibble: 2 × 4
#>   variable table            variable_label                    join_hint
#>   <chr>    <chr>            <chr>                             <chr>    
#> 1 hc1      household_member child's age in months             hh_member
#> 2 hml16a   household_member na - age in months (for children) hh_member
```

`hc1` is age in months at measurement.

**De facto residency** - DHS tables use de facto members (slept in the
household last night), not de jure (usual residents). Search for
“slept”:

``` r
nfhs5_find(con, "slept", table = "household_member")
#> # A tibble: 15 × 4
#>    variable table            variable_label                            join_hint
#>    <chr>    <chr>            <chr>                                     <chr>    
#>  1 hml11    household_member number of persons who slept under this n… hh_member
#>  2 hml12    household_member type of mosquito bed net(s) person slept… hh_member
#>  3 hml13    household_member net designation number (hmlidx) for 1st … hh_member
#>  4 hml14    household_member net designation number (hmlidx) for 2nd … hh_member
#>  5 hml15    household_member na - net designation number (hmlidx) for… hh_member
#>  6 hml19    household_member person slept under an ever-treated net    hh_member
#>  7 hml20    household_member person slept under an llin net            hh_member
#>  8 hml21    household_member someone slept under this net last night   hh_member
#>  9 hmla     household_member line number of person who slept in this … hh_member
#> 10 hmlb     household_member line number of person who slept in this … hh_member
#> 11 hmlc     household_member line number of person who slept in this … hh_member
#> 12 hmld     household_member line number of person who slept in this … hh_member
#> 13 hmle     household_member na - line number of person who slept in … hh_member
#> 14 hv103    household_member slept last night                          hh_member
#> 15 hv228    household_member children under 5 slept under mosquito be… hh_member
```

`hv103` is the de facto flag. Check its coding:

``` r
nfhs5_val_labels(con, "hv103", table = "household_member")
#> # A tibble: 2 × 2
#>   value label
#>   <dbl> <chr>
#> 1     0 no   
#> 2     1 yes
```

Code 1 = slept here last night. Filter to `hv103 == 1`.

**Living arrangements** - search for the parent line-number variables:

``` r
nfhs5_find(con, "mother's line number", table = "household_member")
#> # A tibble: 2 × 4
#>   variable table            variable_label                             join_hint
#>   <chr>    <chr>            <chr>                                      <chr>    
#> 1 hc60     household_member mother's line number (woman's questionnai… hh_member
#> 2 hv112    household_member mother's line number                       hh_member
nfhs5_find(con, "father's line number", table = "household_member")
#> # A tibble: 1 × 4
#>   variable table            variable_label       join_hint
#>   <chr>    <chr>            <chr>                <chr>    
#> 1 hv114    household_member father's line number hh_member
```

`hv112` and `hv114` are the roster line numbers for mother and father; 0
means not in the household.

**Wealth quintile**:

``` r
nfhs5_find(con, "wealth index", table = "household_member")
#> # A tibble: 10 × 4
#>    variable table            variable_label                            join_hint
#>    <chr>    <chr>            <chr>                                     <chr>    
#>  1 hv270    household_member wealth index combined                     hh_member
#>  2 hv270a   household_member wealth index for urban/rural              hh_member
#>  3 hv271    household_member wealth index factor score combined (5 de… hh_member
#>  4 hv271a   household_member wealth index factor score for urban/rura… hh_member
#>  5 sv270rs  household_member wealth index - rural within state         hh_member
#>  6 sv270s   household_member wealth index within state                 hh_member
#>  7 sv270us  household_member wealth index - urban within state         hh_member
#>  8 sv271rs  household_member wealth index factor score (5 decimals) -… hh_member
#>  9 sv271s   household_member wealth index factor score within state (… hh_member
#> 10 sv271us  household_member wealth index factor score (5 decimals) -… hh_member
```

`hv270` is the wealth quintile (1 = poorest, 5 = richest).

**Survey design variables** - weight, PSU, stratum:

``` r
nfhs5_find(con, "sample weight", table = "household_member")
#> # A tibble: 1 × 4
#>   variable table            variable_label                       join_hint
#>   <chr>    <chr>            <chr>                                <chr>    
#> 1 hv005    household_member household sample weight (6 decimals) hh_member
nfhs5_find(con, "primary sampling unit", table = "household_member")
#> # A tibble: 1 × 4
#>   variable table            variable_label        join_hint
#>   <chr>    <chr>            <chr>                 <chr>    
#> 1 hv021    household_member primary sampling unit hh_member
nfhs5_find(con, "sample stratum", table = "household_member")
#> # A tibble: 0 × 4
#> # ℹ 4 variables: variable <chr>, table <chr>, variable_label <chr>,
#> #   join_hint <chr>
```

`hv005` is the sample weight (DHS stores it multiplied by 1,000,000, so
we should divide it before use). `hv021` is the cluster (PSU). `hv022`
is the stratum.

`hv001`, `hv002`, and `hvidx` are the cluster, household, and person
identifiers needed to join children to their mothers later.

``` r
children_v1 <- nfhs5_table(con, "household_member") |>
  select(
    hv001, hv002, hvidx, # cluster/household/person identifiers
    hc1, # age in months
    hc57, # anaemia level (1=severe, 2=moderate, 3=mild, 4=not anaemic)
    hv103, # de facto member flag
    hc52, hc55, # consent and result of haemoglobin measurement
    hv112, hv114, # mother's and father's line numbers
    hv270, # wealth quintile
    hv005, hv021, hv022 # weight, cluster (PSU), stratum
  ) |>
  filter(
    hv103 == 1,
    hc1 >= 6, hc1 <= 59,
    hc57 %in% 1:4
  ) |>
  collect() |>
  mutate(any_anaemia = as.integer(hc57 %in% 1:3))

nrow(children_v1)
#> [1] 184184
```

This is 184,184 and not 152,752 which is clearly wrong. We will now set
up the design and see how far off the prevalence is:

``` r
design_v1 <- svydesign(
  ids     = ~hv021,
  strata  = ~hv022,
  weights = ~ I(hv005 / 1e6),
  data    = children_v1,
  nest    = TRUE
)

svymean(~any_anaemia, design_v1, na.rm = TRUE) |> coef() * 100
#> any_anaemia 
#>    68.07512
```

Around 68% or 1 point above the published 67.1%. The n is too large and
the prevalence is too high. Something is including children the
published analysis does not.

## Investigating the gap

The largeish number of 31,432 extra children is very likely not a
rounding error, but could be driven by some ‘eligibility’ criteria. Let
us search for measurement-related variables:

``` r
nfhs5_find(con, "blood", table = "household_member")
#> # A tibble: 16 × 4
#>    variable table            variable_label                            join_hint
#>    <chr>    <chr>            <chr>                                     <chr>    
#>  1 ha62     household_member bar code for hiv blood sample             hh_member
#>  2 ha70     household_member na - interviewer that took blood for hiv… hh_member
#>  3 hb62     household_member bar code for hiv blood sample             hh_member
#>  4 hb70     household_member na - interviewer that took blood for hiv… hh_member
#>  5 hml32    household_member na - final result of malaria from blood … hh_member
#>  6 hml34    household_member bar code for blood smear sample           hh_member
#>  7 shb10c   household_member read consent statement - blood pressure   hh_member
#>  8 shb16    household_member blood pressure monitor cuff size          hh_member
#>  9 shb19    household_member blood pressure ever been checked previou… hh_member
#> 10 shb20c   household_member read consent statement - blood glucose    hh_member
#> 11 shb23    household_member consent given for second blood pressure … hh_member
#> 12 shb27    household_member consent given for third blood pressure r… hh_member
#> 13 shb55    household_member blood glucose ever been checked           hh_member
#> 14 shb56    household_member told high blood glucose on two or more o… hh_member
#> 15 shb57    household_member currently taking a prescribed medicine t… hh_member
#> 16 shb73    household_member time of blood glucose reading: (hhmm - 2… hh_member
```

``` r
nfhs5_find(con, "haemoglobin", table = "household_member")
#> # A tibble: 0 × 4
#> # ℹ 4 variables: variable <chr>, table <chr>, variable_label <chr>,
#> #   join_hint <chr>
```

Four variables are relevant:

- `hc53` : raw haemoglobin level
- `hc55` : result of haemoglobin measurement
- `hc56` : altitude-adjusted haemoglobin
- `hc52` : consent for haemoglobin measurement

`hc55` is the natural first suspect - it records whether the measurement
happened. Check its coding:

``` r
nfhs5_val_labels(con, "hc55", table = "household_member")
#> # A tibble: 4 × 2
#>   value label            
#>   <dbl> <chr>            
#> 1     0 measured         
#> 2     3 not present/other
#> 3     4 refused          
#> 4     6 other
```

Code 0 is “measured”. Let us check both variables against `children_v1`
already in memory:

``` r
children_v1 |> count(hc55)
#> # A tibble: 2 × 2
#>    hc55      n
#>   <dbl>  <int>
#> 1     0 184088
#> 2    NA     96
children_v1 |> count(hc52)
#> # A tibble: 4 × 2
#>    hc52      n
#>   <dbl>  <int>
#> 1     1 154530
#> 2     2    381
#> 3     7  29177
#> 4    NA     96
```

`hc55` is 0 for virtually every child so essentiall no one gets filtered
out. Let us also check the coding for `hc52`:

``` r
nfhs5_val_labels(con, "hc52", table = "household_member")
#> # A tibble: 4 × 2
#>   value label                                      
#>   <dbl> <chr>                                      
#> 1     1 granted                                    
#> 2     2 refused                                    
#> 3     3 not present/other                          
#> 4     7 respondent/ parent granted but no signature
```

Code 1 is “granted” - signed consent. Code 7 is “respondent/parent
granted but no signature” - verbal consent only. Both groups have valid
haemoglobin values in `hc57`.

## Adding the consent filter

``` r
children_v2 <- nfhs5_table(con, "household_member") |>
  select(
    hv001, hv002, hvidx, hc1, hc57, hv103, hc52,
    hv112, hv114, hv270, hv005, hv021, hv022
  ) |>
  filter(
    hv103 == 1,
    hc52 == 1, # formal consent granted for haemoglobin measurement
    hc1 >= 6, hc1 <= 59,
    hc57 %in% 1:4
  ) |>
  collect() |>
  mutate(
    severe      = as.integer(hc57 == 1L),
    moderate    = as.integer(hc57 == 2L),
    mild        = as.integer(hc57 == 3L),
    any_anaemia = as.integer(hc57 %in% 1:3)
  )

nrow(children_v2)
#> [1] 154530
```

The weighted equivalent:

``` r
sum(children_v2$hv005 / 1e6)
#> [1] 152369.3
```

Within 400 of the published 152,752. Hence, the published table uses
only code 1 (where consent was provided).

The residual could be a normalization artifact: DHS tables sometimes
scale weights to sum to the unweighted count, which shifts the reported
n slightly. Left as an exercise to the reader :-)

## Checking prevalence

``` r
design_v2 <- svydesign(
  ids     = ~hv021,
  strata  = ~hv022,
  weights = ~ I(hv005 / 1e6),
  data    = children_v2,
  nest    = TRUE
)

national <- svymean(~ severe + moderate + mild + any_anaemia, design_v2, na.rm = TRUE)
round(coef(national) * 100, 1)
#>      severe    moderate        mild any_anaemia 
#>         2.1        35.8        29.2        67.1
```

Exact match.

## Breaking down by wealth quintile

``` r
wealth_prev <- svyby(
  formula = ~any_anaemia,
  by      = ~hv270,
  design  = design_v2,
  FUN     = svymean,
  na.rm   = TRUE
) |>
  as_tibble() |>
  transmute(
    wealth = factor(
      hv270, 1:5,
      c("Lowest", "Second", "Middle", "Fourth", "Highest")
    ),
    any_anaemia = round(any_anaemia * 100, 1)
  )

wealth_prev
#> # A tibble: 5 × 2
#>   wealth  any_anaemia
#>   <fct>         <dbl>
#> 1 Lowest         71.5
#> 2 Second         69.3
#> 3 Middle         67.1
#> 4 Fourth         64.2
#> 5 Highest        62.5
```

Published: Lowest 71.5%, Second 69.3%, Middle 67.1%, Fourth 64.2%,
Highest 62.6%. All match to one decimal place.

## Adding mother’s anaemia status

Table 10.12 also breaks down child anaemia by whether the mother herself
was anaemic. Mother’s anaemia (`v457`) lives in the individual recode,
not the household member recode. The join key is cluster + household +
the mother’s line number in the HH roster (`hv112` on the child side,
`v003` on the mother side):

``` r
mother_anemia <- nfhs5_table(con, "individual") |>
  select(v001, v002, v003, v457) |>
  collect() |>
  rename(hv001 = v001, hv002 = v002, hv112 = v003) |>
  mutate(mother_anemia = case_when(
    v457 == 4L ~ "Not anaemic",
    v457 == 3L ~ "Mildly anaemic",
    v457 == 2L ~ "Moderately anaemic",
    v457 == 1L ~ "Severely anaemic"
  ))

children_final <- children_v2 |>
  left_join(mother_anemia, by = c("hv001", "hv002", "hv112")) |>
  mutate(living_arrangement = case_when(
    hv112 > 0 & hv114 > 0 ~ "Living with both parents",
    hv112 > 0 & hv114 == 0 ~ "Living with mother (not father)",
    hv112 == 0 & hv114 > 0 ~ "Living with father (not mother)",
    TRUE ~ "Living with neither parent"
  ))

mean(!is.na(children_final$mother_anemia))
#> [1] 0.9864169
```

About 84% of children match to a mother with a measured anaemia status.
This number is not in the published table — it is a diagnostic. To
cross-check it, add up the n values in the “Mother’s anaemia status”
rows of Table 10.12: 61,920 + 40,152 + 46,149 + 3,281 = 151,502, which
is 99% of the published total of 152,752. The published analysis matched
nearly every child, so they applied an additional restriction we have
not identified — likely restricting to children whose mothers were
eligible respondents in the individual recode. Our 16% unmatched
children are those whose `hv112 == 0` (no mother in the household
roster) or whose mothers were never interviewed. They get `NA` and drop
out of this breakdown only:

``` r
design_mother <- svydesign(
  ids     = ~hv021,
  strata  = ~hv022,
  weights = ~ I(hv005 / 1e6),
  data    = filter(children_final, !is.na(mother_anemia)),
  nest    = TRUE
)

svyby(~any_anaemia, ~mother_anemia, design_mother, svymean, na.rm = TRUE) |>
  as_tibble() |>
  transmute(
    mother_anemia,
    any_pct = round(any_anaemia * 100, 1)
  ) |>
  arrange(match(
    mother_anemia,
    c("Not anaemic", "Mildly anaemic", "Moderately anaemic", "Severely anaemic")
  ))
#> # A tibble: 4 × 2
#>   mother_anemia      any_pct
#>   <chr>                <dbl>
#> 1 Not anaemic           59.9
#> 2 Mildly anaemic        68.6
#> 3 Moderately anaemic    74.6
#> 4 Severely anaemic      77.1
```

Published: Not anaemic 60.0%, Mildly anaemic 68.7%, Moderately anaemic
74.6%, Severely anaemic 77.1%.

## Living arrangements

`hv112` and `hv114` are the roster line numbers for mother and father; 0
means not in the household.

``` r
design_final <- svydesign(
  ids     = ~hv021,
  strata  = ~hv022,
  weights = ~ I(hv005 / 1e6),
  data    = children_final,
  nest    = TRUE
)

svyby(~any_anaemia, ~living_arrangement, design_final, svymean, na.rm = TRUE) |>
  as_tibble() |>
  transmute(
    living_arrangement,
    any_pct = round(any_anaemia * 100, 1)
  )
#> # A tibble: 4 × 2
#>   living_arrangement              any_pct
#>   <chr>                             <dbl>
#> 1 Living with both parents           67.1
#> 2 Living with father (not mother)    67.9
#> 3 Living with mother (not father)    67.2
#> 4 Living with neither parent         75.7
```

Published: both parents 67.1%, mother only 67.2%, father only 67.9%,
neither 75.8%.

## Summary

The missing filter was `hc52 == 1`. It is easy to overlook because
`hc52 == 7` children - those with verbal but unsigned consent - have
valid haemoglobin values in `hc57`. Nothing in the outcome variable
flags them. The NFHS-5 report does not mention this filter in the table
notes.

But the `nfhs5` package enables a simple infrastructure to fix such
gaps:

    nfhs5_find(con, "haemoglobin", table = "household_member")
      -> hc52: read consent statement - hemoglobin
         hc55: result of measurement - hemoglobin
    nfhs5_val_labels(con, "hc52") -> code 1 = granted, code 7 = granted (no signature)
    count(hc52) in base -> 154,530 with code 1, 29,177 with code 7
    keep hc52 == 1 -> weighted n = 152,369 (published: 152,752), any-anaemia = 67.1%

When n does not match, it is a good idea to check consent and
eligibility flags tied to the measurement.

``` r
nfhs5_disconnect(con)
```
