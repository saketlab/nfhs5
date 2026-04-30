# Birth Patterns

NFHS-5 records every birth in a woman’s history: birth order, sex, and
date for each child.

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

## 1 Finding the variables

Run
[`nfhs5_domains()`](https://saketkc.github.io/nfhs5/reference/nfhs5_domains.md)
to list all pre-built domains; run
[`nfhs5_find()`](https://saketkc.github.io/nfhs5/reference/nfhs5_find.md)
to look up specific column names.

``` r
nfhs5_domains()
#> [1] "nutrition"           "anemia"              "reproductive_health"
#> [4] "education"           "wealth"              "marriage"           
#> [7] "births"
```

``` r
# Birth order, sex, and child's date of birth
nfhs5_find(con, "birth order")
#> # A tibble: 52 × 4
#>    variable table    variable_label     join_hint    
#>    <chr>    <chr>    <chr>              <chr>        
#>  1 bord     births   birth order number mother_birth 
#>  2 bord     children birth order number mother_child 
#>  3 bord_01  couples  birth order number mother_couple
#>  4 bord_02  couples  birth order number mother_couple
#>  5 bord_03  couples  birth order number mother_couple
#>  6 bord_04  couples  birth order number mother_couple
#>  7 bord_05  couples  birth order number mother_couple
#>  8 bord_06  couples  birth order number mother_couple
#>  9 bord_07  couples  birth order number mother_couple
#> 10 bord_08  couples  birth order number mother_couple
#> # ℹ 42 more rows
nfhs5_find(con, "sex of child")
#> # A tibble: 42 × 4
#>    variable table    variable_label join_hint    
#>    <chr>    <chr>    <chr>          <chr>        
#>  1 b4       births   sex of child   mother_birth 
#>  2 b4       children sex of child   mother_child 
#>  3 b4_01    couples  sex of child   mother_couple
#>  4 b4_02    couples  sex of child   mother_couple
#>  5 b4_03    couples  sex of child   mother_couple
#>  6 b4_04    couples  sex of child   mother_couple
#>  7 b4_05    couples  sex of child   mother_couple
#>  8 b4_06    couples  sex of child   mother_couple
#>  9 b4_07    couples  sex of child   mother_couple
#> 10 b4_08    couples  sex of child   mother_couple
#> # ℹ 32 more rows
nfhs5_find(con, "date of birth", table = "births")
#> # A tibble: 2 × 4
#>   variable table  variable_label      join_hint   
#>   <chr>    <chr>  <chr>               <chr>       
#> 1 b3       births date of birth (cmc) mother_birth
#> 2 v011     births date of birth (cmc) mother_birth
```

``` r
# State and district identifiers
nfhs5_find(con, "region") # v024
#> # A tibble: 16 × 4
#>    variable table      variable_label                    join_hint              
#>    <chr>    <chr>      <chr>                             <chr>                  
#>  1 awfactr  births     all woman factor - regional       mother_birth           
#>  2 v105a    births     na - region of previous residence mother_birth           
#>  3 v139     births     de jure region of residence       mother_birth           
#>  4 awfactr  children   all woman factor - regional       mother_child           
#>  5 v105a    children   na - region of previous residence mother_child           
#>  6 v139     children   de jure region of residence       mother_child           
#>  7 awfactr  couples    all woman factor - regional       mother_couple          
#>  8 mv101    couples    region                            mother_couple          
#>  9 mv105a   couples    na - region of previous residence mother_couple          
#> 10 v105a    couples    na - region of previous residence mother_couple          
#> 11 v139     couples    de jure region of residence       mother_couple          
#> 12 awfactr  individual all woman factor - regional       mother_child, mother_b…
#> 13 v105a    individual na - region of previous residence mother_child, mother_b…
#> 14 v139     individual de jure region of residence       mother_child, mother_b…
#> 15 mv101    men        region                            men                    
#> 16 mv105a   men        na - region of previous residence men
nfhs5_find(con, "district") # sdist
#> # A tibble: 8 × 4
#>   variable table            variable_label  join_hint                           
#>   <chr>    <chr>            <chr>           <chr>                               
#> 1 sdist    births           district        mother_birth                        
#> 2 sdist    children         district        mother_child                        
#> 3 sdist    couples          district        mother_couple                       
#> 4 smdist   couples          district        mother_couple                       
#> 5 shdist   household        district number hh_individual, hh_member            
#> 6 shdist   household_member district number hh_member                           
#> 7 sdist    individual       district        mother_child, mother_birth, mother_…
#> 8 smdist   men              district        men
```

`bord` is birth order (1 = first), `b4` is sex, `b3` is the child’s date
of birth as a CMC, `v024` is state, and `sdist` is district.

## 2 How many children do women have?

The `births` domain gives one row per birth.

``` r
parity_dist <- nfhs5_domain(con, "births", decode = FALSE) |>
  group_by(caseid) |>
  summarise(parity = max(bord, na.rm = TRUE), .groups = "drop") |>
  count(parity) |>
  collect() |>
  arrange(parity)

parity_dist
#> # A tibble: 16 × 2
#>    parity      n
#>     <dbl>  <dbl>
#>  1      1  99448
#>  2      2 184683
#>  3      3 111873
#>  4      4  54091
#>  5      5  24416
#>  6      6  11071
#>  7      7   4968
#>  8      8   2010
#>  9      9    882
#> 10     10    339
#> 11     11    145
#> 12     12     58
#> 13     13     25
#> 14     14      5
#> 15     15      3
#> 16     16      2
```

## 3 Which months are children born in?

`b3` is a DHS century-month code. Use
[`nfhs5_cmc_month()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cmc_month.md)
after collecting.

``` r
birth_months <- nfhs5_domain(con, "births", decode = FALSE) |>
  select(b3) |>
  collect() |>
  mutate(month = nfhs5_cmc_month(b3)) |>
  count(month) |>
  arrange(month)

birth_months
#> # A tibble: 12 × 2
#>    month      n
#>    <int>  <int>
#>  1     1 108960
#>  2     2 102459
#>  3     3 110967
#>  4     4 107313
#>  5     5 111981
#>  6     6 112633
#>  7     7 114522
#>  8     8 122241
#>  9     9 100730
#> 10    10 101088
#> 11    11  92632
#> 12    12  88724
```

State × month: collect the narrow columns, then extract month in R.

``` r
birth_months_state <- nfhs5_domain(con, "births", decode = FALSE) |>
  select(caseid, v024, b3) |>
  collect() |>
  mutate(month = nfhs5_cmc_month(b3)) |>
  count(v024, month) |>
  nfhs5_decode(con, v024, table = "individual") |>
  arrange(v024_label, month)

head(birth_months_state, 12)
#> # A tibble: 12 × 4
#>     v024 month     n v024_label               
#>    <dbl> <int> <int> <chr>                    
#>  1    35     1   260 andaman & nicobar islands
#>  2    35     2   266 andaman & nicobar islands
#>  3    35     3   263 andaman & nicobar islands
#>  4    35     4   267 andaman & nicobar islands
#>  5    35     5   328 andaman & nicobar islands
#>  6    35     6   262 andaman & nicobar islands
#>  7    35     7   230 andaman & nicobar islands
#>  8    35     8   288 andaman & nicobar islands
#>  9    35     9   264 andaman & nicobar islands
#> 10    35    10   283 andaman & nicobar islands
#> 11    35    11   240 andaman & nicobar islands
#> 12    35    12   242 andaman & nicobar islands
```

## 4 Gender sequences by parity

[`nfhs5_birth_sequences()`](https://saketkc.github.io/nfhs5/reference/nfhs5_birth_sequences.md)
reads the full birth history, sorts each mother’s children
chronologically (by `bord`), and builds a gender string. `"MMF"` means
her first child was male, second male, third female.

``` r
seqs <- nfhs5_birth_sequences(con)
seqs
#> # A tibble: 510 × 3
#>    parity sequence     n
#>     <int> <chr>    <int>
#>  1      1 M        56814
#>  2      1 F        42634
#>  3      2 MM       56128
#>  4      2 FM       52429
#>  5      2 MF       49853
#>  6      2 FF       26273
#>  7      3 FFM      19861
#>  8      3 FMM      17273
#>  9      3 MFM      16649
#> 10      3 MMF      14684
#> # ℹ 500 more rows
```

``` r
# Parity 2: MM, MF, FM, FF
seqs |> filter(parity == 2)
#> # A tibble: 4 × 3
#>   parity sequence     n
#>    <int> <chr>    <int>
#> 1      2 MM       56128
#> 2      2 FM       52429
#> 3      2 MF       49853
#> 4      2 FF       26273
```

``` r
# Parity 3: all 8 combinations
seqs |> filter(parity == 3)
#> # A tibble: 8 × 3
#>   parity sequence     n
#>    <int> <chr>    <int>
#> 1      3 FFM      19861
#> 2      3 FMM      17273
#> 3      3 MFM      16649
#> 4      3 MMF      14684
#> 5      3 MMM      13119
#> 6      3 MFF      11308
#> 7      3 FMF      10731
#> 8      3 FFF       8248
```

``` r
# Parity 4
seqs |> filter(parity == 4)
#> # A tibble: 16 × 3
#>    parity sequence     n
#>     <int> <chr>    <int>
#>  1      4 FFFM      6206
#>  2      4 FFMM      5666
#>  3      4 FMFM      4613
#>  4      4 MFFM      4601
#>  5      4 FFMF      3400
#>  6      4 MMMF      3234
#>  7      4 FMMM      2767
#>  8      4 MMFM      2714
#>  9      4 MFFF      2707
#> 10      4 MFMM      2699
#> 11      4 FMFF      2698
#> 12      4 MMMM      2654
#> 13      4 FFFF      2609
#> 14      4 FMMF      2534
#> 15      4 MFMF      2500
#> 16      4 MMFF      2489
```

## 5 Gender sequences by state

Male preference shows up as male-biased sequences at higher parities,
and varies by state.

``` r
seqs_state <- nfhs5_birth_sequences(con, by = "state") |>
  nfhs5_decode(con, v024, table = "individual")

# Parity 2 by state: what fraction of 2-child families end on a girl?
seqs_state |>
  filter(parity == 2) |>
  group_by(v024_label) |>
  mutate(total = sum(n), pct = n / total) |>
  filter(sequence == "FF") |>
  arrange(desc(pct)) |>
  select(v024_label, sequence, n, total, pct)
#> # A tibble: 36 × 5
#> # Groups:   v024_label [36]
#>    v024_label     sequence     n total   pct
#>    <chr>          <chr>    <int> <int> <dbl>
#>  1 lakshadweep    FF          67   278 0.241
#>  2 kerala         FF         980  4271 0.229
#>  3 meghalaya      FF         507  2293 0.221
#>  4 puducherry     FF         308  1442 0.214
#>  5 tripura        FF         465  2286 0.203
#>  6 manipur        FF         306  1633 0.187
#>  7 andhra pradesh FF         889  4778 0.186
#>  8 goa            FF          97   527 0.184
#>  9 sikkim         FF         154   841 0.183
#> 10 tamil nadu     FF        1815  9937 0.183
#> # ℹ 26 more rows
```

## 6 District-level sequences

``` r
seqs_district <- nfhs5_birth_sequences(con, by = "district") |>
  nfhs5_decode(con, v024, table = "individual") |>
  nfhs5_decode(con, sdist, table = "individual")

# Top districts by share of all-male 3-child families
seqs_district |>
  filter(parity == 3) |>
  group_by(v024_label, sdist_label) |>
  mutate(total = sum(n), pct = n / total) |>
  filter(sequence == "MMM", total >= 50) |>
  arrange(desc(pct)) |>
  select(v024_label, sdist_label, sequence, n, total, pct) |>
  head(10)
#> # A tibble: 10 × 6
#> # Groups:   v024_label, sdist_label [10]
#>    v024_label      sdist_label        sequence     n total   pct
#>    <chr>           <chr>              <chr>    <int> <int> <dbl>
#>  1 kerala          ernakulam          MMM         14    58 0.241
#>  2 kerala          idukki             MMM         22    99 0.222
#>  3 bihar           saran              MMM         37   169 0.219
#>  4 odisha          jharsuguda         MMM         18    92 0.196
#>  5 manipur         ukhrul             MMM         16    82 0.195
#>  6 kerala          kottayam           MMM         13    67 0.194
#>  7 bihar           araria             MMM         38   196 0.194
#>  8 odisha          koraput            MMM         27   141 0.191
#>  9 jammu & kashmir kulgam             MMM         31   164 0.189
#> 10 bihar           pashchim champaran MMM         31   166 0.187
```

## 7 Birth month by sex

``` r
month_sex <- nfhs5_domain(con, "births", decode = FALSE) |>
  select(b3, b4) |>
  collect() |>
  mutate(
    month = nfhs5_cmc_month(b3),
    sex   = if_else(b4 == 1L, "M", "F")
  ) |>
  filter(!is.na(month), !is.na(sex)) |>
  count(month, sex) |>
  tidyr::pivot_wider(names_from = sex, values_from = n) |>
  mutate(sex_ratio = M / F) |>
  arrange(month)

month_sex
#> # A tibble: 12 × 4
#>    month     F     M sex_ratio
#>    <int> <int> <int>     <dbl>
#>  1     1 51940 57020      1.10
#>  2     2 48386 54073      1.12
#>  3     3 52767 58200      1.10
#>  4     4 51039 56274      1.10
#>  5     5 53096 58885      1.11
#>  6     6 53147 59486      1.12
#>  7     7 54379 60143      1.11
#>  8     8 58157 64084      1.10
#>  9     9 47782 52948      1.11
#> 10    10 48192 52896      1.10
#> 11    11 44131 48501      1.10
#> 12    12 42224 46500      1.10
```

## 8 District map: age of mother at birth

The `mother_birth` view joins individual to births on `caseid`. The
mother’s date of birth is `v011` in the individual table; confirm it
with
[`nfhs5_find()`](https://saketkc.github.io/nfhs5/reference/nfhs5_find.md):

``` r
nfhs5_find(con, "date of birth", table = "individual")
#> # A tibble: 21 × 4
#>    variable table      variable_label      join_hint                            
#>    <chr>    <chr>      <chr>               <chr>                                
#>  1 b3_01    individual date of birth (cmc) mother_child, mother_birth, mother_c…
#>  2 b3_02    individual date of birth (cmc) mother_child, mother_birth, mother_c…
#>  3 b3_03    individual date of birth (cmc) mother_child, mother_birth, mother_c…
#>  4 b3_04    individual date of birth (cmc) mother_child, mother_birth, mother_c…
#>  5 b3_05    individual date of birth (cmc) mother_child, mother_birth, mother_c…
#>  6 b3_06    individual date of birth (cmc) mother_child, mother_birth, mother_c…
#>  7 b3_07    individual date of birth (cmc) mother_child, mother_birth, mother_c…
#>  8 b3_08    individual date of birth (cmc) mother_child, mother_birth, mother_c…
#>  9 b3_09    individual date of birth (cmc) mother_child, mother_birth, mother_c…
#> 10 b3_10    individual date of birth (cmc) mother_child, mother_birth, mother_c…
#> # ℹ 11 more rows
```

`v011` is a CMC integer, same as `b3`. Age at birth is
`(b3 - v011) / 12`.

``` r
age_dist <- nfhs5_table(con, "mother_birth") |>
  select(caseid, v024, sdist, v011, b3, bord) |>
  filter(!is.na(b3), !is.na(v011), !is.na(bord)) |>
  collect() |>
  mutate(age_years = as.numeric(b3 - v011) / 12) |>
  filter(age_years >= 12, age_years <= 50)
```

``` r
# Median age at first birth per district
first_age <- age_dist |>
  filter(bord == 1) |>
  group_by(sdist) |>
  summarise(median_age = median(age_years, na.rm = TRUE), .groups = "drop")

# Median age at last birth per district (highest bord per mother)
last_age <- age_dist |>
  group_by(caseid) |>
  filter(bord == max(bord)) |>
  ungroup() |>
  group_by(sdist) |>
  summarise(median_age = median(age_years, na.rm = TRUE), .groups = "drop")
```

``` r
map_first <- nfhs5_attach_geometry(first_age, level = "district")
map_last <- nfhs5_attach_geometry(last_age, level = "district")
state_sf <- nfhs5_attach_geometry(age_dist |> distinct(v024), level = "state")

# Shared scale across both panels
age_limits <- range(c(first_age$median_age, last_age$median_age), na.rm = TRUE)

nat_first <- round(median(first_age$median_age, na.rm = TRUE), 1)
nat_last <- round(median(last_age$median_age, na.rm = TRUE), 1)

.map_theme <- theme_nfhs5() +
  theme(
    axis.text       = element_blank(),
    axis.title      = element_blank(),
    panel.grid      = element_blank(),
    legend.position = "right"
  )

p_first <- ggplot(map_first) +
  geom_sf(aes(fill = median_age), colour = NA) +
  geom_sf(data = state_sf, fill = NA, colour = "white", linewidth = 0.35) +
  scale_fill_nfhs5_c(
    "sequential_blue",
    limits   = age_limits,
    oob      = scales::squish,
    name     = "Years",
    na.value = "grey90"
  ) +
  labs(
    title    = "First birth",
    subtitle = paste0("National median: ", nat_first, " yrs")
  ) +
  .map_theme

p_last <- ggplot(map_last) +
  geom_sf(aes(fill = median_age), colour = NA) +
  geom_sf(data = state_sf, fill = NA, colour = "white", linewidth = 0.35) +
  scale_fill_nfhs5_c(
    "sequential_blue",
    limits   = age_limits,
    oob      = scales::squish,
    name     = "Years",
    na.value = "grey90"
  ) +
  labs(
    title    = "Last birth",
    subtitle = paste0("National median: ", nat_last, " yrs")
  ) +
  .map_theme

patchwork::wrap_plots(p_first, p_last) +
  patchwork::plot_annotation(
    title   = "Median age of mother at birth by district, NFHS-5",
    caption = "Source: NFHS-5 (2019-21). Shared colour scale.",
    theme   = theme_nfhs5()
  )
```

![Median age of mother at first (left) and last (right) birth, by
district. Lighter blue = younger; darker blue = older. White lines show
state boundaries. Districts with no data are
grey.](birth-patterns_files/figure-html/age-maps-1.png)

Median age of mother at first (left) and last (right) birth, by
district. Lighter blue = younger; darker blue = older. White lines show
state boundaries. Districts with no data are grey.

``` r
nfhs5_disconnect(con)
```
