# Variable discovery

Three functions help you find variables before writing any analysis
code:
[`nfhs5_find()`](https://saketkc.github.io/nfhs5/reference/nfhs5_find.md)
(keyword search),
[`nfhs5_codebook()`](https://saketkc.github.io/nfhs5/reference/nfhs5_codebook.md)
(full browsable table), and
[`nfhs5_var_manifest()`](https://saketkc.github.io/nfhs5/reference/nfhs5_var_manifest.md)
(structured inventory ready for embedding).
[`nfhs5_cross()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cross.md)
then pulls variables from different tables without writing a join.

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

## Keyword search

[`nfhs5_find()`](https://saketkc.github.io/nfhs5/reference/nfhs5_find.md)
searches variable labels and names across all tables. The `join_hint`
column tells you which pre-joined view covers each variable.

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

Fuzzy search handles typos using Jaro-Winkler similarity:

``` r
nfhs5_find(con, "anemea", fuzzy = TRUE)
#> # A tibble: 68 × 5
#>    variable table     variable_label similarity join_hint               
#>    <chr>    <chr>     <chr>               <dbl> <chr>                   
#>  1 hw57     births    anemia level        0.867 mother_birth            
#>  2 v457     births    anemia level        0.867 mother_birth            
#>  3 hw57     children  anemia level        0.867 mother_child            
#>  4 v457     children  anemia level        0.867 mother_child            
#>  5 v457     couples   anemia level        0.867 mother_couple           
#>  6 ha57_01  household anemia level        0.867 hh_individual, hh_member
#>  7 ha57_02  household anemia level        0.867 hh_individual, hh_member
#>  8 ha57_03  household anemia level        0.867 hh_individual, hh_member
#>  9 ha57_04  household anemia level        0.867 hh_individual, hh_member
#> 10 ha57_05  household anemia level        0.867 hh_individual, hh_member
#> # ℹ 58 more rows
nfhs5_find(con, "stuntng", fuzzy = TRUE)
#> # A tibble: 0 × 5
#> # ℹ 5 variables: variable <chr>, table <chr>, variable_label <chr>,
#> #   similarity <dbl>, join_hint <chr>
```

Restrict to one table to reduce noise:

``` r
nfhs5_find(con, "education", table = "individual")
#> ℹ Tip: try `nfhs5_domain(con, "education")` for a ready-to-analyse tbl.
#> # A tibble: 25 × 4
#>    variable table      variable_label                                  join_hint
#>    <chr>    <chr>      <chr>                                           <chr>    
#>  1 awfacte  individual all woman factor - educational                  mother_c…
#>  2 s1004h   individual source of information about aids: adult educat… mother_c…
#>  3 s365p    individual services/matters talked about in last 3 months… mother_c…
#>  4 s365q    individual services/matters talked about in last 3 months… mother_c…
#>  5 s365r    individual services/matters talked about in last 3 months… mother_c…
#>  6 s566c_1  individual did you receive any of the following benefits:… mother_c…
#>  7 s566c_2  individual did you receive any of the following benefits:… mother_c…
#>  8 s566c_3  individual did you receive any of the following benefits:… mother_c…
#>  9 s566c_4  individual did you receive any of the following benefits:… mother_c…
#> 10 s566c_5  individual did you receive any of the following benefits:… mother_c…
#> # ℹ 15 more rows
```

## Codebook

[`nfhs5_codebook()`](https://saketkc.github.io/nfhs5/reference/nfhs5_codebook.md)
returns every variable with its label and value labels collapsed into a
single string. In an interactive session it opens a searchable
[`DT::datatable()`](https://rdrr.io/pkg/DT/man/datatable.html).

``` r
cb <- nfhs5_codebook(con, table = "individual", browse = FALSE)
nrow(cb)
#> [1] 5972

# Find all variables with a "wealth" label
dplyr::filter(cb, grepl("wealth", variable_label, ignore.case = TRUE))
#> # A tibble: 11 × 5
#>    table      variable variable_label                      n_values value_labels
#>    <chr>      <chr>    <chr>                                  <int> <chr>       
#>  1 individual awfactw  all woman factor - wealth index            0 ""          
#>  2 individual s190rs   wealth index within state - rural          5 "1=poorest;…
#>  3 individual s190s    wealth index within state                  5 "1=poorest;…
#>  4 individual s190us   wealth index within state - urban          5 "1=poorest;…
#>  5 individual s191rs   wealth index factor score (5 decim…        0 ""          
#>  6 individual s191s    wealth index factor score (5 decim…        0 ""          
#>  7 individual s191us   wealth index factor score (5 decim…        0 ""          
#>  8 individual v190     wealth index combined                      5 "1=poorest;…
#>  9 individual v190a    wealth index for urban/rural               5 "1=poorest;…
#> 10 individual v191     wealth index factor score combined…        0 ""          
#> 11 individual v191a    wealth index factor score for urba…        0 ""
```

## Variable manifest

[`nfhs5_var_manifest()`](https://saketkc.github.io/nfhs5/reference/nfhs5_var_manifest.md)
adds a questionnaire-section `topic` column derived from the DHS
standard variable numbering. This makes it easy to count variables per
section and to feed into text-embedding workflows.

``` r
manifest <- nfhs5_var_manifest(con, table = "individual")
dplyr::count(manifest, topic, sort = TRUE)
#> # A tibble: 16 × 2
#>    topic                                     n
#>    <chr>                                 <int>
#>  1 State-specific module                  1270
#>  2 Survey administration                   779
#>  3 Respondent background                   585
#>  4 Contraception                           565
#>  5 Marriage and cohabitation               539
#>  6 Maternal and child health               413
#>  7 Malaria                                 397
#>  8 Fertility preferences                   348
#>  9 Other health issues                     304
#> 10 Other                                   256
#> 11 Child anthropometry                     180
#> 12 Sexual activity                         149
#> 13 Reproductive history                    105
#> 14 Husband's background and women's work    42
#> 15 Domestic violence                        20
#> 16 HIV/AIDS and STIs                        20
```

``` r
# All variables in the fertility preferences section
manifest |>
  dplyr::filter(topic == "Fertility preferences") |>
  dplyr::select(variable, variable_label)
#> # A tibble: 348 × 2
#>    variable variable_label
#>    <chr>    <chr>         
#>  1 b6_01    age at death  
#>  2 b6_02    age at death  
#>  3 b6_03    age at death  
#>  4 b6_04    age at death  
#>  5 b6_05    age at death  
#>  6 b6_06    age at death  
#>  7 b6_07    age at death  
#>  8 b6_08    age at death  
#>  9 b6_09    age at death  
#> 10 b6_10    age at death  
#> # ℹ 338 more rows
```

### Embedding workflow (requires rollama or text package)

The manifest is ready for sentence embedding. Run this block offline
with a local Ollama instance or a HuggingFace model:

``` r
# library(rollama)
# library(uwot)
# library(ggrepel)

# emb_mat <- rollama::embed_text(manifest$variable_label)
# coords   <- uwot::umap(emb_mat, n_neighbors = 15, min_dist = 0.1)

# manifest |>
#   dplyr::mutate(x = coords[, 1], y = coords[, 2]) |>
#   ggplot(aes(x, y, colour = topic, label = variable)) +
#   geom_point(alpha = 0.5, size = 1.2) +
#   ggrepel::geom_text_repel(size = 2, max.overlaps = 20) +
#   theme_nfhs5() +
#   labs(title = "NFHS-5 variables by questionnaire section", colour = NULL)
```

## Cross-table queries with `nfhs5_cross()`

[`nfhs5_cross()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cross.md)
takes a character vector of variable names, looks up which tables they
live in, and returns a lazy tbl from the right pre-joined view. No join
code required.

``` r
# Where do these variables live?
nfhs5_find(con, "hw5") # children table
#> ℹ Tip: try `nfhs5_domain(con, "nutrition")` for a ready-to-analyse tbl.
#> # A tibble: 64 × 4
#>    variable table    variable_label                                    join_hint
#>    <chr>    <chr>    <chr>                                             <chr>    
#>  1 hw5      births   height/age standard deviation                     mother_b…
#>  2 hw51     births   line number of parent/caretaker                   mother_b…
#>  3 hw52     births   read consent statement - hemoglobin               mother_b…
#>  4 hw53     births   hemoglobin level (g/dl - 1 decimal)               mother_b…
#>  5 hw55     births   result of measurement - hemoglobin                mother_b…
#>  6 hw56     births   hemoglobin level adjusted for altitude (g/dl - 1… mother_b…
#>  7 hw57     births   anemia level                                      mother_b…
#>  8 hw58     births   na - agrees to referral - anemia                  mother_b…
#>  9 hw5      children height/age standard deviation                     mother_c…
#> 10 hw51     children line number of parent/caretaker                   mother_c…
#> # ℹ 54 more rows
nfhs5_find(con, "v445") # individual table
#> ℹ Tip: try `nfhs5_domain(con, "nutrition")` for a ready-to-analyse tbl.
#> # A tibble: 4 × 4
#>   variable table      variable_label  join_hint                                 
#>   <chr>    <chr>      <chr>           <chr>                                     
#> 1 v445     births     body mass index mother_birth                              
#> 2 v445     children   body mass index mother_child                              
#> 3 v445     couples    body mass index mother_couple                             
#> 4 v445     individual body mass index mother_child, mother_birth, mother_couple…
```

``` r
# Child stunting (hw5) + maternal BMI (v445): cross-table join handled automatically
bmi_stunt <- nfhs5_cross(con, c("hw5", "v445")) |>
  filter(hw5 < 9996, v445 > 0, v445 < 9996) |>
  collect() |>
  mutate(
    haz        = hw5 / 100,
    bmi_mother = v445 / 100,
    stunted    = factor(haz < -2, labels = c("Not stunted", "Stunted"))
  )
```

``` r
ggplot(bmi_stunt, aes(x = bmi_mother, fill = stunted)) +
  geom_density(alpha = 0.55, linewidth = 0.4) +
  scale_fill_manual(values = nfhs5_colours[c("Urban", "Rural")]) +
  scale_x_continuous(limits = c(12, 45)) +
  labs(
    x = "Maternal BMI (kg/m²)", y = "Density",
    fill = NULL,
    title = "Maternal BMI by child stunting status, NFHS-5",
    caption = "Source: NFHS-5 (2019-21). mother_child view via nfhs5_cross()."
  ) +
  theme_nfhs5()
#> Warning: Removed 125 rows containing non-finite outside the scale range
#> (`stat_density()`).
#> Warning: No shared levels found between `names(values)` of the manual scale and the
#> data's fill values.
#> No shared levels found between `names(values)` of the manual scale and the
#> data's fill values.
```

![Maternal BMI distribution by child stunting status. Children stunted
(HAZ \< -2) have mothers with slightly lower BMI on
average.](variable-discovery_files/figure-html/cross-plot-1.png)

Maternal BMI distribution by child stunting status. Children stunted
(HAZ \< -2) have mothers with slightly lower BMI on average.

``` r
bmi_stunt |>
  group_by(stunted) |>
  summarise(
    mean_bmi = mean(bmi_mother, na.rm = TRUE),
    n        = n()
  )
#> # A tibble: 2 × 3
#>   stunted     mean_bmi      n
#>   <fct>          <dbl>  <int>
#> 1 Not stunted     22.2 136524
#> 2 Stunted         21.2  59216
```

``` r
nfhs5_disconnect(con)
```
