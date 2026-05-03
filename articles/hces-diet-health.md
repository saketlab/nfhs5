# Linking HCES diet expenditure with NFHS-5 health outcomes

NFHS-5 (2019-21) measures health outcomes. The NSS Household Consumer
Expenditure Survey (HCES) measures what households buy and eat. Join
them at the state level and you can ask: do states where households
spend more on a food group have higher or lower rates of a particular
health outcome?

This vignette illustrates five pairings across the same template:

| HCES item group | NSS codes       | NFHS-5 outcome             | Variable | Direction |
|-----------------|-----------------|----------------------------|----------|-----------|
| Rice            | 101, 102        | High blood sugar           | `sb74`   | \+        |
| Vegetables      | 200-217         | Child stunting (HAZ \< -2) | `hw5`    | \-        |
| Pulses          | 140-152, 158    | Women’s anemia             | `v457`   | \-        |
| Sugar + sweets  | 171-175, 178, 4 | High blood sugar           | `sb74`   | \+        |
| Edible oils     | 180-185, 188    | Hypertension (SBP \>= 140) | `sb18s`  | \+        |

The workflow:

1.  Download the HCES dataset closest to NFHS-5 using
    [mospiR](https://github.com/saketkc/mospiR).
2.  Read the Nesstar binary with
    [nesstarR](https://github.com/saketkc/nesstarR).
3.  Compute state-level food expenditure shares for all five groups.
4.  Pull each NFHS-5 outcome using survey-weighted state estimates.
5.  Join and plot each pairing.

## Data sources

HCES 2022-23 is the round closest in time to NFHS-5 (2019-21) and the
first HCES since NSS 68th (2011-12). Its MoSPI dataset id is
`DDI-IND-MOSPI-NSSO-HCES22-23`. The food block is dataset 5 in the
Nesstar binary and its pre-exported CSV is at:

    ~/github/mospiR/data/hces/DDI-IND-MOSPI-NSSO-HCES22-23/csv/
      DDI-IND-MOSPI-NSSO-HCES22-23_ds05.csv   # food block (level = 5)

Key column mapping for HCES 2022-23 (differs from older NSS rounds):

| Column                        | Meaning                                                      |
|-------------------------------|--------------------------------------------------------------|
| `b5pt1q2`                     | Food item code                                               |
| `b5pt1q6`                     | Total consumption value (Rs.)                                |
| `mult`                        | Survey multiplier                                            |
| `state`                       | NSS 2-digit state code (integer)                             |
| `fsu`, `b1q1pt11`, `b1q1pt12` | Cluster + stratum-type + HH serial (together = household ID) |
| `level`                       | Record level; filter to `level == 5` for the food block      |

## Setup

``` r
library(nfhs5)
library(mospiR)
library(nesstarR)
library(data.table)
#> 
#> Attaching package: 'data.table'
#> The following object is masked from 'package:base':
#> 
#>     %notin%
library(dplyr)
#> 
#> Attaching package: 'dplyr'
#> The following objects are masked from 'package:data.table':
#> 
#>     between, first, last
#> The following objects are masked from 'package:stats':
#> 
#>     filter, lag
#> The following objects are masked from 'package:base':
#> 
#>     intersect, setdiff, setequal, union
library(ggplot2)

con <- nfhs5_connect("~/data/nfhs5")
#> ✔ Connected. 8 table(s): births, children, couples, fieldworker, household_member, household, individual, men
api_key <- Sys.getenv("MOSPI_KEY") # set in ~/.Renviron

hces_dir <- "~/github/mospiR/data/hces/DDI-IND-MOSPI-NSSO-HCES22-23"
```

### Plot helpers

Two reusable helpers keep the per-pairing code short.
`scatter_diet_health()` draws an OLS scatter with R² and p-value
annotation. `map_health_outcome()` draws a diverging-fill choropleth
centred at the national mean.

``` r
# Format R-squared and p-value for plot annotation
.lm_stats <- function(fit) {
  s <- summary(fit)
  r2 <- s$r.squared
  pv <- s$coefficients[2, 4]
  pv_str <- if (pv < 0.001) "p < 0.001" else sprintf("p = %.3f", pv)
  sprintf("R\u00b2 = %.2f   %s", r2, pv_str)
}

scatter_diet_health <- function(data, x, y, x_lab, y_lab, title, caption,
                                color = nfhs5_colours[["Urban"]]) {
  fit <- lm(reformulate(x, y), data = data)
  stats_lbl <- .lm_stats(fit)

  ggplot(data, aes(x = .data[[x]], y = .data[[y]], label = state_label)) +
    geom_smooth(
      method = "lm", se = TRUE,
      colour = "#666666", fill = "#dddddd", linewidth = 0.7
    ) +
    geom_point(size = 3, colour = color) +
    ggrepel::geom_text_repel(size = 3, max.overlaps = 20, colour = color) +
    scale_x_percent() +
    scale_y_percent() +
    annotate("text",
      x = Inf, y = Inf, hjust = 1.05, vjust = 1.5,
      size = 3, label = stats_lbl
    ) +
    labs(x = x_lab, y = y_lab, title = title, caption = caption) +
    theme_nfhs5()
}

map_health_outcome <- function(df, fill_var, title, caption,
                               fill_label = "% prevalence",
                               fig_height = 7) {
  nat_mean <- mean(df[[fill_var]], na.rm = TRUE)
  map_sf <- nfhs5_attach_geometry(df, level = "state")

  ggplot(map_sf) +
    geom_sf(aes(fill = .data[[fill_var]]), colour = "white", linewidth = 0.25) +
    scale_fill_nfhs5_diverging(
      midpoint = nat_mean,
      name     = fill_label,
      na.value = "grey85",
      labels   = scales::label_number(suffix = "%")
    ) +
    labs(title = title, caption = caption) +
    theme_nfhs5() +
    theme(
      axis.text  = element_blank(),
      axis.title = element_blank(),
      panel.grid = element_blank()
    )
}
```

## Download the HCES dataset

[`list_datasets()`](https://saketkc.github.io/mospiR/reference/list_datasets.html)
searches the MoSPI portal. If the archive is not already present,
download it with
[`download_dataset()`](https://saketkc.github.io/mospiR/reference/download_dataset.html).

``` r
datasets <- list_datasets(api_key, query = "consumer expenditure")
datasets[grep("2022|2023|HCES", datasets$title), c("idno", "title")]

# Download if not already present
if (!dir.exists(hces_dir)) {
  download_dataset(
    dataset_id  = "DDI-IND-MOSPI-NSSO-HCES22-23",
    folder_path = hces_dir,
    api_key     = api_key
  )
}
```

The downloaded archive contains a `.Nesstar` binary and a pre-exported
`csv/` directory. The food block CSV (`_ds05.csv`) is already in `csv/`
so
[`nesstar_parse()`](https://rdrr.io/pkg/nesstarR/man/nesstar_parse.html)
is only needed to inspect variable definitions.

## Inspect the Nesstar binary (optional)

``` r
nesstar_path <- file.path(hces_dir, "DDI-IND-MOSPI-NSSO-HCES22-23.Nesstar")
```

``` r
nb <- nesstar_parse(nesstar_path)
nesstar_datasets(nb) # dataset 5 = food block
#>    dataset_number row_count variable_count
#> 1               1    261746             21
#> 2               2   1127039             36
#> 3               3    261746             49
#> 4               4    261746             38
#> 5               5  12056839             25
#> 6               6   1637576             23
#> 7               7    261746             48
#> 8               8   1410652             25
#> 9               9   7942402             21
#> 10             10    762523             25
#> 11             11    261746             59
#> 12             12   4410298             22
#> 13             13   4500902             27
#> 14             14   8075528             22
#> 15             15   1046984             26
nesstar_variables(nb, dataset_number = 5)[, c("name", "variable_id")]
#>               name variable_id
#> 1      survey_name         153
#> 2             year         154
#> 3              fsu         155
#> 4           sector         156
#> 5            state         157
#> 6       nss_region         158
#> 7         district         159
#> 8          stratum         160
#> 9      sub_stratum         161
#> 10           panel         162
#> 11      sub_sample         163
#> 12   fod_subregion         164
#> 13         b1q1pt7         165
#> 14        b1q1pt10         166
#> 15        b1q1pt11         167
#> 16        b1q1pt12         168
#> 17 questionaire_no         169
#> 18           level         170
#> 19         b5pt1q2         171
#> 20         b5pt1q3         172
#> 21         b5pt1q4         173
#> 22         b5pt1q5         174
#> 23         b5pt1q6         175
#> 24         b5pt1q7         176
#> 25            mult         177
```

## Read the food block

Dataset 5 (`_ds05.csv`) covers sections 5 and 6 of the HCES
questionnaire - all food and beverage items. Filter to `level == 5` to
keep only food rows.

``` r
food_csv <- file.path(hces_dir, "csv", "DDI-IND-MOSPI-NSSO-HCES22-23_ds05.csv")
food_raw <- data.table::fread(food_csv)
food <- food_raw[level == 5] # food rows only
cat("Food rows:", nrow(food), "| Columns:", ncol(food), "\n")
#> Food rows: 12056839 | Columns: 25
cat("States:", sort(unique(food$state)), "\n")
#> States: 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 27 28 29 30 31 32 33 34 35 36 37
```

## State-level food expenditure shares

All five food group shares are computed in a single pass. The household
is identified by `(fsu, b1q1pt11, b1q1pt12)`. Value column is `b5pt1q6`
(total monthly consumption in Rs.) and the survey weight is `mult`.

Sugar codes 200-209 cover refined sugar, jaggery, khandsari, candy, and
honey. Sweets codes 261-270 cover confectionery and mithai. Both ranges
are consistent across recent NSS rounds.

``` r
# Per-household totals (one row per household)
hh_totals <- food |>
  group_by(fsu, b1q1pt11, b1q1pt12) |>
  summarise(
    state = first(state),
    mult = first(mult),
    total_food = sum(b5pt1q6, na.rm = TRUE),
    rice = sum(b5pt1q6 * (b5pt1q2 %in% c(101L, 102L)), na.rm = TRUE),
    vegetables = sum(b5pt1q6 * (b5pt1q2 %in% 200:217), na.rm = TRUE),
    pulses = sum(b5pt1q6 * (b5pt1q2 %in% c(140:152, 158L)), na.rm = TRUE),
    sugar_sweets = sum(b5pt1q6 * (b5pt1q2 %in% c(171:175, 178L, 4L)), na.rm = TRUE),
    edible_oils = sum(b5pt1q6 * (b5pt1q2 %in% c(180:185, 188L)), na.rm = TRUE),
    .groups = "drop"
  ) |>
  filter(total_food > 0) |>
  mutate(
    rice_share        = rice / total_food * 100,
    vegetable_share   = vegetables / total_food * 100,
    pulse_share       = pulses / total_food * 100,
    sugar_sweet_share = sugar_sweets / total_food * 100,
    oil_share         = edible_oils / total_food * 100
  )

# Weighted state means
state_diet <- hh_totals |>
  group_by(state) |>
  summarise(
    rice_pct = weighted.mean(rice_share, mult, na.rm = TRUE),
    vegetable_pct = weighted.mean(vegetable_share, mult, na.rm = TRUE),
    pulse_pct = weighted.mean(pulse_share, mult, na.rm = TRUE),
    sugar_sweet_pct = weighted.mean(sugar_sweet_share, mult, na.rm = TRUE),
    oil_pct = weighted.mean(oil_share, mult, na.rm = TRUE),
    .groups = "drop"
  ) |>
  rename(State = state)

head(state_diet)
#> # A tibble: 6 × 6
#>   State rice_pct vegetable_pct pulse_pct sugar_sweet_pct oil_pct
#>   <int>    <dbl>         <dbl>     <dbl>           <dbl>   <dbl>
#> 1     1     8.40          3.76      5.69            2.33    2.62
#> 2     2     5.09          4.37      7.81            2.79    2.00
#> 3     3     3.11          4.18      6.44            4.37    2.24
#> 4     4     1.96          2.64      5.07            1.86    1.66
#> 5     5     5.65          3.95      9.11            3.93    2.40
#> 6     6     2.95          5.02      4.67            3.93    1.50
```

## State crosswalk: NSS codes to NFHS-5 names

NSS uses 2-digit numeric state codes; NFHS-5 uses text labels from
`v024`. HCES 2022-23 covers all 36 states and UTs. Telangana (36) is now
a separate state from Andhra Pradesh (28). Chhattisgarh (22), Jharkhand
(20), and Uttarakhand (5) also appear separately, reflecting post-2000
state bifurcations.

``` r
# NSS 2-digit integer codes -> NFHS-5 v024 labels (as returned by nfhs5_decode)
nss_to_nfhs <- tibble::tribble(
  ~State, ~state_label,
  1L, "jammu & kashmir",
  2L, "himachal pradesh",
  3L, "punjab",
  5L, "uttarakhand",
  6L, "haryana",
  7L, "delhi",
  8L, "rajasthan",
  9L, "uttar pradesh",
  10L, "bihar",
  18L, "assam",
  19L, "west bengal",
  20L, "jharkhand",
  21L, "odisha",
  22L, "chhattisgarh",
  23L, "madhya pradesh",
  24L, "gujarat",
  27L, "maharashtra",
  28L, "andhra pradesh",
  29L, "karnataka",
  32L, "kerala",
  33L, "tamil nadu",
  36L, "telangana"
)
```

## NFHS-5 health outcomes

All four outcomes are pulled here so later sections can focus on
interpretation. Each call follows the same pattern: filter to valid
measurements, select design variables, compute a binary indicator,
estimate state means with survey weights.

``` r
# Helper to run the common svyby pipeline
.state_prev <- function(df, indicator, label_col) {
  design <- nfhs5_svydesign(df)
  survey::svyby(
    formula = reformulate(indicator),
    by      = ~ v024 + v024_label,
    design  = design,
    FUN     = survey::svymean,
    na.rm   = TRUE
  ) |>
    as_tibble() |>
    transmute(
      v024 = v024,
      state_label = tolower(v024_label),
      !!label_col := .data[[indicator]] * 100
    )
}

# High blood sugar: random capillary glucose > 140 mg/dL (NFHS-5 threshold)
state_diabetes <- nfhs5_table(con, "individual") |>
  filter(sb74 < 900) |>
  select(v024, v005, v021, v022, sb74) |>
  collect() |>
  nfhs5_decode(con, v024, table = "individual") |>
  mutate(high_glucose = as.integer(sb74 > 140L)) |>
  .state_prev("high_glucose", "diabetes_prev")

# Child stunting: height-for-age z-score < -2 SD (hw5 stored as z x 100)
state_stunting <- nfhs5_table(con, "mother_child") |>
  filter(hw5 < 9990, !is.na(hw5)) |>
  select(v024, v005, v021, v022, hw5) |>
  collect() |>
  nfhs5_decode(con, v024, table = "individual") |>
  mutate(stunted = as.integer(hw5 < -200L)) |>
  .state_prev("stunted", "stunting_prev")

# Women's anemia: haemoglobin < threshold (v457: 1-3 anemic, 4 not anemic)
state_anemia <- nfhs5_table(con, "individual") |>
  filter(v457 %in% 1:4) |>
  select(v024, v005, v021, v022, v457) |>
  collect() |>
  nfhs5_decode(con, v024, table = "individual") |>
  mutate(anemic = as.integer(v457 < 4L)) |>
  .state_prev("anemic", "anemia_prev")

# Hypertension: systolic blood pressure >= 140 mmHg
state_hypertension <- nfhs5_table(con, "individual") |>
  filter(sb18s > 50, sb18s < 500) |>
  select(v024, v005, v021, v022, sb18s) |>
  collect() |>
  nfhs5_decode(con, v024, table = "individual") |>
  mutate(hypertensive = as.integer(sb18s >= 140L)) |>
  .state_prev("hypertensive", "hypertension_prev")
```

``` r
# Base join: diet shares + state crosswalk (used by all five analyses)
base_join <- state_diet |> inner_join(nss_to_nfhs, by = "State")

combined_rice <- base_join |>
  inner_join(state_diabetes, by = "state_label") |>
  mutate(outlier = state_label == "jammu & kashmir")
combined_veg <- base_join |> inner_join(state_stunting, by = "state_label")
combined_pulse <- base_join |> inner_join(state_anemia, by = "state_label")
combined_sugar <- base_join |> inner_join(state_diabetes, by = "state_label")
combined_oil <- base_join |> inner_join(state_hypertension, by = "state_label")

cat(sprintf(
  "States matched per analysis: rice=%d  veg=%d  pulse=%d  sugar=%d  oil=%d\n",
  nrow(combined_rice), nrow(combined_veg), nrow(combined_pulse),
  nrow(combined_sugar), nrow(combined_oil)
))
#> States matched per analysis: rice=21  veg=21  pulse=21  sugar=21  oil=21
```

------------------------------------------------------------------------

## 1. Rice and high blood sugar

J&K sits at the far left of the rice distribution (wheat and meat
dominate its diet) but has some of the highest blood sugar readings in
the sample. That one point substantially changes the OLS slope, so both
the full-sample and J&K-excluded fits are shown.

``` r
fit_rice_all <- lm(diabetes_prev ~ rice_pct, data = combined_rice)

ggplot(combined_rice, aes(x = rice_pct, y = diabetes_prev, label = state_label)) +
  geom_smooth(
    method = "lm", se = TRUE,
    colour = "#666666", fill = "#dddddd", linewidth = 0.7
  ) +
  geom_point(aes(colour = outlier), size = 3) +
  ggrepel::geom_text_repel(aes(colour = outlier), size = 3, max.overlaps = 20) +
  scale_colour_manual(
    values = c("FALSE" = nfhs5_colours[["Urban"]], "TRUE" = "#d73027"),
    labels = c("FALSE" = "State", "TRUE" = "J&K (outlier)"),
    name   = NULL
  ) +
  scale_x_percent() +
  scale_y_percent() +
  annotate("text",
    x = Inf, y = Inf, hjust = 1.05, vjust = 1.5,
    size = 3, label = .lm_stats(fit_rice_all)
  ) +
  labs(
    x = "Household rice expenditure share (HCES 2022-23)",
    y = "Women with random glucose > 140 mg/dL, % (NFHS-5, 2019-21)",
    title = "Rice expenditure share vs. high blood sugar by state",
    caption = paste(
      "HCES 2022-23. NFHS-5: women aged 15-49, random capillary glucose > 140 mg/dL.",
      "States matched on name; n =", nrow(combined_rice), "states."
    )
  ) +
  theme_nfhs5()
#> `geom_smooth()` using formula = 'y ~ x'
#> Warning: The following aesthetics were dropped during statistical transformation: label.
#> ℹ This can happen when ggplot fails to infer the correct grouping structure in
#>   the data.
#> ℹ Did you forget to specify a `group` aesthetic or to convert a numerical
#>   variable into a factor?
```

![State-level rice expenditure share (HCES 2022-23) vs. high blood sugar
prevalence (NFHS-5, 2019-21). J&K highlighted in
red.](hces-diet-health_files/figure-html/scatter-rice-1.png)

State-level rice expenditure share (HCES 2022-23) vs. high blood sugar
prevalence (NFHS-5, 2019-21). J&K highlighted in red.

``` r
lm_excl <- lm(diabetes_prev ~ rice_pct, data = filter(combined_rice, !outlier))

cat(sprintf(
  "OLS slope  (all states): %.3f   %s\n",
  coef(fit_rice_all)["rice_pct"], .lm_stats(fit_rice_all)
))
#> OLS slope  (all states): 0.363   R² = 0.37   p = 0.003
cat(sprintf(
  "OLS slope  (excl. J&K):  %.3f   %s\n",
  coef(lm_excl)["rice_pct"], .lm_stats(lm_excl)
))
#> OLS slope  (excl. J&K):  0.374   R² = 0.45   p = 0.001
```

``` r
data_excl <- filter(combined_rice, !outlier)

ggplot(data_excl, aes(x = rice_pct, y = diabetes_prev, label = state_label)) +
  geom_smooth(
    method = "lm", se = TRUE,
    colour = "#666666", fill = "#dddddd", linewidth = 0.7
  ) +
  geom_point(size = 3, colour = nfhs5_colours[["Urban"]]) +
  ggrepel::geom_text_repel(size = 3, max.overlaps = 20) +
  scale_x_percent() +
  scale_y_percent() +
  annotate("text",
    x = Inf, y = Inf, hjust = 1.05, vjust = 1.5,
    size = 3, label = .lm_stats(lm_excl)
  ) +
  labs(
    x = "Household rice expenditure share (HCES 2022-23)",
    y = "Women with random glucose > 140 mg/dL, % (NFHS-5, 2019-21)",
    title = "Rice expenditure share vs. high blood sugar (J&K excluded)",
    caption = paste(
      "HCES 2022-23. NFHS-5: women aged 15-49, random capillary glucose > 140 mg/dL.",
      "J&K excluded; n =", nrow(data_excl), "states."
    )
  ) +
  theme_nfhs5()
#> `geom_smooth()` using formula = 'y ~ x'
#> Warning: The following aesthetics were dropped during statistical transformation: label.
#> ℹ This can happen when ggplot fails to infer the correct grouping structure in
#>   the data.
#> ℹ Did you forget to specify a `group` aesthetic or to convert a numerical
#>   variable into a factor?
```

![Rice expenditure share vs. high blood sugar, J&K
excluded.](hces-diet-health_files/figure-html/scatter-rice-excl-1.png)

Rice expenditure share vs. high blood sugar, J&K excluded.

### State map: high blood sugar

``` r
map_health_outcome(
  df = state_diabetes,
  fill_var = "diabetes_prev",
  title = "High blood sugar prevalence by state, NFHS-5",
  fill_label = "% high\nblood sugar",
  caption = paste0(
    "Source: NFHS-5 (2019-21). Women aged 15-49. ",
    "Random capillary glucose > 140 mg/dL. ",
    "Diverging scale centered at national mean (",
    round(mean(state_diabetes$diabetes_prev), 1), "%)."
  )
)
#> ✔ Geometry attached: 36 state feature(s), 36 matched to data.
```

![Women with random glucose \> 140 mg/dL by state, NFHS-5
2019-21.](hces-diet-health_files/figure-html/map-diabetes-1.png)

Women with random glucose \> 140 mg/dL by state, NFHS-5 2019-21.

------------------------------------------------------------------------

## 2. Vegetables and child stunting

States with higher vegetable expenditure shares might have lower
stunting rates if the diet is more diverse. The expected direction is
negative.

``` r
scatter_diet_health(
  data = combined_veg,
  x = "vegetable_pct",
  y = "stunting_prev",
  x_lab = "Household vegetable expenditure share (HCES 2022-23)",
  y_lab = "Children stunted (HAZ < -2 SD), % (NFHS-5, 2019-21)",
  title = "Vegetable expenditure share vs. child stunting by state",
  caption = paste(
    "HCES 2022-23 (vegetables, item codes 200-217).",
    "NFHS-5: children under 5, HAZ < -2 SD.",
    "States matched on name; n =", nrow(combined_veg), "states."
  ),
  color = nfhs5_colours[["Children"]]
)
#> `geom_smooth()` using formula = 'y ~ x'
#> Warning: The following aesthetics were dropped during statistical transformation: label.
#> ℹ This can happen when ggplot fails to infer the correct grouping structure in
#>   the data.
#> ℹ Did you forget to specify a `group` aesthetic or to convert a numerical
#>   variable into a factor?
```

![Household vegetable expenditure share vs. child stunting prevalence by
state.](hces-diet-health_files/figure-html/scatter-veg-1.png)

Household vegetable expenditure share vs. child stunting prevalence by
state.

``` r
lm_veg <- lm(stunting_prev ~ vegetable_pct, data = combined_veg)
cat(sprintf(
  "OLS slope (all states): %.3f   %s\n",
  coef(lm_veg)["vegetable_pct"], .lm_stats(lm_veg)
))
#> OLS slope (all states): 0.715   R² = 0.01   p = 0.634
```

### State map: child stunting

``` r
map_health_outcome(
  df = state_stunting,
  fill_var = "stunting_prev",
  title = "Child stunting prevalence by state, NFHS-5",
  fill_label = "% stunted\n(HAZ < -2)",
  caption = paste0(
    "Source: NFHS-5 (2019-21). Children under 5. ",
    "Stunted = height-for-age z-score < -2 SD. ",
    "Diverging scale centered at national mean (",
    round(mean(state_stunting$stunting_prev), 1), "%)."
  )
)
#> ✔ Geometry attached: 36 state feature(s), 36 matched to data.
```

![Child stunting prevalence (HAZ \< -2 SD) by state, NFHS-5
2019-21.](hces-diet-health_files/figure-html/map-stunting-1.png)

Child stunting prevalence (HAZ \< -2 SD) by state, NFHS-5 2019-21.

------------------------------------------------------------------------

## 3. Pulses and women’s anemia

Pulses (dal, chana, lentils) are a primary dietary iron source in Indian
diets. States with higher pulse expenditure shares might have lower
anemia rates in women.

``` r
scatter_diet_health(
  data = combined_pulse,
  x = "pulse_pct",
  y = "anemia_prev",
  x_lab = "Household pulse expenditure share (HCES 2022-23)",
  y_lab = "Women with any anemia, % (NFHS-5, 2019-21)",
  title = "Pulse expenditure share vs. women's anemia by state",
  caption = paste(
    "HCES 2022-23 (pulses, item codes 140-152, 158).",
    "NFHS-5: women aged 15-49, haemoglobin below WHO thresholds.",
    "States matched on name; n =", nrow(combined_pulse), "states."
  ),
  color = nfhs5_colours[["Mothers"]]
)
#> `geom_smooth()` using formula = 'y ~ x'
#> Warning: The following aesthetics were dropped during statistical transformation: label.
#> ℹ This can happen when ggplot fails to infer the correct grouping structure in
#>   the data.
#> ℹ Did you forget to specify a `group` aesthetic or to convert a numerical
#>   variable into a factor?
```

![Household pulse expenditure share vs. women's anemia prevalence by
state.](hces-diet-health_files/figure-html/scatter-pulse-1.png)

Household pulse expenditure share vs. women’s anemia prevalence by
state.

``` r
lm_pulse <- lm(anemia_prev ~ pulse_pct, data = combined_pulse)
cat(sprintf(
  "OLS slope (all states): %.3f   %s\n",
  coef(lm_pulse)["pulse_pct"], .lm_stats(lm_pulse)
))
#> OLS slope (all states): -1.157   R² = 0.06   p = 0.299
```

### State map: women’s anemia

``` r
map_health_outcome(
  df = state_anemia,
  fill_var = "anemia_prev",
  title = "Women's anemia prevalence by state, NFHS-5",
  fill_label = "% anemic",
  caption = paste0(
    "Source: NFHS-5 (2019-21). Women aged 15-49. ",
    "Anemic = haemoglobin below WHO thresholds for anaemia. ",
    "Diverging scale centered at national mean (",
    round(mean(state_anemia$anemia_prev), 1), "%)."
  )
)
#> ✔ Geometry attached: 36 state feature(s), 36 matched to data.
```

![Women's anemia prevalence by state, NFHS-5
2019-21.](hces-diet-health_files/figure-html/map-anemia-1.png)

Women’s anemia prevalence by state, NFHS-5 2019-21.

------------------------------------------------------------------------

## 4. Sugar, sweets, and high blood sugar

Sugar codes 200-209 cover refined sugar, jaggery, khandsari, candy, and
honey. Sweets codes 261-270 cover confectionery and mithai. Together
they capture the household’s sweetener and sweet-snack burden. Verify
these ranges in the HCES codebook if using a different NSS round.

``` r
scatter_diet_health(
  data = combined_sugar,
  x = "sugar_sweet_pct",
  y = "diabetes_prev",
  x_lab = "Sugar + sweets expenditure share (HCES 2022-23)",
  y_lab = "Women with random glucose > 140 mg/dL, % (NFHS-5, 2019-21)",
  title = "Sugar and sweets expenditure share vs. high blood sugar by state",
  caption = paste(
    "HCES 2022-23 (sugar 171-175, 178; prepared sweets/mithai code 4).",
    "NFHS-5: women aged 15-49, random capillary glucose > 140 mg/dL.",
    "States matched on name; n =", nrow(combined_sugar), "states."
  )
)
#> `geom_smooth()` using formula = 'y ~ x'
#> Warning: The following aesthetics were dropped during statistical transformation: label.
#> ℹ This can happen when ggplot fails to infer the correct grouping structure in
#>   the data.
#> ℹ Did you forget to specify a `group` aesthetic or to convert a numerical
#>   variable into a factor?
```

![Sugar and sweets expenditure share vs. high blood sugar prevalence by
state.](hces-diet-health_files/figure-html/scatter-sugar-1.png)

Sugar and sweets expenditure share vs. high blood sugar prevalence by
state.

``` r
lm_sugar <- lm(diabetes_prev ~ sugar_sweet_pct, data = combined_sugar)
cat(sprintf(
  "OLS slope (all states): %.3f   %s\n",
  coef(lm_sugar)["sugar_sweet_pct"], .lm_stats(lm_sugar)
))
#> OLS slope (all states): -1.404   R² = 0.31   p = 0.009
```

------------------------------------------------------------------------

## 5. Edible oils and hypertension

High cooking-oil consumption is a plausible route to elevated blood
pressure via caloric excess and saturated fat intake. The expected
direction is positive.

``` r
scatter_diet_health(
  data = combined_oil,
  x = "oil_pct",
  y = "hypertension_prev",
  x_lab = "Edible oil expenditure share (HCES 2022-23)",
  y_lab = "Women with SBP >= 140 mmHg, % (NFHS-5, 2019-21)",
  title = "Edible oil expenditure share vs. hypertension by state",
  caption = paste(
    "HCES 2022-23 (edible oils, item codes 180-185, 188).",
    "NFHS-5: women aged 15-49, systolic blood pressure >= 140 mmHg.",
    "States matched on name; n =", nrow(combined_oil), "states."
  )
)
#> `geom_smooth()` using formula = 'y ~ x'
#> Warning: The following aesthetics were dropped during statistical transformation: label.
#> ℹ This can happen when ggplot fails to infer the correct grouping structure in
#>   the data.
#> ℹ Did you forget to specify a `group` aesthetic or to convert a numerical
#>   variable into a factor?
```

![Edible oil expenditure share vs. hypertension prevalence by
state.](hces-diet-health_files/figure-html/scatter-oil-1.png)

Edible oil expenditure share vs. hypertension prevalence by state.

``` r
lm_oil <- lm(hypertension_prev ~ oil_pct, data = combined_oil)
cat(sprintf(
  "OLS slope (all states): %.3f   %s\n",
  coef(lm_oil)["oil_pct"], .lm_stats(lm_oil)
))
#> OLS slope (all states): -0.059   R² = 0.00   p = 0.933
```

### State map: hypertension

``` r
map_health_outcome(
  df = state_hypertension,
  fill_var = "hypertension_prev",
  title = "Hypertension prevalence by state, NFHS-5",
  fill_label = "% hypert-\nensive",
  caption = paste0(
    "Source: NFHS-5 (2019-21). Women aged 15-49. ",
    "Hypertensive = systolic blood pressure >= 140 mmHg. ",
    "Diverging scale centered at national mean (",
    round(mean(state_hypertension$hypertension_prev), 1), "%)."
  )
)
#> ✔ Geometry attached: 36 state feature(s), 36 matched to data.
```

![Hypertension prevalence (SBP \>= 140 mmHg) by state, NFHS-5
2019-21.](hces-diet-health_files/figure-html/map-hypertension-1.png)

Hypertension prevalence (SBP \>= 140 mmHg) by state, NFHS-5 2019-21.

------------------------------------------------------------------------

## Upgrading to HCES 2023-24

HCES 2022-23 and NFHS-5 (2019-21) overlap within the same decade, but a
future NFHS-6 round will be better paired with HCES 2023-24 (if
released). The crosswalk and food-group item codes will carry over
unchanged. To upgrade, download the new archive from MoSPI and update
`hces_dir` at the top of this vignette.

``` r
nfhs5_disconnect(con)
```
