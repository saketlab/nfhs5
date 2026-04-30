# Plan: fill vignette gaps

Reference: `gaps.md`. All variable names verified against
`~/data/nfhs5/` parquet files.

------------------------------------------------------------------------

## Execution order

Work in priority order. Each item is self-contained — later items do not
depend on earlier ones finishing.

------------------------------------------------------------------------

## Item 1 — `vignettes/child-malnutrition.Rmd`

**Why first.** The `nutrition` domain and `mother_child` view are the
most important undemonstrated API surfaces. This vignette doubles as the
canonical cross-table workflow example.

### Sections

**1. Variable discovery**

``` r
nfhs5_find(con, "stunting")
nfhs5_find(con, "wasting")
nfhs5_var_label(con, "hw5", table = "children")   # Height/Age z-score ×100
nfhs5_var_label(con, "hw8", table = "children")   # Weight/Age z-score ×100
nfhs5_var_label(con, "hw11", table = "children")  # Weight/Height z-score ×100
```

**2. National prevalence**  
Filter out flagged cases (`hw5 < 9996`). Stunted = `hw5 < -200` (HAZ \<
-2 SD).

``` r
nut <- nfhs5_domain(con, "nutrition", decode = FALSE) |>
  filter(!is.na(hw5), hw5 < 9996) |>
  collect() |>
  mutate(
    stunted    = as.integer(hw5  < -200L),
    wasted     = as.integer(hw11 < -200L),
    underweight = as.integer(hw8  < -200L)
  )
design <- nfhs5_svydesign(nut)
svymean(~stunted + wasted + underweight, design, na.rm = TRUE)
```

**3. State bar chart** — reorder by stunting prevalence; horizontal bars
with `geom_errorbarh()` from `svyby()` confidence intervals.

**4. District map** —
[`nfhs5_by_district()`](https://saketkc.github.io/nfhs5/reference/nfhs5_by_district.md) +
[`nfhs5_attach_geometry()`](https://saketkc.github.io/nfhs5/reference/nfhs5_attach_geometry.md).

**5. Stunting by wealth quintile and residence** — same pattern as
anemia vignette: `svyby(~stunted, ~v190, design, svymean)`.

**6. Cross-table: stunting + maternal anemia** — the key differentiator.

``` r
# nfhs5_cross() auto-selects mother_child view
nut_anemia <- nfhs5_cross(con, c("hw5", "v457")) |>
  filter(!is.na(hw5), hw5 < 9996, v457 %in% 1:4) |>
  collect() |>
  mutate(
    stunted = as.integer(hw5 < -200L),
    anemic_mother = as.integer(v457 < 4L)
  )
design2 <- nfhs5_svydesign(nut_anemia)
svyby(~stunted, ~anemic_mother, design2, svymean, na.rm = TRUE)
```

This is the first vignette to demonstrate
[`nfhs5_cross()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cross.md)
with actual output.

**7. Short survey-weighted regression** — stunting on maternal
education, wealth, residence (mirrors regression vignette but with child
outcome).

### Domain change needed

None. `nutrition` domain already includes `hw5`, `hw8`, `hw11`, `v457`,
`v445`, and the survey design variables.

### pkgdown.yml addition

``` yaml
- text: Child malnutrition
  href: articles/child-malnutrition.html
```

------------------------------------------------------------------------

## Item 2 — `vignettes/fertility-contraception.Rmd`

### Sections

**1. Children ever born by age group**

``` r
fert <- nfhs5_domain(con, "reproductive_health", decode = FALSE) |>
  filter(v201 >= 0, v012 >= 15) |>
  collect() |>
  mutate(age_grp = cut(v012, breaks = c(15,20,25,30,35,40,45,50),
                       right = FALSE, labels = FALSE))
design <- nfhs5_svydesign(fert)
svyby(~v201, ~age_grp, design, svymean, na.rm = TRUE)
```

**2. Contraceptive prevalence rate by method**  
`v312` coding verified: 0=not using, 1=pill, 2=IUD, 3=injections, 5=male
condom, 6=female sterilization, 7=male sterilization, 8=periodic
abstinence, 9=withdrawal, 10=other modern, 11=other traditional.
Collapse to: - Modern methods: 1–7, 10 - Traditional: 8, 9, 11 - None: 0

``` r
fert <- fert |>
  mutate(
    method_type = case_when(
      v312 %in% c(1:7, 10) ~ "Modern",
      v312 %in% c(8, 9, 11) ~ "Traditional",
      v312 == 0 ~ "None",
      TRUE ~ NA_character_
    )
  )
```

Stacked bar by state. Map of modern method CPR by district.

**3. Unmet need**  
`v626a` coding verified: 1=unmet/spacing, 2=unmet/limiting,
3=using/spacing, 4=using/limiting, 7=no unmet need, 9=infecund. Standard
DHS definition of total unmet need = `v626a %in% 1:2`.

``` r
fert <- fert |> mutate(unmet = as.integer(v626a %in% 1:2))
svyby(~unmet, ~v024, design, svymean, na.rm = TRUE)
```

Map total unmet need by state.

**4. Demand satisfied** — `(using / (using + unmet)) × 100` (SDG 3.7.1
numerator). Standard output in NFHS-5 reports.

### Domain change needed

Add `v626a` to the `reproductive_health` domain in `R/domains.R`:

``` r
reproductive_health = list(
  vars = c(
    ...,
    "v626a"   # unmet need for contraception (definition 3)  <-- ADD
  ),
  ...
)
```

`v012` (current age) also needed; it’s not in the domain. Add it or pull
from `nfhs5_table(con, "individual")` with a `select()`.

### pkgdown.yml addition

``` yaml
- text: Fertility and contraception
  href: articles/fertility-contraception.html
```

------------------------------------------------------------------------

## Item 3 — `vignettes/child-survival.Rmd`

### Sections

**1. Restricting to the five-year reference window**  
`v008` is the interview date (CMC). Births in the window:
`v008 - b3 <= 60` (five years = 60 months). Verified: `v008` in
individual table, `b3` in births table. Use
`nfhs5_cross(con, c("b3", "b5", "b7", "v008"))` to auto-join.

``` r
# v008 is in individual, b3/b5/b7 in births -> nfhs5_cross picks mother_birth
surv_raw <- nfhs5_cross(con, c("b3", "b5", "b7", "v008")) |>
  filter(!is.na(b3), !is.na(b5), !is.na(v008)) |>
  collect() |>
  filter(v008 - b3 <= 60, v008 - b3 >= 0)  # births in 5-year window
```

**2. Compute deaths**

``` r
surv <- surv_raw |>
  mutate(
    died_u5  = as.integer(b5 == 0L & (is.na(b7) | b7 < 60L)),
    died_inf = as.integer(b5 == 0L & (is.na(b7) | b7 < 12L))
  )
```

Note: `b7` is continuous (months, imputed), verified zero value labels.
When `b5 == 0` and `b7` is NA, treat as early neonatal death.

**3. National weighted rates**

``` r
design <- nfhs5_svydesign(surv)
svymean(~died_u5 + died_inf, design, na.rm = TRUE)
```

Multiply by 1000 to get per-1000 live births (standard expression).

**4. State bar chart and map** — under-5 mortality rate by state.
Horizontal bar ordered by rate with standard error whiskers.

**5. Trend note** — brief section noting what changed since NFHS-4
(2015-16) using published headline numbers; the data comparison itself
is out of scope since NFHS-4 parquet is a separate package.

### Domain change needed

None — `b5`, `b7`, `b3` already in the `births` domain. `v008` is
available via
[`nfhs5_cross()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cross.md)
which merges with individual on `caseid`.

### pkgdown.yml addition

``` yaml
- text: Child survival
  href: articles/child-survival.html
```

------------------------------------------------------------------------

## Item 4 — `vignettes/marriage-adolescent-fertility.Rmd`

### Sections

**1. Age at first marriage**  
`v511` is already a numeric age-in-years variable (not a CMC). Verified
label: “age at first cohabitation”. No CMC conversion needed for this
variable.

``` r
mar <- nfhs5_domain(con, "marriage", decode = FALSE) |>
  filter(v501 %in% 1:5, !is.na(v511), v511 < 97) |>  # 97/98/99 = missing
  collect()
design <- nfhs5_svydesign(mar)
svyby(~v511, ~v024, design, svymean, na.rm = TRUE)  # mean age at first marriage by state
```

**2. Child marriage (married before 18)**  
`v508` has no value labels — confirmed as CMC. `v011` is the woman’s
birth date CMC. Age at marriage in years = `(v508 - v011) / 12`.

``` r
mar <- mar |>
  mutate(
    age_at_marriage_yrs = (v508 - v011) / 12,
    child_marriage = as.integer(age_at_marriage_yrs < 18)
  )
svyby(~child_marriage, ~v024, design2, svymean, na.rm = TRUE)
```

Map child marriage prevalence by state. This is SDG 5.3.1.

**3. Adolescent fertility**  
Women aged 15–19 (`v012 %in% 15:19`) who have had at least one birth
(`v201 >= 1`). Rate = percentage of 15–19 year-olds with any birth.

``` r
adol <- nfhs5_table(con, "individual") |>
  filter(v012 %in% 15:19) |>
  select(v012, v201, v024, v025, v005, v021, v022) |>
  collect() |>
  mutate(any_birth = as.integer(v201 >= 1L))
design_adol <- nfhs5_svydesign(adol)
svyby(~any_birth, ~v024, design_adol, svymean, na.rm = TRUE)
```

**4. Urban–rural gap** — dot plot comparing child marriage and
adolescent fertility rates, urban vs rural, by state (patchwork of two
panels).

### Domain change needed

`v508` (date of first cohabitation CMC) and `v011` (woman’s birth date
CMC) are not in the `marriage` domain. Add both:

``` r
marriage = list(
  vars = c(
    ...,
    "v508",  # date of first cohabitation (CMC)  <-- ADD
    "v011"   # woman's date of birth (CMC)       <-- ADD
  ),
  ...
)
```

### pkgdown.yml addition

``` yaml
- text: Marriage and adolescent fertility
  href: articles/marriage-adolescent-fertility.html
```

------------------------------------------------------------------------

## Item 5 — `vignettes/variable-discovery.Rmd`

The purpose is to demonstrate
[`nfhs5_var_manifest()`](https://saketkc.github.io/nfhs5/reference/nfhs5_var_manifest.md),
[`nfhs5_codebook()`](https://saketkc.github.io/nfhs5/reference/nfhs5_codebook.md),
and
[`nfhs5_cross()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cross.md)
together as a discovery-to-analysis workflow.

### Sections

**1. Browsing the codebook**

``` r
nfhs5_codebook(con, table = "individual", browse = FALSE) |>
  filter(grepl("nutrition|food|diet", variable_label, ignore.case = TRUE))
```

**2. Variable manifest for exploration**

``` r
manifest <- nfhs5_var_manifest(con, table = "individual")
dplyr::count(manifest, topic, sort = TRUE)
```

Show the topic breakdown table. Motivate embedding.

**3. Text embedding workflow** (eval=FALSE, requires rollama or text
package) Show the full embedding → UMAP → ggplot pipeline from the
docstring, with inline commentary explaining each step. Mark chunks
`eval=FALSE`.

**4.
[`nfhs5_cross()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cross.md)
— from variable names to data**

``` r
# I want child stunting and maternal BMI from different tables
nfhs5_cross(con, c("hw5", "v445")) |>
  filter(!is.na(hw5), hw5 < 9996, !is.na(v445), v445 < 9996) |>
  collect() |>
  mutate(
    haz        = hw5 / 100,
    bmi_mother = v445 / 100
  ) |>
  ggplot(aes(x = bmi_mother, y = haz)) +
  geom_hex(bins = 60) +
  theme_nfhs5()
```

**5. Fuzzy search**

``` r
nfhs5_find(con, "anemea", fuzzy = TRUE)   # typo still works
nfhs5_find(con, "stuntng", fuzzy = TRUE)
```

### pkgdown.yml addition

``` yaml
- text: Variable discovery
  href: articles/variable-discovery.html
```

------------------------------------------------------------------------

## Item 6 — Concentration index section in `anemia.Rmd`

**Add to the end of the existing vignette.** Does not require a new
file.

``` r
# v191 = wealth index factor score (continuous, ~5 decimal places)
# Standard concentration index: C = 2 * cov(h, r) / mean(h)
# where r = fractional rank of wealth score
ineq_data <- nfhs5_domain(con, "anemia", decode = FALSE) |>
  filter(v457 %in% 1:4) |>
  select(v191, v457, v005, v021, v022) |>
  collect() |>
  mutate(anemic = as.integer(v457 < 4L)) |>
  arrange(v191) |>
  mutate(rank = (seq_along(v191) - 0.5) / n())   # fractional rank

# Wagstaff concentration index
design_ineq <- nfhs5_svydesign(ineq_data)
ci <- 2 * cov(ineq_data$rank, ineq_data$anemic * ineq_data$v005) /
      weighted.mean(ineq_data$anemic, ineq_data$v005)
```

Negative CI = pro-poor concentration of anemia (poorer women more
anemic). Plot the concentration curve (Lorenz-style) alongside the
diagonal.

------------------------------------------------------------------------

## Changes required in `R/domains.R`

Two domain additions needed (Items 2 and 4 above):

``` r
# reproductive_health: add v626a and v012
vars = c(
  "caseid", "v024", "sdist", "v025", "v190",
  "v005", "v021", "v022",
  "v201", "v312", "v302", "v228", "v213",
  "v626a",   # <-- ADD: unmet need (definition 3)
  "v012"     # <-- ADD: current age (needed for age-group analysis)
),

# marriage: add v508 and v011
vars = c(
  "caseid", "v024", "sdist", "v025", "v190",
  "v005", "v021", "v022",
  "v501", "v511", "v508", "v012",
  "v508",   # already present
  "v011"    # <-- ADD: woman's date of birth CMC (for age-at-marriage calc)
),
```

------------------------------------------------------------------------

## Changes required in `_pkgdown.yml`

Add five entries to the articles navbar menu (after `hces-diet-health`):

``` yaml
- text: Child malnutrition
  href: articles/child-malnutrition.html
- text: Fertility and contraception
  href: articles/fertility-contraception.html
- text: Child survival
  href: articles/child-survival.html
- text: Marriage and adolescent fertility
  href: articles/marriage-adolescent-fertility.html
- text: Variable discovery
  href: articles/variable-discovery.html
```

------------------------------------------------------------------------

## Effort per item

| Item | New file                            | Domain edit           | pkgdown edit | Estimated R code chunks |
|------|-------------------------------------|-----------------------|--------------|-------------------------|
| 1    | `child-malnutrition.Rmd`            | No                    | Yes          | ~10                     |
| 2    | `fertility-contraception.Rmd`       | Yes (add v626a, v012) | Yes          | ~8                      |
| 3    | `child-survival.Rmd`                | No                    | Yes          | ~7                      |
| 4    | `marriage-adolescent-fertility.Rmd` | Yes (add v011)        | Yes          | ~8                      |
| 5    | `variable-discovery.Rmd`            | No                    | Yes          | ~6 (3 eval=FALSE)       |
| 6    | Section in `anemia.Rmd`             | No                    | No           | ~3                      |
