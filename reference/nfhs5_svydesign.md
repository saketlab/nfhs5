# Create a survey design from NFHS-5 data

Wraps
[`survey::svydesign()`](https://rdrr.io/pkg/survey/man/svydesign.html)
with the correct configuration for NFHS-5: stratified two-stage cluster
sampling with PSU IDs nested within strata.

## Usage

``` r
nfhs5_svydesign(df)
```

## Arguments

- df:

  A collected data frame with columns `v005`, `v021`, and `v022`.
  Typically the result of
  [`nfhs5_domain()`](https://saketkc.github.io/nfhs5/reference/nfhs5_domain.md)
  or
  [`nfhs5_table()`](https://saketkc.github.io/nfhs5/reference/nfhs5_table.md)
  followed by
  [`dplyr::collect()`](https://dplyr.tidyverse.org/reference/compute.html).

## Value

A [survey::svydesign](https://rdrr.io/pkg/survey/man/svydesign.html)
object. Pass to
[`survey::svymean()`](https://rdrr.io/pkg/survey/man/surveysummary.html),
[`survey::svyby()`](https://rdrr.io/pkg/survey/man/svyby.html),
[`survey::svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html), and
related functions.

## Details

The data frame must contain `v005` (sample weight), `v021` (PSU), and
`v022` (stratum). All
[`nfhs5_domain()`](https://saketkc.github.io/nfhs5/reference/nfhs5_domain.md)
results include these columns.

### Design variables

- `v005`: sample weight (integer; divide by 1e6 for the probability
  weight).

- `v021`: primary sampling unit (PSU/cluster).

- `v022`: sampling stratum (state crossed with urban/rural).

`nest = TRUE` is required because PSU IDs restart within each stratum,
not globally across the sample.

### Lonely PSUs

Several NFHS-5 strata have only one PSU (small states and Union
Territories with a single cluster). By default, the `survey` package
throws an error for such strata. This function sets
`options(survey.lonely.psu = "adjust")`, which treats the lone PSU as
deviating zero from the stratum mean and contributes nothing to the
variance estimate for that stratum.

## Examples

``` r
if (FALSE) { # \dontrun{
anemia <- nfhs5_domain(con, "anemia", decode = FALSE) |>
  dplyr::filter(v457 %in% 1:4) |>
  dplyr::collect() |>
  dplyr::mutate(anemic = as.integer(v457 < 4L))

design <- nfhs5_svydesign(anemia)

# Weighted national prevalence with design-based SE
survey::svymean(~anemic, design)

# By urban/rural
survey::svyby(~anemic, ~v025, design, survey::svymean)

# Survey-weighted logistic regression
fit <- survey::svyglm(
  anemic ~ v025 + v190,
  design = design,
  family = quasibinomial()
)
} # }
```
