# Vignette gaps

Six vignettes exist. Listed below are the gaps identified by reviewing
the full package API against standard demographic and public health
use-cases for NFHS-5.

------------------------------------------------------------------------

## Existing vignettes

| File                          | Topic                                       | Functions exercised                                                                                                               |
|-------------------------------|---------------------------------------------|-----------------------------------------------------------------------------------------------------------------------------------|
| `anemia.Rmd`                  | Anemia prevalence                           | `anemia` domain, maps, wealth/residence breakdown                                                                                 |
| `regression.Rmd`              | Survey-weighted logistic regression         | [`nfhs5_svydesign()`](https://saketkc.github.io/nfhs5/reference/nfhs5_svydesign.md), `svyglm()`, forest plot                      |
| `birth-patterns.Rmd`          | Gender sequences, age at birth              | `births` domain, [`nfhs5_birth_sequences()`](https://saketkc.github.io/nfhs5/reference/nfhs5_birth_sequences.md), CMC utils, maps |
| `birth-month-seasonality.Rmd` | Birth month for children/mothers/fathers    | [`nfhs5_cmc_month()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cmc_month.md), state heatmap                                |
| `hces-diet-health.Rmd`        | Linking HCES expenditure to health outcomes | `mospiR`, `nesstarR`, [`nfhs5_svydesign()`](https://saketkc.github.io/nfhs5/reference/nfhs5_svydesign.md)                         |
| `for-stata-users.Rmd`         | Stata↔︎R translation                         | All survey design functions                                                                                                       |

------------------------------------------------------------------------

## Gap 1 — Child malnutrition (highest priority)

**What is missing.** No vignette uses the `nutrition` domain, which
contains stunting (`hw5`), underweight (`hw8`), and wasting (`hw11`) —
the three WHO child anthropometry indices. These are the headline SDG
2.2 indicators and the most-cited NFHS-5 outputs globally. The
`mother_child` pre-joined view (the package’s most powerful cross-table
join) is unused in any vignette.

**Package functions not demonstrated.** -
`nfhs5_domain(con, "nutrition")` - `nfhs5_cross(con, c("hw5", "v457"))`
— child stunting + mother anemia from two tables -
`nfhs5_table(con, "mother_child")` — direct access to the pre-joined
view

**Demographic rationale.** India had the world’s largest absolute number
of stunted children at the time of NFHS-5. Every nutritional
epidemiologist evaluating this package will search for stunting first.
Finding nothing stops them from using the package.

**Proposed vignette:** `child-malnutrition.Rmd`

------------------------------------------------------------------------

## Gap 2 — Fertility and family planning (high priority)

**What is missing.** The `reproductive_health` domain exists but no
vignette uses it. DHS surveys were designed around fertility and
contraception. Missing analyses:

- Mean children ever born (`v201`) by age group and state — the simplest
  fertility summary
- Contraceptive prevalence rate (CPR) by method (`v312`), urban/rural,
  and wealth quintile — standard DHS output table
- Unmet need for family planning: women who want to stop or space births
  but use no contraception — constructed from `v312`, `v302`, `v213`,
  and fertility preference variables

**Package functions not demonstrated.** -
`nfhs5_domain(con, "reproductive_health")` -
[`nfhs5_decode()`](https://saketkc.github.io/nfhs5/reference/nfhs5_decode.md)
on method-coded `v312` (15+ categories) -
[`nfhs5_svydesign()`](https://saketkc.github.io/nfhs5/reference/nfhs5_svydesign.md)
applied to CPR estimation

**Demographic rationale.** Contraceptive prevalence and unmet need are
SDG 3.7 targets and core inputs to every national family planning
programme review.

**Proposed vignette:** `fertility-contraception.Rmd`

------------------------------------------------------------------------

## Gap 3 — Child survival / under-5 mortality (high priority)

**What is missing.** Variables `b5` (child alive, 0/1) and `b7` (age at
death in months) are already included in the `births` domain but appear
in no vignette. Direct estimation of under-5 and infant mortality from
the births table is the standard DHS approach and requires only the
variables already exposed.

**Key steps for the analysis.** 1. Restrict to births in the 5 years
before the survey interview date (`v008 - b3 <= 60`), using the CMC
utilities already exported. 2. Identify deaths before age 5 (`b5 == 0`
and `b7 < 60`) and before age 1 (`b7 < 12`). 3. Compute weighted rates
by state using
[`nfhs5_svydesign()`](https://saketkc.github.io/nfhs5/reference/nfhs5_svydesign.md).

**Package functions not demonstrated.** -
[`nfhs5_cmc_year()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cmc_year.md)
/
[`nfhs5_cmc_date()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cmc_date.md)
applied to restrict the birth window - `b5`, `b7` columns in the
`births` domain - Survey-weighted mortality rate estimation

**Demographic rationale.** Under-5 and infant mortality are SDG 3.2
targets. They appear in every NFHS-5 state factsheet.

**Proposed vignette:** `child-survival.Rmd`

------------------------------------------------------------------------

## Gap 4 — Child marriage and adolescent fertility (medium priority)

**What is missing.** The `marriage` domain is unused. The CMC utilities
([`nfhs5_cmc_year()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cmc_year.md),
[`nfhs5_cmc_date()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cmc_date.md))
are demonstrated only in birth-month contexts. Child marriage (before
age 18) is an SDG 5.3.1 indicator computed directly from `v508` (date of
first cohabitation) and `v011` (woman’s date of birth). Adolescent
fertility (any birth among 15–19 year-olds) uses `v012` and `v201` from
the individual table.

**Package functions not demonstrated.** -
`nfhs5_domain(con, "marriage")` -
`nfhs5_cmc_year(v508) - nfhs5_cmc_year(v011)` — age at marriage - Age
filtering via `v012 %in% 15:19` combined with `v201`

**Proposed vignette:** `marriage-adolescent-fertility.Rmd`

------------------------------------------------------------------------

## Gap 5 — Variable discovery and cross-table workflow (medium priority)

**What is missing.** Two recently added functions have no vignette:
[`nfhs5_var_manifest()`](https://saketkc.github.io/nfhs5/reference/nfhs5_var_manifest.md)
(returns all variables with questionnaire-section topics, ready for text
embedding) and
[`nfhs5_cross()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cross.md)
(automatically selects the right pre-joined view for a set of variable
names from different tables). Both are package differentiators.
[`nfhs5_cross()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cross.md)
appears in one “Going further” code block in `regression.Rmd` without
output.
[`nfhs5_var_manifest()`](https://saketkc.github.io/nfhs5/reference/nfhs5_var_manifest.md)
appears only in its own docstring.

**Package functions not demonstrated.** - `nfhs5_var_manifest(con)` —
full variable inventory with topic labels - `nfhs5_codebook(con)` —
interactive DT viewer - `nfhs5_cross(con, c("hw5", "v457"))` —
auto-resolved cross-table query

**Proposed vignette:** `variable-discovery.Rmd`

------------------------------------------------------------------------

## Gap 6 — Health equity / concentration index (lower priority)

**What is missing.** The anemia vignette shows a bar chart by wealth
quintile but stops short of quantifying inequality. The concentration
index (and its decomposition) is the standard tool in health equity
research. NFHS-5 provides the continuous wealth factor score `v191`
needed for it. The `ineq` or `acid` R packages compute it from weighted
microdata and feed directly from a `svydesign` object.

**Proposed addition:** A section added to `anemia.Rmd` or a standalone
`health-equity.Rmd`.

------------------------------------------------------------------------

## Summary

| Priority | New vignette                        | Domain/functions                                                                                                                                                                                                                                          | SDG link  |
|----------|-------------------------------------|-----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|-----------|
| 1        | `child-malnutrition.Rmd`            | `nutrition`, [`nfhs5_cross()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cross.md), `mother_child` view                                                                                                                                             | SDG 2.2   |
| 2        | `fertility-contraception.Rmd`       | `reproductive_health`, [`nfhs5_svydesign()`](https://saketkc.github.io/nfhs5/reference/nfhs5_svydesign.md)                                                                                                                                                | SDG 3.7   |
| 3        | `child-survival.Rmd`                | `births`, `b5`/`b7`, CMC utils                                                                                                                                                                                                                            | SDG 3.2   |
| 4        | `marriage-adolescent-fertility.Rmd` | `marriage`, CMC utils                                                                                                                                                                                                                                     | SDG 5.3.1 |
| 5        | `variable-discovery.Rmd`            | [`nfhs5_var_manifest()`](https://saketkc.github.io/nfhs5/reference/nfhs5_var_manifest.md), [`nfhs5_cross()`](https://saketkc.github.io/nfhs5/reference/nfhs5_cross.md), [`nfhs5_codebook()`](https://saketkc.github.io/nfhs5/reference/nfhs5_codebook.md) | —         |
| 6        | Section in `anemia.Rmd`             | `v191`, concentration index                                                                                                                                                                                                                               | SDG 10.4  |
