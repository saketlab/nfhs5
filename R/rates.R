.nfhs5_rate_groups <- function(by) {
  by <- match.arg(by, c("national", "state", "residence", "state_residence"))
  switch(by,
    national = character(),
    state = "v024",
    residence = "v025",
    state_residence = c("v024", "v025")
  )
}


#' Fertility rates: TFR and age-specific fertility rates
#'
#' Calculates period fertility rates from the birth histories of the women.
#' It uses births and woman-years of exposure in the 36 months before each
#' interview, as in the DHS reports. The total fertility rate is five times
#' the sum of the age-specific rates for ages 15-49. The 15-19 rate is the
#' adolescent fertility rate of the NFHS-5 fact sheets.
#'
#' The calculation runs in DuckDB and gives only point estimates. For
#' standard errors, use the DHS.rates package.
#'
#' @param con Connection from [nfhs5_connect()].
#' @param by `"national"`, `"state"`, `"residence"` or `"state_residence"`.
#' @param months Length of the reference period in months. Default `36`.
#' @return A tibble with the group columns (`v024`, `v025`), `age_group`
#'   (`"15-19"` to `"45-49"`, plus `"TFR"`), and `rate`: births per 1,000
#'   women per year for the age groups, children per woman for the TFR.
#' @export
#' @seealso [nfhs5_child_mortality()]
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' nfhs5_fertility(con)
#' nfhs5_fertility(con, by = "state") |> dplyr::filter(age_group == "TFR")
#' nfhs5_disconnect(con)
nfhs5_fertility <- function(con, by = "national", months = 36) {
  .nfhs5_check_con(con)
  groups <- .nfhs5_rate_groups(by)
  months <- .check_count(months, "months")
  d <- .NFHS5_DESIGN$individual
  b3_cols <- sort(grep("^b3_[0-9]+$", .nfhs5_fields(con, "individual"), value = TRUE))
  if (!length(b3_cols)) {
    cli::cli_abort("No {.code b3_*} birth-date columns found in {.val individual}.")
  }
  b3 <- paste(b3_cols, collapse = ", ")
  # exposure: months of age a - months .. a - 1 in each 5-year group g
  sql <- sprintf(
    "
    WITH w AS (SELECT %4$s / %3$.0f AS w, v008, v011, %5$s AS v024, %6$s AS v025, [%1$s] AS b FROM individual),
    g AS (
      SELECT w, v024, v025, a, unnest(range(CAST(floor((a - %2$d) / 60) AS BIGINT), CAST(floor((a - 1) / 60) AS BIGINT) + 1)) AS ag
      FROM (SELECT w, v024, v025, v008 - v011 AS a FROM w)),
    expo AS (
      SELECT v024, v025, CAST(ag AS INTEGER) AS ag,
        sum(w * (least(a - 1, 60 * ag + 59) - greatest(a - %2$d, 60 * ag) + 1)) / 12 AS py
      FROM g GROUP BY ALL),
    bir AS (
      SELECT v024, v025, CAST(floor((b3 - v011) / 60) AS INTEGER) AS ag, sum(w) AS births
      FROM (SELECT w, v008, v011, v024, v025, unnest(b) AS b3 FROM w)
      WHERE b3 BETWEEN v008 - %2$d AND v008 - 1 GROUP BY ALL)
    SELECT e.v024, e.v025, e.ag, e.py, coalesce(b.births, 0) AS births
    FROM expo e LEFT JOIN bir b USING (v024, v025, ag) WHERE e.ag BETWEEN 3 AND 9",
    b3, months, .NFHS5_WT_SCALE, d[["weight"]], d[["state"]], d[["res"]]
  )
  cells <- tibble::as_tibble(DBI::dbGetQuery(con, sql))

  asfr <- cells |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c(groups, "ag")))) |>
    dplyr::summarise(rate = 1000 * sum(.data$births) / sum(.data$py), .groups = "drop") |>
    dplyr::mutate(age_group = paste0(5 * .data$ag, "-", 5 * .data$ag + 4))
  tfr <- asfr |>
    dplyr::group_by(dplyr::across(dplyr::all_of(groups))) |>
    dplyr::summarise(rate = 5 * sum(.data$rate) / 1000, .groups = "drop") |>
    dplyr::mutate(age_group = "TFR")
  dplyr::bind_rows(dplyr::select(asfr, -"ag"), tfr) |>
    dplyr::relocate(dplyr::all_of(groups), "age_group", "rate")
}


#' Early childhood mortality rates
#'
#' Calculates neonatal, postneonatal, infant, child and under-five mortality
#' rates (deaths per 1,000 live births) with the DHS synthetic-cohort life
#' table, from births in the five years before each interview. The calculation
#' follows children through the age segments 0, 1-2, 3-5, 6-11, 12-23, 24-35,
#' 36-47 and 48-59 months. It uses the DHS rules for birth cohorts that are
#' only partially in the period.
#'
#' The calculation runs in DuckDB and gives only point estimates. For
#' standard errors, use the DHS.rates package. Its point estimates are the
#' same as these.
#'
#' @inheritParams nfhs5_fertility
#' @param months Length of the reference period in months. Default `60`.
#' @return A tibble with the group columns (`v024`, `v025`), `measure`
#'   (`"NNMR"`, `"PNNMR"`, `"IMR"`, `"CMR"`, `"U5MR"`) and `rate` (per
#'   1,000 live births).
#' @export
#' @seealso [nfhs5_fertility()]
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' nfhs5_child_mortality(con, by = "residence")
#' nfhs5_disconnect(con)
nfhs5_child_mortality <- function(con, by = "national", months = 60) {
  .nfhs5_check_con(con)
  groups <- .nfhs5_rate_groups(by)
  months <- .check_count(months, "months")
  d <- .NFHS5_DESIGN$individual
  # DHS cohorts: across the period start count half; across the interview, half exposure and all deaths
  sql <- sprintf("
    WITH k AS (SELECT %3$s / %2$.0f AS w, v008 - %1$d AS tl, v008 AS tu, %4$s AS v024, %5$s AS v025, b3, b5, b7 FROM births
      WHERE b3 >= v008 - %1$d - 60), -- no segment goes past 60 months
    s AS (SELECT * FROM (VALUES (0, 1), (1, 3), (3, 6), (6, 12), (12, 24), (24, 36), (36, 48), (48, 60)) t(a, b)),
    x AS (
      SELECT k.*, s.a,
        CASE WHEN b3 >= tl - s.b AND b3 < tl - s.a THEN 0.5
             WHEN b3 >= tl - s.a AND b3 < tu - s.b THEN 1.0
             WHEN b3 >= tu - s.b AND b3 < tu - s.a THEN 0.5 ELSE 0 END AS expo,
        CASE WHEN b5 = 0 AND b7 >= s.a AND b7 < s.b THEN
          CASE WHEN b3 >= tl - s.b AND b3 < tl - s.a THEN 0.5
               WHEN b3 >= tl - s.a AND b3 < tu - s.a THEN 1.0 ELSE 0 END
        ELSE 0 END AS death
      FROM k CROSS JOIN s
      -- a child is exposed to a segment only if alive at its start
      WHERE b5 = 1 OR b7 >= s.a)
    SELECT v024, v025, a, sum(w * expo) AS expo, sum(w * death) AS deaths
    FROM x WHERE expo > 0 GROUP BY ALL", months, .NFHS5_WT_SCALE, d[["weight"]], d[["state"]], d[["res"]])
  cells <- tibble::as_tibble(DBI::dbGetQuery(con, sql))

  cells |>
    dplyr::summarise(q = sum(.data$deaths) / sum(.data$expo), .by = dplyr::all_of(c(groups, "a"))) |>
    dplyr::reframe(
      measure = c("NNMR", "PNNMR", "IMR", "CMR", "U5MR"),
      rate = .nfhs5_mortality_rates(.data$a, .data$q),
      .by = dplyr::all_of(groups)
    )
}


# per 1,000 from segment probabilities q at segment starts a (months)
.nfhs5_mortality_rates <- function(a, q) {
  nn <- q[a == 0]
  imr <- 1 - prod(1 - q[a < 12])
  u5 <- 1 - prod(1 - q)
  1000 * c(nn, imr - nn, imr, 1 - (1 - u5) / (1 - imr), u5)
}
