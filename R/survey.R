#' Create a survey design from NFHS-5 data
#'
#' Wraps [survey::svydesign()] with the correct configuration for NFHS-5:
#' stratified two-stage cluster sampling with PSU IDs nested within strata.
#'
#' The data frame must contain `v005` (sample weight), `v021` (PSU), and
#' `v022` (stratum). All [nfhs5_domain()] results include these columns.
#'
#' ## Design variables
#'
#' * `v005`: sample weight (integer; divide by 1e6 for the probability weight).
#' * `v021`: primary sampling unit (PSU/cluster).
#' * `v022`: sampling stratum (state crossed with urban/rural).
#'
#' `nest = TRUE` is required because PSU IDs restart within each stratum, not
#' globally across the sample.
#'
#' ## Lonely PSUs
#'
#' Several NFHS-5 strata have only one PSU (small states and Union Territories
#' with a single cluster). By default, the `survey` package throws an error for
#' such strata. This function sets `options(survey.lonely.psu = "adjust")`,
#' which treats the lone PSU as deviating zero from the stratum mean and
#' contributes nothing to the variance estimate for that stratum.
#'
#' @param df A collected data frame with columns `v005`, `v021`, and `v022`.
#'   Typically the result of [nfhs5_domain()] or [nfhs5_table()] followed by
#'   [dplyr::collect()].
#'
#' @return A [survey::svydesign] object. Pass to [survey::svymean()],
#'   [survey::svyby()], [survey::svyglm()], and related functions.
#' @export
#'
#' @examples
#' \dontrun{
#' anemia <- nfhs5_domain(con, "anemia", decode = FALSE) |>
#'   dplyr::filter(v457 %in% 1:4) |>
#'   dplyr::collect() |>
#'   dplyr::mutate(anemic = as.integer(v457 < 4L))
#'
#' design <- nfhs5_svydesign(anemia)
#'
#' # Weighted national prevalence with design-based SE
#' survey::svymean(~anemic, design)
#'
#' # By urban/rural
#' survey::svyby(~anemic, ~v025, design, survey::svymean)
#'
#' # Survey-weighted logistic regression
#' fit <- survey::svyglm(
#'   anemic ~ v025 + v190,
#'   design = design,
#'   family = quasibinomial()
#' )
#' }
nfhs5_svydesign <- function(df) {
  rlang::check_installed("survey", reason = "for survey-weighted analysis")

  needed <- c("v005", "v021", "v022")
  missing_cols <- needed[!needed %in% names(df)]
  if (length(missing_cols) > 0) {
    cli::cli_abort(c(
      "x" = "Column{?s} not found in {.arg df}: {.val {missing_cols}}.",
      "i" = "All {.fn nfhs5_domain} results include these columns.",
      "i" = "For {.fn nfhs5_table} queries, add {.code select(..., v005, v021, v022)}."
    ))
  }

  # svymean/svyby read this at estimation time, not here, so it must outlive
  # the call. survey sets "fail" on load; treat that and unset as "not chosen".
  current <- getOption("survey.lonely.psu")
  if (is.null(current) || identical(current, "fail")) {
    options(survey.lonely.psu = "adjust")
    cli::cli_inform(
      "Set {.code options(survey.lonely.psu = \"adjust\")}: NFHS-5 has single-PSU strata."
    )
  }

  survey::svydesign(
    ids     = ~v021,
    strata  = ~v022,
    weights = ~ I(v005 / 1e6),
    data    = df,
    nest    = TRUE
  )
}
