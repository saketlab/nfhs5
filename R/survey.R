#' Create a survey design from NFHS-5 data
#'
#' Calls [survey::svydesign()] with the correct configuration for NFHS-5:
#' stratified two-stage cluster sampling, with PSU IDs nested in strata.
#'
#' Finds the recode of `df` and uses its design columns:
#'
#' * `v005`/`v021`/`v022` for the individual recode and the views made from
#'   it, such as `mother_child`.
#' * `mv005`/`mv021`/`mv022` for the men's recode.
#' * `hv005`/`hv021`/`hv022` for the household and household member recodes.
#' * `weight`/`psu_pooled`/`strata_pooled` for pooled multi-round data of
#'   class `"nfhs_pooled"` from `bharatversh::bharatversh_nfhs_pool()`. These
#'   weights are already divided by 1e6.
#'
#' All [nfhs5_domain()] results include the design columns for their recode.
#'
#' ## Design variables
#'
#' * sample weight (integer: divide by 1e6 to get the probability weight).
#' * primary sampling unit (PSU/cluster).
#' * sampling stratum (state and urban/rural).
#'
#' `nest = TRUE` is necessary because PSU IDs start again in each stratum.
#'
#' ## Lonely PSUs
#'
#' Some NFHS-5 strata have only one PSU (small states and Union Territories
#' with a single cluster). By default, the `survey` package stops with an
#' error when it finds such a stratum. Set `options(survey.lonely.psu = "adjust")`
#' before you calculate estimates. This option centers a lone PSU on the
#' overall mean. If the option is not set, this function shows a message. If you did
#' not select a value, [nfhs5_svyby()] applies `"adjust"` for its own call.
#'
#' @param df A collected data frame with `v005`/`v021`/`v022` (individual
#'   recode), `mv005`/`mv021`/`mv022` (men's recode), `hv005`/`hv021`/`hv022`
#'   (household / household member recode), or pooled columns from
#'   `bharatversh::bharatversh_nfhs_pool()`. Usually the result of [nfhs5_domain()] or [nfhs5_table()],
#'   then [dplyr::collect()].
#' @param weight Optional weight column to use instead of the national weight
#'   of the recode. Examples: `"d005"` for the domestic violence module,
#'   `"sweight"` for state-level estimates, `"hv028"` for the men's subsample
#'   of the household member file.
#'
#' @return A [survey::svydesign] object. Give it to [survey::svymean()],
#'   [survey::svyby()], [survey::svyglm()], and related functions.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir")) && requireNamespace("survey", quietly = TRUE)
#' con <- nfhs5_connect()
#' anemia <- nfhs5_domain(con, "anemia", decode = FALSE) |>
#'   dplyr::filter(v457 %in% 1:4) |>
#'   dplyr::collect() |>
#'   dplyr::mutate(anemic = nfhs5_anemic(v457))
#'
#' options(survey.lonely.psu = "adjust")
#' design <- nfhs5_svydesign(anemia)
#' survey::svymean(~anemic, design)
#' survey::svyby(~anemic, ~v025, design, survey::svymean)
#'
#' # The household member recode uses hv005/hv021/hv022. The function finds them automatically.
#' nut_hh <- nfhs5_table(con, "household_member") |>
#'   dplyr::select(hc70, hv103, hv005, hv021, hv022) |>
#'   dplyr::collect()
#' design_hh <- nfhs5_svydesign(nut_hh)
#' nfhs5_disconnect(con)
nfhs5_svydesign <- function(df, weight = NULL) {
  rlang::check_installed("survey", reason = "for survey-weighted analysis")

  if (inherits(df, "tbl_lazy")) {
    cli::cli_abort(c(
      "x" = "{.arg df} is a lazy DuckDB table, not an in-memory data frame.",
      "i" = "Call {.fn dplyr::collect} before {.fn nfhs5_svydesign}, for example: {.code df |> dplyr::collect() |> nfhs5_svydesign()}."
    ))
  }

  pooled <- inherits(df, "nfhs_pooled")
  sets <- if (pooled) {
    list(pooled = c(weight = "weight", psu = "psu_pooled", strata = "strata_pooled"))
  } else {
    lapply(.NFHS5_DESIGN, `[`, c("weight", "psu", "strata"))
  }
  found <- Filter(function(s) all(s %in% names(df)), sets)
  if (!length(found)) {
    cli::cli_abort(c(
      "x" = "{.arg df} has no complete set of design columns.",
      "i" = "Individual: {.val {sets$individual}}. Men: {.val {sets$men}}. Household: {.val {sets$household}}.",
      "i" = "Pooled data from {.fn bharatversh::bharatversh_nfhs_pool} uses {.val {c('weight', 'psu_pooled', 'strata_pooled')}}.",
      "i" = "All {.fn nfhs5_domain} results include the design columns for their recode."
    ))
  }

  if (!.lonely_psu_chosen()) {
    cli::cli_inform(c(
      "i" = "NFHS-5 has single-PSU strata. Set {.code options(survey.lonely.psu = \"adjust\")} before you calculate estimates."
    ), .frequency = "once", .frequency_id = "nfhs5_lonely_psu")
  }

  design_name <- names(found)[[1]]
  if (length(found) > 1L) {
    cli::cli_inform(c(
      "i" = "Multiple recode design sets found ({.val {names(found)}}); using {.val {design_name}} ({.val {found[[1]][['weight']]}}/{.val {found[[1]][['psu']]}}/{.val {found[[1]][['strata']]}}).",
      "i" = "Pass {.arg weight} or drop unused design columns to override."
    ), .frequency = "once", .frequency_id = "nfhs5_multi_design")
  }
  cols <- found[[1]]
  w <- weight %||% cols[["weight"]]
  if (!w %in% names(df)) cli::cli_abort("Weight column {.val {w}} is not in {.arg df}.")
  psu_col <- cols[["psu"]]
  str_col <- cols[["strata"]]

  bad_w <- is.na(df[[w]])
  bad_psu <- is.na(df[[psu_col]])
  bad_str <- is.na(df[[str_col]])
  if (any(bad_w | bad_psu | bad_str)) {
    bad_cols <- c(if (any(bad_w)) w, if (any(bad_psu)) psu_col, if (any(bad_str)) str_col)
    n_bad <- sum(bad_w | bad_psu | bad_str)
    cli::cli_abort(c(
      "x" = "{n_bad} row{?s} {?has/have} {.val NA} in survey design column{?s}: {.val {bad_cols}}.",
      "i" = "Remove rows with missing design values before calling {.fn nfhs5_svydesign}, for example: {.code dplyr::filter(df, !is.na({w}), !is.na({psu_col}), !is.na({str_col}))}."
    ))
  }

  # pooled weights are already divided by 1e6
  wt_scale <- if (pooled) 1 else .NFHS5_WT_SCALE
  wt_formula <- stats::reformulate(sprintf("I(%s / %.0f)", w, wt_scale))
  des <- survey::svydesign(
    ids = stats::reformulate(psu_col), strata = stats::reformulate(str_col),
    weights = wt_formula, data = df, nest = TRUE
  )
  attr(des, "nfhs_design_state") <- list(
    recode = design_name,
    weight = w,
    weight_scale = wt_scale,
    psu = psu_col,
    strata = str_col,
    lonely_psu_option = getOption("survey.lonely.psu", "fail")
  )
  des
}


# survey sets "fail" when it loads. Both "fail" and no value mean "not selected".
.lonely_psu_chosen <- function() !identical(getOption("survey.lonely.psu", "fail"), "fail")


#' Survey-weighted means by group, as a tidy tibble
#'
#' Calls `survey::svyby(formula, by, design, svymean, na.rm = TRUE,
#' na.rm.by = TRUE)` and changes the shape of the result. Each outcome `x`
#' gets four columns: `x` (estimate), `se_x`, and a 95% Wald interval
#' `x_low`/`x_high`. The function multiplies all four by `scale`. The column
#' names do not change with the number of outcomes in `formula`. For strata
#' with a single PSU, the function uses `survey.lonely.psu = "adjust"`, unless
#' you set that option.
#'
#' @param design A design from [nfhs5_svydesign()].
#' @param formula One-sided formula of numeric outcome columns, for example
#'   `~ stunted + wasted`. The function does not accept factors or expressions
#'   (`factor(x)`, `I(x > 1)`). For a categorical distribution, use [survey::svytable()].
#' @param by One-sided formula of group columns, for example `~v024`.
#' @param scale Multiplier for estimates, SEs, and CIs. Default `100`
#'   (proportions to percent). Use `1000` for per-1,000 rates or `1` for means.
#' @return A tibble with the `by` columns, then the four columns for each
#'   outcome.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir")) && requireNamespace("survey", quietly = TRUE)
#' con <- nfhs5_connect()
#' design <- nfhs5_domain(con, "anemia") |>
#'   dplyr::collect() |>
#'   dplyr::mutate(anemic = nfhs5_anemic(v457)) |>
#'   nfhs5_svydesign()
#' nfhs5_svyby(design, ~anemic, ~v024) |>
#'   nfhs5_decode(con, v024, table = "individual")
#' nfhs5_disconnect(con)
nfhs5_svyby <- function(design, formula, by, scale = 100) {
  rlang::check_installed("survey", reason = "for survey-weighted analysis")
  vars <- all.vars(formula)
  if (!identical(labels(stats::terms(formula)), vars)) {
    cli::cli_abort("{.arg formula} must contain only bare column names, for example {.code ~ x + y}.")
  }
  by_vars <- all.vars(by)
  if (!.lonely_psu_chosen()) {
    old <- options(survey.lonely.psu = "adjust")
    on.exit(options(old), add = TRUE)
  }
  res <- as.data.frame(survey::svyby(formula, by, design, survey::svymean, na.rm = TRUE, na.rm.by = TRUE))
  # svyby column order: by vars, estimates, SEs
  se_cols <- setdiff(names(res), c(by_vars, vars))
  if (!all(vars %in% names(res)) || length(se_cols) != length(vars)) {
    cli::cli_abort("Outcomes in {.arg formula} must be numeric columns, not factors.")
  }

  out <- tibble::as_tibble(res[by_vars])
  for (i in seq_along(vars)) {
    v <- vars[[i]]
    est <- res[[v]] * scale
    se <- res[[se_cols[[i]]]] * scale
    out[[v]] <- est
    out[[paste0("se_", v)]] <- se
    out[[paste0(v, "_low")]] <- est - 1.96 * se
    out[[paste0(v, "_high")]] <- est + 1.96 * se
  }
  out
}


#' Weighted mean or percentage, in the database
#'
#' Calculates weighted means of one or more expressions. With a lazy tbl, the
#' calculation runs in DuckDB, and only the result comes back. Base R
#' `weighted.mean()` does not translate to SQL.
#'
#' Each expression has its own denominator: rows where the expression is `NA`
#' are not in it. Thus, `NA` outside a population removes those rows, and a
#' 0/1 or logical expression gives a proportion. Use this function for point
#' estimates only. For standard errors, use [nfhs5_svydesign()].
#'
#' @param df Lazy tbl or data frame.
#' @param ... Named expressions, for example `stunted = hc70 < -200`.
#' @param by Optional character vector of group columns, for example `"v024"`.
#' @param wt Weight column (bare name or string). The default is the first
#'   weight column (`v005`, `mv005`, `hv005`, or `weight` for pooled data)
#'   that is in `df`.
#' @param scale Multiplier for the means. Use `100` for percentages.
#' @return Tibble with the `by` columns, one column for each expression, and
#'   `n`, the number of rows with a weight.
#' @export
#'
#' @examples
#' df <- data.frame(x = c(1, 0, NA), v005 = c(2e6, 1e6, 1e6))
#' nfhs5_weighted_mean(df, pct = x == 1, scale = 100)
nfhs5_weighted_mean <- function(df, ..., by = NULL, wt = NULL, scale = 1) {
  xs <- rlang::enquos(..., .named = TRUE)
  if (!length(xs)) cli::cli_abort("Give one or more expressions in {.arg ...}.")
  wt <- rlang::enquo(wt)
  w <- if (rlang::quo_is_null(wt)) {
    candidates <- if (inherits(df, "nfhs_pooled")) "weight" else vapply(.NFHS5_DESIGN, `[[`, character(1), "weight")
    found <- intersect(candidates, colnames(df))
    if (!length(found)) cli::cli_abort("{.arg df} has no weight column. Use {.arg wt}.")
    found[[1]]
  } else {
    rlang::as_name(wt)
  }
  w <- rlang::sym(w)
  # DuckDB does not multiply a BOOLEAN by a number. Thus, change each value to a number first
  num <- lapply(xs, function(x) rlang::quo(as.numeric(!!x)))
  stats <- lapply(rlang::syms(names(xs)), function(v) {
    rlang::expr(!!scale * sum(ifelse(is.na(!!v), 0, !!v * !!w), na.rm = TRUE) /
      sum(ifelse(is.na(!!v), 0, !!w), na.rm = TRUE))
  })
  names(stats) <- names(xs)
  df |>
    dplyr::mutate(!!!num) |>
    dplyr::filter(!is.na(!!w)) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::summarise(!!!stats, n = dplyr::n(), .groups = "drop") |>
    dplyr::collect() |>
    dplyr::mutate(n = as.integer(.data$n))
}
