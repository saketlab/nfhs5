.nfhs5_extdata_cache <- new.env(parent = emptyenv())

# read once per session
.nfhs5_extdata_csv <- function(file, ...) {
  if (is.null(.nfhs5_extdata_cache[[file]])) {
    path <- system.file("extdata", file, package = "nfhs5")
    if (!nzchar(path)) {
      cli::cli_abort(c(
        "x" = "Package file {.file {file}} not found.",
        "i" = "Install the package again, or build it again from source."
      ))
    }
    .nfhs5_extdata_cache[[file]] <- utils::read.csv(path, stringsAsFactors = FALSE, ...)
  }
  .nfhs5_extdata_cache[[file]]
}


# SET and COPY take no bind parameters
.sql_str <- function(x) gsub("'", "''", x, fixed = TRUE)


.is_scalar_string <- function(x) length(x) == 1L && is.character(x) && !is.na(x) && nzchar(x)


.check_scalar_string <- function(x, arg) {
  if (!.is_scalar_string(x)) {
    cli::cli_abort("{.arg {arg}} must be a single non-empty string.")
  }
  invisible(x)
}


# The build pipeline always makes lowercase table names
.check_table_arg <- function(table, allow_null = TRUE) {
  if (is.null(table)) {
    if (allow_null) {
      return(NULL)
    }
    cli::cli_abort("{.arg table} must not be NULL.")
  }
  .check_scalar_string(table, "table")
  tolower(table)
}


.is_scalar_number <- function(x) length(x) == 1L && is.numeric(x) && !is.na(x)


.check_count <- function(x, arg, allow_null = FALSE) {
  if (allow_null && is.null(x)) {
    return(NULL)
  }
  ok <- .is_scalar_number(x) && is.finite(x) && x >= 1 && x == round(x)
  if (!ok) {
    cli::cli_abort("{.arg {arg}} must be a positive whole number{if (allow_null) ' or NULL' else ''}.")
  }
  as.integer(x)
}


.check_fuzzy <- function(fuzzy, call = rlang::caller_env()) {
  if (length(fuzzy) != 1L || is.na(fuzzy) || !is.logical(fuzzy)) {
    cli::cli_abort("{.arg fuzzy} must be TRUE or FALSE.", call = call)
  }
}


.check_fuzzy_threshold <- function(x, call = rlang::caller_env()) {
  if (!.is_scalar_number(x) || !is.finite(x) || x < 0 || x > 1) {
    cli::cli_abort("{.arg fuzzy_threshold} must be a single finite number between 0 and 1.", call = call)
  }
}


# "512MB" -> 512e6.
.parse_bytes <- function(memory_limit) {
  unit <- sub("^[0-9.]+", "", memory_limit)
  as.numeric(sub("(KB|MB|GB|TB)$", "", memory_limit)) *
    c(KB = 1e3, MB = 1e6, GB = 1e9, TB = 1e12)[[unit]]
}


.check_memory_limit <- function(memory_limit, arg = "memory_limit") {
  if (!.is_scalar_string(memory_limit)) {
    cli::cli_abort("{.arg {arg}} must look like {.val 512MB} or {.val 1GB}.")
  }
  memory_limit <- toupper(memory_limit)
  if (!grepl("^(?:[1-9][0-9]*|[0-9]+\\.[0-9]+)(KB|MB|GB|TB)$", memory_limit)) {
    cli::cli_abort("{.arg {arg}} must look like {.val 512MB} or {.val 1GB}.")
  }
  if (.parse_bytes(memory_limit) <= 0) {
    cli::cli_abort("{.arg {arg}} must be greater than zero.")
  }
  memory_limit
}


# DuckDB stops without a writable temp_directory and starts a thread per core
.duckdb_tune <- function(con, memory_limit, temp_directory, threads) {
  dir.create(temp_directory, recursive = TRUE, showWarnings = FALSE)
  DBI::dbExecute(con, sprintf("SET memory_limit = '%s'", memory_limit))
  DBI::dbExecute(con, sprintf(
    "SET temp_directory = '%s'", .sql_str(normalizePath(temp_directory))
  ))
  if (!is.null(threads)) {
    DBI::dbExecute(con, sprintf("SET threads = %d", threads))
  }
  invisible(con)
}


# wide tables: the byte budget also caps rows
.rows_per_chunk <- function(n_cols, chunk_size, chunk_bytes) {
  max(1L, min(chunk_size, as.integer(chunk_bytes / (max(n_cols, 1L) * 8))))
}


# Fractional, zero, or negative CMC codes give dates that look correct but are wrong
.clean_cmc <- function(cmc) {
  cmc <- as.numeric(cmc)
  bad <- !is.na(cmc) & (!is.finite(cmc) | cmc <= 0 | cmc != round(cmc))
  if (any(bad)) {
    cli::cli_warn("{sum(bad)} CMC value{?s} {?is/are} not a positive whole number and {?becomes/become} {.code NA}.")
    cmc[bad] <- NA_real_
  }
  cmc
}


#' Extract calendar year from a DHS century-month code
#'
#' DHS keeps dates as "century-month codes" (CMC): the number of months since
#' January 1900. Examples of CMC variables: `v508` (first cohabitation), `v509`
#' (marriage), `b3` (date of birth of the child).
#'
#' @param cmc Integer or numeric vector of CMC values. Values that are zero,
#'   negative, or fractional become `NA` and give a warning.
#' @return Integer vector of calendar years.
#' @export
#'
#' @examples
#' nfhs5_cmc_year(1404) # => 2016
#' nfhs5_cmc_year(NA) # => NA
nfhs5_cmc_year <- function(cmc) {
  cmc <- .clean_cmc(cmc)
  1900L + as.integer((cmc - 1L) %/% 12L)
}


#' Extract calendar month from a DHS century-month code
#'
#' @param cmc Integer or numeric vector of CMC values. Values that are zero,
#'   negative, or fractional become `NA` and give a warning.
#' @return Integer vector of months (1 = January, 12 = December).
#' @export
#'
#' @examples
#' nfhs5_cmc_month(1404) # => 12 (December)
#' nfhs5_cmc_month(1405) # => 1  (January)
nfhs5_cmc_month <- function(cmc) {
  cmc <- .clean_cmc(cmc)
  ((as.integer(cmc) - 1L) %% 12L) + 1L
}


#' Convert a DHS century-month code to a Date
#'
#' @param cmc Integer or numeric vector of CMC values.
#' @return `Date` vector, set to the first day of each month.
#' @export
#'
#' @examples
#' nfhs5_cmc_date(1404) # => "2016-12-01"
nfhs5_cmc_date <- function(cmc) {
  as.Date(paste(nfhs5_cmc_year(cmc), nfhs5_cmc_month(cmc), "01", sep = "-"))
}


#' Convert a DHS century-day code to a Date
#'
#' NFHS-5 gives some dates as century-day codes (CDC), for example `hv008a`
#' (date of interview) and the date of the biomarker measurements. Day 43719
#' is 11 September 2019. In a lazy tbl, use the `cdc_date()` macro that
#' [nfhs5_connect()] registers.
#'
#' @param cdc Integer or numeric vector of CDC values.
#' @return `Date` vector.
#' @export
#'
#' @examples
#' nfhs5_cdc_date(43719) # => "2019-09-11"
nfhs5_cdc_date <- function(cdc) {
  as.Date("1899-12-30") + as.integer(cdc)
}


#' Group a tbl by state
#'
#' Adds `v024` to the group variables of a lazy or in-memory tbl. To add state
#' names, call `nfhs5_decode(con, v024, table = "individual")` after
#' `collect()`.
#'
#' @param tbl A lazy `tbl_dbi` or collected data frame.
#' @return The same tbl, also grouped by `v024`.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' nfhs5_domain(con, "nutrition", decode = FALSE) |>
#'   nfhs5_by_state() |>
#'   dplyr::summarise(
#'     pct_stunted = mean(as.integer(hw70 < -200L), na.rm = TRUE),
#'     n = dplyr::n()
#'   ) |>
#'   dplyr::collect() |>
#'   nfhs5_decode(con, v024, table = "individual")
#' nfhs5_disconnect(con)
nfhs5_by_state <- function(tbl) {
  existing <- dplyr::group_vars(tbl)
  dplyr::group_by(tbl, dplyr::across(dplyr::any_of(c(existing, "v024"))))
}


#' Group a tbl by district (in state)
#'
#' Adds `v024` and `sdist` to the group variables. The `sdist` codes are
#' unique across India (the same as `REGCODE` in the bharatviz GeoJSON).
#' `v024` keeps the state code in the summaries.
#'
#' After `collect()`, decode the two columns:
#' ```r
#' |> nfhs5_decode(con, v024,  table = "individual")
#' |> nfhs5_decode(con, sdist, table = "individual")
#' ```
#'
#' @param tbl A lazy `tbl_dbi` or collected data frame.
#' @return The same tbl, also grouped by `v024` and `sdist`.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' nfhs5_domain(con, "education", decode = FALSE) |>
#'   nfhs5_by_district() |>
#'   dplyr::summarise(mean_schooling = mean(v133, na.rm = TRUE), n = dplyr::n()) |>
#'   dplyr::collect()
#' nfhs5_disconnect(con)
nfhs5_by_district <- function(tbl) {
  existing <- dplyr::group_vars(tbl)
  dplyr::group_by(tbl, dplyr::across(dplyr::any_of(c(existing, "v024", "sdist"))))
}


#' Recode a DHS anemia test result to a binary indicator
#'
#' Applies to all DHS anemia-level variables (`v457`, `hw57`, `ha57`, ...).
#' Codes 1-3 are severe, moderate, and mild (anemic). Code 4 is not anemic.
#' All other codes are a test result that is not valid or is missing.
#'
#' @param x Numeric vector of anemia level codes.
#' @return Integer vector: `1L` if anemic, `0L` if not anemic, and
#'   `NA_integer_` for all other values.
#' @export
#'
#' @examples
#' nfhs5_anemic(c(1, 2, 3, 4, 9, NA)) # => 1 1 1 0 NA NA
nfhs5_anemic <- function(x) {
  dplyr::case_when(
    x %in% 1:3 ~ 1L,
    x == 4 ~ 0L,
    TRUE ~ NA_integer_
  )
}


#' Convert a scaled DHS anthropometric z-score to its true value
#'
#' DHS anthropometry variables (`hw70`, `hw71`, `hw72`, `hc70`, `hc72`, ...)
#' keep z-scores multiplied by 100. Codes `>= invalid_from` are only for
#' missing or flagged measurements.
#'
#' @param x Numeric vector of scaled z-score codes, as they are in the data.
#' @param invalid_from Codes equal to or more than this value are missing.
#'   Default `9996`.
#' @return Numeric vector of true z-scores. `NA` if the code is not valid or
#'   is missing.
#' @export
#'
#' @examples
#' nfhs5_zscore(c(-150, 250, 9998, NA)) # => -1.5 2.5 NA NA
nfhs5_zscore <- function(x, invalid_from = 9996L) {
  dplyr::if_else(is.na(x) | x >= invalid_from, NA_real_, x / 100)
}


#' Flag DHS anthropometric z-scores below a cutoff
#'
#' Takes the same codes as [nfhs5_zscore()] and gives a binary indicator for
#' stunting, wasting, or underweight. Use `cutoff = -3` for the severe
#' threshold.
#'
#' @param x Numeric vector of scaled z-score codes, as they are in the data.
#' @param cutoff True z-score cutoff. Default `-2`.
#' @param invalid_from Codes equal to or more than this value are missing.
#'   Default `9996`.
#' @return Integer vector: `1L` if less than the cutoff, `0L` if not, and
#'   `NA_integer_` if the code is not valid or is missing.
#' @export
#'
#' @examples
#' nfhs5_zscore_below(c(-250, -150, 9998, NA)) # => 1 0 NA NA
nfhs5_zscore_below <- function(x, cutoff = -2, invalid_from = 9996L) {
  as.integer(nfhs5_zscore(x, invalid_from) < cutoff)
}


#' Capitalize the first letter of each string
#'
#' DHS value labels from [nfhs5_decode()] are lowercase (for example
#' `"urban"`, `"rural"`). The [nfhs5_colours] keys start with a capital letter
#' (`"Urban"`, `"Rural"`). Use this function to make a decoded label column
#' agree with those keys.
#'
#' @param x Character vector.
#' @return Character vector with a capital first letter in each element. The
#'   function does not change other characters or `NA`.
#' @export
#'
#' @examples
#' nfhs5_title_case(c("urban", "rural")) # => "Urban" "Rural"
nfhs5_title_case <- function(x) {
  sub("^(\\w)", "\\U\\1", x, perl = TRUE)
}


#' Flag child deaths before a given age, from DHS birth-history columns
#'
#' Gives the direct-estimation status for under-5 (`months = 60`) or infant
#' (`months = 12`) mortality from the births recode. If a child is alive at
#' interview but is younger than `months`, the status is unknown (`NA`), not
#' a survivor.
#'
#' @param b5 Child is alive (`1`) or dead (`0`).
#' @param b7 Age at death in months (DHS imputes it if it is unknown).
#' @param age_months Age of the child at interview in months (`v008 - b3`).
#' @param months Age threshold in months.
#' @return Integer vector: `1L` died before `months`, `0L` lived to `months`,
#'   `NA_integer_` unknown.
#' @export
#'
#' @examples
#' nfhs5_died_before(
#'   b5 = c(0, 0, 1, 1), b7 = c(5, 70, NA, NA),
#'   age_months = c(40, 80, 72, 30), months = 60
#' )
#' # => 1 0 0 NA
nfhs5_died_before <- function(b5, b7, age_months, months) {
  dplyr::case_when(
    b5 == 0 ~ as.integer(b7 < months),
    b5 == 1 & age_months >= months ~ 0L,
    TRUE ~ NA_integer_
  )
}


#' Distribution of a CMC date across calendar months
#'
#' Counts each different CMC value (in DuckDB if `df` is lazy). Then converts
#' each value to a month with [nfhs5_cmc_month()] and adds the counts. `pct` is
#' the share of each month in its `by` group, thus each group adds to 100.
#'
#' @param df Lazy tbl or data frame.
#' @param cmc CMC column (bare name or string), for example `b3`, `v011`.
#' @param by Optional character vector of group columns, for example `"v024"`.
#' @param wt Optional weight column (bare name or string), for example `v005`.
#'   With a weight, `n` is the weighted total and `pct` is the weighted share.
#' @return Tibble with `by` columns, `month` (1-12), `n`, `pct`, and
#'   `month_label` (factor of [month.abb]).
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' nfhs5_table(con, "births") |> nfhs5_month_share(b3)
#' nfhs5_table(con, "births") |> nfhs5_month_share(b3, by = "v024")
#' nfhs5_disconnect(con)
nfhs5_month_share <- function(df, cmc, by = NULL, wt = NULL) {
  cmc <- rlang::as_name(rlang::enquo(cmc))
  wt <- rlang::enquo(wt)
  wt <- if (rlang::quo_is_null(wt)) NULL else rlang::sym(rlang::as_name(wt))
  df |>
    dplyr::count(dplyr::across(dplyr::all_of(c(by, cmc))), wt = !!wt) |>
    dplyr::collect() |>
    dplyr::mutate(month = nfhs5_cmc_month(.data[[cmc]])) |>
    dplyr::filter(!is.na(.data$month)) |>
    dplyr::count(dplyr::across(dplyr::all_of(c(by, "month"))), wt = .data$n) |>
    dplyr::mutate(pct = .data$n / sum(.data$n) * 100, .by = dplyr::all_of(by)) |>
    dplyr::mutate(month_label = factor(month.abb[.data$month], levels = month.abb))
}


.nfhs5_weighted_rank <- function(y, rank_by, weight) {
  keep <- !is.na(y) & !is.na(rank_by) & !is.na(weight)
  o <- order(rank_by[keep])
  w <- weight[keep][o]
  # rank at the weight midpoint of each unit
  list(y = y[keep][o], w = w, rank = (cumsum(w) - w / 2) / sum(w))
}


#' Weighted concentration index
#'
#' Measures the socioeconomic inequality in a health outcome: `2 * cov_w(y, r) /
#' mean_w(y)`. `r` is the weighted fractional rank by `rank_by` (poorest
#' first). A negative value shows that the outcome is more frequent in the
#' poor. The function removes rows that have an `NA`.
#'
#' @param y Numeric outcome (for example a 0/1 indicator).
#' @param rank_by Socioeconomic rank variable, for example `v191` (wealth score).
#' @param weight Sample weight, for example `v005`.
#' @return A single number in `[-1, 1]` for a binary outcome.
#' @export
#' @seealso [nfhs5_concentration_curve()]
#'
#' @examples
#' nfhs5_concentration_index(y = c(1, 0), rank_by = c(1, 2), weight = c(1, 1))
#' # => -0.5
nfhs5_concentration_index <- function(y, rank_by, weight) {
  d <- .nfhs5_weighted_rank(y, rank_by, weight)
  mu <- stats::weighted.mean(d$y, d$w)
  cov <- stats::weighted.mean((d$rank - stats::weighted.mean(d$rank, d$w)) * (d$y - mu), d$w)
  2 * cov / mu
}


#' Weighted concentration curve
#'
#' Cumulative share of the outcome as a function of the cumulative population
#' share, with the poorest first. A curve above the diagonal shows that the
#' outcome is more frequent in the poor.
#'
#' @inheritParams nfhs5_concentration_index
#' @return Tibble with `cum_pop` and `cum_outcome`, both in `[0, 1]`.
#' @export
#'
#' @examples
#' nfhs5_concentration_curve(y = c(1, 0), rank_by = c(1, 2), weight = c(1, 1))
nfhs5_concentration_curve <- function(y, rank_by, weight) {
  d <- .nfhs5_weighted_rank(y, rank_by, weight)
  tibble::tibble(
    cum_pop = cumsum(d$w) / sum(d$w),
    cum_outcome = cumsum(d$y * d$w) / sum(d$y * d$w)
  )
}


#' Tabulate child gender sequences by parity
#'
#' Reads the birth history of each mother, sorts it by `bord` (birth order),
#' and makes one gender string for each mother: `"M"` for male, `"F"` for
#' female. `"MMF"` is two boys and then a girl. Counts the sequences in each
#' parity group. You can also count by state or district.
#'
#' @param con Connection from [nfhs5_connect()].
#' @param by `NULL` (national), `"state"`, or `"district"`. To add label
#'   columns, use [nfhs5_decode()] after the call.
#' @param max_parity Remove sequences that are longer than this value. Default
#'   `8`. Set to `Inf` to keep all sequences.
#'
#' @return Tibble with columns `parity`, `sequence`, `n`, `total` (mothers at
#'   that parity), and `pct` (`n / total`, 0 to 100). If you set `by`, it also
#'   has `v024` (and `sdist` for districts), and `total` and `pct` are for each
#'   area. The rows are in order of parity, then of count (largest first).
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' # Parity 2 only: MM, MF, FM, and FF
#' nfhs5_birth_sequences(con) |>
#'   dplyr::filter(parity == 2)
#'
#' # Results for each state for parity 1 and 2
#' nfhs5_birth_sequences(con, by = "state") |>
#'   dplyr::filter(parity <= 2) |>
#'   nfhs5_decode(con, v024, table = "individual")
#' nfhs5_disconnect(con)
nfhs5_birth_sequences <- function(con, by = NULL, max_parity = 8L) {
  if (!is.null(by) && !by %in% c("state", "district")) {
    cli::cli_abort("{.arg by} must be {.val NULL}, {.val \"state\"}, or {.val \"district\"}.")
  }
  valid_parity <- .is_scalar_number(max_parity) &&
    (identical(max_parity, Inf) || (max_parity >= 1 && max_parity == round(max_parity)))
  if (!valid_parity) {
    cli::cli_abort("{.arg max_parity} must be a positive whole number or {.val Inf}.")
  }

  geo_cols <- switch(by %||% "none",
    state    = "v024",
    district = c("v024", "sdist"),
    "none"   = character(0)
  )

  mother_group <- c(geo_cols, "caseid")

  # STRING_AGG skips NULL; the parity filter drops mothers with an invalid b4
  seqs <- nfhs5_table(con, "births") |>
    dplyr::select(dplyr::all_of(c("caseid", "bord", "b4", geo_cols))) |>
    dplyr::mutate(sex = dplyr::case_when(
      .data$b4 == 1L ~ "M",
      .data$b4 == 2L ~ "F",
      TRUE ~ NA_character_
    )) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(mother_group))) |>
    dplyr::summarise(
      total_parity = dplyr::n(),
      valid_parity = sum(as.integer(!is.na(.data$sex)), na.rm = TRUE),
      sequence = dplyr::sql("STRING_AGG(sex, '' ORDER BY bord)"),
      .groups = "drop"
    ) |>
    dplyr::filter(.data$total_parity == .data$valid_parity) |>
    dplyr::rename(parity = "total_parity") |>
    dplyr::select(-"valid_parity")

  if (is.finite(max_parity)) {
    seqs <- dplyr::filter(seqs, .data$parity <= max_parity)
  }

  count_group <- c(geo_cols, "parity", "sequence")

  seqs |>
    dplyr::group_by(dplyr::across(dplyr::all_of(count_group))) |>
    dplyr::summarise(n = dplyr::n(), .groups = "drop") |>
    dplyr::arrange(.data$parity, dplyr::desc(.data$n)) |>
    dplyr::collect() |>
    dplyr::mutate(
      total = sum(.data$n),
      pct = .data$n / .data$total * 100,
      .by = dplyr::all_of(c(geo_cols, "parity"))
    )
}


# withr is only in Suggests
.local_envvar <- function(name, value, envir = parent.frame()) {
  old <- Sys.getenv(name, unset = NA)
  set <- function(v) if (is.na(v)) Sys.unsetenv(name) else do.call(Sys.setenv, stats::setNames(list(v), name))
  set(value)
  do.call(on.exit, list(substitute(set(old)), add = TRUE, after = FALSE), envir = envir)
  invisible(old)
}

# shared_home = FALSE keeps DuckDB out of ~/.duckdb (CRAN policy); not all duckdb versions have it
.duckdb_drv <- function() {
  if ("shared_home" %in% names(formals(duckdb::duckdb))) {
    duckdb::duckdb(shared_home = FALSE)
  } else {
    duckdb::duckdb()
  }
}
