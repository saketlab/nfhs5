# DuckDB's SET and COPY take no bind parameters, so paths are pasted in.
.sql_str <- function(x) gsub("'", "''", x, fixed = TRUE)


.check_count <- function(x, arg, allow_null = FALSE) {
  if (allow_null && is.null(x)) {
    return(NULL)
  }
  if (length(x) != 1L || is.na(x) || x < 1) {
    cli::cli_abort("{.arg {arg}} must be a positive integer{if (allow_null) ' or NULL' else ''}.")
  }
  as.integer(x)
}


# "512MB" -> 512e6.
.parse_bytes <- function(memory_limit) {
  unit <- sub("^[0-9.]+", "", memory_limit)
  as.numeric(sub("(KB|MB|GB|TB)$", "", memory_limit)) *
    c(KB = 1e3, MB = 1e6, GB = 1e9, TB = 1e12)[[unit]]
}


.check_memory_limit <- function(memory_limit) {
  if (length(memory_limit) != 1L || is.na(memory_limit)) {
    cli::cli_abort("{.arg memory_limit} must look like {.val 512MB} or {.val 1GB}.")
  }
  memory_limit <- toupper(memory_limit)
  if (!grepl("^[0-9.]+(KB|MB|GB|TB)$", memory_limit)) {
    cli::cli_abort("{.arg memory_limit} must look like {.val 512MB} or {.val 1GB}.")
  }
  memory_limit
}


# Without a writable temp_directory DuckDB aborts instead of spilling. Left
# alone it also starts one thread per core, each with its own buffers.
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


# rows x cols x 8 <= chunk_bytes, capped by chunk_size. Recode widths span
# 3 to 6482 columns, so a fixed row count costs wildly different memory.
.rows_per_chunk <- function(n_cols, chunk_size, chunk_bytes) {
  max(1000L, min(chunk_size, as.integer(chunk_bytes / (max(n_cols, 1L) * 8))))
}


#' Extract calendar year from a DHS century-month code
#'
#' DHS stores dates as "century-month codes" (CMC): months elapsed since
#' January 1900. Example CMC variables: `v508` (first cohabitation), `v509`
#' (marriage), `b3` (child's date of birth).
#'
#' @param cmc Integer or numeric vector of CMC values.
#' @return Integer vector of calendar years.
#' @export
#'
#' @examples
#' nfhs5_cmc_year(1404) # => 2016
#' nfhs5_cmc_year(NA) # => NA
nfhs5_cmc_year <- function(cmc) {
  1900L + as.integer((cmc - 1L) %/% 12L)
}


#' Extract calendar month from a DHS century-month code
#'
#' @param cmc Integer or numeric vector of CMC values.
#' @return Integer vector of months (1 = January, 12 = December).
#' @export
#'
#' @examples
#' nfhs5_cmc_month(1404) # => 12 (December)
#' nfhs5_cmc_month(1405) # => 1  (January)
nfhs5_cmc_month <- function(cmc) {
  ((as.integer(cmc) - 1L) %% 12L) + 1L
}


#' Convert a DHS century-month code to a Date
#'
#' @param cmc Integer or numeric vector of CMC values.
#' @return `Date` vector, set to the first of each month.
#' @export
#'
#' @examples
#' nfhs5_cmc_date(1404) # => "2016-12-01"
nfhs5_cmc_date <- function(cmc) {
  as.Date(paste(nfhs5_cmc_year(cmc), nfhs5_cmc_month(cmc), "01", sep = "-"))
}


#' Group a tbl by state
#'
#' Adds `v024` to the grouping of a lazy or in-memory tbl. Call
#' `nfhs5_decode(con, v024, table = "individual")` after `collect()` to add
#' state name labels.
#'
#' @param tbl A lazy `tbl_dbi` or collected data frame.
#' @return The same tbl with `v024` added to the grouping.
#' @export
#'
#' @examples
#' \dontrun{
#' nfhs5_domain(con, "nutrition", decode = FALSE) |>
#'   nfhs5_by_state() |>
#'   dplyr::summarise(
#'     pct_stunted = mean(as.integer(hw5 < -200L), na.rm = TRUE),
#'     n = dplyr::n()
#'   ) |>
#'   dplyr::collect() |>
#'   nfhs5_decode(con, v024, table = "individual")
#' }
nfhs5_by_state <- function(tbl) {
  existing <- dplyr::group_vars(tbl)
  dplyr::group_by(tbl, dplyr::across(dplyr::any_of(c(existing, "v024"))))
}


#' Group a tbl by district (within state)
#'
#' Adds `v024` and `sdist` to the grouping. `sdist` values are globally unique
#' DHS district codes (matching `REGCODE` in the bharatviz GeoJSON), but `v024`
#' is included so downstream summaries carry the state identifier.
#'
#' After `collect()`, decode both:
#' ```r
#' |> nfhs5_decode(con, v024,  table = "individual")
#' |> nfhs5_decode(con, sdist, table = "individual")
#' ```
#'
#' @param tbl A lazy `tbl_dbi` or collected data frame.
#' @return The same tbl with `v024` and `sdist` added to the grouping.
#' @export
#'
#' @examples
#' \dontrun{
#' nfhs5_domain(con, "education", decode = FALSE) |>
#'   nfhs5_by_district() |>
#'   dplyr::summarise(
#'     mean_schooling = mean(v133, na.rm = TRUE),
#'     n = dplyr::n()
#'   ) |>
#'   dplyr::collect() |>
#'   nfhs5_decode(con, v024, table = "individual") |>
#'   nfhs5_decode(con, sdist, table = "individual")
#' }
nfhs5_by_district <- function(tbl) {
  existing <- dplyr::group_vars(tbl)
  dplyr::group_by(tbl, dplyr::across(dplyr::any_of(c(existing, "v024", "sdist"))))
}


#' Tabulate child gender sequences by parity
#'
#' Reads each mother's birth history, sorts by `bord` (birth order), and builds
#' a gender string per mother: `"M"` for male, `"F"` for female. `"MMF"` means
#' two boys followed by a girl. Counts sequences within parity groups,
#' optionally by state or district.
#'
#' @param con Connection from [nfhs5_connect()].
#' @param by `NULL` (national), `"state"`, or `"district"`. Use
#'   [nfhs5_decode()] after the call to add label columns.
#' @param max_parity Drop sequences longer than this. Default `8`.
#'   Set to `Inf` to keep all.
#'
#' @return Tibble with columns `parity`, `sequence`, `n` (plus `v024`/`sdist`
#'   when `by` is set). Sorted by parity, then descending count.
#' @export
#'
#' @examples
#' \dontrun{
#' # National gender sequences - all parities
#' nfhs5_birth_sequences(con)
#'
#' # Parity-2 only: MM vs MF vs FM vs FF
#' nfhs5_birth_sequences(con) |>
#'   dplyr::filter(parity == 2)
#'
#' # State breakdown for parity 1 and 2
#' nfhs5_birth_sequences(con, by = "state") |>
#'   dplyr::filter(parity <= 2) |>
#'   nfhs5_decode(con, v024, table = "individual")
#' }
nfhs5_birth_sequences <- function(con, by = NULL, max_parity = 8L) {
  if (!is.null(by) && !by %in% c("state", "district")) {
    cli::cli_abort("{.arg by} must be {.val NULL}, {.val \"state\"}, or {.val \"district\"}.")
  }

  births <- nfhs5_table(con, "births") |>
    dplyr::filter(!is.na(.data$b4)) |>
    dplyr::mutate(sex = dplyr::if_else(.data$b4 == 1L, "M", "F")) |>
    dplyr::select("caseid", "bord", "sex")

  geo_cols <- switch(by %||% "none",
    state    = "v024",
    district = c("v024", "sdist"),
    "none"   = character(0)
  )
  if (length(geo_cols) > 0) {
    geo <- nfhs5_table(con, "individual") |>
      dplyr::select(dplyr::all_of(c("caseid", geo_cols)))
    births <- dplyr::left_join(births, geo, by = "caseid")
  }

  mother_group <- c(geo_cols, "caseid")

  seqs <- births |>
    dplyr::group_by(dplyr::across(dplyr::all_of(mother_group))) |>
    dplyr::summarise(
      parity   = dplyr::n(),
      sequence = dplyr::sql("STRING_AGG(sex, '' ORDER BY bord)"),
      .groups  = "drop"
    )

  if (is.finite(max_parity)) {
    seqs <- dplyr::filter(seqs, .data$parity <= max_parity)
  }

  count_group <- c(geo_cols, "parity", "sequence")

  seqs |>
    dplyr::group_by(dplyr::across(dplyr::all_of(count_group))) |>
    dplyr::summarise(n = dplyr::n(), .groups = "drop") |>
    dplyr::arrange(.data$parity, dplyr::desc(.data$n)) |>
    dplyr::collect()
}
