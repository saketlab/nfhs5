# DHS Century-Month Code (CMC) helpers
#
# DHS surveys store dates as CMC: months elapsed since January 1900.
# Formula: CMC = (year - 1900) * 12 + month
# These helpers make date variables human-readable without codebook knowledge.
#
# NOTE: these are pure R functions and run on in-memory data only.
# Always call collect() before using them in a dplyr pipeline.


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
#' nfhs5_cmc_year(1404) # => 2017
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
#' nfhs5_cmc_date(1404) # => "2017-12-01"
nfhs5_cmc_date <- function(cmc) {
  as.Date(paste(nfhs5_cmc_year(cmc), nfhs5_cmc_month(cmc), "01", sep = "-"))
}


# Geographic grouping helpers
# These work in both lazy (DuckDB) and in-memory contexts.
# Use them in a pipeline before summarise(); call nfhs5_decode() after collect()
# to add human-readable _label columns for v024 and sdist.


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


# Birth sequence helpers -----------------------------------------------------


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

  # Pull birth history: order + sex only (tiny subset of 1.27M rows)
  births <- nfhs5_table(con, "births") |>
    dplyr::select(caseid, bord, b4) |>
    dplyr::collect() |>
    dplyr::mutate(
      sex = dplyr::if_else(b4 == 1L, "M", "F", missing = NA_character_)
    ) |>
    dplyr::filter(!is.na(sex))

  # Optionally join geography from individual table
  geo_vars <- switch(by %||% "none",
    state    = c("caseid", "v024"),
    district = c("caseid", "v024", "sdist"),
    "none"   = NULL
  )
  if (!is.null(geo_vars)) {
    geo <- nfhs5_table(con, "individual") |>
      dplyr::select(dplyr::all_of(geo_vars)) |>
      dplyr::collect()
    births <- dplyr::left_join(births, geo, by = "caseid")
  }

  # Group keys per mother include geography if requested
  mother_keys <- c(setdiff(geo_vars, "caseid"), "caseid")
  mother_keys <- mother_keys[mother_keys %in% names(births)]

  # Build one sequence string per mother (bord=1 is first born)
  seqs <- births |>
    dplyr::arrange(caseid, bord) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(mother_keys))) |>
    dplyr::summarise(
      parity   = dplyr::n(),
      sequence = paste(sex, collapse = ""),
      .groups  = "drop"
    )

  if (is.finite(max_parity)) seqs <- dplyr::filter(seqs, parity <= max_parity)

  # Count sequences, drop caseid from grouping
  count_keys <- c(setdiff(geo_vars, "caseid"), "parity", "sequence")
  count_keys <- count_keys[count_keys %in% names(seqs)]

  seqs |>
    dplyr::count(dplyr::across(dplyr::all_of(count_keys)), name = "n") |>
    dplyr::arrange(parity, dplyr::desc(n))
}

#' @importFrom rlang %||%
NULL
