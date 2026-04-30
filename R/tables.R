# Internal: partition all registered tables into raw data tables and views.
# Returns a list with $raw and $views.
.nfhs5_partition_tbls <- function(con) {
  all_tbls <- DBI::dbListTables(con)
  raw <- all_tbls[!grepl("^meta_|^labels\\.", all_tbls)]
  list(
    raw   = raw[!raw %in% NFHS5_VIEW_NAMES],
    views = intersect(all_tbls, NFHS5_VIEW_NAMES)
  )
}


#' Get a lazy tbl for a table or pre-joined view
#'
#' Accepts raw data tables (`"individual"`, `"children"`, ...) and pre-joined
#' views (`"mother_child"`, `"hh_member"`, ...). See [nfhs5_tables()] and
#' [nfhs5_views()].
#'
#' @param con Connection from [nfhs5_connect()].
#' @param table Table or view name.
#'
#' @return Lazy `tbl_dbi`.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs5_connect("~/data/nfhs5")
#'
#' # Raw table
#' ind <- nfhs5_table(con, "individual")
#'
#' # Pre-joined view
#' mc <- nfhs5_table(con, "mother_child")
#' mc |>
#'   dplyr::select(caseid, v024, v457, hw5) |>
#'   dplyr::collect()
#' }
nfhs5_table <- function(con, table) {
  tbls <- .nfhs5_partition_tbls(con)
  if (!table %in% c(tbls$raw, tbls$views)) {
    cli::cli_abort(c(
      "x" = "Table/view {.val {table}} not found.",
      "i" = "Data tables: {.val {tbls$raw}}",
      "i" = "Pre-joined views: {.val {tbls$views}}"
    ))
  }
  dplyr::tbl(con, table)
}


#' List raw data tables
#'
#' One table per Parquet file. For pre-joined views see [nfhs5_views()].
#'
#' @param con Connection from [nfhs5_connect()].
#' @return Character vector of table names.
#' @export
nfhs5_tables <- function(con) .nfhs5_partition_tbls(con)$raw


#' List pre-joined views
#'
#' SQL views registered at connect time. Each joins two NFHS-5 tables on
#' `caseid`; no data is copied. Returns `character(0)` if a source table was
#' missing at connect.
#'
#' @param con Connection from [nfhs5_connect()].
#' @return Character vector of view names.
#' @export
#'
#' @examples
#' \dontrun{
#' nfhs5_views(con)
#' # [1] "mother_child"  "mother_birth"  "mother_couple"
#' #     "hh_individual" "hh_member"
#' }
nfhs5_views <- function(con) .nfhs5_partition_tbls(con)$views
