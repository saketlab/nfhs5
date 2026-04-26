#' Get a lazy dbplyr table reference
#'
#' Returns a lazy `tbl` that can be manipulated with dplyr verbs without
#' loading data into memory.
#'
#' @param con Connection from [nfhs5_connect()].
#' @param table One of `"births"`, `"children"`, `"couples"`, `"fieldworker"`,
#'   `"household"`, `"household_member"`, `"individual"`, `"men"`.
#'
#' @return A `tbl_dbi` lazy table.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs5_connect("~/data/nfhs5")
#'
#' # Lazy — no data loaded yet
#' ind <- nfhs5_table(con, "individual")
#'
#' # Use dplyr verbs; collect() pulls into memory
#' ind |>
#'   dplyr::filter(v024 == 1) |>
#'   dplyr::select(caseid, v024, v106, v190) |>
#'   dplyr::collect()
#' }
nfhs5_table <- function(con, table) {
  available <- nfhs5_tables(con)
  if (!table %in% available) {
    cli::cli_abort(c(
      "x" = "Table {.val {table}} not found.",
      "i" = "Available: {.val {available}}"
    ))
  }
  dplyr::tbl(con, table)
}


#' List available tables
#'
#' @param con Connection from [nfhs5_connect()].
#' @return Character vector of table names (excludes metadata tables).
#' @export
nfhs5_tables <- function(con) {
  all_tbls <- DBI::dbListTables(con)
  # Exclude the labels schema tables
  all_tbls[!grepl("^meta_|^labels\\.", all_tbls)]
}
