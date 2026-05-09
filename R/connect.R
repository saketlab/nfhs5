#' Connect to the NFHS-5 data directory
#'
#' Opens a DuckDB in-memory connection and registers each Parquet file as a
#' view, then attaches `labels.duckdb` as a read-only schema named `labels`.
#'
#' @param data_dir Directory containing `*.parquet` files and `labels.duckdb`.
#'   Can be set globally via `options(nfhs5.data_dir = "...")`.
#' @param read_only Logical. Default `TRUE`. Passed to `DBI::dbConnect()`.
#'
#' @return A `DBIConnection` object. Pass to all other `nfhs5_*` functions.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs5_connect("~/data/nfhs5")
#' nfhs5_table(con, "individual")
#' nfhs5_disconnect(con)
#' }
nfhs5_connect <- function(data_dir = getOption("nfhs5.data_dir"), read_only = TRUE) {
  if (is.null(data_dir)) {
    cli::cli_abort(c(
      "x" = "{.arg data_dir} is NULL.",
      "i" = "Set it with {.code options(nfhs5.data_dir = '/path/to/nfhs5')}"
    ))
  }
  data_dir <- normalizePath(data_dir, mustWork = TRUE)

  parquet_files <- list.files(data_dir, pattern = "\\.parquet$", full.names = TRUE)
  if (length(parquet_files) == 0) {
    cli::cli_abort("No .parquet files found in {data_dir}. Run {.fn nfhs5_build} first.")
  }

  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:", read_only = read_only)

  tbl_names <- character(length(parquet_files))
  for (i in seq_along(parquet_files)) {
    tbl_names[[i]] <- tools::file_path_sans_ext(basename(parquet_files[[i]]))
    DBI::dbExecute(con, sprintf(
      "CREATE VIEW %s AS SELECT * FROM read_parquet('%s')",
      DBI::dbQuoteIdentifier(con, tbl_names[[i]]), parquet_files[[i]]
    ))
  }

  labels_db <- file.path(data_dir, "labels.duckdb")
  tryCatch(
    DBI::dbExecute(con, sprintf("ATTACH '%s' AS labels (READ_ONLY)", labels_db)),
    error = function(e) {
      cli::cli_warn(
        "Could not attach labels.duckdb. Label functions will not work. {conditionMessage(e)}"
      )
    }
  )

  register_views(con)
  .register_cmc_macros(con)

  attr(con, "nfhs5_data_dir") <- data_dir
  cli::cli_alert_success(
    "Connected. {length(parquet_files)} table(s): {paste(tbl_names, collapse = ', ')}"
  )
  con
}


# SQL equivalents of nfhs5_cmc_year/month/date() for use in lazy pipelines.
.register_cmc_macros <- function(con) {
  DBI::dbExecute(con,
    "CREATE OR REPLACE MACRO cmc_year(cmc) AS
     1900 + CAST(FLOOR((cmc - 1) / 12) AS INTEGER)")
  DBI::dbExecute(con,
    "CREATE OR REPLACE MACRO cmc_month(cmc) AS
     CAST(((CAST(cmc AS INTEGER) - 1) % 12) + 1 AS INTEGER)")
  DBI::dbExecute(con,
    "CREATE OR REPLACE MACRO cmc_date(cmc) AS
     MAKE_DATE(cmc_year(cmc), cmc_month(cmc), 1)")
}


#' Disconnect from NFHS-5
#'
#' @param con Connection returned by [nfhs5_connect()].
#' @return Invisibly `NULL`.
#' @export
nfhs5_disconnect <- function(con) {
  DBI::dbDisconnect(con, shutdown = TRUE)
  invisible(NULL)
}
