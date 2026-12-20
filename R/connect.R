#' Connect to the NFHS-5 data directory
#'
#' Opens a DuckDB in-memory connection and registers each Parquet file as a
#' view. Then attaches `labels.duckdb` as the read-only schema `labels`.
#'
#' @param data_dir Directory that contains the `*.parquet` files and
#'   `labels.duckdb`. To set it for all calls, use
#'   `options(nfhs5.data_dir = "...")`.
#' @param read_only Logical. Default `TRUE`. The function gives it to
#'   `DBI::dbConnect()`.
#' @param memory_limit DuckDB memory limit. Default `"1GB"`.
#' @param temp_directory DuckDB spill directory. If DuckDB cannot write to this
#'   directory, it stops and does not spill.
#' @param threads DuckDB thread count. Default `getOption("nfhs5.threads", 4)`.
#'   Each thread has its own row-group buffer, thus one thread for each core
#'   goes over the memory limit on wide recodes. `NULL` keeps the DuckDB default.
#'
#' @return A `DBIConnection` object. Give it to all other `nfhs5_*` functions.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' # nfhs5_connect() reads getOption("nfhs5.data_dir"). Use data_dir to set a different path
#' nfhs5_table(con, "individual")
#' nfhs5_disconnect(con)
nfhs5_connect <- function(data_dir = getOption("nfhs5.data_dir"), read_only = TRUE,
                          memory_limit = "1GB",
                          temp_directory = file.path(tempdir(), "nfhs5-duckdb"),
                          threads = getOption("nfhs5.threads", 4L)) {
  .nfhs5_connect(data_dir, read_only, memory_limit, temp_directory, threads)
}

# tables: register only these; views of the wide recodes are slow to make
.nfhs5_connect <- function(data_dir, read_only = TRUE, memory_limit = "1GB",
                           temp_directory = file.path(tempdir(), "nfhs5-duckdb"),
                           threads = getOption("nfhs5.threads", 4L), tables = NULL) {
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
  if (!is.null(tables)) {
    parquet_files <- parquet_files[tools::file_path_sans_ext(basename(parquet_files)) %in% tables]
  }

  memory_limit <- .check_memory_limit(memory_limit)
  threads <- .check_count(threads, "threads", allow_null = TRUE)

  con <- DBI::dbConnect(.duckdb_drv(), dbdir = ":memory:", read_only = read_only)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  .duckdb_tune(con, memory_limit, temp_directory, threads)
  # The join_order optimizer reads all columns of a wide view, also when there is no join
  DBI::dbExecute(con, "SET parquet_metadata_cache = true")
  DBI::dbExecute(con, "SET disabled_optimizers = 'join_order'")

  tbl_names <- character(length(parquet_files))
  for (i in seq_along(parquet_files)) {
    tbl_names[[i]] <- tools::file_path_sans_ext(basename(parquet_files[[i]]))

    DBI::dbExecute(con, sprintf(
      "CREATE VIEW %s AS SELECT * FROM read_parquet('%s')",
      DBI::dbQuoteIdentifier(con, tbl_names[[i]]), .sql_str(parquet_files[[i]])
    ))
  }

  labels_ok <- .attach_labels(con, data_dir)

  register_views(con)
  .register_cmc_macros(con)

  attr(con, "nfhs5_partition") <- .nfhs5_partition_tbls(con)
  attr(con, "nfhs5_labels") <- labels_ok
  attr(con, "nfhs5_parquet") <- stats::setNames(parquet_files, tbl_names)
  attr(con, "nfhs5_fields") <- new.env(parent = emptyenv())
  attr(con, "nfhs_pkg") <- "nfhs5"
  attr(con, "nfhs_data_dir") <- data_dir
  cli::cli_alert_success(
    "Connected. {length(parquet_files)} table(s): {paste(tbl_names, collapse = ', ')}"
  )
  on.exit(NULL) # Setup is complete. Do not disconnect on exit
  con
}

# TRUE if the labels are available
.attach_labels <- function(con, data_dir) {
  labels_db <- file.path(data_dir, "labels.duckdb")
  tryCatch(
    {
      DBI::dbExecute(con, sprintf("ATTACH '%s' AS labels (READ_ONLY)", .sql_str(labels_db)))
      .register_label_views(con)
      TRUE
    },
    error = function(e) {
      cli::cli_warn(
        "Cannot attach labels.duckdb. The label functions will not work. {conditionMessage(e)}"
      )
      FALSE
    }
  )
}

# skips the slow views of the wide Parquet files
.nfhs5_connect_labels <- function(data_dir, threads = NULL) {
  con <- DBI::dbConnect(.duckdb_drv(), dbdir = ":memory:")
  if (!is.null(threads)) DBI::dbExecute(con, sprintf("SET threads = %d", threads))
  attr(con, "nfhs5_labels") <- .attach_labels(con, data_dir)
  attr(con, "nfhs_data_dir") <- data_dir
  con
}

.register_cmc_macros <- function(con) {
  DBI::dbExecute(
    con,
    "CREATE OR REPLACE MACRO cmc_year(cmc) AS
     1900 + CAST(FLOOR((cmc - 1) / 12) AS INTEGER)"
  )
  DBI::dbExecute(
    con,
    "CREATE OR REPLACE MACRO cmc_month(cmc) AS
     CAST(((CAST(cmc AS INTEGER) - 1) % 12) + 1 AS INTEGER)"
  )
  DBI::dbExecute(
    con,
    "CREATE OR REPLACE MACRO cmc_date(cmc) AS
     MAKE_DATE(cmc_year(cmc), cmc_month(cmc), 1)"
  )
  DBI::dbExecute(
    con,
    "CREATE OR REPLACE MACRO cdc_date(cdc) AS
     DATE '1899-12-30' + CAST(cdc AS INTEGER)"
  )
}

#' Disconnect from NFHS-5
#'
#' @param con Connection from [nfhs5_connect()].
#' @return `NULL`, invisibly.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' nfhs5_tables(con)
#' nfhs5_disconnect(con)
nfhs5_disconnect <- function(con) {
  if (.nfhs5_con_valid(con)) {
    DBI::dbDisconnect(con, shutdown = TRUE)
  }
  invisible(NULL)
}
