#' Build NFHS-5 Parquet files and labels database from Stata DTA sources
#'
#' Reads each DTA file with `haven::read_dta()`, writes a Parquet file per
#' table via `arrow::write_parquet()`, and stores all variable/value labels in
#' a small `labels.duckdb`.
#'
#' @param dta_root Path to the NFHS5 data root directory (the folder that
#'   contains `Births/`, `Children/`, etc.).
#' @param output_dir Directory where Parquet files and `labels.duckdb` will be
#'   written. Created if it does not exist.
#' @param compression Parquet compression codec. `"zstd"` gives the best ratio;
#'   `"snappy"` is faster to read. Default `"zstd"`.
#' @param tables Character vector of table names to build. Defaults to all 8.
#' @param chunk_size Upper bound on rows per chunk, narrowed further so no
#'   chunk exceeds `chunk_bytes`.
#' @param chunk_bytes Cell budget per chunk (rows x cols x 8), also the Parquet
#'   row-group size. Default `300e6`. On the 6482-column household recode,
#'   `100e6` peaks at ~0.8GB and `600e6` at ~1.8GB, and the output halves in
#'   size across that range.
#' @inheritParams nfhs5_connect
#'
#' @return Invisibly returns `output_dir`.
#' @export
nfhs5_build <- function(
  dta_root,
  output_dir,
  compression = "zstd",
  chunk_size = 50000L,
  chunk_bytes = 300e6,
  memory_limit = "512MB",
  temp_directory = file.path(tempdir(), "nfhs5-build-duckdb"),
  threads = 2L,
  tables = c(
    "births", "children", "couples", "fieldworker",
    "household", "household_member", "individual", "men"
  )
) {
  rlang::check_installed(c("haven", "arrow", "duckdb", "DBI"))
  chunk_size <- .check_count(chunk_size, "chunk_size")
  threads <- .check_count(threads, "threads")
  if (length(chunk_bytes) != 1L || is.na(chunk_bytes) || chunk_bytes < 1e6) {
    cli::cli_abort("{.arg chunk_bytes} must be at least {.val {1e6}}.")
  }
  compression <- match.arg(tolower(compression), c("zstd", "snappy"))
  memory_limit <- .check_memory_limit(memory_limit)

  dta_files <- list(
    births           = file.path(dta_root, "Births", "IABR7EFL.DTA"),
    children         = file.path(dta_root, "Children", "IAKR7EFL.DTA"),
    couples          = file.path(dta_root, "Couples", "IACR7EFL.DTA"),
    fieldworker      = file.path(dta_root, "FieldWorker", "IAFW7BFL.DTA"),
    household        = file.path(dta_root, "Household", "IAHR7EFL.DTA"),
    household_member = file.path(dta_root, "HouseholdMember", "IAPR7EFL.DTA"),
    individual       = file.path(dta_root, "Individual", "IAIR7EFL.DTA"),
    men              = file.path(dta_root, "Men", "IAMR7EFL.DTA")
  )

  unknown <- setdiff(tables, names(dta_files))
  if (length(unknown)) cli::cli_abort("Unknown table(s): {.val {unknown}}.")

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  labels_db <- file.path(output_dir, "labels.duckdb")

  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = labels_db)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  .duckdb_tune(con, memory_limit, temp_directory, threads)

  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS meta_variable_labels (
      table_name    VARCHAR,
      variable      VARCHAR,
      variable_label VARCHAR
    )
  ")
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS meta_value_labels (
      table_name VARCHAR,
      variable   VARCHAR,
      value      DOUBLE,
      label      VARCHAR
    )
  ")

  for (tbl in tables) {
    path <- dta_files[[tbl]]
    out_parquet <- file.path(output_dir, paste0(tbl, ".parquet"))
    cli::cli_progress_step("Reading {tbl} from {basename(path)}")

    meta <- tryCatch(
      haven::read_dta(path, n_max = 0L),
      error = function(e) {
        cli::cli_warn("Skipping {tbl}: {e$message}")
        NULL
      }
    )
    if (is.null(meta)) next

    lower_names <- tolower(names(meta))

    var_labels <- tibble::tibble(
      table_name = tbl,
      variable = lower_names,
      variable_label = vapply(meta, function(col) {
        lbl <- attr(col, "label")
        if (is.null(lbl)) "" else as.character(lbl)
      }, character(1))
    )
    DBI::dbExecute(con, "DELETE FROM meta_variable_labels WHERE table_name = ?", params = list(tbl))
    DBI::dbExecute(con, "DELETE FROM meta_value_labels WHERE table_name = ?", params = list(tbl))
    DBI::dbAppendTable(con, "meta_variable_labels", var_labels)

    val_rows <- dplyr::bind_rows(lapply(seq_along(meta), function(i) {
      lbls <- attr(meta[[i]], "labels")
      if (is.null(lbls) || length(lbls) == 0) {
        return(NULL)
      }
      tibble::tibble(
        table_name = tbl,
        variable   = lower_names[[i]],
        value      = as.double(lbls),
        label      = names(lbls)
      )
    }))
    if (nrow(val_rows) > 0) {
      DBI::dbAppendTable(con, "meta_value_labels", val_rows)
    }

    rm(meta, var_labels, val_rows)
    rows_per_chunk <- .rows_per_chunk(length(lower_names), chunk_size, chunk_bytes)

    staged <- paste0(out_parquet, ".tmp")
    if (file.exists(staged)) unlink(staged)
    writer <- NULL
    on.exit(if (file.exists(staged)) unlink(staged), add = TRUE)
    offset <- 0L
    part <- 0L
    repeat {
      chunk <- haven::read_dta(path, skip = offset, n_max = rows_per_chunk)
      n <- nrow(chunk)
      if (n == 0L) break
      names(chunk) <- lower_names
      tab <- arrow::as_arrow_table(haven::zap_label(haven::zap_labels(chunk)))
      rm(chunk)
      if (is.null(writer)) {
        writer <- arrow::ParquetFileWriter$create(
          tab$schema,
          arrow::FileOutputStream$create(staged),
          properties = arrow::ParquetWriterProperties$create(
            names(tab), compression = compression
          )
        )
      }
      writer$WriteTable(tab, chunk_size = rows_per_chunk)
      part <- part + 1L
      offset <- offset + n
      rm(tab)
      if (n < rows_per_chunk) break
    }
    if (part == 0L) {
      cli::cli_warn("Skipping empty table {.val {tbl}}.")
      next
    }
    writer$Close()
    if (file.exists(out_parquet)) unlink(out_parquet)
    if (!file.rename(staged, out_parquet)) {
      cli::cli_abort("Could not replace {.path {out_parquet}} with completed output.")
    }
    cli::cli_inform(
      "Wrote {tbl}.parquet ({offset} rows x {length(lower_names)} cols
       in {part} chunk{?s} of {rows_per_chunk} rows)."
    )
  }

  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_var_labels ON meta_variable_labels(variable, table_name)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_val_labels ON meta_value_labels(variable, table_name)")

  cli::cli_alert_success("Done. Output in {output_dir}")
  invisible(output_dir)
}
