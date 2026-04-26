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
#'
#' @return Invisibly returns `output_dir`.
#' @export
nfhs5_build <- function(
    dta_root,
    output_dir,
    compression = "zstd",
    tables = c("births", "children", "couples", "fieldworker",
               "household", "household_member", "individual", "men")
) {
  rlang::check_installed(c("haven", "arrow", "duckdb", "DBI"))

  dta_files <- list(
    births           = file.path(dta_root, "Births",          "IABR7EFL.DTA"),
    children         = file.path(dta_root, "Children",        "IAKR7EFL.DTA"),
    couples          = file.path(dta_root, "Couples",         "IACR7EFL.DTA"),
    fieldworker      = file.path(dta_root, "FieldWorker",     "IAFW7BFL.DTA"),
    household        = file.path(dta_root, "Household",       "IAHR7EFL.DTA"),
    household_member = file.path(dta_root, "HouseholdMember", "IAPR7EFL.DTA"),
    individual       = file.path(dta_root, "Individual",      "IAIR7EFL.DTA"),
    men              = file.path(dta_root, "Men",             "IAMR7EFL.DTA")
  )

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  labels_db <- file.path(output_dir, "labels.duckdb")

  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = labels_db)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  # Create metadata tables up front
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
    if (!file.exists(path)) {
      cli::cli_warn("Skipping {tbl}: {path} not found.")
      next
    }

    out_parquet <- file.path(output_dir, paste0(tbl, ".parquet"))
    cli::cli_progress_step("Reading {tbl} from {basename(path)}")

    df <- haven::read_dta(path)

    # --- variable labels ---
    var_labels <- tibble::tibble(
      table_name     = tbl,
      variable       = tolower(names(df)),
      variable_label = vapply(df, function(col) {
        lbl <- attr(col, "label")
        if (is.null(lbl)) "" else as.character(lbl)
      }, character(1))
    )
    DBI::dbAppendTable(con, "meta_variable_labels", var_labels)

    # --- value labels ---
    val_rows <- lapply(names(df), function(col) {
      lbls <- attr(df[[col]], "labels")
      if (is.null(lbls) || length(lbls) == 0) return(NULL)
      tibble::tibble(
        table_name = tbl,
        variable   = tolower(col),
        value      = as.double(lbls),
        label      = names(lbls)
      )
    })
    val_rows <- do.call(rbind, Filter(Negate(is.null), val_rows))
    if (!is.null(val_rows) && nrow(val_rows) > 0) {
      DBI::dbAppendTable(con, "meta_value_labels", val_rows)
    }

    # --- strip haven attributes, lower-case names, write parquet ---
    names(df) <- tolower(names(df))
    df <- haven::zap_labels(df)
    df <- haven::zap_label(df)

    cli::cli_progress_step("Writing {tbl}.parquet ({nrow(df)} rows, {ncol(df)} cols)")
    arrow::write_parquet(df, out_parquet, compression = compression)
    cli::cli_progress_done()
    rm(df); gc(verbose = FALSE)
  }

  cli::cli_alert_success("Done. Output in {output_dir}")
  invisible(output_dir)
}
