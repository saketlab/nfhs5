# The tables that nfhs5_build() knows, and the DHS layout path of each DTA file
.NFHS5_DTA_RELPATHS <- c(
  births           = "Births/IABR7EFL.DTA",
  children         = "Children/IAKR7EFL.DTA",
  couples          = "Couples/IACR7EFL.DTA",
  fieldworker      = "FieldWorker/IAFW7BFL.DTA",
  household        = "Household/IAHR7EFL.DTA",
  household_member = "HouseholdMember/IAPR7EFL.DTA",
  individual       = "Individual/IAIR7EFL.DTA",
  men              = "Men/IAMR7EFL.DTA"
)

.NFHS5_ID_COLS <- list(
  household = "hhid", household_member = c("hhid", "hvidx"), individual = "caseid",
  births = c("caseid", "bidx"), children = c("caseid", "midx"), couples = "caseid",
  men = "mcaseid", fieldworker = "fw000"
)


#' Build NFHS-5 Parquet files and a labels database from Stata DTA files
#'
#' Reads each DTA file with `haven::read_dta()` and writes one Parquet file for
#' each table with `arrow::write_parquet()`. Keeps all variable labels and value
#' labels in a small `labels.duckdb`.
#'
#' The function writes each table fully to a temporary Parquet file and does a
#' check of its schema. Then it moves the file into position and commits the
#' labels. Thus, if the read, the conversion or the write fails, the last good
#' output for that table stays. The move and the label commit are each atomic,
#' but not together. After a crash between the two, the labels of that table
#' are from the previous build. To correct this, run `nfhs5_build()` again for
#' that table.
#'
#' @param dta_root Directory that contains the NFHS-5 DTA files. The function
#'   finds each file by its DHS name (for example `IABR7EFL.DTA`, in any case)
#'   anywhere below this directory. Thus the DHS folder layout
#'   (`Births/`, `Children/`, ...) and a flat folder both work.
#' @param output_dir Directory for the Parquet files and `labels.duckdb`. The
#'   function makes the directory if it does not exist.
#' @param compression Parquet compression codec. `"zstd"` gives the best ratio.
#'   `"snappy"` is faster to read. Default `"zstd"`.
#' @param tables Character vector of table names to build. Default `NULL`:
#'   build each table that has a DTA file under `dta_root`, and skip the
#'   others. Each table that you name here must have its DTA file.
#' @param chunk_size Maximum number of rows in each chunk. The function makes
#'   the chunk smaller if necessary to stay in `chunk_bytes`.
#' @param chunk_bytes Cell budget for each chunk (rows x cols x 8), and also the
#'   Parquet row-group size. Default `1e9`. Smaller chunks are slower, and on
#'   wide tables they increase peak memory. There is no minimum row count.
#' @param max_memory Upper limit for the peak memory of the build, as a DuckDB
#'   size string (default `"6GB"`). Before it reads data, the function
#'   calculates the peak as `0.5GB + 3 * chunk_bytes + memory_limit`, and
#'   stops if the result is more than `max_memory`. Each chunk is in memory three
#'   times: as R columns, as an Arrow table, and as the Parquet row group. The
#'   default settings give approximately 3.5GB. The measured peak on the real
#'   NFHS-5 files is 3.2GB (individual, 5972 columns).
#' @param skip_errors If `TRUE`, the function gives a warning for each table
#'   that it cannot read or convert, and continues with the other tables.
#'   Default `FALSE`: the first error stops the build. Code that uses the
#'   output cannot see the difference between an incomplete build and a
#'   complete build.
#' @param tagged_na How to process the Stata tagged missing values (`.a`-`.z`).
#'   The NFHS-5 files use `.a` for a question that applied but has no valid
#'   answer, and `.` for a question that did not apply. Parquet
#'   has only one `NA`, thus both values become `NA`. `"keep"` (default) also
#'   records each tagged cell and its tag label in `labels.duckdb`, where
#'   [nfhs5_missing()] finds them. `"drop"` discards the tags. `"error"` stops
#'   and gives the column names.
#' @inheritParams nfhs5_connect
#'
#' @return `output_dir`, invisibly.
#' @export
#'
#' @examples
#' \dontrun{
#' # DTA files from the DHS Program (you must register)
#' nfhs5_build(dta_root = "~/data/NFHS5", output_dir = "~/data/nfhs5")
#' }
nfhs5_build <- function(
  dta_root,
  output_dir,
  compression = "zstd",
  chunk_size = 50000L,
  chunk_bytes = 1e9,
  memory_limit = "512MB",
  max_memory = "6GB",
  temp_directory = file.path(tempdir(), "nfhs5-build-duckdb"),
  threads = 2L,
  tables = NULL,
  skip_errors = FALSE,
  tagged_na = c("keep", "drop", "error")
) {
  rlang::check_installed(c("haven", "arrow", "duckdb", "DBI"))
  chunk_size <- .check_count(chunk_size, "chunk_size")
  threads <- .check_count(threads, "threads")
  if (!.is_scalar_number(chunk_bytes) || !is.finite(chunk_bytes) || chunk_bytes < 1e6) {
    cli::cli_abort("{.arg chunk_bytes} must be a finite number at least {.val {1e6}}.")
  }
  compression <- match.arg(tolower(compression), c("zstd", "snappy"))
  memory_limit <- .check_memory_limit(memory_limit)
  max_memory <- .check_memory_limit(max_memory, "max_memory")
  .check_build_memory(chunk_bytes, memory_limit, max_memory)
  tagged_na <- match.arg(tagged_na)

  dta_files <- .nfhs5_find_dta(dta_root)

  if (is.null(tables)) {
    tables <- names(dta_files)[file.exists(dta_files)]
    if (length(tables) == 0) {
      cli::cli_abort(c(
        "x" = "No NFHS-5 DTA files found under {.path {dta_root}}.",
        "i" = "Expected file names: {.file {basename(.NFHS5_DTA_RELPATHS)}}."
      ))
    }
    absent <- setdiff(names(dta_files), tables)
    if (length(absent)) cli::cli_inform("No DTA file for {.val {absent}}. The build skips {?it/them}.")
  }

  tables <- rlang::arg_match(tables, names(dta_files), multiple = TRUE)

  requested_paths <- dta_files[tables]
  missing_paths <- requested_paths[!file.exists(requested_paths)]
  if (length(missing_paths) > 0 && !skip_errors) {
    missing_bullets <- stats::setNames(paste0("{.path ", missing_paths, "}"), rep("*", length(missing_paths)))
    cli::cli_abort(c(
      "x" = "{length(missing_paths)} requested DTA file{?s} not found under {.path {dta_root}}:",
      missing_bullets
    ))
  }
  # With skip_errors = TRUE, the loop gives a warning for each table that has no file
  failures <- character(0)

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
  # row is the 0-based Parquet row, the same as file_row_number in DuckDB
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS meta_missing (
      table_name VARCHAR,
      variable   VARCHAR,
      row        BIGINT,
      tag        VARCHAR
    )
  ")
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS meta_missing_labels (
      table_name VARCHAR,
      variable   VARCHAR,
      tag        VARCHAR,
      label      VARCHAR
    )
  ")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS meta_build (table_name VARCHAR, tagged_na VARCHAR)")

  for (tbl in tables) {
    result <- tryCatch(
      {
        .nfhs5_build_table(
          tbl, dta_files[[tbl]], output_dir, con,
          chunk_size, chunk_bytes, compression, tagged_na
        )
        NULL
      },
      error = identity
    )
    if (!is.null(result)) {
      if (skip_errors) {
        cli::cli_warn("Skipped {.val {tbl}}: {conditionMessage(result)}")
        failures <- c(failures, tbl)
        next
      }
      cli::cli_abort(
        "Cannot build {.val {tbl}}: {conditionMessage(result)}",
        parent = result
      )
    }
  }

  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_var_labels ON meta_variable_labels(variable, table_name)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_val_labels ON meta_value_labels(variable, table_name)")

  if (length(failures) > 0) {
    cli::cli_warn("Build complete. It skipped {length(failures)} table{?s}: {.val {failures}}")
  } else {
    cli::cli_alert_success("Done. Output in {output_dir}")
  }
  invisible(output_dir)
}


# Full path of each DTA file. Use the DHS layout path if it exists. If not, use
# a match on the file name (in any case) anywhere under dta_root
.nfhs5_find_dta <- function(dta_root) {
  canonical <- file.path(dta_root, .NFHS5_DTA_RELPATHS)
  found <- list.files(dta_root,
    pattern = "\\.dta$", recursive = TRUE,
    full.names = TRUE, ignore.case = TRUE
  )
  hit <- match(tolower(basename(.NFHS5_DTA_RELPATHS)), tolower(basename(found)))
  use_hit <- !file.exists(canonical) & !is.na(hit)
  canonical[use_hit] <- found[hit[use_hit]]
  stats::setNames(canonical, names(.NFHS5_DTA_RELPATHS))
}


#' @keywords internal
#' @noRd
.nfhs5_build_table <- function(tbl, path, output_dir, con,
                               chunk_size, chunk_bytes, compression, tagged_na) {
  out_parquet <- file.path(output_dir, paste0(tbl, ".parquet"))
  cli::cli_progress_step("Read {tbl} from {basename(path)}")

  meta <- haven::read_dta(path, n_max = 0L)
  lower_names <- tolower(names(meta))
  names(meta) <- lower_names
  double_cols <- lower_names[vapply(meta, is.double, logical(1))]

  var_labels <- tibble::tibble(
    table_name = tbl,
    variable = lower_names,
    variable_label = vapply(meta, function(col) {
      # exact = TRUE: do not do a partial match on "labels"
      lbl <- attr(col, "label", exact = TRUE)
      if (is.null(lbl)) "" else as.character(lbl)
    }, character(1))
  )

  tag_labels <- NULL
  lbls_list <- lapply(meta, attr, which = "labels")
  has_lbls <- lengths(lbls_list) > 0
  if (any(has_lbls)) {
    n_each <- lengths(lbls_list[has_lbls])
    val_rows <- tibble::tibble(
      table_name = tbl,
      variable   = rep(lower_names[has_lbls], n_each),
      value      = as.double(unlist(unname(lbls_list[has_lbls]))),
      label      = unlist(lapply(lbls_list[has_lbls], names), use.names = FALSE)
    )
    tagged_key <- haven::is_tagged_na(val_rows$value)
    if (any(tagged_key)) {
      if (tagged_na == "error") .nfhs5_tagged_abort(tbl, unique(val_rows$variable[tagged_key]))
      if (tagged_na == "keep") {
        tag_labels <- tibble::tibble(
          table_name = tbl, variable = val_rows$variable[tagged_key],
          tag = haven::na_tag(val_rows$value[tagged_key]), label = val_rows$label[tagged_key]
        )
      }
      # A tagged key cannot join as a DOUBLE. tag_labels keeps it
      val_rows <- val_rows[!tagged_key, ]
    }
  } else {
    val_rows <- tibble::tibble(
      table_name = character(), variable = character(),
      value = double(), label = character()
    )
  }

  rows_per_chunk <- .rows_per_chunk(length(lower_names), chunk_size, chunk_bytes)

  stage <- paste0("meta_missing_stage_", tbl)
  if (tagged_na == "keep") {
    # A disk table, not a TEMP table: a TEMP table keeps all tagged cells in memory
    DBI::dbExecute(con, sprintf("CREATE OR REPLACE TABLE %s AS SELECT variable, row, tag FROM meta_missing LIMIT 0", stage))
  }

  # The PID suffix gives each build of the same table a different temporary path
  staged <- sprintf("%s.tmp.%d", out_parquet, Sys.getpid())
  if (file.exists(staged)) unlink(staged)
  writer <- NULL
  sink <- NULL
  on.exit(
    {
      if (!is.null(writer)) try(writer$Close(), silent = TRUE)
      if (!is.null(sink)) try(sink$close(), silent = TRUE)
      if (file.exists(staged)) unlink(staged)
      try(DBI::dbExecute(con, sprintf("DROP TABLE IF EXISTS %s", stage)), silent = TRUE)
    },
    add = TRUE
  )

  offset <- 0L
  part <- 0L
  repeat {
    chunk <- haven::read_dta(path, skip = offset, n_max = rows_per_chunk)
    n <- nrow(chunk)
    names(chunk) <- lower_names

    if (tagged_na != "drop" && n > 0L) {
      tagged <- .nfhs5_tagged_cells(chunk[double_cols], offset)
      if (nrow(tagged) && tagged_na == "error") .nfhs5_tagged_abort(tbl, unique(tagged$variable))
      if (nrow(tagged)) DBI::dbAppendTable(con, stage, tagged)
    }

    tab <- arrow::as_arrow_table(haven::zap_label(haven::zap_labels(chunk)))
    rm(chunk)
    # A table with zero rows also gives a schema
    if (is.null(writer)) {
      sink <- arrow::FileOutputStream$create(staged)
      writer <- arrow::ParquetFileWriter$create(
        tab$schema,
        sink,
        properties = arrow::ParquetWriterProperties$create(
          names(tab),
          compression = compression
        )
      )
    }
    if (n > 0L) {
      writer$WriteTable(tab, chunk_size = rows_per_chunk)
      part <- part + 1L
    }
    rm(tab)
    # R does not count Arrow memory. gc() releases the last table before the next read
    invisible(gc(verbose = FALSE))
    offset <- offset + n
    if (n < rows_per_chunk) break
  }

  if (offset == 0L) {
    cli::cli_warn("{.val {tbl}} has 0 rows. The function writes a Parquet file with only its schema.")
  }
  writer$Close()
  writer <- NULL
  sink$close()
  sink <- NULL

  src <- arrow::ReadableFile$create(staged)
  staged_schema <- tryCatch(arrow::ParquetFileReader$create(src)$GetSchema(), finally = src$close())
  if (!identical(sort(staged_schema$names), sort(lower_names))) {
    cli::cli_abort("The columns of the temporary Parquet file for {.val {tbl}} are not the same as the source columns.")
  }

  # Move the Parquet before the label commit. The rename is atomic
  .nfhs5_swap_parquet(staged, out_parquet)

  tryCatch(
    DBI::dbWithTransaction(con, {
      DBI::dbExecute(con, "DELETE FROM meta_variable_labels WHERE table_name = ?", params = list(tbl))
      DBI::dbExecute(con, "DELETE FROM meta_value_labels WHERE table_name = ?", params = list(tbl))
      DBI::dbExecute(con, "DELETE FROM meta_missing WHERE table_name = ?", params = list(tbl))
      DBI::dbExecute(con, "DELETE FROM meta_missing_labels WHERE table_name = ?", params = list(tbl))
      DBI::dbExecute(con, "DELETE FROM meta_build WHERE table_name = ?", params = list(tbl))
      DBI::dbAppendTable(con, "meta_variable_labels", var_labels)
      if (nrow(val_rows) > 0) DBI::dbAppendTable(con, "meta_value_labels", val_rows)
      if (tagged_na == "keep") {
        # Not sorted. A sort uses more memory than the lookups save
        DBI::dbExecute(con, sprintf(
          "INSERT INTO meta_missing SELECT ?, variable, row, tag FROM %s", stage
        ), params = list(tbl))
      }
      if (!is.null(tag_labels)) DBI::dbAppendTable(con, "meta_missing_labels", tag_labels)
      DBI::dbAppendTable(con, "meta_build", data.frame(table_name = tbl, tagged_na = tagged_na))
    }),
    error = function(e) {
      cli::cli_abort("Cannot commit the labels for {.val {tbl}}: {conditionMessage(e)}", parent = e)
    }
  )

  cli::cli_progress_done()
  cli::cli_inform(
    "Wrote {tbl}.parquet ({offset} rows x {length(lower_names)} cols
     in {max(part, 1L)} chunk{?s} of {rows_per_chunk} rows)."
  )
  invisible(tbl)
}


#' @keywords internal
#' @noRd
.nfhs5_swap_parquet <- function(staged, final) {
  if (file.rename(staged, final)) {
    return(invisible(TRUE))
  }
  # On Windows, file.rename() cannot always overwrite. Make a backup first
  if (!file.exists(final)) {
    cli::cli_abort("Cannot write {.path {final}}.")
  }
  backup <- sprintf("%s.bak.%d", final, Sys.getpid())
  if (file.exists(backup)) unlink(backup)
  if (!file.rename(final, backup)) {
    cli::cli_abort("Cannot make a backup of {.path {final}} before the replacement.")
  }
  if (!file.rename(staged, final)) {
    file.rename(backup, final)
    cli::cli_abort("Cannot install the new Parquet file at {.path {final}}. The function put back the previous file.")
  }
  unlink(backup)
  invisible(TRUE)
}


# One row for each tagged missing cell in a chunk. offset gives the file row
.nfhs5_tagged_cells <- function(cols, offset) {
  idx <- lapply(cols, function(col) which(haven::is_tagged_na(col)))
  data.frame(
    variable = rep(names(cols), lengths(idx)),
    row = offset + unlist(idx, use.names = FALSE) - 1,
    tag = haven::na_tag(c(numeric(), unlist(Map(`[`, cols, idx), use.names = FALSE)))
  )
}

# From measured builds: 3 copies of a chunk, the DuckDB limit, and 0.5GB for R
.build_peak_bytes <- function(chunk_bytes, memory_limit) {
  0.5e9 + 3 * chunk_bytes + .parse_bytes(memory_limit)
}

.check_build_memory <- function(chunk_bytes, memory_limit, max_memory) {
  peak <- .build_peak_bytes(chunk_bytes, memory_limit)
  if (peak > .parse_bytes(max_memory)) {
    cli::cli_abort(c(
      "x" = "The build can use up to {round(peak / 1e9, 1)}GB, more than {.arg max_memory} ({max_memory}).",
      "i" = "Decrease {.arg chunk_bytes} or {.arg memory_limit}, or increase {.arg max_memory}."
    ), call = NULL)
  }
  invisible(peak)
}

.nfhs5_tagged_abort <- function(tbl, cols) {
  cli::cli_abort(c(
    "x" = "{.val {tbl}} has Stata tagged missing values (such as {.code .a}) in {.val {cols}}.",
    "i" = "Use {.code tagged_na = \"keep\"} (the default) to record them. Use {.code \"drop\"} to discard the tags."
  ), call = NULL)
}
