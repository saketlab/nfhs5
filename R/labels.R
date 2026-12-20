# Main-schema views of labels.duckdb. State codes decode to the harmonized names
.register_label_views <- function(con) {
  DBI::dbExecute(con, "CREATE VIEW meta_variable_labels AS SELECT * FROM labels.meta_variable_labels")
  state_vars <- paste0("'", .NFHS5_STATE_VARS, "'", collapse = ", ")
  states <- paste(sprintf("(%d, '%s')", .NFHS5_STATES$code, .sql_str(.NFHS5_STATES$name)), collapse = ", ")
  DBI::dbExecute(con, sprintf(
    "CREATE VIEW meta_value_labels AS
     SELECT table_name, variable, value, label FROM labels.meta_value_labels WHERE variable NOT IN (%1$s)
     UNION ALL
     SELECT t.table_name, t.variable, s.value, s.label
     FROM (SELECT DISTINCT table_name, variable FROM labels.meta_value_labels WHERE variable IN (%1$s)) t
     CROSS JOIN (VALUES %2$s) s(value, label)",
    state_vars, states
  ))
  # A build without tagged missing values does not have these tables
  for (tbl in c("meta_missing", "meta_missing_labels", "meta_build")) {
    if (DBI::dbExistsTable(con, DBI::Id(schema = "labels", table = tbl))) {
      DBI::dbExecute(con, sprintf("CREATE VIEW %1$s AS SELECT * FROM labels.%1$s", tbl))
    }
  }
}


# set by nfhs5_connect(); other connections check directly
.missing_recorded <- function(con, table) {
  DBI::dbExistsTable(con, "meta_build") && nrow(DBI::dbGetQuery(
    con, "SELECT 1 FROM meta_build WHERE table_name = ? AND tagged_na = 'keep'",
    params = list(table)
  )) > 0
}

.labels_available <- function(con) {
  attr(con, "nfhs5_labels") %||% DBI::dbExistsTable(con, "meta_variable_labels")
}

.LABELS_MISSING <- "labels.duckdb is not attached on this connection. Run nfhs5_build() to make it."

.labels_query <- function(con, sql, params = list()) {
  .nfhs5_check_con(con, require_labels = TRUE)
  DBI::dbGetQuery(con, sql, params = params)
}

.var_filter <- function(variables, table = NULL) {
  where <- sprintf("variable IN (%s)", paste(rep("?", length(variables)), collapse = ", "))
  params <- as.list(tolower(variables))
  table <- .check_table_arg(table)
  if (!is.null(table)) {
    where <- paste0(where, " AND table_name = ?")
    params <- c(params, list(table))
  }
  list(where = where, params = params)
}

# One query for more than one variable
.labels_rows <- function(con, from, variables, table = NULL, select = "*") {
  f <- .var_filter(variables, table)
  .labels_query(con, paste("SELECT", select, "FROM", from, "WHERE", f$where), f$params)
}


# labelled codes of a variable, in all tables
.nfhs5_label_codes <- function(con, var) {
  if (!.labels_available(con)) {
    return(numeric())
  }
  codes <- suppressWarnings(as.numeric(.labels_rows(con, "meta_value_labels", var, select = "value")$value))
  unique(codes[!is.na(codes)])
}


#' Look up the label for a variable
#'
#' @param con Connection from [nfhs5_connect()].
#' @param variable Variable name (not case-sensitive), for example `"v024"`.
#' @param table Optional table name. Use it for a variable that is in more than
#'   one table. If `NULL`, the function returns all the matches.
#'
#' @return A tibble with columns `table_name`, `variable`, `variable_label`.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' nfhs5_var_label(con, "v024")
#' nfhs5_var_label(con, "v024", table = "individual")
#' nfhs5_disconnect(con)
nfhs5_var_label <- function(con, variable, table = NULL) {
  tibble::as_tibble(.labels_rows(con, "meta_variable_labels", variable, table, "table_name, variable, variable_label"))
}


#' Look up value labels for a variable
#'
#' @param con Connection from [nfhs5_connect()].
#' @param variable Variable name (not case-sensitive).
#' @param table Optional table name filter.
#' @param as_vector If `TRUE`, returns a named character vector
#'   (`c("1" = "Urban", "2" = "Rural")`). Use it for quick lookups.
#'
#' @return A tibble with columns `value` and `label`, or a named character
#'   vector if `as_vector = TRUE`.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' nfhs5_val_labels(con, "v025", table = "individual") # tibble
#' nfhs5_val_labels(con, "v025", table = "individual", as_vector = TRUE) # named vector
#' nfhs5_disconnect(con)
nfhs5_val_labels <- function(con, variable, table = NULL, as_vector = FALSE) {
  f <- .var_filter(variable, table)
  select_cols <- if (is.null(table)) "table_name, value, label" else "value, label"
  q <- paste("SELECT DISTINCT", select_cols, "FROM meta_value_labels WHERE", f$where, "ORDER BY value")
  res <- .labels_query(con, q, f$params)

  if (is.null(table) && length(unique(res$table_name)) > 1) {
    if (as_vector) {
      cli::cli_abort(c(
        "x" = "{.val {variable}} has value labels in more than one table: {.val {unique(res$table_name)}}.",
        "i" = "Give {.arg table} to select one table before you use {.code as_vector = TRUE}."
      ))
    }
    cli::cli_warn(
      "{.val {variable}} has value labels in more than one table: {.val {unique(res$table_name)}}. Give {.arg table} to select one table."
    )
  }

  if (as_vector) {
    return(stats::setNames(res$label, as.character(res$value)))
  }
  tibble::as_tibble(res)
}


#' Decode a numeric variable to its value labels
#'
#' Adds a character column next to a coded numeric column. Works on in-memory
#' data frames and on lazy `tbl_dbi` objects. If the input is lazy, DuckDB does
#' the decode as a LEFT JOIN (`collect()` is not necessary).
#'
#' @param df A collected data frame **or** a lazy `tbl_dbi` from DuckDB.
#' @param con Connection from [nfhs5_connect()].
#' @param variable Unquoted column name to decode.
#' @param table Table name for the correct value labels.
#' @param suffix Suffix for the new column name. Default `"_label"`.
#' @param overwrite If `FALSE` (default), the function stops with an error when
#'   `df` already contains `<variable><suffix>`.
#'
#' @return `df` with one more column, `<variable>_label`. If `df` was lazy, the
#'   result is also lazy. State columns (`v024`, `hv024`, `mv024`) get the
#'   harmonized names of [nfhs5_state_label()].
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' ind_small <- nfhs5_table(con, "individual") |>
#'   dplyr::select(caseid, v025) |>
#'   head(5) |>
#'   dplyr::collect()
#' nfhs5_decode(ind_small, con, v025, table = "individual")
#'
#' # Lazy: the decode runs inside DuckDB
#' nfhs5_table(con, "individual") |>
#'   dplyr::select(caseid, v025) |>
#'   nfhs5_decode(con, v025, table = "individual") |>
#'   head(5) |>
#'   dplyr::collect()
#' nfhs5_disconnect(con)
nfhs5_decode <- function(df, con, variable, table, suffix = "_label", overwrite = FALSE) {
  var_str <- rlang::as_name(rlang::enquo(variable))
  new_col <- paste0(var_str, suffix)
  table <- .check_table_arg(table, allow_null = FALSE)

  if (!var_str %in% colnames(df)) {
    cli::cli_abort("Column {.val {var_str}} not found in {.arg df}.")
  }
  if (!overwrite && new_col %in% colnames(df)) {
    cli::cli_abort(c(
      "x" = "{.arg df} contains a column with the name {.val {new_col}}.",
      "i" = "Use {.code overwrite = TRUE} to replace it, or use a different {.arg suffix}."
    ))
  }

  if (inherits(df, "tbl_lazy")) {
    return(.decode_lazy(df, con, var_str, table, new_col))
  }

  lbl_vec <- nfhs5_val_labels(con, var_str, table = table, as_vector = TRUE)
  df[[new_col]] <- unname(lbl_vec[as.character(df[[var_str]])])
  df
}


.decode_lazy <- function(lazy_tbl, con, var_str, table, new_col) {
  .nfhs5_check_con(con, require_labels = TRUE)
  labels_tbl <- .nfhs5_tbl(con, "meta_value_labels") |>
    dplyr::filter(.data$variable == var_str, .data$table_name == table) |>
    dplyr::select("value", "label") |>
    dplyr::distinct()

  # unique among all columns, including earlier decode() keys
  join_key <- utils::tail(
    make.unique(c(colnames(lazy_tbl), paste0(".decode_key_", var_str)), sep = "_"),
    1L
  )
  labels_tbl <- dplyr::mutate(labels_tbl, !!join_key := .data$value) |>
    dplyr::select(dplyr::all_of(join_key), !!new_col := "label")

  # meta_value_labels.value is DOUBLE. Data columns can be INTEGER
  quoted_var <- DBI::dbQuoteIdentifier(con, var_str)
  lazy_tbl <- dplyr::mutate(
    lazy_tbl,
    !!join_key := dplyr::sql(paste0("CAST(", quoted_var, " AS DOUBLE)"))
  )

  result <- dplyr::left_join(lazy_tbl, labels_tbl, by = join_key)
  dplyr::select(result, -dplyr::all_of(join_key))
}


.escape_like <- function(x) {
  x <- gsub("\\", "\\\\", x, fixed = TRUE)
  x <- gsub("%", "\\%", x, fixed = TRUE)
  x <- gsub("_", "\\_", x, fixed = TRUE)
  x
}


#' Search variable labels by keyword
#'
#' @param con Connection from [nfhs5_connect()].
#' @param pattern String to find in the variable labels (not case-sensitive).
#' @param table Optional table name filter.
#' @param include_empty Include the DHS recode slots that India did not field
#'   (labels that start with `na - `, which are 100% missing). Default `FALSE`.
#'
#' @return A tibble of the variables that match.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' nfhs5_search_vars(con, "egg")
#' nfhs5_search_vars(con, "education", table = "individual")
#' nfhs5_disconnect(con)
nfhs5_search_vars <- function(con, pattern, table = NULL, include_empty = FALSE) {
  .check_scalar_string(pattern, "pattern")
  table <- .check_table_arg(table)
  like_pat <- paste0("%", .escape_like(pattern), "%")
  where <- "(variable_label ILIKE ? ESCAPE '\\' OR variable ILIKE ? ESCAPE '\\')"
  params <- list(like_pat, like_pat)
  order <- "table_name, variable"

  if (!is.null(table)) {
    where <- paste0("table_name = ? AND ", where)
    params <- c(list(table), params)
    order <- "variable"
  }

  if (!include_empty) where <- paste0(where, " AND ", NA_SLOT_SQL)

  q <- sprintf(
    "SELECT table_name, variable, variable_label
     FROM meta_variable_labels
     WHERE %s ORDER BY %s",
    where, order
  )
  tibble::as_tibble(.labels_query(con, q, params))
}


# unfielded DHS modules exist empty, labelled na -
NA_SLOT_SQL <- "variable_label NOT ILIKE 'na - %'"

.na_slot <- function(label) grepl("^na - ", label, ignore.case = TRUE)

.warn_hidden <- function(n, fn) {
  if (n > 0) {
    cli::cli_alert_info(
      "{n} variable{?s} not shown: DHS recode slot{?s} not fielded in India. \\
       Add {.code include_empty = TRUE} to {.fn {fn}} to show them."
    )
  }
}


#' Values recorded as "applicable but missing"
#'
#' The NFHS-5 Stata files have two types of missing value. A plain `.` is for
#' a question that did not apply to the respondent. The tagged missing `.a` is
#' for a question that applied but has no valid answer. Both are `NA` in the
#' Parquet tables. [nfhs5_build()] records each tagged cell. This function
#' returns the rows where a question applied but its answer is missing.
#'
#' @param con Connection from [nfhs5_connect()].
#' @param table A data table, for example `"individual"` (refer to
#'   [nfhs5_tables()]).
#' @param variables Optional variable names to keep. Default: all.
#' @return A lazy `tbl_dbi` with the ID columns of the table (for example
#'   `caseid`, or `hhid` and `hvidx`), `variable`, `tag` (the Stata tag,
#'   usually `"a"`) and `label` (the Stata label of the tag, frequently `NA`).
#'   Collect it, or join it to the table on the ID columns.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' # Women who use a method, but the source of supply is missing
#' nfhs5_missing(con, "individual", "v326") |> dplyr::count(tag)
#' nfhs5_disconnect(con)
nfhs5_missing <- function(con, table, variables = NULL) {
  table <- .check_table_arg(table, allow_null = FALSE)
  if (!table %in% nfhs5_tables(con)) cli::cli_abort("{.val {table}} is not a data table. Refer to {.fn nfhs5_tables}.")
  if (!.missing_recorded(con, table)) {
    cli::cli_abort(c(
      "x" = "The build did not record tagged missing values for {.val {table}}.",
      "i" = "Build it again with {.code nfhs5_build(..., tagged_na = \"keep\")} (the default)."
    ))
  }
  ids <- paste0("p.", DBI::dbQuoteIdentifier(con, .NFHS5_ID_COLS[[table]]), collapse = ", ")
  sql <- sprintf(
    "SELECT %s, m.variable, m.tag, l.label
     FROM read_parquet(%s, file_row_number = true) p
     JOIN meta_missing m ON m.table_name = %s AND m.row = p.file_row_number
     LEFT JOIN meta_missing_labels l
       ON l.table_name = m.table_name AND l.variable = m.variable AND l.tag = m.tag",
    ids, DBI::dbQuoteString(con, attr(con, "nfhs5_parquet")[[table]]), DBI::dbQuoteString(con, table)
  )
  out <- dplyr::tbl(con, dplyr::sql(sql))
  if (length(variables)) out <- dplyr::filter(out, .data$variable %in% !!tolower(variables))
  out
}
