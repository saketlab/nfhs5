#' nfhs5: Query NFHS-5 microdata via DuckDB and Parquet
#'
#' @description
#' Provides a lightweight interface to NFHS-5 unit-level microdata.
#'
#' **Typical workflow:**
#'
#' ```r
#' # 1. One-time: convert DTA files to Parquet + labels.duckdb
#' nfhs5_build(
#'   dta_root   = "/path/to/NFHS5",   # contains Births/, Individual/, etc.
#'   output_dir = "~/data/nfhs5"
#' )
#'
#' # 2. Every session: connect
#' con <- nfhs5_connect("~/data/nfhs5")
#'
#' # 3. Query lazily with dplyr
#' library(dplyr)
#' nfhs5_table(con, "individual") |>
#'   filter(v025 == 1) |>           # urban
#'   select(caseid, v024, v106, v190) |>
#'   collect()
#'
#' # 4. Look up variable meanings
#' nfhs5_search_vars(con, "wealth")
#' nfhs5_var_label(con, "v190")
#' nfhs5_val_labels(con, "v190", as_vector = TRUE)
#'
#' # 5. Decode coded columns after collect()
#' df |> nfhs5_decode(con, v190, table = "individual")
#'
#' # 6. Disconnect
#' nfhs5_disconnect(con)
#' ```
#'
#' @importFrom rlang .data := %||%
#' @importFrom ggplot2 %+replace%
#' @importFrom dbplyr sql
#' @keywords internal
"_PACKAGE"

# Column names used in NSE contexts (dplyr::select, dplyr::rename, etc.)
utils::globalVariables(c(
  "state_join", "table_name", "variable", "variable_label", "topic",
  "populated"
))
