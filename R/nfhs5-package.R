#' nfhs5: Query NFHS-5 microdata with DuckDB and Parquet
#'
#' @description
#' Gives a light interface to NFHS-5 unit-level microdata.
#'
#' **Usual workflow:**
#'
#' ```r
#' # 1. One time only: convert the DTA files to Parquet and labels.duckdb
#' nfhs5_build(
#'   dta_root   = "/path/to/NFHS5",   # folder with the DTA files (any layout)
#'   output_dir = "~/data/nfhs5"
#' )
#'
#' # 2. In each session: connect
#' con <- nfhs5_connect("~/data/nfhs5")
#'
#' # 3. Do a lazy query with dplyr
#' library(dplyr)
#' nfhs5_table(con, "individual") |>
#'   filter(v025 == 1) |>           # urban
#'   select(caseid, v024, v106, v190) |>
#'   collect()
#'
#' # 4. Find the meaning of variables
#' nfhs5_search_vars(con, "wealth")
#' nfhs5_var_label(con, "v190")
#' nfhs5_val_labels(con, "v190", as_vector = TRUE)
#'
#' # 5. Decode the coded columns after collect()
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

# Column names for NSE contexts (dplyr::select, dplyr::rename, and more)
utils::globalVariables(c(
  "table_name", "variable", "variable_label", "topic",
  "populated", "v024_label", "pct", "n", "value"
))
