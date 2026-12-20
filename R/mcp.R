# MCP tools return aggregates only


# PSU and stratum codes are near-unique; suppression cannot hide them
.NFHS5_MCP_BLOCKED_VARS <- unique(c(
  unlist(.NFHS5_ID_COLS, use.names = FALSE),
  unlist(lapply(.NFHS5_DESIGN, `[`, c("weight", "psu", "strata", "sweight")), use.names = FALSE),
  "d005", "sd005", "sdweight", "hv028", "shmweight", "san005", "sas005", "nsan005", "v021", "mv021", "whhid"
))


.nfhs5_mcp_min_cell_n <- function() {
  getOption("nfhs5.mcp.min_cell_n", 25L)
}


# only low-cardinality decode_vars are safe groups; a z-score group can hold one respondent
.nfhs5_mcp_domain_vars <- function(domain, field) {
  setdiff(NFHS5_DOMAINS[[domain]][[field]], .NFHS5_MCP_BLOCKED_VARS)
}


# Split the codes in R, because dbplyr translates strsplit() to SQL
.nfhs5_mcp_parse_codes <- function(value) {
  as.numeric(strsplit(value, ",", fixed = TRUE)[[1]])
}


.nfhs5_mcp_check_var <- function(domain, var, group = FALSE) {
  .check_scalar_string(var, "var")
  allowed <- .nfhs5_mcp_domain_vars(domain, if (group) "decode_vars" else "vars")
  if (!var %in% allowed) {
    cli::cli_abort(c(
      "x" = "{.val {var}} is not a permitted {if (group) 'group_var' else 'variable'} for domain {.val {domain}}.",
      "i" = "Use {.code nfhs5_mcp_list_variables({.val {domain}})} to see the available variables."
    ))
  }
}


.nfhs5_mcp_design <- function(domain) .nfhs5_domain_design(NFHS5_DOMAINS[[domain]])


# the state column for a district group, so suppression works in each state
.nfhs5_mcp_parent <- function(group_var, domain) {
  if (is.null(group_var)) {
    return(NULL)
  }
  d <- .nfhs5_mcp_design(domain)
  if (!is.na(d[["dist"]]) && identical(group_var, d[["dist"]])) d[["state"]]
}


# domain rows after checks, state filter and groups; a district group also groups by state
.nfhs5_mcp_query <- function(con, domain, vars, group_var = NULL, state_code = NULL, weighted = FALSE) {
  .check_domain(domain, hint = "Use {.fn nfhs5_mcp_list_domains} first.")
  for (v in vars) .nfhs5_mcp_check_var(domain, v)
  if (!is.null(group_var)) .nfhs5_mcp_check_var(domain, group_var, group = TRUE)

  d <- .nfhs5_mcp_design(domain)
  lazy <- nfhs5_domain(con, domain, decode = FALSE)
  wt_col <- if (weighted) d[["weight"]]
  for (v in c(vars, wt_col)) lazy <- dplyr::filter(lazy, !is.na(.data[[v]]))
  # the cutoff comes only from the labels: a cutoff for each state lets a subtraction recover a cell
  for (v in setdiff(vars, NFHS5_DOMAINS[[domain]]$decode_vars)) {
    special <- Filter(function(x) x >= 90, .nfhs5_label_codes(con, v))
    if (length(special)) lazy <- dplyr::filter(lazy, .data[[v]] < !!min(special))
  }
  # clients send NULL, NA or empty for no state filter
  if (length(state_code) == 1 && !is.na(state_code) && nzchar(state_code)) {
    lazy <- dplyr::filter(lazy, .data[[d[["state"]]]] == !!as.numeric(state_code))
  }
  if (!is.null(group_var)) {
    lazy <- dplyr::group_by(lazy, dplyr::across(dplyr::all_of(c(.nfhs5_mcp_parent(group_var, domain), group_var))))
  }
  attr(lazy, "nfhs5_wt") <- wt_col
  lazy
}


# n counts rows, n_people respondents; they differ on one-to-many views
.nfhs5_mcp_summarise <- function(lazy, domain, ...) {
  spec <- NFHS5_DOMAINS[[domain]]
  id_col <- .NFHS5_ID_COLS[[spec$design]]
  one_to_one <- spec$view %in% names(.NFHS5_DESIGN)
  people <- if (one_to_one) quote(dplyr::n()) else rlang::expr(dplyr::n_distinct(.data[[!!id_col]]))
  dplyr::summarise(lazy, n = dplyr::n(), n_people = !!people, ..., .groups = "drop")
}


# every aggregate passes here, so suppression always applies
# hide a second cell, or the total gives back the first
# with a parent column, do this in each parent: the state total gives back a lone hidden district
.nfhs5_mcp_finish <- function(agg, stat_cols, group_var = NULL, extra_small = NULL, domain = NULL) {
  df <- dplyr::collect(agg)
  min_n <- .nfhs5_mcp_min_cell_n()
  primary <- df$n < min_n | df$n_people < min_n
  if (!is.null(extra_small)) primary <- primary | extra_small(df)
  small <- primary

  suppress_lone <- function(idx) {
    if (sum(small[idx]) == 1L && length(idx) > 1L) {
      survivors <- idx[!small[idx]]
      small[survivors[which.min(df$n[survivors])]] <<- TRUE
    }
  }

  parent_col <- .nfhs5_mcp_parent(group_var, domain)
  if (!is.null(parent_col)) {
    for (val in unique(df[[parent_col]])) suppress_lone(which(df[[parent_col]] == val))
  } else {
    suppress_lone(seq_len(nrow(df)))
  }

  secondary <- small & !primary
  cell_state <- ifelse(primary, "primary_suppressed", ifelse(secondary, "secondary_suppressed", "released"))

  df$n_people <- NULL
  df$note <- ""
  if (any(small)) {
    df[small, stat_cols] <- NA
    df$note[small] <- sprintf(
      "suppressed: less than %d respondents, or a subtraction from other rows can recover the value",
      min_n
    )
    df$n[small] <- NA_integer_
  }
  attr(df, "mcp_suppression") <- list(
    min_cell_n = as.integer(min_n),
    n_total = nrow(df),
    n_released = sum(cell_state == "released"),
    n_primary_suppressed = sum(primary),
    n_secondary_suppressed = sum(secondary),
    cell_state = cell_state
  )
  df
}


#' List the research domains of the MCP server
#'
#' @return Data frame with `domain` and the `variables` permitted in it
#'   (not identifiers or survey design columns).
#' @export
#'
#' @examples
#' nfhs5_mcp_list_domains()
nfhs5_mcp_list_domains <- function() {
  domains <- nfhs5_domains()
  data.frame(
    domain = domains,
    variables = vapply(
      domains, function(d) paste(.nfhs5_mcp_domain_vars(d, "vars"), collapse = ", "),
      character(1)
    ),
    row.names = NULL
  )
}


#' List the variables available in one MCP domain
#'
#' @param domain One of [nfhs5_mcp_list_domains()]`$domain`.
#' @param con Connection from [nfhs5_connect()], for the variable labels.
#'   If `NULL`, the result has no labels.
#' @return Data frame with `variable`, `label`, and `groupable` (`TRUE` if
#'   you can use the variable as a `group_var`).
#' @export
#'
#' @examples
#' nfhs5_mcp_list_variables("anemia")
nfhs5_mcp_list_variables <- function(domain, con = NULL) {
  .check_domain(domain, hint = "Use {.fn nfhs5_mcp_list_domains} first.")
  vars <- .nfhs5_mcp_domain_vars(domain, "vars")
  groupable <- vars %in% .nfhs5_mcp_domain_vars(domain, "decode_vars")

  label <- rep(NA_character_, length(vars))
  if (!is.null(con)) {
    table <- NFHS5_DOMAINS[[domain]]$decode_table
    found <- .labels_rows(con, "meta_variable_labels", vars, table, "variable, variable_label")
    label <- found$variable_label[match(vars, found$variable)]
  }

  data.frame(variable = vars, label = label, groupable = groupable, row.names = NULL)
}


#' List the state codes for the MCP `state_code` argument
#'
#' @return Data frame with `state_code` (the `v024` value for other
#'   `nfhs5_mcp_*` functions) and `state_name`.
#' @export
#'
#' @examples
#' nfhs5_mcp_list_states()
nfhs5_mcp_list_states <- function() {
  data.frame(state_code = .NFHS5_STATES$code, state_name = .NFHS5_STATES$name)
}


#' Weighted summary statistics for one variable, calculated only in DuckDB
#'
#' This function never collects respondent-level rows. `dplyr::summarise()`
#' calculates `mean`/`n` in DuckDB. Only the aggregated result (one row in
#' total, or one row for each `group_var` level) comes into R. `n` counts
#' distinct respondents (`n_distinct(caseid)`), not rows. Some domains use a
#' one-to-many view (`nutrition`, `births`: more than one child or birth for
#' each mother). In these domains, a count of rows can let a small cell pass.
#'
#' For a variable that is not `groupable`, the function leaves out the DHS
#' special codes (for example 9998, "flagged cases"): labelled values of 90
#' or more. The same rule applies to [nfhs5_mcp_proportion()] and
#' [nfhs5_mcp_correlation()].
#'
#' The function suppresses cells with less than
#' [`getOption("nfhs5.mcp.min_cell_n")`][options] respondents (default 25).
#' A call without `group_var` gives the population total. A subtraction of
#' the shown groups from this total can recover a lone hidden cell. Thus, if
#' only one group is suppressed, the function also suppresses the next
#' smallest group. With `group_var = "sdist"` (district), this rule applies in
#' each state, because a call with `state_code` gives the state total.
#'
#' The weighted mean is only a point estimate (`sum(w * x) / sum(w)`).
#' Design-based standard errors must have respondent-level rows, thus this
#' function does not give them. Use [nfhs5_svydesign()] for standard errors.
#'
#' @param con Connection from [nfhs5_connect()].
#' @param domain One of [nfhs5_mcp_list_domains()]`$domain`.
#' @param outcome_var Numeric variable to summarize. It must be in the
#'   output of [nfhs5_mcp_list_variables()].
#' @param group_var Optional categorical variable to group by (must have
#'   `groupable = TRUE` in [nfhs5_mcp_list_variables()]).
#' @param state_code Optional `v024` code (refer to [nfhs5_mcp_list_states()])
#'   for one state only.
#'
#' @return Data frame: `group_var` column (if given), `n`, `mean_unweighted`,
#'   `mean_weighted`, `note`.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' nfhs5_mcp_summary_stats(con, "education", "v133", group_var = "v024")
#' nfhs5_disconnect(con)
nfhs5_mcp_summary_stats <- function(con, domain, outcome_var, group_var = NULL, state_code = NULL) {
  lazy <- .nfhs5_mcp_query(con, domain, outcome_var, group_var, state_code, weighted = TRUE)
  wt <- attr(lazy, "nfhs5_wt")
  agg <- .nfhs5_mcp_summarise(
    lazy, domain,
    mean_unweighted = mean(.data[[outcome_var]], na.rm = TRUE),
    mean_weighted = sum(.data[[outcome_var]] * .data[[wt]], na.rm = TRUE) / sum(.data[[wt]], na.rm = TRUE)
  )
  # n counts respondents so one-to-many views cannot inflate it
  agg <- dplyr::mutate(agg, n = .data$n_people)
  .nfhs5_mcp_finish(agg, c("mean_unweighted", "mean_weighted"), group_var, domain = domain)
}


#' Weighted proportion for a condition, calculated only in DuckDB
#'
#' The categorical/threshold equivalent of [nfhs5_mcp_summary_stats()]. It
#' gives the share of respondents for whom `var <op> value` is true (for
#' example anemia level `v457` `"in"` `"1,2,3"` for "any anemia", or a z-score
#' `"lt"` a cutoff for stunting). The guarantees are the same: the
#' aggregation occurs in DuckDB, the function collects only the proportion,
#' and it suppresses small cells.
#'
#' If only one respondent has a value, a large `n` does not give protection.
#' Thus, the rows that match and the rows that do not match must each be at
#' the threshold or more. The number of distinct respondents must also be at
#' the threshold or more. Here, `n` is a row count, because the condition
#' applies to each row. Groups also get the protection for a lone suppressed
#' cell, with the rule in each state for `group_var = "sdist"` (refer to
#' [nfhs5_mcp_summary_stats()]).
#'
#' @inheritParams nfhs5_mcp_summary_stats
#' @param var Variable for the condition. It must be in the output of
#'   [nfhs5_mcp_list_variables()]. For `op = "eq"`, `var` must also be a
#'   coded/categorical variable (`groupable = TRUE`). An exact equality on an
#'   almost continuous score (a wealth factor, a z-score, ...) can identify a
#'   single respondent, and cell suppression does not prevent this. For these
#'   scores, use a threshold (`"lt"`/`"gte"`/...).
#' @param op One of `"eq"`, `"lt"`, `"lte"`, `"gt"`, `"gte"`, `"in"`.
#' @param value For `"in"`, a comma-separated list of codes (for example
#'   `"1,2,3"`). For other operators, a single numeric value, rounded to 2 significant digits. Percentages are rounded to 1 decimal. Thus, two near thresholds cannot isolate a small group.
#'
#' @return Data frame: `group_var` column (if given), `n`, `pct_unweighted`,
#'   `pct_weighted`, `note`.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' nfhs5_mcp_proportion(con, "anemia", "v457", op = "in", value = "1,2,3")
#' nfhs5_disconnect(con)
nfhs5_mcp_proportion <- function(con, domain, var, op = c("eq", "lt", "lte", "gt", "gte", "in"),
                                 value, group_var = NULL, state_code = NULL) {
  op <- match.arg(op)
  lazy <- .nfhs5_mcp_query(con, domain, var, group_var, state_code, weighted = TRUE)
  wt <- attr(lazy, "nfhs5_wt")
  if (op == "eq" && !var %in% .nfhs5_mcp_domain_vars(domain, "decode_vars")) {
    cli::cli_abort(c(
      "x" = "{.code op = \"eq\"} is not permitted on {.val {var}}: it is not a coded/categorical variable.",
      "i" = "An exact equality on an almost continuous score can identify a single respondent.",
      "i" = "Use a threshold ({.val lt}/{.val lte}/{.val gt}/{.val gte}), or use {.fn nfhs5_mcp_summary_stats} for its mean."
    ))
  }
  .check_scalar_string(as.character(value), "value")

  lazy <- dplyr::mutate(lazy, .value = .data[[var]])
  if (op == "in") {
    lazy <- dplyr::mutate(lazy, .match = .data$.value %in% !!.nfhs5_mcp_parse_codes(value))
  } else {
    # inject as a symbol; dbplyr translates functions by name
    op_symbol <- c(eq = "==", lt = "<", lte = "<=", gt = ">", gte = ">=")[[op]]
    # ponytail: coarse threshold and rounded pct limit differencing; use fixed bins if that is not enough
    expr <- rlang::call2(op_symbol, quote(.value), signif(as.numeric(value), 2))
    lazy <- dplyr::mutate(lazy, .match = !!expr)
  }
  # DuckDB does not multiply a BOOLEAN by the weight directly
  lazy <- dplyr::mutate(lazy, .match = as.numeric(.data$.match))

  agg <- .nfhs5_mcp_summarise(
    lazy, domain,
    n_match = sum(.data$.match, na.rm = TRUE),
    pct_unweighted = mean(.data$.match, na.rm = TRUE) * 100,
    pct_weighted = sum(.data$.match * .data[[wt]], na.rm = TRUE) / sum(.data[[wt]], na.rm = TRUE) * 100
  )
  rare_side <- function(df) pmin(df$n_match, df$n - df$n_match) < .nfhs5_mcp_min_cell_n()
  result <- .nfhs5_mcp_finish(agg, c("pct_unweighted", "pct_weighted"), group_var, rare_side, domain = domain)
  result$n_match <- NULL # only for suppression
  result$pct_unweighted <- round(result$pct_unweighted, 1)
  result$pct_weighted <- round(result$pct_weighted, 1)
  result
}


#' Correlation between two numeric variables, calculated only in DuckDB
#'
#' Uses the `CORR()` aggregate of DuckDB. `dplyr::summarise(r = cor(x, y))`
#' translates directly to it, thus the function collects only `n` and `r`,
#' never the pairs of values. The correlation is unweighted. A
#' survey-weighted correlation must have the pairs in R, and the server never
#' collects them.
#'
#' @inheritParams nfhs5_mcp_summary_stats
#' @param var_x,var_y Numeric variables for the correlation. They must be in
#'   the output of [nfhs5_mcp_list_variables()].
#'
#' @return Data frame: `n`, `r`, `note`.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' nfhs5_mcp_correlation(con, "nutrition", "v445", "hw70")
#' nfhs5_disconnect(con)
nfhs5_mcp_correlation <- function(con, domain, var_x, var_y, state_code = NULL) {
  lazy <- .nfhs5_mcp_query(con, domain, c(var_x, var_y), state_code = state_code)
  agg <- .nfhs5_mcp_summarise(lazy, domain, r = stats::cor(.data[[var_x]], .data[[var_y]]))
  .nfhs5_mcp_finish(agg, "r", domain = domain)
}


#' Start the NFHS-5 MCP summary-statistics server
#'
#' The server exposes only read-only, aggregate-only MCP tools: `get_state`
#' (server readiness and suppression configuration via [nfhs5_state()]),
#' [nfhs5_mcp_list_domains()], [nfhs5_mcp_list_variables()],
#' [nfhs5_mcp_list_states()], [nfhs5_mcp_summary_stats()],
#' [nfhs5_mcp_proportion()], and [nfhs5_mcp_correlation()]. All of them are
#' aggregate-only, with cell-size suppression (refer to
#' `?nfhs5_mcp_summary_stats`). `session_tools` is always off, thus the server
#' never gives the built-in `mcptools` tools that run arbitrary R code in a
#' live session.
#'
#' `type = "stdio"` (the default) is for a client that starts this process.
#' Add this to `claude_desktop_config.json` / `claude mcp add`:
#' ```json
#' {
#'   "mcpServers": {
#'     "nfhs5-stats": {
#'       "command": "Rscript",
#'       "args": ["-e", "nfhs5::nfhs5_mcp_server()"],
#'       "env": { "NFHS5_MCP_DATA_DIR": "/path/to/nfhs5/data" }
#'     }
#'   }
#' }
#' ```
#'
#' `type = "http"` is for a hosted server that runs continuously behind a
#' reverse proxy (refer to `deploy/mcp/` for a systemd unit and nginx
#' config). In that setup, `host` must stay `"127.0.0.1"`, and nginx accepts
#' the public connections.
#'
#' @param data_dir Directory from [nfhs5_build()]. The default is the
#'   `NFHS5_MCP_DATA_DIR` environment variable, then `options(nfhs5.data_dir)`.
#' @param min_cell_n Minimum number of respondents for each cell. The
#'   function suppresses smaller cells. Default `25`.
#' @param type `"stdio"` (default) or `"http"`.
#' @param host,port Bind address and port for `type = "http"`. Not used for
#'   `"stdio"`.
#' @return Does not return. The server blocks the R process.
#' @export
#'
#' @examples
#' \dontrun{
#' # This blocks the R session. Usually an MCP client starts the server.
#' nfhs5_mcp_server(data_dir = "~/data/nfhs5")
#' }
nfhs5_mcp_server <- function(data_dir = Sys.getenv("NFHS5_MCP_DATA_DIR", unset = NA),
                             min_cell_n = .nfhs5_mcp_min_cell_n(),
                             type = c("stdio", "http"),
                             host = "127.0.0.1",
                             port = as.integer(Sys.getenv("MCPTOOLS_PORT", "8090"))) {
  type <- match.arg(type)
  rlang::check_installed(c("mcptools", "ellmer"), reason = "to run the MCP server")
  if (is.na(data_dir)) data_dir <- getOption("nfhs5.data_dir")
  if (is.null(data_dir) || is.na(data_dir)) {
    cli::cli_abort(c(
      "x" = "No data directory.",
      "i" = "Set {.envvar NFHS5_MCP_DATA_DIR} or give {.arg data_dir}."
    ))
  }
  min_cell_n <- .check_count(min_cell_n, "min_cell_n")

  # tools.R reads both
  .local_envvar("NFHS5_MCP_DATA_DIR", data_dir)
  rlang::local_options(nfhs5.mcp.min_cell_n = min_cell_n)

  mcptools::mcp_server(
    tools = system.file("mcp", "tools.R", package = "nfhs5"),
    type = type,
    host = host,
    port = port,
    session_tools = FALSE # no tools that run arbitrary R code
  )
}
