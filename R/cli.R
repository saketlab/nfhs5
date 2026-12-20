#' Path to the nfhs5 command-line script
#'
#' The script is part of the package. [nfhs5_install_cli()] puts it on your `PATH`.
#'
#' @return The path of the script.
#' @seealso [nfhs5_install_cli()]
#' @examples
#' nfhs5_cli_path()
#' @export
nfhs5_cli_path <- function() {
  system.file("bin", "nfhs5", package = "nfhs5")
}


#' Install the nfhs5 command-line tool
#'
#' Writes a small launcher, `nfhs5` (`nfhs5.cmd` on Windows), into `dir`.
#' The launcher runs the command-line tool of the package with `Rscript`.
#' After this step, you can type `nfhs5` in a terminal, if `dir` is on
#' your `PATH`.
#'
#' Installation of an R package does not put a command on the `PATH`.
#' Thus, you must do this step one time. If you install the package in a
#' different R library, do this step again.
#'
#' The tool has commands for discovery (`indicators`, `explain`, `questions`,
#' `domains`, `vars`, `labels`), quick DuckDB analysis (`estimate`,
#' `fertility`, `mortality`, `summary`), data management (`download`, `build`,
#' `setup`, `status`, `state`, `questionnaires`, `factsheet`), and shell
#' completion (`completion`). For the full list, type `nfhs5 help`.
#'
#' @param dir Directory for the launcher, for example `"~/.local/bin"`. The
#'   function makes the directory if it does not exist. If `NULL`, an
#'   interactive session asks before it writes to `"~/.local/bin"` (on Windows,
#'   to `nfhs5/bin` in `LOCALAPPDATA`). A script must give `dir`.
#' @param overwrite If `TRUE`, the function replaces a launcher that is
#'   already in `dir`.
#' @return The path of the launcher, invisibly.
#' @seealso [nfhs5_cli_path()], [nfhs5_download()], [nfhs5_build()]
#' @examples
#' \donttest{
#' nfhs5_install_cli(tempdir())
#' }
#' @export
nfhs5_install_cli <- function(dir = NULL, overwrite = FALSE) {
  .nfhs5_cli_write_launcher(dir, overwrite)
}


# options without a value
.NFHS5_CLI_FLAGS <- c(
  "fuzzy", "regex", "include-empty", "tfr-only", "weighted", "prop", "overwrite", "append", "no-bar"
)

.nfhs5_cli_default_dir <- function() "~/data/nfhs5"

# allowed values, for the checks and the shell completion
.nfhs5_cli_choices <- function() {
  list(
    format = .NFHS5_CLI_FORMATS,
    level = c("state", "district"),
    residence = c("total", "urban", "rural", "all")
  )
}

.nfhs5_cli_login_opts <- function() setdiff(names(formals(nfhs5_download)), c("dest", "tables"))

# the parser and the shell completion read this table
.nfhs5_cli_commands <- function() {
  out <- c("format", "out", "table", "append")
  data <- c("data-dir", "threads")
  rows <- c("state", "top", "sort")
  login <- .nfhs5_cli_login_opts()
  # args: the largest number of arguments
  cmd <- function(desc, ..., args = 0) list(desc = desc, opts = c(...), args = args)
  list(
    indicators     = cmd("Search official fact sheet indicators", "topic", "fuzzy", "threshold", "limit", out, args = Inf),
    explain        = cmd("Explain an indicator definition", data, args = 1),
    questions      = cmd("Search NFHS-5 questionnaires", "form", "regex", "limit", out, args = Inf),
    domains        = cmd("List or inspect research domains", out, args = 1),
    vars           = cmd("Search recode variables", "fuzzy", "threshold", "include-empty", "limit", data, out, args = Inf),
    labels         = cmd("Show variable value labels", data, out, args = 1),
    estimate       = cmd("Compute weighted fact sheet estimates", "topic", "level", "residence", "no-bar", rows, data, out, args = Inf),
    fertility      = cmd("Compute TFR and ASFR", "by", "months", "tfr-only", rows, data, out),
    mortality      = cmd("Compute child mortality rates", "by", "months", "measure", rows, data, out),
    summary        = cmd("Quick domain summary stats", "by", "state", "weighted", "prop", data, out, args = 2),
    download       = cmd("Download DHS Stata files", "tables", login, args = 1),
    build          = cmd("Convert DTA to Parquet + labels", "tables", args = 2),
    setup          = cmd("Download and build", "tables", login, args = 2),
    status         = cmd("Show built tables and rows", "data-dir", out, args = 1),
    state          = cmd("Inspect workspace lifecycle state", "data-dir", "dta-dir"),
    sitrep         = cmd("Same as state", "data-dir", "dta-dir"),
    questionnaires = cmd("Download public questionnaire PDFs", "forms", "overwrite", args = 1),
    factsheet      = cmd("Download official Fact Sheet PDF", "overwrite", args = 1),
    completion     = cmd("Print shell tab completion", args = 1)
  )
}


.nfhs5_cli_usage <- function() {
  ver <- .nfhs5_cli_version()
  docs_link <- cli::style_hyperlink("nfhs5.saketlab.org", "https://nfhs5.saketlab.org")
  dhs_link <- cli::style_hyperlink("dhsprogram.com", "https://dhsprogram.com")

  cmd_row <- function(cmd, desc) {
    paste0("  ", cli::col_cyan(formatC(cmd, width = 42L, flag = "-")), " ", desc)
  }

  paste(
    c(
      .nfhs5_ui_banner(
        paste0("nfhs5 ", ver, "  ", .nfhs5_ui_sym("bullet"), "  NFHS-5 Microdata & Analysis CLI"),
        paste0("DuckDB/Parquet analysis  ", .nfhs5_ui_sym("bullet"), "  Docs: ", docs_link, "  ", .nfhs5_ui_sym("bullet"), "  Data: ", dhs_link)
      ),
      "",
      paste0(cli::style_bold("Usage: "), "nfhs5 ", cli::col_cyan("<command>"), " [arguments] ", cli::col_silver("[options]")),
      "",
      .nfhs5_ui_rule("Search & Discovery", "no DHS login needed"),
      cmd_row("indicators [query] [--topic T] [--fuzzy]", "List or search the NFHS-5 fact sheet indicators"),
      cmd_row("explain <indicator> [--data-dir DIR]", "Explain indicator definition, rules, and live counts"),
      cmd_row("questions [query] [--form F] [--regex]", "Search verbatim NFHS-5 questionnaire items"),
      cmd_row("domains [domain]", "List curated research domains or inspect one domain"),
      cmd_row("vars <query> [--table T] [--fuzzy]", "Search recode variable names and labels in labels.duckdb"),
      cmd_row("labels <variable> [--table T]", "Show variable label and coded response values"),
      "",
      .nfhs5_ui_rule("Quick Analysis", "DuckDB on local Parquet"),
      cmd_row("estimate <ind> [--level state|district]", "Compute weighted NFHS-5 fact sheet estimates (--state, --top, --sort)"),
      cmd_row("fertility [--by national|state|residence]", "Compute TFR and age-specific fertility rates (--tfr-only)"),
      cmd_row("mortality [--by national|state|residence]", "Compute NNMR, PNNMR, IMR, CMR, and U5MR (--measure IMR)"),
      cmd_row("summary <domain> <var> [--by G]", "Weighted/unweighted summary stats or proportions (--weighted, --prop)"),
      "",
      .nfhs5_ui_rule("Data Setup & Management"),
      cmd_row("download [dta_dir] [--tables=a,b|all]", "Download NFHS-5 Stata files with DHS credentials"),
      cmd_row("build <dta_dir> [out_dir] [--tables=...]", "Convert Stata DTA files to Parquet + labels.duckdb"),
      cmd_row("setup [dta_dir] [out_dir] [--tables=...]", "Download Stata files, then build Parquet + labels"),
      cmd_row("status [data_dir]", "Show built Parquet tables, row counts, columns, and MB"),
      cmd_row("state [--data-dir DIR] [--dta-dir DIR]", "Inspect credentials, raw DTA, and built workspace state"),
      cmd_row("questionnaires [dest_dir] [--forms=...]", "Download official NFHS-5 questionnaire PDFs (public)"),
      cmd_row("factsheet [dest_dir]", "Download official NFHS-5 India National Fact Sheet PDF (public)"),
      "",
      .nfhs5_ui_rule("Output & Shell Options"),
      cmd_row("--data-dir DIR", "Built Parquet directory (or set NFHS5_DATA_DIR / ~/data/nfhs5)"),
      cmd_row(paste0("--format ", paste(.NFHS5_CLI_FORMATS, collapse = "|")), "Output format (auto-inferred from --out extension)"),
      cmd_row("--out FILE [--table NAME] [--append]", "Export query results to CSV, TSV, JSON, Parquet, or DuckDB"),
      cmd_row("completion <bash|zsh> | --no-color", "Shell tab completion or plain output (--version for version)"),
      "",
      cli::col_silver(paste0(
        "DHS login: --email/--password/--project, DHS_EMAIL/DHS_PASSWORD env vars, or ",
        .nfhs5_ui_shorten_home(.nfhs5_dhsrc_path())
      ))
    ),
    collapse = "\n"
  )
}


# the canonical name for a state code or an old name; other text stays for a partial match
.nfhs5_cli_state <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  hit <- if (grepl("^[0-9]+$", x)) {
    nfhs5_state_label(as.numeric(x))
  } else {
    unname(.NFHS5_STATE_ALIASES[.nfhs5_state_key(x)])
  }
  if (is.na(hit)) x else hit
}


# only district names need labels.duckdb
.nfhs5_cli_decode_geo <- function(df, con) {
  if ("v024" %in% names(df)) {
    df$state <- ifelse(is.na(df$v024), "India", nfhs5_state_label(df$v024))
  }
  if ("sdist" %in% names(df)) {
    df$district <- if (.labels_available(con)) {
      nfhs5_decode(df, con, !!rlang::sym("sdist"), table = "individual")$sdist_label
    } else {
      as.character(df$sdist)
    }
  }
  if ("v025" %in% names(df) && !("residence" %in% names(df))) {
    df$residence <- ifelse(df$v025 == 1, "urban", ifelse(df$v025 == 2, "rural", as.character(df$v025)))
  }
  df
}


# DHS special codes start at the lowest label >= 90; without labels, at 96, 996, 9996
.nfhs5_cli_special_from <- function(codes, max_value) {
  codes <- codes[codes >= 90]
  if (length(codes)) {
    return(min(codes))
  }
  if (is.na(max_value) || max_value < 96) {
    return(NULL)
  }
  from <- 10^nchar(format(floor(max_value), scientific = FALSE)) - 4
  if (max_value >= from) from
}


.nfhs5_cli_run_summary <- function(con, domain, var, by = NULL, state_filter = NULL,
                                   weighted = FALSE, prop = FALSE) {
  .check_domain(domain)
  spec <- NFHS5_DOMAINS[[domain]]
  d <- .nfhs5_domain_design(spec)
  lazy <- nfhs5_domain(con, domain, decode = FALSE)
  avail <- colnames(lazy)
  if (is.null(d) && (isTRUE(weighted) || !is.null(state_filter))) {
    cli::cli_abort("Domain {.val {domain}} has no survey weight or state. Do not use {.code --weighted} or {.code --state}.")
  }
  if (!var %in% avail) {
    shown <- setdiff(avail, .nfhs5_domain_design_cols(spec))
    cli::cli_abort(c(
      "x" = "Variable {.val {var}} is not in domain {.val {domain}}.",
      "i" = "Available variables: {.val {shown}}"
    ))
  }
  if (!is.null(by) && !by %in% avail) {
    cli::cli_abort("Group variable {.val {by}} is not in domain {.val {domain}}.")
  }

  if (!is.null(state_filter) && nzchar(state_filter)) {
    st_col <- d[["state"]]
    st_codes <- .NFHS5_STATES$code[.nfhs5_cli_match_state(state_filter, .NFHS5_STATES$name)]
    if (length(st_codes) == 0L) cli::cli_abort("No state matches {.val {state_filter}}.")
    lazy <- dplyr::filter(lazy, .data[[st_col]] %in% !!st_codes)
  }

  wt_col <- if (!is.null(d)) d[["weight"]]
  lazy <- dplyr::filter(lazy, !is.na(.data[[var]]))
  if (isTRUE(weighted)) {
    lazy <- dplyr::filter(lazy, !is.na(.data[[wt_col]]))
  }
  if (!is.null(by)) {
    lazy <- dplyr::filter(lazy, !is.na(.data[[by]]))
  }

  wt <- if (isTRUE(weighted)) rlang::sym(wt_col) else 1
  # the queries below read this up to three times, thus do the join one time
  if (spec$view %in% NFHS5_VIEW_NAMES) {
    lazy <- dplyr::compute(dplyr::select(lazy, dplyr::all_of(unique(c(by, var, if (isTRUE(weighted)) wt_col)))))
  }

  # categorical if every value has a label
  codes <- .nfhs5_label_codes(con, var)
  all_labelled <- function() {
    seen <- dplyr::collect(utils::head(dplyr::distinct(lazy, .x = .data[[var]]), length(codes) + 1L))$.x
    length(seen) > 0L && all(suppressWarnings(as.numeric(seen)) %in% codes)
  }
  is_cat <- isTRUE(prop) || (var %in% spec$decode_vars) || (length(codes) > 0L && all_labelled())
  if (is_cat) {
    agg <- lazy |>
      dplyr::mutate(.w = !!wt) |>
      dplyr::summarise(
        n = dplyr::n(), wt = sum(.data$.w, na.rm = TRUE),
        .by = dplyr::all_of(unique(c(by, var)))
      ) |>
      dplyr::collect() |>
      dplyr::mutate(pct = round(100 * .data$wt / sum(.data$wt), 2), .by = dplyr::all_of(by %||% character()))
    agg$wt <- NULL
    if (.labels_available(con)) {
      if (!is.null(by)) {
        agg <- nfhs5_decode(agg, con, !!rlang::sym(by), table = spec$decode_table)
      }
      agg <- nfhs5_decode(agg, con, !!rlang::sym(var), table = spec$decode_table)
    }
    agg <- agg[order(if (!is.null(by)) agg[[by]] else rep(1L, nrow(agg)), -agg$pct), , drop = FALSE]
    return(tibble::as_tibble(agg))
  }

  top <- dplyr::collect(dplyr::summarise(lazy, m = max(as.numeric(.data[[var]]), na.rm = TRUE)))$m
  special <- .nfhs5_cli_special_from(codes, top)
  if (!is.null(special)) {
    lazy <- dplyr::filter(lazy, as.numeric(.data[[var]]) < !!special)
    cli::cli_inform(c("i" = "Not in the summary: the DHS special codes of {.val {var}}, {special} and above."))
  }

  stats <- if (isTRUE(weighted)) {
    rlang::exprs(
      mean = sum(.data$.x * .data$.w, na.rm = TRUE) / sum(.data$.w, na.rm = TRUE),
      sd = sqrt(pmax(
        0,
        sum(.data$.w * (.data$.x^2), na.rm = TRUE) / sum(.data$.w, na.rm = TRUE) -
          (sum(.data$.x * .data$.w, na.rm = TRUE) / sum(.data$.w, na.rm = TRUE))^2
      ))
    )
  } else {
    rlang::exprs(mean = mean(.data$.x, na.rm = TRUE), sd = stats::sd(.data$.x, na.rm = TRUE))
  }
  agg <- suppressWarnings(
    lazy |>
      dplyr::mutate(.x = as.numeric(.data[[var]]), .w = !!wt) |>
      dplyr::summarise(
        n = dplyr::n(), !!!stats,
        min = min(.data$.x, na.rm = TRUE), max = max(.data$.x, na.rm = TRUE),
        .by = dplyr::all_of(by %||% character())
      ) |>
      dplyr::collect()
  )
  if (!is.null(by) && .labels_available(con)) {
    agg <- nfhs5_decode(agg, con, !!rlang::sym(by), table = spec$decode_table)
    lbl_col <- paste0(by, "_label")
    if (lbl_col %in% names(agg)) {
      agg <- dplyr::relocate(agg, dplyr::all_of(c(by, lbl_col)))
    }
  }
  tibble::as_tibble(agg)
}


# ctx comes from .nfhs5_cli_context()
.nfhs5_cli_command <- function(cmd, pos, ctx) {
  opt <- ctx$opt
  opt_int <- ctx$int
  emit <- ctx$emit
  to_screen <- ctx$to_screen
  heading <- function(left, right) cli::cat_line(.nfhs5_ui_rule(left, right))
  con <- NULL
  on.exit(if (!is.null(con)) nfhs5_disconnect(con), add = TRUE)
  open_con <- function(connect = .nfhs5_connect, ...) {
    data_dir <- .nfhs5_cli_resolve_data_dir(opt("data-dir"))
    con <<- suppressMessages(connect(data_dir, threads = ctx$threads, ...))
  }
  choice <- function(name, default) {
    val <- tolower(opt(name, default))
    ok <- .nfhs5_cli_choices()[[name]]
    if (!val %in% ok) cli::cli_abort("{.code --{name}} must be {.or {.val {ok}}}.")
    val
  }

  if (cmd == "indicators") {
    lim <- opt_int("limit", Inf)
    res <- nfhs5_factsheet_indicators(
      topic = opt("topic"),
      search = if (length(pos) >= 1L) paste(pos, collapse = " "),
      fuzzy = isTRUE(opt("fuzzy")),
      fuzzy_threshold = ctx$threshold
    )
    if (to_screen) {
      res <- res[, intersect(c("indicator", "name", "topic", "label", "status", "similarity"), names(res)), drop = FALSE]
    }
    if (to_screen && nrow(res) == 0L && !isTRUE(opt("fuzzy"))) {
      cli::cli_alert_info("No indicator matches. Try {.code --fuzzy}, or {.code nfhs5 indicators} for the full list.")
    }
    return(emit(res, lim))
  }

  if (cmd == "explain") {
    if (length(pos) < 1L) cli::cli_abort("Usage: {.code nfhs5 explain <indicator> [--data-dir DIR]}")
    target <- if (grepl("^[0-9]+$", pos[1L])) as.integer(pos[1L]) else pos[1L]
    # without built data, the card has no live counts
    if (!is.null(.nfhs5_cli_resolve_data_dir(opt("data-dir"), required = FALSE))) {
      tryCatch(open_con(tables = .nfhs5_fs_tables(.nfhs5_fs_select(target))), error = function(e) NULL)
    }
    print(nfhs5_explain(target, con = con))
    return(0L)
  }

  if (cmd == "questions") {
    lim <- opt_int("limit", 40L)
    res <- nfhs5_questions(
      search = if (length(pos) >= 1L) paste(pos, collapse = " "),
      form = opt("form"), regex = isTRUE(opt("regex"))
    )
    if (to_screen) {
      res <- res[, intersect(c("questionnaire", "question_no", "question_text", "response_options"), names(res)), drop = FALSE]
    }
    return(emit(res, lim))
  }

  if (cmd == "domains") {
    if (length(pos) < 1L) {
      return(emit(nfhs5_domain_info()))
    }
    dom <- tolower(pos[1L])
    .check_domain(dom)
    spec <- NFHS5_DOMAINS[[dom]]
    if (!to_screen) {
      return(emit(tibble::tibble(
        domain = dom,
        variable = spec$vars,
        decodable = spec$vars %in% spec$decode_vars,
        view = spec$view,
        recode = spec$design
      )))
    }
    cli::cat_line(.nfhs5_ui_banner(paste0("Domain: ", dom), cli::col_silver(spec$category)))
    cli::cat_line(.nfhs5_ui_kv(
      c("Description", "View", "Recode", "Weight", "Decode vars", "Variables"),
      c(
        spec$description,
        cli::col_cyan(spec$view),
        spec$design %||% "-",
        cli::col_yellow(if (is.null(spec$design)) "-" else .nfhs5_domain_design(spec)[["weight"]]),
        paste(cli::col_green(spec$decode_vars), collapse = ", "),
        paste(cli::col_cyan(spec$vars), collapse = ", ")
      )
    ))
    return(0L)
  }

  if (cmd == "vars") {
    if (length(pos) < 1L) cli::cli_abort("Usage: {.code nfhs5 vars <query> [--table TABLE] [--fuzzy] [--data-dir DIR]}")
    lim <- opt_int("limit", 50L)
    open_con(.nfhs5_connect_labels)
    res <- suppressMessages(nfhs5_find(
      con, paste(pos, collapse = " "),
      table = .nfhs5_cli_label_table(con, opt("table")),
      fuzzy = isTRUE(opt("fuzzy")),
      fuzzy_threshold = ctx$threshold,
      include_empty = isTRUE(opt("include-empty"))
    ))
    return(emit(res, lim))
  }

  if (cmd == "labels") {
    if (length(pos) < 1L) cli::cli_abort("Usage: {.code nfhs5 labels <variable> [--table TABLE] [--data-dir DIR]}")
    open_con(.nfhs5_connect_labels)
    table <- .nfhs5_cli_label_table(con, opt("table"))
    res <- nfhs5_val_labels(con, pos[1L], table = table)
    if (to_screen) {
      lab <- nfhs5_var_label(con, pos[1L], table = table)$variable_label
      heading(paste0("Variable: ", pos[1L]), if (length(lab)) lab[1L] else "")
    }
    return(emit(res))
  }

  if (cmd == "estimate") {
    if (length(pos) < 1L && is.null(opt("topic"))) {
      cli::cli_abort("Usage: {.code nfhs5 estimate <indicator[,ind2,...]> [--topic TOPIC] [--level state|district] [--residence total|urban|rural|all] [--state NAME] [--top N] [--sort desc|asc]}")
    }
    inds <- NULL
    if (length(pos) >= 1L) {
      inds <- trimws(unlist(strsplit(pos, ",", fixed = TRUE)))
      inds <- inds[nzchar(inds)]
      if (all(grepl("^[0-9]+$", inds))) inds <- as.integer(inds)
    }
    level <- choice("level", "state")
    residence <- choice("residence", "total")
    open_con(tables = .nfhs5_fs_tables(.nfhs5_fs_select_topic(inds, opt("topic"))))
    res <- nfhs5_factsheet(con, level = level, indicators = inds, topic = opt("topic"))
    res <- .nfhs5_cli_decode_geo(res, con)
    if (residence != "all") res <- res[res$residence == residence, , drop = FALSE]
    res <- .nfhs5_cli_filter_rows(res, "value", .nfhs5_cli_state(opt("state")), ctx$sort, ctx$top)
    if (!to_screen) {
      return(emit(res))
    }

    one <- length(unique(res$name)) == 1L
    cols <- c(if (!one) c("indicator", "name"), "state", if (level == "district") "district", "residence", "value", "n")
    tbl <- res[, intersect(cols, names(res)), drop = FALSE]
    if (one) {
      heading(paste0("NFHS-5 Estimate: ", res$name[1L]), paste0(res$label[1L], " (#", res$indicator[1L], ")"))
      if (!isTRUE(opt("no-bar"))) {
        tbl$bar <- .nfhs5_ui_hbar(tbl$value, max_val = if (all(tbl$value <= 100, na.rm = TRUE)) 100)
      }
    }
    return(emit(tbl))
  }

  if (cmd %in% c("fertility", "mortality")) {
    fert <- cmd == "fertility"
    by <- tolower(opt("by", if (is.null(opt("state"))) "national" else "state"))
    months <- opt_int("months", if (fert) 36L else 60L)
    open_con(tables = if (fert) "individual" else "births")
    res <- (if (fert) nfhs5_fertility else nfhs5_child_mortality)(con, by = by, months = months)
    res <- .nfhs5_cli_decode_geo(res, con)
    if (isTRUE(opt("tfr-only"))) res <- res[res$age_group == "TFR", , drop = FALSE]
    if (!is.null(opt("measure"))) {
      res <- res[res$measure %in% toupper(trimws(strsplit(opt("measure"), ",", fixed = TRUE)[[1L]])), , drop = FALSE]
    }
    res <- .nfhs5_cli_filter_rows(res, "rate", .nfhs5_cli_state(opt("state")), ctx$sort, ctx$top)
    if (!to_screen) {
      return(emit(res))
    }

    heading(
      if (fert) "NFHS-5 Fertility Rates" else "NFHS-5 Child Mortality Rates (per 1,000 live births)",
      paste0("by=", by, ", ", months, " months")
    )
    tbl <- res[, intersect(c("state", "residence", "age_group", "measure", "rate"), names(res)), drop = FALSE]
    one <- if (fert) isTRUE(opt("tfr-only")) else length(unique(tbl$measure)) == 1L
    if (one && nrow(tbl) > 0L) tbl$bar <- .nfhs5_ui_hbar(tbl$rate)
    return(emit(tbl))
  }

  if (cmd == "summary") {
    if (length(pos) < 2L) {
      cli::cli_abort("Usage: {.code nfhs5 summary <domain> <var> [--by GROUP_VAR] [--state NAME_OR_CODE] [--weighted] [--prop]}")
    }
    weighted <- isTRUE(opt("weighted"))
    .check_domain(pos[1L])
    view <- NFHS5_DOMAINS[[pos[1L]]]$view
    open_con(tables = unlist(NFHS5_JOINS[[view]][c("left", "right")]) %||% view)
    res <- .nfhs5_cli_run_summary(
      con,
      domain = pos[1L],
      var = pos[2L],
      by = opt("by"),
      state_filter = .nfhs5_cli_state(opt("state")),
      weighted = weighted,
      prop = isTRUE(opt("prop"))
    )
    if (to_screen) {
      heading(
        paste0("NFHS-5 Summary: ", pos[1L], " / ", pos[2L]),
        paste0(if (weighted) "weighted" else "unweighted", if (!is.null(opt("by"))) paste0(", by=", opt("by")))
      )
      if ("pct" %in% names(res) && nrow(res) > 0L) {
        res$bar <- .nfhs5_ui_hbar(res$pct, max_val = 100)
      }
    }
    return(emit(res))
  }

  if (cmd %in% c("state", "sitrep")) {
    data_dir <- .nfhs5_cli_resolve_data_dir(opt("data-dir"), required = FALSE)
    print(nfhs5_state(data_dir = data_dir, dta_dir = opt("dta-dir")))
    return(0L)
  }

  if (cmd == "status") {
    data_dir <- .nfhs5_cli_resolve_data_dir(opt("data-dir"), pos_dir = if (length(pos) >= 1L) pos[1L])
    if (to_screen) heading("NFHS-5 Built Tables", .nfhs5_ui_shorten_home(data_dir))
    return(emit(nfhs5_status(data_dir, quiet = TRUE)))
  }

  pos_or <- function(i, default) if (length(pos) >= i) pos[i] else default
  split_list <- function(x) if (!is.null(x) && x != "all") strsplit(x, ",", fixed = TRUE)[[1L]] else x
  tables <- if (!identical(opt("tables"), "all")) split_list(opt("tables"))
  dta_dir <- pos_or(1L, "~/data/nfhs5_dta")
  out_dir <- pos_or(2L, .nfhs5_cli_default_dir())
  check_files <- function() {
    want <- tables %||% names(.NFHS5_DTA_RELPATHS)
    gone <- want[!file.exists(.nfhs5_find_dta(path.expand(dta_dir))[want])]
    if (length(gone)) cli::cli_abort("Not downloaded: {.val {gone}}.")
  }
  login <- ctx$opts[intersect(names(ctx$opts), .nfhs5_cli_login_opts())]
  t0 <- Sys.time()
  cli::cli_h1("nfhs5 {cmd}")

  if (cmd == "questionnaires") {
    nfhs5_download_questionnaires(
      pos_or(1L, "~/docs/nfhs5"),
      forms = split_list(opt("forms")), overwrite = isTRUE(opt("overwrite"))
    )
  } else if (cmd == "factsheet") {
    nfhs5_download_factsheet(pos_or(1L, "~/docs/nfhs5"), overwrite = isTRUE(opt("overwrite")))
  } else if (cmd == "download") {
    do.call(nfhs5_download, c(list(dta_dir, tables = tables), login))
    check_files()
  } else {
    if (cmd == "build") {
      if (length(pos) < 1L) cli::cli_abort("{.code nfhs5 build} needs a raw DTA folder. Run {.code nfhs5 help}.")
      nfhs5_build(pos[1L], out_dir, tables = tables)
    } else {
      do.call(nfhs5_setup, c(list(dta_dir, out_dir, tables = tables), login))
    }
    cli::cat_line(.nfhs5_ui_table(nfhs5_status(out_dir, quiet = TRUE)))
    if (cmd == "setup") check_files()
  }

  cli::cli_rule()
  cli::cli_alert_success("Finished in {format(round(Sys.time() - t0, 1))}.")
  0L
}
