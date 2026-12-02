#' Explain how the package calculates a fact sheet indicator
#'
#' Shows in simple words who an NFHS-5 fact sheet indicator counts, and what
#' counts as "yes". The card shows the survey file and the survey weights.
#' It shows each rule that makes the population smaller, with the variable
#' and value labels of the survey. With a connection, it also shows how many
#' respondents each rule keeps and removes. The card ends with the national
#' estimate and how near it is to the published fact sheets.
#'
#' @param indicator An indicator name such as `"anaemia_children"` (refer to the
#'   `name` column of [nfhs5_factsheet_indicators()]) or a fact sheet number.
#' @param con Optional connection from [nfhs5_connect()]. Without a
#'   connection, the card shows the rules without labels or counts.
#' @return An `nfhs5_explain` object that prints as a card. Its `steps` element
#'   is a tibble with one row for each rule: `rule` (in words), `code`, `kept`
#'   (unweighted remaining cases) and `dropped` (unweighted removed cases).
#' @export
#' @seealso [nfhs5_factsheet()], [nfhs5_factsheet_indicators()]
#'
#' @examples
#' nfhs5_explain("stunting")
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' nfhs5_explain("anaemia_children", con)
#' x <- nfhs5_explain("women_overweight", con)
#' x$steps
#' nfhs5_disconnect(con)
nfhs5_explain <- function(indicator, con = NULL) {
  if (length(indicator) != 1) cli::cli_abort("Explain one indicator at a time.")
  defs <- .nfhs5_fs_select(indicator)
  d <- defs[[1]]
  id <- d$id
  r <- .NFHS5_FS_RECODES[[d$recode]]
  derived <- lapply(attr(defs, "derived"), `[[`, "expr")
  sub <- function(e) .nfhs5_subst(e, derived)

  groups <- Filter(function(g) !isTRUE(g[[1]]), .nfhs5_group_conds(.nfhs5_split(d$pop, "&")))
  vars <- unique(c(all.vars(d$pop), all.vars(d$value), all.vars(d$phase1)))
  lab <- if (is.null(con)) list(var = character(), val = list()) else .nfhs5_explain_labels(con, vars, r[["table"]])
  lab$derived <- names(derived)
  value <- sub(d$value)
  yes <- .nfhs5_split(value, "|")
  yes_op <- if (length(yes) > 1) "any" else "all"
  if (yes_op == "all") yes <- .nfhs5_group_conds(.nfhs5_split(value, "&"))
  used <- intersect(names(derived), c(all.vars(sub(d$pop)), all.vars(value)))
  describe <- function(g) nfhs5_title_case(.nfhs5_describe_group(g, lab))

  out <- list(
    id = id, name = .nfhs5_fs_lookup(id, "name"), label = .nfhs5_fs_lookup(id, "label"),
    status = .nfhs5_fs_lookup(id, "status"),
    recode = d$recode, weights = r[c("w", "ws")], type = d$type,
    yes = vapply(yes, describe, character(1)), yes_op = yes_op,
    phase1 = if (!is.null(d$phase1)) .nfhs5_describe(sub(d$phase1), lab),
    derived = vapply(attr(defs, "derived")[used], `[[`, character(1), "desc"),
    note = .nfhs5_fs_lookup(id, "note"),
    steps = tibble::tibble(
      rule = vapply(groups, function(g) describe(lapply(g, sub)), character(1)),
      code = vapply(groups, function(g) .nfhs5_code(sub(.nfhs5_and(g))), character(1)),
      kept = NA_integer_, dropped = NA_integer_
    ),
    total = NA_integer_, n = NA_integer_, yes_n = NA_integer_, value = NA_real_
  )
  if (!is.null(con)) out <- .nfhs5_explain_counts(out, d, groups, r, con)
  structure(out, class = "nfhs5_explain")
}

# top-level operands of op. Operands in parentheses also count.
.nfhs5_split <- function(e, op) {
  if (is.call(e) && identical(e[[1]], as.name("(")) && is.call(e[[2]]) && identical(e[[2]][[1]], as.name(op))) {
    return(.nfhs5_split(e[[2]], op))
  }
  if (is.call(e) && identical(e[[1]], as.name(op)) && length(e) == 3) {
    return(c(.nfhs5_split(e[[2]], op), .nfhs5_split(e[[3]], op)))
  }
  list(e)
}

.nfhs5_and2 <- function(a, b) rlang::expr(!!a & !!b)
.nfhs5_and <- function(es) Reduce(.nfhs5_and2, es)

# replace derived subexpressions with their names
.nfhs5_subst <- function(e, derived) {
  for (nm in names(derived)) {
    if (identical(e, derived[[nm]])) {
      return(as.name(nm))
    }
  }
  if (is.call(e)) e[-1] <- lapply(as.list(e)[-1], .nfhs5_subst, derived = derived)
  e
}

.nfhs5_code <- function(e, width = 80) {
  s <- paste(deparse(e, width.cutoff = 500L), collapse = " ")
  if (nchar(s) > width) paste0(substr(s, 1, width - 3), "...") else s
}

# conditions on the same single variable become one rule
.nfhs5_group_conds <- function(conds) {
  key <- vapply(conds, function(e) {
    v <- all.vars(e)
    if (length(v) == 1) v else NA_character_
  }, character(1))
  key[is.na(key)] <- paste0(".", which(is.na(key)))
  unname(split(conds, factor(key, unique(key))))
}

.nfhs5_explain_labels <- function(con, vars, table) {
  q <- function(from, select) {
    res <- .labels_rows(con, from, vars, select = select)
    # if a variable is in more than one file, use the indicator's own file first
    res[order(res$table_name != table), , drop = FALSE]
  }
  vl <- q("meta_variable_labels", "table_name, variable, variable_label AS label")
  vv <- q("meta_value_labels", "table_name, variable, value, label")
  list(
    var = stats::setNames(vl$label, vl$variable)[!duplicated(vl$variable)],
    val = lapply(split(vv, vv$variable), function(x) {
      x <- x[x$table_name == x$table_name[1], ]
      stats::setNames(x$label, .nfhs5_num(x$value))
    })
  )
}

.nfhs5_num <- function(k) format(k, scientific = FALSE, trim = TRUE)

.nfhs5_var_text <- function(v, lab) {
  l <- lab$var[v]
  if (v %in% lab$derived) {
    return(gsub("_", " ", v))
  }
  if (is.na(l) || !nzchar(l)) v else sprintf("%s (%s)", l, v)
}

.nfhs5_val_text <- function(v, k, lab) {
  l <- lab$val[[v]]
  l <- if (is.null(l)) rep(NA_character_, length(k)) else unname(l[.nfhs5_num(k)])
  ifelse(is.na(l), .nfhs5_num(k), tolower(l))
}

.NFHS5_OPS <- c(">=" = "\u2265", "<=" = "\u2264", ">" = ">", "<" = "<")

.nfhs5_describe_group <- function(g, lab) {
  if (!is.list(g)) g <- list(g)
  term <- .nfhs5_fs_term(.nfhs5_and(g))
  if (!is.na(term)) {
    return(term)
  }
  # with another condition on v, "v is recorded" is not necessary
  if (length(g) > 1) g <- Filter(function(e) !.nfhs5_is_recorded(e), g)
  if (length(g) == 1) {
    return(.nfhs5_describe(g[[1]], lab))
  }
  v <- all.vars(g[[1]])
  ops <- vapply(g, function(e) if (is.call(e)) as.character(e[[1]]) else "", character(1))
  rhs <- lapply(g, function(e) if (is.call(e) && length(e) == 3) e[[3]])
  if (all(ops %in% names(.NFHS5_OPS)) && all(vapply(rhs, is.numeric, logical(1)))) {
    lo <- which(ops %in% c(">=", ">"))
    hi <- which(ops %in% c("<=", "<"))
    if (length(lo) == 1 && length(hi) == 1 && ops[lo] == ">=" && ops[hi] == "<=") {
      return(sprintf("%s %s to %s", .nfhs5_var_text(v, lab), rhs[[lo]], rhs[[hi]]))
    }
    return(paste(.nfhs5_var_text(v, lab), paste(.NFHS5_OPS[ops], unlist(rhs), collapse = " and ")))
  }
  paste(vapply(g, .nfhs5_describe, character(1), lab = lab), collapse = " and ")
}

.nfhs5_is_recorded <- function(e) {
  is.call(e) && identical(e[[1]], as.name("!")) && is.call(e[[2]]) &&
    identical(e[[2]][[1]], as.name("is.na")) && is.name(e[[2]][[2]])
}

# terms of a sum of as.integer(condition), or NULL
.nfhs5_count_terms <- function(e) {
  terms <- .nfhs5_split(e, "+")
  ok <- all(vapply(terms, function(t) is.call(t) && identical(t[[1]], as.name("as.integer")), logical(1)))
  if (ok) lapply(terms, `[[`, 2)
}

# one condition in words. For an unknown shape, give the names of its variables.
.nfhs5_describe <- function(e, lab) {
  if (isTRUE(e)) {
    return("all persons")
  }
  if (is.name(e)) {
    return(.nfhs5_var_text(as.character(e), lab))
  }
  if (!is.call(e)) {
    return(.nfhs5_code(e))
  }
  f <- as.character(e[[1]])
  if (f == "(") {
    return(.nfhs5_describe(e[[2]], lab))
  }
  if (.nfhs5_is_recorded(e)) {
    return(paste(.nfhs5_var_text(as.character(e[[2]][[2]]), lab), "is recorded"))
  }
  if (f == "&" || f == "|") {
    parts <- .nfhs5_split(e, f)
    if (f == "&") parts <- .nfhs5_group_conds(parts)
    txt <- vapply(parts, .nfhs5_describe_group, character(1), lab = lab)
    return(paste(txt, collapse = if (f == "&") " and " else ", or "))
  }
  if (f == "!") {
    return(paste("not", .nfhs5_describe(e[[2]], lab)))
  }
  # as.integer(condition) == 1 is the condition itself
  if (f == "==" && is.call(e[[2]]) && identical(e[[2]][[1]], as.name("as.integer")) && identical(e[[3]], 1)) {
    return(.nfhs5_describe(e[[2]][[2]], lab))
  }
  if (f %in% c(">=", ">") && is.numeric(e[[3]]) && !is.null(terms <- .nfhs5_count_terms(e[[2]]))) {
    k <- if (f == ">") e[[3]] + 1 else e[[3]]
    vs <- unique(unlist(lapply(terms, all.vars)))
    return(sprintf("a minimum of %s of: %s", k, paste(vapply(vs, .nfhs5_var_text, character(1), lab = lab), collapse = ", ")))
  }
  if (length(e) == 3 && is.name(e[[2]])) {
    v <- as.character(e[[2]])
    k <- tryCatch(eval(e[[3]], baseenv()), error = function(err) NULL)
    if (is.numeric(k)) {
      vt <- .nfhs5_var_text(v, lab)
      if (f %in% c("==", "%in%")) {
        return(sprintf("%s: %s", vt, cli::ansi_collapse(.nfhs5_val_text(v, k, lab), sep2 = " or ", last = " or ")))
      }
      if (length(k) == 1 && f == "!=") {
        return(sprintf("%s: not %s", vt, .nfhs5_val_text(v, k, lab)))
      }
      if (length(k) == 1 && f %in% names(.NFHS5_OPS)) {
        return(sprintf("%s %s %s", vt, .NFHS5_OPS[[f]], .nfhs5_num(k)))
      }
    }
  }
  vs <- all.vars(e)
  sprintf("rule on %s", paste(vapply(vs, .nfhs5_var_text, character(1), lab = lab), collapse = ", "))
}

# step counts and the national estimate in one query
.nfhs5_explain_counts <- function(x, d, groups, r, con) {
  conds <- lapply(groups, .nfhs5_and)
  cum <- Reduce(.nfhs5_and2, conds, accumulate = TRUE)
  stats <- stats::setNames(
    lapply(cum, function(cond) rlang::expr(sum(ifelse(!!cond, 1L, 0L), na.rm = TRUE))),
    sprintf(".k%d", seq_along(cum))
  )
  nd <- .nfhs5_fs_num_den(quote(.v), rlang::sym(r[["w"]]), d$type)
  stats <- c(stats, list(
    .total = quote(dplyr::n()),
    .n = quote(sum(ifelse(is.na(.v), 0L, 1L), na.rm = TRUE)),
    .yes = quote(sum(ifelse(is.na(.v), 0, .v), na.rm = TRUE)),
    .num = nd$num,
    .den = nd$den
  ))
  res <- .nfhs5_fs_source(con, r[["table"]]) |>
    dplyr::mutate(.v = ifelse(!!d$pop, as.integer(!!d$value), NA)) |>
    dplyr::summarise(!!!stats) |>
    dplyr::collect()
  kept <- as.integer(unlist(res[sprintf(".k%d", seq_along(cum))]))
  x$steps$kept <- kept
  x$steps$dropped <- c(as.integer(res$.total), utils::head(kept, -1)) - kept
  x$total <- as.integer(res$.total)
  x$n <- as.integer(res$.n)
  x$yes_n <- as.integer(res$.yes)
  x$value <- .NFHS5_FS_SCALE[[d$type]] * res$.num / res$.den
  x
}

#' @export
format.nfhs5_explain <- function(x, ...) {
  badge <- switch(x$status,
    reproduces = cli::col_green(paste(cli::symbol$tick, "same as the published fact sheets")),
    close = cli::col_yellow("\u2248 near the published fact sheets"),
    cli::col_red(paste(cli::symbol$warning, "only approximately the same as the published fact sheets"))
  )
  fmt <- scales::label_comma()
  bar <- function(p) {
    k <- round(20 * p)
    paste0(cli::col_green(strrep("\u2588", k)), cli::col_silver(strrep("\u2591", 20 - k)))
  }
  file <- .NFHS5_FS_RECODES[[x$recode]][["file"]]
  head <- if (x$type == "mean") "Mean of" else if (length(x$yes) == 1) "Counts as yes" else paste("Counts as yes if", x$yes_op, "of")
  lines <- c(
    cli::rule(left = cli::style_bold(x$name)),
    cli::style_bold(x$label),
    paste0(badge, cli::col_silver(sprintf("   fact sheet #%d", x$id))),
    cli::col_silver(sprintf("From %s. Survey weights: %s (India) and %s (states, districts)", file, x$weights[["w"]], x$weights[["ws"]])),
    "", cli::style_bold(head),
    paste0("  ", cli::col_green(cli::symbol$tick), " ", x$yes)
  )
  if (!is.null(x$phase1)) lines <- c(lines, cli::col_silver(paste0("    phase-1 states: ", x$phase1)))
  if (length(x$derived)) {
    lines <- c(lines, cli::col_silver(paste0("    where ", gsub("_", " ", names(x$derived)), " = ", x$derived)))
  }
  lines <- c(lines, "", cli::style_bold("Population"))
  counted <- !is.na(x$total)
  if (counted) lines <- c(lines, sprintf("  All %s: %s", file, fmt(x$total)))
  step <- function(mark, rule, code, kept, dropped) {
    out <- paste0("  ", mark, " ", rule)
    if (counted) {
      out <- c(out, paste0(
        "      ", bar(kept / x$total), " ", formatC(fmt(kept), width = 10), " kept",
        cli::col_red(sprintf("   %s %s removed", cli::symbol$cross, fmt(dropped)))
      ))
    }
    if (!is.null(code)) out <- c(out, cli::col_silver(paste0("      ", code)))
    out
  }
  for (i in seq_len(nrow(x$steps))) {
    s <- x$steps[i, ]
    lines <- c(lines, step(cli::col_green(cli::symbol$tick), s$rule, s$code, s$kept, s$dropped))
  }
  if (counted) {
    last <- if (nrow(x$steps)) utils::tail(x$steps$kept, 1) else x$total
    if (last > x$n) {
      lines <- c(lines, step(cli::col_red(cli::symbol$cross), "No answer", NULL, x$n, last - x$n))
    }
    shown <- format(round(x$value, 1), nsmall = 1, big.mark = ",")
    result <- switch(x$type,
      pct = sprintf("%s%%  (weighted, %s of %s count as yes)", shown, fmt(x$yes_n), fmt(x$n)),
      ratio1000 = sprintf("%s per 1,000  (weighted, %s of %s)", shown, fmt(x$yes_n), fmt(x$n)),
      mean = sprintf("Rs. %s  (weighted mean of %s cases)", shown, fmt(x$n))
    )
    lines <- c(lines, "", paste0(cli::style_bold("India: "), cli::col_cyan(result)))
  }
  if (!is.na(x$note)) lines <- c(lines, "", paste(cli::col_blue(cli::symbol$info), x$note))
  lines
}

#' @export
print.nfhs5_explain <- function(x, ...) {
  cat(format(x, ...), sep = "\n")
  invisible(x)
}
