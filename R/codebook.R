#' Build a codebook tibble
#'
#' Returns one row per variable with its label and value labels collapsed into a
#' readable string. Use `table` to restrict to one table; omit for all tables.
#'
#' @param con Connection from [nfhs5_connect()].
#' @param table Table name, or `NULL` for all tables.
#' @param browse Open the result in the RStudio viewer (`DT::datatable()`) or
#'   fall back to `utils::View()`. Default `TRUE` in interactive sessions.
#'
#' @return Tibble with columns `table`, `variable`, `variable_label`,
#'   `n_values`, `value_labels`. `value_labels` is a semicolon-separated string
#'   (`"1=Urban; 2=Rural"`); empty for continuous or CMC variables.
#' @export
#'
#' @examples
#' \dontrun{
#' # All variables, interactive viewer
#' nfhs5_codebook(con)
#'
#' # One table, returned as a tibble
#' nfhs5_codebook(con, table = "individual", browse = FALSE)
#'
#' # Search within the result
#' nfhs5_codebook(con, browse = FALSE) |>
#'   dplyr::filter(grepl("anemia", variable_label, ignore.case = TRUE))
#' }
nfhs5_codebook <- function(con, table = NULL, browse = interactive()) {
  # Pull variable labels
  var_q <- "SELECT table_name AS \"table\", variable, variable_label
                 FROM labels.meta_variable_labels"
  var_params <- list()
  if (!is.null(table)) {
    var_q <- paste(var_q, "WHERE table_name = ?")
    var_params <- list(table)
  }
  var_q <- paste(var_q, "ORDER BY table_name, variable")
  vars <- tibble::as_tibble(DBI::dbGetQuery(con, var_q, params = var_params))

  # Pull value labels and collapse per variable × table
  val_q <- "SELECT table_name, variable, value, label
                 FROM labels.meta_value_labels"
  val_params <- list()
  if (!is.null(table)) {
    val_q <- paste(val_q, "WHERE table_name = ?")
    val_params <- list(table)
  }
  val_q <- paste(val_q, "ORDER BY table_name, variable, value")
  vals <- tibble::as_tibble(DBI::dbGetQuery(con, val_q, params = val_params))

  val_summary <- vals |>
    dplyr::group_by(table_name, variable) |>
    dplyr::summarise(
      n_values = dplyr::n(),
      value_labels = paste(
        paste0(value, "=", label),
        collapse = "; "
      ),
      .groups = "drop"
    ) |>
    dplyr::rename("table" = table_name)

  cb <- dplyr::left_join(vars, val_summary, by = c("table", "variable")) |>
    dplyr::mutate(
      n_values = dplyr::coalesce(n_values, 0L),
      value_labels = dplyr::coalesce(value_labels, "")
    )

  if (browse) {
    .browse_codebook(cb)
  }

  cb
}


# Open the codebook in the viewer. Tries DT first, falls back to utils::View.
.browse_codebook <- function(cb) {
  if (requireNamespace("DT", quietly = TRUE)) {
    print(DT::datatable(
      cb,
      filter    = "top",
      rownames  = FALSE,
      options   = list(pageLength = 25, scrollX = TRUE),
      caption   = paste("NFHS-5 codebook -", nrow(cb), "variables")
    ))
  } else {
    utils::View(cb, title = "NFHS-5 codebook")
  }
  invisible(cb)
}


#' Write an HTML codebook file
#'
#' Renders the codebook to a self-contained HTML file, grouped by table, with
#' one section per variable showing its label and value labels.
#'
#' @param con Connection from [nfhs5_connect()].
#' @param file Output path. Default `"nfhs5_codebook.html"` in the working
#'   directory.
#' @param table Table name to include, or `NULL` for all tables.
#' @param open Open the file in the default browser after writing. Default
#'   `TRUE` in interactive sessions.
#'
#' @return `file` invisibly.
#' @export
#'
#' @examples
#' \dontrun{
#' nfhs5_render_codebook(con, "~/nfhs5_codebook.html")
#' nfhs5_render_codebook(con, table = "individual")
#' }
nfhs5_render_codebook <- function(con,
                                  file = "nfhs5_codebook.html",
                                  table = NULL,
                                  open = interactive()) {
  cb <- nfhs5_codebook(con, table = table, browse = FALSE)

  lines <- c(
    "<!DOCTYPE html>",
    "<html><head>",
    "<meta charset='UTF-8'>",
    "<title>NFHS-5 Codebook</title>",
    "<style>",
    "  body { font-family: sans-serif; max-width: 960px; margin: 2em auto; font-size: 14px; }",
    "  h1   { font-size: 1.4em; }",
    "  h2   { font-size: 1.1em; border-bottom: 1px solid #ccc; padding-bottom: 4px; margin-top: 2em; }",
    "  table { border-collapse: collapse; width: 100%; margin-bottom: 1.5em; }",
    "  th, td { border: 1px solid #ddd; padding: 6px 10px; text-align: left; vertical-align: top; }",
    "  th { background: #f5f5f5; }",
    "  .var { font-family: monospace; font-weight: bold; }",
    "  .lbl { color: #555; }",
    "</style>",
    "</head><body>",
    paste0("<h1>NFHS-5 Codebook</h1>"),
    paste0(
      "<p>", nrow(cb), " variables across ",
      length(unique(cb$table)), " tables.</p>"
    )
  )

  for (tbl in unique(cb$table)) {
    rows <- cb[cb$table == tbl, ]

    # Build value cells for all rows at once, then sprintf the table rows
    val_cells <- vapply(rows$value_labels, function(vl) {
      if (nchar(vl) > 0) {
        items <- strsplit(vl, "; ")[[1]]
        paste0(
          "<ul style='margin:0;padding-left:1.2em'>",
          paste0("<li>", items, "</li>", collapse = ""),
          "</ul>"
        )
      } else {
        "<span class='lbl'>-</span>"
      }
    }, character(1))

    row_html <- sprintf(
      "<tr><td class='var'>%s</td><td>%s</td><td>%s</td></tr>",
      rows$variable, rows$variable_label, val_cells
    )

    lines <- c(
      lines,
      paste0("<h2>", tbl, "</h2>"),
      "<table><tr><th>Variable</th><th>Label</th><th>Values</th></tr>",
      row_html,
      "</table>"
    )
  }

  lines <- c(lines, "</body></html>")
  writeLines(lines, file)
  cli::cli_alert_success("Codebook written to {.path {normalizePath(file)}}")

  if (open) utils::browseURL(file)
  invisible(file)
}


# Internal: map a variable name to its questionnaire section topic.
#
# Topic labels are the section headings of the NFHS-5 Women's Questionnaire,
# read directly from the questionnaire PDF.  The hundreds digit of a DHS
# variable number encodes the originating questionnaire section:
#
#   0xx  Survey administration (identification, weights, interview dates)
#   1xx  Respondent's Background       (Section 1)
#   2xx  Reproduction                  (Section 2)
#   3xx  Contraception                 (Sections 3B-3C)
#   4xx  Maternal and child health     (Sections 4-5A)
#   5xx  Marriage and cohabitation     (Section 3A; DHS recodes marriage to 5xx)
#   6xx  Fertility Preferences         (Section 6)
#   7xx  Other Health Issues           (Section 7)
#   8xx  Sexual Life                   (Section 8)
#   9xx  Husband's Background and Woman's Work  (Section 9)
#  10xx  HIV/AIDS and STIs             (Section 10)
#  11xx  Domestic Violence             (Section 11)
#
# Special prefixes override the numeric rule:
#   hw-prefix  → Child anthropometry (child height/weight/haemoglobin)
#   s[digit]   → State-specific module
#   ml-prefix  → Malaria
#   births table → Birth record (regardless of variable name)
.nfhs5_var_topic <- function(variable, table) {
  num <- suppressWarnings(as.integer(gsub("[^0-9]", "", variable)))
  dplyr::case_when(
    table %in% c("births", "birth") ~ "Birth record",
    startsWith(variable, "hw") ~ "Child anthropometry",
    grepl("^s[0-9]", variable) ~ "State-specific module",
    startsWith(variable, "ml") ~ "Malaria",
    is.na(num) | num < 100 ~ "Survey administration",
    num < 200 ~ "Respondent background",
    num < 300 ~ "Reproductive history",
    num < 400 ~ "Contraception",
    num < 500 ~ "Maternal and child health",
    num < 600 ~ "Marriage and cohabitation",
    num < 700 ~ "Fertility preferences",
    num < 800 ~ "Other health issues",
    num < 900 ~ "Sexual activity",
    num < 1000 ~ "Husband's background and women's work",
    num < 1100 ~ "HIV/AIDS and STIs",
    num < 1200 ~ "Domestic violence",
    TRUE ~ "Other"
  )
}


#' Variable manifest: all indicators, ready for embedding
#'
#' Returns one row per variable with its label and questionnaire section topic.
#' Use this as the input to a text-embedding and dimensionality-reduction
#' pipeline. The `topic` column lets you colour an embedding plot by section
#' without needing to cluster first.
#'
#' ## Embedding workflow
#'
#' ```r
#' library(nfhs5)
#' library(uwot)    # umap()
#' library(ggplot2)
#' library(ggrepel)
#'
#' manifest <- nfhs5_var_manifest(con, table = "individual")
#'
#' # Compute text embeddings
#' # With {rollama} (local Ollama):
#' # emb_mat <- rollama::embed_text(manifest$variable_label)
#' #
#' # With {text} (HuggingFace sentence-transformers):
#' # emb_mat <- text::textEmbed(
#' #   manifest$variable_label,
#' #   model = "sentence-transformers/all-MiniLM-L6-v2"
#' # )$texts$variable_label
#'
#' # 2-D layout
#' coords <- umap(emb_mat, n_neighbors = 15, min_dist = 0.1)
#'
#' # Plot coloured by questionnaire section
#' manifest |>
#'   dplyr::mutate(x = coords[, 1], y = coords[, 2]) |>
#'   ggplot(aes(x, y, colour = topic, label = variable)) +
#'   geom_point(alpha = 0.6, size = 1.5) +
#'   ggrepel::geom_text_repel(size = 2, max.overlaps = 30) +
#'   theme_nfhs5() +
#'   labs(title = "NFHS-5 variables by questionnaire section", colour = "section")
#'
#' # Inspect one section
#' manifest |>
#'   dplyr::filter(topic == "Reproductive history") |>
#'   dplyr::pull(variable_label)
#' ```
#'
#' @param con Connection from [nfhs5_connect()].
#' @param table Table name to restrict to, or `NULL` for all tables.
#'
#' @return Tibble with columns `table_name`, `variable`, `variable_label`,
#'   `topic`. `topic` labels come from the NFHS-5 Women's Questionnaire
#'   section headings (verified from the questionnaire PDF). Marriage variables
#'   appear under "Marriage and cohabitation" even though they map to the 5xx
#'   variable range; this is the DHS standard recode convention.
#' @export
#'
#' @examples
#' \dontrun{
#' manifest <- nfhs5_var_manifest(con)
#' nrow(manifest) # ~3 000 variables across all tables
#'
#' # Individual recode only
#' nfhs5_var_manifest(con, table = "individual")
#'
#' # Count variables per section
#' dplyr::count(manifest, topic, sort = TRUE)
#' }
nfhs5_var_manifest <- function(con, table = NULL) {
  q <- "SELECT table_name, variable, variable_label FROM labels.meta_variable_labels"
  params <- list()
  if (!is.null(table)) {
    q <- paste(q, "WHERE table_name = ?")
    params <- list(table)
  }
  q <- paste(q, "ORDER BY table_name, variable")
  df <- tibble::as_tibble(DBI::dbGetQuery(con, q, params = params))
  df$topic <- .nfhs5_var_topic(df$variable, df$table_name)
  dplyr::select(df, table_name, variable, variable_label, topic)
}
