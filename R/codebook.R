#' Build a codebook tibble
#'
#' Returns one row for each variable, with its label and its value labels in
#' one readable string. Use `table` to get one table. Omit it to get all tables.
#'
#' @param con Connection from [nfhs5_connect()].
#' @param table Table name, or `NULL` for all tables.
#' @param browse Open the result in the RStudio viewer (`DT::datatable()`). If
#'   DT is not installed, the function uses `utils::View()`. Default `TRUE` in interactive
#'   sessions.
#' @param include_empty Include the DHS recode slots that India did not field
#'   (labels that start with `na - `, which are 100% missing). Default `FALSE`.
#'
#' @return Tibble with columns `table`, `variable`, `variable_label`,
#'   `n_values`, `value_labels`. `value_labels` is a string with semicolons
#'   between the items (`"1=Urban; 2=Rural"`). It is empty for continuous or
#'   CMC variables.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' nfhs5_codebook(con, table = "individual", browse = FALSE)
#'
#' # Search in the result
#' nfhs5_codebook(con, browse = FALSE) |>
#'   dplyr::filter(grepl("anemia", variable_label, ignore.case = TRUE))
#' nfhs5_disconnect(con)
nfhs5_codebook <- function(con, table = NULL, browse = interactive(),
                           include_empty = FALSE) {
  table <- .check_table_arg(table)
  inner_filter <- if (!is.null(table)) "WHERE table_name = ?" else ""
  outer_filter <- if (!is.null(table)) "WHERE v.table_name = ?" else ""
  if (!include_empty) {
    outer_filter <- paste0(
      if (nzchar(outer_filter)) paste(outer_filter, "AND ") else "WHERE ",
      "v.", NA_SLOT_SQL
    )
  }
  params <- if (!is.null(table)) list(table, table) else list()

  q <- sprintf("
    SELECT
      v.table_name AS \"table\",
      v.variable,
      v.variable_label,
      COALESCE(agg.n_values, 0) AS n_values,
      COALESCE(agg.value_labels, '') AS value_labels
    FROM meta_variable_labels v
    LEFT JOIN (
      SELECT table_name, variable,
             COUNT(*) AS n_values,
             STRING_AGG(
               (CASE WHEN value = FLOOR(value)
                     THEN CAST(CAST(value AS BIGINT) AS VARCHAR)
                     ELSE CAST(value AS VARCHAR) END) || '=' || label,
               '; ' ORDER BY value
             ) AS value_labels
      FROM meta_value_labels
      %s
      GROUP BY table_name, variable
    ) agg ON v.table_name = agg.table_name AND v.variable = agg.variable
    %s
    ORDER BY v.table_name, v.variable
  ", inner_filter, outer_filter)

  cb <- tibble::as_tibble(.labels_query(con, q, params))

  if (browse) {
    .browse_codebook(cb)
  }

  cb
}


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


.html_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x <- gsub("'", "&#39;", x, fixed = TRUE)
  x
}


#' Write an HTML codebook file
#'
#' Writes the codebook to a self-contained HTML file. The file has one group
#' for each table, and one section for each variable with its label and value
#' labels.
#'
#' @param con Connection from [nfhs5_connect()].
#' @param file Output path. Default: a file in [tempdir()].
#' @param table Table name to include, or `NULL` for all tables.
#' @param open Open the file in the default browser after the function writes
#'   it. Default `TRUE` in interactive sessions.
#'
#' @return `file`, invisibly.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' nfhs5_render_codebook(con, tempfile(fileext = ".html"), table = "individual", open = FALSE)
#' nfhs5_disconnect(con)
nfhs5_render_codebook <- function(con,
                                  file = tempfile("nfhs5_codebook", fileext = ".html"),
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
      "<p>", nrow(cb), " variables in ",
      length(unique(cb$table)), " tables.</p>"
    )
  )

  for (tbl in unique(cb$table)) {
    rows <- cb[cb$table == tbl, ]

    val_cells <- vapply(rows$value_labels, function(vl) {
      if (nchar(vl) > 0) {
        items <- .html_escape(strsplit(vl, "; ")[[1]])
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
      .html_escape(rows$variable), .html_escape(rows$variable_label), val_cells
    )

    lines <- c(
      lines,
      paste0("<h2>", .html_escape(tbl), "</h2>"),
      "<table><tr><th>Variable</th><th>Label</th><th>Values</th></tr>",
      row_html,
      "</table>"
    )
  }

  lines <- c(lines, "</body></html>")
  writeLines(lines, file)
  cli::cli_alert_success("Wrote the codebook to {.path {normalizePath(file)}}")

  if (open) utils::browseURL(file)
  invisible(file)
}


.nfhs5_var_topic <- function(variable, table) {
  # Remove the repeat-instance suffix (b6_01 -> b6)
  base_var <- sub("_[0-9]+$", "", variable)
  # The number-range scheme applies only to v-prefixed variables
  is_v <- grepl("^v[0-9]", base_var)
  num <- suppressWarnings(as.integer(gsub("[^0-9]", "", base_var)))
  dplyr::case_when(
    table == "births" ~ "Birth record",
    startsWith(variable, "hw") ~ "Child anthropometry",
    grepl("^s[0-9]", variable) ~ "State-specific module",
    startsWith(variable, "ml") ~ "Malaria",
    grepl("^b[0-9]", base_var) ~ "Reproductive history",
    grepl("^m[0-9]", base_var) ~ "Maternal and child health",
    grepl("^h[0-9]", base_var) ~ "Maternal and child health",
    !is_v ~ "Other",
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
#' Returns one row for each variable, with its label and the topic of its
#' questionnaire section. Use it as the input to a pipeline for text embedding
#' and dimensionality reduction. With the `topic` column, you can give each
#' section a color in an embedding plot. It is not necessary to cluster first.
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
#' # Calculate text embeddings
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
#' # Plot with one color for each questionnaire section
#' manifest |>
#'   dplyr::mutate(x = coords[, 1], y = coords[, 2]) |>
#'   ggplot(aes(x, y, colour = topic, label = variable)) +
#'   geom_point(alpha = 0.6, size = 1.5) +
#'   ggrepel::geom_text_repel(size = 2, max.overlaps = 30) +
#'   theme_nfhs5() +
#'   labs(title = "NFHS-5 variables by questionnaire section", colour = "section")
#'
#' # Examine one section
#' manifest |>
#'   dplyr::filter(topic == "Reproductive history") |>
#'   dplyr::pull(variable_label)
#' ```
#'
#' @param con Connection from [nfhs5_connect()].
#' @param table Table name to use, or `NULL` for all tables.
#' @param include_empty Include the DHS recode slots that India did not field
#'   (labels that start with `na - `, which are 100% missing). Default `FALSE`.
#'
#' @return Tibble with columns `table_name`, `variable`, `variable_label`,
#'   `topic`, `populated`. The `topic` labels are the section headings of the
#'   NFHS-5 Women's Questionnaire (taken from the questionnaire PDF). Marriage
#'   variables are in "Marriage and cohabitation", but they are in the 5xx
#'   variable range. This is the standard DHS recode convention.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' manifest <- nfhs5_var_manifest(con)
#' nfhs5_var_manifest(con, table = "individual")
#' dplyr::count(manifest, topic, sort = TRUE)
#' nfhs5_disconnect(con)
nfhs5_var_manifest <- function(con, table = NULL, include_empty = FALSE) {
  table <- .check_table_arg(table)
  q <- "SELECT table_name, variable, variable_label FROM meta_variable_labels"
  params <- list()
  where <- character()
  if (!is.null(table)) {
    where <- "table_name = ?"
    params <- list(table)
  }
  if (!include_empty) where <- c(where, NA_SLOT_SQL)
  if (length(where)) q <- paste(q, "WHERE", paste(where, collapse = " AND "))
  q <- paste(q, "ORDER BY table_name, variable")
  df <- tibble::as_tibble(.labels_query(con, q, params))
  df$topic <- .nfhs5_var_topic(df$variable, df$table_name)
  df$populated <- !.na_slot(df$variable_label)
  dplyr::select(df, table_name, variable, variable_label, topic, populated)
}
