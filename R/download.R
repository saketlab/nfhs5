#' Download the NFHS-5 Stata files from the DHS Program
#'
#' Downloads the NFHS-5 Stata (DTA) files with the `rdhs` package and
#' unzips them into `dest`. Then you can give `dest` to [nfhs5_build()].
#'
#' The DHS API gives only aggregate indicators. It does not give
#' microdata. Thus, this function uses your DHS Program account: `rdhs`
#' logs in to the DHS website with your email, password and project name.
#' Your project must have approval for the India 2019-21 (NFHS-5) survey.
#'
#' If your account has only one project, you do not have to give its name.
#' If it has more projects, the error message shows their names.
#'
#' @section DHS login:
#' The function gets each value of the login from the first of these
#' sources that has it:
#'
#' 1. the argument (`email`, `password`, `project`),
#' 2. the environment variable (`DHS_EMAIL`, `DHS_PASSWORD`, `DHS_PROJECT`),
#' 3. the login file (refer to below),
#' 4. a prompt, if R runs in an interactive session or in a terminal.
#'
#' If you type the email or the password at the prompt, the function asks
#' if it can save them in the login file after the download. Only your
#' user can read this file. Then you do not type them again. By default,
#' `nfhs1` through `nfhs5` share one login file: `dhsrc` in
#' `tools::R_user_dir("nfhs", "config")`. If that file does not exist, the
#' function also checks the legacy `nfhs5` config directory and `~/.dhsrc`.
#' To use a different file, set `options(nfhs5.dhsrc = "~/.dhsrc")`.
#' The file has one `KEY=value` line for each value, for example
#' `DHS_EMAIL=you@example.org`.
#'
#' `rdhs` writes its configuration, with the password, to a file in the
#' temporary directory of the R session.
#'
#' The DHS terms of use do not permit you to share the files. Each user
#' must download the files with their own account.
#'
#' @param dest Directory for the unzipped DTA files.
#' @param tables Tables to download. Use the names of the tables, for
#'   example `c("individual", "children")`. `NULL` (the default) downloads
#'   all 8 tables.
#' @param email Email address of your DHS account.
#' @param password Password of your DHS account.
#' @param project Name of your approved DHS project, as the DHS website
#'   shows it. The first 30 characters are sufficient. If there is no
#'   project name, the function uses the project of your account.
#' @return The path `dest`, invisibly.
#' @seealso [nfhs5_build()], [nfhs5_setup()], [nfhs5_status()]
#' @examples
#' \dontrun{
#' dta <- nfhs5_download("~/data/nfhs5_dta")
#' nfhs5_build(dta, "~/data/nfhs5")
#' }
#' @export
nfhs5_download <- function(dest, tables = NULL, email = NULL, password = NULL, project = NULL) {
  rlang::check_installed("rdhs", "to download the NFHS-5 files.")
  tables <- tables %||% names(.NFHS5_DTA_RELPATHS)
  tables <- rlang::arg_match(tables, names(.NFHS5_DTA_RELPATHS), multiple = TRUE)
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  dest <- normalizePath(dest)
  # Do not download again the tables that are already in dest
  get <- tables[!file.exists(.nfhs5_find_dta(dest)[tables])]
  if (length(get) == 0) {
    cli::cli_inform("All {length(tables)} table{?s} {?is/are} already in {.path {dest}}.")
    return(invisible(dest))
  }
  login <- .nfhs5_dhs_login(email, password, project)
  found_project <- is.null(login$DHS_PROJECT)
  project <- login$DHS_PROJECT %||% .nfhs5_dhs_project(login$DHS_EMAIL, login$DHS_PASSWORD)

  # DHS file names: "IAIR7EFL.DTA" is in the zip file "IAIR7EDT.ZIP"
  zips <- sub("FL\\.DTA$", "DT.ZIP", basename(.NFHS5_DTA_RELPATHS[get]), ignore.case = TRUE)

  # The large files need more time than the R default of 60 seconds
  rlang::local_options(timeout = max(3600, getOption("timeout")))
  # rdhs reads the password from RDHS_USER_PASS
  old_pass <- Sys.getenv("RDHS_USER_PASS", NA)
  Sys.setenv(RDHS_USER_PASS = login$DHS_PASSWORD)
  on.exit(if (is.na(old_pass)) Sys.unsetenv("RDHS_USER_PASS") else Sys.setenv(RDHS_USER_PASS = old_pass), add = TRUE)

  # A config file in tempdir() keeps the password out of the project, and
  # rdhs does not ask for permission to write to the user directory.
  # rdhs also adds the config to a .gitignore in the working directory.
  rdhs_dir <- file.path(tempdir(), "rdhs")
  dir.create(rdhs_dir, showWarnings = FALSE)
  config <- file.path(rdhs_dir, "rdhs.json")
  file.create(config)
  on.exit(unlink(config), add = TRUE)
  owd <- setwd(rdhs_dir)
  on.exit(setwd(owd), add = TRUE)
  rdhs::set_rdhs_config(
    email = login$DHS_EMAIL, project = project, cache_path = rdhs_dir,
    config_path = config, global = FALSE, verbose_setup = FALSE
  )
  # clear_cache: the zips are deleted after unzip, thus do not use old paths
  paths <- rdhs::get_datasets(zips,
    download_option = "zip",
    output_dir_root = rdhs_dir, clear_cache = TRUE
  )

  for (p in Filter(file.exists, unlist(paths))) {
    utils::unzip(p, exdir = dest)
    unlink(p)
  }
  ok <- stats::setNames(file.exists(.nfhs5_find_dta(dest)[tables]), tables)
  if (!all(ok)) {
    cli::cli_warn(c(
      "Your DHS project cannot download {.val {tables[!ok]}}.",
      "i" = "Make sure that your project has approval for India 2019-21 (NFHS-5)."
    ))
  }
  typed <- attr(login, "typed")
  if (any(ok[get]) && length(typed) && .nfhs5_can_prompt() &&
    .nfhs5_yes(sprintf("Save your DHS login in %s? [y/N] ", .nfhs5_dhsrc_path()))) {
    # Also save a project that the login found, then later runs do not look for it
    .nfhs5_save_dhsrc(c(login[typed], if (found_project) list(DHS_PROJECT = project)))
  }
  cli::cli_inform("{sum(ok)} of {length(tables)} table{?s} {?is/are} in {.path {dest}}.")
  invisible(dest)
}


#' Configure your shared DHS Program login file inside R
#'
#' Interactive helper that saves your DHS Program credentials (`DHS_EMAIL`,
#' `DHS_PASSWORD`, and optional `DHS_PROJECT`) to the shared `dhsrc` file
#' (`tools::R_user_dir("nfhs", "config")/dhsrc`) with user-only permissions
#' (`chmod 600`). `nfhs1` through `nfhs5` share this file, so you run this once.
#'
#' In an interactive session, the function prompts for each omitted argument.
#' The password is read with `getPass::getPass()`, so it does not appear in the
#' console or the R history. When `verify = TRUE` and `project` is omitted, the
#' function logs in to the DHS Program and selects your project. If you have
#' more than one approved project, it shows a numbered menu.
#'
#' @param email Optional DHS account email. Prompted interactively if `NULL`.
#' @param password Optional DHS account password. Prompted with hidden input
#'   via `getPass::getPass()` if `NULL`.
#' @param project Optional DHS project name (the first 30 characters suffice).
#'   If `NULL` and `verify = TRUE`, fetched from your DHS account.
#' @param verify If `TRUE` (default) and `httr` is installed, verify the email
#'   and password against the DHS Program login page and discover available
#'   projects before saving. Set `FALSE` to save without making a network call.
#' @param overwrite If `TRUE` (default), update an existing `dhsrc` file. Set
#'   `FALSE` to abort if a `dhsrc` file already exists.
#' @return The path to the saved `dhsrc` file, invisibly. Never returns the
#'   password.
#' @seealso [nfhs5_download()], [nfhs5_setup()], [nfhs5_state()]
#' @examples
#' \dontrun{
#' # Interactive guided setup inside R (no terminal needed)
#' setup_dhsrc()
#'
#' # Then download and build any NFHS round
#' nfhs5_setup("~/data/nfhs5_dta", "~/data/nfhs5")
#' }
#' @export
setup_dhsrc <- function(email = NULL,
                        password = NULL,
                        project = NULL,
                        verify = TRUE,
                        overwrite = TRUE) {
  path <- .nfhs5_dhsrc_path()
  if (file.exists(path) && !isTRUE(overwrite)) {
    cli::cli_abort(c(
      "x" = "DHS login file already exists at {.path {path}}.",
      "i" = "Pass {.code overwrite = TRUE} to update it."
    ))
  }
  existing <- .nfhs5_read_dhsrc()

  if (is.null(email)) {
    cur_email <- existing$DHS_EMAIL %||% ""
    prompt <- if (nzchar(cur_email)) {
      sprintf("DHS account email [%s]: ", cur_email)
    } else {
      "DHS account email: "
    }
    ans <- trimws(.nfhs5_ask(prompt, arg = "email"))
    email <- if (nzchar(ans)) ans else cur_email
  }
  if (!.is_scalar_string(email)) {
    cli::cli_abort("{.arg email} must be a non-empty string.", class = "nfhs5_login_missing", args = "email")
  }

  if (is.null(password)) {
    ans <- .nfhs5_ask("DHS password (hidden): ", secret = TRUE, arg = "password")
    password <- if (nzchar(ans)) ans else (existing$DHS_PASSWORD %||% "")
  }
  if (!.is_scalar_string(password)) {
    cli::cli_abort("{.arg password} must be a non-empty string.", class = "nfhs5_login_missing", args = "password")
  }

  if (isTRUE(verify) && requireNamespace("httr", quietly = TRUE)) {
    cli::cli_inform("Verifying DHS login and fetching approved projects...")
    projects <- .nfhs5_fetch_dhs_projects(email, password)
    if (!length(projects)) {
      cli::cli_abort(c(
        "x" = "DHS login failed, or your account has no approved projects.",
        "i" = "Check your email/password, or pass {.code verify = FALSE} to save without verifying."
      ))
    }
    cli::cli_alert_success("DHS login verified ({length(projects)} project{?s} found).")
    if (is.null(project)) {
      if (length(projects) == 1L) {
        project <- projects[[1L]]
        cli::cli_inform("Selected DHS project: {.val {project}}.")
      } else if (.nfhs5_can_prompt()) {
        cli::cli_inform("Approved DHS projects on your account:")
        for (i in seq_along(projects)) {
          cli::cat_line(sprintf("  %d. %s", i, projects[[i]]))
        }
        sel <- trimws(.nfhs5_ask(sprintf("Select project number [1-%d] (or press Enter to skip): ", length(projects))))
        if (nzchar(sel)) {
          idx <- suppressWarnings(as.integer(sel))
          if (is.na(idx) || idx < 1L || idx > length(projects)) {
            cli::cli_abort("Selection {.val {sel}} must be a number between 1 and {length(projects)}.")
          }
          project <- projects[[idx]]
        }
      } else {
        cli::cli_warn(c(
          "Your DHS account has {length(projects)} projects; saving email and password without {.envvar DHS_PROJECT}.",
          "i" = "Re-run with {.arg project} set to one of: {.val {projects}}."
        ))
      }
    }
  } else if (is.null(project) && .nfhs5_can_prompt()) {
    cur_proj <- existing$DHS_PROJECT %||% ""
    prompt <- if (nzchar(cur_proj)) {
      sprintf("DHS project name [%s] (Enter to keep): ", cur_proj)
    } else {
      "DHS project name (optional, press Enter to auto-detect): "
    }
    ans <- trimws(.nfhs5_ask(prompt, secret = FALSE))
    project <- if (nzchar(ans)) ans else if (nzchar(cur_proj)) cur_proj else NULL
  }

  values <- list(DHS_EMAIL = email, DHS_PASSWORD = password)
  if (!is.null(project) && nzchar(project)) {
    values$DHS_PROJECT <- project
  }
  .nfhs5_save_dhsrc(values)
  cli::cli_alert_info("Shared across {.pkg nfhs1} through {.pkg nfhs5}. Next: run {.code nfhs5_setup(\"~/data/nfhs5_dta\", \"~/data/nfhs5\")}.")
  invisible(path)
}


#' Download and build NFHS-5 microdata in one step
#'
#' Runs [nfhs5_download()] to fetch the Stata DTA files from the DHS Program,
#' then calls [nfhs5_build()] to convert them to Parquet files and
#' `labels.duckdb`. After this step, connect with `nfhs5_connect(output_dir)`.
#'
#' @param dta_dir Directory for the unzipped Stata DTA files.
#' @param output_dir Directory for the built Parquet files and `labels.duckdb`.
#' @param tables Optional character vector of table names to download and build.
#'   `NULL` (the default) processes all 8 tables.
#' @param email,password,project DHS Program login credentials. Refer to
#'   [nfhs5_download()] for environment variables and login file options.
#' @param ... Additional arguments passed to [nfhs5_build()] (for example
#'   `tagged_na`, `max_memory`, `skip_errors`).
#' @return The normalized path `output_dir`, invisibly.
#' @seealso [nfhs5_download()], [nfhs5_build()], [nfhs5_status()]
#' @examples
#' \dontrun{
#' nfhs5_setup("~/data/nfhs5_dta", "~/data/nfhs5")
#' con <- nfhs5_connect("~/data/nfhs5")
#' }
#' @export
nfhs5_setup <- function(dta_dir, output_dir, tables = NULL,
                        email = NULL, password = NULL, project = NULL, ...) {
  nfhs5_download(dta_dir, tables = tables, email = email, password = password, project = project)
  raw_st <- .nfhs5_raw_state(dta_dir)
  want <- tables %||% names(.NFHS5_DTA_RELPATHS)
  missing_dl <- setdiff(want, raw_st$found_tables)
  if (!length(raw_st$found_tables)) {
    cli::cli_abort(c(
      "x" = "No NFHS-5 DTA files were downloaded into {.path {dta_dir}} (state: {.val raw_missing}).",
      "i" = "Verify that your DHS project is approved for India 2019-21 (NFHS-5)."
    ), class = "nfhs5_raw_missing")
  }
  if (!is.null(tables) && length(missing_dl)) {
    cli::cli_abort(c(
      "x" = "Download finished in {.val raw_partial} state; missing requested table{?s}: {.val {missing_dl}}.",
      "i" = "Build the available table{?s} directly with {.code nfhs5_build(\"{dta_dir}\", \"{output_dir}\", tables = {deparse(intersect(want, raw_st$found_tables))})}."
    ), class = "nfhs5_raw_partial")
  }
  nfhs5_build(dta_dir, output_dir, tables = tables, ...)
  invisible(normalizePath(output_dir, mustWork = FALSE))
}


#' Inspect a built NFHS-5 data directory
#'
#' Reports which NFHS-5 tables are built in `data_dir`, their row and column
#' counts, Parquet file sizes, and whether variable labels are available.
#'
#' @param data_dir Directory created by [nfhs5_build()]. Defaults to
#'   `getOption("nfhs5.data_dir")`.
#' @param quiet If `TRUE`, suppress console summary output. Default `FALSE`.
#' @return Tibble with columns `table`, `rows`, `cols`, `size_mb`, `has_labels`.
#' @seealso [nfhs5_build()], [nfhs5_connect()]
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' nfhs5_status()
#' @export
nfhs5_status <- function(data_dir = getOption("nfhs5.data_dir"), quiet = FALSE) {
  st <- .nfhs5_built_state(data_dir)
  if (!length(st$tables)) {
    cli::cli_abort("No Parquet files in {.path {data_dir}}. Run {.fn nfhs5_build} first.")
  }
  tbls <- st$tables
  pq <- file.path(st$dir, paste0(tbls, ".parquet"))
  # Parquet metadata gives rows and columns without planning the wide views
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  meta <- function(sql, f) DBI::dbGetQuery(con, sprintf(sql, DBI::dbQuoteString(con, f)))[[1]][[1]]
  out <- tibble::tibble(
    table = tbls,
    rows = vapply(pq, function(f) as.numeric(meta("SELECT num_rows FROM parquet_file_metadata(%s)", f)), numeric(1), USE.NAMES = FALSE),
    cols = vapply(pq, function(f) as.integer(meta("SELECT count(*) - 1 FROM parquet_schema(%s)", f)), integer(1), USE.NAMES = FALSE),
    size_mb = round(as.numeric(file.size(pq)) / 2^20, 2),
    has_labels = st$labels_ok & !tbls %in% st$uncommitted_tables
  )
  if (!quiet) {
    cli::cli_h2("NFHS-5 tables in {.path {normalizePath(data_dir)}}")
    w <- max(c(nchar(tbls), 5L))
    cli::cat_line(cli::style_bold(sprintf("  %-*s %12s %8s %10s", w, "table", "rows", "cols", "MB")))
    cli::cat_rule(width = w + 36)
    for (i in seq_len(nrow(out))) {
      cli::cat_line(sprintf(
        "  %s %12s %8d %10.2f",
        cli::col_cyan(formatC(out$table[i], width = -w)),
        format(out$rows[i], big.mark = ","),
        out$cols[i],
        out$size_mb[i]
      ))
    }
    if (length(st$missing_tables)) {
      cli::cli_inform(c("i" = "Not built in this folder: {.val {st$missing_tables}}."))
    }
  }
  out
}


.NFHS5_QUESTIONNAIRE_URLS <- tibble::tibble(
  form = c("questionnaires_vol2", "report_vol1", "factsheet", "recode_manual"),
  category = c("questionnaire", "reference", "reference", "reference"),
  filename = c(
    "NFHS5_FR375_Vol2_Questionnaires.pdf",
    "NFHS5_FR375_Vol1_Report.pdf",
    "NFHS5_India_National_Fact_Sheet.pdf",
    "DHS7_Recode_Manual.pdf"
  ),
  description = c(
    "NFHS-5 National Report Volume II (Appendix G contains Household, Woman, Man, Biomarker and Fieldworker questionnaires)",
    "NFHS-5 National Report Volume I (methodology and main findings)",
    "NFHS-5 India National Fact Sheet (OF43)",
    "DHS-7 Recode Manual (variable definitions across recode files)"
  ),
  url = c(
    "https://dhsprogram.com/pubs/pdf/FR375/FR375_II.pdf",
    "https://dhsprogram.com/pubs/pdf/FR375/FR375.pdf",
    "https://dhsprogram.com/pubs/pdf/OF43/India_National_Fact_Sheet.pdf",
    "https://www.dhsprogram.com/pubs/pdf/DHSG4/Recode7_DHS_10Sep2018_DHSG4.pdf"
  ),
  source = c("DHS Program", "DHS Program", "DHS Program", "DHS Program")
)


#' Official public URLs for NFHS-5 questionnaires and documentation
#'
#' Lists open-access PDF documents for NFHS-5 (no DHS login required). Use
#' [nfhs5_download_questionnaires()] to download them locally, or
#' [nfhs5_questions()] to search the bundled verbatim question text offline.
#'
#' @return Tibble with columns `form`, `category`, `filename`, `description`,
#'   `url`, `source`.
#' @seealso [nfhs5_download_questionnaires()], [nfhs5_questions()]
#' @examples
#' nfhs5_questionnaire_urls()
#' @export
nfhs5_questionnaire_urls <- function() {
  .NFHS5_QUESTIONNAIRE_URLS
}


#' Download official NFHS-5 questionnaire and reference PDFs
#'
#' Downloads the public NFHS-5 questionnaire PDFs (and optionally the national
#' report, fact sheet, or DHS recode manual) into `dest`. These documents are
#' publicly available from the DHS Program without a login.
#'
#' @param dest Directory where PDF files are saved. Created if needed.
#' @param forms Character vector of `form` names from
#'   [nfhs5_questionnaire_urls()], or `"all"` for all documents. Default `NULL`
#'   downloads only `category == "questionnaire"` PDFs.
#' @param overwrite If `TRUE`, re-download files that already exist. Default
#'   `FALSE`.
#' @return Tibble with columns `form`, `path`, `downloaded`, `size_mb`,
#'   invisibly.
#' @seealso [nfhs5_questionnaire_urls()], [nfhs5_questions()]
#' @examples
#' \dontrun{
#' nfhs5_download_questionnaires("~/docs/nfhs5")
#' nfhs5_download_questionnaires("~/docs/nfhs5", forms = c("questionnaires_vol2", "factsheet"))
#' }
#' @export
nfhs5_download_questionnaires <- function(dest, forms = NULL, overwrite = FALSE) {
  catalog <- nfhs5_questionnaire_urls()
  if (is.null(forms)) {
    selected <- catalog[catalog$category == "questionnaire", , drop = FALSE]
  } else if (identical(forms, "all")) {
    selected <- catalog
  } else {
    forms <- rlang::arg_match(forms, catalog$form, multiple = TRUE)
    selected <- catalog[match(forms, catalog$form), , drop = FALSE]
  }
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  dest <- normalizePath(dest)
  rlang::local_options(timeout = max(600, getOption("timeout")))

  paths <- file.path(dest, selected$filename)
  downloaded <- logical(nrow(selected))
  for (i in seq_len(nrow(selected))) {
    if (file.exists(paths[i]) && !overwrite) {
      cli::cli_inform("Skipping {.val {selected$form[i]}} (already at {.path {paths[i]}}).")
      next
    }
    cli::cli_inform("Downloading {.val {selected$form[i]}} from {.url {selected$url[i]}}...")
    tmp <- paste0(paths[i], ".tmp")
    status <- tryCatch(
      utils::download.file(selected$url[i], tmp, mode = "wb", quiet = TRUE),
      error = function(e) {
        unlink(tmp)
        cli::cli_abort("Download failed for {.val {selected$form[i]}}: {conditionMessage(e)}")
      }
    )
    if (!identical(as.integer(status), 0L) || !file.exists(tmp) || file.size(tmp) == 0) {
      unlink(tmp)
      cli::cli_abort("Download failed for {.val {selected$form[i]}} from {.url {selected$url[i]}}.")
    }
    file.rename(tmp, paths[i])
    downloaded[i] <- TRUE
  }
  out <- tibble::tibble(
    form = selected$form,
    path = paths,
    downloaded = downloaded,
    size_mb = round(as.numeric(file.size(paths)) / 2^20, 2)
  )
  cli::cli_inform("{sum(file.exists(paths))} of {nrow(selected)} document{?s} ready in {.path {dest}}.")
  invisible(out)
}


#' Download the official NFHS-5 India National Fact Sheet PDF
#'
#' Downloads the public NFHS-5 (2019-21) India National Fact Sheet PDF (DHS
#' publication OF43) into `dest` without requiring a DHS login. Use
#' [nfhs5_factsheet()] to reproduce the indicators from NFHS-5 microdata.
#'
#' @param dest Directory where the PDF file is saved. Created if needed.
#' @param overwrite If `TRUE`, re-download the PDF even if it already exists.
#'   Default `FALSE`.
#' @return Tibble with columns `form`, `path`, `downloaded`, `size_mb`,
#'   invisibly.
#' @seealso [nfhs5_download_questionnaires()], [nfhs5_factsheet()],
#'   [nfhs5_factsheet_indicators()]
#' @examples
#' \dontrun{
#' nfhs5_download_factsheet("~/docs/nfhs5")
#' }
#' @export
nfhs5_download_factsheet <- function(dest, overwrite = FALSE) {
  nfhs5_download_questionnaires(dest, forms = "factsheet", overwrite = overwrite)
}


#' Get the DHS login: argument, then environment variable, then login file,
#' then a prompt. The attribute "typed" gives the names of the values from the prompt.
#' @keywords internal
#' @noRd
.nfhs5_dhs_login <- function(email, password, project) {
  rc <- .nfhs5_read_dhsrc()
  login <- list(
    DHS_EMAIL = .nfhs5_login_value("DHS_EMAIL", rc, email),
    DHS_PASSWORD = .nfhs5_login_value("DHS_PASSWORD", rc, password),
    DHS_PROJECT = .nfhs5_login_value("DHS_PROJECT", rc, project)
  )
  typed <- c(DHS_EMAIL = "DHS account email: ", DHS_PASSWORD = "DHS password: ")
  typed <- typed[vapply(login[names(typed)], is.null, logical(1))]
  args <- c(DHS_EMAIL = "email", DHS_PASSWORD = "password")[names(typed)]
  if (length(typed) && !.nfhs5_can_prompt()) {
    rc_path <- .nfhs5_dhsrc_path()
    cli::cli_abort(c(
      "Give your DHS login.",
      "i" = "Give {.arg {args}}, set {.envvar {names(typed)}}, or write {?it/them} in {.path {rc_path}}."
    ), class = "nfhs5_login_missing", args = unname(args))
  }
  for (k in names(typed)) login[[k]] <- .nfhs5_ask(typed[[k]], secret = k == "DHS_PASSWORD", arg = args[[k]])
  structure(login, typed = names(typed))
}

.nfhs5_dhsrc_path <- function() .nfhs5_dhsrc_candidates()[[1]]

.nfhs5_dhsrc_candidates <- function() {
  opt <- getOption("nfhs5.dhsrc", NULL)
  if (!is.null(opt)) {
    return(path.expand(opt))
  }
  unique(path.expand(c(
    file.path(tools::R_user_dir("nfhs", "config"), "dhsrc"),
    file.path(tools::R_user_dir("nfhs5", "config"), "dhsrc"),
    "~/.dhsrc"
  )))
}

.nfhs5_yes <- function(prompt) isTRUE(grepl("^[yY]", .nfhs5_ask(prompt)))

.nfhs5_read_dhsrc <- function() {
  paths <- .nfhs5_dhsrc_candidates()
  hit <- paths[file.exists(paths)]
  if (!length(hit)) {
    return(list())
  }
  lines <- grep("^[A-Z_]+=", readLines(hit[[1]], warn = FALSE), value = TRUE)
  structure(as.list(stats::setNames(sub("^[^=]*=", "", lines), sub("=.*", "", lines))), path = hit[[1]])
}

# first non-empty value of the argument, the environment variable and the login file
.nfhs5_login_value <- function(key, rc, arg = NULL) {
  for (v in list(arg, Sys.getenv(key), rc[[key]])) {
    if (length(v) && nzchar(v)) {
      return(v)
    }
  }
  NULL
}

# Adds or replaces the values in the login file. Only the user can read it.
.nfhs5_save_dhsrc <- function(values) {
  path <- .nfhs5_dhsrc_path()
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  rc <- utils::modifyList(.nfhs5_read_dhsrc(), values)
  file.create(path)
  Sys.chmod(path, "600")
  writeLines(paste0(names(rc), "=", unlist(rc)), path)
  cli::cli_inform("Saved your DHS login in {.path {path}}.")
}

# getPass hides the password in R and in a terminal. readline() does not
# operate in Rscript, thus read the terminal directly for other values.
# arg names the argument that replaces the prompt; a session without a user stops here
.nfhs5_ask <- function(prompt, secret = FALSE, arg = "the value") {
  if (!.nfhs5_can_prompt()) {
    cli::cli_abort(c(
      "x" = "Cannot ask for {.arg {arg}}: no one can type in this R session.",
      "i" = "Give {.arg {arg}} as an argument, or run the function in an interactive R session."
    ), class = "nfhs5_login_missing", args = arg, call = rlang::caller_env())
  }
  if (secret) {
    rlang::check_installed("getPass", "to type the DHS password.")
    return(getPass::getPass(prompt) %||% "")
  }
  if (interactive()) {
    return(readline(prompt))
  }
  cat(prompt, file = stderr())
  con <- file("stdin")
  on.exit(close(con), add = TRUE)
  readLines(con, n = 1)
}

.nfhs5_fetch_dhs_projects <- function(email, password) {
  rlang::check_installed("httr", "to find your DHS project.")
  resp <- httr::POST("https://dhsprogram.com/data/dataset_admin/login_main.cfm",
    body = list(UserName = email, UserPass = password, Submitted = 1, UserType = 2)
  )
  .nfhs5_parse_dhs_projects(httr::content(resp, "text", encoding = "UTF-8"))
}

# Logs in to the DHS website and returns the name of the only project of
# the account. The login page shows each project as an <option> of a list.
#' @keywords internal
#' @noRd
.nfhs5_dhs_project <- function(email, password) {
  projects <- .nfhs5_fetch_dhs_projects(email, password)
  if (length(projects) == 0) {
    cli::cli_abort(c(
      "The DHS login failed, or your account has no projects.",
      "i" = "Examine your email and password."
    ))
  }
  if (length(projects) > 1) {
    cli::cli_abort(c(
      "Your DHS account has {length(projects)} projects. Select one with {.arg project} or {.envvar DHS_PROJECT}:",
      rlang::set_names(projects, "*")
    ))
  }
  cli::cli_inform("DHS project: {.val {projects}}.")
  projects
}

.nfhs5_unescape_html <- function(x) {
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&#39;|&apos;", "'", x)
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  gsub("&amp;", "&", x, fixed = TRUE)
}

# The project names in the HTML of the login page. The page shows long
# names cut short with "...". rdhs matches only the first 30 characters.
.nfhs5_parse_dhs_projects <- function(html) {
  opts <- regmatches(html, gregexpr('<option value="[0-9]+"[^>]*>[^<]*', html))[[1]]
  projects <- unique(trimws(sub("\\.\\.\\.$", "", .nfhs5_unescape_html(sub(".*>", "", opts)))))
  projects[!grepl("select a project", projects, ignore.case = TRUE)]
}
