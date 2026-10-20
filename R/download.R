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
#' user can read this file. Then you do not type them again. The login file
#' is `dhsrc` in `tools::R_user_dir("nfhs5", "config")`. To use a different
#' file, for example `~/.dhsrc`, set `options(nfhs5.dhsrc = "~/.dhsrc")`.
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
#' @seealso [nfhs5_build()]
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
  zips <- sub("FL\\.DTA$", "DT.ZIP", basename(.NFHS5_DTA_RELPATHS[get]))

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
  ok <- file.exists(.nfhs5_find_dta(dest)[tables])
  if (!all(ok)) {
    cli::cli_warn(c(
      "Your DHS project cannot download {.val {tables[!ok]}}.",
      "i" = "Make sure that your project has approval for India 2019-21 (NFHS-5)."
    ))
  }
  typed <- attr(login, "typed")
  if (any(ok) && length(typed) &&
    .nfhs5_yes(sprintf("Save your DHS login in %s? [y/N] ", .nfhs5_dhsrc_path()))) {
    # Also save a project that the login found, then later runs do not look for it
    .nfhs5_save_dhsrc(c(login[typed], if (found_project) list(DHS_PROJECT = project)))
  }
  cli::cli_inform("{sum(ok)} of {length(tables)} table{?s} {?is/are} in {.path {dest}}.")
  invisible(dest)
}

#' Get the DHS login: argument, then environment variable, then login file,
#' then a prompt. The attribute "typed" gives the names of the values from the prompt.
#' @keywords internal
#' @noRd
.nfhs5_dhs_login <- function(email, password, project) {
  rc <- .nfhs5_read_dhsrc()
  pick <- function(arg, key) {
    for (v in list(arg, Sys.getenv(key), rc[[key]])) if (length(v) && nzchar(v)) {
      return(v)
    }
    NULL
  }
  login <- list(
    DHS_EMAIL = pick(email, "DHS_EMAIL"),
    DHS_PASSWORD = pick(password, "DHS_PASSWORD"),
    DHS_PROJECT = pick(project, "DHS_PROJECT")
  )
  typed <- c(DHS_EMAIL = "DHS account email: ", DHS_PASSWORD = "DHS password: ")
  typed <- typed[vapply(login[names(typed)], is.null, logical(1))]
  if (length(typed) && !(interactive() || isatty(stdin()))) {
    rc_path <- .nfhs5_dhsrc_path()
    args <- c(DHS_EMAIL = "email", DHS_PASSWORD = "password")[names(typed)]
    cli::cli_abort(c(
      "Give your DHS login.",
      "i" = "Give {.arg {args}}, set {.envvar {names(typed)}}, or write {?it/them} in {.path {rc_path}}."
    ), class = "nfhs5_login_missing", args = unname(args))
  }
  for (k in names(typed)) login[[k]] <- .nfhs5_ask(typed[[k]], secret = k == "DHS_PASSWORD")
  structure(login, typed = names(typed))
}

.nfhs5_dhsrc_path <- function() {
  path.expand(getOption("nfhs5.dhsrc", file.path(tools::R_user_dir("nfhs5", "config"), "dhsrc")))
}

.nfhs5_yes <- function(prompt) isTRUE(grepl("^[yY]", .nfhs5_ask(prompt)))

.nfhs5_read_dhsrc <- function() {
  path <- .nfhs5_dhsrc_path()
  if (!file.exists(path)) {
    return(list())
  }
  lines <- grep("^[A-Z_]+=", readLines(path, warn = FALSE), value = TRUE)
  as.list(stats::setNames(sub("^[^=]*=", "", lines), sub("=.*", "", lines)))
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
.nfhs5_ask <- function(prompt, secret = FALSE) {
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

# Logs in to the DHS website and returns the name of the only project of
# the account. The login page shows each project as an <option> of a list.
#' @keywords internal
#' @noRd
.nfhs5_dhs_project <- function(email, password) {
  rlang::check_installed("httr", "to find your DHS project.")
  resp <- httr::POST("https://dhsprogram.com/data/dataset_admin/login_main.cfm",
    body = list(UserName = email, UserPass = password, Submitted = 1, UserType = 2)
  )
  projects <- .nfhs5_parse_dhs_projects(httr::content(resp, "text", encoding = "UTF-8"))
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

# The project names in the HTML of the login page. The page shows long
# names cut short with "...". rdhs matches only the first 30 characters.
.nfhs5_parse_dhs_projects <- function(html) {
  opts <- regmatches(html, gregexpr('<option value="[0-9]+"[^>]*>[^<]*', html))[[1]]
  projects <- unique(trimws(sub("\\.\\.\\.$", "", sub(".*>", "", opts))))
  projects[!grepl("select a project", projects, ignore.case = TRUE)]
}
