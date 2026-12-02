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
#' The tool has these commands: `download`, `build`, `setup`, `status` and
#' `questionnaires`. For the full list of commands and options, type
#' `nfhs5 help`.
#'
#' @param dir Directory for the launcher, for example `"~/.local/bin"`.
#'   The function makes the directory if it does not exist.
#' @param overwrite If `TRUE`, the function replaces a launcher that is
#'   already in `dir`.
#' @return The path of the launcher, invisibly.
#' @seealso [nfhs5_download()], [nfhs5_build()]
#' @examples
#' \dontrun{
#' nfhs5_install_cli("~/.local/bin")
#' }
#' @export
nfhs5_install_cli <- function(dir, overwrite = FALSE) {
  script <- system.file("bin", "nfhs5", package = "nfhs5", mustWork = TRUE)
  rscript <- file.path(R.home("bin"), "Rscript")
  windows <- .Platform$OS.type == "windows"
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  dir <- normalizePath(dir)
  path <- file.path(dir, if (windows) "nfhs5.cmd" else "nfhs5")
  if (file.exists(path) && !overwrite) {
    cli::cli_abort("{.path {path}} exists. Use {.code overwrite = TRUE} to replace it.")
  }
  if (windows) {
    writeLines(sprintf('@"%s.exe" "%s" %%*', rscript, script), path)
  } else {
    writeLines(c("#!/bin/sh", sprintf('exec "%s" "%s" "$@"', rscript, script)), path)
    Sys.chmod(path, "755")
  }
  cli::cli_inform("Installed {.path {path}}.")
  on_path <- normalizePath(strsplit(Sys.getenv("PATH"), .Platform$path.sep)[[1]], mustWork = FALSE)
  if (!dir %in% on_path) {
    cli::cli_inform(c("!" = "{.path {dir}} is not on your {.envvar PATH}. Add it, then open a new terminal."))
  }
  invisible(path)
}
