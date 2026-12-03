library(DBI)
library(duckdb)

# CRAN permits a maximum of two cores
withr::local_options(nfhs5.threads = 1L, arrow.use_threads = FALSE, .local_envir = teardown_env())
if (requireNamespace("arrow", quietly = TRUE)) arrow::set_cpu_count(1)

.skip_build_deps <- function() {
  skip_if_not_installed("haven")
  skip_if_not_installed("arrow")
}


.write_births_dta <- function(dir, df) {
  dir.create(file.path(dir, "Births"), recursive = TRUE, showWarnings = FALSE)
  haven::write_dta(df, file.path(dir, "Births", "IABR7EFL.DTA"))
}


# dummy v000-v006 for the EXCLUDE clause in NFHS5_JOINS
.nfhs5_dummy_id_cols <- function(n) {
  tibble::tibble(
    v000 = "IA7", v001 = 1L, v002 = 1L, v003 = 1L, v004 = 1L, v006 = 1L
  )[rep(1, n), ]
}


# minimal hand-written connection
# a wrapper must pass its own parent.frame() as .local_envir, or cleanup runs when the wrapper returns
.nfhs5_bare_con <- function(select_sql, var_labels = NULL, val_labels = NULL,
                            .local_envir = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = .local_envir)
  con0 <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  DBI::dbExecute(con0, sprintf(
    "COPY (%s) TO '%s' (FORMAT PARQUET)", select_sql, file.path(dir, "individual.parquet")
  ))
  DBI::dbDisconnect(con0, shutdown = TRUE)

  if (!is.null(var_labels)) {
    labcon <- DBI::dbConnect(duckdb::duckdb(), dbdir = file.path(dir, "labels.duckdb"))
    DBI::dbExecute(labcon, "CREATE TABLE meta_variable_labels (table_name VARCHAR, variable VARCHAR, variable_label VARCHAR)")
    DBI::dbExecute(labcon, "CREATE TABLE meta_value_labels (table_name VARCHAR, variable VARCHAR, value DOUBLE, label VARCHAR)")
    DBI::dbAppendTable(labcon, "meta_variable_labels", var_labels)
    if (!is.null(val_labels)) DBI::dbAppendTable(labcon, "meta_value_labels", val_labels)
    DBI::dbDisconnect(labcon, shutdown = TRUE)
  }

  con <- suppressWarnings(nfhs5_connect(dir))
  withr::defer(nfhs5_disconnect(con), envir = .local_envir)
  con
}


# built once per run; tests only read it
.fixture_cache <- new.env(parent = emptyenv())

# real Parquet and labels.duckdb from synthetic DTA files
.nfhs5_test_fixture <- function(.local_envir = parent.frame()) {
  .skip_build_deps()
  if (is.null(.fixture_cache$out)) .fixture_cache$out <- .nfhs5_build_fixture()
  con <- suppressMessages(nfhs5_connect(.fixture_cache$out))
  withr::defer(nfhs5_disconnect(con), envir = .local_envir)
  con
}

.nfhs5_build_fixture <- function() {
  root <- withr::local_tempdir()
  out <- withr::local_tempdir(.local_envir = teardown_env())
  dir.create(file.path(root, "Individual"), recursive = TRUE)
  dir.create(file.path(root, "Births"), recursive = TRUE)
  dir.create(file.path(root, "Children"), recursive = TRUE)

  n <- 20L
  individual <- dplyr::bind_cols(
    tibble::tibble(caseid = sprintf("case%02d", 1:n)),
    .nfhs5_dummy_id_cols(n),
    tibble::tibble(
      v024 = haven::labelled(
        rep(c(1L, 2L), n / 2),
        c(`Andhra Pradesh` = 1, Assam = 2),
        label = "State"
      ),
      v025 = haven::labelled(rep(c(1L, 2L), n / 2), c(Urban = 1, Rural = 2), label = "Residence"),
      v190 = rep(1:5, length.out = n),
      v005 = rep(1000000L, n),
      v021 = rep(1:4, length.out = n),
      v022 = rep(1:2, length.out = n),
      v457 = haven::labelled(
        rep(c(1L, 2L, 3L, 4L), length.out = n),
        c(Severe = 1, Moderate = 2, Mild = 3, `Not anaemic` = 4),
        label = "Anaemia level"
      ),
      sdist = rep(101:104, length.out = n)
    )
  )
  haven::write_dta(individual, file.path(root, "Individual", "IAIR7EFL.DTA"))

  births <- dplyr::bind_cols(
    tibble::tibble(caseid = rep(sprintf("case%02d", 1:n), each = 2)),
    .nfhs5_dummy_id_cols(n * 2),
    tibble::tibble(
      v005 = 999999L,
      bord = rep(1:2, n),
      b4 = haven::labelled(rep(c(1L, 2L), n), c(Male = 1, Female = 2), label = "Sex of child"),
      b3 = rep(1400:1401, n),
      b5 = haven::labelled(rep(c(1L, 0L), n), c(Yes = 1, No = 0), label = "Child alive"),
      v024 = rep(individual$v024, each = 2),
      sdist = rep(individual$sdist, each = 2)
    )
  )
  haven::write_dta(births, file.path(root, "Births", "IABR7EFL.DTA"))

  children <- dplyr::bind_cols(
    tibble::tibble(caseid = sprintf("case%02d", 1:n)),
    .nfhs5_dummy_id_cols(n),
    tibble::tibble(v005 = 999999L, hw5 = rep(c(-250L, -150L, -50L, 50L), length.out = n))
  )
  haven::write_dta(children, file.path(root, "Children", "IAKR7EFL.DTA"))

  suppressMessages(nfhs5_build(root, out, tables = c("individual", "births", "children")))
  out
}
