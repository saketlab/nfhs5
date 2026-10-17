test_that("nfhs5_build rejects non-finite chunk_bytes instead of producing NA chunk sizes", {
  root <- withr::local_tempdir()
  out <- withr::local_tempdir()
  expect_error(nfhs5_build(root, out, tables = "births", chunk_bytes = Inf), "chunk_bytes")
  expect_error(nfhs5_build(root, out, tables = "births", chunk_bytes = NaN), "chunk_bytes")
})

test_that("tagged_na = 'drop' removes the orphaned NULL-keyed label row, not just the tag", {
  .skip_build_deps()
  root <- withr::local_tempdir()
  out <- withr::local_tempdir()
  .write_births_dta(root, tibble::tibble(
    caseid = as.character(1:3),
    status = haven::labelled(
      c(1, haven::tagged_na("a"), 2),
      c(yes = 1, refusal = haven::tagged_na("a"), no = 2)
    )
  ))
  suppressMessages(nfhs5_build(root, out, tables = "births", tagged_na = "drop"))

  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = file.path(out, "labels.duckdb"), read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  labs <- DBI::dbGetQuery(con, "SELECT * FROM meta_value_labels WHERE variable = 'status'")
  expect_equal(nrow(labs), 2)
  expect_false("refusal" %in% labs$label)

  p <- arrow::read_parquet(file.path(out, "births.parquet"))
  expect_equal(nrow(p), 3)
})

test_that("skip_errors = TRUE also skips a missing DTA file, not just a corrupt one", {
  .skip_build_deps()
  root <- withr::local_tempdir()
  out <- withr::local_tempdir()
  .write_births_dta(root, tibble::tibble(caseid = as.character(1:3), bord = 1:3))
  # The test does not write the individual DTA. The file is missing, not corrupt

  # One warning for the skipped table, and one warning for the build summary
  w <- capture_warnings(nfhs5_build(root, out, tables = c("births", "individual"), skip_errors = TRUE))
  expect_match(w, "individual", all = FALSE)
  expect_true(file.exists(file.path(out, "births.parquet")))
  expect_false(file.exists(file.path(out, "individual.parquet")))
})

test_that("nfhs5_build round-trips data and labels across multiple chunks", {
  .skip_build_deps()
  root <- withr::local_tempdir()
  out <- withr::local_tempdir()
  .write_births_dta(root, tibble::tibble(
    caseid = as.character(1:10),
    bord = 1:10,
    b4 = haven::labelled(rep(c(1L, 2L), 5), c(Male = 1, Female = 2), label = "Sex")
  ))

  suppressMessages(nfhs5_build(root, out, tables = "births", chunk_size = 3L))

  p <- arrow::read_parquet(file.path(out, "births.parquet"))
  expect_equal(nrow(p), 10)
  expect_equal(sort(p$caseid), sort(as.character(1:10)))

  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = file.path(out, "labels.duckdb"), read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  labs <- DBI::dbGetQuery(con, "SELECT value, label FROM meta_value_labels WHERE variable = 'b4' ORDER BY value")
  expect_equal(labs$label, c("Male", "Female"))
})

test_that("nfhs5_build aborts and lists every missing DTA file", {
  root <- withr::local_tempdir()
  out <- withr::local_tempdir()
  err <- tryCatch(
    nfhs5_build(root, out, tables = c("births", "individual")),
    error = function(e) e
  )
  expect_s3_class(err, "error")
  expect_match(conditionMessage(err), "IABR7EFL.DTA")
  expect_match(conditionMessage(err), "IAIR7EFL.DTA")
})

test_that("a failed rebuild never leaves mismatched Parquet and labels", {
  .skip_build_deps()
  root <- withr::local_tempdir()
  out <- withr::local_tempdir()
  .write_births_dta(root, tibble::tibble(caseid = as.character(1:5), bord = 1:5))
  suppressMessages(nfhs5_build(root, out, tables = "births"))
  old <- arrow::read_parquet(file.path(out, "births.parquet"))

  # A value label with a Stata tagged missing key stops the build before it changes the output
  .write_births_dta(root, tibble::tibble(
    caseid = as.character(1:3),
    status = haven::labelled(
      c(1, haven::tagged_na("a"), 2),
      c(yes = 1, refusal = haven::tagged_na("a"), no = 2)
    )
  ))
  err <- tryCatch(suppressMessages(nfhs5_build(root, out, tables = "births", tagged_na = "error")), error = function(e) e)
  expect_s3_class(err, "error")
  expect_match(conditionMessage(err), "tagged")

  new <- arrow::read_parquet(file.path(out, "births.parquet"))
  expect_identical(new, old)
  expect_false(file.exists(file.path(out, "births.parquet.tmp")))

  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = file.path(out, "labels.duckdb"), read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  vars <- DBI::dbGetQuery(con, "SELECT variable FROM meta_variable_labels WHERE table_name = 'births'")$variable
  expect_setequal(vars, c("caseid", "bord")) # not replaced with "status"
})

test_that("tagged missing values build by default and stay recoverable with nfhs5_missing()", {
  .skip_build_deps()
  root <- withr::local_tempdir()
  out <- withr::local_tempdir()
  .write_births_dta(root, tibble::tibble(
    caseid = as.character(1:4),
    bidx = 1,
    status = haven::labelled(
      c(1, haven::tagged_na("a"), NA, haven::tagged_na("b")),
      c(yes = 1, refusal = haven::tagged_na("a"))
    )
  ))
  suppressMessages(nfhs5_build(root, out, tables = "births"))

  # The values stay NA. Thus estimates use them as missing values
  p <- arrow::read_parquet(file.path(out, "births.parquet"))
  expect_equal(p$status, c(1, NA, NA, NA), ignore_attr = TRUE)

  con <- suppressMessages(nfhs5_connect(out))
  withr::defer(nfhs5_disconnect(con))
  m <- dplyr::collect(nfhs5_missing(con, "births"))
  m <- m[order(m$caseid), ]
  expect_equal(m$caseid, c("2", "4"))
  expect_equal(m$variable, c("status", "status"))
  expect_equal(m$tag, c("a", "b"))
  expect_equal(m$label, c("refusal", NA))
  # The build does not record a plain NA (row 3, not applicable)
  expect_false("3" %in% m$caseid)
})

test_that("nfhs5_missing() refuses a table built with tagged_na = 'drop'", {
  .skip_build_deps()
  root <- withr::local_tempdir()
  out <- withr::local_tempdir()
  .write_births_dta(root, tibble::tibble(caseid = c("1", "2"), bidx = 1, status = c(1, haven::tagged_na("a"))))
  suppressMessages(nfhs5_build(root, out, tables = "births", tagged_na = "drop"))
  con <- suppressMessages(nfhs5_connect(out))
  withr::defer(nfhs5_disconnect(con))
  expect_error(nfhs5_missing(con, "births"), "did not record")
})

test_that("an empty DTA produces a valid empty Parquet, not a silently skipped table", {
  .skip_build_deps()
  root <- withr::local_tempdir()
  out <- withr::local_tempdir()
  .write_births_dta(root, tibble::tibble(caseid = character(0), bord = integer(0)))
  suppressWarnings(suppressMessages(nfhs5_build(root, out, tables = "births")))
  p <- arrow::read_parquet(file.path(out, "births.parquet"))
  expect_equal(nrow(p), 0)
  expect_setequal(names(p), c("caseid", "bord"))
})

test_that("skip_errors lets other tables build past one bad file", {
  .skip_build_deps()
  root <- withr::local_tempdir()
  out <- withr::local_tempdir()
  .write_births_dta(root, tibble::tibble(caseid = as.character(1:5), bord = 1:5))
  dir.create(file.path(root, "Couples"), recursive = TRUE)
  writeLines("not a dta file", file.path(root, "Couples", "IACR7EFL.DTA"))

  w <- capture_warnings(nfhs5_build(root, out, tables = c("births", "couples"), skip_errors = TRUE))
  expect_match(w, "couples", all = FALSE)
  expect_true(file.exists(file.path(out, "births.parquet")))
  expect_false(file.exists(file.path(out, "couples.parquet")))

  expect_error(
    nfhs5_build(root, out, tables = c("births", "couples"), skip_errors = FALSE),
    "couples"
  )
})

test_that("rebuilding a subset of tables leaves other tables' labels untouched", {
  .skip_build_deps()
  root <- withr::local_tempdir()
  out <- withr::local_tempdir()
  dir.create(file.path(root, "Individual"), recursive = TRUE)
  .write_births_dta(root, tibble::tibble(caseid = as.character(1:3), bord = 1:3))
  haven::write_dta(
    tibble::tibble(caseid = as.character(1:3), v024 = 1L),
    file.path(root, "Individual", "IAIR7EFL.DTA")
  )
  suppressMessages(nfhs5_build(root, out, tables = c("births", "individual")))

  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = file.path(out, "labels.duckdb"))
  before <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM meta_variable_labels WHERE table_name = 'individual'")$n
  DBI::dbDisconnect(con, shutdown = TRUE)

  suppressMessages(nfhs5_build(root, out, tables = "births"))

  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = file.path(out, "labels.duckdb"))
  after <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM meta_variable_labels WHERE table_name = 'individual'")$n
  DBI::dbDisconnect(con, shutdown = TRUE)

  expect_equal(before, after)
})

test_that("staged Parquet filenames are PID-suffixed, not shared across processes", {
  .skip_build_deps()
  root <- withr::local_tempdir()
  out <- withr::local_tempdir()
  .write_births_dta(root, tibble::tibble(caseid = as.character(1:3), bord = 1:3))

  # Old temporary file from a different (fake) PID. The build must not change it
  stale <- file.path(out, sprintf("births.parquet.tmp.%d", Sys.getpid() + 99999L))
  dir.create(out, showWarnings = FALSE)
  writeLines("stale from another process", stale)

  suppressMessages(nfhs5_build(root, out, tables = "births"))

  expect_true(file.exists(stale)) # not changed
  expect_true(file.exists(file.path(out, "births.parquet")))
  expect_false(file.exists(file.path(out, sprintf("births.parquet.tmp.%d", Sys.getpid()))))
})

test_that("the default build uses only the DTA files that it finds, in any layout", {
  .skip_build_deps()
  root <- withr::local_tempdir()
  out <- withr::local_tempdir()
  # A flat folder and a lowercase name, as in a single DHS download
  haven::write_dta(tibble::tibble(caseid = as.character(1:3)), file.path(root, "iacr7efl.dta"))

  suppressMessages(nfhs5_build(root, out))
  expect_equal(list.files(out, pattern = "\\.parquet$"), "couples.parquet")
  con <- suppressMessages(nfhs5_connect(out))
  on.exit(nfhs5_disconnect(con))
  expect_equal(nrow(dplyr::collect(nfhs5_table(con, "couples"))), 3)
})

test_that("the default build aborts when dta_root has no NFHS-5 DTA file", {
  expect_error(nfhs5_build(withr::local_tempdir(), withr::local_tempdir()), "No NFHS-5 DTA files")
})
