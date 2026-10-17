test_that("nfhs5_build validates its memory-safety arguments", {
  .skip_build_deps()
  out <- withr::local_tempdir()

  expect_error(nfhs5_build("x", out, chunk_size = 0), "chunk_size")
  expect_error(nfhs5_build("x", out, chunk_size = NA), "chunk_size")
  expect_error(nfhs5_build("x", out, threads = 0), "threads")
  expect_error(nfhs5_build("x", out, chunk_bytes = 1), "chunk_bytes")
  expect_error(nfhs5_build("x", out, memory_limit = "plenty"), "memory_limit")
  expect_error(nfhs5_build("x", out, tables = "not_a_table"), "must be one of")
  expect_error(nfhs5_build("x", out, max_memory = "lots"), "max_memory")
})

test_that("nfhs5_build stops before it reads data if the peak is more than max_memory", {
  .skip_build_deps()
  out <- withr::local_tempdir()

  # The defaults fit in 6GB
  expect_lte(.build_peak_bytes(1e9, "512MB"), 6e9)
  expect_error(nfhs5_build("x", out, chunk_bytes = 2e9), "max_memory")
  expect_error(nfhs5_build("x", out, memory_limit = "4GB"), "max_memory")
  expect_error(nfhs5_build("x", out, max_memory = "2GB"), "max_memory")
})

test_that(".rows_per_chunk trades rows against columns to hold a cell budget", {
  expect_equal(.rows_per_chunk(2272L, 50000L, 100e6), 5501L)
  expect_equal(.rows_per_chunk(181L, 50000L, 100e6), 50000L)
  # No minimum row count: a very wide table obeys the byte budget accurately
  expect_equal(.rows_per_chunk(1e6, 50000L, 100e6), 12L)

  # One budget sets the limit for the R chunk and for the Parquet row group from it.
  for (n_cols in c(3L, 181L, 967L, 2272L, 6482L)) {
    expect_lte(.rows_per_chunk(n_cols, 50000L, 100e6) * n_cols * 8, 100e6)
    expect_gte(.rows_per_chunk(n_cols, 50000L, 100e6), 1L)
  }
})

test_that(".parse_bytes reads DuckDB size strings", {
  expect_equal(.parse_bytes("512MB"), 512e6)
  expect_equal(.parse_bytes("1GB"), 1e9)
  expect_equal(.parse_bytes("2.5GB"), 2.5e9)
})

test_that("nfhs5_connect rejects malformed memory settings", {
  dir <- withr::local_tempdir()
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  DBI::dbExecute(con, sprintf(
    "COPY (SELECT 1 AS v001) TO '%s' (FORMAT PARQUET)",
    file.path(dir, "individual.parquet")
  ))
  DBI::dbDisconnect(con, shutdown = TRUE)

  expect_error(nfhs5_connect(dir, memory_limit = "lots"), "memory_limit")
  expect_error(nfhs5_connect(dir, memory_limit = "512"), "memory_limit")
  expect_error(nfhs5_connect(dir, memory_limit = NA), "memory_limit")
  expect_error(nfhs5_connect(dir, threads = 0), "threads")
})

test_that("nfhs5_connect applies memory_limit, temp_directory and threads", {
  dir <- withr::local_tempdir()
  spill <- withr::local_tempdir()
  con0 <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  DBI::dbExecute(con0, sprintf(
    "COPY (SELECT 1 AS v001) TO '%s' (FORMAT PARQUET)",
    file.path(dir, "individual.parquet")
  ))
  DBI::dbDisconnect(con0, shutdown = TRUE)

  con <- suppressWarnings(nfhs5_connect(dir,
    memory_limit = "512MB",
    temp_directory = spill
  ))
  withr::defer(nfhs5_disconnect(con))

  settings <- DBI::dbGetQuery(
    con,
    "SELECT name, value FROM duckdb_settings()
     WHERE name IN ('memory_limit', 'temp_directory', 'threads')"
  )
  vals <- stats::setNames(settings$value, settings$name)

  # DuckDB shows the limit in its own units ("512MB" -> "488.2 MiB").
  expect_equal(as.numeric(sub(" .*", "", vals[["memory_limit"]])), 512e6 / 2^20,
    tolerance = 0.01
  )
  expect_equal(normalizePath(vals[["temp_directory"]]), normalizePath(spill))
  expect_equal(as.integer(vals[["threads"]]), getOption("nfhs5.threads", 4L))
})
