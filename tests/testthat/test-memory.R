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

test_that("nfhs5 upholds <8GB RAM promise: multi-chunk build, lazy queries, and tight-RAM out-of-core execution", {
  .skip_build_deps()

  # Default connect limit <= 2GB and build peak <= 6GB (safe on <8GB laptops)
  expect_lte(.parse_bytes(formals(nfhs5_connect)$memory_limit), 2e9)
  expect_lte(.build_peak_bytes(formals(nfhs5_build)$chunk_bytes, formals(nfhs5_build)$memory_limit), 6e9)

  # Multi-chunk streaming build (23 rows in chunks of 5 -> 5 chunks) preserves exact data
  root <- withr::local_tempdir()
  out <- withr::local_tempdir()
  n <- 23L
  ind <- tibble::tibble(
    caseid = sprintf("c%02d", 1:n),
    v005 = rep(1000000L, n),
    v021 = rep(1:4, length.out = n),
    v022 = rep(1:2, length.out = n),
    v024 = rep(c(1L, 2L), length.out = n),
    sdist = rep(101:104, length.out = n),
    v025 = rep(c(1L, 2L), length.out = n),
    v190 = rep(1:5, length.out = n),
    v106 = rep(0:3, length.out = n),
    v107 = rep(1:4, length.out = n),
    v133 = rep(c(0L, 5L, 10L, 12L), length.out = n),
    v502 = rep(1L, n),
    v313 = rep(c(0L, 3L, 3L, 3L), length.out = n),
    sweight = rep(1000000L, n),
    sphase = rep(2L, n)
  )
  haven::write_dta(ind, file.path(root, "IAIR7EFL.DTA"))
  suppressMessages(nfhs5_build(root, out, tables = "individual", chunk_size = 5L, memory_limit = "128MB", threads = 1L))

  # Tight 64MB RAM cap with spill directory: lazy tbls stay lazy and in-DuckDB summaries succeed
  spill <- withr::local_tempdir()
  con <- suppressMessages(nfhs5_connect(out, memory_limit = "64MB", temp_directory = spill, threads = 1L))
  expect_s3_class(nfhs5_table(con, "individual"), "tbl_lazy")
  expect_s3_class(nfhs5_domain(con, "education", decode = FALSE), "tbl_lazy")
  expect_s3_class(nfhs5_cross(con, "v133", table = "individual"), "tbl_lazy")

  wm <- nfhs5_weighted_mean(nfhs5_table(con, "individual"), modern = v313 == 3, scale = 100)
  expect_equal(wm$n, n)
  expect_equal(wm$modern, mean(ind$v313 == 3) * 100, tolerance = 1e-6)

  fs <- nfhs5_factsheet(con, indicators = "contraception_modern")
  nat <- fs[is.na(fs$v024) & fs$residence == "total", ]
  expect_equal(nat$n, n)
  expect_equal(nat$value, mean(ind$v313 == 3) * 100, tolerance = 1e-6)

  # Larger 5,000-row table under 64MB RAM cap (out-of-core aggregation & sorting)
  big_dir <- withr::local_tempdir()
  con0 <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  DBI::dbExecute(con0, sprintf(
    "COPY (SELECT printf('c%%05d', i) AS caseid, (i %% 36) + 1 AS v024, (i %% 2) + 1 AS v025,
            1000000 AS v005, 1000000 AS sweight, 2 AS sphase, 1 AS v502,
            CASE WHEN i %% 4 = 0 THEN 0 ELSE 3 END AS v313
     FROM range(5000) t(i)) TO '%s' (FORMAT PARQUET)",
    file.path(big_dir, "individual.parquet")
  ))
  DBI::dbDisconnect(con0, shutdown = TRUE)
  con_big <- suppressWarnings(nfhs5_connect(big_dir, memory_limit = "64MB", temp_directory = spill, threads = 1L))
  fs_big <- nfhs5_factsheet(con_big, indicators = "contraception_modern")
  expect_equal(fs_big$n[is.na(fs_big$v024) & fs_big$residence == "total"], 5000L)
  expect_equal(fs_big$value[is.na(fs_big$v024) & fs_big$residence == "total"], 75)

  nfhs5_disconnect(con_big)
  nfhs5_disconnect(con)
  expect_false(DBI::dbIsValid(con))
  expect_false(DBI::dbIsValid(con_big))
})
