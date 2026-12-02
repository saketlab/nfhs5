test_that("nfhs5_state reports every lifecycle state cleanly without crashing", {
  withr::local_options(nfhs5.dhsrc = tempfile(), nfhs5.data_dir = NULL, nfhs.non_interactive = TRUE)
  withr::local_envvar(DHS_EMAIL = NA, DHS_PASSWORD = NA, DHS_PROJECT = NA)

  # 1. uninitialized
  st0 <- nfhs5_state(data_dir = tempfile(), dta_dir = tempfile())
  expect_s3_class(st0, "nfhs5_state")
  expect_s3_class(st0, "nfhs_state")
  expect_equal(st0$state, "uninitialized")
  expect_false(st0$ready)
  expect_equal(st0$runtime$mode, "headless")
  expect_false(st0$runtime$can_prompt)
  expect_true("nfhs5_setup" %in% st0$allowed_transitions)
  expect_output(print(st0), "nfhs5_state: uninitialized")

  # 2. auth_ready (credentials present, no raw or built data)
  withr::with_envvar(c(DHS_EMAIL = "user@example.org", DHS_PASSWORD = "secret"), {
    st_auth <- nfhs5_state(data_dir = tempfile(), dta_dir = tempfile())
    expect_equal(st_auth$state, "auth_ready")
    expect_equal(st_auth$auth$source, "env")
    # Never leaks password in state object!
    expect_false(any(grepl("secret", unlist(st_auth), fixed = TRUE)))
  })

  # 3. raw_partial -> raw_ready
  dta_dir <- withr::local_tempdir()
  file.create(file.path(dta_dir, "IAIR7EFL.DTA"))
  st_rp <- nfhs5_state(data_dir = tempfile(), dta_dir = dta_dir)
  expect_equal(st_rp$state, "raw_partial")
  expect_equal(st_rp$raw$found_tables, "individual")

  for (p in basename(.NFHS5_DTA_RELPATHS)) file.create(file.path(dta_dir, p))
  st_rr <- nfhs5_state(data_dir = tempfile(), dta_dir = dta_dir)
  expect_equal(st_rr$state, "raw_ready")
  expect_true("nfhs5_build" %in% st_rr$allowed_transitions)

  # 4. built_degraded (parquet without labels.duckdb)
  deg_dir <- withr::local_tempdir()
  con0 <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  DBI::dbExecute(con0, sprintf("COPY (SELECT 1 AS v001) TO '%s' (FORMAT PARQUET)", file.path(deg_dir, "individual.parquet")))
  DBI::dbDisconnect(con0, shutdown = TRUE)
  st_deg <- nfhs5_state(data_dir = deg_dir)
  expect_equal(st_deg$state, "built_degraded")
  expect_false(st_deg$built$labels_ok)

  # 5. built_partial + connected + disconnected
  con <- .nfhs5_test_fixture()
  ddir <- attr(con, "nfhs_data_dir")
  st_bp <- nfhs5_state(data_dir = ddir)
  expect_equal(st_bp$state, "built_partial")
  expect_true(st_bp$built$labels_ok)

  st_con <- nfhs5_state(con = con)
  expect_equal(st_con$state, "connected")
  expect_true(st_con$ready)
  expect_true("nfhs5_factsheet" %in% st_con$allowed_transitions)

  nfhs5_disconnect(con)
  # Idempotent disconnect does not error
  expect_no_error(nfhs5_disconnect(con))

  st_disc <- nfhs5_state(con = con)
  expect_equal(st_disc$state, "disconnected")
  expect_false(st_disc$ready)

  # Explicit connection state guard catches closed / invalid connections cleanly
  expect_error(nfhs5_table(con, "individual"), class = "nfhs5_con_closed")
  expect_error(nfhs5_domain(con, "education"), class = "nfhs5_con_closed")
  expect_error(nfhs5_factsheet(con, indicators = "stunting"), class = "nfhs5_con_closed")
  expect_error(nfhs5_table(list(), "individual"), class = "nfhs5_con_invalid")
})

test_that("headless mode blocks stdin prompts, resolve_view uses explicit status, and MCP tracks suppression state", {
  withr::local_options(nfhs.non_interactive = TRUE, nfhs5.dhsrc = tempfile())
  withr::local_envvar(DHS_EMAIL = NA, DHS_PASSWORD = NA)
  expect_false(.nfhs5_can_prompt())
  expect_error(.nfhs5_dhs_login(NULL, NULL, NULL), class = "nfhs5_login_missing")

  con <- .nfhs5_test_fixture()
  expect_equal(.resolve_view(con, character())$status, "empty")
  expect_equal(.resolve_view(con, "nonexistent_var_xyz")$status, "unresolved")
  expect_equal(.resolve_view(con, "v024")$status, "ambiguous")
  expect_equal(.resolve_view(con, "v024", preferred_table = "individual")$status, "resolved")
  expect_equal(.resolve_view(con, "v024", preferred_table = "nope")$status, "invalid_table")

  # Survey design records explicit provenance state
  if (requireNamespace("survey", quietly = TRUE)) {
    df <- data.frame(v005 = rep(1e6, 4), v021 = c(1, 1, 2, 2), v022 = 1, y = c(1, 0, 1, 0))
    des <- suppressMessages(nfhs5_svydesign(df))
    ds <- attr(des, "nfhs_design_state")
    expect_equal(ds$recode, "individual")
    expect_equal(ds$weight, "v005")
    expect_equal(ds$weight_scale, 1e6)
  }

  # MCP suppression attribute explicitly distinguishes released vs primary vs secondary
  mcon <- .nfhs5_bare_con(
    "SELECT printf('c%02d', i) AS caseid, CASE WHEN i < 8 THEN 1 ELSE 2 END AS v024,
            101 AS sdist, 1 AS v025, 1 AS v190, 1000000 AS v005, i + 1 AS v021, 1 AS v022,
            i + 1 AS v191, 1 AS v457, (i + 1) * 2 AS v458
     FROM range(10) t(i)"
  )
  withr::local_options(nfhs5.mcp.min_cell_n = 3)
  res <- nfhs5_mcp_summary_stats(mcon, "anemia", "v191", group_var = "v024")
  sup <- attr(res, "mcp_suppression")
  expect_equal(sup$n_primary_suppressed, 1L)
  expect_equal(sup$n_secondary_suppressed, 1L)
  expect_equal(sup$n_released, 0L)
})

test_that("setup_dhsrc configures shared dhsrc cleanly inside R (headless + interactive)", {
  rc <- withr::local_tempfile()
  withr::local_options(nfhs5.dhsrc = rc, nfhs.non_interactive = TRUE)
  withr::local_envvar(DHS_EMAIL = NA, DHS_PASSWORD = NA, DHS_PROJECT = NA)

  # Headless without args aborts cleanly instead of hanging
  expect_error(setup_dhsrc(), class = "nfhs5_login_missing")

  # Programmatic save writes chmod 600 and advances nfhs5_state() to auth_ready
  out <- suppressMessages(setup_dhsrc(
    email = "user@example.org", password = "pw=123", project = "India Health",
    verify = FALSE
  ))
  expect_identical(out, path.expand(rc))
  expect_equal(
    .nfhs5_read_dhsrc(),
    list(DHS_EMAIL = "user@example.org", DHS_PASSWORD = "pw=123", DHS_PROJECT = "India Health"),
    ignore_attr = TRUE
  )
  expect_equal(nfhs5_state(data_dir = tempfile(), dta_dir = tempfile())$state, "auth_ready")
  expect_error(
    setup_dhsrc(email = "a@b.org", password = "x", verify = FALSE, overwrite = FALSE),
    "already exists"
  )

  # Interactive guided menu lets user pick among multiple DHS projects by number
  if (requireNamespace("httr", quietly = TRUE)) {
    answers <- c("guided@example.org", "secret", "2")
    i <- 0L
    testthat::local_mocked_bindings(
      .nfhs5_can_prompt = function(...) TRUE,
      .nfhs5_ask = function(...) {
        i <<- i + 1L
        answers[[i]]
      },
      .nfhs5_fetch_dhs_projects = function(email, password) c("Project Alpha", "India NFHS All Rounds")
    )
    rc2 <- withr::local_tempfile()
    withr::local_options(nfhs5.dhsrc = rc2)
    suppressMessages(setup_dhsrc(verify = TRUE))
    saved <- .nfhs5_read_dhsrc()
    expect_equal(saved$DHS_EMAIL, "guided@example.org")
    expect_equal(saved$DHS_PROJECT, "India NFHS All Rounds")
    skip_on_os("windows")
    expect_equal(as.character(file.mode(rc2)), "600")
  }
})
