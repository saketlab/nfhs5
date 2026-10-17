test_that("nfhs5_find substring search treats % and _ as literal characters", {
  con <- .nfhs5_test_fixture()
  res <- nfhs5_find(con, "v190") # Without the escape of %, this matches all variables
  expect_true(all(grepl("v190", res$variable, fixed = TRUE) | grepl("v190", res$variable_label, fixed = TRUE)))
  expect_lt(nrow(res), nrow(nfhs5_search_vars(con, "v", include_empty = TRUE)))
})

test_that("nfhs5_find validates its scalar arguments", {
  con <- .nfhs5_test_fixture()
  expect_error(nfhs5_find(con, c("a", "b")), "keyword")
  expect_error(nfhs5_find(con, NA_character_), "keyword")
  expect_error(nfhs5_find(con, "v190", fuzzy = "yes"), "fuzzy")
  expect_error(nfhs5_find(con, "v190", fuzzy = TRUE, fuzzy_threshold = 1.5), "fuzzy_threshold")
  expect_error(nfhs5_find(con, "v190", fuzzy = TRUE, fuzzy_threshold = NA), "fuzzy_threshold")
})

test_that("nfhs5_find warns and returns an empty tibble when labels.duckdb is unavailable", {
  con <- .nfhs5_bare_con("SELECT 1 AS v001")

  expect_warning(res <- nfhs5_find(con, "anything"), "labels.duckdb")
  expect_equal(nrow(res), 0)
  expect_warning(res2 <- nfhs5_find(con, "anything", fuzzy = TRUE), "labels.duckdb")
  expect_equal(nrow(res2), 0)
})

test_that("nfhs5_cross resolves an unambiguous view", {
  con <- .nfhs5_test_fixture()
  res <- nfhs5_cross(con, c("v457", "hw5")) # anemia and stunting -> mother_child
  expect_true(all(c("v457", "hw5") %in% colnames(res)))
})

test_that("nfhs5_cross aborts on an unresolved variable instead of silently dropping it", {
  con <- .nfhs5_test_fixture()
  expect_error(
    nfhs5_cross(con, c("v024", "definitely_missing_var")),
    "not found"
  )
})

test_that("nfhs5_cross aborts on an ambiguous variable and accepts table to disambiguate", {
  con <- .nfhs5_test_fixture()
  # v024 is in births and in individual
  err <- tryCatch(nfhs5_cross(con, "v024"), error = function(e) e)
  expect_s3_class(err, "error")
  expect_match(conditionMessage(err), "More than one")

  res <- nfhs5_cross(con, "v024", table = "individual")
  expect_true("v024" %in% colnames(res))
})

test_that("nfhs5_cross accepts a pre-joined view name as table, not just a raw table", {
  con <- .nfhs5_test_fixture()
  res <- nfhs5_cross(con, c("v457", "hw5"), table = "mother_child")
  expect_true(all(c("v457", "hw5") %in% colnames(res)))
})

test_that("nfhs5_cross aborts when table is given but doesn't cover the requested variables", {
  con <- .nfhs5_test_fixture()
  err <- tryCatch(nfhs5_cross(con, "v024", table = "not_a_real_table_or_view"), error = function(e) e)
  expect_s3_class(err, "error")
  expect_match(conditionMessage(err), "not_a_real_table_or_view")
})
