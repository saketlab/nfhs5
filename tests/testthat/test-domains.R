test_that("nfhs5_domain aborts when a required survey-design column is missing", {
  # v022 (stratum) is missing on purpose
  con <- .nfhs5_bare_con("SELECT '1' AS caseid, 1 AS v024, 1 AS sdist, 1 AS v025, 1 AS v190, 1 AS v005, 1 AS v021")

  expect_error(nfhs5_domain(con, "wealth"), "required")
})

test_that("nfhs5_domain warns, not aborts, when only an optional variable is missing", {
  con <- .nfhs5_test_fixture()
  # nutrition wants hw8/hw11/hw70/hw71/hw72, absent from the fixture's children table
  expect_warning(res <- nfhs5_domain(con, "nutrition"), "optional")
  expect_true("hw5" %in% colnames(res))
})

test_that("nfhs5_domain validates its scalar arguments", {
  con <- .nfhs5_test_fixture()
  expect_error(nfhs5_domain(con, c("nutrition", "anemia")), "domain")
  expect_error(nfhs5_domain(con, "not_a_real_domain"), "Unknown domain")
})
