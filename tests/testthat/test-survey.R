skip_if_not_installed("survey")

test_that("nfhs5_svydesign detects the individual-recode columns", {
  df <- data.frame(v005 = rep(1e6, 4), v021 = c(1, 1, 2, 2), v022 = rep(1, 4), y = c(1, 0, 1, 0))
  design <- nfhs5_svydesign(df)
  expect_s3_class(design, "survey.design")
  expect_equal(unname(coef(survey::svymean(~y, design))), 0.5)
})

test_that("nfhs5_svydesign detects the household-recode columns", {
  df <- data.frame(hv005 = rep(1e6, 4), hv021 = c(1, 1, 2, 2), hv022 = rep(1, 4), y = c(1, 0, 1, 0))
  design <- nfhs5_svydesign(df)
  expect_s3_class(design, "survey.design")
  expect_equal(unname(coef(survey::svymean(~y, design))), 0.5)
})

test_that("nfhs5_svydesign prefers individual-recode columns when both are present", {
  df <- data.frame(
    v005 = rep(1e6, 4), v021 = c(1, 1, 2, 2), v022 = rep(1, 4),
    hv005 = rep(2e6, 4), hv021 = c(1, 1, 1, 1), hv022 = rep(9, 4),
    y = c(1, 0, 1, 0)
  )
  design <- nfhs5_svydesign(df)
  expect_named(design$cluster, "v021")
  expect_named(design$strata, "v022")
})

test_that("nfhs5_svydesign errors clearly when neither column set is present", {
  df <- data.frame(x = 1:3)
  expect_error(nfhs5_svydesign(df), "v005.*v021.*v022")
})

test_that("nfhs5_svydesign gives beginner-friendly errors for lazy tbls and NA design columns", {
  con <- .nfhs5_test_fixture()
  expect_error(nfhs5_svydesign(nfhs5_table(con, "individual")), "collect")
  df_na <- data.frame(v005 = c(1e6, NA, 1e6, 1e6), v021 = c(1, 1, 2, 2), v022 = 1, y = 1:4)
  expect_error(suppressMessages(nfhs5_svydesign(df_na)), "NA")
})

test_that("nfhs5_svyby returns scaled estimate/se/ci columns per outcome, however many", {
  df <- data.frame(
    v005 = rep(1e6, 8), v021 = rep(1:4, 2), v022 = 1,
    g = rep(1:2, each = 4), y = c(1, 0, 1, 1, 0, 0, 1, 0), z = 1
  )
  design <- suppressMessages(nfhs5_svydesign(df))
  one <- nfhs5_svyby(design, ~y, ~g)
  expect_named(one, c("g", "y", "se_y", "y_low", "y_high"))
  expect_equal(one$y, c(75, 25))
  expect_equal(one$y_low, one$y - 1.96 * one$se_y)
  two <- nfhs5_svyby(design, ~ y + z, ~g, scale = 1)
  expect_equal(two$z, c(1, 1))
  expect_equal(two$se_y * 100, one$se_y)
  expect_error(nfhs5_svyby(design, ~ factor(y), ~g), "bare column")
})

test_that("nfhs5_svydesign handles the men's recode and an alternative weight", {
  df <- data.frame(mv005 = c(1e6, 2e6, 1e6, 3e6), mv021 = c(1, 1, 2, 2), mv022 = 1, x = 1:4)
  d <- suppressMessages(nfhs5_svydesign(df))
  expect_equal(unname(weights(d)), c(1, 2, 1, 3))
  df$d005 <- c(2e6, 2e6, 1e6, 1e6)
  d2 <- suppressMessages(nfhs5_svydesign(df, weight = "d005"))
  expect_equal(unname(weights(d2)), c(2, 2, 1, 1))
  expect_error(suppressMessages(nfhs5_svydesign(df, weight = "nope")), "nope")
})

test_that("nfhs5_state_label harmonises codes and spellings", {
  expect_equal(
    nfhs5_state_label(c("nct of delhi", "dadra & nagar haveli and daman & diu", "uttar pradesh", "Orissa")),
    c("Delhi", "Dadra & Nagar Haveli & Daman & Diu", "Uttar Pradesh", "Odisha")
  )
  expect_equal(nfhs5_state_label(c(7, 25, 99)), c("Delhi", "Dadra & Nagar Haveli & Daman & Diu", NA))
  expect_warning(nfhs5_state_label("atlantis"), "atlantis")
  expect_equal(nfhs5_state_label("INDIA"), "India")
  expect_equal(nrow(.NFHS5_STATES), 36)
  expect_false(anyDuplicated(.NFHS5_STATES$name) > 0)
})
