test_that("every fact sheet indicator has a unique number, a label and a known recode", {
  ind <- nfhs5_factsheet_indicators()
  expect_false(anyDuplicated(ind$indicator) > 0)
  expect_false(anyNA(ind$label))
  expect_true(all(ind$recode %in% names(.NFHS5_FS_RECODES)))
  expect_true(all(ind$status %in% c("reproduces", "close", "approximate")))
  expect_equal(ind$topic[ind$indicator == 13], "Education")
  ed <- nfhs5_factsheet_indicators(topic = "Education")
  expect_true(nrow(ed) > 0 && all(ed$topic == "Education"))
  anem <- nfhs5_factsheet_indicators(search = "anaemia")
  expect_true(nrow(anem) > 0)

  anem_us <- nfhs5_factsheet_indicators(search = "anemia", fuzzy = TRUE)
  expect_true("similarity" %in% names(anem_us))
  expect_true("anaemia_women" %in% anem_us$name)
  expect_true(all(diff(anem_us$similarity) <= 0))
  meas <- nfhs5_factsheet_indicators(search = "measels", fuzzy = TRUE)
  expect_true("measles_1" %in% meas$name)
  expect_equal(nrow(nfhs5_factsheet_indicators(search = "xyzzyfoobar", fuzzy = TRUE)), 0L)
  expect_error(nfhs5_factsheet_indicators(search = "anemia", fuzzy = "yes"), "TRUE or FALSE")
  expect_error(nfhs5_factsheet_indicators(search = "anemia", fuzzy = TRUE, fuzzy_threshold = 2), "between 0 and 1")
})

test_that("nfhs5_factsheet rejects indicators it does not compute", {
  expect_error(nfhs5_factsheet(con = NULL, indicators = c(1, 22)), "does not calculate")
})

test_that("the district crosswalk maps onto computed or rate indicators", {
  cw <- read.csv(system.file("extdata", "factsheet_district_crosswalk.csv", package = "nfhs5"))
  expect_equal(nrow(cw), 104)
  expect_true(all(cw$state_indicator %in% c(NA, 1:131)))
})

test_that("every indicator has a unique name and names resolve to numbers", {
  ind <- nfhs5_factsheet_indicators()
  expect_false(anyNA(ind$name))
  expect_false(anyDuplicated(ind$name) > 0)
  expect_equal(.nfhs5_fs_resolve(c("stunting", "anaemia_women")), c(81, 95))
  expect_error(.nfhs5_fs_resolve("stuntng"), "stunting")
})

test_that("nfhs5_explain reads rules in words without a connection", {
  x <- nfhs5_explain("anaemia_children")
  expect_s3_class(x, "nfhs5_explain")
  expect_true("Slept in the household last night (de facto population)" %in% x$steps$rule)
  expect_true("hc1 >= 6 & hc1 <= 59" %in% x$steps$code)
  expect_output(print(nfhs5_explain("women_hypertension")), "systolic bp")
  for (n in nfhs5_factsheet_indicators()$name) expect_type(format(nfhs5_explain(n)), "character")
})

test_that("nfhs5_plot_month_radar closes each polygon over 12 months", {
  df <- data.frame(month = rep(1:12, 2), pct = c(rep(100 / 12, 12), 1:12 / sum(1:12) * 100), g = rep(c("a", "b"), each = 12))
  p <- nfhs5_plot_month_radar(df, group = g)
  expect_s3_class(p, "ggplot")
  expect_silent(ggplot2::ggplot_build(p))
})

test_that("nfhs5_region covers every state code once", {
  codes <- c(1:25, 27:37)
  expect_false(anyNA(nfhs5_region(codes)))
  expect_equal(as.character(nfhs5_region(c(7, 10, 32, 18))), c("North", "East", "South", "Northeast"))
  expect_true(is.na(nfhs5_region(26)))
})

test_that("nfhs5_plot_month_heatmap clusters rows and colours the maximum red", {
  flat <- rep(100 / 12, 12)
  spring <- c(1, 1, 5, 20, 40, 20, 5, 2, 2, 2, 1, 1)
  df <- data.frame(
    month = rep(1:12, 4), state = rep(c("flat1", "spring1", "flat2", "spring2"), each = 12),
    pct = c(flat, spring, flat + c(1, -1), spring + c(1, -1))
  )
  p <- nfhs5_plot_month_heatmap(df, state, palette = "diverging_spectral", reverse = TRUE)
  ord <- attr(p, "row_order")
  # similar profiles end up adjacent
  expect_equal(abs(diff(match(c("flat1", "flat2"), ord))), 1)
  expect_equal(abs(diff(match(c("spring1", "spring2"), ord))), 1)
  b <- ggplot2::ggplot_build(p)$data[[1]]
  expect_equal(b$fill[which.max(df$pct)], "#D53E4F")
  expect_equal(b$fill[which.min(df$pct)], "#3288BD")
  expect_equal(levels(ggplot2::ggplot_build(p)$plot$data$row), rev(ord))
})

test_that("nfhs5_plot_month_heatmap takes any palette", {
  df <- data.frame(month = rep(1:12, 3), state = rep(c("a", "b", "c"), each = 12), pct = c(rep(100 / 12, 24), 1:12))
  b <- ggplot2::ggplot_build(nfhs5_plot_month_heatmap(df, state, palette = c("white", "black")))$data[[1]]
  expect_equal(b$fill[which.max(df$pct)], "#000000")
  expect_error(nfhs5_plot_month_heatmap(df, state, palette = "nope"), "palette")
})

test_that("every plain-language term and derived quantity is wired to a rule", {
  defs <- .nfhs5_fs_defs()
  derived <- lapply(attr(defs, "derived"), `[[`, "expr")
  sub <- function(e) .nfhs5_subst(e, derived)
  rules <- unlist(lapply(defs, function(d) {
    lapply(
      c(.nfhs5_group_conds(.nfhs5_split(d$pop, "&")), .nfhs5_group_conds(.nfhs5_split(sub(d$value), "&"))),
      function(g) .nfhs5_and(lapply(g, sub))
    )
  }), recursive = FALSE)
  unused <- Filter(function(t) !any(vapply(rules, identical, logical(1), t[[1]])), .NFHS5_FS_TERMS)
  expect_equal(vapply(unused, `[[`, character(1), 2), character())
})

test_that("indicator metadata covers exactly the defined indicators", {
  meta <- .nfhs5_fs_meta()
  expect_setequal(meta$indicator, as.numeric(names(.nfhs5_fs_defs())))
  expect_false(anyNA(meta[c("name", "topic", "label", "status")]))
  expect_false(anyDuplicated(meta$name) > 0)
})
