test_that("theme_nfhs5_map blanks axes and grid, keeps everything else from theme_nfhs5", {
  base <- theme_nfhs5()
  map <- theme_nfhs5_map()

  expect_s3_class(map, "theme")
  expect_true(inherits(map$axis.text, "element_blank"))
  expect_true(inherits(map$axis.title, "element_blank"))
  expect_true(inherits(map$panel.grid, "element_blank"))
  expect_equal(map$legend.position, "top")

  expect_equal(map$plot.title, base$plot.title)
})

test_that("theme_nfhs5_map passes through legend_position", {
  map <- theme_nfhs5_map(legend_position = "right")
  expect_equal(map$legend.position, "right")
})
