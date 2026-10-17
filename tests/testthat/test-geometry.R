test_that("same-named districts in two states get their own sdist", {
  skip_if_not_installed("sf")
  dir <- withr::local_tempdir()
  pub <- file.path(dir, "public")
  dir.create(pub)
  sq <- function(x) sf::st_polygon(list(rbind(c(x, 0), c(x + 1, 0), c(x + 1, 1), c(x, 1), c(x, 0))))
  dist <- sf::st_sf(
    state_name = c("Himachal Pradesh", "Uttar Pradesh"), district_name = "Hamirpur",
    REGCODE = c("28", "28"), geometry = sf::st_sfc(sq(0), sq(2), crs = 4326)
  )
  sf::st_write(dist, file.path(pub, "India_NFHS5_districts_simplified.geojson"), quiet = TRUE)
  sf::st_write(dist, file.path(pub, "India_NFHS5_states_simplified.geojson"), quiet = TRUE)

  g <- suppressMessages(
    nfhs5_attach_geometry(data.frame(sdist = c(28L, 168L), y = 1:2), "district", bharatviz_dir = dir)
  )
  expect_equal(sort(g$sdist), c(28L, 168L))
  expect_equal(g$y[g$state_name == "Uttar Pradesh"], 2L)
})
