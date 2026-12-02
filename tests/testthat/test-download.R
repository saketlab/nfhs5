test_that("nfhs5_download() rejects an unknown table", {
  skip_if_not_installed("rdhs")
  expect_error(nfhs5_download(tempfile(), tables = "nope"), "nope")
})

test_that("the DHS login comes from the argument, then the environment, then the login file", {
  rc <- withr::local_tempfile()
  writeLines(c("DHS_EMAIL=file@x.org", "DHS_PASSWORD=file-pass", "# comment"), rc)
  withr::local_options(nfhs5.dhsrc = rc)
  withr::local_envvar(DHS_EMAIL = "env@x.org", DHS_PASSWORD = NA, DHS_PROJECT = NA)

  login <- .nfhs5_dhs_login(NULL, NULL, "arg project")
  expect_equal(login$DHS_EMAIL, "env@x.org")
  expect_equal(login$DHS_PASSWORD, "file-pass")
  expect_equal(login$DHS_PROJECT, "arg project")
  expect_length(attr(login, "typed"), 0)
})

test_that("a missing DHS login gives an error when R cannot ask for it", {
  skip_if(interactive() || isatty(stdin()))
  withr::local_options(nfhs5.dhsrc = tempfile())
  withr::local_envvar(DHS_EMAIL = NA, DHS_PASSWORD = NA)
  expect_error(.nfhs5_dhs_login(NULL, NULL, NULL), "DHS_EMAIL")
})

test_that(".nfhs5_save_dhsrc() merges values and only the user can read the file", {
  rc <- withr::local_tempfile()
  writeLines("DHS_PROJECT=p", rc)
  withr::local_options(nfhs5.dhsrc = rc)
  .nfhs5_save_dhsrc(list(DHS_EMAIL = "a@b.org", DHS_PASSWORD = "p=w"))
  expect_equal(.nfhs5_read_dhsrc(), list(DHS_PROJECT = "p", DHS_EMAIL = "a@b.org", DHS_PASSWORD = "p=w"), ignore_attr = TRUE)
  skip_on_os("windows")
  expect_equal(as.character(file.mode(rc)), "600")
})

test_that(".nfhs5_parse_dhs_projects() reads the project list of the login page", {
  html <- paste(
    '<select name="proj_id"><option value="">-- Please select a Project --</option>',
    '<option value="123">The burden of non-communicable dise...</option>',
    '<option value="123">The burden of non-communicable dise...</option>',
    '<option value="456">Health &amp; Nutrition in India&#39;s States</option></select>'
  )
  expect_equal(
    .nfhs5_parse_dhs_projects(html),
    c("The burden of non-communicable dise", "Health & Nutrition in India's States")
  )
  expect_length(.nfhs5_parse_dhs_projects("<html>Login failed</html>"), 0)
})

test_that("nfhs5_download() unzips the files and warns about absent tables", {
  skip_if_not_installed("rdhs")
  src <- withr::local_tempdir()
  file.create(file.path(src, "IAIR7EFL.DTA"))
  zip <- file.path(src, "IAIR7EDT.ZIP")
  utils::zip(zip, file.path(src, "IAIR7EFL.DTA"), flags = "-qj")

  asked <- NULL
  local_mocked_bindings(
    set_rdhs_config = function(...) invisible(NULL),
    get_datasets = function(dataset_filenames, ...) {
      asked <<- dataset_filenames
      list(IAIR7EDT = zip, IAKR7EDT = "Dataset is not available with your DHS login credentials")
    },
    .package = "rdhs"
  )

  dest <- withr::local_tempdir()
  expect_warning(
    out <- nfhs5_download(dest, tables = c("individual", "children"), email = "e", password = "x", project = "p"),
    "children"
  )
  expect_equal(asked, c("IAIR7EDT.ZIP", "IAKR7EDT.ZIP"))
  expect_identical(out, normalizePath(dest))
  expect_true(file.exists(file.path(dest, "IAIR7EFL.DTA")))
  expect_false(file.exists(zip))
})

test_that("nfhs5_download() does not download tables that are already in dest", {
  skip_if_not_installed("rdhs")
  dest <- withr::local_tempdir()
  file.create(file.path(dest, "IAMR7EFL.DTA"))
  local_mocked_bindings(get_datasets = function(...) stop("no download expected"), .package = "rdhs")
  expect_message(out <- nfhs5_download(dest, tables = "men"), "already")
  expect_identical(out, normalizePath(dest))
})

test_that("nfhs5_questionnaire_urls includes factsheet and nfhs5_download_factsheet skips existing PDF", {
  urls <- nfhs5_questionnaire_urls()
  expect_true("factsheet" %in% urls$form)
  fs_row <- urls[urls$form == "factsheet", , drop = FALSE]
  expect_true(startsWith(fs_row$url, "https://"))

  dest <- withr::local_tempdir()
  pdf_path <- file.path(dest, fs_row$filename)
  writeLines("%PDF-1.4", pdf_path)
  res <- suppressMessages(nfhs5_download_factsheet(dest, overwrite = FALSE))
  expect_s3_class(res, "tbl_df")
  expect_equal(res$form, "factsheet")
  expect_false(res$downloaded)
  expect_equal(res$path, normalizePath(pdf_path))
})
