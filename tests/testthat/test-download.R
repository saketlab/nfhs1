test_that("nfhs1_download rejects unknown tables and skips already-downloaded tables", {
  skip_if_not_installed("rdhs")
  expect_error(nfhs1_download(tempfile(), tables = "nope"), "nope")

  dest <- withr::local_tempdir()
  file.create(file.path(dest, "IAIR23FL.DTA"))
  local_mocked_bindings(get_datasets = function(...) stop("no download expected"), .package = "rdhs")
  expect_message(out <- nfhs1_download(dest, tables = "individual"), "already")
  expect_identical(out, normalizePath(dest))
})

test_that("nfhs1_download unzips DHS archives for NFHS-1 and warns on absent tables", {
  skip_if_not_installed("rdhs")
  src <- withr::local_tempdir()
  file.create(file.path(src, "IAIR23FL.DTA"))
  zip <- file.path(src, "IAIR23DT.ZIP")
  utils::zip(zip, file.path(src, "IAIR23FL.DTA"), flags = "-qj")

  asked <- NULL
  local_mocked_bindings(
    set_rdhs_config = function(...) invisible(NULL),
    get_datasets = function(dataset_filenames, ...) {
      asked <<- dataset_filenames
      list(ind = zip, ch = "Dataset is not available with your DHS login credentials")
    },
    .package = "rdhs"
  )

  dest <- withr::local_tempdir()
  expect_warning(
    out <- nfhs1_download(dest, tables = c("individual", "children"), email = "e", password = "x", project = "p"),
    "children"
  )
  expect_equal(asked, c("IAIR23DT.ZIP", "IAKR23DT.ZIP"))
  expect_identical(out, normalizePath(dest))
  expect_true(file.exists(file.path(dest, "IAIR23FL.DTA")))
  expect_false(file.exists(zip))
})

test_that("DHS login precedence follows argument, environment, then shared dhsrc file", {
  rc <- withr::local_tempfile()
  writeLines(c("DHS_EMAIL=file@x.org", "DHS_PASSWORD=file-pass", "# comment"), rc)
  withr::local_options(nfhs1.dhsrc = rc)
  withr::local_envvar(DHS_EMAIL = "env@x.org", DHS_PASSWORD = NA, DHS_PROJECT = NA)

  login <- .nfhs1_dhs_login(NULL, NULL, "arg project")
  expect_equal(login$DHS_EMAIL, "env@x.org")
  expect_equal(login$DHS_PASSWORD, "file-pass")
  expect_equal(login$DHS_PROJECT, "arg project")
  expect_length(attr(login, "typed"), 0)
})

test_that(".nfhs1_save_dhsrc merges values and restricts permissions to 600", {
  rc <- withr::local_tempfile()
  writeLines("DHS_PROJECT=p", rc)
  withr::local_options(nfhs1.dhsrc = rc)
  suppressMessages(.nfhs1_save_dhsrc(list(DHS_EMAIL = "a@b.org", DHS_PASSWORD = "p=w")))
  expect_equal(.nfhs1_read_dhsrc(), list(DHS_PROJECT = "p", DHS_EMAIL = "a@b.org", DHS_PASSWORD = "p=w"), ignore_attr = TRUE)
  skip_on_os("windows")
  expect_equal(as.character(file.mode(rc)), "600")
})

test_that(".nfhs1_parse_dhs_projects unescapes HTML entities and strips truncation", {
  html <- paste(
    '<select name="proj_id"><option value="">-- Please select a Project --</option>',
    '<option value="123">Health &amp; Nutrition in India&#39;s States...</option>',
    '<option value="456">Short project</option></select>'
  )
  expect_equal(.nfhs1_parse_dhs_projects(html), c("Health & Nutrition in India's States", "Short project"))
  expect_length(.nfhs1_parse_dhs_projects("<html>Login failed</html>"), 0)
})

test_that("nfhs1_status, nfhs1_questionnaire_urls, and nfhs1_download_factsheet work accurately offline", {
  con <- .nfhs1_test_fixture()
  st <- nfhs1_status(attr(con, "nfhs_data_dir"), quiet = TRUE)
  expect_s3_class(st, "tbl_df")
  expect_true(all(c("table", "rows", "cols", "size_mb", "has_labels") %in% names(st)))
  expect_equal(st$rows[st$table == "individual"], 20)
  expect_true(st$has_labels[st$table == "individual"])

  urls <- nfhs1_questionnaire_urls()
  expect_s3_class(urls, "tbl_df")
  expect_true(all(c("form", "category", "filename", "description", "url", "source") %in% names(urls)))
  expect_true("questionnaire" %in% urls$category)
  expect_true("factsheet" %in% urls$form)
  expect_true(all(startsWith(urls$url, "https://")))

  dest <- withr::local_tempdir()
  fs_fname <- urls$filename[urls$form == "factsheet"]
  pdf_path <- file.path(dest, fs_fname)
  writeLines("%PDF-1.4", pdf_path)
  res <- suppressMessages(nfhs1_download_factsheet(dest, overwrite = FALSE))
  expect_equal(res$form, "factsheet")
  expect_false(res$downloaded)
  expect_equal(res$path, normalizePath(pdf_path))
})
