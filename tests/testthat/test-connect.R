test_that("nfhs1_connect validates data_dir and sets connection attributes", {
  withr::with_options(list(nfhs1.data_dir = NULL), {
    expect_error(nfhs1_connect(), "data_dir.*NULL")
  })
  tmp <- withr::local_tempdir()
  expect_error(nfhs1_connect(tmp), "No .parquet files")

  con <- .nfhs1_test_fixture()
  expect_identical(attr(con, "nfhs_pkg"), "nfhs1")
  expect_true("individual" %in% nfhs1_tables(con))
  expect_true("mother_child" %in% nfhs1_views(con))
  expect_error(nfhs1_table(con, "not_a_table"), "not found")
})

test_that("nfhs1_connect rejects malformed memory settings and applies tuning", {
  dir <- fixture_data_dir()
  expect_error(nfhs1_connect(dir, memory_limit = "lots"), "memory_limit")
  expect_error(nfhs1_connect(dir, threads = 0), "threads")

  spill <- withr::local_tempdir()
  con <- suppressWarnings(nfhs1_connect(dir, memory_limit = "512MB", temp_directory = spill))
  withr::defer(nfhs1_disconnect(con))
  settings <- DBI::dbGetQuery(con, "SELECT name, value FROM duckdb_settings() WHERE name IN ('memory_limit', 'temp_directory', 'threads')")
  vals <- stats::setNames(settings$value, settings$name)
  expect_equal(as.numeric(sub(" .*", "", vals[["memory_limit"]])), 512e6 / 2^20, tolerance = 0.01)
  expect_equal(normalizePath(vals[["temp_directory"]]), normalizePath(spill))
  expect_equal(as.integer(vals[["threads"]]), getOption("nfhs1.threads", 4L))
})
