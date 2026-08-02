test_that("nfhs1_connect errors with helpful message when data_dir is NULL", {
  withr::with_options(list(nfhs1.data_dir = NULL), {
    expect_error(nfhs1_connect(), "data_dir.*NULL")
  })
})

test_that("nfhs1_connect errors when no parquet files exist", {
  tmp <- withr::local_tempdir()
  expect_error(nfhs1_connect(tmp), "No .parquet files")
})
