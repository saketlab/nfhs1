test_that("nfhs1_build validates arguments and rejects unknown tables", {
  .skip_build_deps()
  out <- withr::local_tempdir()
  expect_error(nfhs1_build("x", out, chunk_size = 0), "chunk_size")
  expect_error(nfhs1_build("x", out, chunk_size = NA), "chunk_size")
  expect_error(nfhs1_build("x", out, threads = 0), "threads")
  expect_error(nfhs1_build("x", out, chunk_bytes = 1), "chunk_bytes")
  expect_error(nfhs1_build("x", out, memory_limit = "plenty"), "memory_limit")
  expect_error(nfhs1_build("x", out, max_memory = "100MB"), "max_memory")
  expect_error(nfhs1_build("x", out, tables = "couples"), "Unknown table")
})

test_that("nfhs1_build discovers DTA files case-insensitively in flat folders and handles tagged_na", {
  .skip_build_deps()
  root <- withr::local_tempdir()
  out <- withr::local_tempdir()
  df <- tibble::tibble(
    caseid = c("c1", "c2", "c3"),
    bidx = c(1L, 1L, 1L),
    x = haven::labelled(
      c(1, haven::tagged_na("a"), NA_real_),
      c(Yes = 1, `Missing` = haven::tagged_na("a")),
      label = "Example indicator"
    )
  )
  # Flat folder, lowercase filename
  haven::write_dta(df, file.path(root, tolower(basename("Births/IABR23FL.DTA"))))

  expect_error(suppressMessages(nfhs1_build(root, out, tables = "births", tagged_na = "error")), "tagged missing")

  suppressMessages(nfhs1_build(root, out, tables = "births", tagged_na = "keep"))
  con <- suppressMessages(nfhs1_connect(out))
  withr::defer(nfhs1_disconnect(con))
  miss <- dplyr::collect(nfhs1_missing(con, "births"))
  expect_equal(nrow(miss), 1L)
  expect_equal(miss$caseid, "c2")
  expect_equal(miss$tag, "a")

  # Rebuilding with tagged_na = "drop" removes recorded tags
  out2 <- withr::local_tempdir()
  suppressMessages(nfhs1_build(root, out2, tables = "births", tagged_na = "drop"))
  con2 <- suppressMessages(nfhs1_connect(out2))
  withr::defer(nfhs1_disconnect(con2))
  expect_error(nfhs1_missing(con2, "births"), "did not record")
})

test_that("nfhs1_build handles skip_errors and 0-row tables safely", {
  .skip_build_deps()
  root <- withr::local_tempdir()
  out <- withr::local_tempdir()
  empty_df <- tibble::tibble(caseid = character(), bidx = integer(), v024 = integer())
  haven::write_dta(empty_df, file.path(root, basename("Births/IABR23FL.DTA")))
  expect_warning(
    suppressMessages(nfhs1_build(root, out, tables = "births")),
    "0 rows"
  )
  expect_true(file.exists(file.path(out, "births.parquet")))

  out2 <- withr::local_tempdir()
  warns <- character()
  withCallingHandlers(
    suppressMessages(nfhs1_build(root, out2, tables = c("births", "individual"), skip_errors = TRUE)),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("Skipped.*individual", warns)))
  expect_true(file.exists(file.path(out2, "births.parquet")))
  expect_false(file.exists(file.path(out2, "individual.parquet")))
})
