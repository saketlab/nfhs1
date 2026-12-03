test_that("nfhs1_decode works both in memory and lazily in DuckDB with harmonized state names", {
  con <- .nfhs1_test_fixture()

  # Lazy decode
  lazy_dec <- nfhs1_table(con, "individual") |>
    dplyr::select(caseid, v024, v025) |>
    nfhs1_decode(con, v024, table = "individual") |>
    nfhs1_decode(con, v025, table = "individual")
  expect_s3_class(lazy_dec, "tbl_lazy")
  df_lazy <- dplyr::collect(lazy_dec)
  expect_true(all(c("v024_label", "v025_label") %in% names(df_lazy)))
  expect_setequal(unique(df_lazy$v024_label), c("Andhra Pradesh", "Assam"))
  expect_setequal(unique(df_lazy$v025_label), c("Urban", "Rural"))

  # In-memory decode & overwrite guard
  df_mem <- dplyr::collect(dplyr::select(nfhs1_table(con, "individual"), caseid, v025))
  d1 <- nfhs1_decode(df_mem, con, v025, table = "individual")
  expect_equal(d1$v025_label, df_lazy$v025_label)
  expect_error(nfhs1_decode(d1, con, v025, table = "individual"), "overwrite")
  expect_no_error(nfhs1_decode(d1, con, v025, table = "individual", overwrite = TRUE))
  expect_error(nfhs1_decode(df_mem, con, not_a_col, table = "individual"), "not found")
})

test_that("label lookups fail clearly without labels.duckdb", {
  con <- .nfhs1_bare_con("SELECT 1 AS v024")
  expect_error(nfhs1_var_label(con, "v024"), "labels.duckdb is not attached")
  expect_error(nfhs1_val_labels(con, "v024"), "labels.duckdb is not attached")
})
