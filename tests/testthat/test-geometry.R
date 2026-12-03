test_that("nfhs1_by_district keeps state code on household tables and warns on orphan shdist", {
  hh <- data.frame(hv024 = c(2, 2, 3, 3), shdist = c(1, 2, 1, 2), x = 1:4)
  expect_setequal(dplyr::group_vars(nfhs1_by_district(hh)), c("hv024", "shdist"))
  ind <- data.frame(v024 = c(2, 2, 3), x = 1:3)
  expect_equal(dplyr::group_vars(nfhs1_by_district(ind)), "v024")
  orphan <- data.frame(shdist = c(1, 2), x = 1:2)
  expect_warning(nfhs1_by_district(orphan), "restarts at 1")
})

test_that("nfhs1_attach_geometry validates required state and district columns", {
  skip_if_not_installed("sf")
  dir <- withr::local_tempdir()
  expect_error(nfhs1_attach_geometry(data.frame(x = 1), level = "state", data_dir = dir), "v024")
  expect_error(nfhs1_attach_geometry(data.frame(shdist = 1:2), level = "district", data_dir = dir), "hv024")
  expect_error(nfhs1_attach_geometry(data.frame(hv024 = 2:3, shdist = 1:2), level = "district", data_dir = dir), "GeoJSON not found")
})
