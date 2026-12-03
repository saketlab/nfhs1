test_that("nfhs1 plotting helpers build clean ggplot objects", {
  df_bar <- data.frame(state = c("A", "B", "C"), pct = c(40, 55, 65), pct_low = c(37, 52, 62), pct_high = c(43, 58, 68))
  p_bar <- nfhs1_plot_ranked_bar(df_bar, pct, category = state)
  expect_s3_class(p_bar, "ggplot")
  expect_silent(ggplot2::ggplot_build(p_bar))
  expect_silent(ggplot2::ggplot_build(nfhs1_plot_ranked_bar(df_bar, pct, category = state, text = TRUE)))

  df_m <- data.frame(month = rep(1:12, 2), pct = c(rep(100 / 12, 12), (1:12) / sum(1:12) * 100), g = rep(c("a", "b"), each = 12))
  expect_silent(ggplot2::ggplot_build(nfhs1_plot_month_radar(df_m, group = g)))
  expect_silent(ggplot2::ggplot_build(nfhs1_plot_month_heatmap(df_m, g, palette = "diverging_spectral", reverse = TRUE)))
})
