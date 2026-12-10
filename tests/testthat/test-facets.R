test_that("facet_gla_rows says which arguments it sets itself", {
  expect_error(facet_gla_rows(vars(series), ncol = 2),
               "facet_gla_rows\\(\\) sets ncol itself: one column.*facet_wrap\\(\\)")
  expect_error(facet_gla_rows(vars(series), axes = "margins"), "sets axes itself")
  expect_error(facet_gla_rows(vars(series), axes = "margins", ncol = 2),
               "sets ncol and axes itself")
  # a shortened name is read as facet_wrap() reads it
  expect_error(facet_gla_rows(vars(series), nc = 2), "sets ncol itself")
  expect_error(facet_gla_rows(vars(series), nrow = 3, axe = "all"), "sets axes itself")
  # what facet_wrap() takes otherwise still passes through
  f <- facet_gla_rows(vars(series), strip.position = "left")
  expect_equal(f$params$strip.position, "left")
  expect_equal(f$params$ncol, 1)
  expect_equal(f$params$draw_axes, list(x = TRUE, y = TRUE))
})

test_that("facet_gla_rows takes nrow, and lays the panels out in one column", {
  p <- ggplot(gla_monthly, aes(month, value)) + geom_gla_line()
  panels <- length(unique(gla_monthly$series))
  rows <- function(...) {
    layout <- build(p + facet_gla_rows(vars(series), ...))$layout$layout
    expect_equal(layout$COL, rep(1L, panels))
    layout$ROW
  }
  expect_equal(rows(), seq_len(panels))
  expect_equal(rows(nrow = panels), seq_len(panels))
  expect_equal(rows(nrow = NULL), seq_len(panels))
  expect_equal(rows(nr = panels), seq_len(panels))
  expect_equal(facet_gla_rows(vars(series), nrow = panels)$params$nrow, panels)
  # too few rows for the panels is ggplot2's to report
  expect_error(build(p + facet_gla_rows(vars(series), nrow = 1)), "nrow")
})
