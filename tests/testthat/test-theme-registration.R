test_that("a chart is saved without a warning after ggplot2's theme settings are reset", {
  skip_if_not_installed("ragg")
  withr::defer(register_gla_theme_elements())
  p <- ggplot(gla_yearly, aes(year, average, colour = series)) + geom_gla_line() + theme_gla()
  reset_theme_settings()
  expect_null(get_element_tree()[["gglaplot2.fallback"]])
  f <- withr::local_tempfile(fileext = ".png")
  expect_no_warning(gla_save(p, f, width = 200, height = 100, scale = 1))
  expect_false(is.null(get_element_tree()[["gglaplot2.fallback"]]))
  # registered once, it is left alone
  tree <- get_element_tree()
  ensure_gla_theme_elements()
  expect_identical(get_element_tree(), tree)
})
