test_that("theme_gla builds without a warning after the theme settings are reset", {
  withr::defer(ensure_gla_theme_elements())
  ggplot2::reset_theme_settings()
  p <- ggplot(gla_yearly, aes(year, average)) + geom_gla_line() + theme_gla()
  expect_no_warning(with_device(ggplot2::ggplotGrob(p)))
})
