test_that("an argument the house sets gives way to the caller's", {
  p <- ggplot(gla_yearly, aes(year, average, colour = series))
  expect_no_warning(butt <- geom_gla_line(lineend = "butt"))
  expect_equal(butt$geom_params$lineend, "butt")
  expect_equal(geom_gla_line()$geom_params$lineend, "round")
  expect_null(geom_gla_line()$geom_params$projected_from)
  expect_equal(geom_gla_line(projected_from = 2022)$geom_params$projected_from, 2022)

  expect_no_warning(full <- geom_gla_area(outline.type = "full"))
  expect_equal(full$geom_params$outline.type, "full")
  expect_equal(geom_gla_area()$geom_params$outline.type, "upper")

  tiles <- data.frame(n = c("a", "b"), v = c(2, 1))
  edge <- function(...) {
    unique(build(ggplot(tiles, aes(area = v, label = n)) + geom_gla_treemap(...))$data[[1]]$colour)
  }
  expect_no_warning(red <- edge(colour = "red"))
  expect_equal(red, "red")
  expect_equal(edge(color = "red"), "red")
  expect_equal(tolower(edge()), tolower(unname(gla_token("chart-surface"))))
  expect_no_error(draw(p + butt))
})
