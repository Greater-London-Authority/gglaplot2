parts <- data.frame(part = c("a", "b"), value = c(3, 1))
donut <- function(theme = NULL) {
  ggplot(parts, aes(y = value, fill = part)) + theme +
    suppressMessages(ggla_donut(stat = "identity"))
}

# whether the panel of a drawn plot has a gridline in it
draws_gridlines <- function(p) {
  table <- with_device(ggplotGrob(p))
  panel <- table$grobs[[which(table$layout$name == "panel")]]
  drawn <- unlist(lapply(panel$children, function(child) names(child$children)))
  grid <- grep("^panel\\.grid", drawn, value = TRUE)
  expect_gt(length(grid), 0)
  !all(grepl("zeroGrob", grid))
}

test_that("the donut draws no axes under theme_gla", {
  p <- donut(theme_gla())
  for (name in c("axis.text.x", "axis.text.y", "axis.line.x", "axis.line.y", "axis.title.x")) {
    expect_s3_class(calc_element(name, p$theme), "element_blank")
  }
})

test_that("the donut draws no gridlines under theme_gla", {
  for (gridlines in c("y", "x", "both")) {
    p <- donut(theme_gla(gridlines = gridlines))
    for (name in c("panel.grid.major.x", "panel.grid.major.y", "panel.grid.minor.y")) {
      expect_s3_class(calc_element(name, p$theme), "element_blank")
    }
    expect_false(draws_gridlines(p))
  }
  # nor under the theme set for the session, nor one that draws minor lines
  old <- theme_set(theme_gla())
  withr::defer(theme_set(old))
  expect_false(draws_gridlines(donut()))
  expect_false(draws_gridlines(donut(theme_linedraw())))
  # the check sees a gridline where there is one
  expect_true(draws_gridlines(donut() + theme(panel.grid.major.y = element_line())))
})
