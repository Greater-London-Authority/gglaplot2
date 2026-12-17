skip_if_not_installed("plotly")

test_that("a hover value is rounded once, by the axis's own labels", {
  rows <- gla_yearly[gla_yearly$series == "Variable A", ]
  hover <- function(labels) {
    p <- ggplot(rows, aes(year, average)) + geom_gla_line() +
      scale_x_continuous(labels = function(x) format(x)) + scale_y_continuous(labels = labels) +
      theme_gla()
    as.vector(sub("^.*average: ", "", plotly::plotly_build(gla_plotly(p))$x$data[[1]]$text))
  }
  # a value that four significant figures would round down and the label
  # function then down again
  value <- rows$average[rows$year == 2015]
  expect_equal(label_gla_pounds(short = TRUE)(value), "£43.5k")
  short <- label_gla_pounds(short = TRUE)
  expect_equal(hover(short), short(rows$average))
  odd <- c(48154.98, 36553.67)
  p <- ggplot(data.frame(x = 1:2, y = odd), aes(x, y)) + geom_gla_line() +
    scale_y_continuous(labels = short) + theme_gla()
  text <- as.vector(plotly::plotly_build(gla_plotly(p))$x$data[[1]]$text)
  expect_equal(sub("^.*y: ", "", text), c("£48.2k", "£36.6k"))
  # whole pounds are the value's, not its four figures'
  expect_equal(hover(label_gla_pounds()), label_gla_pounds()(rows$average))
  expect_equal(hover(scales::label_comma(accuracy = 0.01)),
               scales::label_comma(accuracy = 0.01)(rows$average))
  # a value turned back from a log axis is the value, without the noise
  logged <- ggplot(data.frame(x = 1:2, y = c(160, 48154.98)), aes(x, y)) + geom_gla_line() +
    scale_y_log10(labels = function(v) format(v, digits = 15)) + theme_gla()
  text <- as.vector(plotly::plotly_build(gla_plotly(logged))$x$data[[1]]$text)
  expect_equal(sub("^.*y: ", "", text), format(c(160, 48154.98), digits = 15))
  # an axis with no labels of its own reads as it did, a year included
  plain <- ggplot(rows, aes(year, average)) + geom_gla_line() + theme_gla()
  expect_match(plotly::plotly_build(gla_plotly(plain))$x$data[[1]]$text[1],
               "^year: 2,015.0<br>average: 43,473$")
})

test_that("a map's value is given to the fill scale's labels unrounded", {
  short <- label_gla_pounds(short = TRUE)
  scale <- scale_fill_gla_c(labels = short)
  expect_equal(area_value_labels(scale, c(48154.98, 36553.67)), c("£48.2k", "£36.6k"))
  # a scale with no labels of its own keeps four significant figures
  expect_equal(area_value_labels(scale_fill_gla_c(), c(48154.98, 0.123456)), c("48,150", "0.1235"))
})
