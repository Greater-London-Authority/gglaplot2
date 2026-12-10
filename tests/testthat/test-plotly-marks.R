skip_if_not_installed("plotly")

built_of <- function(p, ...) plotly::plotly_build(gla_plotly(p, ...))$x

test_that("a chart drawn light converts light whatever the mode it is converted in", {
  bars <- function(theme) {
    ggplot(gla_yearly[gla_yearly$year >= 2020, ], aes(factor(year), average, fill = series)) +
      geom_gla_col(position = "dodge") + scale_fill_gla(theme = theme) + theme_gla(theme = theme)
  }
  surface <- function(theme) unname(gla_token("chart-surface", theme))
  light <- with_gla_mode("dark", built_of(bars("light")))
  expect_equal(light$layout$paper_bgcolor, surface("light"))
  expect_equal(light$layout$xaxis$tickfont$color, chart_tokens("light")$label_muted)
  dark <- with_gla_mode("light", built_of(bars("dark")))
  expect_equal(dark$layout$paper_bgcolor, surface("dark"))
  # a chart on neither surface takes the mode
  other <- ggplot(mtcars, aes(wt, mpg)) + geom_point() + theme_grey()
  expect_equal(with_gla_mode("dark", built_of(other))$layout$paper_bgcolor, surface("dark"))
  expect_equal(with_gla_mode("light", built_of(other))$layout$paper_bgcolor, surface("light"))
  # and the surface asked for is the one given
  expect_equal(built_of(bars("light"), theme = "dark")$layout$paper_bgcolor, surface("dark"))
})

test_that("a paired dot plot's connectors are arrows that stop short of the markers", {
  d <- gla_yearly[gla_yearly$year %in% c(2015, 2024), ]
  d$year <- factor(d$year)
  p <- ggplot(d, aes(average, series, colour = year)) + geom_gla_paired() + scale_colour_gla() +
    theme_gla(gridlines = "x")
  x <- built_of(p)
  # the markers are the only traces, so the pointer reads the period too
  expect_equal(vapply(x$data, function(t) t$mode, character(1)), c("markers", "markers"))
  expect_match(x$data[[1]]$text[1], "^2015<br>")
  arrows <- Filter(function(a) isTRUE(a$showarrow), x$layout$annotations)
  expect_equal(length(arrows), 3)
  first <- d[d$year == "2015", ]
  last <- d[d$year == "2024", ]
  # from the first value to the second, in the context colour
  expect_equal(sort(vapply(arrows, function(a) a$ax, numeric(1))), sort(first$average))
  expect_equal(sort(vapply(arrows, function(a) a$x, numeric(1))), sort(last$average))
  context <- grDevices::col2rgb(gla_token("data-context"))
  expect_equal(as.vector(grDevices::col2rgb(arrows[[1]]$arrowcolor)), as.vector(context))
  expect_equal(arrows[[1]][c("xref", "yref", "axref", "ayref")],
               list(xref = "x", yref = "y", axref = "x", ayref = "y"))
  # the 7px inset at both ends, and a head: plotly's chevron at the angle
  # of the static chart's open head, sized for barbs of 15px. Measured in
  # Chrome the head is 14.3px along the arrow and 13.4px across, where the
  # static chart's is 13.2px by 14.1px.
  expect_equal(arrows[[1]]$standoff, 7)
  expect_equal(arrows[[1]]$startstandoff, 7)
  expect_equal(arrows[[1]]$arrowhead, 5)
  expect_equal(arrows[[1]]$arrowsize * arrows[[1]]$arrowwidth * 6.7, 15)
  plain <- built_of(ggplot(d, aes(average, series, colour = year)) +
                      geom_gla_paired(arrow = FALSE, inset = 4) + theme_gla())
  arrows <- Filter(function(a) isTRUE(a$showarrow), plain$layout$annotations)
  expect_equal(arrows[[1]]$arrowhead, 0)
  expect_equal(arrows[[1]]$standoff, 4)
  # under ggplotly() alone the connector is a line, in the context colour
  alone <- plotly::plotly_build(suppressWarnings(plotly::ggplotly(p)))$x
  line <- Filter(function(t) identical(t$mode, "lines"), alone$data)[[1]]
  expect_equal(line$line$color, sprintf("rgba(%d,%d,%d,1)", context[1], context[2], context[3]))
})

test_that("a hollow marker's edge is the width the static chart draws", {
  edge <- function(p, convert = gla_plotly) {
    traces <- plotly::plotly_build(suppressWarnings(convert(p)))$x$data
    marks <- Filter(function(t) grepl("markers", t$mode %||% ""), traces)
    unique(unlist(lapply(marks, function(t) t$marker$line$width)))
  }
  p <- ggplot(gla_yearly, aes(year, average, colour = series)) + scale_colour_gla() + theme_gla()
  # ggplot2 draws a stroke at half of .stroke line widths, each a pixel
  drawn <- function(stroke) stroke * ggplot2::.stroke / 2
  expect_equal(edge(p + geom_gla_marker()), drawn(1))
  expect_equal(edge(p + geom_gla_marker(stroke = 2)), drawn(2))
  expect_equal(edge(p + geom_gla_line() + geom_gla_endpoint()), drawn(1))
  expect_equal(edge(p + geom_gla_marker(), plotly::ggplotly), drawn(1))
})

test_that("the legend keys the series in the order of the scale's limits", {
  p <- ggplot(gla_yearly, aes(year, average, colour = series)) + geom_gla_line() + theme_gla()
  keys <- function(p) {
    traces <- Filter(function(t) isTRUE(t$showlegend), built_of(p)$data)
    rank <- vapply(traces, function(t) t$legendrank %||% 1000, numeric(1))
    vapply(traces, function(t) t$name, character(1))[order(rank)]
  }
  expect_equal(keys(p + scale_colour_gla()), paste("Variable", c("A", "B", "C")))
  turned <- p + scale_colour_gla(limits = paste("Variable", c("C", "B", "A")))
  expect_equal(keys(turned), paste("Variable", c("C", "B", "A")))
  # the marks are drawn in the order they were, each in its own colour
  drawn <- function(p) vapply(built_of(p)$data, function(t) t$name, character(1))
  expect_equal(drawn(turned), drawn(p + scale_colour_gla()))
  # and with the scale's labels
  named <- p + scale_colour_gla(limits = paste("Variable", c("C", "B", "A")),
                                labels = c("Third", "Second", "First"))
  expect_equal(keys(named), c("Third", "Second", "First"))
})

test_that("the plotly helpers style every axis and strip of a faceted chart", {
  p <- ggplot(mtcars, aes(mpg)) + geom_histogram(bins = 10) + facet_wrap(vars(cyl)) +
    gla_labs(title = "A title") + theme_gla()
  styled <- function(...) {
    plotly::plotly_build(ggla_plotly_settings(suppressWarnings(plotly::ggplotly(p)), ...))$x$layout
  }
  dark <- chart_tokens("dark")
  layout <- styled(gla_theme = "inverse")
  for (key in c("xaxis", "xaxis2", "xaxis3", "yaxis")) {
    expect_equal(layout[[key]]$tickfont$color, dark$label_muted)
    expect_equal(layout[[key]]$gridcolor, dark$grid)
  }
  strips <- Filter(function(a) a$text %in% c("4", "6", "8"), layout$annotations)
  expect_equal(length(strips), 3)
  expect_true(all(vapply(strips, function(a) a$font$color, character(1)) == dark$text))
  # the titles of its axes are annotations, which stay unless the caller
  # turns the titles off
  titles <- function(layout) {
    axis <- Filter(function(a) identical(a$annotationType, "axis"), layout$annotations)
    vapply(axis, function(a) a$text, character(1))
  }
  expect_equal(titles(layout), "mpg")
  expect_equal(titles(styled(x_axis_title = TRUE)), "mpg")
  expect_equal(titles(styled(x_axis_title = FALSE)), character())
  both <- p + theme_gla(axis_titles = "both")
  laid <- function(...) {
    plotly::plotly_build(ggla_plotly_layout(suppressWarnings(plotly::ggplotly(both)), ...))$x$layout
  }
  expect_equal(titles(laid()), c("mpg", "count"))
  expect_equal(titles(laid(y_axis_title = FALSE)), "mpg")
  expect_equal(titles(laid(x_axis_title = FALSE, y_axis_title = FALSE)), character())
  # and are set in the axis title's type
  shown <- Filter(function(a) identical(a$annotationType, "axis"), laid()$annotations)
  expect_equal(shown[[1]]$font$color, chart_tokens("light")$text_muted)
})

test_that("a colour bar's labels are set in the typeface", {
  skip_if_not_installed("sf")
  b <- gla_boroughs
  b$v <- seq_len(nrow(b))
  map <- built_of(ggplot(b) + geom_gla_sf(aes(fill = v)) + scale_fill_gla_c() + theme_gla_map())
  bars <- Filter(Negate(is.null), lapply(map$data, function(t) t$marker$colorbar))
  expect_equal(length(bars), 1)
  expect_equal(bars[[1]]$tickfont$family, plotly_family)
  expect_equal(bars[[1]]$tickfont$size, gla_type()$label$size)
})
