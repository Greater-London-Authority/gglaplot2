skip_if_not_installed("plotly")

layout_of <- function(p, ...) plotly::plotly_build(gla_plotly(p, ...))$x$layout

lines_chart <- function() {
  ggplot(gla_yearly, aes(year, average, colour = series)) + geom_gla_line() + scale_colour_gla()
}

footer_of <- function(layout) layout$annotations[[length(layout$annotations)]]

test_that("a legend along the top has its own room under the title block", {
  p <- lines_chart() + gla_labs(title = "A title", subtitle = "A subtitle")
  keyed <- layout_of(p + theme_gla())
  bare <- layout_of(p + theme_gla(legend = "none"))
  room <- plotly_room()
  # the legend's row in place of the 8px the block stands above the chart
  expect_equal(keyed$margin$t, bare$margin$t - 8 + room$legend)
  # against the plot, where plotly places it to the pixel
  expect_equal(keyed$legend[c("y", "yanchor")], list(y = 1, yanchor = "bottom"))
  # a chart with one series draws no legend and keeps no room for one
  one <- ggplot(gla_yearly[gla_yearly$series == "Variable A", ], aes(year, average)) +
    geom_gla_line() + gla_labs(title = "A title", subtitle = "A subtitle") + theme_gla()
  expect_equal(layout_of(one)$margin$t, bare$margin$t)
})

test_that("a title broken over lines takes a line more for each break", {
  p <- lines_chart() + theme_gla(legend = "none")
  one <- layout_of(p + gla_labs(title = "A title", subtitle = "A subtitle"))
  two <- layout_of(p + gla_labs(title = "A title broken\nover two lines", subtitle = "A subtitle"))
  three <- layout_of(p + gla_labs(title = "A title", subtitle = "A subtitle\nin\nthree"))
  step <- 1.3 * gla_type()$title$size
  expect_equal(two$margin$t, one$margin$t + step)
  expect_equal(three$margin$t, one$margin$t + 2 * step)
})

test_that("the strips of a facet and an axis at the top stand under the title block", {
  p <- lines_chart() + gla_labs(title = "A title") + theme_gla(legend = "none")
  room <- plotly_room()
  plain <- layout_of(p)
  faceted <- layout_of(p + facet_wrap(vars(series)))
  expect_equal(faceted$margin$t, plain$margin$t + room$strip)
  # with no title the strips still have the margin to stand in
  untitled <- layout_of(lines_chart() + facet_wrap(vars(series)) + theme_gla(legend = "none"))
  expect_equal(untitled$margin$t, 16 + room$strip)
  # an x axis at the top takes its tick labels' room, and its title's
  top <- layout_of(p + scale_x_continuous(position = "top"))
  expect_equal(top$xaxis$side, "top")
  expect_equal(top$margin$t, plain$margin$t + room$tick + room$axis_title)
  untitled <- layout_of(p + scale_x_continuous(position = "top") + labs(x = NULL))
  expect_equal(untitled$margin$t, plain$margin$t + room$tick)
  # and the strips of a facet stand above it
  both <- layout_of(p + facet_wrap(vars(series)) + scale_x_continuous(position = "top"))
  strips <- Filter(function(a) a$text %in% unique(gla_yearly$series), both$annotations)
  expect_equal(length(strips), 3)
  expect_true(all(vapply(strips, function(a) a$yshift, numeric(1)) == room$tick + room$axis_title))
})

test_that("a legend clear of the plot is placed for the chart's height", {
  p <- lines_chart() + facet_wrap(vars(series)) + gla_labs(title = "A title") + theme_gla()
  room <- plotly_room()
  placed <- function(layout, height) {
    1 + room$strip / (height - layout$margin$t - layout$margin$b)
  }
  given <- layout_of(p, height = 600)
  expect_equal(given$legend$y, placed(given, 600))
  # without a height, the one a chart is saved at
  default <- layout_of(p)
  expect_equal(default$legend$y, placed(default, 440))
  expect_gt(default$legend$y, given$legend$y)
})

test_that("the footer and a legend along the bottom stand under the axis and its title", {
  p <- lines_chart() + gla_labs(title = "A title", source = "Demo")
  room <- plotly_room()
  untitled <- layout_of(p + labs(x = NULL) + theme_gla())
  titled <- layout_of(p + labs(x = "Year") + theme_gla())
  expect_equal(footer_of(untitled)$yshift, -(room$tick + room$gap))
  expect_equal(footer_of(titled)$yshift, -(room$tick + room$axis_title + room$gap))
  expect_equal(titled$xaxis$title$standoff, room$standoff)
  expect_equal(titled$margin$b, room$tick + room$axis_title + room$gap + room$footer + 16)
  # a second line of the footer is a line more of margin
  noted <- layout_of(p + labs(x = "Year") + gla_labs(source = "Demo", note = "A note") +
                       theme_gla())
  expect_equal(noted$margin$b, titled$margin$b + room$footer)
  # the legend under the axis title, the footer under the legend
  below <- layout_of(p + labs(x = "Year") + theme_gla(legend = "bottom"), height = 500)
  under <- room$tick + room$axis_title
  expect_equal(below$legend$y, -under / (500 - below$margin$t - below$margin$b))
  expect_equal(footer_of(below)$yshift, -(under + room$legend + room$gap))
  expect_equal(below$margin$b, titled$margin$b + room$legend)
  # a map has no axis, so its legend along the bottom is against the plot
  skip_if_not_installed("sf")
  b <- gla_boroughs
  b$group <- rep(c("Inner", "Outer"), length.out = nrow(b))
  map <- layout_of(ggplot(b) + geom_gla_sf(aes(fill = group)) + scale_fill_gla() +
                     gla_labs(source = "Demo") + theme_gla_map(legend = "bottom"))
  expect_equal(map$legend$y, 0)
  expect_equal(footer_of(map)$yshift, -(room$legend + room$gap))
})

test_that("the axis titles of a faceted chart are inside the margins", {
  p <- ggplot(mtcars, aes(wt, mpg)) + geom_gla_dot() + facet_wrap(vars(cyl)) +
    gla_labs(x = "Weight (1,000 lb)", y = "Miles per gallon", source = "Motor Trend") +
    theme_gla(axis_titles = "both")
  layout <- layout_of(p)
  room <- plotly_room()
  titles <- Filter(function(a) identical(a$annotationType, "axis"), layout$annotations)
  x <- Filter(function(a) a$text == "Weight (1,000 lb)", titles)[[1]]
  y <- Filter(function(a) a$text == "Miles per gallon", titles)[[1]]
  # under the tick labels and above the footer
  expect_lte(x$yshift, -room$tick)
  expect_lte(footer_of(layout)$yshift, x$yshift - room$axis_title)
  expect_gte(layout$margin$l, abs(y$xshift) + room$axis_title)
})

test_that("the strips of facet_grid() rows stay beside the last panel", {
  p <- ggplot(mtcars, aes(wt, mpg)) + geom_gla_dot() +
    facet_grid(rows = vars(am), cols = vars(cyl)) + theme_gla()
  layout <- layout_of(p)
  strip <- function(text) Filter(function(a) identical(a$text, text), layout$annotations)[[1]]
  # in the right margin, each from the top of its row
  expect_equal(vapply(c("0", "1"), function(t) strip(t)$x, numeric(1)), c(`0` = 1, `1` = 1))
  expect_equal(strip("0")$y, layout$yaxis$domain[2])
  expect_equal(strip("1")$y, layout$yaxis2$domain[2])
  expect_equal(strip("0")$yanchor, "top")
  expect_gte(layout$margin$r, 16 + plotly_room()$strip)
  # the strips of the columns are still at the left of their panels
  expect_equal(vapply(c("4", "6", "8"), function(t) strip(t)$x, numeric(1)),
               c(`4` = layout$xaxis$domain[1], `6` = layout$xaxis2$domain[1],
                 `8` = layout$xaxis3$domain[1]))
})

test_that("end labels are pushed apart by a label's height at the chart's height", {
  p <- lines_chart() + geom_gla_endlabel(aes(label = series)) + theme_gla(legend = "none")
  ends <- function(height) {
    layout <- layout_of(p, height = height)
    labels <- Filter(function(a) identical(a$yref, "y"), layout$annotations)
    y <- sort(vapply(labels, function(a) a$y, numeric(1)))
    # what separates neighbours, in pixels of the plot
    plot <- height - layout$margin$t - layout$margin$b
    diff(y) * plot / diff(layout$yaxis$range)
  }
  height <- 1.2 * gla_type()$label$size
  # on a short chart the three series end within a label's height of each
  # other and each is pushed a label from the next; on a tall one only the
  # closest two are, and no further than that
  expect_equal(ends(280), rep(height, 2))
  expect_equal(min(ends(900)), height)
  expect_gt(max(ends(900)), height)
  # the mark that carries the labels to the dodge does not reach the page
  marks <- unlist(lapply(layout_of(p)$annotations, names))
  expect_false(any(startsWith(marks, ".gla")))
  # and a layer that asks for none is left where its points are
  still <- lines_chart() + geom_gla_endlabel(aes(label = series), dodge = FALSE) +
    theme_gla(legend = "none")
  last <- gla_yearly[gla_yearly$year == max(gla_yearly$year), ]
  labels <- Filter(function(a) identical(a$yref, "y"), layout_of(still, height = 280)$annotations)
  expect_equal(sort(vapply(labels, function(a) a$y, numeric(1))), sort(last$average))
})

test_that("a y axis the scale puts on the right is drawn there", {
  p <- lines_chart() + theme_gla(legend = "none")
  left <- layout_of(p)
  right <- layout_of(p + scale_y_continuous(position = "right"))
  expect_null(left$yaxis$side)
  expect_equal(right$yaxis$side, "right")
  # with the room for its labels
  expect_equal(right$margin$r, left$margin$l)
  expect_equal(right$margin$l, 16)
})

test_that("a legend down the right stands clear of a y axis on the right", {
  p <- lines_chart() + theme_gla(legend = "right")
  # beside the plot, where a y axis on the left leaves it
  beside <- layout_of(p)$legend
  expect_null(beside$xref)
  expect_equal(beside[c("x", "xanchor", "orientation")],
               list(x = 1.02, xanchor = "left", orientation = "v"))
  # against the right edge of the chart, where plotly gives the legend and
  # the axis each their room. Measured in Chrome at 880 by 440 with labels
  # in pounds: the tick labels span x 693.8 to 744.4 and the legend's box
  # starts at 770, where beside the plot it started at 757.5 over labels
  # that ran to 797.4.
  edge <- layout_of(p + scale_y_continuous(position = "right", labels = label_gla_pounds()))$legend
  expect_equal(edge[c("x", "xref", "xanchor", "orientation", "y", "yanchor")],
               list(x = 1, xref = "container", xanchor = "right", orientation = "v", y = 1,
                    yanchor = "top"))
})

test_that("an x axis at the top of a facet of several rows is drawn over the first row", {
  dots <- ggplot(mtcars, aes(wt, mpg)) + geom_gla_dot() + scale_x_continuous(position = "top") +
    theme_gla()
  room <- plotly_room()
  strip_shift <- function(layout, text) {
    Filter(function(a) identical(a$text, text), layout$annotations)[[1]]$yshift %||% 0
  }
  # six panels in two rows: each column's axis is tied to the first row,
  # whose strips stand above it, and the strips of the second row stay
  # against their panels. Measured in Chrome at 880 by 440, the tick labels
  # are at y 61 to 77 over a first row that starts at 81, and the second
  # row's strips at 239 to 255 over panels that start at 257.
  wrapped <- layout_of(dots + facet_wrap(vars(carb)))
  expect_equal(wrapped$yaxis$domain[2], 1)
  for (key in c("xaxis", "xaxis2", "xaxis3")) {
    expect_equal(wrapped[[key]]$side, "top")
    expect_equal(wrapped[[key]]$anchor, "y")
  }
  expect_equal(strip_shift(wrapped, "1"), room$tick + room$axis_title)
  expect_equal(strip_shift(wrapped, "4"), 0)
  expect_equal(wrapped$margin$t, 16 + room$tick + room$axis_title + room$strip)
  # the same for the rows of facet_grid()
  grid <- layout_of(dots + facet_grid(rows = vars(am), cols = vars(cyl)))
  expect_equal(grid$xaxis2$anchor, "y")
  # with a free x scale every panel has an axis of its own over it, and
  # each strip stands above its panel's
  free <- layout_of(dots + facet_wrap(vars(carb), scales = "free_x"))
  expect_equal(vapply(paste0("xaxis", c("", 2:6)), function(key) free[[key]]$anchor, character(1)),
               c(xaxis = "y", xaxis2 = "y", xaxis3 = "y", xaxis4 = "y2", xaxis5 = "y2",
                 xaxis6 = "y2"))
  expect_equal(strip_shift(free, "1"), room$tick + room$axis_title)
  expect_equal(strip_shift(free, "4"), room$tick)
  # one row is as it was
  one <- layout_of(lines_chart() + facet_wrap(vars(series)) + scale_x_continuous(position = "top") +
                     theme_gla(legend = "none"))
  expect_equal(one$xaxis3$anchor, "y")
})

test_that("the title block stands the same step above the chart whatever is in it", {
  p <- lines_chart() + theme_gla(legend = "none")
  top <- function(...) layout_of(p + gla_labs(...))$margin$t
  # plotly sets every line of the block 26px under the last, whichever
  # role it is, and a block of one line 14px lower than the first of
  # several. Measured in Chrome at 880 by 440, the bottom of the block's
  # last line and the top of the plot are, in this order: 34 and 51, 59 and
  # 76, 56 and 73, 81 and 98, 31.4 and 48, 29 and 46. All are 17px apart,
  # where a block of one line was 3 to 4px above the plot.
  expect_equal(top(title = "Title"), 51)
  expect_equal(top(title = "Title", subtitle = "Subtitle"), 76)
  expect_equal(top(eyebrow = "Eyebrow", title = "Title"), 73)
  expect_equal(top(eyebrow = "Eyebrow", title = "Title", subtitle = "Subtitle"), 98)
  expect_equal(top(subtitle = "Only a subtitle"), 48)
  expect_equal(top(eyebrow = "Only an eyebrow"), 46)
  # and a legend along the top takes its row in place of the 8px step
  keyed <- layout_of(lines_chart() + gla_labs(title = "Title") + theme_gla())
  expect_equal(keyed$margin$t, 51 - 8 + 32)
})

test_that("a label at the edge of the panel keeps the size it was set at", {
  p <- lines_chart() + annotate_gla_projection(from = 2022) +
    geom_gla_endlabel(aes(label = series)) + theme_gla(legend = "none")
  size <- function(layout, text) {
    Filter(function(a) identical(a$text, text), layout$annotations)[[1]]$font$size
  }
  layout <- layout_of(p)
  # the projection's label is set in the small tick role, an end label in
  # the label role
  expect_equal(size(layout, "Projected →"), 11)
  expect_equal(size(layout, "Variable A"), gla_type()$label$size)
  large <- layout_of(lines_chart() + geom_gla_endlabel(aes(label = series), size = 5) +
                       theme_gla(legend = "none"))
  expect_equal(size(large, "Variable A"), round(5 * ggplot2::.pt * 96 / 72))
})
