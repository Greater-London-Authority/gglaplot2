test_that("theme_gla is a complete theme a plot can build with", {
  th <- theme_gla()
  expect_s3_class(th, "theme")
  p <- ggplot(mtcars, aes(wt, mpg)) + geom_point() + th
  expect_no_error(build(p))
})

test_that("the theme reads the chart tokens", {
  th <- theme_gla()
  expect_equal(th$plot.background$fill, unname(gla_token("chart-surface")))
  expect_equal(th$panel.grid.major.y$colour, unname(gla_token("chart-grid")))
  expect_equal(th$axis.text$colour, unname(gla_token("chart-label-muted")))
  expect_equal(th$plot.title$colour, unname(gla_token("text")))
  expect_equal(th$plot.title.position, "plot")

  dark <- theme_gla(theme = "dark")
  expect_equal(dark$plot.background$fill, unname(gla_token("chart-surface", "dark")))
  expect_equal(dark$geom@accent, unname(gla_token("data-primary", "dark")))
})

test_that("the type sizes are the chart roles, in points", {
  th <- theme_gla()
  roles <- gla_type()
  expect_equal(th$plot.title$size, roles$title$size * 0.75)
  expect_equal(th$plot.subtitle$size, roles$subtitle$size * 0.75)
  expect_equal(th$axis.text$size, roles$tick$size * 0.75)
  expect_equal(th$plot.caption$size, roles$caption$size * 0.75)
  # the semibold title is a named Inter family, not a bold face
  expect_equal(th$plot.title$family, "Inter SemiBold")
  expect_equal(th$axis.title$family, "Inter Medium")
  # labels and legend entries are label-md, medium; ticks and the footer regular
  expect_equal(th$legend.text$family, "Inter Medium")
  expect_equal(th$geom@family, "Inter Medium")
  expect_equal(th$text$family, "Inter")
  expect_equal(calc_element("axis.text", th)$family, "Inter")
  expect_equal(calc_element("plot.caption", th)$family, "Inter")
  # line heights from the roles
  expect_equal(th$plot.title$lineheight, roles$title$line_height)
  expect_equal(th$plot.subtitle$lineheight, roles$subtitle$line_height)
  expect_equal(th$plot.caption$lineheight, roles$caption$line_height)
  # scaled from the tick size
  expect_equal(theme_gla(base_size = 28)$plot.title$size, roles$title$size * 2 * 0.75)
})

test_that("without Inter the weights fall back to faces on the base family", {
  th <- withr::with_options(list(gglaplot2.font = "sans"), theme_gla())
  expect_equal(th$plot.title$family, "")
  expect_equal(th$plot.title$face, "bold")
  expect_equal(th$axis.title$face, "plain")
})

test_that("gridlines go on one axis and the axis line on the other", {
  y <- theme_gla(gridlines = "y")
  expect_s3_class(y$panel.grid.major.y, "element_line")
  expect_s3_class(y$panel.grid.major.x, "element_blank")
  expect_s3_class(y$axis.line.x, "element_blank")
  expect_s3_class(y$axis.line.y, "element_line")

  x <- theme_gla(gridlines = "x")
  expect_s3_class(x$panel.grid.major.x, "element_line")
  expect_s3_class(x$axis.line.y, "element_blank")
  expect_s3_class(x$axis.line.x, "element_line")

  none <- theme_gla(gridlines = "none")
  expect_s3_class(none$panel.grid.major.x, "element_blank")
  expect_s3_class(none$panel.grid.major.y, "element_blank")
})

test_that("axis titles are off on y by default, as on the web charts", {
  th <- theme_gla()
  expect_s3_class(th$axis.title.y, "element_blank")
  expect_s3_class(th$axis.title.x, "element_text")
  both <- theme_gla(axis_titles = "both")
  expect_s3_class(both$axis.title.y, "element_text")
  none <- theme_gla(axis_titles = "none")
  expect_s3_class(none$axis.title.x, "element_blank")
})

test_that("the geom defaults are the design system's marks", {
  g <- theme_gla()$geom
  expect_equal(g@accent, unname(gla_token("data-primary")))
  expect_equal(g@paper, unname(gla_token("chart-surface")))
  expect_equal(g@ink, unname(gla_token("chart-label")))
  # a 2px line, a 1px edge
  expect_equal(g@linewidth, 2 * 0.75 / .pt)
  expect_equal(g@borderwidth, 0.75 / .pt)
})

test_that("the map theme strips the axes", {
  th <- theme_gla_map()
  expect_s3_class(th$axis.text, "element_blank")
  expect_s3_class(th$panel.grid, "element_blank")
  expect_equal(th$legend.position, "right")
})

test_that("gla_breaks aims for four", {
  b <- gla_breaks()(c(0, 100))
  expect_true(length(b) >= 3 && length(b) <= 6)
})

test_that("gla_breaks keeps to multiples of its accuracy", {
  expect_equal(gla_breaks()(c(0, 2)), c(0, 0.5, 1, 1.5, 2))
  expect_equal(gla_breaks(accuracy = 1)(c(0, 2)), c(0, 1, 2))
  # breaks that are already multiples are the same breaks
  expect_equal(gla_breaks(accuracy = 1)(c(0, 100)), gla_breaks()(c(0, 100)))
  expect_equal(gla_breaks(accuracy = 0.5)(c(0, 2)), c(0, 0.5, 1, 1.5, 2))
  expect_equal(gla_breaks(accuracy = 0.1)(c(0, 0.3)), gla_breaks()(c(0, 0.3)))
  # otherwise about as many, from the multiples the axis holds
  expect_equal(gla_breaks()(c(-3, 3)), c(-2.5, 0, 2.5))
  expect_equal(gla_breaks(accuracy = 1)(c(-3, 3)), c(-2, 0, 2))
  expect_equal(gla_breaks(accuracy = 1)(c(0, 7)), c(0, 2, 4, 6))
  expect_equal(gla_breaks(accuracy = 0.1)(c(0, 0.7)), c(0, 0.2, 0.4, 0.6))
  # the data's own units: proportions labelled as whole per cents
  expect_equal(gla_breaks(accuracy = 0.01)(c(0, 0.02)), c(0, 0.01, 0.02))
  # a fine accuracy on large values loses nothing to floating point
  expect_length(gla_breaks(accuracy = 0.1)(c(1e7, 1e7 + 0.3)), 4)
})

test_that("gla_breaks leaves an axis finer than its accuracy as it is", {
  expect_equal(gla_breaks(accuracy = 1)(c(0, 0.4)), gla_breaks()(c(0, 0.4)))
  # one whole number in the limits: the breaks stay, so the axis keeps its ticks
  expect_equal(gla_breaks(accuracy = 1)(c(4.2, 5.4)), gla_breaks()(c(4.2, 5.4)))
  expect_equal(gla_breaks(accuracy = 1)(c(-0.06, 0.93)), gla_breaks()(c(-0.06, 0.93)))
  # limits with nothing to work from are passed through
  expect_equal(gla_breaks(accuracy = 1)(c(3, 3)), gla_breaks()(c(3, 3)))
  expect_equal(gla_breaks(accuracy = 1)(c(NA_real_, NA_real_)), gla_breaks()(c(NA_real_, NA_real_)))
})

test_that("an axis two or more wide draws whole numbers and at least two of them", {
  drawn <- function(low, high) {
    d <- data.frame(x = 1:2, y = c(low, high))
    p <- ggplot2::ggplot(d, ggplot2::aes(x, y)) + ggplot2::geom_point() +
      ggplot2::scale_y_continuous(breaks = gla_breaks(accuracy = 1))
    b <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y$breaks
    b[!is.na(b)]
  }
  expect_equal(drawn(0, 2), c(0, 1, 2))
  for (low in c(-7.3, -0.4, 0, 0.3, 4.2, 11.8)) {
    for (width in c(2, 2.6, 3.1, 4.5, 6, 9.7, 23)) {
      b <- drawn(low, low + width)
      expect_true(all(abs(b - round(b)) < 1e-8), info = paste(low, width))
      expect_gte(length(b), 2)
      expect_lte(length(b), 6)
    }
  }
  # an axis that holds one whole number keeps the ticks it had
  expect_gte(length(drawn(4.2, 5.4)), 2)
})

test_that("gla_breaks with an accuracy takes a scale's n.breaks", {
  d <- data.frame(x = 1:4, y = c(0, 20, 10, 5))
  p <- ggplot2::ggplot(d, ggplot2::aes(x, y)) + ggplot2::geom_point()
  expect_no_warning(
    built <- ggplot2::ggplot_build(
      p + ggplot2::scale_y_continuous(breaks = gla_breaks(accuracy = 1), n.breaks = 10)
    )
  )
  # ten asked for: more than the four it aims for unasked, and still whole
  breaks <- built$layout$panel_params[[1]]$y$breaks
  expect_gt(length(breaks), 6)
  expect_true(all(breaks == round(breaks)))
  # a binned scale sets n.breaks itself
  expect_no_warning(ggplot2::ggplot_build(
    p + ggplot2::scale_y_binned(breaks = gla_breaks(accuracy = 1))
  ))
})

test_that("gla_breaks refuses an accuracy that is not one positive number", {
  expect_error(gla_breaks(accuracy = 0), "one number above 0")
  expect_error(gla_breaks(accuracy = c(1, 2)), "one number above 0")
  expect_error(gla_breaks(accuracy = "1"), "one number above 0")
})

test_that("the title carries an eyebrow and the footer sets its labels in bold", {
  th <- theme_gla()
  expect_s3_class(th$plot.title, "gglaplot2::element_gla_title")
  expect_s3_class(th$plot.caption, "gglaplot2::element_gla_caption")
  expect_equal(th$plot.title$eyebrow$size, gla_type()$eyebrow$size * 0.75)
  expect_equal(th$plot.caption$label$face, "bold")
  p <- ggplot(mtcars, aes(wt, mpg)) + geom_point() +
    gla_labs(eyebrow = "Cars", title = "Title", source = "ONS", note = "Provisional",
             byline = "GLA") + th
  g <- with_device(ggplotGrob(p))
  title <- g$grobs[[which(g$layout$name == "title")]]
  expect_s3_class(title, "gla_stack")
  expect_length(title$children, 2)
  caption <- g$grobs[[which(g$layout$name == "caption")]]
  expect_s3_class(caption, "gla_stack")
  # byline, two labelled lines, the gaps between and the margins round them
  kinds <- vapply(caption$children, function(x) class(x$children[[1]])[1], character(1))
  expect_equal(sum(kinds == "gla_beside"), 2)
  # a base line has its label in bold as the source and the note do
  b <- ggplot(mtcars, aes(wt, mpg)) + geom_point() +
    gla_labs(title = "Title", source = "Survey", note = "Weighted", base = "all adults") + th
  caption <- with_device(ggplotGrob(b))
  caption <- caption$grobs[[which(caption$layout$name == "caption")]]
  kinds <- vapply(caption$children, function(x) class(x$children[[1]])[1], character(1))
  expect_equal(sum(kinds == "gla_beside"), 3)
  # a plain title or footer draws as ggplot2 would
  q <- ggplot(mtcars, aes(wt, mpg)) + geom_point() + gla_labs(title = "Title", byline = "GLA") + th
  g <- with_device(ggplotGrob(q))
  expect_s3_class(g$grobs[[which(g$layout$name == "title")]], "titleGrob")
  expect_s3_class(g$grobs[[which(g$layout$name == "caption")]], "titleGrob")
  # an element_text added afterwards keeps the eyebrow
  over <- th + theme(plot.title = element_text(size = 30))
  el <- calc_element("plot.title", over)
  expect_s3_class(el, "gglaplot2::element_gla_title")
  expect_equal(el$size, 30)
  expect_no_error(draw(p + theme(plot.title = element_text(colour = "red"))))
})
