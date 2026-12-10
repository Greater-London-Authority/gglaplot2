skip_if_not_installed("plotly")

# expected values here are pixels written out, not rebuilt from the code's
# own constants. Each was checked against the chart drawn in headless
# Chrome at 880 by 440, and the comments give what was measured there.

pixels_of <- function(p, ...) plotly::plotly_build(gla_plotly(p, ...))$x$layout

simple <- function() {
  ggplot(gla_yearly, aes(year, average, colour = series)) + geom_gla_line() + scale_colour_gla()
}

test_that("a simple chart's frame is where it was measured", {
  layout <- pixels_of(simple() + gla_labs(title = "A title", subtitle = "A subtitle",
                                          source = "Demo") + theme_gla())
  # measured: the title block's two lines from y 12 to 59, the legend's box
  # from 68 to 100 and the plot from 100 to 346
  expect_equal(layout$title$pad, list(t = 30, l = 16))
  expect_equal(layout$margin$t, 100)
  expect_equal(layout$legend[c("x", "y", "xanchor", "yanchor")],
               list(x = 0, y = 1, xanchor = "left", yanchor = "bottom"))
  # measured: the tick labels from y 348 to 364, the axis title from 368 to
  # 384, the footer from 410 to 424, and 16px clear under it
  expect_equal(layout$margin$b, 94)
  expect_equal(layout$xaxis$title$standoff, 8)
  footer <- layout$annotations[[length(layout$annotations)]]
  expect_equal(footer[c("x", "y", "xref", "yref", "xanchor", "yanchor", "yshift")],
               list(x = 0, y = 0, xref = "paper", yref = "paper", xanchor = "left",
                    yanchor = "top", yshift = -62))
  expect_equal(layout$margin$r, 16)
})

test_that("a legend along the bottom and a second line of footer are where they were measured", {
  layout <- pixels_of(simple() + labs(x = "Year") +
                        gla_labs(title = "A title", subtitle = "A subtitle", source = "Demo",
                                 note = "A note") + theme_gla(legend = "bottom"))
  # measured: the plot from y 76 to 298, the axis title's text to 336, the
  # legend's box from 342 to 374, and the footer's two lines from 394 to 424
  expect_equal(layout$margin$t, 76)
  expect_equal(layout$margin$b, 142)
  expect_equal(layout$legend$yanchor, "top")
  expect_equal(layout$legend$y * (440 - 76 - 142), -44)
  footer <- layout$annotations[[length(layout$annotations)]]
  expect_equal(footer$yshift, -94)
})

test_that("a reference line's label is set inside the panel's edge, off the line", {
  layout <- pixels_of(simple() + gla_reference_line(y = 30000, label = "Average") +
                        gla_reference_line(x = 2020, label = "Covid") + theme_gla(legend = "none"))
  named <- function(text) Filter(function(a) identical(a$text, text), layout$annotations)[[1]]
  # measured: the panel from x 69 to 864 and y 16 to 392, the rule at y 206
  # and the label's text from x 806 to 858 and y 184 to 200
  across <- named("Average")
  expect_equal(across[c("x", "xref", "xanchor", "xshift", "y", "yref", "yanchor", "yshift")],
               list(x = 1, xref = "x domain", xanchor = "right", xshift = -4, y = 30000,
                    yref = "y", yanchor = "bottom", yshift = 4))
  # measured: the rule at x 507 and the label's text from x 513 to 549 and
  # y 22 to 38
  up <- named("Covid")
  expect_equal(up[c("x", "xref", "xanchor", "xshift", "y", "yref", "yanchor", "yshift")],
               list(x = 2020, xref = "x", xanchor = "left", xshift = 4, y = 1,
                    yref = "y domain", yanchor = "top", yshift = -4))
  expect_false(across$showarrow)
  expect_equal(across$font$size, 14)
  # in a facet each panel's label is at the edge of its own panel
  faceted <- pixels_of(simple() + facet_wrap(vars(series)) +
                         gla_reference_line(y = 30000, label = "Average") +
                         theme_gla(legend = "none"))
  labels <- Filter(function(a) identical(a$text, "Average"), faceted$annotations)
  expect_equal(vapply(labels, function(a) a$xref, character(1)),
               c("x domain", "x2 domain", "x3 domain"))
  expect_true(all(vapply(labels, function(a) {
    a$x == 1 && a$xanchor == "right" && a$xshift == -4 && a$y == 30000 && a$yref == "y" &&
      a$yanchor == "bottom" && a$yshift == 4
  }, logical(1))))
})
