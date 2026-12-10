skip_if_not_installed("plotly")

lined <- function() {
  ggplot(gla_yearly, aes(year, average, colour = series)) + geom_gla_line() + scale_colour_gla()
}

bars <- function() {
  ggplot(data.frame(g = c("a", "b", "c", "d", "e"), v = c(12, 30, 22, 41, 18)), aes(g, v)) +
    geom_gla_col()
}

# the labels of an interactive chart's reference lines, by their text
rule_labels <- function(p, text, ...) {
  layout <- plotly::plotly_build(gla_plotly(p, ...))$x$layout
  list(layout = layout,
       labels = Filter(function(a) identical(a$text, text), layout$annotations))
}

# which side of its rule the saved chart sets each reference label, drawn
# in a panel of the size the interactive chart is laid out for: "before"
# is below a level rule and left of an upright one
saved_sides <- function(p, layout, upright = FALSE) {
  size <- plotly_panel_px(layout, "x", "y")
  with_device({
    g <- ggplotGrob(p)
    panel <- g$grobs[[grep("^panel", g$layout$name)[1]]]
    trees <- Filter(function(x) inherits(x, "gla_reference_label"), panel$children)
    grid::pushViewport(grid::viewport(width = grid::unit(size$width * 0.75, "pt"),
                                      height = grid::unit(size$height * 0.75, "pt")))
    out <- unlist(unname(lapply(trees, function(tree) {
      drawn <- grid::makeContent(tree)$children
      if (!length(drawn)) return(stats::setNames("none", tree$label[1]))
      text <- drawn[[1]]
      over <- if (upright) text$hjust else text$vjust
      stats::setNames(ifelse(over == 1, "before", "after"), text$label)
    })))
    grid::popViewport()
    out
  })
}

above <- list(yanchor = "bottom", yshift = 4)
below <- list(yanchor = "top", yshift = -4)
right <- list(xanchor = "left", xshift = 4)
left <- list(xanchor = "right", xshift = -4)

test_that("a reference label that would leave the top of its panel goes below its rule", {
  # a rule 17px under the top of the panel. plotly sets the label's text
  # 6px off the rule in a box of 16.8px, so above the rule it needs 23px.
  # Measured in Chrome at 880 by 440, the label was at y 39 to 55 across
  # the top of a panel that starts at 44, in the legend's row, and is now
  # at 67 to 83 under the rule at 61.
  top <- rule_labels(lined() + gla_reference_line(y = 43400, label = "Target") + theme_gla(),
                     "Target")
  expect_equal(top$labels[[1]][names(below)], below)
  # the saved chart sets its label 4px off the rule and so turns it under
  # from 15px: a rule 6px under the top has its label below in both
  near <- lined() + coord_cartesian(ylim = c(15000, 45000), expand = FALSE) +
    gla_reference_line(y = 44500, label = "Target") + theme_gla()
  made <- rule_labels(near, "Target")
  expect_equal(made$labels[[1]][names(below)], below)
  expect_equal(unname(saved_sides(near, made$layout)), "before")
  # with room above, and at the foot of the panel where below there is
  # none, it stays above
  level <- lined() + gla_reference_line(y = 30000, label = "Target") + theme_gla()
  mid <- rule_labels(level, "Target")
  expect_equal(mid$labels[[1]][names(above)], above)
  expect_equal(unname(saved_sides(level, mid$layout)), "after")
  low <- rule_labels(lined() + gla_reference_line(y = 16000, label = "Target") + theme_gla(),
                     "Target")
  expect_equal(low$labels[[1]][names(above)], above)
  # in each panel of a facet with free scales, where the rule is near the
  # top of every panel: under the rule, clear of the strips. Measured in
  # Chrome, the labels were at y 58 to 74 over panels that start at 65
  # under strips that end at 63, and are now at 86 to 102.
  p <- lined() + facet_wrap(vars(series), scales = "free") +
    gla_reference_line(y = 43400, label = "Target") + theme_gla()
  free <- rule_labels(p, "Target")
  expect_length(free$labels, 3)
  for (a in free$labels) expect_equal(a[names(below)], below)
  # no mark of the placing reaches the page
  expect_false(any(startsWith(unlist(lapply(free$layout$annotations, names)), ".gla")))
})

test_that("a reference label the right of its panel would cut off goes left of its rule", {
  # a rule at the last year, 36px from the panel's right edge, with a label
  # 38px wide. Measured in Chrome at 880 by 440 the label was at x 834 to
  # 872 across the edge of a panel that ends at 864 and is now at 784 to
  # 822, left of the rule at 828.
  p <- lined() + gla_reference_line(x = 2024, label = "Latest") + theme_gla()
  last <- rule_labels(p, "Latest")
  expect_equal(last$labels[[1]][names(left)], left)
  expect_equal(unname(saved_sides(p, last$layout, upright = TRUE)), "before")
  q <- lined() + gla_reference_line(x = 2020, label = "Latest") + theme_gla()
  mid <- rule_labels(q, "Latest")
  expect_equal(mid$labels[[1]][names(right)], right)
  expect_equal(unname(saved_sides(q, mid$layout, upright = TRUE)), "after")
  # the room is the width the chart is laid out for: a longer label has
  # it at 880px and not at 400px
  long <- lined() + gla_reference_line(x = 2022, label = "A long label here") + theme_gla()
  expect_equal(rule_labels(long, "A long label here")$labels[[1]][names(right)], right)
  expect_equal(rule_labels(long, "A long label here", width = 400)$labels[[1]][names(left)], left)
  # the label of a projection stays right of where the projection starts
  projected <- plotly::plotly_build(gla_plotly(
    lined() + annotate_gla_projection(from = 2023.8) + theme_gla()
  ))$x$layout$annotations
  word <- Filter(function(a) grepl("Projected", a$text), projected)[[1]]
  expect_equal(word[names(right)], right)
})

test_that("under coord_flip() a reference label follows its rule", {
  # a value's rule stands upright, its label at the top of the panel and
  # right of it. Measured in Chrome at 880 by 440 the label is at x 539 to
  # 591 and y 22 to 38, beside the rule at 533; it was placed at 25 on the
  # axis of the categories and not drawn.
  p <- bars() + coord_flip() + gla_reference_line(y = 25, label = "Average") + theme_gla()
  value <- rule_labels(p, "Average")
  expect_equal(value$labels[[1]][c("x", "xref", "y", "yref", "yanchor", "yshift")],
               list(x = 25, xref = "x", y = 1, yref = "y domain", yanchor = "top", yshift = -4))
  expect_equal(value$labels[[1]][names(right)], right)
  expect_equal(unname(saved_sides(p, value$layout, upright = TRUE)), "after")
  # a category's rule lies level, its label at the right edge above it
  q <- bars() + coord_flip() + gla_reference_line(x = 2, label = "Second") + theme_gla()
  level <- rule_labels(q, "Second")
  expect_equal(level$labels[[1]][c("x", "xref", "xanchor", "xshift", "y", "yref")],
               list(x = 1, xref = "x domain", xanchor = "right", xshift = -4, y = 2, yref = "y"))
  expect_equal(level$labels[[1]][names(above)], above)
  expect_equal(unname(saved_sides(q, level$layout)), "after")
  # in each panel of a facet
  faceted <- ggplot(gla_yearly[gla_yearly$year %in% c(2015, 2024), ], aes(series, average)) +
    geom_gla_col() + coord_flip() + facet_wrap(vars(year)) +
    gla_reference_line(y = 20000, label = "Ref") + theme_gla()
  panels <- rule_labels(faceted, "Ref")$labels
  expect_equal(vapply(panels, function(a) a$xref, character(1)), c("x", "x2"))
  expect_true(all(vapply(panels, function(a) a$x == 20000 && a$yref == "y domain", logical(1))))
})

test_that("a rule outside the panel has no label", {
  p <- lined() + coord_cartesian(ylim = c(25000, 40000)) +
    gla_reference_line(y = 43400, label = "Outside") +
    gla_reference_line(y = 30000, label = "Inside") + theme_gla()
  made <- rule_labels(p, "Outside")
  expect_length(made$labels, 0)
  expect_length(rule_labels(p, "Inside")$labels, 1)
  expect_equal(saved_sides(p, made$layout), c(Outside = "none", Inside = "after"))
  # nor an upright one
  q <- lined() + coord_cartesian(xlim = c(2015, 2020)) +
    gla_reference_line(x = 2022, label = "Outside") + theme_gla()
  expect_length(rule_labels(q, "Outside")$labels, 0)
  # a panel that does not clip keeps it
  open <- lined() + coord_cartesian(ylim = c(25000, 40000), clip = "off") +
    gla_reference_line(y = 43400, label = "Outside") + theme_gla()
  expect_length(rule_labels(open, "Outside")$labels, 1)
})
