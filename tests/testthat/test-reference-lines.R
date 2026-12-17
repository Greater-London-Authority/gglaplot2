# the labels of a plot's reference lines as they are drawn in a panel of a
# given size in points
reference_labels <- function(p, width = 400, height = 300) {
  with_device({
    g <- ggplotGrob(p)
    panel <- g$grobs[[which(g$layout$name == "panel")]]
    trees <- Filter(function(x) inherits(x, "gla_reference_label"), panel$children)
    grid::pushViewport(grid::viewport(width = grid::unit(width, "pt"),
                                      height = grid::unit(height, "pt")))
    out <- do.call(rbind, lapply(trees, function(tree) {
      drawn <- grid::makeContent(tree)$children
      if (!length(drawn)) return(NULL)
      text <- drawn[[1]]
      data.frame(label = text$label,
                 x = grid::convertX(text$x, "pt", valueOnly = TRUE),
                 y = grid::convertY(text$y, "pt", valueOnly = TRUE),
                 hjust = text$hjust, vjust = text$vjust)
    }))
    grid::popViewport()
    out
  })
}

yearly <- ggplot(gla_yearly, aes(year, average, colour = series)) + geom_gla_line() + theme_gla()
gap <- 3

test_that("a reference line's label sits at the right edge above it, or at the top beside it", {
  p <- yearly + gla_reference_line(30000, "Target") + gla_reference_line(x = 2020, label = "Then")
  drawn <- reference_labels(p)
  ranges <- build(p)$layout$panel_params[[1]]
  across <- (2020 - ranges$x.range[1]) / diff(ranges$x.range)
  up <- (30000 - ranges$y.range[1]) / diff(ranges$y.range)
  target <- drawn[drawn$label == "Target", ]
  expect_equal(c(target$x, target$y), c(400 - gap, up * 300 + gap))
  expect_equal(c(target$hjust, target$vjust), c(1, 0))
  then <- drawn[drawn$label == "Then", ]
  expect_equal(c(then$x, then$y), c(across * 400 + gap, 300 - gap))
  expect_equal(c(then$hjust, then$vjust), c(0, 1))
})

test_that("under coord_flip() the labels follow their rules", {
  p <- yearly + gla_reference_line(30000, "Target") + gla_reference_line(x = 2020, label = "Then") +
    coord_flip()
  drawn <- reference_labels(p)
  ranges <- build(p)$layout$panel_params[[1]]
  # the value axis runs across the panel now and the years up it
  across <- (30000 - ranges$x.range[1]) / diff(ranges$x.range)
  up <- (2020 - ranges$y.range[1]) / diff(ranges$y.range)
  # the rule at 30,000 stands upright: its label is at the top, to its right
  target <- drawn[drawn$label == "Target", ]
  expect_equal(c(target$x, target$y), c(across * 400 + gap, 300 - gap))
  expect_equal(c(target$hjust, target$vjust), c(0, 1))
  # the rule at 2020 lies level: its label is at the right edge, above it
  then <- drawn[drawn$label == "Then", ]
  expect_equal(c(then$x, then$y), c(400 - gap, up * 300 + gap))
  expect_equal(c(then$hjust, then$vjust), c(1, 0))
})

test_that("a label the panel would cut off goes to the other side of its rule", {
  # an upright rule at the last year has no room to its right
  last <- reference_labels(yearly + gla_reference_line(x = 2024, label = "Final year"))
  ranges <- build(yearly)$layout$panel_params[[1]]
  across <- (2024 - ranges$x.range[1]) / diff(ranges$x.range)
  expect_equal(last$hjust, 1)
  expect_equal(last$x, across * 400 - gap)
  # nor has a level rule at the top of the panel any above it
  top <- yearly + gla_reference_line(45000, "Ceiling") +
    scale_y_continuous(limits = c(0, 45000), expand = c(0, 0))
  ceiling <- reference_labels(top)
  expect_equal(ceiling$vjust, 1)
  expect_equal(ceiling$y, 300 - gap)
  # a rule with no room on either side keeps its label where it was
  narrow <- reference_labels(yearly + gla_reference_line(x = 2024, label = "Final year"),
                             width = 40)
  expect_equal(narrow$hjust, 0)
  # the projection's label stays over the projected period
  projected <- reference_labels(yearly + annotate_gla_projection(from = 2024))
  expect_equal(projected$hjust, 0)
  expect_equal(projected$x, across * 400 + gap)
})

test_that("a rule outside the panel has no label", {
  # an upright rule a year past the zoom, right and left
  zoomed <- yearly + coord_cartesian(xlim = c(2016, 2023))
  expect_null(reference_labels(zoomed + gla_reference_line(x = 2024, label = "Past")))
  expect_null(reference_labels(zoomed + gla_reference_line(x = 2015, label = "Before")))
  # a level rule above and below it
  band <- yearly + coord_cartesian(ylim = c(20000, 29000))
  expect_null(reference_labels(band + gla_reference_line(30000, "Target")))
  expect_null(reference_labels(band + gla_reference_line(19000, "Floor")))
  # and under coord_flip()
  flipped <- yearly + coord_flip(xlim = c(2016, 2023))
  expect_null(reference_labels(flipped + gla_reference_line(x = 2024, label = "Past")))
  # the rules in the panel keep theirs
  both <- reference_labels(zoomed + gla_reference_line(x = c(2020, 2024),
                                                       label = c("In", "Past")))
  expect_equal(both$label, "In")
  ranges <- build(zoomed)$layout$panel_params[[1]]
  expect_equal(both$x, (2020 - ranges$x.range[1]) / diff(ranges$x.range) * 400 + gap)
  # a rule on the panel's edge is in it
  edge <- yearly + coord_cartesian(xlim = c(2016, 2023), expand = FALSE)
  expect_equal(reference_labels(edge + gla_reference_line(x = 2023, label = "Last"))$hjust, 1)
  expect_equal(reference_labels(edge + gla_reference_line(x = 2016, label = "First"))$hjust, 0)
  # a panel that does not clip draws the rule outside it, and its label
  open <- yearly + coord_cartesian(xlim = c(2016, 2023), clip = "off")
  past <- reference_labels(open + gla_reference_line(x = 2024, label = "Past"))
  expect_equal(past$label, "Past")
  expect_gt(past$x, 400 - 60)
})

test_that("reference_label_side places a label by the room its rule leaves", {
  # 100 of room, a label 30 long and a gap of 3
  side <- function(at, ...) reference_label_side(at, size = 30, room = 100, gap = 3, ...)
  expect_equal(side(c(10, 50, 67)), rep("after", 3))
  expect_equal(side(c(68, 90, 100)), rep("before", 3))
  # no room on either side: the label stays on its own
  expect_equal(reference_label_side(90, size = 95, room = 100, gap = 3), "after")
  expect_equal(side(c(68, 90), fit = FALSE), rep("after", 2))
  expect_equal(side(c(-1, 0, 100, 101)), c("none", "after", "before", "none"))
  expect_equal(side(c(-1, 101), clip = FALSE), c("after", "before"))
  expect_equal(side(NA_real_), "after")
})
