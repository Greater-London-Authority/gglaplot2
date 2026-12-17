# the end labels of a plot as they are drawn in a panel of a given size in
# points: each label with where it ends up
end_labels <- function(p, width = 400, height = 300) {
  with_device({
    g <- ggplotGrob(p)
    panel <- g$grobs[[which(g$layout$name == "panel")]]
    layer <- Filter(function(x) inherits(x, c("gla_dodge", "text")), panel$children)[[1]]
    grid::pushViewport(grid::viewport(width = grid::unit(width, "pt"),
                                      height = grid::unit(height, "pt")))
    text <- if (inherits(layer, "gla_dodge")) grid::makeContent(layer)$children[[1]] else layer
    n <- length(text$label)
    out <- data.frame(label = text$label,
                      x = grid::convertX(text$x, "pt", valueOnly = TRUE),
                      y = grid::convertY(text$y, "pt", valueOnly = TRUE),
                      hjust = rep_len(text$hjust, n), vjust = rep_len(text$vjust, n),
                      wide = vapply(seq_len(n), function(i) {
                        one <- grid::textGrob(text$label[i], gp = text$gp[i])
                        grid::convertWidth(grid::grobWidth(one), "pt", valueOnly = TRUE)
                      }, numeric(1)))
    grid::popViewport()
    out
  })
}

ends <- function(values, labels = names(values)) {
  data.frame(x = rep(c(2023, 2024), each = length(values)), s = rep(labels, 2),
             y = rep(unname(values), 2))
}

labelled <- function(d, ...) {
  ggplot(d, aes(x, y, colour = s)) + geom_gla_endlabel(aes(label = s), ...) + theme_gla()
}

test_that("a series the panel cuts off has no end label", {
  d <- ends(c(A = 10, B = 20, C = 30, D = 40))
  zoomed <- labelled(d) + coord_cartesian(ylim = c(15, 35))
  expect_setequal(end_labels(zoomed)$label, c("B", "C"))
  # with the clipping off the points are drawn outside the panel, labels too
  unclipped <- labelled(d) + coord_cartesian(ylim = c(15, 35), clip = "off")
  expect_setequal(end_labels(unclipped)$label, c("A", "B", "C", "D"))
  # every series off the panel leaves nothing to draw
  none <- ggplot2::layer_grob(labelled(d) + coord_cartesian(ylim = c(100, 200)))[[1]]
  expect_s3_class(none, "zeroGrob")
  # a point on the edge of the panel is in it
  edge <- labelled(d) + scale_y_continuous(limits = c(10, 40), expand = c(0, 0))
  expect_setequal(end_labels(edge)$label, c("A", "B", "C", "D"))
})

test_that("more end labels than the panel has room for stay inside it, in order", {
  values <- stats::setNames(50 + (1:30) / 100, sprintf("S%02d", 1:30))
  drawn <- end_labels(labelled(ends(values)), height = 200)
  drawn <- drawn[order(drawn$label), ]
  expect_true(all(drawn$y >= 0 & drawn$y <= 200))
  expect_true(all(diff(drawn$y) > 0))
  # evenly closed up over the room there is
  expect_equal(diff(drawn$y), rep(diff(drawn$y)[1], 29))
  # with room for them all they keep a label's height apart
  roomy <- end_labels(labelled(ends(values)) + ylim(0, 100), height = 1000)
  roomy <- roomy[order(roomy$label), ]
  expect_equal(diff(roomy$y), rep(10.5 * 1.2, 29))
})

test_that("endlabel_in_panel says which points the panel draws", {
  expect_equal(endlabel_in_panel(c(-0.1, 0, 0.5, 1, 1.1, NA), 0.5),
               c(FALSE, TRUE, TRUE, TRUE, FALSE, TRUE))
  expect_equal(endlabel_in_panel(0.5, c(-0.1, 0, 1, 1.1)), c(FALSE, TRUE, TRUE, FALSE))
  expect_equal(endlabel_in_panel(c(-0.1, 1.1), c(0.5, 2), clip = FALSE), c(TRUE, TRUE))
})

test_that("end labels side by side are not pushed apart", {
  # lines that stop at different dates, far enough apart, keep their labels
  ragged <- rbind(data.frame(x = c(2015, 2016), s = "early", y = c(10, 10)),
                  data.frame(x = c(2015, 2024), s = "late", y = c(10.1, 10.1)))
  apart <- end_labels(labelled(ragged) + ylim(0, 100))
  plain <- end_labels(labelled(ragged, dodge = FALSE) + ylim(0, 100))
  expect_equal(apart$y, plain$y)
  # and the same two ending together are pushed apart
  ragged$x[ragged$x == 2016] <- 2024
  expect_equal(abs(diff(end_labels(labelled(ragged) + ylim(0, 100))$y)), 10.5 * 1.2)
})

test_that("end labels level with each other stack in the order of their series", {
  # the second series stops a little sooner, so its label starts further
  # left, and both are at the same height
  tied <- rbind(data.frame(x = c(2015, 2024), s = "A", y = c(10, 10)),
                data.frame(x = c(2015, 2023.9), s = "B", y = c(10, 10)))
  # (the blank layer keeps every year on the axis, not the ends alone)
  drawn <- end_labels(labelled(tied) + geom_blank() + ylim(0, 100))
  expect_lt(drawn$x[drawn$label == "B"], drawn$x[drawn$label == "A"])
  expect_lt(drawn$x[drawn$label == "A"] - drawn$x[drawn$label == "B"], min(drawn$wide))
  expect_equal(drawn$y[drawn$label == "B"] - drawn$y[drawn$label == "A"], 10.5 * 1.2)
})

test_that("under coord_flip() each end label sits above the end of its own line", {
  d <- ends(c(A = 10, B = 10.2, C = 20, D = 30))
  p <- labelled(d) + coord_flip()
  drawn <- end_labels(p)
  ranges <- build(p)$layout$panel_params[[1]]
  # the years run up the panel now and the values across it
  across <- function(v) (v - ranges$x.range[1]) / diff(ranges$x.range) * 400
  up <- (2024 - ranges$y.range[1]) / diff(ranges$y.range) * 300
  # every label is the gap above its point, 8px, and centred on it
  expect_equal(drawn$y, rep(up + 6, 4))
  expect_equal(drawn$vjust, rep(0, 4))
  expect_equal(drawn$hjust, rep(0.5, 4))
  at <- function(label) drawn$x[drawn$label == label]
  expect_equal(at("C"), across(20))
  expect_equal(at("D"), across(30))
  # the two whose labels would run into each other are pushed apart
  # sideways, by the widest label and the gap, about the middle of their
  # points and in the order of their lines
  expect_equal(at("B") - at("A"), max(drawn$wide) + 6)
  expect_equal((at("A") + at("B")) / 2, (across(10) + across(10.2)) / 2)
  # no label reaches across a neighbour
  drawn <- drawn[order(drawn$x), ]
  expect_equal(drawn$label, c("A", "B", "C", "D"))
  expect_true(all(diff(drawn$x) >= (drawn$wide[-1] + drawn$wide[-4]) / 2))
  # lines that end level stand in the order of their series
  tied <- end_labels(labelled(ends(c(A = 10, B = 10, C = 10))) + coord_flip())
  expect_equal(tied$label[order(tied$x)], c("A", "B", "C"))
  expect_equal(diff(sort(tied$x)), rep(max(tied$wide) + 6, 2))
  # more than the panel is wide enough for close up inside it
  values <- stats::setNames(50 + (1:30) / 100, sprintf("S%02d", 1:30))
  many <- end_labels(labelled(ends(values)) + coord_flip(), width = 200)
  many <- many[order(many$label), ]
  expect_true(all(many$x >= 0 & many$x <= 200))
  expect_true(all(diff(many$x) > 0))
  # a label started from the other end of its line hangs below its point
  q <- labelled(d, where = "start", hjust = 1, dx = -8) + geom_blank() + coord_flip()
  start <- end_labels(q)
  years <- build(q)$layout$panel_params[[1]]$y.range
  expect_equal(start$vjust, rep(1, 4))
  expect_equal(start$y, rep((2023 - years[1]) / diff(years) * 300 - 6, 4))
})

test_that("end labels of several lines are spaced by their height", {
  d <- ends(c(A = 10, B = 10.1, C = 10.2))
  d$s <- paste0(d$s, "\nsecond line")
  drawn <- end_labels(labelled(d) + ylim(0, 100))
  # two lines: the first a fifth taller than its type, the second a line
  # height of 1.1 below it
  expect_equal(diff(sort(drawn$y)), rep(10.5 * 1.2 * 2.1, 2))
})
