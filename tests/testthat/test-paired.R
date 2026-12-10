# the arrows of a paired dot plot as drawn in a panel of a given size in
# points: where each starts and ends
arrows_drawn <- function(p, width = 400, height = 300) {
  with_device({
    g <- ggplotGrob(p)
    panel <- g$grobs[[which(g$layout$name == "panel")]]
    tree <- Filter(function(x) inherits(x, "gla_connector"), panel$children)[[1]]
    grid::pushViewport(grid::viewport(width = grid::unit(width, "pt"),
                                      height = grid::unit(height, "pt")))
    drawn <- grid::makeContent(tree)$children
    out <- if (length(drawn)) {
      data.frame(x0 = grid::convertX(drawn[[1]]$x0, "pt", valueOnly = TRUE),
                 y0 = grid::convertY(drawn[[1]]$y0, "pt", valueOnly = TRUE),
                 x1 = grid::convertX(drawn[[1]]$x1, "pt", valueOnly = TRUE),
                 y1 = grid::convertY(drawn[[1]]$y1, "pt", valueOnly = TRUE))
    } else {
      data.frame()
    }
    grid::popViewport()
    out
  })
}

pairs <- data.frame(cat = rep(c("A", "B", "C"), each = 2), when = rep(c("2015", "2024"), 3),
                    v = c(10, 60, 70, 20, 40, 42))
# the inset of 7px at each end, in points
inset <- 5.25

test_that("a paired dot plot with its categories on x joins each pair up and down", {
  p <- ggplot(pairs, aes(cat, v, colour = when)) + geom_gla_paired() + scale_colour_gla()
  joined <- build(p)$data[[1]]
  expect_equal(nrow(joined), 3)
  expect_equal(as.numeric(joined$x), as.numeric(joined$xend))
  expect_equal(joined$y, c(10, 70, 40))
  expect_equal(joined$yend, c(60, 20, 42))
  # drawn: A rises and B falls, each short of its markers by the inset, and
  # C's markers are too close for an arrow
  drawn <- arrows_drawn(p)
  expect_equal(nrow(drawn), 2)
  expect_equal(drawn$x0, drawn$x1)
  range <- build(p)$layout$panel_params[[1]]$y.range
  full <- c(60 - 10, 20 - 70) / diff(range) * 300
  expect_equal(drawn$y1 - drawn$y0, full - sign(full) * 2 * inset)
})

test_that("the arrows of a paired dot plot keep their inset under coord_flip()", {
  level <- ggplot(pairs, aes(v, cat, colour = when)) + geom_gla_paired() + scale_colour_gla()
  drawn <- arrows_drawn(level)
  range <- build(level)$layout$panel_params[[1]]$x.range
  expect_equal(drawn$y0, drawn$y1)
  full <- c(60 - 10, 20 - 70, 42 - 40) / diff(range) * 400
  expect_equal(drawn$x1 - drawn$x0, full - sign(full) * 2 * inset)

  flipped <- arrows_drawn(level + coord_flip())
  expect_equal(nrow(flipped), 2)
  expect_equal(flipped$x0, flipped$x1)
  full <- c(60 - 10, 20 - 70) / diff(range) * 300
  expect_equal(flipped$y1 - flipped$y0, full - sign(full) * 2 * inset)
})

test_that("a missing value in a paired dot plot is reported once", {
  gap <- pairs
  gap$v[1] <- NA
  p <- ggplot(gap, aes(v, cat, colour = when)) + geom_gla_paired() + scale_colour_gla()
  said <- testthat::capture_warnings(with_device(ggplotGrob(p)))
  expect_length(said, 1)
  expect_match(said, "geom_gla_marker")
  quiet <- ggplot(gap, aes(v, cat, colour = when)) + geom_gla_paired(na.rm = TRUE)
  expect_no_warning(with_device(ggplotGrob(quiet)))
  expect_equal(nrow(build(p)$data[[1]]), 2)
})
