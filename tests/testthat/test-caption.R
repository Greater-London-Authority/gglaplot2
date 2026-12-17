# where each labelled line of a footer puts its label and its text across
# a width in points: the left edge of the piece each is drawn in, and how
# wide each is
footer_lines <- function(hjust, width = 400, caption) {
  theme <- theme_gla() + theme(plot.caption = element_text(hjust = hjust))
  element <- ggplot2::calc_element("plot.caption", theme)
  with_device({
    grob <- ggplot2::element_grob(element, caption)
    lines <- lapply(grob$children, function(x) x$children[[1]])
    pairs <- Filter(function(x) inherits(x, "gla_beside"), lines)
    grid::pushViewport(grid::viewport(width = grid::unit(width, "pt")))
    at <- function(part) {
      c(left = grid::convertX(part$vp$x, "pt", valueOnly = TRUE),
        room = grid::convertWidth(part$vp$width, "pt", valueOnly = TRUE),
        width = grid::convertWidth(grid::grobWidth(part), "pt", valueOnly = TRUE))
    }
    out <- lapply(pairs, function(pair) {
      list(label = at(pair$children[[1]]), text = at(pair$children[[2]]),
           gap = grid::convertWidth(pair$gap, "pt", valueOnly = TRUE))
    })
    grid::popViewport()
    out
  })
}

footer_line <- function(hjust, width = 400, source = "Office for National Statistics") {
  footer_lines(hjust, width, paste("Source:", source))[[1]]
}

test_that("a footer label stays beside its text however the caption is aligned", {
  # the text starts a gap after its label and is drawn in a piece of its
  # own width, so its own alignment cannot move it away
  beside <- function(line) {
    expect_equal(line$text[["left"]], line$label[["left"]] + line$label[["width"]] + line$gap)
    expect_equal(line$text[["room"]], line$text[["width"]])
  }
  left <- footer_line(0)
  expect_equal(left$label[["left"]], 0)
  beside(left)
  # against the right edge the text ends at it, with its label before it
  right <- footer_line(1)
  expect_equal(right$text[["left"]] + right$text[["width"]], 400)
  expect_gt(right$label[["left"]], 100)
  beside(right)
  # centred, the pair has the same room on each side
  centre <- footer_line(0.5)
  expect_equal(centre$label[["left"]], 400 - centre$text[["left"]] - centre$text[["width"]])
  expect_gt(centre$label[["left"]], 50)
  beside(centre)
})

test_that("a footer wider than the plot keeps its label at the left edge", {
  long <- strrep("A very long source name, ", 8)
  for (hjust in c(0, 0.5, 1)) {
    line <- footer_line(hjust, source = long)
    # the pair is wider than the room it has
    expect_gt(line$label[["width"]] + line$gap + line$text[["width"]], 400)
    # the label is drawn whole from the left edge, with its text after it
    expect_equal(line$label[["left"]], 0)
    expect_equal(line$text[["left"]], line$label[["width"]] + line$gap)
  }
  # a line of the same footer that fits stays against the right edge
  lines <- footer_lines(1, caption = paste0("Source: ", long, "\nNote: Provisional"))
  expect_length(lines, 2)
  expect_equal(lines[[1]]$label[["left"]], 0)
  note <- lines[[2]]
  expect_equal(note$text[["left"]] + note$text[["width"]], 400)
  expect_equal(note$label[["left"]], 400 - note$text[["width"]] - note$gap - note$label[["width"]])
  expect_gt(note$label[["left"]], 200)
})
