# the text a treemap draws in a panel of a given size in points: each
# label with the width and height it is drawn at, measured in its own
# typeface and size, and the room its tile has for it
tile_text <- function(p, width = 600, height = 300) {
  with_device({
    g <- ggplotGrob(p)
    panel <- g$grobs[[which(g$layout$name == "panel")]]
    tree <- Filter(function(x) inherits(x, "gla_treemap_labels"), panel$children)[[1]]
    grid::pushViewport(grid::viewport(width = grid::unit(width, "pt"),
                                      height = grid::unit(height, "pt")))
    drawn <- grid::makeContent(tree)$children
    out <- data.frame(label = character(), wide = numeric(), tall = numeric(),
                      fontsize = numeric())
    if (length(drawn)) {
      text <- drawn[[1]]
      one <- function(i) grid::textGrob(text$label[i], gp = text$gp[i])
      out <- data.frame(
        label = text$label,
        wide = vapply(seq_along(text$label), function(i) {
          grid::convertWidth(grid::grobWidth(one(i)), "pt", valueOnly = TRUE)
        }, numeric(1)),
        tall = vapply(seq_along(text$label), function(i) {
          grid::convertHeight(grid::grobHeight(one(i)), "pt", valueOnly = TRUE)
        }, numeric(1)),
        fontsize = rep_len(text$gp$fontsize, length(text$label))
      )
    }
    grid::popViewport()
    tiles <- build(p)$data[[2]]
    at <- match(out$label, tiles$label)
    out$room_across <- (tiles$xmax - tiles$xmin)[at] * width
    out$room_up <- (tiles$ymax - tiles$ymin)[at] * height
    out
  })
}

tile_labels <- function(p, width = 600, height = 300) tile_text(p, width, height)$label

boroughs <- data.frame(
  name = c("Camden", "Islington", "Kensington and Chelsea", "Hammersmith and Fulham",
           "Barking and Dagenham"),
  value = c(60, 28, 5, 4, 3)
)

test_that("a treemap label wider than its tile is left out", {
  p <- ggplot(boroughs, aes(area = value, label = name)) + geom_gla_treemap() + theme_gla_map()
  # every tile is over the share that earns a label, but three are narrower
  # than their names
  expect_setequal(tile_labels(p), c("Camden", "Islington"))
  # drawn large enough, they all fit
  expect_setequal(tile_labels(p, width = 3000, height = 1500), boroughs$name)
  # and small enough, none does
  expect_length(tile_labels(p, width = 60, height = 30), 0)
  # each label that is drawn lies inside its tile, across and up, at the
  # size and in the typeface it is drawn in
  drawn <- tile_text(p)
  expect_equal(drawn$fontsize, rep(px_pt(gla_type()$label$size), 2))
  expect_true(all(drawn$wide < drawn$room_across))
  expect_true(all(drawn$tall < drawn$room_up))
  # a tile wide enough for its name and too short for it has no label
  expect_true("Camden" %in% tile_labels(p, width = 600, height = 30))
  expect_length(tile_labels(p, width = 600, height = 12), 0)
})

test_that("a treemap's labels follow the theme's base size, and so does what fits", {
  treemap <- function(base_size) {
    ggplot(boroughs, aes(area = value, label = name)) + geom_gla_treemap() +
      theme_gla_map(base_size = base_size)
  }
  built_pt <- function(base_size) unique(build(treemap(base_size))$data[[2]]$size) * .pt
  expect_equal(built_pt(8), 6)
  expect_equal(built_pt(14), 10.5)
  expect_equal(built_pt(28), 21)
  # the size built is the size drawn
  expect_equal(unique(tile_text(treemap(8))$fontsize), 6)
  expect_equal(unique(tile_text(treemap(28))$fontsize), 21)
  # smaller type fits tiles the default leaves bare, and larger type fewer
  expect_setequal(tile_labels(treemap(14), width = 900, height = 450), c("Camden", "Islington"))
  expect_setequal(tile_labels(treemap(8), width = 900, height = 450), boroughs$name)
  expect_setequal(tile_labels(treemap(14), width = 300, height = 150), c("Camden", "Islington"))
  expect_setequal(tile_labels(treemap(28), width = 300, height = 150), "Camden")
  # whatever the size, a label drawn is inside its tile
  for (base_size in c(8, 28)) {
    drawn <- tile_text(treemap(base_size), width = 900, height = 450)
    expect_true(all(drawn$wide < drawn$room_across))
    expect_true(all(drawn$tall < drawn$room_up))
  }
})

test_that("a treemap label broken over lines fits a narrower tile, where it is not too tall", {
  broken <- boroughs
  broken$name <- sub(" and ", "\nand ", broken$name)
  p <- ggplot(broken, aes(area = value, label = name)) + geom_gla_treemap() + theme_gla_map()
  expect_true("Kensington\nand Chelsea" %in% tile_labels(p, width = 660, height = 330))
  # the same tiles drawn too short for two lines
  expect_false("Kensington\nand Chelsea" %in% tile_labels(p, width = 2000, height = 60))
  # a top left label needs room for its inset as well
  corner <- ggplot(boroughs, aes(area = value, label = name)) +
    geom_gla_treemap(label_position = "topleft") + theme_gla_map()
  expect_setequal(tile_labels(corner), c("Camden", "Islington"))
})

test_that("treemap_label_fits measures a label against its tile", {
  # a panel of 600 by 300 with a tile a quarter of its width and half its
  # height: 150 by 150, less 3 each side
  tiles <- data.frame(xmin = 0, xmax = 0.25, ymin = 0.5, ymax = 1)
  fits <- function(across, up, ...) treemap_label_fits(across, up, tiles, 600, 300, ...)
  expect_true(fits(144, 144))
  expect_false(fits(145, 20))
  expect_false(fits(20, 145))
  # the margin is the caller's, in the units of the sizes
  expect_true(fits(148, 20, margin = 1))
  # a top left label gives up its inset, where that is more than the margin
  expect_false(fits(144, 20, inset = 0.012))
  expect_true(fits(135, 20, inset = 0.012))
  # a label on its side takes its length from the tile's height
  short <- data.frame(xmin = 0, xmax = 0.25, ymin = 0.8, ymax = 1)
  expect_true(treemap_label_fits(100, 20, short, 600, 300))
  expect_false(treemap_label_fits(100, 20, short, 600, 300, angle = 90))
  expect_true(treemap_label_fits(50, 20, short, 600, 300, angle = 270))
  # one at another angle is not measured
  expect_true(treemap_label_fits(500, 500, short, 600, 300, angle = 45))
  # one answer for each tile
  two <- rbind(tiles, short)
  expect_equal(treemap_label_fits(c(100, 100), c(100, 100), two, 600, 300), c(TRUE, FALSE))
})
