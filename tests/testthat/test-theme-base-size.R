test_that("annotation text follows the theme's base size", {
  expect_equal(theme_gla(base_size = 28)$geom$fontsize, 2 * theme_gla()$geom$fontsize)
  # the label role, which the theme element holds in millimetres
  expect_equal(theme_gla()$geom$fontsize * ggplot2::.pt, px_pt(gla_type()$label$size))
})

test_that("the labels a chart builds are the theme's label size", {
  # the size, in points, of every text layer of a line chart with a value
  # label, end labels and both reference labels
  built_pt <- function(base_size) {
    p <- ggplot(gla_yearly, aes(year, average, colour = series)) +
      geom_gla_line() +
      geom_gla_text(aes(label = series), stat = "gla_end", where = "max") +
      geom_gla_endlabel(aes(label = series)) +
      gla_reference_line(30000, "Target") +
      gla_reference_line(x = 2020, label = "Then") +
      theme_gla(base_size = base_size)
    b <- build(p)
    text <- vapply(b$plot$layers, function(layer) inherits(layer$geom, "GeomText"), logical(1))
    expect_equal(sum(text), 4)
    lapply(b$data[text], function(d) unique(d$size) * .pt)
  }
  expect_equal(built_pt(8), rep(list(6), 4))
  expect_equal(built_pt(14), rep(list(10.5), 4))
  expect_equal(built_pt(28), rep(list(21), 4))
})

test_that("the labels a chart draws are the size it built", {
  # the font size of each text grob in the panel, in points
  drawn_pt <- function(base_size) {
    p <- ggplot(gla_yearly, aes(year, average, colour = series)) +
      geom_gla_endlabel(aes(label = series)) +
      gla_reference_line(30000, "Target") +
      gla_reference_line(x = 2020, label = "Then") +
      theme_gla(base_size = base_size)
    with_device({
      g <- ggplotGrob(p)
      panel <- g$grobs[[which(g$layout$name == "panel")]]
      grid::pushViewport(grid::viewport(width = grid::unit(400, "pt"),
                                        height = grid::unit(300, "pt")))
      trees <- Filter(function(x) inherits(x, c("gla_dodge", "gla_reference_label")),
                      panel$children)
      sizes <- unlist(lapply(trees, function(tree) {
        grid::makeContent(tree)$children[[1]]$gp$fontsize
      }))
      grid::popViewport()
      expect_length(trees, 3)
      unique(sizes)
    })
  }
  expect_equal(drawn_pt(8), 6)
  expect_equal(drawn_pt(14), 10.5)
  expect_equal(drawn_pt(28), 21)
})
