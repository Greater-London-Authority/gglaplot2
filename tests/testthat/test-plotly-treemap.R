skip_if_not_installed("plotly")

places <- data.frame(
  name = c("Camden", "Hackney", "Islington", "Barnet", "Brent", "Ealing", "Harrow", "Sutton",
           "Kingston upon Thames", "City"),
  area = rep(c("Inner", "Outer"), c(3, 7)), value = c(42, 35, 28, 51, 44, 39, 22, 4, 6, 1)
)

tiled <- function(...) {
  ggplot(places, aes(area = value, label = name, fill = area)) + geom_gla_treemap(...) +
    scale_fill_gla() + theme_gla_map(legend = "top")
}

# the labels an interactive treemap draws
made_labels <- function(p, ...) {
  x <- plotly::plotly_build(gla_plotly(p, ...))$x
  text <- Filter(function(t) identical(t$mode, "text"), x$data)
  list(layout = x$layout, traces = text, labels = unlist(lapply(text, function(t) t$text)))
}

# the labels the saved chart draws in a panel of the size the interactive
# chart is laid out for
saved_labels <- function(p, layout) {
  size <- plotly_panel_px(layout, "x", "y")
  with_device({
    g <- ggplotGrob(p)
    panel <- g$grobs[[which(g$layout$name == "panel")]]
    tree <- Filter(function(x) inherits(x, "gla_treemap_labels"), panel$children)[[1]]
    grid::pushViewport(grid::viewport(width = grid::unit(size$width * 0.75, "pt"),
                                      height = grid::unit(size$height * 0.75, "pt")))
    drawn <- grid::makeContent(tree)$children
    grid::popViewport()
    if (length(drawn)) drawn[[1]]$label else character()
  })
}

test_that("a treemap label that does not fit its tile is left out", {
  # "Kingston upon Thames" is 155px wide in Inter and its tile 120px.
  # Measured in Chrome at 880 by 440 it was drawn from x 308 to 451 across
  # its own tile and the two beside it; now the tile has no label, as in
  # the saved chart.
  seven <- c("Camden", "Hackney", "Islington", "Barnet", "Brent", "Ealing", "Harrow")
  made <- made_labels(tiled())
  expect_setequal(made$labels, seven)
  expect_setequal(made$labels, saved_labels(tiled(), made$layout))
  # each label left is still on its own tile, with its own colour and size
  for (trace in made$traces) {
    expect_equal(length(trace$x), length(trace$text))
    expect_equal(length(trace$y), length(trace$text))
  }
  # set at the top left of its tile, where the inset is the margin
  corner <- made_labels(tiled(label_position = "topleft"))
  expect_setequal(corner$labels, seven)
  expect_setequal(corner$labels, saved_labels(tiled(label_position = "topleft"), corner$layout))
})

test_that("a treemap's labels are fitted for the size the chart is laid out for", {
  # at 200px wide only the three widest tiles have room for their names,
  # as in the saved chart drawn that size
  narrow <- made_labels(tiled(), width = 200, height = 300)
  expect_setequal(narrow$labels, c("Barnet", "Brent", "Camden"))
  expect_setequal(narrow$labels, saved_labels(tiled(), narrow$layout))
  # a size where nothing fits leaves no label and no empty trace
  none <- made_labels(tiled(), width = 60, height = 80)
  expect_length(none$labels, 0)
  expect_length(none$traces, 0)
  # and a chart whose labels all fit is as it was
  roomy <- ggplot(places[1:4, ], aes(area = value, label = name)) + geom_gla_treemap() +
    theme_gla_map()
  expect_setequal(made_labels(roomy)$labels, places$name[1:4])
})

test_that("a treemap label of more than one line is sifted and quiet as any other", {
  # the long name fits its tile broken over two lines and not on one
  broken <- places
  broken$name[broken$name == "Kingston upon Thames"] <- "Kingston\nupon Thames"
  broken$value[broken$area == "Outer"] <- c(51, 44, 39, 22, 4, 30, 1)
  p <- ggplot(broken, aes(area = value, label = name, fill = area)) + geom_gla_treemap() +
    scale_fill_gla() + theme_gla_map(legend = "top")
  wide <- made_labels(p)
  expect_true("Kingston<br />upon Thames" %in% wide$labels)
  # the tile under a label keeps the pointer in every trace, the one with
  # the broken name included
  expect_true(all(vapply(wide$traces, function(t) t$hoverinfo, character(1)) == "skip"))
  # and at a size its tile is too small for, it is left out with the rest
  # the saved chart leaves out
  narrow <- made_labels(p, width = 250, height = 300)
  expect_false("Kingston<br />upon Thames" %in% narrow$labels)
  expect_setequal(gsub("<br />", "\n", narrow$labels, fixed = TRUE),
                  saved_labels(p, narrow$layout))
})
