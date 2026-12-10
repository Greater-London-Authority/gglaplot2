skip_if_not_installed("plotly")

ended <- function(label = quote(series)) {
  ggplot(gla_yearly, aes(year, average, colour = series)) + geom_gla_line() +
    scale_colour_gla() + geom_gla_endlabel(aes(label = !!label)) + theme_gla(legend = "none")
}

lines_ended <- function(...) {
  ggplot(gla_yearly, aes(year, average, colour = series)) + geom_gla_line() +
    scale_colour_gla() + geom_gla_endlabel(aes(label = series), ...) + theme_gla(legend = "none")
}

# the end labels of a chart, top to bottom, with what separates each from
# the next in pixels of a chart of the height given
labels_at <- function(p, shown, ...) {
  layout <- plotly::plotly_build(gla_plotly(p, ...))$x$layout
  labels <- Filter(function(a) identical(a$yref, "y"), layout$annotations)
  y <- vapply(labels, function(a) a$y, numeric(1))
  plot <- shown - layout$margin$t - layout$margin$b
  list(labels = labels[order(-y)], gaps = -diff(sort(y, decreasing = TRUE)) * plot /
         diff(layout$yaxis$range))
}

test_that("end labels of more than one line are spaced by their full height", {
  two <- labels_at(ended(quote(sub(" ", "\n", series))), 440, height = 440)
  # a line a fifth taller than its 14px type and the second 1.3 of it
  # below. Measured in Chrome at 880 by 440 the labels' boxes are 34.2px
  # tall and 0.8px apart, where they overlapped by 17px.
  expect_equal(two$gaps, rep(14 * (1.2 + 1.3), 2))
  # the lines of a label start together
  expect_equal(vapply(two$labels, function(a) a$align, character(1)), rep("left", 3))
  # every label of a layer is spaced by its tallest
  mixed <- labels_at(ended(quote(ifelse(series == "Variable B", "Variable B\ntwo\nthree", series))),
                     440, height = 440)
  expect_true(all(mixed$gaps >= 14 * (1.2 + 2 * 1.3) - 1e-6))
  # and labels of one line as they were
  expect_equal(labels_at(ended(), 280, height = 280)$gaps, rep(1.2 * 14, 2))
})

test_that("without a height the end labels are spaced for the height the chart is shown at", {
  # nothing known: the 440px a chart is saved at. Measured in Chrome at 880
  # by 440 the three labels' boxes are at y 329 to 345, 348 to 364 and 365
  # to 381.
  bare <- labels_at(ended(), 440)
  expect_equal(min(bare$gaps), 1.2 * 14)
  expect_gt(max(bare$gaps), 1.2 * 14)
  # shown at 300px, labels placed for 440px are closer than their height
  expect_lt(min(labels_at(ended(), 300)$gaps), 14)
  # in a knitr chunk, the height the chunk gives a widget
  skip_if_not_installed("knitr")
  env <- new.env()
  env$labels_at <- labels_at
  env$ended <- ended
  knitr::knit(text = c("```{r, fig.height = 3, dpi = 100, fig.retina = 1}",
                       "shown <- gglaplot2:::plotly_shown('height')",
                       "made <- labels_at(ended(), 300)",
                       "```"), envir = env, quiet = TRUE)
  expect_equal(env$shown, 300)
  expect_equal(env$made$gaps, rep(1.2 * 14, 2))
  # a height given still wins
  expect_equal(plotly_height(list(height = 500)), 500)
  expect_equal(plotly_height(list()), 440)
})

test_that("in a Shiny output the end labels are spaced for the height of the output", {
  skip_if_not_installed("shiny")
  # a session whose output reports the size the browser gave it, as the
  # output of plotly::plotlyOutput() does. Measured in Chrome with a real
  # app, the labels of the default 400px output are 0 and 1px apart, where
  # they overlapped by 1px, and those of a 300px output the same, where
  # they overlapped by 4 and 5px.
  session <- shiny::MockShinySession$new()
  unlockBinding("getCurrentOutputInfo", session)
  session$getCurrentOutputInfo <- function() list(name = "chart", height = shiny::reactive(300))
  shown <- shiny::withReactiveDomain(session, plotly_shown("height"))
  expect_equal(shown, 300)
  made <- shiny::withReactiveDomain(session, labels_at(ended(), 300))
  expect_equal(made$gaps, rep(1.2 * 14, 2))
  # an output that reports no size leaves the default
  session$getCurrentOutputInfo <- function() list(name = "chart")
  expect_null(shiny::withReactiveDomain(session, plotly_shown("height")))
})

# the end labels the saved chart draws in a panel of the size the
# interactive chart is laid out for, each with where it ends up as a share
# of the panel
saved_ends <- function(p, layout) {
  size <- plotly_panel_px(layout, "x", "y")
  with_device({
    g <- ggplotGrob(p)
    panel <- g$grobs[[which(g$layout$name == "panel")]]
    layer <- Filter(function(x) inherits(x, c("gla_dodge", "text")), panel$children)
    if (!length(layer)) return(data.frame(label = character(), x = numeric(), y = numeric()))
    grid::pushViewport(grid::viewport(width = grid::unit(size$width * 0.75, "pt"),
                                      height = grid::unit(size$height * 0.75, "pt")))
    text <- layer[[1]]
    if (inherits(text, "gla_dodge")) text <- grid::makeContent(text)$children[[1]]
    out <- data.frame(label = text$label,
                      x = grid::convertX(text$x, "npc", valueOnly = TRUE),
                      y = grid::convertY(text$y, "npc", valueOnly = TRUE))
    grid::popViewport()
    out
  })
}

# the end labels of an interactive chart, each with where it is as a share
# of its axis
made_ends <- function(p, ...) {
  layout <- plotly::plotly_build(gla_plotly(p, ...))$x$layout
  labels <- Filter(function(a) identical(a$xref, "x") && identical(a$yref, "y"),
                   layout$annotations)
  share <- function(value, axis) (value - axis$range[1]) / diff(axis$range)
  list(layout = layout, labels = labels, ends = data.frame(
    label = vapply(labels, function(a) a$text, character(1)),
    x = share(vapply(labels, function(a) as.numeric(a$x), numeric(1)), layout$xaxis),
    y = share(vapply(labels, function(a) as.numeric(a$y), numeric(1)), layout$yaxis)
  ))
}

test_that("an end label whose point the panel clips is left out", {
  # every series ends under 25,000, so the saved chart labels none.
  # Measured in Chrome at 880 by 440, all three labels were stacked at y
  # 342 to 392 against the foot of a panel that ends at 392, beside no
  # line; now there is none.
  zoomed <- ended() + coord_cartesian(ylim = c(25000, 40000))
  made <- made_ends(zoomed)
  expect_length(made$labels, 0)
  expect_equal(nrow(saved_ends(zoomed, made$layout)), 0)
  # a window that holds the ends of two series labels those two
  two <- ended() + coord_cartesian(ylim = c(17650, 40000), expand = FALSE)
  made <- made_ends(two)
  expect_setequal(made$ends$label, c("Variable A", "Variable C"))
  expect_setequal(made$ends$label, saved_ends(two, made$layout)$label)
  # as does one that cuts the lines short of their ends
  expect_length(made_ends(ended() + coord_cartesian(xlim = c(2015, 2020)))$labels, 0)
  # a panel that does not clip keeps every label
  open <- ended() + coord_cartesian(ylim = c(25000, 40000), clip = "off")
  expect_length(made_ends(open)$labels, 3)
})

test_that("more end labels than the panel has room for close up to fit inside it", {
  many <- do.call(rbind, lapply(1:18, function(i) {
    data.frame(year = 2015:2024, value = 100 + i * 3 + 0:9 * (i %% 4),
               series = sprintf("Series %02d", i))
  }))
  p <- ggplot(many, aes(year, value, colour = series)) + geom_gla_line() +
    geom_gla_endlabel(aes(label = series)) + theme_gla(legend = "none")
  made <- made_ends(p, height = 300)
  # eighteen labels of 16.8px in a panel of 240px: they share what is left
  # between half a label from each edge. Measured in Chrome at 880 by 300,
  # the labels are 13px apart from y 16 to 252, the panel's own extent,
  # where four of them were pushed under the panel and not drawn.
  panel <- 300 - made$layout$margin$t - made$layout$margin$b
  expect_equal(panel, 240)
  at <- sort(made$ends$y) * panel
  expect_equal(diff(at), rep((240 - 16.8) / 17, 17))
  expect_equal(range(at), c(8.4, 240 - 8.4))
  # each where the saved chart draws it in a panel of that size
  saved <- saved_ends(p, made$layout)
  expect_equal(made$ends$y, saved$y[match(made$ends$label, saved$label)], tolerance = 1e-6)
})

test_that("end labels that are side by side are left where their points are", {
  # two lines that end at the same value five years apart
  d <- data.frame(year = c(2015:2024, 2015:2019),
                  value = c(seq(40, 20, length.out = 10), seq(30, 20.5, length.out = 5)),
                  series = rep(c("Long", "Short"), c(10, 5)))
  p <- ggplot(d, aes(year, value, colour = series)) + geom_gla_line() +
    geom_gla_endlabel(aes(label = series)) + theme_gla(legend = "none")
  made <- made_ends(p)
  labels <- made$labels[order(vapply(made$labels, function(a) a$text, character(1)))]
  expect_equal(vapply(labels, function(a) a$y, numeric(1)), c(20, 20.5))
  saved <- saved_ends(p, made$layout)
  expect_equal(made$ends$y, saved$y[match(made$ends$label, saved$label)], tolerance = 1e-6)
  # while the same two ending together are a label's height apart
  d$year[d$series == "Short"] <- 2020:2024
  together <- made_ends(ggplot(d, aes(year, value, colour = series)) + geom_gla_line() +
                          geom_gla_endlabel(aes(label = series)) + theme_gla(legend = "none"))
  panel <- 440 - together$layout$margin$t - together$layout$margin$b
  expect_equal(abs(diff(together$ends$y)) * panel, 16.8)
})

test_that("under coord_flip() an end label sits above the end of its own line", {
  p <- ended() + coord_flip()
  made <- made_ends(p)
  expect_length(made$labels, 3)
  # centred over the end of its line, which is up the y axis, and 8px off it
  for (a in made$labels) {
    expect_equal(a[c("y", "yanchor", "yshift", "xanchor")],
                 list(y = 2024, yanchor = "bottom", yshift = 8, xanchor = "center"))
    expect_null(a$xshift)
  }
  # pushed apart sideways in the order of their lines, by the widest
  # label's width and the gap. Measured in Chrome at 880 by 440, the labels
  # are Variable B at x 79 to 143, Variable C at 155 to 219 and Variable A
  # at 231 to 294, all at y 7 to 23 over a panel that starts at 16; the
  # saved chart has them in that order from x 76, 152 and 228. There was
  # no label: each was placed at 2024 on the axis of the values.
  ends <- made$ends[order(made$ends$x), ]
  expect_equal(ends$label, paste("Variable", c("B", "C", "A")))
  panel <- plotly_panel_px(made$layout, "x", "y")
  wide <- max(plotly_text_width(ends$label, 14))
  expect_equal(diff(ends$x) * panel$width, rep(wide + 8, 2))
  expect_gt(wide, 65)
  expect_lt(wide, 75)
  # each within 2px of where the saved chart draws it in a panel of that
  # size
  saved <- saved_ends(p, made$layout)
  apart <- (made$ends$x - saved$x[match(made$ends$label, saved$label)]) * panel$width
  expect_lt(max(abs(apart)), 2)
  # a layer that asks for no dodge keeps each over its own end
  still <- made_ends(lines_ended(dodge = FALSE) + coord_flip())
  last <- gla_yearly[gla_yearly$year == 2024, ]
  expect_equal(sort(vapply(still$labels, function(a) a$x, numeric(1))), sort(last$average))
})
