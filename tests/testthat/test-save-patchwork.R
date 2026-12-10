fell_back <- function(...) {
  withr::local_options(gglaplot2.font = NULL)
  testthat::with_mocked_bindings(theme_gla(...), inter_available = function(family) FALSE)
}

chart <- function(title, theme) {
  ggplot(gla_yearly, aes(year, average, colour = series)) + geom_gla_line() +
    scale_colour_gla() + gla_labs(title = title, source = "S") + theme
}

# A composition as patchwork holds it, made here so the tests do not need
# the package: the last plot, classed, with the plots before it, the layout
# and the annotation (whose theme is the theme of a title over them all) in
# `patches`.
composed <- function(..., last, over = theme()) {
  nothing <- function(...) stats::setNames(vector("list", ...length()), c(...))
  last$patches <- list(
    plots = list(...),
    layout = structure(
      nothing("ncol", "nrow", "byrow", "widths", "heights", "guides", "tag_level", "axes",
              "axis_titles", "design"),
      class = "plot_layout"
    ),
    annotation = structure(
      c(nothing("title", "subtitle", "caption", "tag_levels", "tag_prefix", "tag_suffix",
                "tag_sep"), list(theme = over)),
      class = "plot_annotation"
    )
  )
  class(last) <- c("patchwork", class(last))
  last
}

# What patchwork::wrap_elements() returns: an empty plot that stands for
# what it wraps, which it holds in the `grobs` attribute, a plot or a grob
# for the panel, the plot area and the whole.
wrapped <- function(panel = NULL, plot = NULL, full = NULL) {
  patch <- ggplot()
  attr(patch, "grobs") <- list(panel = panel, plot = plot, full = full)
  attr(patch, "patch_settings") <- list(clip = "on", ignore_tag = FALSE)
  class(patch) <- c("wrapped_patch", "patch", class(patch))
  patch
}

test_that("every plot of a composition is put back in Inter, not only the last", {
  withr::local_options(gglaplot2.font = NULL)
  inner <- composed(chart("A", fell_back()), last = chart("B", fell_back()))
  p <- composed(inner, last = chart("C", fell_back()), over = fell_back())
  q <- with_inter(p)
  expect_equal(q$theme$plot.title$family, "Inter SemiBold")
  expect_equal(q$patches$annotation$theme$plot.title$family, "Inter SemiBold")
  nested <- q$patches$plots[[1]]
  expect_equal(nested$theme$text$family, "Inter")
  expect_equal(nested$patches$plots[[1]]$theme$text$family, "Inter")
  expect_equal(nested$patches$plots[[1]]$theme$geom$family, "Inter Medium")
  # the caller's composition is as it was
  expect_equal(p$patches$plots[[1]]$theme$text$family, "")
  # a plot in a chosen typeface keeps it beside one that fell back
  serif <- with_inter(composed(chart("A", fell_back(base_family = "serif")),
                               last = chart("B", fell_back())))
  expect_equal(serif$patches$plots[[1]]$theme$text$family, "serif")
  expect_length(serif$patches$annotation$theme, 0)
  expect_equal(serif$theme$text$family, "Inter")
  # and the composition keeps its shape
  expect_named(q$patches, c("plots", "layout", "annotation"))
  expect_s3_class(q, "patchwork")
})

test_that("a plot wrapped as an element of a composition is put back in Inter", {
  withr::local_options(gglaplot2.font = NULL)
  # wrapped before another plot, and as the last of the composition
  first <- with_inter(composed(wrapped(chart("A", fell_back())), last = chart("B", fell_back())))
  held <- attr(first$patches$plots[[1]], "grobs")
  expect_equal(held$panel$theme$text$family, "Inter")
  expect_equal(held$panel$theme$plot.title$family, "Inter SemiBold")
  expect_s3_class(first$patches$plots[[1]], "wrapped_patch")
  last <- with_inter(composed(chart("B", fell_back()), last = wrapped(chart("A", fell_back()))))
  expect_equal(attr(last, "grobs")$panel$theme$text$family, "Inter")
  expect_equal(last$patches$plots[[1]]$theme$text$family, "Inter")
  expect_s3_class(last, c("patchwork", "wrapped_patch"), exact = FALSE)
  # in each place it can be held, a composition among them, beside a grob
  inner <- composed(chart("A", fell_back()), last = chart("B", fell_back()))
  grob <- grid::textGrob("x")
  all3 <- with_inter(wrapped(panel = chart("C", fell_back()), plot = grob, full = inner))
  held <- attr(all3, "grobs")
  expect_named(held, c("panel", "plot", "full"))
  expect_equal(held$panel$theme$text$family, "Inter")
  expect_identical(held$plot, grob)
  expect_equal(held$full$theme$text$family, "Inter")
  expect_equal(held$full$patches$plots[[1]]$theme$text$family, "Inter")
  # an empty place stays empty, and a chosen typeface is kept
  serif <- with_inter(wrapped(full = chart("A", fell_back(base_family = "serif"))))
  expect_equal(lengths(attr(serif, "grobs")) > 0, c(panel = FALSE, plot = FALSE, full = TRUE))
  expect_equal(attr(serif, "grobs")$full$theme$text$family, "serif")
})
