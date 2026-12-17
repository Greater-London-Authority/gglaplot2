skip_if_not_installed("plotly")

labels <- c("Kingston upon Thames", "Variable A", "Target", "£43.5k", "illicit lilt", "WWWW mmmm")

test_that("a label's width is measured in its type without a device", {
  skip_if_not_installed("systemfonts")
  open <- grDevices::dev.list()
  wide <- plotly_text_width(labels, 14)
  expect_identical(grDevices::dev.list(), open)
  # measured in Chrome at 14px in Inter Medium
  expect_lt(max(abs(wide / c(154.6, 68.2, 42.9, 46.7, 49.8, 110.7) - 1)), 0.03)
  # and as the saved chart measures its labels, on its device
  saved <- with_device(vapply(labels, function(label) {
    one <- grid::textGrob(label, gp = grid::gpar(fontsize = 10.5, fontfamily = "Inter Medium"))
    grid::convertWidth(grid::grobWidth(one), "inches", valueOnly = TRUE) * 96
  }, numeric(1)))
  expect_lt(max(abs(wide / saved - 1)), 0.03)
  # in step with the size, by the widest of several lines, without markup
  expect_equal(plotly_text_width("Target", 28), 2 * wide[3], tolerance = 0.01)
  expect_equal(plotly_text_width(c("Target\nKingston upon Thames", "Target<br>Variable A"), 14),
               wide[1:2])
  expect_equal(plotly_text_width("<b>Target</b>", 14), wide[3])
  expect_equal(plotly_text_width(c("", "Target"), 14), c(0, wide[3]))
  expect_equal(plotly_text_width(character(), 14), numeric())
})

test_that("without systemfonts a label is measured in a sans on a device that draws nothing", {
  skip_if_not_installed("systemfonts")
  wide <- plotly_text_width(labels, 14)
  f <- tempfile(fileext = ".pdf")
  grDevices::pdf(f)
  on.exit({
    grDevices::dev.off()
    unlink(f)
  })
  open <- grDevices::dev.list()
  current <- grDevices::dev.cur()
  rough <- text_width_device(labels, rep(10.5, length(labels)))
  # within a tenth of the width in Inter
  expect_lt(max(abs(rough / wide - 1)), 0.1)
  # the device in use is still the one in use, and no other is left open
  expect_identical(grDevices::dev.list(), open)
  expect_identical(grDevices::dev.cur(), current)
})

test_that("a chart's labels are fitted for the width it is known to be shown at", {
  expect_equal(plotly_width(list()), 880)
  expect_equal(plotly_width(list(width = 500)), 500)
  expect_equal(plotly_width(list(width = "100%")), 880)
  skip_if_not_installed("knitr")
  env <- new.env()
  knitr::knit(text = c("```{r, fig.width = 5, fig.height = 3, dpi = 100, fig.retina = 1}",
                       "shown <- gglaplot2:::plotly_shown('width')", "```"),
              envir = env, quiet = TRUE)
  expect_equal(env$shown, 500)
  skip_if_not_installed("shiny")
  session <- shiny::MockShinySession$new()
  unlockBinding("getCurrentOutputInfo", session)
  session$getCurrentOutputInfo <- function() {
    list(name = "chart", width = shiny::reactive(640), height = shiny::reactive(300))
  }
  expect_equal(shiny::withReactiveDomain(session, plotly_width(list())), 640)
  # the panel is the chart less its margins, by the share its axes take
  layout <- list(width = 500, height = 300, margin = list(l = 50, r = 10, t = 20, b = 40),
                 xaxis = list(domain = c(0, 0.5)), yaxis2 = list(domain = c(0.5, 1)))
  panel <- plotly_panel_px(layout, "x domain", "y2")
  expect_equal(panel[c("width", "height")], list(width = 220, height = 120))
})
