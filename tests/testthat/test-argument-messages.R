test_that("gla_save says which of ggsave's arguments it sets itself", {
  skip_if_not_installed("ragg")
  p <- ggplot(gla_yearly, aes(year, average)) + geom_gla_line() + theme_gla()
  f <- withr::local_tempfile(fileext = ".png")
  expect_error(gla_save(p, f, dpi = 300), "sets `dpi` itself")
  expect_error(gla_save(p, f, dpi = 300, units = "cm"), "`dpi` and `units`")
})

test_that("gla_save passes a device background on, where it was matched twice", {
  skip_if_not_installed("ragg")
  skip_if_not_installed("png")
  # no plot background, so the corner of the image is the device's own
  p <- ggplot(gla_yearly, aes(year, average)) + geom_gla_line() + theme_gla() +
    theme(plot.background = element_blank())
  corner <- function(...) {
    f <- withr::local_tempfile(fileext = ".png")
    gla_save(p, f, width = 200, height = 100, scale = 1, ...)
    px <- png::readPNG(f)[1, 1, 1:3]
    tolower(grDevices::rgb(px[1], px[2], px[3]))
  }
  expect_equal(corner(bg = "#ff0000"), "#ff0000")
  # without one it is the chart surface of the mode
  expect_equal(corner(), unname(gla_token("chart-surface", "light")))
  expect_equal(corner(theme = "dark"), unname(gla_token("chart-surface", "dark")))
})

test_that("gla_labs takes a caption written out, or the footer's parts, not both", {
  expect_equal(gla_labs(title = "T", caption = "As written")$caption, "As written")
  expect_error(gla_labs(source = "ONS", caption = "As written"), "not both")
  # a caption of NULL or a waiver is no caption written out
  expect_equal(gla_labs(source = "ONS", caption = NULL)$caption, "Source: ONS")
  expect_equal(gla_labs(source = "ONS", caption = waiver())$caption, "Source: ONS")
  expect_null(gla_labs(title = "T", caption = NULL)$caption)
  expect_true("caption" %in% names(gla_labs(title = "T", caption = NULL)))
  expect_equal(gla_labs(source = "ONS", x = "Year")$x, "Year")
  # a missing part is not given, nor a missing string of a part
  expect_equal(gla_caption(source = "ONS", note = NA), "Source: ONS")
  expect_equal(gla_caption(note = NA_character_), "")
  expect_equal(gla_caption(source = c("ONS", NA, "", "DWP")), "Source: ONS\nSource: DWP")
  expect_equal(gla_caption(byline = c(NA, "GLA"), base = c("", NA)), "GLA")
})
