# layers that set their own weight of the typeface, built when no device
# that draws the bundled Inter is open and then saved
fell_back <- function(expr) {
  withr::local_options(gglaplot2.font = NULL)
  testthat::with_mocked_bindings(expr, inter_available = function(family) FALSE)
}

test_that("a layer in its own weight takes the family from the theme", {
  family <- function(p) unique(build(p)$data[[2]][, c("family", "fontface")])
  pal <- family(gla_show_pal())
  expect_equal(pal$family, "Inter")
  expect_equal(pal$fontface, "plain")
  expect_equal(family(gla_show_tokens())$family, "Inter")
  donut <- function() {
    ggplot(Internet, aes(fill = usage)) + theme_gla() +
      suppressMessages(ggla_donut(aes(y = numUsers), stat = "identity", title = "Internet"))
  }
  title <- family(donut())
  expect_equal(title$family, "Inter SemiBold")
  expect_equal(title$fontface, "plain")
  # with the device's sans the semibold is the bold face, as the title is
  title <- family(fell_back(donut()))
  expect_equal(title$family, "")
  expect_equal(title$fontface, "bold")
  expect_equal(family(fell_back(gla_show_pal()))$family, "")
  # a typeface given to the theme is the layer's too
  serif <- family(donut() + theme_gla(base_family = "serif"))
  expect_equal(serif$family, "serif")
  expect_equal(serif$fontface, "bold")
})

test_that("under a theme that names no typeface the layer is in Inter where it can be drawn", {
  family <- function(p) unique(build(p)$data[[2]][, c("family", "fontface")])
  donut <- function(theme = NULL) {
    ggplot(Internet, aes(fill = usage)) + theme +
      suppressMessages(ggla_donut(aes(y = numUsers), stat = "identity", title = "Internet"))
  }
  # the session's theme, which is ggplot2's, and one added after the layer
  for (p in list(donut(), donut(theme_minimal()), donut(theme_gla()) + theme_grey())) {
    expect_equal(family(p)$family, "Inter SemiBold")
    expect_equal(family(p)$fontface, "plain")
  }
  for (p in list(gla_show_pal() + theme_grey(), gla_show_tokens() + theme_minimal())) {
    expect_equal(family(p)$family, "Inter")
    expect_equal(family(p)$fontface, "plain")
  }
  # a typeface the theme does name is the layer's
  expect_equal(family(donut(theme_grey(base_family = "serif")))$family, "serif")
  # and where Inter cannot be drawn it is the device's sans
  withr::local_options(gglaplot2.font = "sans")
  expect_equal(family(donut())$family, "")
  expect_equal(family(donut())$fontface, "bold")
  expect_equal(family(gla_show_pal() + theme_grey())$fontface, "plain")
})

test_that("a PNG of a fell back donut or swatch chart is the PNG of one built in Inter", {
  skip_if_not_installed("ragg")
  withr::local_options(gglaplot2.font = NULL)
  donut <- function() {
    ggplot(Internet, aes(fill = usage)) + theme_gla() +
      suppressMessages(ggla_donut(aes(label = usage, y = numUsers), stat = "identity",
                                  title = "Internet usage\nin London")) +
      scale_fill_gla()
  }
  pal <- function() gla_show_pal()
  tokens <- function() gla_show_tokens("^data-(primary|secondary|empty)$")
  for (make in list(donut, pal, tokens)) {
    fell <- withr::local_tempfile(fileext = ".png")
    built <- withr::local_tempfile(fileext = ".png")
    sans <- withr::local_tempfile(fileext = ".png")
    gla_save(fell_back(make()), fell, width = 400, height = 240, scale = 1)
    gla_save(withr::with_options(list(gglaplot2.font = "inter"), make()), built,
             width = 400, height = 240, scale = 1)
    withr::with_options(list(gglaplot2.font = "sans"),
                        gla_save(fell_back(make()), sans, width = 400, height = 240, scale = 1))
    expect_identical(unname(tools::md5sum(fell)), unname(tools::md5sum(built)))
    # and it is not what the device's sans draws
    expect_false(identical(unname(tools::md5sum(fell)), unname(tools::md5sum(sans))))
  }
})
