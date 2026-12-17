# gglaplot's arguments beside the new ones, by position, and at the edges
# of what gglaplot took

quiet <- function(expr) suppressMessages(expr)
tok <- function(...) unname(gla_token(...))

test_that("theme_gla keeps a new argument given beside an old one", {
  th <- quiet(theme_gla(legend = FALSE, gridlines = "x"))
  expect_s3_class(th$panel.grid.major.x, "element_line")
  expect_s3_class(th$panel.grid.major.y, "element_blank")
  expect_equal(th$legend.position, "none")
  th <- quiet(theme_gla(gla_theme = "inverse", gridlines = "x"))
  expect_s3_class(th$panel.grid.major.x, "element_line")
  expect_s3_class(th$panel.grid.major.y, "element_blank")
  expect_equal(th$plot.background$fill, tok("chart-surface", "dark"))
  th <- quiet(theme_gla(xgridlines = TRUE, axis_titles = "both"))
  expect_s3_class(th$axis.title.x, "element_text")
  expect_s3_class(th$axis.title.y, "element_text")
  expect_s3_class(th$panel.grid.major.x, "element_line")
  expect_s3_class(th$panel.grid.major.y, "element_line")
  th <- quiet(theme_gla(x_axis_title = TRUE, gridlines = "none"))
  expect_s3_class(th$axis.title.x, "element_text")
  expect_s3_class(th$panel.grid.major.y, "element_blank")
  # the new mode wins over the old theme name
  th <- quiet(theme_gla(gla_theme = "default", theme = "dark"))
  expect_equal(th$plot.background$fill, tok("chart-surface", "dark"))
  # and a new argument is still checked
  expect_error(quiet(theme_gla(legend = FALSE, gridlines = "diagonal")), "should be one of")
})

test_that("theme_gla says how to write gglaplot's arguments given by position", {
  expect_error(quiet(theme_gla("default", TRUE, TRUE)), "name gglaplot's arguments")
})

test_that("StatHighlight takes filter_type, as it did in gglaplot", {
  p <- ggplot(LDNUK, aes(Year, GPG, colour = location))
  expect_no_warning(max <- p + geom_point(stat = StatHighlight, filter_type = "max"))
  expect_equal(sort(build(max)$data[[1]]$y), sort(tapply(LDNUK$GPG, LDNUK$location, max)),
               ignore_attr = TRUE)
  low <- p + layer(geom = "point", stat = StatHighlight, position = "identity",
                   params = list(filter_type = "min"))
  expect_equal(sort(build(low)$data[[1]]$y), sort(tapply(LDNUK$GPG, LDNUK$location, min)),
               ignore_attr = TRUE)
  at <- p + geom_point(stat = StatHighlight, filter_type = "xy",
                       x_filt = as.Date("2007-01-01"))
  expect_true(all(build(at)$data[[1]]$x == as.numeric(as.Date("2007-01-01"))))
  # with neither it is the end, and the new name still works
  expect_true(all(build(p + geom_point(stat = StatHighlight))$data[[1]]$x ==
                    as.numeric(max(LDNUK$Year))))
  expect_no_warning(start <- p + geom_point(stat = StatHighlight, where = "start"))
  expect_true(all(build(start)$data[[1]]$x == as.numeric(min(LDNUK$Year))))
})

test_that("ggla_sf says that it does not take another stat or position", {
  skip_if_not_installed("sf")
  expect_warning(quiet(ggla_sf(stat = "sf_coordinates")), "are ignored")
  expect_warning(quiet(ggla_sf(position = "jitter")), "are ignored")
  expect_warning(quiet(ggla_sf(stat = StatIdentity)), "are ignored")
  expect_warning(quiet(ggla_sf(position = position_jitter())), "are ignored")
  expect_no_warning(quiet(ggla_sf()))
  expect_no_warning(quiet(ggla_sf(stat = "sf", position = "identity")))
  # the defaults given as the objects are the defaults
  expect_no_warning(quiet(ggla_sf(stat = StatSf, position = position_identity())))
  expect_no_warning(quiet(ggla_sf(position = PositionIdentity)))
})

test_that("a diverging palette counts a margin taken off as gglaplot did", {
  div <- function(...) quiet(gla_pal(palette_type = "diverging", ...))
  expect_no_warning(expect_length(div(n = 5, remove_margin = "left"), 5))
  expect_warning(expect_length(div(n = 6, remove_margin = "left"), 7), "must be odd")
  expect_no_warning(expect_length(div(n = 6, inc0 = TRUE, remove_margin = "right"), 6))
  expect_warning(expect_length(div(n = 7, inc0 = TRUE, remove_margin = "right"), 8),
                 "must be even")
  expect_no_warning(expect_length(div(n = 6, remove_margin = "both"), 6))
  expect_no_warning(expect_length(div(n = 7, inc0 = TRUE, remove_margin = "both"), 7))
  # the side that loses its margin is the shorter one, and starts a step in
  left <- div(n = 5, remove_margin = "left")
  expect_equal(left[1], tok("palette-blue-800"))
  expect_equal(left[5], tok("palette-darkpink-900"))
  mid <- div(n = 6, inc0 = TRUE, remove_margin = "right")
  expect_equal(mid[4], tok("data-neutral-0"))
  expect_error(div(n = 6, remove_margin = "middle"), "left, right or both")
  expect_error(quiet(gla_pal(palette_type = "quantitative", remove_margin = "none")),
               "left, right or both")
})

test_that("gglaplot's ramps run dark to light under either theme", {
  ramp <- function(...) quiet(gla_pal(palette_type = "quantitative", ...))
  div <- function(...) quiet(gla_pal(palette_type = "diverging", ...))
  lightness <- function(hex) colSums(grDevices::col2rgb(hex) * c(0.2126, 0.7152, 0.0722))
  # the dark tokens are numbered from the other end: 200 is the darkest
  expect_equal(ramp(n = 8), tok(paste0("palette-blue-", seq(900, 200, by = -100))))
  expect_equal(ramp(n = 8, gla_theme = "inverse"),
               tok(paste0("palette-blue-", seq(200, 900, by = 100)), "dark"))
  for (theme in c("default", "inverse")) {
    expect_true(all(diff(lightness(ramp(n = 6, gla_theme = theme))) > 0))
    expect_true(all(diff(lightness(ramp(n = 5, inc0 = TRUE, gla_theme = theme))) > 0))
    expect_true(all(diff(lightness(quiet(gla_pal("sequential", 4, gla_theme = theme)))) > 0))
  }
  # the margin taken off the left is the dark end, and zero is the lightest
  expect_equal(ramp(n = 7, remove_margin = "left", gla_theme = "inverse"),
               tok(paste0("palette-blue-", seq(300, 900, by = 100)), "dark"))
  expect_equal(ramp(n = 7, remove_margin = "right", gla_theme = "inverse"),
               tok(paste0("palette-blue-", seq(200, 800, by = 100)), "dark"))
  expect_equal(ramp(n = 3, inc0 = TRUE)[3], tok("palette-blue-100"))
  expect_equal(ramp(n = 3, inc0 = TRUE, gla_theme = "inverse")[3],
               tok("palette-blue-1000", "dark"))
  # a diverging palette has its darkest steps at the ends, round the
  # theme's neutral
  expect_equal(div(n = 5, inc0 = TRUE),
               tok(c("palette-blue-900", "palette-blue-200", "data-neutral-0",
                     "palette-darkpink-200", "palette-darkpink-900")))
  expect_equal(div(n = 5, inc0 = TRUE, gla_theme = "inverse"),
               tok(c("palette-blue-200", "palette-blue-900", "data-neutral-0",
                     "palette-darkpink-900", "palette-darkpink-200"), "dark"))
  expect_equal(div(n = 5, remove_margin = "left", theme = "dark")[c(1, 5)],
               tok(c("palette-blue-300", "palette-darkpink-200"), "dark"))
  # every colour in lower case, as the tokens are
  expect_true(all(c(ramp(n = 5), div(n = 7, inc0 = TRUE)) ==
                    tolower(c(ramp(n = 5), div(n = 7, inc0 = TRUE)))))
})

test_that("palette_name picks gglaplot's light and dark sets", {
  light <- quiet(gla_pal(palette_type = "categorical", palette_name = "light", n = 5))
  expect_equal(light, unname(unlist(gla_colours[paste0(c("blue", "purple", "yellow", "red",
                                                         "green"), "_light")])))
  dark <- quiet(gla_pal(palette_type = "categorical", palette_name = "dark", n = 2,
                        main_colours = "magenta"))
  expect_equal(dark, unname(unlist(gla_colours[c("magenta_dark", "blue_dark")])))
  expect_warning(all7 <- quiet(gla_pal(palette_type = "categorical", palette_name = "light",
                                       n = 9)), "7 categorical")
  expect_length(all7, 7)
  hi <- quiet(gla_pal(palette_type = "highlight", palette_name = "dark", n = c(1, 1)))
  expect_equal(hi, c(gla_colours$blue_dark, tok("data-context")))
  expect_error(quiet(gla_pal(palette_type = "categorical", palette_name = "light",
                             main_colours = "pink")), "light palette has no pink")
  # the ramps are built from the core colours alone, as they were
  expect_error(quiet(gla_pal(palette_type = "quantitative", palette_name = "light")),
               "core colours only")
  expect_error(quiet(gla_pal(palette_type = "diverging", palette_name = "brand")),
               "core colours only")
})

test_that("main_colours picks from the brand colours, as it did in gglaplot", {
  brand <- function(...) quiet(gla_pal(palette_type = "categorical", palette_name = "brand", ...))
  b <- gla_brand
  expect_equal(brand(), unname(b[c("pink", "cyan", "darkpink", "mustard", "red")]))
  expect_equal(brand(main_colours = "cyan"),
               unname(b[c("cyan", "pink", "darkpink", "mustard", "red")]))
  expect_equal(brand(main_colours = c("mustard", "dkpink")),
               unname(b[c("mustard", "darkpink", "pink", "cyan", "red")]))
  expect_equal(brand(main_colours = "red", n = 2), unname(b[c("red", "pink")]))
  expect_error(brand(main_colours = "green"), "brand palette has no green. It has pink, cyan")
  # the highlight palette opens with the brand's pink, then the colour asked for
  hi <- function(...) quiet(gla_pal(palette_type = "highlight", palette_name = "brand", ...))
  expect_equal(hi(), c(b[["pink"]], rep(tok("data-context"), 5)))
  expect_equal(hi(main_colours = "cyan", n = c(2, 1)),
               c(unname(b[c("cyan", "pink")]), tok("data-context")))
})

test_that("a highlight palette keeps its total when it runs out of colours", {
  expect_no_warning(
    hi <- quiet(gla_pal(palette_type = "highlight", main_colours = "pink", n = c(2, 3)))
  )
  expect_equal(hi, c(tok(c("data-categorical-pink", "data-primary")),
                     rep(tok("data-context"), 3)))
  expect_warning(long <- quiet(gla_pal(palette_type = "highlight", n = c(12, 2))),
                 "Only 8 highlight colours")
  expect_equal(long, c(unname(gla_pal()), rep(tok("data-context"), 6)))
})

test_that("gla_pal reads the type beside gglaplot's arguments", {
  expect_equal(quiet(gla_pal("sequential", 5, gla_theme = "inverse")),
               quiet(gla_pal(gla_theme = "inverse", palette_type = "quantitative", n = 5)))
  expect_equal(quiet(gla_pal("diverging", main_colours = c("blue", "red"))),
               quiet(gla_pal(palette_type = "diverging", main_colours = c("blue", "red"))))
  expect_equal(quiet(gla_pal("categorical", 3, gla_theme = "inverse")),
               unname(gla_pal("categorical", 3, theme = "dark")))
  # a palette gglaplot did not have
  expect_error(gla_pal("sex", gla_theme = "inverse"), "no \"sex\" palette")
  # the new mode beside an old argument
  expect_equal(quiet(gla_pal(palette_type = "categorical", n = 2, theme = "dark")),
               unname(gla_pal(n = 2, theme = "dark")))
  expect_equal(quiet(gla_pal(gla_theme = "default", palette_type = "categorical", n = 2,
                             theme = "dark")),
               unname(gla_pal(n = 2, theme = "dark")))
  expect_error(quiet(gla_pal(gla_theme = "blue", n = 2, theme = "dark")), "default")
  # a mode that is not one stops, a palette type in its place included
  expect_error(quiet(gla_pal(theme = "highlight", palette_type = "categorical", n = 2)),
               "light.*dark")
  expect_error(quiet(gla_pal(palette_type = "categorical", palette_name = "light",
                             theme = "inverse")), "light.*dark")
})

test_that("gla_pal takes gglaplot's arguments by position", {
  expect_equal(quiet(gla_pal("default", "categorical", "core", NULL, 3)), unname(gla_pal(n = 3)))
  expect_equal(quiet(gla_pal("default", "categorical", "light", "purple", 2)),
               unname(unlist(gla_colours[c("purple_light", "blue_light")])))
  expect_equal(quiet(gla_pal("inverse", "quantitative", n = 3)),
               quiet(gla_pal(gla_theme = "inverse", palette_type = "quantitative", n = 3)))
  expect_equal(quiet(gla_pal(gla_theme = "default", "highlight", n = c(1, 1))),
               tok(c("data-primary", "data-context")))
  # with the theme given by name the rest still follow in gglaplot's order
  light <- function(...) unname(unlist(gla_colours[paste0(c(...), "_light")]))
  expect_equal(quiet(gla_pal(gla_theme = "default", "categorical", "light")),
               light("blue", "purple", "yellow", "red", "green", "turquoise"))
  expect_equal(quiet(gla_pal(gla_theme = "inverse", "categorical", "light", "purple", 2)),
               light("purple", "blue"))
  expect_equal(quiet(gla_pal(gla_theme = "default", "highlight", "brand", NULL, c(1, 2))),
               c(gla_brand[["pink"]], rep(tok("data-context"), 2)))
  expect_equal(quiet(gla_pal(gla_theme = "default", "quantitative", "core", "red", 3, TRUE)),
               quiet(gla_pal(palette_type = "quantitative", main_colours = "red", n = 3,
                             inc0 = TRUE)))
  expect_error(quiet(gla_pal(gla_theme = "default", "sex", "light")), "no \"sex\" palette")
  expect_error(quiet(gla_pal("default", "categorical", "core", NULL, 3, FALSE, "left", 1)),
               "more arguments than gglaplot")
  expect_error(quiet(gla_pal(gla_theme = "default", "categorical", 3, "light", "pink")),
               "Name gglaplot's arguments")
  expect_error(quiet(gla_pal(palette_type = "categorical", n = c(1, 2))), "one number")
})

test_that("the note on an old palette says where the new one differs", {
  withr::local_options(list(rlib_message_verbosity = "verbose"))
  expect_message(gla_pal(palette_type = "quantitative"), "dark to light")
  expect_message(gla_pal(palette_type = "diverging"), "blue to dark pink")
  expect_message(gla_pal(palette_type = "categorical"), "unname")
  expect_message(gla_pal(palette_type = "highlight"), "scale_colour_gla")
})
