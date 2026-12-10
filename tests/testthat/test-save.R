test_that("gla_save writes a 2:1 image at the web size, doubled", {
  skip_if_not_installed("ragg")
  skip_if_not_installed("png")
  p <- ggplot(gla_yearly, aes(year, average, colour = series)) + geom_gla_line() + theme_gla()
  f <- withr::local_tempfile(fileext = ".png")
  gla_save(p, f)
  expect_true(file.exists(f))
  img <- png::readPNG(f)
  expect_equal(dim(img)[1:2], c(880, 1760))
  g <- withr::local_tempfile(fileext = ".png")
  gla_save(p, g, width = 400, height = 300, scale = 1)
  expect_equal(dim(png::readPNG(g))[1:2], c(300, 400))
})

test_that("an SVG declares Inter as a web font unless told not to", {
  skip_if_not_installed("svglite")
  p <- ggplot(gla_yearly, aes(year, average, colour = series)) + geom_gla_line() +
    scale_colour_gla() + gla_labs(title = "A title") + theme_gla()
  f <- withr::local_tempfile(fileext = ".svg")
  gla_save(p, f)
  svg <- paste(readLines(f, warn = FALSE), collapse = "\n")
  expect_match(svg, "@font-face")
  expect_match(svg, "fontsource/inter")
  # each weight the text is set in is a face of the family the text names
  faces <- regmatches(svg, gregexpr("@font-face[^}]*}", svg))[[1]]
  expect_true(all(grepl('font-family: "Inter";', faces)))
  declared <- as.integer(sub(".*font-weight: ([0-9]+).*", "\\1", faces))
  used <- unique(as.integer(sub(".*font-weight: ([0-9]+).*", "\\1",
                                grep("font-weight", strsplit(svg, "<text")[[1]][-1],
                                     value = TRUE))))
  expect_true(all(c(500, 600) %in% used))
  expect_true(all(used %in% declared))
  expect_setequal(declared, c(400, 500, 600, 700))
  plain <- withr::local_tempfile(fileext = ".svg")
  gla_save(p, plain, web_fonts = FALSE)
  expect_no_match(paste(readLines(plain, warn = FALSE), collapse = "\n"), "@font-face")
})

# theme_gla() as it comes out when no device that draws the bundled Inter
# is open, whatever is installed on the machine running the tests
fell_back <- function(...) {
  withr::local_options(gglaplot2.font = NULL)
  testthat::with_mocked_bindings(theme_gla(...), inter_available = function(family) FALSE)
}

svg_families <- function(file) {
  text <- strsplit(paste(readLines(file, warn = FALSE), collapse = "\n"), "<text")[[1]][-1]
  named <- regmatches(text, regexpr("font-family: [^;]+", text))
  unique(gsub("font-family: |[\"']", "", named))
}

test_that("theme_gla notes that it fell back, and only then", {
  expect_true(fell_back()$gglaplot2.fallback)
  expect_equal(fell_back()$text$family, "")
  expect_false(withr::with_options(list(gglaplot2.font = "inter"), theme_gla())$gglaplot2.fallback)
  expect_false(withr::with_options(list(gglaplot2.font = "sans"), theme_gla())$gglaplot2.fallback)
  # a family that was asked for is not a fall back, the empty one included
  expect_false(fell_back(base_family = "")$gglaplot2.fallback)
  expect_false(fell_back(base_family = "serif")$gglaplot2.fallback)
  map <- withr::with_options(
    list(gglaplot2.font = NULL),
    testthat::with_mocked_bindings(theme_gla_map(), inter_available = function(family) FALSE)
  )
  expect_true(map$gglaplot2.fallback)
  # the map theme passes a family it was given on to theme_gla()
  serif <- theme_gla_map(base_family = "serif")
  expect_equal(serif$text$family, "serif")
  expect_false(serif$gglaplot2.fallback)
})

test_that("a chart whose theme fell back to the device's sans is saved in Inter", {
  skip_if_not_installed("svglite")
  withr::local_options(gglaplot2.font = NULL)
  p <- ggplot(gla_yearly, aes(year, average, colour = series)) + geom_gla_line() +
    scale_colour_gla() +
    gla_labs(eyebrow = "Demo", title = "A title", source = "S", note = "N") +
    fell_back(axis_titles = "both")
  expect_equal(p$theme$text$family, "")
  q <- with_inter(p)
  # the same theme as one built with Inter to hand
  inter <- withr::with_options(list(gglaplot2.font = "inter"), theme_gla(axis_titles = "both"))
  for (name in names(inter)) {
    expect_equal(q$theme[[name]], inter[[name]], info = name)
  }
  expect_equal(q$theme$plot.title$family, "Inter SemiBold")
  expect_equal(q$theme$plot.title$eyebrow$family, "Inter Medium")
  expect_equal(q$theme$geom$family, "Inter Medium")
  # the caller's plot is as it was
  expect_equal(p$theme$text$family, "")
  # an SVG as it is saved by default, with its web fonts, and without them
  f <- withr::local_tempfile(fileext = ".svg")
  gla_save(p, f)
  expect_equal(svg_families(f), "Inter")
  plain <- withr::local_tempfile(fileext = ".svg")
  gla_save(p, plain, web_fonts = FALSE)
  expect_equal(svg_families(plain), "Inter")
  text <- strsplit(paste(readLines(plain, warn = FALSE), collapse = "\n"), "<text")[[1]][-1]
  expect_true(any(grepl("font-weight: 600", text)))
  expect_true(any(grepl("font-weight: 500", text)))
})

test_that("a PNG of a fell back chart is the PNG of the chart built in Inter", {
  skip_if_not_installed("ragg")
  withr::local_options(gglaplot2.font = NULL)
  chart <- function(theme) {
    ggplot(gla_yearly, aes(year, average, colour = series)) + geom_gla_line() +
      scale_colour_gla() + gla_labs(eyebrow = "Demo", title = "A title", source = "S") + theme
  }
  tiles <- function(theme) {
    d <- data.frame(part = c("a", "b", "c"), value = c(5, 3, 2))
    ggplot(d, aes(area = value, fill = part, label = part)) + geom_gla_treemap() + theme
  }
  inter <- withr::with_options(list(gglaplot2.font = "inter"), theme_gla())
  for (make in list(chart, tiles)) {
    fell <- withr::local_tempfile(fileext = ".png")
    built <- withr::local_tempfile(fileext = ".png")
    sans <- withr::local_tempfile(fileext = ".png")
    gla_save(make(fell_back()), fell, width = 400, height = 240, scale = 1)
    gla_save(make(inter), built, width = 400, height = 240, scale = 1)
    withr::with_options(list(gglaplot2.font = "sans"),
                        gla_save(make(fell_back()), sans, width = 400, height = 240, scale = 1))
    expect_identical(unname(tools::md5sum(fell)), unname(tools::md5sum(built)))
    # and it is not what the device's sans draws
    expect_false(identical(unname(tools::md5sum(fell)), unname(tools::md5sum(sans))))
  }
})

test_that("the Inter put back on saving leaves a chosen typeface alone", {
  withr::local_options(gglaplot2.font = NULL)
  base <- ggplot(gla_yearly, aes(year, average, colour = series)) + geom_gla_line() +
    gla_labs(title = "A title")
  unchanged <- function(plot) expect_identical(with_inter(plot)$theme, plot$theme)
  # a family given to the theme, the empty one included
  unchanged(base + fell_back(base_family = "serif"))
  unchanged(base + fell_back(base_family = ""))
  # a theme built under the option that asks for the device's sans
  unchanged(base + withr::with_options(list(gglaplot2.font = "sans"), theme_gla()))
  # another theme altogether, and a complete theme added over a fell back one
  unchanged(base + theme_grey())
  unchanged(base + fell_back() + theme_minimal())
  # a save made under the option that asks for the device's sans
  withr::with_options(list(gglaplot2.font = "sans"), unchanged(base + fell_back()))
  # under the option that asks for Inter, a fell back chart is put right
  q <- withr::with_options(list(gglaplot2.font = "inter"), with_inter(base + fell_back()))
  expect_equal(q$theme$text$family, "Inter")
  # an element the caller set afterwards is kept, the rest put back
  own <- base + fell_back(axis_titles = "both") +
    theme(axis.title = element_text(family = "mono"), legend.text = element_text(face = "italic"))
  q <- with_inter(own)
  expect_equal(q$theme$axis.title$family, "mono")
  expect_equal(q$theme$legend.text$face, "italic")
  expect_equal(q$theme$plot.title$family, "Inter SemiBold")
  # a title or a footer taken off does not stop the rest
  bare <- with_inter(base + fell_back() +
                       theme(plot.title = element_blank(), plot.caption = element_blank()))
  expect_equal(bare$theme$text$family, "Inter")
  expect_equal(bare$theme$legend.text$family, "Inter Medium")
  # something that is not a ggplot is handed back as it came
  grob <- grid::rectGrob()
  expect_identical(with_inter(grob), grob)
  # a theme set for the session and not added to the plot
  old <- theme_set(fell_back())
  withr::defer(theme_set(old))
  expect_equal(with_inter(base)$theme$text$family, "Inter")
})

test_that("only the devices that draw registered fonts put Inter back", {
  skip_if_not_installed("ragg")
  skip_if_not_installed("svglite")
  expect_true(draws_inter("chart.png"))
  expect_true(draws_inter("chart.SVG"))
  expect_true(draws_inter("chart.jpeg"))
  expect_false(draws_inter("chart.pdf"))
  # a device the caller chose is the caller's business
  p <- ggplot(gla_yearly, aes(year, average)) + geom_gla_line() + fell_back()
  f <- withr::local_tempfile(fileext = ".png")
  testthat::local_mocked_bindings(with_inter = function(plot) stop("Inter was put back"))
  expect_no_error(gla_save(p, f, device = ragg::agg_png))
  expect_error(gla_save(p, f), "Inter was put back")
})
