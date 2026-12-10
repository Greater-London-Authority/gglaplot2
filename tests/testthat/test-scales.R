test_that("the auto scale colours by level name", {
  d <- data.frame(x = 1:4, y = 1:4, area = c("England", "London", "England", "London"))
  p <- ggplot(d, aes(x, y, colour = area)) + geom_point() + scale_colour_gla()
  b <- build(p)
  london <- unique(b$data[[1]]$colour[d$area == "London"])
  england <- unique(b$data[[1]]$colour[d$area == "England"])
  expect_equal(tolower(london), tolower(unname(gla_token("data-primary"))))
  expect_equal(tolower(england), tolower(unname(gla_token("data-context"))))
})

test_that("the auto scale is the categorical palette for plain names", {
  p <- ggplot(mtcars, aes(wt, mpg, colour = factor(cyl))) + geom_point() + scale_colour_gla()
  b <- build(p)
  used <- unique(b$data[[1]]$colour)
  expect_setequal(tolower(used), tolower(unname(gla_pal(n = 3))))
})

test_that("the categorical scale colours series in palette order", {
  p <- ggplot(mtcars, aes(wt, mpg, colour = factor(cyl))) + geom_point() +
    scale_colour_gla("categorical")
  b <- build(p)
  used <- unique(b$data[[1]]$colour)
  expect_setequal(tolower(used), tolower(unname(gla_pal(n = 3))))
})

test_that("the sex scale maps by level name whatever the order", {
  d <- data.frame(x = 1:4, y = 1:4, sex = c("Men", "Women", "Men", "Women"))
  p <- ggplot(d, aes(x, y, colour = sex)) + geom_point() + scale_colour_gla("sex")
  b <- build(p)
  got <- unique(b$data[[1]][, c("colour")])
  expect_true(tolower(gla_pal("sex")[["Women"]]) %in% tolower(got))
  expect_true(tolower(gla_pal("sex")[["Men"]]) %in% tolower(got))
})

test_that("too many levels for the palette is an error at build", {
  d <- data.frame(x = 1:9, y = 1:9, g = letters[1:9])
  p <- ggplot(d, aes(x, y, colour = g)) + geom_point() + scale_colour_gla()
  expect_error(build(p), "Fold the categories")
  q <- ggplot(d, aes(x, y, colour = g)) + geom_point() + scale_colour_gla("categorical")
  expect_error(build(q), "Fold the categories")
})

test_that("missing values take data-empty", {
  d <- data.frame(x = 1:3, y = 1:3, g = c("a", NA, "b"))
  p <- ggplot(d, aes(x, y, colour = g)) + geom_point() + scale_colour_gla()
  b <- build(p)
  expect_equal(tolower(b$data[[1]]$colour[2]), tolower(unname(gla_token("data-empty"))))
})

test_that("the continuous scales build", {
  p <- ggplot(mtcars, aes(wt, mpg, colour = hp)) + geom_point() + scale_colour_gla_c()
  expect_no_error(build(p))
  q <- ggplot(mtcars, aes(wt, mpg, fill = hp)) + geom_point(shape = 21) +
    scale_fill_gla_c("diverging")
  expect_no_error(build(q))
})

lopsided <- data.frame(x = 1:6, y = 1:6, v = c(-80, -45, -30, -5, 2, 5))
fills <- function(p) tolower(build(p)$data[[1]]$fill)
fill_scale <- function(p) build(p)$plot$scales$get_scales("fill")

test_that("the continuous diverging scale puts the neutral at the midpoint, not mid-data", {
  neutral <- tolower(unname(gla_token("data-neutral-0")))
  d <- transform(lopsided, v = c(-80, -30, 0, 2, 5, 80))
  p <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) + scale_fill_gla_c("diverging")
  got <- fills(p)
  expect_equal(got[3], neutral)
  expect_equal(got[1], tolower(gla_pal("diverging")[1]))
  expect_equal(got[6], tolower(gla_pal("diverging")[5]))
  q <- ggplot(d, aes(x, y, fill = v + 100)) + geom_point(shape = 21) +
    scale_fill_gla_c("diverging", midpoint = 100)
  expect_equal(fills(q)[3], neutral)
  # the sequential ramp is untouched by midpoint
  s <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) + scale_fill_gla_c()
  expect_equal(fills(s)[1], tolower(gla_pal("sequential")[1]))
})

test_that("the binned diverging scale counts bins out from zero and colours each side", {
  p <- ggplot(lopsided, aes(x, y, fill = v)) + geom_point(shape = 21) +
    scale_fill_gla_b("diverging")
  sc <- fill_scale(p)
  br <- sc$get_breaks()
  lim <- sc$get_limits()
  expect_true(0 %in% br)
  step <- diff(br)[1]
  expect_true(all(abs(diff(br) - step) < 1e-8))
  # the limits widen to whole bins
  edges <- sort(unique(c(lim, br)))
  expect_true(all(abs(edges / step - round(edges / step)) < 1e-8))
  expect_lte(lim[1], -80)
  expect_gte(lim[2], 5)
  # four bins below zero, one above: the reds of a four-step ramp and one light blue
  n_down <- sum(edges < 0)
  n_up <- sum(edges > 0)
  expect_equal(c(n_down, n_up), c(4, 1))
  pal <- tolower(gla_pal("diverging", c(4, 1)))
  bins <- cut(lopsided$v, edges, labels = FALSE, include.lowest = TRUE)
  expect_equal(fills(p), pal[bins])
  expect_equal(fills(p)[5], fills(p)[6])
  expect_no_error(draw(p))
})

test_that("the binned diverging scale takes a midpoint, limits, breaks and a guide", {
  neutral <- tolower(unname(gla_token("data-neutral-0")))
  m <- ggplot(lopsided, aes(x, y, fill = v + 100)) + geom_point(shape = 21) +
    scale_fill_gla_b("diverging", midpoint = 100)
  expect_true(100 %in% fill_scale(m)$get_breaks())
  expect_equal(fills(m), fills(ggplot(lopsided, aes(x, y, fill = v)) + geom_point(shape = 21) +
                                 scale_fill_gla_b("diverging")))
  # values past the limits take the end step rather than going missing
  q <- ggplot(lopsided, aes(x, y, fill = v)) + geom_point(shape = 21) +
    scale_fill_gla_b("diverging", limits = c(-20, 20))
  got <- fills(q)
  expect_false(anyNA(got))
  expect_equal(fill_scale(q)$get_breaks(), c(-10, 0, 10))
  expect_equal(got[1:3], rep(tolower(gla_pal("diverging", c(2, 2))[1]), 3))
  expect_equal(got[4], tolower(gla_pal("diverging", c(2, 2))[2]))
  # a bin that holds the midpoint is the neutral
  s <- ggplot(transform(lopsided, v = replace(v, 4, 0)), aes(x, y, fill = v)) +
    geom_point(shape = 21) + scale_fill_gla_b("diverging", breaks = c(-40, -1, 1))
  expect_equal(fills(s)[3:5], c(tolower(gla_pal("diverging", c(2, 1))[2]), neutral,
                                tolower(gla_pal("diverging", c(2, 1))[3])))
  # ggplot2's other arguments pass through
  g <- ggplot(lopsided, aes(x, y, fill = v)) + geom_point(shape = 21) +
    scale_fill_gla_b("diverging", n.breaks = 10, guide = "bins", name = "Change")
  expect_gt(length(fill_scale(g)$get_breaks()), 4)
  expect_no_error(draw(g))
  # dark mode reads the dark tokens
  dk <- ggplot(lopsided, aes(x, y, fill = v)) + geom_point(shape = 21) +
    scale_fill_gla_b("diverging", theme = "dark")
  expect_equal(fills(dk)[1], tolower(gla_pal("diverging", c(4, 1), theme = "dark")[1]))
  # missing values take data-empty
  na <- ggplot(transform(lopsided, v = replace(v, 2, NA)), aes(x, y, fill = v)) +
    geom_point(shape = 21) + scale_fill_gla_b("diverging")
  expect_equal(fills(na)[2], tolower(unname(gla_token("data-empty"))))
})

test_that("the binned sequential scale cuts the ramp into as many steps as bins", {
  p <- ggplot(lopsided, aes(x, y, fill = v)) + geom_point(shape = 21) + scale_fill_gla_b()
  sc <- fill_scale(p)
  edges <- sort(unique(c(sc$get_limits(), sc$get_breaks())))
  bins <- length(edges) - 1
  steps <- tolower(sc$map(edges[-1] - diff(edges) / 2))
  expect_equal(length(unique(steps)), bins)
  expect_true(all(fills(p) %in% steps))
  expect_equal(tolower(sc$map(sc$get_limits()[1])), tolower(unname(gla_token("palette-blue-200"))))
  expect_equal(tolower(sc$map(sc$get_limits()[2])), tolower(unname(gla_token("palette-blue-900"))))
  expect_no_error(draw(p))
  c2 <- ggplot(lopsided, aes(x, y, colour = v)) + geom_point() + scale_colour_gla_b()
  expect_no_error(build(c2))
})

test_that("the line styles are solid then dashed, and the scale maps them in order", {
  styles <- gla_linetypes()
  expect_equal(unname(styles[1:2]), c("solid", "22"))
  expect_equal(length(gla_linetypes(2)), 2)
  expect_error(gla_linetypes(5), "facet")
  d <- rbind(cbind(gla_yearly, kind = "Yearly average"),
             cbind(transform(gla_yearly, average = mean(average)), kind = "Mean"))
  p <- ggplot(d, aes(year, average, colour = series, linetype = kind)) + geom_gla_line() +
    scale_colour_gla() + scale_linetype_gla() + theme_gla()
  b <- build(p)
  sc <- b$plot$scales$get_scales("linetype")
  expect_equal(unname(sc$map(c("Mean", "Yearly average"))), c("solid", "22"))
  expect_setequal(unique(b$data[[1]]$linetype), c("solid", "22"))
  expect_no_error(draw(p))
})

test_that("the ramp guides stand on the right whatever the theme's legend position", {
  drawn_at <- function(p) {
    f <- tempfile(fileext = ".png")
    ragg::agg_png(f)
    on.exit({
      grDevices::dev.off()
      unlink(f)
    }, add = TRUE)
    g <- ggplot2::ggplotGrob(p)
    is_box <- grepl("^guide-box-", g$layout$name)
    drawn <- vapply(g$grobs[is_box], function(x) !inherits(x, "zeroGrob"), logical(1))
    sub("^guide-box-", "", g$layout$name[is_box][drawn])
  }
  p <- ggplot(lopsided, aes(x, y, fill = v)) + geom_point(shape = 21)
  expect_equal(drawn_at(p + scale_fill_gla_b("diverging") + theme_gla()), "right")
  expect_equal(drawn_at(p + scale_fill_gla_c() + theme_gla(legend = "bottom")), "right")
  expect_equal(drawn_at(p + scale_fill_gla_b("diverging") + theme_gla(legend = "none")),
               character())
  # a guide passed to the scale keeps the theme's position
  expect_equal(drawn_at(p + scale_fill_gla_b("diverging", guide = "bins") + theme_gla()), "top")
})

test_that("steps fixes the bins each side of the midpoint", {
  # -5 to 2: three a side, each side at its own rounded width
  d <- data.frame(x = 1:7, y = 1, v = c(-5, -3, -1, 0.5, 1.5, 2.5, -4.5))
  three <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) +
    scale_fill_gla_b("diverging", steps = 3)
  sc <- fill_scale(three)
  expect_equal(sc$get_breaks(), c(-4, -2, 0, 1, 2))
  expect_equal(sc$get_limits(), c(-6, 3))
  expect_equal(length(unique(fills(three))), 6)
  # a different count each side
  uneven <- ggplot(lopsided, aes(x, y, fill = v)) + geom_point(shape = 21) +
    scale_fill_gla_b("diverging", steps = c(2, 4))
  br <- fill_scale(uneven)$get_breaks()
  expect_equal(sum(br < 0), 1)
  expect_equal(sum(br > 0), 3)
  expect_true(0 %in% br)
  # with limits the steps divide them exactly
  fixed <- ggplot(lopsided, aes(x, y, fill = v)) + geom_point(shape = 21) +
    scale_fill_gla_b("diverging", steps = 3, limits = c(-6, 3))
  expect_equal(fill_scale(fixed)$get_breaks(), c(-4, -2, 0, 1, 2))
  # data all on one side leaves the other side empty
  falls <- ggplot(data.frame(x = 1:3, y = 1, v = c(-8, -3, -1)), aes(x, y, fill = v)) +
    geom_point(shape = 21) + scale_fill_gla_b("diverging", steps = 3)
  expect_equal(fill_scale(falls)$get_breaks(), c(-6, -3))
  expect_equal(fill_scale(falls)$get_limits(), c(-9, 0))
  # the midpoint moves with it
  shifted <- ggplot(data.frame(x = 1:4, y = 1, v = c(95, 98, 101, 104)), aes(x, y, fill = v)) +
    geom_point(shape = 21) + scale_fill_gla_b("diverging", midpoint = 100, steps = 2)
  expect_equal(fill_scale(shifted)$get_breaks(), c(97.5, 100, 102))
  expect_error(scale_fill_gla_b("sequential", steps = c(2, 3)), "one whole number")
  expect_error(scale_fill_gla_b("diverging", steps = 2.5), "whole number")
  expect_error(scale_fill_gla_b("diverging", steps = c(1, 2, 3)), "whole number")
  expect_equal(nice_step(1.67), 2)
  expect_equal(nice_step(0.67), 1)
  expect_equal(nice_step(12.7), 20)
  expect_equal(nice_step(2.67), 3)
  expect_equal(nice_step(3.2), 4)
  expect_equal(nice_step(2.5), 2.5)
  expect_equal(nice_step(0), 0)
})

test_that("steps fixes the bins of the sequential scale", {
  d <- data.frame(x = 1:6, y = 1, v = c(3, 12, 25, 31, 44, 47))
  five <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) + scale_fill_gla_b(steps = 5)
  sc <- fill_scale(five)
  expect_equal(sc$get_breaks(), c(10, 20, 30, 40))
  expect_equal(sc$get_limits(), c(0, 50))
  expect_equal(length(unique(fills(five))), 5)
  # the grid starts at a multiple of the width below the data and widens
  # its step when that grid would not reach the top
  small <- ggplot(data.frame(x = 1:3, y = 1, v = c(0.3, 0.6, 0.9)), aes(x, y, fill = v)) +
    geom_point(shape = 21) + scale_fill_gla_b(steps = 3)
  expect_equal(fill_scale(small)$get_breaks(), c(0.5, 0.75))
  expect_equal(fill_scale(small)$get_limits(), c(0.25, 1))
  # with limits the steps divide them exactly
  fixed <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) +
    scale_fill_gla_b(steps = 4, limits = c(0, 60))
  expect_equal(fill_scale(fixed)$get_breaks(), c(15, 30, 45))
  # without steps the scale is ggplot2's
  plain <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) + scale_fill_gla_b()
  expect_equal(fill_scale(plain)$get_breaks(), c(10, 20, 30, 40))
  expect_no_error(draw(five))
  expect_no_error(build(ggplot(d, aes(x, y, colour = v)) + geom_point() +
                          scale_colour_gla_b(steps = 3)))
})

# the change in payrolled employees by borough, August 2026: one far fall,
# a cluster of small ones and three rises
paye <- c(-5.31, -2, -1.95, -1.94, -1.73, -1.69, -1.69, -1.53, -1.51, -1.42, -1.35, -1.33,
          -1.27, -1.26, -1.2, -1.07, -1.05, -1.01, -0.98, -0.91, -0.91, -0.91, -0.86, -0.82,
          -0.78, -0.72, -0.71, -0.54, -0.27, -0.12, 0.19, 0.26, 0.41)

test_that("classed breaks sit in the gaps between the classes and move no value", {
  for (m in c("jenks", "quantile", "boxplot", "sd", "headtails", "geometric")) {
    b <- gla_class_breaks(paye, m, n = c(5, 1), midpoint = 0)
    lim <- attr(b, "limits")
    expect_true(all(b > lim[1] & b < lim[2]), info = m)
    expect_true(0 %in% b, info = m)
    expect_true(all(diff(b) > 0), info = m)
    expect_false(any(paye %in% b), info = m)
    expect_equal(sum(attr(b, "counts")), length(paye), info = m)
    expect_equal(length(attr(b, "counts")), length(b) + 1, info = m)
  }
})

test_that("Jenks is Fisher's partition, written at the coarsest precision that holds it", {
  b <- gla_class_breaks(paye, "jenks", n = c(5, 1), midpoint = 0)
  expect_equal(as.numeric(b), c(-3.7, -1.6, -1.1, -0.6, 0))
  expect_equal(attr(b, "limits"), c(-5.4, 0.5))
  expect_equal(attr(b, "digits"), 1L)
  expect_equal(attr(b, "counts"), c(1L, 6L, 8L, 12L, 3L, 3L))
  skip_if_not_installed("classInt")
  falls <- paye[paye < 0]
  ours <- cut(falls, c(-Inf, b[b < 0], 0), labels = FALSE)
  theirs <- classInt::findCols(classInt::classIntervals(falls, 5, style = "fisher"))
  expect_equal(as.integer(factor(ours)), as.integer(factor(theirs)))
})

test_that("each method classes as it says, and the degenerate cases are defined", {
  q <- gla_class_breaks(paye, "quantile", n = c(5, 1), midpoint = 0)
  expect_true(all(abs(attr(q, "counts")[1:5] - 6) <= 1))
  # the box plot's fence sets the far fall apart; head/tail peels one value at a time
  expect_equal(attr(gla_class_breaks(paye, "boxplot", midpoint = 0), "counts")[1], 1L)
  expect_equal(attr(gla_class_breaks(paye, "headtails", n = c(5, 1), midpoint = 0), "counts")[1:2],
               c(1L, 1L))
  g <- gla_class_breaks(c(1, 2, 2, 3, 8, 9, 30, 55, 120), "geometric", n = 4)
  expect_equal(as.numeric(g), c(6, 20, 42))
  # an end already at the precision stays where it is
  expect_equal(attr(g, "limits"), c(1, 120))
  # so a diverging side the values do not reach gets no bin
  one_side <- gla_class_breaks(c(0, 1, 3), "jenks", n = 3, midpoint = 0)
  expect_equal(attr(one_side, "limits"), c(0, 3))
  expect_false(any(one_side < 0))
  expect_error(gla_class_breaks(c(0, 1, 5), "geometric"), "above zero")
  set.seed(4)
  s <- gla_class_breaks(rnorm(200, 50, 10), "sd")
  expect_true(length(s) >= 3)
  expect_true(all(diff(s) > 9 & diff(s) < 11))
  # the box plot and standard deviation want more than a handful of values
  expect_length(gla_class_breaks(c(1, 2, 9), "boxplot"), 0)
  # fewer distinct values than bins: a bin per value, no error
  expect_length(gla_class_breaks(c(1, 1, 2, 2, 3), "jenks", n = 5), 2)
  # whole numbers round to tens when every gap allows it
  wide <- gla_class_breaks(c(3, 5, 8, 41, 44, 47, 90, 95), "jenks", n = 3)
  expect_equal(as.numeric(wide), c(20, 70))
  expect_equal(attr(wide, "digits"), -1L)
  expect_equal(attr(wide, "limits"), c(0, 100))
  # limits set by the caller hold, and the values beyond them class at the edge
  held <- gla_class_breaks(paye, "jenks", n = c(4, 1), midpoint = 0, limits = c(-2.5, 0.5))
  expect_equal(attr(held, "limits"), c(-2.5, 0.5))
  expect_true(all(held > -2.5))
  expect_error(gla_class_breaks(paye, "jenks", n = 2.5), "whole number")
  expect_length(gla_class_breaks(numeric(), "jenks"), 0)
})

test_that("the stepped scales class their bins by a method", {
  d <- data.frame(x = seq_along(paye), y = 1, v = paye)
  p <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) +
    scale_fill_gla_b("diverging", method = "jenks", steps = c(5, 1),
                     labels = label_gla_percent(scale = 1))
  sc <- ggplot_build(p)$plot$scales$get_scales("fill")
  expect_equal(sc$get_breaks(), c(-3.7, -1.6, -1.1, -0.6, 0))
  expect_equal(sc$get_limits(), c(-5.4, 0.5))
  # the legend prints at the breaks' precision, and there is a colour per bin
  expect_true("-5.4% to -3.7%" %in% get_guide_data(p, "fill")$.label)
  expect_equal(length(unique(ggplot_build(p)$data[[1]]$fill)), 6)
  # breaks given win over the method
  p2 <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) +
    scale_fill_gla_b("diverging", method = "jenks", breaks = c(-2, -1, 0))
  expect_equal(ggplot_build(p2)$plot$scales$get_scales("fill")$get_breaks(), c(-2, -1, 0))
  # limits given are kept, and the value beyond them reads "Below"
  p3 <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) +
    scale_fill_gla_b("diverging", method = "jenks", steps = c(4, 1), limits = c(-2.5, 0.5),
                     labels = label_gla_percent(scale = 1))
  expect_equal(ggplot_build(p3)$plot$scales$get_scales("fill")$get_limits(), c(-2.5, 0.5))
  expect_true(any(startsWith(get_guide_data(p3, "fill")$.label, "Below")))
  # three a side unless steps says otherwise
  p4 <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) +
    scale_fill_gla_b("diverging", method = "quantile")
  expect_length(ggplot_build(p4)$plot$scales$get_scales("fill")$get_breaks(), 5)
  # the sequential scale and the colour scale take a method too
  p5 <- ggplot(d, aes(x, y, fill = abs(v) * 1000)) + geom_point(shape = 21) +
    scale_fill_gla_b(method = "quantile", steps = 4)
  sc5 <- ggplot_build(p5)$plot$scales$get_scales("fill")
  expect_length(sc5$get_breaks(), 3)
  expect_equal(length(unique(ggplot_build(p5)$data[[1]]$fill)), 4)
  p6 <- ggplot(d, aes(x, y, colour = v)) + geom_point() +
    scale_colour_gla_b("diverging", method = "boxplot")
  expect_true(0 %in% ggplot_build(p6)$plot$scales$get_scales("colour")$get_breaks())
  expect_error(scale_fill_gla_b(method = "kmeans"))
  # the default is still equal steps
  p7 <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) +
    scale_fill_gla_b("diverging", steps = c(5, 1))
  expect_equal(ggplot_build(p7)$plot$scales$get_scales("fill")$get_breaks(),
               c(-8, -6, -4, -2, 0))
})

test_that("na.value reaches every scale, and breaks = NULL leaves no guide", {
  d <- data.frame(x = 1:3, y = 1, v = c(1, NA, 3), g = c("Women", NA, "Men"))
  red <- "#ff0000"
  for (sc in list(scale_fill_gla_b(na.value = red), scale_fill_gla_b("diverging", na.value = red),
                  scale_fill_gla_c(na.value = red))) {
    p <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) + sc
    expect_equal(fills(p)[2], red)
  }
  for (type in c("auto", "categorical", "sex")) {
    p <- ggplot(d, aes(x, y, colour = g)) + geom_point() + scale_colour_gla(type, na.value = red)
    expect_equal(tolower(build(p)$data[[1]]$colour[2]), red)
  }
  for (sc in list(scale_fill_gla_b(breaks = NULL), scale_fill_gla_c(breaks = NULL))) {
    p <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) + sc + theme_gla()
    expect_null(get_guide_data(p, "fill"))
    expect_no_error(draw(p))
  }
})

test_that("the continuous diverging neutral sits at the midpoint on a transformed scale", {
  d <- data.frame(x = 1:4, y = 1, v = c(0.1, 1, 10, 100))
  p <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) +
    scale_fill_gla_c("diverging", transform = "log10", midpoint = 1)
  got <- fills(p)
  expect_equal(got[2], tolower(unname(gla_token("data-neutral-0"))))
  expect_equal(got[1], tolower(gla_pal("diverging")[2]))
})

test_that("a reversed stepped scale spreads its colours, and log steps say where they fail", {
  v <- c(-12, -7.5, -3, 0, 1, 4, 9)
  d <- data.frame(x = seq_along(v), y = 1, v = v)
  for (sc in list(scale_fill_gla_b("diverging", transform = "reverse"),
                  scale_fill_gla_b("diverging", transform = "reverse", steps = 2),
                  scale_fill_gla_b(transform = "reverse", steps = 3))) {
    p <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) + sc
    lim <- fill_scale(p)$get_limits()
    expect_true(lim[1] < lim[2])
    expect_gt(length(unique(fills(p))), 2)
  }
  # the falls stay red and the rises blue, the deepest at the far ends
  p <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) +
    scale_fill_gla_b("diverging", transform = "reverse", steps = 2)
  red <- tolower(ramp_steps("red", 2))
  blue <- tolower(ramp_steps("blue", 2))
  expect_equal(fills(p)[c(1, 3, 6, 7)], c(red[2], red[1], blue[1], blue[2]))
  # the ranges read from their low end
  key <- get_guide_data(p, "fill")
  expect_true("-10 to 0" %in% key$.label)
  # equal steps below zero on a log scale stop with a message; limits inside it draw
  logged <- data.frame(x = 1:5, y = 1, v = c(1, 5, 10, 100, 1000))
  bad <- ggplot(logged, aes(x, y, fill = v)) + geom_point(shape = 21) +
    scale_fill_gla_b(transform = "log10", steps = 3)
  expect_error(build(bad), "outside what the log-10 transformation takes")
  good <- ggplot(logged, aes(x, y, fill = v)) + geom_point(shape = 21) +
    scale_fill_gla_b(transform = "log10", steps = 3, limits = c(1, 1000))
  expect_equal(length(unique(fills(good))), 2)
  # a classed scale on a log transform stops its limits at the data
  classed <- ggplot(transform(logged, v = c(0.5, 2, 8, 30, 120)), aes(x, y, fill = v)) +
    geom_point(shape = 21) + scale_fill_gla_b(transform = "log10", method = "geometric", steps = 3)
  expect_equal(fill_scale(classed)$get_limits(), log10(c(0.5, 120)))
})

test_that("a value on a break falls in the same bin as the legend says, every time", {
  d <- data.frame(x = 1:7, y = 1, v = c(-0.3, -0.2, -0.1, 0, 0.1, 0.2, 0.3))
  p <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) + scale_fill_gla_b("diverging")
  expect_identical(fill_scale(p)$get_breaks(), c(-0.2, -0.1, 0, 0.1, 0.2))
  # bins close on the right: each on-break value is in the bin it ends
  key <- get_guide_data(p, "fill")
  expect_equal(key$.label[match(fills(p), tolower(key$fill))],
               c("-0.3 to -0.2", "-0.3 to -0.2", "-0.2 to -0.1", "-0.1 to 0", "0 to 0.1",
                 "0.1 to 0.2", "0.2 to 0.3"))
  s <- ggplot(transform(d, v = c(-0.33, -0.32, -0.3, -0.28, -0.26, -0.24, -0.23)),
              aes(x, y, fill = v)) + geom_point(shape = 21) + scale_fill_gla_b(steps = 7)
  expect_identical(fill_scale(s)$get_breaks(), c(-0.32, -0.3, -0.28, -0.26, -0.24, -0.22))
  expect_equal(length(unique(fills(s))), 6)
})

test_that("limits on one side of the midpoint are cut into the steps asked for", {
  v <- c(-12, -3, 0, 1, 3.9, 4, 9, 9.5, 10.5)
  d <- data.frame(x = seq_along(v), y = 1, v = v)
  above <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) +
    scale_fill_gla_b("diverging", limits = c(2, 10), steps = 3)
  expect_equal(fill_scale(above)$get_breaks(), c(4.666667, 7.333333), tolerance = 1e-6)
  key <- get_guide_data(above, "fill")
  expect_equal(nrow(key), 3)
  expect_equal(rev(tolower(key$fill)), tolower(ramp_steps("blue", 3)))
  narrow <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) +
    scale_fill_gla_b("diverging", limits = c(9, 11), steps = 3)
  expect_equal(nrow(get_guide_data(narrow, "fill")), 3)
  below <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) +
    scale_fill_gla_b("diverging", limits = c(-12, -3), steps = 3)
  expect_equal(fill_scale(below)$get_breaks(), c(-9, -6))
  expect_equal(nrow(get_guide_data(below, "fill")), 3)
})

test_that("a scale with nothing but missing values draws no legend and no error", {
  d <- data.frame(x = 1:2, y = 1, v = c(NA_real_, NA_real_))
  for (sc in list(scale_fill_gla_b(), scale_fill_gla_b(steps = 2), scale_fill_gla_b("diverging"),
                  scale_fill_gla_b("diverging", steps = 2), scale_fill_gla_b(method = "jenks"))) {
    p <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) + sc + theme_gla()
    expect_no_error(draw(p))
    expect_null(get_guide_data(p, "fill"))
  }
})
