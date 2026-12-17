bin_fills <- function(p) tolower(build(p)$data[[1]]$fill)
bin_keys <- function(p) {
  key <- get_guide_data(p, "fill")
  key$fill <- tolower(key$fill)
  key
}

test_that("a break beyond the limits takes no step of the ramp, on either side", {
  d <- data.frame(x = 1:5, y = 1, v = c(-5, -3, 2, 4.5, 20))
  for (type in c("sequential", "diverging")) {
    for (breaks in list(c(-6, 0), c(0, 6), c(-6, 0, 6))) {
      for (right in c(TRUE, FALSE)) {
        p <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) +
          scale_fill_gla_b(type, limits = c(-4, 4), breaks = breaks, right = right)
        key <- bin_keys(p)
        info <- paste(type, paste(breaks, collapse = " "), right)
        expect_equal(key$.label, c("Above 0", "Below 0"), info = info)
        # every mark is a colour the legend has a key for
        expect_equal(bin_fills(p), key$fill[c(2, 2, 1, 1, 1)], info = info)
      }
    }
  }
  # the two bins left take the ends of the ramp, as two bins asked for do
  out <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) +
    scale_fill_gla_b(limits = c(-4, 4), breaks = c(-6, 0, 6))
  two <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) +
    scale_fill_gla_b(limits = c(-4, 4), breaks = 0)
  expect_equal(bin_fills(out), bin_fills(two))
})

tiles <- function(v, ...) {
  d <- data.frame(x = seq_along(v), y = 1, v = v)
  ggplot(d, aes(x, y, fill = v)) + geom_tile() + scale_fill_gla_b(...)
}

test_that("limits with no width are one bin with one key, whatever the breaks", {
  d <- data.frame(x = 1:3, y = 1, v = 5)
  for (type in c("sequential", "diverging")) {
    for (sc in list(scale_fill_gla_b(type, breaks = c(4, 6)), scale_fill_gla_b(type, breaks = NULL),
                    scale_fill_gla_b(type, limits = c(3, 3)))) {
      p <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) + sc
      fills <- bin_fills(p)
      expect_equal(length(unique(fills)), 1)
      expect_false(fills[1] == tolower(sc$na.value), info = type)
      expect_no_error(draw(p))
    }
  }
  # the legend has the one key, labelled with the value, in the colour drawn
  for (type in c("sequential", "diverging")) {
    p <- tiles(rep(5, 4), type, breaks = c(2, 4, 6))
    key <- bin_keys(p)
    expect_equal(key$.label, "5", info = type)
    expect_equal(key$fill, unique(bin_fills(p)), info = type)
  }
  expect_equal(bin_keys(tiles(rep(5.25, 3), breaks = 1))$.label, "5.25")
  expect_equal(bin_keys(tiles(rep(0.3, 3), breaks = 1, labels = label_gla_percent()))$.label, "30%")
  expect_equal(bin_keys(tiles(rep(5, 3), breaks = c(4, 6), labels = c("four", "six")))$.label, "5")
  expect_equal(bin_keys(tiles(rep(5, 3), breaks = c(4, 6), labels = NULL))$.label, "")
  # a missing value is still missing
  p <- tiles(c(5, NA, 5), breaks = c(4, 6))
  expect_equal(bin_fills(p)[2], tolower(unname(gla_token("data-empty"))))
  expect_equal(bin_fills(p)[1], bin_keys(p)$fill)
})

test_that("a diverging scale with no width is coloured by its side of the midpoint", {
  neutral <- tolower(unname(gla_token("data-neutral-0")))
  above <- bin_fills(tiles(rep(5, 2), "diverging", breaks = c(-1, 1)))
  below <- bin_fills(tiles(rep(-5, 2), "diverging", breaks = c(-1, 1)))
  on <- tiles(rep(0, 2), "diverging", breaks = c(-1, 1))
  expect_equal(unique(above), tolower(gla_pal("diverging", c(0, 1))))
  expect_equal(unique(below), tolower(gla_pal("diverging", c(1, 0))))
  expect_equal(unique(bin_fills(on)), neutral)
  expect_equal(bin_keys(on)$fill, neutral)
  expect_equal(bin_keys(on)$.label, "0")
  expect_equal(unique(bin_fills(tiles(rep(3, 2), "diverging", midpoint = 3, breaks = 1))), neutral)
  # limits set to one value squish every value onto it, and the key says so
  p <- tiles(c(-12, -3, 4), "diverging", limits = c(5, 5), steps = c(5, 1))
  expect_equal(unique(bin_fills(p)), unique(above))
  expect_equal(bin_keys(p)$.label, "Below 5")
  expect_equal(bin_keys(p)$fill, unique(above))
  expect_equal(bin_keys(tiles(c(6, 9), limits = c(5, 5)))$.label, "Above 5")
  expect_equal(bin_keys(tiles(c(3, 5, 8), limits = c(5, 5)))$.label, "Below 5 to above 5")
})

test_that("limits a floating-point hair wide are limits with no width", {
  v <- c(0.3, 0.1 + 0.2, 0.3)
  expect_false(v[1] == v[2])
  expect_equal(bin_edges(range(v), c(-6, 0)), 0.3)
  expect_equal(bin_edges(c(5, 5), c(4, 6)), 5)
  expect_equal(bin_edges(c(0, 0), 0), 0)
  expect_equal(bin_edges(c(0, 1e-300), numeric()), c(0, 1e-300))
  for (type in c("sequential", "diverging")) {
    for (sc in list(scale_fill_gla_b(type, breaks = c(-6, 0)),
                    scale_fill_gla_b(type, breaks = 0.3))) {
      d <- data.frame(x = 1:3, y = 1, v = v)
      p <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) + sc
      key <- bin_keys(p)
      expect_equal(key$.label, "0.3", info = type)
      expect_equal(bin_fills(p), rep(key$fill, 3), info = type)
    }
  }
  # a classed scale does not split values a hair apart into two classes
  expect_equal(as.numeric(gla_class_breaks(v, "quantile", n = 2)), numeric())
  p <- tiles(v, method = "quantile")
  expect_equal(bin_keys(p)$.label, "0.3")
  expect_equal(bin_fills(p), rep(bin_keys(p)$fill, 3))
})

test_that("the bin of a value is found without cut() where the limits have no width", {
  sc <- scale_fill_gla_b()
  # rescaled, limits with no width give one cut or none
  expect_equal(bin_index(sc, c(5, NA, 5), c(5, 5), 0.5), c(1L, NA, 1L))
  expect_equal(bin_index(sc, c(3, 5, 8), c(5, 5), 0.5), c(1L, 1L, 1L))
  expect_equal(bin_index(sc, c(NA_real_, NA_real_), c(5, 5), 0.5), c(NA_integer_, NA_integer_))
  expect_equal(bin_index(sc, numeric(), c(5, 5), numeric()), integer())
  keep <- scale_fill_gla_b(oob = scales::oob_keep)
  expect_equal(bin_index(keep, c(3, 5, 8), c(5, 5), 0.5), c(NA, 1L, NA))
  censor <- scale_fill_gla_b(oob = scales::oob_censor)
  expect_equal(bin_index(censor, c(3, 5, 8), c(5, 5), 0.5), c(NA, 1L, NA))
  # with width, the bins are counted from the low end
  expect_equal(bin_index(sc, c(-9, 0, 0.5, 1, 9, NA), c(0, 1), c(0, 0.5, 1)),
               c(1L, 1L, 1L, 2L, 2L, NA))
})

test_that("a legend of one bin says when its values run beyond the limits", {
  label <- function(v, ...) bin_keys(tiles(v, limits = c(-4, 4), breaks = c(-50, 50), ...))$.label
  expect_equal(label(c(-1, 1)), "-4 to 4")
  expect_equal(label(c(-12, 4)), "Below 4")
  expect_equal(label(c(-1, 14)), "Above -4")
  expect_equal(label(c(-12, 14)), "Below -4 to above 4")
  # read from the low end on a reversed scale too, and with the guide's own join
  expect_equal(label(c(-12, 1), transform = "reverse"), "Below 4")
  expect_equal(label(c(-1, 14), transform = "reverse"), "Above -4")
  expect_equal(label(c(-12, 14), transform = "reverse"), "Below -4 to above 4")
  expect_equal(label(c(-12, 14), guide = guide_gla_bins(sep = " - ")), "Below -4 - above 4")
  expect_equal(label(c(-12, 14), labels = label_gla_percent(scale = 1)), "Below -4% to above 4%")
  # the scale of one bin asked for by `steps`
  expect_equal(bin_keys(tiles(c(-12, 14), limits = c(-4, 4), steps = 1))$.label,
               "Below -4 to above 4")
  # every tile of a diverging scale with its breaks beyond the limits is the
  # neutral, and the key holds them all
  p <- tiles(c(-3.1, -1.2, 0, 0.9), "diverging", limits = c(-1, 1), breaks = c(-5, 5))
  expect_equal(bin_keys(p)$.label, "Below 1")
  expect_equal(unique(bin_fills(p)), bin_keys(p)$fill)
  # a scale that censors draws them as missing and keeps the range
  expect_equal(label(c(-12, 14), oob = scales::oob_censor), "-4 to 4")
})

test_that("the legend says Below and Above only where the scale squishes values in", {
  v <- c(-3, 0, 1.5)
  empty <- tolower(unname(gla_token("data-empty")))
  for (type in c("sequential", "diverging")) {
    squish <- tiles(v, type, limits = c(-2, 2))
    expect_equal(bin_keys(squish)$.label, c("1 to 2", "0 to 1", "-1 to 0", "Below -1"), info = type)
    expect_equal(bin_fills(squish)[1], bin_keys(squish)$fill[4], info = type)
    for (oob in list(scales::oob_keep, scales::oob_censor, scales::oob_squish_infinite)) {
      p <- tiles(v, type, limits = c(-2, 2), oob = oob)
      expect_equal(bin_keys(p)$.label, c("1 to 2", "0 to 1", "-1 to 0", "-2 to -1"), info = type)
      expect_equal(bin_fills(p)[1], empty, info = type)
    }
  }
})

test_that("the accuracy of one edge on its own is found without a step", {
  expect_equal(bin_accuracy(5, 1), 1)
  expect_equal(bin_accuracy(5.25, 1), 0.01)
  expect_equal(bin_accuracy(0.3, 1), 0.1)
  expect_equal(bin_accuracy(pi, 1), 0.1)
  expect_equal(bin_accuracy(0, 1), 1)
  expect_equal(bin_accuracy(numeric(), 1), 1)
  expect_equal(bin_accuracy(c(5, 5), 0.1), 0.1)
})

test_that("values that are all the same are one class under every method", {
  methods <- c("jenks", "quantile", "boxplot", "sd", "headtails", "geometric")
  for (method in methods) {
    for (x in list(rep(5, 6), 5, rep(5.5, 3), c(0.3, 0.1 + 0.2, 0.3), c(5, NA, 5))) {
      b <- gla_class_breaks(x, method)
      info <- paste(method, length(x))
      expect_equal(as.numeric(b), numeric(), info = info)
      expect_equal(attr(b, "limits"), rep(min(x, na.rm = TRUE), 2), info = info)
      expect_equal(attr(b, "counts"), sum(!is.na(x)), info = info)
    }
    # limits with no width squish every value into the one class
    b <- gla_class_breaks(c(1, 2, 3), method, limits = c(2, 2))
    expect_equal(attr(b, "counts"), 3L, info = method)
    expect_equal(attr(b, "limits"), c(2, 2), info = method)
    # with a midpoint the one class runs from it, or sits on it
    b <- gla_class_breaks(rep(5, 4), method, midpoint = 0)
    expect_equal(attr(b, "limits"), c(0, 5), info = method)
    expect_equal(attr(b, "counts"), 4L, info = method)
    expect_equal(attr(gla_class_breaks(rep(0, 3), method, midpoint = 0), "limits"), c(0, 0),
                 info = method)
    # and the scale draws the one key
    p <- tiles(rep(5, 6), method = method)
    expect_equal(bin_keys(p)$.label, "5", info = method)
    expect_equal(unique(bin_fills(p)), bin_keys(p)$fill, info = method)
    expect_equal(bin_keys(tiles(rep(5, 6), "diverging", method = method))$.label, "0 to 5",
                 info = method)
    expect_equal(bin_keys(tiles(c(1, 2, 3), method = method, limits = c(2, 2)))$.label,
                 "Below 2 to above 2", info = method)
  }
  # nothing but missing values is no class at all
  b <- gla_class_breaks(c(NA_real_, NA_real_), "jenks")
  expect_equal(as.numeric(b), numeric())
  expect_equal(attr(b, "counts"), integer())
})

test_that("steps far below one still read apart in the legend", {
  expect_lt(bin_accuracy(c(0, 2.5e-10, 5e-10), 1), 2.5e-10)
  # an accuracy every edge sits on is still kept
  expect_equal(bin_accuracy(c(0, 0.2, 0.4), 1), 0.1)
  expect_equal(bin_accuracy(c(0, 20, 40), 1), 1)
  d <- data.frame(x = 1:2, y = 1, v = c(1e-10, 9e-10))
  p <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) + scale_fill_gla_b(steps = 4)
  labels <- bin_keys(p)$.label
  expect_equal(anyDuplicated(labels), 0L)
  expect_false(any(labels == "0 to 0"))
  q <- ggplot(d, aes(x, y, fill = v)) + geom_point(shape = 21) +
    scale_fill_gla_b(steps = 4, labels = label_gla_percent(scale = 1))
  expect_equal(anyDuplicated(bin_keys(q)$.label), 0L)
})
