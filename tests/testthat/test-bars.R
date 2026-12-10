bar_span <- function(p, lower = "xmin", upper = "xmax") {
  d <- build(p)$data[[1]]
  unique(round(d[[upper]] - d[[lower]], 6))
}

test_that("a bar's default width is a share of the step between the bars", {
  # a month is 28 days at its shortest, so a bar is 0.6 of 28 days wide
  months <- a_series[a_series$month >= as.Date("2023-01-01"), ]
  expect_equal(bar_span(ggplot(months, aes(month, value)) + geom_gla_col()), 0.6 * 28)
  five <- data.frame(x = seq(2000, 2020, 5), y = 1:5)
  expect_equal(bar_span(ggplot(five, aes(x, y)) + geom_gla_col()), 3)
  expect_equal(bar_span(ggplot(five, aes(y, x)) + geom_gla_col(orientation = "y"),
                        "ymin", "ymax"), 3)
  # a width given is in the units of the axis, as in geom_col()
  expect_equal(bar_span(ggplot(five, aes(x, y)) + geom_gla_col(width = 1)), 1)
  # a count takes the house share and not stat_count()'s 0.9
  expect_equal(bar_span(ggplot(mtcars, aes(factor(cyl))) + geom_gla_bar()), 0.6)
  expect_equal(bar_span(ggplot(mtcars, aes(y = factor(cyl))) + geom_gla_bar(), "ymin", "ymax"),
               0.6)
  expect_equal(bar_span(ggplot(mtcars, aes(factor(cyl))) + geom_gla_bar(width = 0.3)), 0.3)
  expect_equal(bar_span(ggplot(five, aes(x)) + geom_gla_bar()), 3)
  # a histogram's bars are its bins
  bins <- build(ggplot(mtcars, aes(mpg)) + geom_gla_bar(stat = "bin", bins = 5))$data[[1]]
  expect_equal(bins$xmax[-5], bins$xmin[-1])
  # built without a warning, with one bar to a row
  expect_no_warning(cols <- build(ggplot(five, aes(x, y)) + geom_gla_col())$data[[1]])
  expect_equal(cols$xmin, five$x - 1.5)
  expect_equal(cols$xmax, five$x + 1.5)
  expect_no_warning(counts <- build(ggplot(mtcars, aes(factor(cyl))) + geom_gla_bar())$data[[1]])
  expect_equal(counts$xmax - counts$xmin, rep(0.6, 3))
  expect_equal(counts$count, as.numeric(table(mtcars$cyl)))
})

test_that("a bar on a category axis keeps to its slot beside levels with no bar", {
  d <- data.frame(x = c("Barnet", "Camden", "Ealing"), y = c(3, 5, 2))
  boroughs <- c("Barnet", "Bexley", "Brent", "Camden", "Croydon", "Ealing")
  # the bars sit at 1, 4 and 6: the slot is one category, not the step of
  # two between the nearest bars
  gaps <- build(ggplot(d, aes(x, y)) + geom_gla_col() +
                  scale_x_discrete(limits = boroughs))$data[[1]]
  expect_equal(as.numeric(gaps$x), c(1, 4, 6))
  expect_equal(gaps$xmin, c(1, 4, 6) - 0.3)
  expect_equal(gaps$xmax, c(1, 4, 6) + 0.3)
  # no bar reaches into the slot of an empty neighbour
  expect_true(all(gaps$xmax - gaps$xmin < 1))
  kept <- data.frame(x = factor(c("a", "c"), levels = c("a", "b", "c")), y = 1:2)
  expect_equal(bar_span(ggplot(kept, aes(x, y)) + geom_gla_col() +
                          scale_x_discrete(drop = FALSE)), 0.6)
  expect_equal(bar_span(ggplot(d, aes(y, x)) + geom_gla_col() +
                          scale_y_discrete(limits = boroughs), "ymin", "ymax"), 0.6)
  expect_equal(bar_span(ggplot(d, aes(x)) + geom_gla_bar() +
                          scale_x_discrete(limits = boroughs)), 0.6)
  # a dodged group is the same width with a gap in the levels as without
  two <- rbind(transform(d, g = "a"), transform(d, g = "b"))
  group <- function(p) {
    b <- build(p)$data[[1]]
    first <- b[round(b$x) == 1, ]
    max(first$xmax) - min(first$xmin)
  }
  dodged <- ggplot(two, aes(x, y, fill = g)) + geom_gla_col(position = "dodge")
  expect_equal(group(dodged + scale_x_discrete(limits = boroughs)), group(dodged))
  expect_lt(group(dodged + scale_x_discrete(limits = boroughs)), 0.8)
})

test_that("a bar on numbers, dates and times is sized by the smallest step", {
  uneven <- data.frame(x = c(2000, 2001, 2002, 2010, 2020), y = 1:5)
  expect_equal(bar_span(ggplot(uneven, aes(x, y)) + geom_gla_col()), 0.6)
  hours <- data.frame(x = seq(as.POSIXct("2024-01-01 00:00", tz = "UTC"), by = "hour",
                              length.out = 6), y = 1:6)
  expect_equal(bar_span(ggplot(hours, aes(x, y)) + geom_gla_col()), 0.6 * 3600)
  # whole numbers held as integers step as the numbers they are
  years <- data.frame(x = c(2000L, 2005L, 2010L), y = 1:3)
  expect_equal(bar_span(ggplot(years, aes(x, y)) + geom_gla_col()), 3)
  # every panel takes the smallest step of any panel
  panels <- data.frame(p = rep(c("A", "B"), each = 3), x = c(1, 2, 3, 10, 20, 30), y = 1:6)
  expect_equal(bar_span(ggplot(panels, aes(x, y)) + geom_gla_col() +
                          facet_wrap(~p, scales = "free_x")), 0.6)
})

test_that("a dodged group fills the share of the slot its position asks for", {
  d <- gla_yearly[gla_yearly$year >= 2022, ]
  group <- function(position) {
    b <- build(ggplot(d, aes(factor(year), average, fill = series)) +
                 geom_gla_col(position = position))$data[[1]]
    first <- b[round(b$x) == 1, ]
    max(first$xmax) - min(first$xmin)
  }
  # the outer bars give up their padding, so the bars span a little less
  # than the slot's share
  house <- group("dodge")
  expect_equal(group(position_gla_dodge()), house)
  expect_gt(house, 0.7)
  expect_lt(house, 0.8)
  expect_equal(group(position_gla_dodge(width = 0.4)), house / 2)
  expect_equal(group(position_gla_dodge(width = 0.4, padding = 0)), 0.4)
  # a width given to the layer is the group's, whatever the position's is
  widths <- function(...) {
    b <- build(ggplot(d, aes(factor(year), average, fill = series)) + ...)$data[[1]]
    first <- b[round(b$x) == 1, ]
    max(first$xmax) - min(first$xmin)
  }
  expect_equal(widths(geom_gla_col(position = position_gla_dodge(width = 0.4, padding = 0),
                                   width = 0.5)), 0.5)
  expect_equal(widths(geom_gla_col(position = "dodge", width = 0.5)), 0.5 * house / 0.8)
  # another geom's bars keep that geom's width
  expect_equal(widths(ggplot2::geom_col(position = position_gla_dodge(width = 0.4,
                                                                      padding = 0))), 0.9)
  # on a date axis the group is the same share of the shortest month
  months <- gla_monthly[gla_monthly$month >= as.Date("2024-01-01"), ]
  b <- build(ggplot(months, aes(month, value, fill = series)) +
               geom_gla_col(position = "dodge"))$data[[1]]
  first <- b[b$xmax < as.numeric(as.Date("2024-01-20")), ]
  step <- as.numeric(min(diff(sort(unique(months$month)))))
  expect_equal(max(first$xmax) - min(first$xmin), house * step)
})
