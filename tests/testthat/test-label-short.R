test_that("short labels on evenly spaced breaks read as the breaks they are", {
  s <- label_gla_number(short = TRUE)
  expect_equal(s(c(1000, 1250, 1500, 1750, 2000)), c("1k", "1.25k", "1.5k", "1.75k", "2k"))
  expect_equal(s(c(1e6, 1.25e6, 1.5e6, 1.75e6, 2e6)), c("1m", "1.25m", "1.5m", "1.75m", "2m"))
  expect_equal(s(c(0, 0.02, 0.04, 0.06)), c("0", "0.02", "0.04", "0.06"))
  expect_equal(s(c(0, 0.25, 0.5, 0.75, 1)), c("0", "0.25", "0.5", "0.75", "1"))
  expect_equal(s(c(10000, 10050, 10100)), c("10k", "10.05k", "10.1k"))
  # across a unit, with a break ggplot2 left out, and below zero
  expect_equal(s(c(900, 950, 1000, 1050, NA)), c("900", "950", "1k", "1.05k", NA))
  expect_equal(s(c(-2500, -1250, 0, 1250)), c("-2.5k", "-1.25k", "0", "1.25k"))
  expect_equal(label_gla_number(scale = 1000, short = TRUE)(c(1, 1.25, 1.5)),
               c("1k", "1.25k", "1.5k"))
})

test_that("short labels on values that are not breaks keep to one decimal", {
  s <- label_gla_number(short = TRUE)
  expect_equal(s(c(500, 45000, 3.5e6, 1.2e9)), c("500", "45k", "3.5m", "1.2bn"))
  expect_equal(s(1234567), "1.2m")
  expect_equal(s(c(45231, 45892, 1234567)), c("45.2k", "45.9k", "1.2m"))
  expect_equal(s(numeric()), character())
  expect_equal(s(c(NA, 1500)), c(NA, "1.5k"))
  # a bar among uneven neighbours, and the same bar among even ones
  expect_equal(s(c(1250, 2500, 3800)), c("1.2k", "2.5k", "3.8k"))
  expect_equal(s(c(1250, 2500, 3750)), c("1.25k", "2.5k", "3.75k"))
  # an accuracy the caller set is kept as it is
  expect_equal(label_gla_number(accuracy = 1, short = TRUE)(c(1000, 1300, 1600)),
               c("1k", "1k", "2k"))
})

test_that("short labels on values that round alike print alike, as they always have", {
  s <- label_gla_number(short = TRUE)
  p <- label_gla_pounds(short = TRUE)
  expect_equal(s(c(1234, 1236)), c("1.2k", "1.2k"))
  expect_equal(s(c(45231, 45249, 45892)), c("45.2k", "45.2k", "45.9k"))
  expect_equal(s(c(1234567, 1234568, 5e6)), c("1.2m", "1.2m", "5m"))
  expect_equal(s(c(999950, 999999, 999949)), c("1m", "1m", "999.9k"))
  expect_equal(s(c(12.34, 12.36, 7)), c("12.3", "12.4", "7"))
  expect_equal(p(c(1234, 1236)), c("£1.2k", "£1.2k"))
  expect_equal(p(c(12.34, 12.31, 500.5)), c("£12.3", "£12.3", "£500.5"))
  # thirty data values with pairs that round alike, against scales' own
  # label at one decimal, which the last release's label was
  set.seed(3)
  x <- round(c(stats::runif(26, 5000, 20000), 12340, 12360, 1234567, 1234568))
  theirs <- scales::label_number(accuracy = 0.1, scale_cut = gla_short_scale(), big.mark = ",",
                                 drop0trailing = TRUE)
  expect_equal(length(x), 30)
  expect_gt(anyDuplicated(theirs(x)), 0)
  expect_equal(s(x), theirs(x))
  expect_equal(p(x), paste0("£", theirs(x)))
  expect_equal(short_accuracy(x), 0.1)
})

test_that("a short label does not print a value that is not zero as zero", {
  s <- label_gla_number(short = TRUE)
  # fewer than three values, which the evenly spaced rule does not read
  expect_equal(s(c(0.02, 0.04)), c("0.02", "0.04"))
  expect_equal(s(c(-0.04, 0.04)), c("-0.04", "0.04"))
  expect_equal(s(0.04), "0.04")
  expect_equal(s(0.05), "0.05")
  expect_equal(s(0.004), "0.004")
  # the breaks of a log axis
  expect_equal(s(c(0.001, 0.01, 0.1, 1)), c("0.001", "0.01", "0.1", "1"))
  expect_equal(s(scales::breaks_log(6)(c(0.002, 40))), c("0.001", "0.01", "0.1", "1", "10", "100"))
  # the other values of the call are rounded to the same place
  expect_equal(s(c(0.004, 12.5)), c("0.004", "12.5"))
  expect_equal(s(c(0.04, 12.37, 1500)), c("0.04", "12.37", "1.5k"))
  # a value that already shows is left at one decimal, zero beside it or not
  expect_equal(s(c(0, 0.06)), c("0", "0.1"))
  expect_equal(s(c(0.06, 0.07)), c("0.1", "0.1"))
  # three decimals are the most: a value too small for them is zero, and
  # the call takes no more decimals than show the others
  expect_equal(s(c(0.00001, 0.0001, 0.001)), c("0", "0", "0.001"))
  expect_equal(s(c(0.0001, 0.02)), c("0", "0.02"))
  expect_equal(s(c(0.0004, 12.34)), c("0", "12.3"))
  expect_equal(s(c(0.1 + 0.2 - 0.3, 2.5, 7)), c("0", "2.5", "7"))
})

test_that("short_accuracy() gives one accuracy for a call, whatever is in it", {
  expect_equal(short_accuracy(numeric()), 0.1)
  expect_equal(short_accuracy(c(NA, Inf, -Inf)), 0.1)
  expect_equal(short_accuracy(0), 0.1)
  expect_equal(short_accuracy(c(5, 5, 5)), 0.1)
  expect_equal(short_accuracy(c(0, 0.25, 0.5)), 0.01)
  expect_equal(short_accuracy(c(1234, 1236)), 0.1)
  expect_equal(short_accuracy(c(0.02, 1234)), 0.01)
  expect_equal(short_accuracy(c(0.002, 0.02)), 0.001)
  expect_equal(short_accuracy(c(1e-13, 3, 7.5)), 0.1)
})

test_that("a short label rounds a value halfway between two labels as scales does", {
  # the labels of the last release, which were scales' own
  expect_equal(label_gla_pounds(accuracy = 1, short = TRUE)(c(2.5e9, 12.5e9, 1.05e10)),
               c("£3bn", "£13bn", "£11bn"))
  s <- label_gla_number(short = TRUE)
  halves <- c(6150000, 1550000, 24150, 13950, 45150, 1350, 1250, 0.25, 0.35)
  expect_equal(vapply(halves, s, ""),
               c("6.1m", "1.5m", "24.2k", "14k", "45.2k", "1.4k", "1.2k", "0.2", "0.3"))
  # every exact half and a spread of other values, in each unit, against
  # scales; a value scales would write as a thousand of the unit below is
  # written in the next unit and left out here
  set.seed(11)
  for (accuracy in c(1, 0.1, 0.01)) {
    ours <- label_gla_number(accuracy = accuracy, short = TRUE)
    theirs <- scales::label_number(accuracy = accuracy, scale_cut = gla_short_scale(),
                                   big.mark = ",")
    for (unit in c(1, 1e3, 1e6, 1e9)) {
      halves <- (sample(0:(1000 / accuracy - 1), 400) + 0.5) * accuracy * unit
      others <- signif(10^stats::runif(400, 0, 3) * unit, sample(2:7, 400, TRUE))
      x <- c(halves, -halves[1:50], others)
      expected <- theirs(x)
      same_unit <- !grepl("^-?1,000", expected)
      expect_gt(sum(same_unit), 800)
      expect_equal(ours(x)[same_unit], expected[same_unit], info = paste(accuracy, unit))
    }
  }
})

test_that("short pounds keep the same decimals where a call has more than one", {
  p <- label_gla_pounds(short = TRUE)
  # evenly spaced values with pence
  expect_equal(p(c(0, 0.25, 0.5, 0.75)), c("£0.00", "£0.25", "£0.50", "£0.75"))
  expect_equal(p(c(0, 0.02, 0.04, 0.06)), c("£0.00", "£0.02", "£0.04", "£0.06"))
  expect_equal(p(c(10, 10.25, 10.5, 10.75, 11)),
               c("£10.00", "£10.25", "£10.50", "£10.75", "£11.00"))
  # a value that would have printed as zero
  expect_equal(p(c(0.04, 12.5)), c("£0.04", "£12.50"))
  expect_equal(p(c(-0.04, 0.5)), c("-£0.04", "£0.50"))
  expect_equal(p(0.04), "£0.04")
  # a short unit keeps its own decimals, and whole pounds beside it stay whole
  expect_equal(p(c(0, 1250, 2500, 3750)), c("£0", "£1.25k", "£2.5k", "£3.75k"))
  expect_equal(p(c(999.5, 999.75, 1000, 1000.25)),
               c("£999.50", "£999.75", "£1k", "£1.00025k"))
  expect_equal(p(c(999.5, 1000, 1000.5, 1001)), c("£999.5", "£1k", "£1.0005k", "£1.001k"))
  expect_equal(p(c(0.004, 12.5)), c("£0.004", "£12.500"))
  # at one decimal or none the amounts read as they always have
  expect_equal(p(c(0, 0.5, 1)), c("£0", "£0.5", "£1"))
  expect_equal(p(c(10, 12.5, 15, 17.5)), c("£10", "£12.5", "£15", "£17.5"))
  expect_equal(p(0.5), "£0.5")
  expect_equal(p(12.34), "£12.3")
  expect_equal(p(c(500.5, 1500, 1.2e9)), c("£500.5", "£1.5k", "£1.2bn"))
  expect_equal(p(c(0, 5, 10)), c("£0", "£5", "£10"))
  expect_equal(p(c(999.996, NA)), c("£1k", NA))
  # another currency the same way, and pence given as the data
  expect_equal(label_gla_pounds(short = TRUE, prefix = "$")(c(0, 0.25, 0.5)),
               c("$0.00", "$0.25", "$0.50"))
  expect_equal(label_gla_pounds(scale = 1 / 100, short = TRUE)(c(0, 25, 50)),
               c("£0.00", "£0.25", "£0.50"))
  # an accuracy the caller set is kept, and a number is not money
  expect_equal(label_gla_pounds(accuracy = 0.01, short = TRUE, drop0trailing = TRUE)(c(0.5, 0.25)),
               c("£0.5", "£0.25"))
  expect_equal(label_gla_number(short = TRUE)(c(0, 0.25, 0.5)), c("0", "0.25", "0.5"))
})

test_that("no short label repeats on the breaks of an axis", {
  set.seed(7)
  s <- label_gla_number(short = TRUE)
  repeats <- 0
  for (i in 1:500) {
    size <- 10^stats::runif(1, -3, 10)
    limits <- sort(stats::runif(2, -0.2, 1) * size)
    breaks <- scales::breaks_extended(4)(limits)
    repeats <- repeats + (anyDuplicated(s(breaks)) > 0)
  }
  expect_equal(repeats, 0)
})

test_that("a short label on a scale draws the breaks apart", {
  d <- data.frame(x = 1:4, y = c(0, 0.02, 0.04, 0.06))
  p <- ggplot(d, aes(x, y)) + geom_point() +
    scale_y_continuous(breaks = d$y, labels = label_gla_pounds(short = TRUE))
  labels <- build(p)$layout$panel_params[[1]]$y$get_labels()
  expect_equal(labels, c("£0.00", "£0.02", "£0.04", "£0.06"))
})

test_that("a value that rounds up to the next unit is written in it", {
  s <- label_gla_number(short = TRUE)
  expect_equal(s(c(999950, 999999, 999949)), c("1m", "1m", "999.9k"))
  expect_equal(s(c(999.96, 999.94, -999.96)), c("1k", "999.9", "-1k"))
  expect_equal(label_gla_pounds(accuracy = 1, short = TRUE)(c(999500000, 999400000)),
               c("£1bn", "£999m"))
  # there is no unit past bn, and a value on a unit already is left alone
  expect_equal(s(c(1e12, 1e6, 1e3, 0, NA)), c("1,000bn", "1m", "1k", "0", NA))
  expect_equal(label_gla_number(scale = 1000, short = TRUE)(999.96), "1m")
})
