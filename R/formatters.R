#' Number, percentage, pound and date labels in the house shapes
#'
#' Label functions for a scale's `labels` argument, in the shapes the web
#' charts' axes and tooltips use: a comma every three digits, a point for
#' the decimal, `£` with nothing between it and the number, and a date
#' written out as `5 March 2024`. Each is a thin wrapper over the scales
#' package with those defaults set, and takes that function's other
#' arguments through `...`.
#'
#' `label_gla_number()` leaves the decimals to scales when `accuracy` is
#' `NULL`, which picks the fewest that keep the breaks apart. With
#' `short = TRUE` a thousand and up is cut to `k`, `m` and `bn`, the way a
#' UK reader abbreviates, to one decimal where it says something: `45k`,
#' `350m`, `1.2bn`. The values of one call are rounded to the same place,
#' and to more than one decimal in two cases only:
#'
#' - Three or more evenly spaced values, as the breaks of an axis are, take
#'   the decimals they have. Breaks 250 apart read `1k`, `1.25k`, `1.5k`
#'   and not `1k`, `1.2k`, `1.5k`.
#' - A value that is not zero does not print as `0`. The values of the call
#'   take the fewest decimals at which the smallest of them shows, three at
#'   the most: `0.02` beside `0.04` reads as written, not `0` twice, and a
#'   log axis `0.001`, `0.01`, `0.1`, `1`. A value too small to show in
#'   three decimals prints as `0`.
#'
#' Every other value keeps to one decimal, so two that round alike print
#' alike (1,234 beside 1,236 is `1.2k` twice) and a bar of 1,250 reads
#' `1.2k` unless its neighbours are evenly spaced with it. Set `accuracy`
#' to fix the decimals whatever the values. A value that rounds up to the
#' next unit is written in it, 999,950 as `1m`.
#'
#' `label_gla_percent()` expects fractions, as the web charts do, so `0.05`
#' is `5%`; pass `scale = 1` for data already in percentage points. The web
#' axes round to whole percentages and their tooltips to one decimal, which
#' is `accuracy = 1` and `accuracy = 0.1`.
#'
#' `label_gla_pounds()` is `label_gla_number()` with `£` in front, so
#' `label_gla_pounds(short = TRUE)` writes `£1.2bn`; `prefix` puts another
#' currency there. Where one of the two cases above gives a short label
#' more than one decimal, amounts under a thousand all show them, so pence
#' read `£0.00`, `£0.25`, `£0.50` and not `£0.5`.
#'
#' `label_gla_date()` writes the day, month and year in full, as the web
#' tooltips do. An axis usually wants less: `"%Y"` or `"%b %Y"`.
#'
#' @param accuracy The number to round to: `1` for whole numbers, `0.1` for
#'   one decimal. `NULL` lets scales choose from the breaks.
#' @param scale What to multiply the value by before formatting.
#' @param prefix,suffix Text either side of the number.
#' @param short Cut a thousand and up to `k`, `m` and `bn`.
#' @param format A [strftime()] format for the date.
#' @param ... Passed to [scales::label_number()] or
#'   [scales::label_percent()].
#' @return A function that takes a vector and returns character labels.
#' @examples
#' label_gla_number()(c(1234, 1234567))
#' label_gla_number(short = TRUE)(c(45000, 3.5e6, 1.2e9))
#' label_gla_percent()(c(0.05, 0.123))
#' label_gla_percent(accuracy = 0.1, scale = 1)(12.34)
#' label_gla_pounds()(c(50, 1234))
#' label_gla_pounds(short = TRUE)(c(45000, 1.2e9))
#' label_gla_date()(as.Date("2024-03-05"))
#'
#' library(ggplot2)
#' ggplot(gla_yearly, aes(year, average, colour = series)) +
#'   geom_gla_line() +
#'   scale_y_continuous(breaks = gla_breaks(), labels = label_gla_pounds(short = TRUE)) +
#'   theme_gla()
#' @name label_gla
NULL

# the house marks, a comma for thousands and a point for the decimal, with
# whatever the caller passes on to scales over them
house_marks <- function(args, ...) {
  dots <- list(...)
  args[c("big.mark", "decimal.mark", "trim")] <- list(",", ".", TRUE)
  args[names(dots)] <- dots
  args
}

# a thousand and up as k, m and bn, as a UK reader abbreviates
gla_short_scale <- function() c(0, k = 1e3, m = 1e6, bn = 1e9)

# the unit a short label writes each value in, and the values in those
# units: 1,250 as 1.25 (k)
short_unit <- function(x) {
  cuts <- gla_short_scale()
  unname(c(1, cuts[-1])[findInterval(abs(x), cuts)])
}
short_units <- function(x) x / short_unit(x)

# values rounded in the unit a short label writes them in. scales picks the
# unit before it rounds, so 999,950 would be written "1,000k"; rounded
# first it is a million and written "1m". The step is worked out and
# applied as scales does it, so a value halfway between two labels takes
# the one scales gives it: 24,150 is "24.2k" and 6,150,000 "6.1m". The
# arithmetic can leave a value a hair under its unit, 999,999,999.9999999,
# which the fourteen figures kept put back on it.
round_short <- function(x, scale, accuracy) {
  unit <- short_unit(x * scale)
  unit[is.na(unit)] <- 1
  step <- accuracy / (scale * (1 / unit))
  signif(round(x / step) * step, 14)
}

# the accuracy a short label left to choose gives the values of one call.
# One decimal of each value's own unit, and more in two cases only. Three
# or more evenly spaced values, as an axis's breaks are and data seldom is,
# take the decimals they have, so breaks 250 apart read 1k, 1.25k, 1.5k.
# And a value that is not zero does not print as 0: the call takes the
# fewest decimals, three at the most, at which the fewest of its values do,
# so a log axis reads 0.001. Two values that round alike are left alike.
short_accuracy <- function(x) {
  x <- sort(unique(x[is.finite(x)]))
  gaps <- diff(x)
  if (length(x) > 2 && diff(range(gaps)) <= 1e-8 * max(gaps)) {
    return(bin_accuracy(short_units(x), 0.1))
  }
  x <- x[x != 0]
  if (!length(x)) return(0.1)
  as_zero <- vapply(1:3, function(decimals) {
    sum(round_short(x, 1, 10^-decimals) == 0)
  }, numeric(1))
  10^-which.min(as_zero)
}

# the amounts under a thousand in a currency whose decimals, which are
# pence, are written out in full, and the accuracy that writes them: all of
# them when any needs two decimals or more, so 0.5 beside 0.25 reads "0.50"
# and not "0.5". The decimals are the ones these amounts have at the call's
# accuracy, which a short unit beside them can make finer than they need.
pence <- function(x, scale, accuracy) {
  shown <- round_short(x, scale, accuracy) * scale
  small <- is.finite(shown) & abs(shown) < 1000
  decimals <- 0
  while (decimals < 15 && any(abs(shown[small] - round(shown[small], decimals)) > accuracy / 2)) {
    decimals <- decimals + 1
  }
  list(which = small & decimals > 1, accuracy = 10^-decimals)
}

# a number label in the house shape; `currency` keeps the pence of amounts
# under a thousand to the same decimals where the label, left to choose,
# gives more than one
number_label <- function(accuracy, scale, prefix, suffix, short, currency, ...) {
  make <- function(accuracy, ..., fitted = FALSE) {
    args <- house_marks(list(accuracy = accuracy, scale = scale, prefix = prefix,
                             suffix = suffix), ...)
    if (!short) return(rlang::exec(scales::label_number, !!!args))
    args$scale_cut <- gla_short_scale()
    label <- rlang::exec(scales::label_number, !!!args)
    trimmed <- function(x) label(round_short(x, scale, accuracy))
    # at one decimal or none the amounts read as they always have
    if (!(currency && fitted) || accuracy > 0.05) return(trimmed)
    function(x) {
      out <- trimmed(x)
      keep <- pence(x, scale, accuracy)
      if (!any(keep$which)) return(out)
      args[c("accuracy", "drop0trailing")] <- list(keep$accuracy, FALSE)
      padded <- rlang::exec(scales::label_number, !!!args)
      out[keep$which] <- padded(round_short(x[keep$which], scale, accuracy))
      out
    }
  }
  refinable(make, accuracy, scale, ..., short = short)
}

#' @rdname label_gla
#' @export
label_gla_number <- function(accuracy = NULL, scale = 1, prefix = "", suffix = "",
                             short = FALSE, ...) {
  number_label(accuracy, scale, prefix, suffix, short, currency = FALSE, ...)
}

#' @rdname label_gla
#' @export
label_gla_percent <- function(accuracy = 1, scale = 100, ...) {
  make <- function(accuracy, ...) {
    rlang::exec(scales::label_percent, !!!house_marks(list(accuracy = accuracy, scale = scale),
                                                      ...))
  }
  refinable(make, accuracy, scale, ...)
}

# a label function that remembers how it was made, so a stepped legend or a
# hover label can ask for the same labels at a finer accuracy: a legend whose
# steps are 0.2 wide cannot print its ranges in whole numbers. Only a fixed
# accuracy is remembered; left to scales, the labels already follow the values.
# Short labels left to choose round each value in its own unit to one
# decimal, and remember that, so a legend's ranges do not read "1m to 1m";
# given the values of one call they take the decimals short_accuracy() finds.
refinable <- function(make, accuracy, scale, ..., short = FALSE) {
  fitted <- short && is.null(accuracy)
  if (fitted) accuracy <- 0.1
  dots <- list(...)
  # a legend's ranges drop the zeros a round edge does not need ("0% to
  # 0.2%"); a hover label keeps them, so every area reads to the same place
  at <- function(accuracy, drop0trailing = TRUE) {
    dots$drop0trailing <- drop0trailing
    if (fitted) dots$fitted <- TRUE
    rlang::exec(make, accuracy, !!!dots)
  }
  out <- if (fitted) function(x) at(short_accuracy(x * scale))(x) else make(accuracy, ...)
  if (is.null(accuracy)) return(out)
  attr(out, "gla_refine") <- list(accuracy = accuracy, scale = scale, short = short, at = at)
  out
}

#' @rdname label_gla
#' @export
label_gla_pounds <- function(accuracy = NULL, scale = 1, suffix = "", short = FALSE,
                             prefix = "\u00a3", ...) {
  number_label(accuracy, scale, prefix, suffix, short, currency = TRUE, ...)
}

#' @rdname label_gla
#' @export
label_gla_date <- function(format = "%e %B %Y") {
  function(x) {
    out <- format(x, format)
    out[!is.na(x)] <- trimws(out[!is.na(x)])
    out
  }
}
