skip_if_not_installed("plotly")

# the keys of the legend as plotly orders them: by rank, a trace with none
# at 1000, and then by trace
keys_of <- function(p) {
  traces <- plotly::plotly_build(suppressWarnings(gla_plotly(p)))$x$data
  traces <- Filter(function(t) isTRUE(t$showlegend), traces)
  rank <- vapply(traces, function(t) t$legendrank %||% 1000, numeric(1))
  vapply(traces, function(t) t$name, character(1))[order(rank)]
}

ranks_of <- function(p) {
  traces <- plotly::plotly_build(suppressWarnings(gla_plotly(p)))$x$data
  lapply(traces, function(t) t$legendrank)
}

series <- paste("Variable", c("A", "B", "C"))
lines <- ggplot(gla_yearly, aes(year, average, colour = series)) + geom_gla_line() + theme_gla()

test_that("a legend already in the scale's order is left to plotly", {
  expect_equal(keys_of(lines + scale_colour_gla()), series)
  expect_true(all(vapply(ranks_of(lines + scale_colour_gla()), is.null, logical(1))))
})

test_that("the keys of a scale change places among themselves and no other key moves", {
  # a second layer whose keys ggplotly() names for itself, "(Variable A,1)"
  # and so on, which the colour scale does not name
  p <- ggplot(gla_yearly, aes(year, average, colour = series)) + theme_gla()
  wide <- geom_gla_line(aes(linewidth = series))
  ends <- geom_point(data = function(d) d[d$year == 2024, ])
  widths <- scale_linewidth_manual(values = c(1, 2, 3))
  others <- sprintf("(%s,1)", series)
  expect_equal(keys_of(p + wide + ends + widths + scale_colour_gla()), c(series, others))
  # the order of the limits, in the places the scale's keys had
  turned <- p + wide + ends + widths + scale_colour_gla(limits = rev(series))
  expect_equal(keys_of(turned), c(rev(series), others))
  # with the other layer drawn first its keys stay first
  expect_equal(keys_of(p + ends + wide + widths + scale_colour_gla(limits = rev(series))),
               c(others, rev(series)))
  # no key is ranked past the 1000 plotly gives a trace added afterwards,
  # which so still comes last
  expect_equal(sort(unlist(ranks_of(turned))), 995:1000)
})

test_that("a legend the guide reverses is reversed", {
  expect_equal(keys_of(lines + scale_colour_gla() + guides(colour = guide_legend(reverse = TRUE))),
               rev(series))
  expect_equal(keys_of(lines + scale_colour_gla(guide = guide_legend(reverse = TRUE))), rev(series))
  # limits turned round and then reversed are back in the order drawn
  back <- lines + scale_colour_gla(limits = rev(series), guide = guide_legend(reverse = TRUE))
  expect_equal(keys_of(back), series)
  expect_true(all(vapply(ranks_of(back), is.null, logical(1))))
})
