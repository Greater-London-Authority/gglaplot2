skip_if_not_installed("plotly")

letters_of <- function(p, ...) {
  traces <- plotly::plotly_build(gla_plotly(p, ...))$x$data
  Filter(function(t) grepl("text", t$mode %||% ""), traces)
}

recent <- gla_yearly[gla_yearly$year >= 2020, ]

test_that("a text label a position moved hovers with its own value", {
  # labels stacked to the middle of the bars they are on
  p <- ggplot(recent, aes(factor(year), average, fill = series)) +
    geom_gla_col(position = "stack") +
    geom_gla_text(aes(label = round(average)), position = position_stack(vjust = 0.5)) +
    scale_fill_gla() + theme_gla()
  labels <- letters_of(p)
  expect_equal(length(labels), 3)
  first <- vapply(labels, function(t) t$hovertext[1], character(1))
  own <- recent$average[recent$year == 2020]
  expect_equal(first, sprintf("Variable %s<br>factor(year): 2020<br>average: %s", c("A", "B", "C"),
                              format(round(own), big.mark = ",")))
  # where each is drawn is not what it says
  drawn <- vapply(labels, function(t) t$y[1], numeric(1))
  expect_true(all(abs(drawn - own) > 1000))
  # the same turned on its side, and dodged along a continuous axis under
  # a log scale: the year is the bar's, not the place the dodge gave it
  side <- letters_of(ggplot(recent, aes(year, average, fill = series)) +
                       geom_gla_col(position = "stack") +
                       geom_gla_text(aes(label = round(average)),
                                     position = position_stack(vjust = 0.5)) +
                       scale_x_continuous(labels = function(x) format(x)) + coord_flip() +
                       theme_gla())
  expect_equal(side[[2]]$hovertext[1], "Variable B<br>year: 2020<br>average: 21,780")
  dodged <- letters_of(ggplot(recent, aes(year, average, fill = series)) +
                         geom_gla_col(position = "dodge") +
                         geom_gla_text(aes(label = round(average)),
                                       position = position_dodge(width = 0.9)) +
                         scale_x_continuous(labels = function(x) format(x)) +
                         scale_y_log10(labels = scales::label_comma(accuracy = 1)) + theme_gla())
  expect_true(dodged[[1]]$x[1] < 2020)
  expect_equal(dodged[[1]]$hovertext[1], "Variable A<br>year: 2020<br>average: 24,457")
  # a nudge along a date axis
  nudged <- letters_of(ggplot(gla_monthly, aes(month, value, colour = series)) + geom_gla_line() +
                         geom_gla_text(aes(label = series), stat = "gla_end",
                                       position = position_nudge(x = 20)) + theme_gla())
  last <- trimws(format(max(gla_monthly$month), "%e %B %Y"))
  expect_match(nudged[[1]]$hovertext, paste0("^Variable A<br>month: ", last, "<br>value: "))
  # nothing of the carrying is left on a trace
  expect_true(all(vapply(labels, function(t) is.null(t$meta), logical(1))))
  # values a stat worked out and a position then moved cannot be read back,
  # so that label is the one ggplotly() wrote
  summed <- letters_of(ggplot(recent, aes(factor(year), average)) +
                         geom_gla_text(aes(label = after_stat(y)), stat = "summary", fun = sum,
                                       position = position_nudge(y = 100)) + theme_gla())
  expect_match(summed[[1]]$hovertext[1], "<br />", fixed = TRUE)
})

test_that("an annotation and a plain geom_text() keep the label ggplotly() gives them", {
  lines <- ggplot(gla_yearly, aes(year, average, colour = series)) + geom_gla_line() +
    scale_colour_gla() + theme_gla()
  noted <- letters_of(lines + annotate("text", x = 2018, y = 50000, label = "An annotation"))
  expect_equal(noted[[1]]$hovertext, "x: 2018<br />y: 50000")
  # a row of its own given to the layer
  row <- data.frame(year = 2018, average = 50000, series = "Variable A")
  own <- letters_of(lines + geom_gla_text(data = row, aes(label = "One row")))
  expect_match(own[[1]]$hovertext, "^year: 2018<br />average: 50000<br />")
  # ggplot2's own text layer, on the plot's data
  latest <- function(d) d[d$year == 2024, ]
  plain <- letters_of(lines + geom_text(aes(label = series), data = latest))
  expect_match(plain[[1]]$hovertext, "^year: 2024<br />average: ")
  # the swatch charts say what each swatch is
  tokens <- letters_of(gla_show_tokens("chart"))
  expect_true(any(grepl("label: #D6D8DA", unlist(lapply(tokens, `[[`, "hovertext")), fixed = TRUE)))
  pal <- letters_of(gla_show_pal("categorical"))
  expect_match(pal[[1]]$hovertext[1], "name: primary", fixed = TRUE)
  # while geom_gla_text() on the plot's data, or on the data another mark
  # of a plot with none of its own draws, is written in the chart's words
  on <- letters_of(lines + geom_gla_text(aes(label = series), data = latest))
  expect_match(on[[1]]$hovertext, "^Variable A<br>year: ")
  shared <- letters_of(ggplot(mapping = aes(year, average, colour = series)) +
                         geom_gla_line(data = gla_yearly) +
                         geom_gla_text(data = gla_yearly, aes(label = round(average))) +
                         theme_gla())
  expect_match(shared[[1]]$hovertext[1], "^Variable A<br>year: ")
})
