skip_if_not_installed("plotly")

traces_of <- function(p, ...) plotly::plotly_build(gla_plotly(p, ...))$x$data

test_that("an area reads its own value at the points of its top edge", {
  p <- ggplot(gla_yearly, aes(year, average, fill = series)) + geom_gla_area(position = "stack") +
    scale_fill_gla() + scale_x_continuous(labels = function(x) format(x)) +
    scale_y_continuous(labels = label_gla_pounds(short = TRUE)) + theme_gla()
  traces <- traces_of(p)
  areas <- Filter(function(t) !is.null(t$fill), traces)
  expect_equal(length(areas), 3)
  # the outline takes no pointer and carries no label: the points of each
  # area are a trace of their own, after every mark ggplotly() made
  expect_equal(vapply(areas, function(t) t$hoverinfo, character(1)), rep("skip", 3))
  expect_true(all(vapply(areas, function(t) is.null(t$text), logical(1))))
  points <- traces[4:6]
  expect_equal(vapply(points, function(t) t$name, character(1)),
               paste("Variable", c("A", "B", "C")))
  b <- points[[2]]
  expect_null(b$fill)
  expect_equal(b[c("mode", "hoverinfo", "showlegend")],
               list(mode = "lines", hoverinfo = "text", showlegend = FALSE))
  # nothing of it is drawn, and it goes with its area when the key is clicked
  expect_equal(b$line$width, 0)
  expect_equal(b$legendgroup, areas[[2]]$legendgroup)
  rows <- gla_yearly[gla_yearly$series == "Variable B", ]
  # one point for each of the series' own, none along its base and none of
  # the ones the stack adds beside each
  expect_equal(as.numeric(b$x), rows$year)
  # the value is the series' own, where the point is the top of the stack
  expect_equal(b$text[1], paste0("Variable B<br>year: 2015<br>average: ",
                                 label_gla_pounds(short = TRUE)(rows$average[1])))
  expect_gt(b$y[1], rows$average[1])
  expect_false(any(grepl("<br />", unlist(lapply(points, `[[`, "text")), fixed = TRUE)))
  # an area on its own, with a line over it
  a <- gla_monthly[gla_monthly$series == "Variable A", ]
  single <- traces_of(ggplot(a, aes(month, value)) + geom_gla_area() + geom_gla_line() +
                        theme_gla())
  expect_equal(length(single), 3)
  line <- single[[2]]
  area <- single[[3]]
  expect_equal(length(area$text), nrow(a))
  expect_match(area$text[1], "^month: 1 [A-Z][a-z]+ 20[0-9]{2}<br>value: ")
  expect_setequal(area$text, line$text)
})

test_that("the pointer reaches a label at every point of an area and nothing else", {
  # plotly gives the pointer to the nearest vertex of any trace that takes
  # it, so what it can reach is every vertex of every such trace
  reach <- function(p) {
    open <- Filter(function(t) !(t$hoverinfo %||% "all") %in% c("skip", "none"), traces_of(p))
    do.call(rbind, lapply(open, function(t) {
      data.frame(x = as.numeric(t$x), y = as.numeric(t$y), text = as.character(t$text %||% ""))
    }))
  }
  # the top of each area at each of the data's points, as the chart is built
  tops <- function(p, at) {
    built <- ggplot_build(p)$data[[1]]
    if (!is.null(built$align_padding)) built <- built[!built$align_padding, ]
    built[built$x %in% at, c("x", "ymax")]
  }
  same <- function(reached, top) {
    expect_equal(nrow(reached), nrow(top))
    expect_equal(sort(paste(reached$x, signif(reached$y, 8))),
                 sort(paste(top$x, signif(top$ymax, 8))))
  }
  yearly <- ggplot(gla_yearly, aes(year, average, fill = series)) + scale_fill_gla() + theme_gla()
  for (position in c("stack", "identity")) {
    p <- yearly + geom_gla_area(position = position)
    reached <- reach(p)
    # no vertex without a label is there to take the pointer from one with
    expect_true(all(nzchar(reached$text)))
    same(reached, tops(p, gla_yearly$year))
    # each label is its series' own value there, not the top of the stack
    series <- sub("<br>.*", "", reached$text)
    expect_setequal(series, unique(gla_yearly$series))
    value <- as.numeric(gsub(",", "", sub("^.*average: ", "", reached$text)))
    own <- gla_yearly$average[match(paste(series, reached$x),
                                    paste(gla_yearly$series, gla_yearly$year))]
    expect_lt(max(abs(value - own)), 0.51)
  }
  monthly <- ggplot(gla_monthly, aes(month, value, fill = series)) +
    geom_gla_area(position = "stack") + scale_fill_gla() + theme_gla()
  reached <- reach(monthly)
  expect_true(all(nzchar(reached$text)))
  same(reached, tops(monthly, as.numeric(gla_monthly$month)))
  # an area turned on its side reads the same way
  flipped <- reach(yearly + geom_gla_area(position = "stack") + coord_flip())
  expect_true(all(nzchar(flipped$text)))
  expect_equal(nrow(flipped), nrow(gla_yearly))
  expect_setequal(flipped$y, gla_yearly$year)
})

test_that("a text layer hovers in the chart's own words and draws its text", {
  p <- ggplot(gla_yearly, aes(year, average, colour = series)) + geom_gla_line() +
    geom_gla_text(aes(label = series), stat = "gla_end") + scale_colour_gla() +
    scale_y_continuous(labels = scales::label_comma(accuracy = 1)) + theme_gla()
  traces <- traces_of(p)
  text <- Filter(function(t) grepl("text", t$mode), traces)
  lines <- Filter(function(t) identical(t$mode, "lines"), traces)
  expect_equal(vapply(text, function(t) t$text, character(1)), paste("Variable", c("A", "B", "C")))
  # what its line says at the same point
  expect_equal(vapply(text, function(t) t$hovertext, character(1)),
               vapply(lines, function(t) t$text[length(t$text)], character(1)))
  # a justification that is mapped is not a line of the label
  d <- data.frame(g = c("a", "b", "c"), value = c(10, 40, 25))
  bars <- traces_of(ggplot(d, aes(g, value)) + geom_gla_col() +
                      geom_gla_text(aes(label = value, hjust = ifelse(value > 30, 1, 0))) +
                      coord_flip() + theme_gla())
  label <- Filter(function(t) grepl("text", t$mode %||% ""), bars)[[1]]
  bar <- Filter(function(t) identical(t$type, "bar"), bars)[[1]]
  expect_equal(as.character(label$text), c("10", "40", "25"))
  expect_equal(as.character(label$hovertext), as.character(bar$text))
  expect_false(any(grepl("ifelse", label$hovertext)))
  # a text standing off from its point still leaves the pointer alone
  off <- traces_of(ggplot(d, aes(g, value)) + geom_gla_col() +
                     geom_gla_text(aes(label = value, hjust = ifelse(value > 30, 1.3, -0.3))) +
                     coord_flip() + theme_gla())
  label <- Filter(function(t) grepl("text", t$mode %||% ""), off)[[1]]
  expect_equal(label$hoverinfo, "skip")
  # as do a treemap's labels
  tree <- traces_of(ggplot(data.frame(name = c("A", "B", "C"), value = c(3, 2, 1)),
                           aes(area = value, label = name)) + geom_gla_treemap() +
                      theme_gla_map())
  label <- Filter(function(t) identical(t$mode, "text"), tree)[[1]]
  expect_equal(label$hoverinfo, "skip")
})
