#' Title, subtitle and the footer, as the web charts carry them
#'
#' The chart container on the web shows an eyebrow and a title, a subtitle,
#' and a footer with a byline, a source and a note. `gla_labs()` is
#' [ggplot2::labs()] with those names, writing the footer into the caption
#' through [gla_caption()]. The eyebrow is a short label above the title,
#' the series or the place the chart is about; [theme_gla()] draws it in
#' the eyebrow role, and the `Source:` and `Note:` labels in bold, as the
#' web footer does. A survey chart also says who was asked: `base` adds a
#' `Base:` line under the note, set the same way. `alt` is the short text
#' alternative; see [gla_describe()] for one written from the plot.
#'
#' @param title,subtitle,alt As in [ggplot2::labs()].
#' @param eyebrow A short label drawn above the title.
#' @param source Where the data came from.
#' @param note A footnote.
#' @param byline Who made the chart, e.g. `"GLA City Intelligence"`.
#' @param base Who the figures are based on, for a survey chart, e.g.
#'   `"those who answered (1,204)"`.
#' @param ... Other labels passed to [ggplot2::labs()]. A `caption` is the
#'   footer written out, in place of `source`, `note`, `byline` and `base`.
#' @return A labels object to add to a plot.
#' @examples
#' library(ggplot2)
#' ggplot(gla_yearly, aes(year, average, colour = series)) +
#'   geom_gla_line() +
#'   scale_colour_gla() +
#'   gla_labs(
#'     title = "Variable A has fallen since 2017",
#'     subtitle = "Yearly average value, GBP",
#'     source = "LDN Viz Tools demo data", note = "Data for demonstration only",
#'     byline = "GLA City Intelligence"
#'   ) +
#'   theme_gla()
#' @export
gla_labs <- function(title = ggplot2::waiver(), subtitle = ggplot2::waiver(), source = NULL,
                     note = NULL, byline = NULL, eyebrow = NULL, alt = ggplot2::waiver(),
                     base = NULL, ...) {
  if (!is.null(eyebrow)) {
    if (is.null(title) || inherits(title, "waiver")) title <- ""
    title <- structure(title, eyebrow = eyebrow)
  }
  caption <- gla_caption(source = source, note = note, byline = byline, base = base)
  other <- list(...)
  written <- other[["caption"]]
  if (nzchar(caption)) {
    # a caption written out is the caller's footer whole; a NULL or a
    # waiver is no caption, and leaves the footer to its parts
    if (!is.null(written) && !inherits(written, "waiver")) {
      stop("Give the footer as `source`, `note`, `byline` and `base`, or as a `caption` ",
           "written out, not both.", call. = FALSE)
    }
    other$caption <- caption
  }
  rlang::exec(ggplot2::labs, title = title, subtitle = subtitle, alt = alt, !!!other)
}

#' The chart footer as caption text
#'
#' One line each, in the web charts' order: byline, then `Source:`, then
#' `Note:`, with a survey chart's `Base:` last. Empty parts are left out.
#'
#' @inheritParams gla_labs
#' @return A single string, empty if nothing was given.
#' @examples
#' gla_caption(source = "ONS", note = "Provisional", byline = "GLA City Intelligence")
#' gla_caption(source = "Survey of Londoners", base = "those who answered (1,204)")
#' @export
gla_caption <- function(source = NULL, note = NULL, byline = NULL, base = NULL) {
  # a part, or one string of a part, that is missing or empty is not given
  line <- function(part, label = "") {
    part <- part[!is.na(part) & nzchar(part)]
    if (length(part)) paste0(label, part)
  }
  parts <- c(line(byline), line(source, "Source: "), line(note, "Note: "), line(base, "Base: "))
  paste(parts, collapse = "\n")
}

# the footer lines that open with a label set in bold, as a pattern that
# matches the label and its colon at the start of a line
footer_label <- "^(Source|Note|Base):"

#' Describe a chart in a sentence
#'
#' A text alternative written from the plot, in the form the visualisation
#' team's charts generate theirs: the chart type, the series it has lines or
#' bars for, and the range the x axis covers. "Line chart with lines for
#' London and England, showing values between 2015 and 2024." Set it as the
#' plot's `alt` with [gla_alt()], or start from it and say what the chart
#' shows. A description is a starting point, not a substitute for a title
#' that states the finding.
#'
#' @param plot A ggplot.
#' @return A single string.
#' @examples
#' library(ggplot2)
#' p <- ggplot(gla_yearly, aes(year, average, colour = series)) + geom_gla_line()
#' gla_describe(p)
#' @export
gla_describe <- function(plot) {
  built <- ggplot2::ggplot_build(plot)
  geoms <- vapply(plot$layers, function(l) class(l$geom)[1], character(1))
  stats <- vapply(plot$layers, function(l) class(l$stat)[1], character(1))
  kind <- if (any(grepl("Sf", geoms))) {
    "Map"
  } else if (any(geoms == "GeomGlaTreemap")) {
    "Treemap"
  } else if (any(geoms == "GeomGlaConnector")) {
    "Paired dot plot"
  } else if (any(stats == "StatBin")) {
    "Histogram"
  } else if (any(grepl("Line|Path|Step", geoms))) {
    "Line chart"
  } else if (any(grepl("Bar|Col", geoms))) {
    positions <- vapply(plot$layers, function(l) class(l$position)[1], character(1))
    dodged <- vapply(plot$layers, function(l) inherits(l$position, "PositionDodge"), logical(1))
    if (any(positions == "PositionStack") && !is.null(series_scale(built, "fill"))) {
      "Stacked bar chart"
    } else if (any(dodged)) {
      "Grouped bar chart"
    } else {
      "Bar chart"
    }
  } else if (any(grepl("Area", geoms))) {
    "Area chart"
  } else if (any(grepl("Point|Dot|Marker", geoms))) {
    "Scatter plot"
  } else {
    "Chart"
  }

  series <- series_scale(built, "colour") %||% series_scale(built, "fill")
  series_part <- if (!is.null(series) && length(series) > 0) {
    noun <- if (kind == "Line chart") "lines" else if (grepl("bar", kind)) "bars" else "series"
    if (length(series) == 1) {
      sprintf("with a single %s for %s", c(lines = "line", bars = "bar", series = "series")[[noun]],
              series)
    } else {
      sprintf("with %s for %s", noun, join_names(series))
    }
  }

  x_part <- if (!kind %in% c("Map", "Treemap")) x_range_statement(built)
  paste0(paste(c(kind, series_part, x_part), collapse = ", "), ".")
}

#' @rdname gla_describe
#' @return `gla_alt()` returns the plot with its `alt` label set.
#' @examples
#' p <- gla_alt(p)
#' ggplot2::get_alt_text(p)
#' @export
gla_alt <- function(plot) {
  plot + ggplot2::labs(alt = gla_describe(plot))
}

# the levels of a discrete colour or fill scale, if the plot has one
series_scale <- function(built, aesthetic) {
  sc <- built$plot$scales$get_scales(aesthetic)
  if (is.null(sc) || !sc$is_discrete()) return(NULL)
  lim <- sc$get_limits()
  as.character(lim[!is.na(lim)])
}

# "showing values between 2015 and 2024", or the categories on a discrete
# x; nothing for a scale with no data. A log or reversed scale holds its
# limits transformed, so they are turned back into the data's units.
x_range_statement <- function(built) {
  sc <- built$layout$panel_scales_x[[1]]
  if (is.null(sc) || sc$is_empty()) return(NULL)
  lim <- sc$get_limits()
  lim <- lim[!is.na(lim)]
  if (!length(lim)) return(NULL)
  if (sc$is_discrete()) {
    return(sprintf("showing values for %s", join_names(lim)))
  }
  rng <- range(sc$get_transformation()$inverse(lim))
  if (inherits(sc, "ScaleContinuousDate")) {
    rng <- format(as.Date(rng, origin = "1970-01-01"), "%Y")
  } else if (inherits(sc, "ScaleContinuousDatetime")) {
    rng <- format(as.POSIXct(rng, origin = "1970-01-01", tz = "UTC"), "%Y")
  } else if (all(rng == round(rng)) && all(abs(rng) < 10000)) {
    # whole numbers under ten thousand read as years or counts, not as 2,015
    rng <- format(rng, trim = TRUE)
  } else {
    rng <- format(signif(rng, 4), big.mark = ",", trim = TRUE)
  }
  sprintf("showing values between %s and %s", rng[1], rng[2])
}

# "A", "A and B", "A, B and C"
join_names <- function(x) {
  x <- as.character(x)
  n <- length(x)
  if (n == 0) return("")
  if (n == 1) return(x)
  paste0(paste(x[-n], collapse = ", "), " and ", x[n])
}
