# The marks the visualisation team's charts draw, as ggplot2 layers. Each
# reads its default colour, width and font from the theme (ggplot2 4's
# element_geom), so theme_gla(theme = "dark") recolours them without a
# change to the layer: accent is data-primary, paper is chart-surface and
# ink is chart-label.

#' A line in the house style
#'
#' A 2px line in `data-primary` with round ends, the default line mark of
#' the web charts. Colour it by series with `aes(colour = )` and
#' [scale_colour_gla()].
#'
#' `projected_from` draws the part of each line from that point on dashed,
#' the way the web charts show a forecast: the line is solid up to the
#' point and dashed after it, the two meeting at the point. Pair it with
#' [annotate_gla_projection()] for the wash and the label over the
#' projected period.
#'
#' @inheritParams ggplot2::geom_line
#' @param projected_from The x value (a date on a date axis) where the
#'   projection starts, or `NULL` for a line that is all actual.
#' @param ... Other arguments passed to [ggplot2::layer()].
#' @return A ggplot2 layer.
#' @examples
#' library(ggplot2)
#' ggplot(gla_yearly, aes(year, average, colour = series)) +
#'   geom_gla_line() +
#'   scale_colour_gla() +
#'   theme_gla()
#' ggplot(gla_yearly, aes(year, average, colour = series)) +
#'   annotate_gla_projection(from = 2022) +
#'   geom_gla_line(projected_from = 2022) +
#'   scale_colour_gla() +
#'   theme_gla()
#' @export
geom_gla_line <- function(mapping = NULL, data = NULL, stat = "identity",
                          position = "identity", ..., projected_from = NULL, na.rm = FALSE,
                          show.legend = NA, inherit.aes = TRUE) {
  ggplot2::layer(
    data = data, mapping = mapping, stat = stat, geom = GeomGlaLine,
    position = position, show.legend = show.legend, inherit.aes = inherit.aes,
    params = layer_params(
      list(na.rm = na.rm, lineend = "round", projected_from = projected_from), ...
    )
  )
}

# a layer's parameters: the house's, with one the caller passed taking the
# place of the house's of that name, so it is not given twice and dropped
layer_params <- function(house, ...) {
  given <- list(...)
  if (!is.null(names(given))) names(given) <- ggplot2::standardise_aes_names(names(given))
  c(house[setdiff(names(house), names(given))], given)
}

#' @rdname geom_gla_line
#' @format NULL
#' @usage NULL
#' @export
GeomGlaLine <- ggplot2::ggproto(
  "GeomGlaLine", ggplot2::GeomLine,
  default_aes = ggplot2::aes(
    colour = ggplot2::from_theme(accent), linewidth = ggplot2::from_theme(linewidth),
    linetype = ggplot2::from_theme(linetype), alpha = NA
  ),
  draw_panel = function(self, data, panel_params, coord, arrow = NULL, arrow.fill = NULL,
                        lineend = "round", linejoin = "round", linemitre = 10, na.rm = FALSE,
                        projected_from = NULL) {
    draw <- function(d) {
      ggplot2::ggproto_parent(ggplot2::GeomLine, self)$draw_panel(
        d, panel_params, coord, arrow = arrow, arrow.fill = arrow.fill, lineend = lineend,
        linejoin = linejoin, linemitre = linemitre, na.rm = na.rm
      )
    }
    if (is.null(projected_from)) return(draw(data))
    # the web's forecast line: solid to the point, dashed from it, both
    # passing through it so the line does not break
    parts <- split_projected(data, projected_x(projected_from, panel_params, coord))
    projected <- parts$projected
    if (nrow(projected)) projected$linetype <- gla_linetypes()[["projected"]]
    grid::gList(
      if (nrow(parts$actual) > 1) draw(parts$actual),
      if (nrow(projected) > 1) draw(projected)
    )
  }
)

# where a projection starts in the units the panel draws x in, read
# through the x scale so a log or reversed axis splits where the data's own
# x passes it, and whether x there grows with the data
projected_x <- function(from, panel_params, coord) {
  view <- if (inherits(coord, "CoordFlip")) panel_params$y else panel_params$x
  transformation <- tryCatch(view$scale$get_transformation(), error = function(e) NULL)
  at <- function(v) {
    out <- if (!is.null(transformation)) {
      tryCatch(suppressWarnings(as.numeric(transformation$transform(v))),
               error = function(e) NULL)
    }
    out %||% as.numeric(v)
  }
  x <- at(from)
  list(x = x, rising = !isTRUE(at(from + 1) < x))
}

# each line in two parts, the actual up to the projection's start and the
# projected from it. Where no point falls on the start, one is put there on
# the line between its neighbours, so the two parts meet.
split_projected <- function(data, at) {
  x <- at$x
  before <- if (at$rising) data$x <= x else data$x >= x
  after <- if (at$rising) data$x >= x else data$x <= x
  parts <- lapply(split(seq_len(nrow(data)), data$group), function(rows) {
    d <- data[rows, , drop = FALSE]
    a <- d[before[rows], , drop = FALSE]
    b <- d[after[rows], , drop = FALSE]
    if (nrow(a) && nrow(b) && !any(d$x == x)) {
      p <- a[which.min(abs(a$x - x)), , drop = FALSE]
      q <- b[which.min(abs(b$x - x)), , drop = FALSE]
      m <- p
      m$x <- x
      m$y <- p$y + (q$y - p$y) * (x - p$x) / (q$x - p$x)
      a <- rbind(a, m)
      b <- rbind(m, b)
    }
    list(actual = a, projected = b)
  })
  bind <- function(which) {
    out <- do.call(rbind, c(lapply(parts, `[[`, which), list(data[0, , drop = FALSE])))
    rownames(out) <- NULL
    out[order(out$PANEL, out$group, out$x), , drop = FALSE]
  }
  list(actual = bind("actual"), projected = bind("projected"))
}

#' Dots and markers in the house style
#'
#' `geom_gla_dot()` is the small, slightly transparent dot the web charts
#' use for a dense scatter: `data-primary`, no edge. `geom_gla_marker()` is
#' the larger hollow marker they use to pick out a point on a line, with a
#' 2px edge in the series colour and a `chart-surface` fill.
#'
#' For a dot plot of a few categories, one dot per answer along the value
#' axis, use `geom_gla_marker()`. The scatter dot is sized and faded for
#' hundreds of points, and with a handful on a chart it is too small and
#' too faint to find.
#'
#' @inheritParams ggplot2::geom_point
#' @param ... Other arguments passed to [ggplot2::layer()].
#' @return A ggplot2 layer.
#' @examples
#' library(ggplot2)
#' ggplot(mtcars, aes(wt, mpg)) + geom_gla_dot() + theme_gla()
#' ggplot(gla_yearly, aes(year, average, colour = series)) +
#'   geom_gla_line() +
#'   geom_gla_marker() +
#'   scale_colour_gla() +
#'   theme_gla()
#'
#' # a dot plot of a few categories takes the marker
#' answers <- data.frame(answer = c("Agree", "Neither", "Disagree"),
#'                       share = c(0.52, 0.21, 0.27))
#' ggplot(answers, aes(share, answer)) +
#'   geom_gla_marker() +
#'   scale_x_continuous(labels = label_gla_percent(), limits = c(0, 0.6)) +
#'   theme_gla(gridlines = "x")
#' @name geom_gla_dot
NULL

#' @rdname geom_gla_dot
#' @export
geom_gla_dot <- function(mapping = NULL, data = NULL, stat = "identity",
                         position = "identity", ..., na.rm = FALSE,
                         show.legend = NA, inherit.aes = TRUE) {
  ggplot2::layer(
    data = data, mapping = mapping, stat = stat, geom = GeomGlaDot,
    position = position, show.legend = show.legend, inherit.aes = inherit.aes,
    params = list(na.rm = na.rm, ...)
  )
}

#' @rdname geom_gla_dot
#' @export
geom_gla_marker <- function(mapping = NULL, data = NULL, stat = "identity",
                            position = "identity", ..., na.rm = FALSE,
                            show.legend = NA, inherit.aes = TRUE) {
  ggplot2::layer(
    data = data, mapping = mapping, stat = stat, geom = GeomGlaMarker,
    position = position, show.legend = show.legend, inherit.aes = inherit.aes,
    params = list(na.rm = na.rm, ...)
  )
}

#' @rdname geom_gla_dot
#' @format NULL
#' @usage NULL
#' @export
GeomGlaDot <- ggplot2::ggproto(
  "GeomGlaDot", ggplot2::GeomPoint,
  default_aes = ggplot2::aes(
    shape = 19, colour = ggplot2::from_theme(accent), size = 1.5, fill = NA,
    alpha = 0.7, stroke = 0
  )
)

#' @rdname geom_gla_dot
#' @format NULL
#' @usage NULL
#' @export
GeomGlaMarker <- ggplot2::ggproto(
  "GeomGlaMarker", ggplot2::GeomPoint,
  default_aes = ggplot2::aes(
    shape = 21, colour = ggplot2::from_theme(accent), fill = ggplot2::from_theme(paper),
    size = 2.5, alpha = NA, stroke = 1
  )
)

#' Bars and columns in the house style
#'
#' Bars filled with `data-primary` and edged in `chart-surface`, so stacked
#' segments and neighbouring bars keep a hairline of surface between them.
#' The default width leaves half the slot empty, as on the web charts,
#' whatever the axis counts in: a category, a year, a month of a date axis
#' or a step of five. `geom_gla_col()` draws the value as given;
#' `geom_gla_bar()` counts.
#' For horizontal bars map the category to `y` and use
#' `theme_gla(gridlines = "x")`.
#'
#' Grouped bars are `position = "dodge"`, which here is
#' [position_gla_dodge()]: the group takes most of its slot and the bars
#' inside it sit close together, as the web charts' grouped bar charts lay
#' them out, with the series in the order the fill scale gives them. The
#' same works with the category on `y`.
#'
#' @inheritParams ggplot2::geom_col
#' @param width Bar width in the units of the axis, as in
#'   [ggplot2::geom_col()]. The default is a share of the slot: 0.6 of it,
#'   which leaves a little under half the slot empty, or for a dodged group
#'   the `width` of [position_gla_dodge()], four fifths. On a category axis
#'   the slot is one category, whether or not every category has a bar. On
#'   numbers, dates and times it is the smallest step between the bars, in
#'   any panel of a faceted chart, so bars at uneven steps are sized by
#'   the closest pair; give a `width` where that is too narrow.
#' @param stat For `geom_gla_bar()`, the statistical transformation:
#'   `"count"` by default, `"bin"` for a histogram.
#' @param ... Other arguments passed to [ggplot2::layer()].
#' @return A ggplot2 layer.
#' @examples
#' library(ggplot2)
#' ggplot(gla_yearly[gla_yearly$series == "Variable A", ], aes(factor(year), average)) +
#'   geom_gla_col() +
#'   theme_gla()
#' ggplot(gla_yearly[gla_yearly$year >= 2021, ], aes(factor(year), average, fill = series)) +
#'   geom_gla_col(position = "dodge") +
#'   scale_fill_gla() +
#'   theme_gla()
#' @name geom_gla_col
NULL

#' @rdname geom_gla_col
#' @export
geom_gla_col <- function(mapping = NULL, data = NULL, position = "stack", ...,
                         width = NULL, na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
  bars <- bar_layout(position)
  ggplot2::layer(
    data = data, mapping = mapping, stat = "identity", geom = bars$geom,
    position = bars$position, show.legend = show.legend, inherit.aes = inherit.aes,
    params = c(list(width = width)[!is.null(width)], list(na.rm = na.rm, ...))
  )
}

#' @rdname geom_gla_col
#' @export
geom_gla_bar <- function(mapping = NULL, data = NULL, stat = "count", position = "stack", ...,
                         width = NULL, na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
  bars <- bar_layout(position, counted = identical(stat, "count") || inherits(stat, "StatCount"))
  ggplot2::layer(
    data = data, mapping = mapping, stat = stat, geom = bars$geom,
    position = bars$position, show.legend = show.legend, inherit.aes = inherit.aes,
    params = c(list(width = width)[!is.null(width)], list(na.rm = na.rm, ...))
  )
}

# "dodge" means the house dodge, and a dodged group is wider than a lone
# bar: as wide as the house dodge was asked to make it. The width is left
# to the geom's default, a share of the slot the bars sit in, so a bar on
# a date axis fills its slot as one on a category axis does and is not 0.6
# of a day wide. A count comes from its stat with a width already, which
# the geom is told to set aside.
bar_layout <- function(position, counted = FALSE) {
  if (is.character(position) && position %in% c("dodge", "dodge2")) {
    position <- position_gla_dodge()
  }
  share <- if (inherits(position, "PositionGlaDodge")) {
    position$width %||% 0.8
  } else if (inherits(position, "PositionDodge")) {
    0.8
  } else {
    0.6
  }
  slot <- GeomGlaBar$default_aes
  slot$width <- share
  list(position = position,
       geom = ggplot2::ggproto(NULL, GeomGlaBar, default_aes = slot, stat_width = !counted))
}

#' Dodge bars the way the web charts group them
#'
#' The grouped bar charts on the web put each category's bars side by side
#' in a slot of their own, close together, with a clear gap before the
#' next category. This is [ggplot2::position_dodge2()] with that spacing:
#' under [geom_gla_col()] and [geom_gla_bar()] the group fills `width` of
#' the slot, and `padding` of each bar's width is left between neighbours.
#' Categories with fewer bars keep the same bar width. The bars run in the
#' series order left to right, and with the category on `y` top to bottom,
#' as the web lists them. `geom_gla_col(position = "dodge")` uses it.
#'
#' `width` is read by `geom_gla_col()` and `geom_gla_bar()`, which size
#' the group by it. A `width` given to the layer takes its place, and
#' under another geom, such as [ggplot2::geom_col()], the group is as wide
#' as that geom draws its bars, as with [ggplot2::position_dodge2()].
#'
#' @param width The share of the slot the group of bars fills under
#'   [geom_gla_col()] and [geom_gla_bar()], where the layer is given no
#'   `width` of its own.
#' @param padding The share of a bar's width left as a gap beside it.
#' @param reverse Reverse the order of the bars within a group.
#' @return A ggplot2 position.
#' @examples
#' library(ggplot2)
#' ggplot(gla_yearly[gla_yearly$year >= 2021, ], aes(factor(year), average, fill = series)) +
#'   geom_gla_col(position = position_gla_dodge()) +
#'   scale_fill_gla() +
#'   theme_gla()
#' @export
position_gla_dodge <- function(width = 0.8, padding = 0.15, reverse = FALSE) {
  ggplot2::ggproto(NULL, PositionGlaDodge, width = width, padding = padding,
                   preserve = "single", reverse = reverse)
}

#' @rdname position_gla_dodge
#' @format NULL
#' @usage NULL
#' @export
PositionGlaDodge <- ggplot2::ggproto(
  "PositionGlaDodge", ggplot2::PositionDodge2,
  setup_params = function(self, data) {
    params <- ggplot2::ggproto_parent(ggplot2::PositionDodge2, self)$setup_params(data)
    # ggplot2 dodges upward on a horizontal chart; the web reads a group
    # top to bottom, so the order flips with the orientation
    if (isTRUE(params$flipped_aes)) params$reverse <- !params$reverse
    params
  }
)

#' @rdname geom_gla_col
#' @format NULL
#' @usage NULL
#' @export
GeomGlaBar <- ggplot2::ggproto(
  "GeomGlaBar", ggplot2::GeomBar,
  default_aes = ggplot2::aes(
    colour = ggplot2::from_theme(paper), fill = ggplot2::from_theme(accent),
    linewidth = ggplot2::from_theme(borderwidth), linetype = ggplot2::from_theme(bordertype),
    alpha = NA, width = 0.6
  ),
  stat_width = TRUE,
  # stat_count() gives every bar 0.9 of the step whatever the geom's
  # default is; a layer given no width of its own takes the house share
  # of its slot
  setup_data = function(self, data, params) {
    if (!isTRUE(self$stat_width) && is.null(params$width)) data$width <- NULL
    if (is.null(data$width) && is.null(params$width)) {
      data$width <- bar_slot(data, params$flipped_aes) * (self$default_aes$width %||% 0.6)
    }
    ggplot2::ggproto_parent(ggplot2::GeomBar, self)$setup_data(data, params)
  }
)

# the slot a bar sits in, in the units of its axis. On a discrete axis it
# is 1 whatever levels are in use, so a level with no bar leaves a gap and
# does not widen the bars beside it. On a continuous one (numbers, dates,
# datetimes) it is the smallest step between the bars of any panel.
bar_slot <- function(data, flipped = FALSE) {
  at <- data[[if (isTRUE(flipped)) "y" else "x"]]
  steps <- vapply(split(at, data$PANEL, drop = TRUE), ggplot2::resolution, numeric(1),
                  zero = FALSE, discrete = TRUE)
  min(steps, na.rm = TRUE)
}

#' An area in the house style
#'
#' A `data-primary` fill at a fifth opacity with no edge, the web charts'
#' area mark. Draw the line over it with [geom_gla_line()].
#'
#' @inheritParams ggplot2::geom_area
#' @param ... Other arguments passed to [ggplot2::layer()].
#' @return A ggplot2 layer.
#' @examples
#' library(ggplot2)
#' a <- gla_monthly[gla_monthly$series == "Variable A", ]
#' ggplot(a, aes(month, value)) + geom_gla_area() + geom_gla_line() + theme_gla()
#' @export
geom_gla_area <- function(mapping = NULL, data = NULL, stat = "align",
                          position = "identity", ..., na.rm = FALSE,
                          show.legend = NA, inherit.aes = TRUE) {
  ggplot2::layer(
    data = data, mapping = mapping, stat = stat, geom = GeomGlaArea,
    position = position, show.legend = show.legend, inherit.aes = inherit.aes,
    params = layer_params(list(na.rm = na.rm, outline.type = "upper"), ...)
  )
}

#' @rdname geom_gla_area
#' @format NULL
#' @usage NULL
#' @export
GeomGlaArea <- ggplot2::ggproto(
  "GeomGlaArea", ggplot2::GeomArea,
  default_aes = ggplot2::aes(
    colour = NA, fill = ggplot2::from_theme(accent), linewidth = 0, linetype = 1, alpha = 0.2
  )
)

#' Annotation text in the house style
#'
#' Text drawn in `chart-label` at the label size, in the theme's family, as
#' the web charts annotate a point or a range. [ggplot2::geom_text()] with
#' the design system's defaults; use it for the words on a chart that are
#' not an axis or a legend.
#'
#' @inheritParams ggplot2::geom_text
#' @param ... Other arguments passed to [ggplot2::layer()].
#' @return A ggplot2 layer.
#' @examples
#' library(ggplot2)
#' ggplot(gla_yearly, aes(year, average, colour = series)) +
#'   geom_gla_line() +
#'   geom_gla_text(aes(label = series), where = "max", stat = "gla_end", vjust = -0.6) +
#'   scale_colour_gla() +
#'   theme_gla(legend = "none")
#' @export
geom_gla_text <- function(mapping = NULL, data = NULL, stat = "identity",
                          position = "identity", ..., na.rm = FALSE,
                          show.legend = FALSE, inherit.aes = TRUE) {
  ggplot2::layer(
    data = data, mapping = mapping, stat = stat, geom = GeomGlaText,
    position = position, show.legend = show.legend, inherit.aes = inherit.aes,
    params = list(na.rm = na.rm, ...)
  )
}

#' @rdname geom_gla_text
#' @format NULL
#' @usage NULL
#' @export
GeomGlaText <- ggplot2::ggproto(
  "GeomGlaText", ggplot2::GeomText,
  default_aes = ggplot2::aes(
    colour = ggplot2::from_theme(ink), family = ggplot2::from_theme(family),
    size = ggplot2::from_theme(fontsize), angle = 0, hjust = 0.5, vjust = 0.5,
    alpha = NA, fontface = 1, lineheight = 1.2
  )
)

# ── end of line ─────────────────────────────────────────────────────────────

#' One point per series: the end, the start, the high or the low
#'
#' Keeps one row per group. Used by [geom_gla_endpoint()] and
#' [geom_gla_endlabel()], and available for any geom with
#' `stat = "gla_end"`.
#'
#' @param where `"end"` (the largest x), `"start"`, `"max"` (the largest y)
#'   or `"min"`.
#' @inheritParams ggplot2::stat_identity
#' @param ... Other arguments passed to [ggplot2::layer()].
#' @return A ggplot2 layer.
#' @examples
#' library(ggplot2)
#' ggplot(gla_yearly, aes(year, average, colour = series)) +
#'   geom_gla_line() +
#'   stat_gla_end(where = "max", geom = "point") +
#'   theme_gla()
#' @export
stat_gla_end <- function(mapping = NULL, data = NULL, geom = "point",
                         position = "identity", ..., where = c("end", "start", "max", "min"),
                         na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
  ggplot2::layer(
    data = data, mapping = mapping, stat = StatGlaEnd, geom = geom,
    position = position, show.legend = show.legend, inherit.aes = inherit.aes,
    params = list(where = match.arg(where), na.rm = na.rm, ...)
  )
}

#' @rdname stat_gla_end
#' @format NULL
#' @usage NULL
#' @export
StatGlaEnd <- ggplot2::ggproto(
  "StatGlaEnd", ggplot2::Stat,
  required_aes = c("x", "y"),
  compute_group = function(data, scales, where = "end", x_filt = NULL, y_filt = NULL) {
    data <- data[!is.na(data$x) & !is.na(data$y), , drop = FALSE]
    if (nrow(data) == 0) return(data)
    if (where == "xy") {
      # gglaplot's filter_type = "xy": the rows at a given x and/or y
      keep <- rep(TRUE, nrow(data))
      if (!is.null(x_filt)) keep <- keep & data$x %in% as.numeric(x_filt)
      if (!is.null(y_filt)) keep <- keep & data$y %in% as.numeric(y_filt)
      return(data[keep, , drop = FALSE])
    }
    i <- switch(where,
      end = which.max(data$x), start = which.min(data$x),
      max = which.max(data$y), min = which.min(data$y),
      stop("where must be end, start, max, min or xy", call. = FALSE)
    )
    data[i, , drop = FALSE]
  }
)

#' Mark and label the end of each line
#'
#' The web line charts finish each line with a hollow marker and the series
#' name beside it, instead of a legend. `geom_gla_endpoint()` draws the
#' marker and `geom_gla_endlabel()` the name, 8px to the right of the last
#' point. Labels that would overlap are pushed apart vertically, each
#' staying as close to its line as the others allow; labels that sit side
#' by side are left alone, and more labels than the panel has room for
#' close up to stay inside it. A point outside the panel, on a chart zoomed
#' with [ggplot2::coord_cartesian()], has no label. Map the name to
#' `label` and the series to `colour`, and leave room with
#' `scale_x_*(expand = expansion(mult = c(0, 0.2)))` or a plot margin.
#'
#' Under [ggplot2::coord_flip()] the lines run up the panel and the labels
#' follow them: each sits above the end of its own line, centred on it,
#' and labels that would overlap are pushed apart sideways, in the order
#' of their lines. The same `expand` leaves the room, now above the lines.
#'
#' @inheritParams ggplot2::geom_text
#' @param where Which point: `"end"`, `"start"`, `"max"` or `"min"`.
#' @param dx Gap between the point and the label, in pixels: to the right
#'   of the point, or above it under [ggplot2::coord_flip()].
#' @param dodge Push overlapping labels apart.
#' @param ... Other arguments passed to [ggplot2::layer()].
#' @return A ggplot2 layer.
#' @examples
#' library(ggplot2)
#' ggplot(gla_yearly, aes(year, average, colour = series)) +
#'   geom_gla_line() +
#'   geom_gla_endpoint() +
#'   geom_gla_endlabel(aes(label = series)) +
#'   scale_x_continuous(expand = expansion(mult = c(0.02, 0.25))) +
#'   scale_colour_gla() +
#'   theme_gla(legend = "none")
#' @name geom_gla_endlabel
NULL

#' @rdname geom_gla_endlabel
#' @export
geom_gla_endpoint <- function(mapping = NULL, data = NULL, position = "identity", ...,
                              where = c("end", "start", "max", "min"), na.rm = FALSE,
                              show.legend = FALSE, inherit.aes = TRUE) {
  ggplot2::layer(
    data = data, mapping = mapping, stat = StatGlaEnd, geom = GeomGlaMarker,
    position = position, show.legend = show.legend, inherit.aes = inherit.aes,
    params = list(where = match.arg(where), na.rm = na.rm, ...)
  )
}

#' @rdname geom_gla_endlabel
#' @export
geom_gla_endlabel <- function(mapping = NULL, data = NULL, position = "identity", ...,
                              where = c("end", "start", "max", "min"), dx = 8, dodge = TRUE,
                              na.rm = FALSE, show.legend = FALSE, inherit.aes = TRUE) {
  ggplot2::layer(
    data = data, mapping = mapping, stat = StatGlaEnd, geom = GeomGlaEndlabel,
    position = position, show.legend = show.legend, inherit.aes = inherit.aes,
    params = list(where = match.arg(where), dx = dx, dodge = dodge, na.rm = na.rm, ...)
  )
}

#' @rdname geom_gla_endlabel
#' @format NULL
#' @usage NULL
#' @export
GeomGlaEndlabel <- ggplot2::ggproto(
  "GeomGlaEndlabel", ggplot2::GeomText,
  required_aes = c("x", "y", "label"),
  default_aes = ggplot2::aes(
    colour = ggplot2::from_theme(ink), family = ggplot2::from_theme(family),
    size = ggplot2::from_theme(fontsize), angle = 0, hjust = 0, vjust = 0.5,
    alpha = NA, fontface = 1, lineheight = 1.1
  ),
  draw_panel = function(data, panel_params, coord, dx = 8, dodge = TRUE, na.rm = FALSE) {
    flipped <- inherits(coord, "CoordFlip")
    data <- coord$transform(data, panel_params)
    # a point the panel clips takes its label with it, so no label is left
    # at the panel's edge beside a line that is not drawn there
    data <- data[endlabel_in_panel(data$x, data$y, !identical(coord$clip, "off")), ,
                 drop = FALSE]
    if (nrow(data) == 0) return(ggplot2::zeroGrob())
    # the label goes past the end of its line: to the right of the point,
    # level with it, and under coord_flip(), where the line runs up the
    # panel, above the point and centred on it
    x <- grid::unit(data$x, "native")
    y <- grid::unit(data$y, "native")
    past <- grid::unit(px_pt(dx), "pt")
    if (flipped) y <- y + past else x <- x + past
    grob <- grid::textGrob(
      data$label, x = x, y = y,
      hjust = if (flipped) data$vjust else data$hjust,
      vjust = if (flipped) data$hjust else data$vjust, rot = data$angle,
      gp = grid::gpar(
        col = ggplot2::alpha(data$colour, data$alpha),
        fontsize = data$size * ggplot2::.pt, fontfamily = data$family,
        fontface = data$fontface, lineheight = data$lineheight
      )
    )
    if (!dodge || nrow(data) < 2) return(grob)
    # the spacing is the tallest label's height: a line is drawn a fifth
    # taller than its type, and each line after the first steps down by
    # the line height. The push happens at draw time, when the panel's
    # size in points is known. Under coord_flip() the labels are pushed
    # apart sideways, by the widest label's width and the gap.
    lines <- pmax(lengths(strsplit(as.character(data$label), "\n", fixed = TRUE)), 1)
    height <- data$size * ggplot2::.pt * 1.2 * (1 + (lines - 1) * data$lineheight)
    grid::gTree(children = grid::gList(grob), spacing = max(height),
                along = if (flipped) "x" else "y", gap = abs(px_pt(dx)), cl = "gla_dodge")
  },
  draw_key = ggplot2::draw_key_text
)

# whether each end label's point is in the panel, from where the point is
# as a share of the panel's width (`x`) and height (`y`), 0 to 1. A panel
# that does not clip (`clip = FALSE`) draws every point, so each keeps its
# label; a position that is missing is left to the drawing.
endlabel_in_panel <- function(x, y, clip = TRUE) {
  if (!clip) return(rep(TRUE, length(x)))
  inside <- function(v) is.na(v) | (v >= -1e-8 & v <= 1 + 1e-8)
  inside(x) & inside(y)
}

#' @exportS3Method grid::makeContent
makeContent.gla_dodge <- function(x) {
  g <- x$children[[1]]
  sideways <- identical(x$along, "x")
  box <- label_boxes(g)
  if (sideways) {
    at <- grid::convertX(g$x, "pt", valueOnly = TRUE)
    room <- grid::convertWidth(grid::unit(1, "npc"), "pt", valueOnly = TRUE)
    spacing <- max(box$width) + x$gap
    together <- label_runs(box$bottom, box$height, g$rot)
  } else {
    at <- grid::convertY(g$y, "pt", valueOnly = TRUE)
    room <- grid::convertHeight(grid::unit(1, "npc"), "pt", valueOnly = TRUE)
    spacing <- x$spacing
    together <- label_runs(box$left, box$width, g$rot)
  }
  lower <- spacing / 2
  upper <- room - spacing / 2
  for (rows in together) {
    # more labels than the panel has room for close up to fit it, so that
    # none is pushed out of the panel and each stays beside its own line
    fit <- max(upper - lower, 0) / max(length(rows) - 1, 1)
    at[rows] <- separate_labels(at[rows], min(spacing, fit), lower, upper)
  }
  if (sideways) g$x <- grid::unit(at, "pt") else g$y <- grid::unit(at, "pt")
  grid::setChildren(x, grid::gList(g))
}

# the box each label of a text grob is drawn in, in points: its width and
# height, and its left and bottom edges
label_boxes <- function(g) {
  n <- length(g$label)
  measured <- function(measure, convert) {
    vapply(seq_len(n), function(i) {
      convert(measure(grid::textGrob(g$label[i], gp = g$gp[i])), "pt", valueOnly = TRUE)
    }, numeric(1))
  }
  width <- measured(grid::grobWidth, grid::convertWidth)
  height <- measured(grid::grobHeight, grid::convertHeight)
  data.frame(
    width = width, height = height,
    left = grid::convertX(g$x, "pt", valueOnly = TRUE) - rep_len(g$hjust, n) * width,
    bottom = grid::convertY(g$y, "pt", valueOnly = TRUE) - rep_len(g$vjust, n) * height
  )
}

# labels in the runs they fall into along one direction, from where each
# starts and how far it reaches: labels whose extents overlap, directly or
# through a label between them, are the ones that can run into each other
# and are pushed apart together, in the order of their series. Labels
# clear of each other, as at the ends of lines that stop at different
# dates, are left where they are.
label_runs <- function(start, reach, rot = 0) {
  n <- length(start)
  if (any(rot != 0)) return(list(seq_len(n)))
  along <- order(start)
  far <- cummax((start + reach)[along])
  starts <- c(TRUE, start[along][-1] > far[-n])
  lapply(unname(split(along, cumsum(starts))), sort)
}

#' Push overlapping labels apart
#'
#' Moves positions so neighbours are at least `spacing` apart while each
#' stays as close as possible to where it was, and all stay within
#' `[lower, upper]` where there is room for them. Overlapping labels are
#' merged into clusters laid out as an evenly spaced stack centred on the
#' mean of the members' original positions. A stack taller than the bounds
#' keeps its spacing and runs below `lower`. The web charts' end-of-line
#' label dodge, in one dimension.
#'
#' @param y Positions, any unit.
#' @param spacing The minimum gap between neighbours.
#' @param lower,upper The bounds positions must stay within.
#' @return Positions in the same order as `y`.
#' @examples
#' separate_labels(c(10, 12, 50), spacing = 8, lower = 0, upper = 100)
#' @export
separate_labels <- function(y, spacing, lower = -Inf, upper = Inf) {
  ok <- which(is.finite(y))
  if (length(ok) < 2) return(y)
  ord <- ok[order(y[ok])]
  ys <- y[ord]
  # each cluster: a run of consecutive labels, with the sum of
  # (original - k * spacing) over its members, so the best top is sum / n
  clusters <- list()
  top <- function(c) c$sum / c$n
  for (k in seq_along(ys)) {
    cl <- list(start = k, n = 1L, sum = ys[k])
    while (length(clusters) > 0) {
      prev <- clusters[[length(clusters)]]
      if (top(prev) + prev$n * spacing <= top(cl)) break
      cl <- list(start = prev$start, n = prev$n + cl$n,
                 sum = prev$sum + cl$sum - cl$n * prev$n * spacing)
      clusters[[length(clusters)]] <- NULL
    }
    clusters[[length(clusters) + 1]] <- cl
  }
  out <- ys
  for (cl in clusters) {
    for (k in seq_len(cl$n)) out[cl$start + k - 1] <- top(cl) + (k - 1) * spacing
  }
  # keep inside the bounds without losing the spacing
  out[1] <- max(out[1], lower)
  for (k in seq_along(out)[-1]) out[k] <- max(out[k], out[k - 1] + spacing)
  n <- length(out)
  out[n] <- min(out[n], upper)
  for (k in rev(seq_len(n - 1))) out[k] <- min(out[k], out[k + 1] - spacing)
  y[ord] <- out
  y
}

# ── rules and annotations ───────────────────────────────────────────────────

#' A baseline at zero
#'
#' The web charts draw a rule at zero whenever the value axis crosses or
#' starts at it, in `chart-axis`, so the baseline reads as the axis. Use it
#' on a chart whose value axis starts at zero or runs through it.
#'
#' @param axis The axis the baseline belongs to: `"y"` draws a horizontal
#'   rule at y = 0, `"x"` a vertical one at x = 0.
#' @return A ggplot2 layer.
#' @examples
#' library(ggplot2)
#' ggplot(gla_yearly[gla_yearly$series == "Variable A", ], aes(factor(year), average)) +
#'   geom_gla_col() +
#'   gla_zero_line() +
#'   theme_gla()
#' @export
gla_zero_line <- function(axis = c("y", "x")) {
  axis <- match.arg(axis)
  if (axis == "y") {
    ggplot2::layer(
      data = data.frame(yintercept = 0), mapping = ggplot2::aes(yintercept = .data$yintercept),
      stat = "identity", geom = GeomGlaHline, position = "identity",
      show.legend = FALSE, inherit.aes = FALSE, params = list(na.rm = TRUE)
    )
  } else {
    ggplot2::layer(
      data = data.frame(xintercept = 0), mapping = ggplot2::aes(xintercept = .data$xintercept),
      stat = "identity", geom = GeomGlaVline, position = "identity",
      show.legend = FALSE, inherit.aes = FALSE, params = list(na.rm = TRUE)
    )
  }
}

GeomGlaHline <- ggplot2::ggproto(
  "GeomGlaHline", ggplot2::GeomHline,
  default_aes = ggplot2::aes(
    colour = ggplot2::from_theme(ink), linewidth = ggplot2::from_theme(borderwidth),
    linetype = 1, alpha = NA
  )
)

GeomGlaVline <- ggplot2::ggproto(
  "GeomGlaVline", ggplot2::GeomVline,
  default_aes = ggplot2::aes(
    colour = ggplot2::from_theme(ink), linewidth = ggplot2::from_theme(borderwidth),
    linetype = 1, alpha = NA
  )
)

#' A labelled reference line
#'
#' A dashed 2px rule in `data-context` grey across the plot at a value,
#' with its label sitting on the line at the right edge, as the web line
#' charts draw a target or an average. Give `x` instead of `y` for a
#' vertical rule at a date or a value, labelled at the top, to its right.
#' A label the panel would cut off goes to the other side of its rule:
#' under a line at the very top, left of a rule at the right edge. A rule
#' outside the panel, on a chart zoomed with [ggplot2::coord_cartesian()],
#' has no label. Under
#' [ggplot2::coord_flip()] the labels follow their rules. The rule takes
#' its colour from `theme`, which follows [gla_mode()]: for a dark chart set
#' the mode, or pass `theme = "dark"` here as well as to [theme_gla()].
#'
#' @param y The value a horizontal line marks.
#' @param label Text for the line. `NULL` for none.
#' @param theme `"light"` or `"dark"`, to colour the rule. Defaults to the mode set by [gla_mode()].
#' @param x The value a vertical line marks, instead of `y`.
#' @return A list of ggplot2 layers.
#' @examples
#' library(ggplot2)
#' ggplot(gla_yearly, aes(year, average, colour = series)) +
#'   geom_gla_line() +
#'   gla_reference_line(30000, "Target") +
#'   gla_reference_line(x = 2020, label = "Pandemic") +
#'   scale_colour_gla() +
#'   theme_gla()
#' @export
gla_reference_line <- function(y = NULL, label = NULL, theme = gla_mode(), x = NULL) {
  theme <- match_mode(theme)
  if (is.null(y) == is.null(x)) stop("Give one of y or x", call. = FALSE)
  rule <- list(na.rm = TRUE, colour = unname(gla_token("data-context", theme)),
               linewidth = px(2), linetype = "42")
  if (!is.null(y)) {
    layers <- list(ggplot2::layer(
      data = data.frame(yintercept = y), mapping = ggplot2::aes(yintercept = .data$yintercept),
      stat = "identity", geom = GeomGlaHline, position = "identity",
      show.legend = FALSE, inherit.aes = FALSE, params = rule
    ))
    if (!is.null(label)) {
      layers <- c(layers, list(ggplot2::layer(
        data = data.frame(y = y, label = label),
        mapping = ggplot2::aes(y = .data$y, label = .data$label),
        stat = "identity", geom = GeomGlaEdgelabel, position = "identity",
        show.legend = FALSE, inherit.aes = FALSE, params = list(na.rm = TRUE)
      )))
    }
    return(layers)
  }
  layers <- list(ggplot2::layer(
    data = data.frame(xintercept = x), mapping = ggplot2::aes(xintercept = .data$xintercept),
    stat = "identity", geom = GeomGlaVline, position = "identity",
    show.legend = FALSE, inherit.aes = FALSE, params = rule
  ))
  if (!is.null(label)) {
    layers <- c(layers, list(ggplot2::layer(
      data = data.frame(x = x, label = label),
      mapping = ggplot2::aes(x = .data$x, label = .data$label),
      stat = "identity", geom = GeomGlaToplabel, position = "identity",
      show.legend = FALSE, inherit.aes = FALSE, params = list(na.rm = TRUE, fit = TRUE)
    )))
  }
  layers
}

# text at the right edge of the panel, just above its y
GeomGlaEdgelabel <- ggplot2::ggproto(
  "GeomGlaEdgelabel", ggplot2::GeomText,
  required_aes = c("y", "label"),
  default_aes = ggplot2::aes(
    colour = ggplot2::from_theme(ink), family = ggplot2::from_theme(family),
    size = ggplot2::from_theme(fontsize), alpha = NA, fontface = 1
  ),
  draw_panel = function(data, panel_params, coord, na.rm = FALSE) {
    data$x <- panel_params$x.range[2]
    data <- coord$transform(data, panel_params)
    # coord_flip() stands the rule upright, and its label goes where an
    # upright rule's does
    reference_label(data, if (inherits(coord, "CoordFlip")) "top" else "edge",
                    clip = !identical(coord$clip, "off"))
  }
)

# text at the top of the panel, just right of its x. `fit` moves a label
# the panel would cut off to the left of its x.
GeomGlaToplabel <- ggplot2::ggproto(
  "GeomGlaToplabel", ggplot2::GeomText,
  required_aes = c("x", "label"),
  default_aes = ggplot2::aes(
    colour = ggplot2::from_theme(ink), family = ggplot2::from_theme(family),
    size = ggplot2::from_theme(fontsize), alpha = NA, fontface = 1
  ),
  draw_panel = function(data, panel_params, coord, fit = FALSE, na.rm = FALSE) {
    data$y <- panel_params$y.range[2]
    data <- coord$transform(data, panel_params)
    reference_label(data, if (inherits(coord, "CoordFlip")) "edge" else "top", fit = fit,
                    clip = !identical(coord$clip, "off"))
  }
)

# the label of a rule, placed when the panel is drawn and its size is
# known: on the "edge" it sits at the right of the panel just above a level
# rule, at the "top" it sits at the top of the panel just right of an
# upright one. With `fit`, a label that would run out of the panel on its
# own side of the rule goes to the other side, where there is room for it.
# In a panel that clips, a rule outside it has no label.
reference_label <- function(data, side, fit = TRUE, clip = TRUE) {
  if (nrow(data) == 0) return(ggplot2::zeroGrob())
  grid::gTree(
    label = data$label, at = if (side == "edge") data$y else data$x, side = side, fit = fit,
    clip = clip,
    text_gp = grid::gpar(col = ggplot2::alpha(data$colour, data$alpha),
                         fontsize = data$size * ggplot2::.pt, fontfamily = data$family,
                         fontface = data$fontface),
    cl = "gla_reference_label"
  )
}

#' @exportS3Method grid::makeContent
makeContent.gla_reference_label <- function(x) {
  gap <- px_pt(4)
  edge <- x$side == "edge"
  measure <- if (edge) grid::grobHeight else grid::grobWidth
  convert <- if (edge) grid::convertHeight else grid::convertWidth
  size <- vapply(seq_along(x$label), function(i) {
    convert(measure(grid::textGrob(x$label[i], gp = x$text_gp[i])), "pt", valueOnly = TRUE)
  }, numeric(1))
  room <- convert(grid::unit(1, "npc"), "pt", valueOnly = TRUE)
  at <- x$at * room
  side <- reference_label_side(at, size, room, gap, fit = x$fit, clip = x$clip)
  keep <- which(side != "none")
  if (!length(keep)) return(grid::setChildren(x, grid::gList()))
  over <- (side == "before")[keep]
  beside <- grid::unit(at[keep] + ifelse(over, -gap, gap), "pt")
  along <- grid::unit(1, "npc") - grid::unit(gap, "pt")
  gp <- x$text_gp[keep]
  text <- if (edge) {
    grid::textGrob(x$label[keep], x = along, y = beside, hjust = 1, vjust = as.numeric(over),
                   gp = gp)
  } else {
    grid::textGrob(x$label[keep], x = beside, y = along, hjust = as.numeric(over), vjust = 1,
                   gp = gp)
  }
  grid::setChildren(x, grid::gList(text))
}

# which side of its rule each reference label takes. `at` is where the
# rule is along the panel and `size` the room the label needs there, both
# measured from the panel's start in the units of `room`, the panel's
# extent that way: its height for a level rule and its width for an upright
# one. `gap` is the space between the rule and its label. "after" is the
# label's own side, above a level rule and right of an upright one. With
# `fit`, a label that would run out of the panel there goes "before" the
# rule where that side has room for it. Where the panel clips (`clip`), a
# rule outside it has no label: "none".
reference_label_side <- function(at, size, room, gap = px_pt(4), fit = TRUE, clip = TRUE) {
  over <- fit & at + gap + size > room & at - gap - size >= 0
  over[is.na(over)] <- FALSE
  side <- ifelse(over, "before", "after")
  slack <- 1e-8 * room
  outside <- !is.na(at) & (at < -slack | at > room + slack)
  side[clip & outside] <- "none"
  side
}

#' A shaded range behind the data
#'
#' A `chart-label` wash at a tenth opacity between two values, the web
#' charts' annotation range: a recession, a forecast period, a target band.
#' Leave an end open with `-Inf` or `Inf`.
#'
#' @param xmin,xmax,ymin,ymax The extent of the range, in data units.
#' @param theme `"light"` or `"dark"`. Defaults to the mode set by [gla_mode()].
#' @return A ggplot2 layer.
#' @examples
#' library(ggplot2)
#' ggplot(gla_yearly, aes(year, average, colour = series)) +
#'   annotate_gla_range(xmin = 2020, xmax = 2021.5) +
#'   geom_gla_line() +
#'   scale_colour_gla() +
#'   theme_gla()
#' @export
annotate_gla_range <- function(xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf,
                               theme = gla_mode()) {
  theme <- match_mode(theme)
  ggplot2::annotate("rect", xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
                    fill = unname(gla_token("chart-label", theme)), alpha = 0.1, colour = NA)
}

#' Mark the projected period of a forecast
#'
#' The web charts set a forecast apart with a `data-context` wash from the
#' point the projection starts to the end of the data, a dashed rule at
#' that point, and the word "Projected" at the top. This draws those three;
#' the line itself goes dashed through `geom_gla_line(projected_from = )`.
#'
#' @param from The x value (a date on a date axis) where the projection
#'   starts.
#' @param to Where it ends. The default runs to the edge of the plot.
#' @param label Text at the top of the period. `NULL` for none.
#' @param theme `"light"` or `"dark"`. Defaults to the mode set by [gla_mode()].
#' @return A list of ggplot2 layers.
#' @examples
#' library(ggplot2)
#' ggplot(gla_yearly, aes(year, average, colour = series)) +
#'   annotate_gla_projection(from = 2022) +
#'   geom_gla_line(projected_from = 2022) +
#'   scale_colour_gla() +
#'   theme_gla()
#' @export
annotate_gla_projection <- function(from, to = Inf, label = "Projected \u2192",
                                    theme = gla_mode()) {
  theme <- match_mode(theme)
  context <- unname(gla_token("data-context", theme))
  if (inherits(from, c("Date", "POSIXct")) && !inherits(to, class(from)[1])) {
    # an open end on a date axis, without the scale having to convert it
    to <- structure(as.numeric(to), class = class(from), tzone = attr(from, "tzone"))
  }
  layers <- list(
    ggplot2::annotate("rect", xmin = from, xmax = to, ymin = -Inf, ymax = Inf,
                      fill = context, alpha = 0.1, colour = NA),
    ggplot2::layer(
      data = data.frame(xintercept = from), mapping = ggplot2::aes(xintercept = .data$xintercept),
      stat = "identity", geom = GeomGlaVline, position = "identity",
      show.legend = FALSE, inherit.aes = FALSE,
      params = list(na.rm = TRUE, colour = context, linewidth = px(1.5), linetype = "42",
                    alpha = 0.6)
    )
  )
  if (!is.null(label)) {
    layers <- c(layers, list(ggplot2::layer(
      data = data.frame(x = from, label = label),
      mapping = ggplot2::aes(x = .data$x, label = .data$label),
      stat = "identity", geom = GeomGlaToplabel, position = "identity",
      show.legend = FALSE, inherit.aes = FALSE,
      params = list(na.rm = TRUE, colour = context, size = px_pt(11) / ggplot2::.pt)
    )))
  }
  layers
}

# ── maps ────────────────────────────────────────────────────────────────────

#' Boundaries in the house style
#'
#' [ggplot2::geom_sf()] with the design system's defaults: a `data-empty`
#' fill, a 1px `chart-surface` edge between areas, and no graticule. Map
#' `fill` and add [scale_fill_gla_b()] for a choropleth. Needs the sf
#' package.
#'
#' Map `label` to the column that names each area and [gla_plotly()] heads
#' the area's hover label with it. A column called `name`, as
#' [gla_boroughs] has, is found without being mapped. Map `text` to write
#' the whole hover label yourself, with `gla_plotly(tooltip = "text")`. The
#' static chart ignores both.
#'
#' @inheritParams ggplot2::geom_sf
#' @param theme `"light"` or `"dark"`. Defaults to the mode set by [gla_mode()].
#' @param ... Other arguments passed to [ggplot2::geom_sf()].
#' @return A list of a ggplot2 layer and a coord.
#' @examples
#' library(ggplot2)
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   ggplot(gla_boroughs) + geom_gla_sf() + theme_gla_map()
#' }
#' @export
geom_gla_sf <- function(mapping = ggplot2::aes(), data = NULL, ..., theme = gla_mode(),
                        na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
  theme <- match_mode(theme)
  dots <- list(...)
  names(dots) <- ggplot2::standardise_aes_names(names(dots))
  # the house fill, edge and width are the geom's defaults, not fixed on
  # the layer, so a mapping of the plot's as well as the layer's wins
  geom <- ggplot2::ggproto(NULL, GeomGlaSf, house = list(
    fill = unname(gla_token("data-empty", theme)),
    colour = unname(gla_token("chart-surface", theme)), linewidth = px(1)
  ))
  # geom_sf() has no label or text aesthetic and would warn of one; they are
  # set on the layer afterwards, where gla_plotly() finds them
  hover <- mapping[intersect(names(mapping), c("label", "text"))]
  mapping[names(hover)] <- NULL
  layer <- ggplot2::layer_sf(
    geom = geom, data = data, mapping = mapping, stat = "sf", position = "identity",
    show.legend = show.legend, inherit.aes = inherit.aes,
    params = c(list(na.rm = na.rm), Filter(Negate(is.null), dots))
  )
  for (aes in names(hover)) layer$mapping[[aes]] <- hover[[aes]]
  # the coord is a default, as geom_sf()'s is, so a second layer of
  # boundaries or a coord_sf() of the caller's replaces it without a message
  list(layer, ggplot2::coord_sf(datum = NULL, default = TRUE))
}

# geom_sf() with the house fill, edge and width as defaults: each is used
# where the data does not map it and the caller did not fix it
GeomGlaSf <- ggplot2::ggproto(
  "GeomGlaSf", ggplot2::GeomSf,
  house = list(),
  use_defaults = function(self, data, params = list(), modifiers = ggplot2::aes(),
                          default_aes = NULL, theme = NULL, ...) {
    unset <- setdiff(names(self$house), c(names(data), names(params)))
    params[unset] <- self$house[unset]
    ggplot2::ggproto_parent(ggplot2::GeomSf, self)$use_defaults(
      data, params, modifiers, default_aes = default_aes, theme = theme, ...
    )
  }
)
