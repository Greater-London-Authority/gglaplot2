#' A paired dot plot
#'
#' Two values for each category, one marker each, joined by an arrow from
#' the first to the second: the web charts' paired dot plot, for a measure
#' at two dates across boroughs or groups. Categories go on `y`, values on
#' `x` and the two dates on `colour`, with the data long, one row per
#' category and date. With the categories on `x` and the values on `y` the
#' chart stands upright and the arrows run up and down. The arrow runs from
#' the first level of the colour scale to the second, in `data-context`,
#' and stops short of the markers. A category with only one of the two
#' values gets its marker and no arrow, and one with more than two has its
#' arrow from the first level's value to the last's, past the markers
#' between.
#'
#' To order the categories by their second value, as the web chart does,
#' reorder the factor: `y = reorder(area, value, FUN = last)`, or compute
#' the order from the data first. `gla_zero_line("x")` adds the zero rule
#' when the values cross it.
#'
#' @inheritParams ggplot2::layer
#' @param ... Other arguments passed on to [ggplot2::layer()], such as a
#'   fixed `size` for the markers.
#' @param theme `"light"` or `"dark"`, for the arrow's colour. Defaults to
#'   the mode set by [gla_mode()].
#' @param arrow Whether the connector ends in an arrowhead. `FALSE` draws a
#'   plain line.
#' @param inset How far the connector stops short of each marker, in CSS
#'   pixels.
#' @param na.rm Whether to drop missing values silently.
#' @return A list of two layers, the connectors and the markers.
#' @examples
#' library(ggplot2)
#' d <- gla_yearly[gla_yearly$year %in% c(2015, 2024), ]
#' d$year <- factor(d$year)
#' ggplot(d, aes(average, reorder(series, average), colour = year)) +
#'   geom_gla_paired() +
#'   scale_colour_gla() +
#'   gla_labs(title = "Every variable fell", subtitle = "Yearly average, 2015 and 2024",
#'            x = NULL, y = NULL) +
#'   theme_gla(gridlines = "x")
#' @export
geom_gla_paired <- function(mapping = NULL, data = NULL, ..., theme = gla_mode(),
                            arrow = TRUE, inset = 7, na.rm = FALSE, show.legend = NA,
                            inherit.aes = TRUE) {
  theme <- match_mode(theme)
  head <- if (isTRUE(arrow)) {
    grid::arrow(angle = 28, length = grid::unit(px_pt(15), "pt"), type = "open")
  }
  list(
    ggplot2::layer(
      data = data, mapping = mapping, stat = StatGlaPaired, geom = GeomGlaConnector,
      position = "identity", show.legend = FALSE, inherit.aes = inherit.aes,
      # a missing value is a category with no arrow, which the markers'
      # layer reports; said once is enough
      params = list(na.rm = TRUE, arrow = head, inset = px_pt(inset),
                    context = unname(gla_token("data-context", theme)))
    ),
    ggplot2::layer(
      data = data, mapping = mapping, stat = "identity", geom = GeomGlaMarker,
      position = "identity", show.legend = show.legend, inherit.aes = inherit.aes,
      params = list(na.rm = na.rm, ...)
    )
  )
}

#' @rdname geom_gla_paired
#' @format NULL
#' @usage NULL
#' @export
StatGlaPaired <- ggplot2::ggproto(
  "StatGlaPaired", ggplot2::Stat,
  required_aes = c("x", "y", "colour"),
  # one segment per category, from the value at the first colour level to
  # the value at the last; a category without two values is left out. The
  # categories are on y, or on x where that is the discrete axis and y is
  # not.
  compute_panel = function(data, scales) {
    if (!is.null(scales$colour) && scales$colour$is_discrete()) {
      levels <- scales$colour$get_limits()
      rank <- match(as.character(data$colour), levels)
    } else {
      rank <- data$colour
    }
    upright <- isTRUE(scales$x$is_discrete()) && !isTRUE(scales$y$is_discrete())
    category <- if (upright) "x" else "y"
    value <- if (upright) "y" else "x"
    data <- data[order(data[[category]], rank), , drop = FALSE]
    pieces <- split(data, data[[category]])
    rows <- lapply(pieces, function(d) {
      d <- d[!is.na(d[[value]]), , drop = FALSE]
      if (nrow(d) < 2) return(NULL)
      last <- nrow(d)
      data.frame(x = d$x[1], xend = d$x[last], y = d$y[1], yend = d$y[last],
                 PANEL = d$PANEL[1], group = -1L)
    })
    out <- do.call(rbind, rows)
    if (is.null(out)) return(data.frame())
    out
  }
)

#' @rdname geom_gla_paired
#' @format NULL
#' @usage NULL
#' @export
GeomGlaConnector <- ggplot2::ggproto(
  "GeomGlaConnector", ggplot2::GeomSegment,
  default_aes = ggplot2::aes(
    colour = ggplot2::from_theme(ink), linewidth = ggplot2::from_theme(borderwidth),
    linetype = 1, alpha = NA
  ),
  # ggplot2's segment, shortened at both ends by the inset so the arrow
  # does not run into the markers, in the context colour the layer was
  # given (a constant colour on the layer would hide the mapped colour
  # the stat pairs by)
  draw_panel = function(self, data, panel_params, coord, arrow = NULL, inset = 0,
                        context = NULL, lineend = "butt", linejoin = "round",
                        na.rm = FALSE) {
    data <- ggplot2::remove_missing(data, na.rm = na.rm,
                                    c("x", "y", "xend", "yend", "linetype", "linewidth"),
                                    name = "geom_gla_paired")
    if (nrow(data) == 0) return(ggplot2::zeroGrob())
    coords <- coord$transform(data, panel_params)
    if (!is.null(context)) coords$colour <- context
    coords$colour <- scales::alpha(coords$colour, coords$alpha)
    # how far apart the markers are is known only when the panel is drawn
    grid::gTree(coords = coords, inset = inset, arrow = arrow, lineend = lineend,
                linejoin = linejoin, cl = "gla_connector")
  }
)

# the connectors once the panel's size is known: each stops the inset
# short of both markers, along its own direction, so it holds on an upright
# chart and under coord_flip(). A pair closer than twice the inset, or
# level, has none, since what is left would point the wrong way or nowhere.
#' @exportS3Method grid::makeContent
makeContent.gla_connector <- function(x) {
  d <- x$coords
  width <- grid::convertWidth(grid::unit(1, "npc"), "pt", valueOnly = TRUE)
  height <- grid::convertHeight(grid::unit(1, "npc"), "pt", valueOnly = TRUE)
  across <- (d$xend - d$x) * width
  up <- (d$yend - d$y) * height
  length <- sqrt(across^2 + up^2)
  room <- length > 2 * x$inset
  d <- d[room, , drop = FALSE]
  if (!nrow(d)) return(grid::setChildren(x, grid::gList()))
  across <- grid::unit(x$inset * (across / length)[room], "pt")
  up <- grid::unit(x$inset * (up / length)[room], "pt")
  segments <- grid::segmentsGrob(
    grid::unit(d$x, "npc") + across, grid::unit(d$y, "npc") + up,
    grid::unit(d$xend, "npc") - across, grid::unit(d$yend, "npc") - up,
    gp = grid::gpar(col = d$colour, fill = d$colour, lwd = d$linewidth * ggplot2::.pt,
                    lty = d$linetype, lineend = x$lineend, linejoin = x$linejoin),
    arrow = x$arrow
  )
  grid::setChildren(x, grid::gList(segments))
}
