# gglaplot's plotly helpers, on the tokens and the chart type roles, and
# the conversions that let plotly::ggplotly() draw the house marks. plotly
# is a suggested package: these need it installed, nothing else does.

#' Style a plotly chart in the house style
#'
#' gglaplot's helpers for a plotly chart, kept for the scripts that use
#' them. `ggla_plotly_settings()` applies all three: `ggla_plotly_layout()`
#' sets the surface, the type and the axes from the tokens and the chart
#' roles, `ggla_plotly_style()` the hover label, and `ggla_plotly_config()`
#' hides the mode bar. The arguments are gglaplot's. Interactive charts on
#' a GLA site belong to the visualisation team's web components; this is
#' for a notebook or a one-off.
#'
#' `plotly::ggplotly()` also understands the `geom_gla_*()` marks, so a
#' ggplot made here converts.
#'
#' @param plot A plotly object, from `plotly::plot_ly()` or
#'   `plotly::ggplotly()`.
#' @param gla_theme `"default"` or `"inverse"`.
#' @param x_axis_title,y_axis_title Show the axis titles. The titles of a
#'   faceted chart's axes, which `plotly::ggplotly()` draws as annotations,
#'   are kept unless `FALSE` is given.
#' @param xgridlines Draw gridlines on the x axis as well.
#' @param legend Show the legend, at the top left.
#' @param base_size The tick size in pixels.
#' @param annotations One annotation as a list, or a list of them, passed
#'   to `plotly::layout(annotations = )` with the house defaults filled in.
#' @param ... Passed to `plotly::layout()`, `plotly::style()` or
#'   `plotly::config()`.
#' @return The plotly object.
#' @examples
#' if (requireNamespace("plotly", quietly = TRUE)) {
#'   library(ggplot2)
#'   p <- ggplot(gla_yearly, aes(year, average, colour = series)) +
#'     geom_gla_line() +
#'     scale_colour_gla() +
#'     theme_gla()
#'   ggla_plotly_settings(plotly::ggplotly(p))
#' }
#' @name ggla_plotly
NULL

#' @rdname ggla_plotly
#' @export
ggla_plotly_settings <- function(plot, gla_theme = "default", x_axis_title = FALSE,
                                 y_axis_title = FALSE, xgridlines = FALSE, legend = TRUE,
                                 base_size = 14, ...) {
  # an axis title argument is passed on only when it was given: left out,
  # it keeps the axis titles of a faceted chart
  args <- list(plot, gla_theme = gla_theme, xgridlines = xgridlines, legend = legend,
               base_size = base_size, ...)
  if (!missing(x_axis_title)) args$x_axis_title <- x_axis_title
  if (!missing(y_axis_title)) args$y_axis_title <- y_axis_title
  plot <- do.call(ggla_plotly_layout, args)
  plot <- ggla_plotly_style(plot, gla_theme = gla_theme, base_size = base_size)
  ggla_plotly_config(plot)
}

#' @rdname ggla_plotly
#' @export
ggla_plotly_layout <- function(plot, gla_theme = "default", x_axis_title = FALSE,
                               y_axis_title = FALSE, xgridlines = FALSE, legend = TRUE,
                               base_size = 14, annotations = NULL, ...) {
  rlang::check_installed("plotly", "for the plotly helpers")
  asked <- c(x = !missing(x_axis_title), y = !missing(y_axis_title))
  theme <- compat_theme(gla_theme)
  ct <- chart_tokens(theme)
  roles <- gla_type()
  size <- function(role) base_size * roles[[role]]$size / roles$tick$size
  family <- "Inter, Arial, sans-serif"
  font <- function(colour, role) {
    list(color = colour, family = family, size = size(role),
         weight = css_weight(roles[[role]]$weight))
  }
  axis <- function(gridlines) {
    list(
      automargin = TRUE, ticks = "", showticklabels = TRUE, tickfont = font(ct$label_muted, "tick"),
      tickangle = 0, showline = !gridlines, linecolor = ct$axis, linewidth = 1,
      showgrid = gridlines, gridcolor = ct$grid, gridwidth = 1, zeroline = FALSE,
      title = list(font = font(ct$text_muted, "axis_title"))
    )
  }
  has_title <- !is.null(plot$x$layout$title$text)
  plot <- plotly::layout(
    plot,
    margin = list(t = if (has_title) 4 * size("title") else 16, r = 16, b = 16, l = 16, pad = 0),
    plot_bgcolor = ct$surface, paper_bgcolor = ct$surface,
    font = font(ct$text, "tick"),
    title = list(font = font(ct$text, "title"), x = 0, xref = "container", xanchor = "left"),
    legend = list(bgcolor = ct$surface, bordercolor = "transparent", borderwidth = 0,
                  x = 0, y = 1, orientation = "h", xanchor = "left", yanchor = "bottom",
                  font = font(ct$label, "label")),
    showlegend = legend
  )
  # every axis the chart has: a faceted chart from ggplotly() has one for
  # each column and row of panels, and its strips and axis titles are
  # annotations
  axes <- union(c("xaxis", "yaxis"), grep("^[xy]axis", names(plot$x$layout), value = TRUE))
  for (key in axes) {
    across <- startsWith(key, "x")
    style <- axis(if (across) xgridlines else TRUE)
    # a NULL kept in the list is what takes the text off as the layout is built
    if (!(if (across) x_axis_title else y_axis_title)) style$title["text"] <- list(NULL)
    plot <- do.call(plotly::layout, c(list(plot), stats::setNames(list(style), key)))
  }
  shown <- lapply(plot$x$layout$annotations, function(a) {
    if (!identical(a$xref, "paper") || !identical(a$yref, "paper")) return(a)
    if (!identical(a$annotationType, "axis")) {
      a$font <- font(ct$text, "label")
      return(a)
    }
    # an axis title, which stays unless the caller turned the titles off
    upright <- is.null(a$textangle) || a$textangle == 0
    off <- !(if (upright) x_axis_title else y_axis_title)
    if (off && asked[[if (upright) "x" else "y"]]) return(NULL)
    a$font <- font(ct$text_muted, "axis_title")
    a
  })
  plot$x$layout$annotations <- Filter(Negate(is.null), shown)
  if (!is.null(annotations)) {
    defaults <- list(arrowhead = 0, showarrow = TRUE, arrowcolor = ct$label, arrowwidth = 1,
                     bgcolor = ct$surface, bordercolor = ct$surface, borderpad = 0, borderwidth = 0)
    if (!is.null(names(annotations))) annotations <- list(annotations)
    annotations <- lapply(annotations, function(a) {
      a <- utils::modifyList(defaults, a)
      a$font <- utils::modifyList(font(ct$label, "label"), a$font %||% list())
      a
    })
    plot <- plotly::layout(plot, annotations = annotations)
  }
  plotly::layout(plot, ...)
}

#' @rdname ggla_plotly
#' @export
ggla_plotly_style <- function(plot, gla_theme = "default", base_size = 14, ...) {
  rlang::check_installed("plotly", "for the plotly helpers")
  ct <- chart_tokens(compat_theme(gla_theme))
  plotly::style(
    plot,
    hoverlabel = list(bgcolor = ct$text, bordercolor = ct$text,
                      font = list(family = "Inter, Arial, sans-serif", color = ct$surface,
                                  size = base_size)),
    ...
  )
}

#' @rdname ggla_plotly
#' @export
ggla_plotly_config <- function(plot, ...) {
  rlang::check_installed("plotly", "for the plotly helpers")
  plotly::config(plot, displayModeBar = FALSE, ...)
}

# plotly::ggplotly() converts a layer by the class of its geom. The house
# marks are the base geoms with different defaults, so each converts as its
# parent: the class is swapped and plotly's own method for the parent runs.
as_basic <- function(parent) {
  function(data, prestats_data, layout, params, p, ...) {
    class(data) <- c(parent, class(data)[-1])
    plotly::to_basic(data, prestats_data, layout, params, p, ...)
  }
}

# a forecast line is solid to the projected point and dashed from it: the
# projected part becomes its own group in the projected line style, which
# plotly draws as a second trace
#' @exportS3Method plotly::to_basic
to_basic.GeomGlaLine <- function(data, prestats_data, layout, params, p, ...) {
  as_line <- function(d) {
    class(d) <- c("GeomLine", class(data)[-1])
    plotly::to_basic(d, prestats_data, layout, params, p, ...)
  }
  from <- params$projected_from
  if (is.null(from) || !"x" %in% names(data)) return(as_line(data))
  parts <- split_projected(data, projected_x(from, layout$panel_params[[1]], layout$coord))
  actual <- parts$actual
  projected <- parts$projected
  if (nrow(projected) < 2) return(as_line(data))
  projected$linetype <- "twodash"
  # two basic layers, so plotly draws two traces rather than one line
  # with a dash pattern per point
  list(as_line(actual), as_line(projected))
}
#' @exportS3Method plotly::to_basic
to_basic.GeomGlaSf <- as_basic("GeomSf")
#' @exportS3Method plotly::to_basic
to_basic.GeomGlaDot <- as_basic("GeomPoint")
# a hollow marker converts as a point, under a class of its own so its
# edge is then set at the width the static chart draws: ggplot2 draws a
# point's stroke at half its millimetres and ggplotly() at all of them
#' @exportS3Method plotly::to_basic
to_basic.GeomGlaMarker <- function(data, prestats_data, layout, params, p, ...) {
  class(data) <- c("GeomPoint", class(data)[-1])
  out <- plotly::to_basic(data, prestats_data, layout, params, p, ...)
  class(out) <- c("GlaMarkerBasic", class(out))
  out
}
#' @exportS3Method plotly::geom2trace
geom2trace.GlaMarkerBasic <- function(data, params, p) {
  trace <- NextMethod()
  edge <- trace$marker$line$width
  if (is.numeric(edge)) trace$marker$line$width <- edge / 2
  trace
}
#' @exportS3Method plotly::to_basic
to_basic.GeomGlaBar <- as_basic("GeomBar")
#' @exportS3Method plotly::to_basic
to_basic.GeomGlaArea <- as_basic("GeomArea")
# a paired dot plot's connector converts as a segment in the context colour
# the layer was given, which the static chart sets as the panel is drawn
#' @exportS3Method plotly::to_basic
to_basic.GeomGlaConnector <- function(data, prestats_data, layout, params, p, ...) {
  if (!is.null(params$context) && nrow(data)) data$colour <- params$context
  class(data) <- c("GeomSegment", class(data)[-1])
  plotly::to_basic(data, prestats_data, layout, params, p, ...)
}
# gla_plotly() draws the connectors itself, as arrows that stop short of
# the markers, and converts the layer under this class to leave it off
#' @exportS3Method plotly::to_basic
to_basic.GeomGlaArrowed <- as_basic("GeomBlank")
#' @exportS3Method plotly::to_basic
to_basic.GeomGlaTreemap <- as_basic("GeomRect")
# a treemap's labels are placed as the tiles are drawn, which ggplotly()
# never runs, so they are placed here the same way
#' @exportS3Method plotly::to_basic
to_basic.GeomGlaTreemapLabel <- function(data, prestats_data, layout, params, p, ...) {
  data <- treemap_labels(data, params$label_position %||% "centre", params$min_label %||% 0.02)
  class(data) <- c(if (nrow(data)) "GeomText" else "GeomBlank", class(data)[-1])
  plotly::to_basic(data, prestats_data, layout, params, p, ...)
}
# a text layer converts as geom_text() does, under a class of its own so
# each of its traces is then set from its own rows: its side of the point,
# its stand off and its face (text_trace)
#' @exportS3Method plotly::to_basic
to_basic.GeomGlaText <- function(data, prestats_data, layout, params, p, ...) {
  class(data) <- c("GeomText", class(data)[-1])
  out <- plotly::to_basic(data, prestats_data, layout, params, p, ...)
  class(out) <- c("GlaTextBasic", class(out))
  out
}
#' @exportS3Method plotly::geom2trace
geom2trace.GlaTextBasic <- function(data, params, p) {
  text_trace(NextMethod(), data)
}
# under gla_plotly() a text layer on the chart's data converts the same
# way and then carries its values to the hover label (text_values)
#' @exportS3Method plotly::to_basic
to_basic.GeomGlaTextData <- function(data, prestats_data, layout, params, p, ...) {
  class(data) <- c("GeomGlaText", class(data)[-1])
  out <- plotly::to_basic(data, prestats_data, layout, params, p, ...)
  class(out) <- c("GlaTextData", class(out))
  out
}
#' @exportS3Method plotly::geom2trace
geom2trace.GlaTextData <- function(data, params, p) {
  text_values(NextMethod(), data, params)
}
# an end label is placed by gla_plotly() as an annotation, off its point
# and dodged from its neighbours; on its own ggplotly() leaves it off
#' @exportS3Method plotly::to_basic
to_basic.GeomGlaEndlabel <- as_basic("GeomBlank")
#' @exportS3Method plotly::to_basic
to_basic.GeomGLAAnnotate <- as_basic("GeomText")
#' @exportS3Method plotly::to_basic
to_basic.GeomGlaHline <- as_basic("GeomHline")
#' @exportS3Method plotly::to_basic
to_basic.GeomGlaVline <- as_basic("GeomVline")
# the labels on a reference line sit at the panel edge, which a plotly
# trace has no position for; the line converts and gla_plotly() places the
# label as an annotation
#' @exportS3Method plotly::to_basic
to_basic.GeomGlaEdgelabel <- as_basic("GeomBlank")
#' @exportS3Method plotly::to_basic
to_basic.GeomGlaToplabel <- as_basic("GeomBlank")
