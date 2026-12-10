#' An interactive chart from a ggplot, with the chrome plotly drops
#'
#' [plotly::ggplotly()] converts a chart drawn here, but leaves three things
#' behind: the eyebrow above the title, the `Source:`, `Note:` and `Base:`
#' lines of the footer, and the legend of a stepped scale, which it draws as
#' polygons with no key at all. `gla_plotly()` converts the chart and puts
#' them back: the eyebrow and title as the plot title, the footer as an
#' annotation under the plot with its labels in bold, and the stepped
#' scale's bins as a legend, highest bin first, labelled with the ranges
#' [guide_gla_bins()] shows. The surface, type and hover label come from
#' the tokens as [ggla_plotly_settings()] sets them.
#'
#' The hover label is written in the chart's own words. A point reads its
#' series and each axis's title and value, formatted by that axis's scale:
#' a scale with `labels` of its own is given the value as it is, and one
#' with none writes a plain number. An area reads the same at each of its
#' points along its top edge, as a line would, with the series' own value
#' where the areas are stacked.
#' An area of a map drawn with [geom_gla_sf()] reads its name and its
#' value, formatted by the fill scale's `labels`, anywhere inside its
#' boundary. The name is the layer's `label` aesthetic or, without one, a
#' `name` column in the data. To write the label yourself, map a `text`
#' aesthetic and pass `tooltip = "text"`; any `tooltip` other than `"all"`
#' is ggplotly()'s, written from the aesthetics it names.
#'
#' The labels of [geom_gla_text()] keep where they were put and how they
#' were set. plotly centres text on its point, so `hjust` and `vjust`
#' become the side of the point the text sits on, a text pushed clear of
#' its point (a justification below 0 or above 1) stands off from it by
#' about as much, and a bold or italic `fontface` is kept. A label of the
#' chart's data that is on its point hovers as a point does, with its own
#' value where a stack, a dodge or a nudge moved it, and one that stands off
#' leaves the pointer to the mark it labels. An annotation (`annotate()`, or
#' a layer given a data frame of its own) and a plain [ggplot2::geom_text()]
#' keep the label [plotly::ggplotly()] gives them.
#'
#' The title block, the legend, the strips of a facet, the axes and the
#' footer each have their own room above or below the plot. plotly places
#' a legend by a share of the plot's height, so a legend with something
#' between it and the plot (an axis under a legend along the bottom, the
#' strips of a facet under one along the top) is placed for the `height`
#' passed on to [plotly::ggplotly()]. Without one it is placed for the
#' height of the Shiny output the chart is made in (as that output is when
#' the chart is made, so a chart whose output is then resized is not put
#' right until it is made again) or of the knitr chunk, and anywhere else,
#' where only the browser knows the height, for 440 pixels. The room is for
#' a legend of one row. The labels of [geom_gla_endlabel()] are pushed
#' apart by their own height at that height too, so in a viewer pane or a
#' browser window much shorter than 440 pixels they can still overlap
#' unless a `height` is given.
#'
#' The labels the saved chart places as it is drawn are placed the same
#' way. A label of [geom_gla_endlabel()] is left out where the panel clips
#' its point, the labels close up where there are more than the panel has
#' room for, and under [ggplot2::coord_flip()] they sit above the ends of
#' their lines and are pushed apart sideways. The label of
#' [gla_reference_line()] goes to the other side of its rule where it would
#' run out of the panel, and a rule outside the panel has none. A label of
#' [geom_gla_treemap()] that does not fit its tile is left out. Whether a
#' label fits is worked out in pixels, from its width in Inter and the
#' size of the chart: the `width` and `height` passed on to
#' [plotly::ggplotly()], or those of the Shiny output or the knitr chunk,
#' or 880 by 440 pixels. A chart shown much narrower than that can still
#' cut a label off or keep one its tile is too small for.
#'
#' Interactive charts on a GLA site belong to the visualisation team's web
#' components; this is for a notebook, a Shiny app or a one-off.
#'
#' @param plot A ggplot.
#' @param theme `"light"` or `"dark"`, for the surface and the type. By
#'   default the chart's own theme decides: a chart drawn with
#'   `theme_gla(theme = "dark")` converts to a dark surface and one drawn
#'   with `theme_gla(theme = "light")` to a light one, whatever [gla_mode()]
#'   is when it is converted. The marks keep the colours they were drawn in.
#' @param tooltip Passed to [plotly::ggplotly()].
#' @param ... Passed to [plotly::ggplotly()].
#' @return A plotly object.
#' @examples
#' if (requireNamespace("plotly", quietly = TRUE) && requireNamespace("sf", quietly = TRUE)) {
#'   library(ggplot2)
#'   b <- gla_boroughs
#'   b$change <- seq(-6, 4, length.out = nrow(b))
#'   p <- ggplot(b) +
#'     geom_gla_sf(aes(fill = change)) +
#'     scale_fill_gla_b("diverging", steps = 3, labels = label_gla_percent(scale = 1),
#'                      name = NULL) +
#'     gla_labs(eyebrow = "Synthetic data", title = "Change by borough",
#'              subtitle = "Percentage points", source = "Demo") +
#'     theme_gla_map()
#'   gla_plotly(p)
#' }
#' @export
gla_plotly <- function(plot, theme = NULL, tooltip = "all", ...) {
  rlang::check_installed("plotly", "for interactive charts")
  built <- ggplot2::ggplot_build(plot)
  plot_theme <- built$plot$theme
  if (is.null(theme)) {
    # the chart's own surface says which theme it was drawn in, light as
    # much as dark: its marks are in that theme's colours, and the mode in
    # force when it is converted may be the other. A chart on neither
    # surface takes the mode.
    fill <- plot_theme$plot.background$fill
    surfaces <- c(light = chart_tokens("light")$surface, dark = chart_tokens("dark")$surface)
    own <- if (is.character(fill) && length(fill) == 1) match(tolower(fill), surfaces) else NA
    theme <- if (is.na(own)) gla_mode() else names(surfaces)[own]
  }
  theme <- match_mode(theme)
  ct <- chart_tokens(theme)
  labels <- plot$labels
  baked <- plotly_area_text(plotly_bake_defaults(plot, plot_theme), built, tooltip)
  out <- plotly::ggplotly(baked, tooltip = tooltip, ...)
  out <- ggla_plotly_style(out, gla_theme = if (theme == "dark") "inverse" else "default")
  out <- ggla_plotly_config(out)
  out$x$layout <- plotly_layout(out$x$layout, plot, plot_theme, ct, built)
  out$x$data <- plotly_traces(out$x$data, out$x$layout, ct)
  out$x$data <- plotly_series_names(out$x$data, built)
  out <- plotly_edge_labels(out, built, ct)
  out <- plotly_connectors(out, built)
  out$x$data <- plotly_treemap_labels(out$x$data, built)
  out$x$data <- plotly_hover(out$x$data, built, tooltip)
  out$x$data <- plotly_quiet(out$x$data, built)
  out <- plotly_bin_legend(out, built, ct)
  out <- plotly_chrome(out, labels, ct)
  out$x$data <- plotly_treemap_fit(out$x$data, out$x$layout, built)
  out$x$layout <- plotly_rule_labels(out$x$layout)
  out$x$layout <- plotly_dodge(out$x$layout)
  out
}

plotly_family <- "Inter, Arial, sans-serif"

# a plotly font for a chart role: its size and, unless given, its weight
plotly_font <- function(colour, role, weight = NULL) {
  r <- gla_type()[[role]]
  list(color = colour, family = plotly_family, size = r$size,
       weight = weight %||% css_weight(r$weight))
}

# the CSS number for a weight name
css_weight <- function(name) {
  c(regular = 400, medium = 500, semibold = 600, bold = 700)[[name]]
}

# ggplotly() builds each layer again without the plot's theme, so a mark
# whose colour, width or line pattern comes from the theme (every house
# mark with nothing mapped) gets ggplot2's old defaults. This resolves those
# defaults through the theme and sets them on a copy of each layer as fixed
# aesthetics, which the rebuild keeps. The dashed patterns are given as
# names plotly understands.
plotly_bake_defaults <- function(plot, theme) {
  baked <- c("colour", "fill", "linewidth", "linetype", "alpha", "size", "shape",
             "stroke", "hjust", "vjust", "family", "fontface")
  layers <- lapply(plot$layers, function(layer) {
    # a new name for the copy: ggproto keeps its parent by reference, so
    # rebinding `layer` would make the copy its own parent
    copy <- ggplot2::ggproto(NULL, layer)
    # the connectors of a paired dot plot are drawn as arrows afterwards
    # (plotly_connectors), so the layer converts to nothing
    if (inherits(layer$geom, "GeomGlaConnector")) {
      copy$geom <- ggplot2::ggproto("GeomGlaArrowed", layer$geom)
      return(copy)
    }
    defaults <- tryCatch(layer$geom$use_defaults(data.frame(), theme = theme),
                         error = function(e) NULL)
    if (is.null(defaults) || nrow(defaults) != 1) return(copy)
    taken <- c(names(layer$mapping), names(layer$aes_params),
               if (isTRUE(layer$inherit.aes)) names(plot$mapping))
    for (aes in setdiff(intersect(names(defaults), baked), taken)) {
      value <- defaults[[aes]]
      if (length(value) != 1 || is.na(value)) next
      if (aes == "linetype") value <- plotly_linetype(value)
      copy$aes_params[[aes]] <- value
    }
    if (!is.null(copy$aes_params$linetype)) {
      copy$aes_params$linetype <- plotly_linetype(copy$aes_params$linetype)
    }
    # a text layer that labels the chart's data converts under a class of
    # its own, so its hover label can be written in the chart's words
    # (plotly_hover); an annotation keeps the label ggplotly() gives it
    if (plotly_labels_data(layer, plot)) {
      copy$geom <- ggplot2::ggproto("GeomGlaTextData", layer$geom)
    }
    copy
  })
  plot@layers <- layers
  plot
}

# whether a layer is geom_gla_text() labelling the chart's data: it draws
# the plot's data or the data another mark draws, not a data frame of its
# own (an annotation), and its values can be read back, which they cannot
# where a stat worked them out and a position then moved them
plotly_labels_data <- function(layer, plot) {
  if (!identical(class(layer$geom)[1], "GeomGlaText")) return(FALSE)
  still <- inherits(layer$position, "PositionIdentity")
  kept <- inherits(layer$stat, c("StatIdentity", "StatGlaEnd"))
  if (!still && !kept) return(FALSE)
  data <- layer$data
  if (inherits(data, "waiver") || is.function(data)) return(TRUE)
  marks <- Filter(function(other) !inherits(other$geom, "GeomText"), plot$layers)
  shared <- c(list(plot$data), lapply(marks, function(other) other$data))
  any(vapply(shared, identical, logical(1), data))
}

# the house dash patterns and the names ggplotly carries them under; the
# traces get the pattern back in pixels (plotly_traces)
plotly_dashes <- c(dashed = "22", dotted = "12", dotdash = "4212", twodash = "32",
                   longdash = "42")
plotly_dash_names <- c(dash = "dashed", dot = "dotted", dashdot = "dotdash",
                       longdashdot = "twodash", longdash = "longdash")

plotly_linetype <- function(x) {
  if (is.numeric(x) || !grepl("^[0-9a-fA-F]{2,8}$", x)) return(x)
  known <- names(plotly_dashes)[match(x, plotly_dashes)]
  if (!is.na(known)) return(known)
  on <- strtoi(substr(x, 1, 1), 16L)
  off <- strtoi(substr(x, 2, 2), 16L)
  if (on <= off) "dotted" else "dashed"
}

# the layout in the house style: every axis in the tokens and the type,
# keeping what the theme said about ticks, lines and gridlines; the legend
# where the theme put it; the strips and axis titles in the typeface, the
# strips at the left of their panel
plotly_layout <- function(layout, plot, theme, ct, built) {
  layout$plot_bgcolor <- ct$surface
  layout$paper_bgcolor <- ct$surface
  layout$font <- plotly_font(ct$text, "tick")
  layout$margin <- utils::modifyList(layout$margin %||% list(), list(r = 16, pad = 0))
  axes <- grep("^[xy]axis", names(layout), value = TRUE)
  for (key in axes) {
    axis <- layout[[key]]
    axis$ticks <- ""
    axis$tickfont <- plotly_font(ct$label_muted, "tick")
    axis$tickangle <- 0
    axis$linecolor <- ct$axis
    axis$linewidth <- 1
    axis$gridcolor <- ct$grid
    axis$gridwidth <- 1
    axis$zeroline <- FALSE
    axis$automargin <- TRUE
    axis$title <- utils::modifyList(
      if (is.list(axis$title)) axis$title else list(text = axis$title),
      list(font = plotly_font(ct$text_muted, "axis_title"))
    )
    layout[[key]] <- axis
  }
  # an x axis the scale puts at the top is drawn over the highest panel it
  # serves, as the static chart draws it over the first row of a facet;
  # ggplotly() ties each column's axis to the last row, and plotly draws an
  # axis at the top of the panel it is tied to
  x_scale <- plot$scales$get_scales("x")
  if (!is.null(x_scale) && identical(x_scale$position, "top")) {
    panels <- plotly_panel_axes(built)
    rows <- built$layout$layout$ROW[order(as.integer(built$layout$layout$PANEL))]
    for (key in grep("^xaxis", axes, value = TRUE)) {
      layout[[key]]$side <- "top"
      on <- which(panels$x == sub("axis", "", key))
      if (length(on)) layout[[key]]$anchor <- panels$y[on[which.min(rows[on])]]
    }
  }
  # a y axis the scale puts on the right, with the room ggplotly() left for
  # its labels on the left; the panels of a facet keep theirs on the left,
  # where their shared axes and titles are placed
  y_scale <- plot$scales$get_scales("y")
  right <- !is.null(y_scale) && identical(y_scale$position, "right") && length(axes) == 2
  if (right) {
    layout$yaxis$side <- "right"
    layout$margin[c("l", "r")] <- list(16, max(layout$margin$l %||% 16, 16))
  }
  given <- layout$legend
  position <- theme$legend.position
  if (!is.character(position)) position <- "top"
  layout$showlegend <- position != "none"
  # where the theme put it: along the top or the bottom from the left edge,
  # or down the right. Beside the plot it would lie over the labels of a y
  # axis on the right, whose width plotly only knows as it draws, so there
  # it is set against the right edge of the chart, where plotly gives the
  # legend and the axis each their own room.
  place <- switch(
    position,
    right = if (right) {
      list(x = 1, xref = "container", y = 1, orientation = "v", xanchor = "right",
           yanchor = "top")
    } else {
      list(x = 1.02, y = 1, orientation = "v", xanchor = "left", yanchor = "top")
    },
    bottom = list(x = 0, y = 0, orientation = "h", xanchor = "left", yanchor = "top"),
    list(x = 0, y = 1, orientation = "h", xanchor = "left", yanchor = "bottom")
  )
  layout$legend <- c(
    list(bgcolor = ct$surface, bordercolor = "transparent", borderwidth = 0),
    place,
    list(font = plotly_font(ct$label, "label"), title = list(text = ""))
  )
  # the legend's title, where the theme has one; ggplotly() carries it on
  # the legend or, in older releases, as an annotation beside it
  titled <- !inherits(theme$legend.title, "element_blank")
  title <- if (is.list(given)) given$title$text
  if (titled && is.character(title) && nzchar(title)) {
    layout$legend$title <- list(text = title, font = plotly_font(ct$label, "label"))
  }
  domains <- lapply(grep("^xaxis", axes, value = TRUE), function(key) layout[[key]]$domain)
  rows <- lapply(grep("^yaxis", axes, value = TRUE), function(key) layout[[key]]$domain)
  keep <- list()
  for (a in layout$annotations) {
    if (isTRUE(a$legendTitle)) {
      # as an annotation it would stay where ggplotly() had its own legend
      if (titled) {
        layout$legend$title <- list(text = a$text, font = plotly_font(ct$label, "label"))
      }
      next
    } else if (identical(a$annotationType, "axis")) {
      a$font <- plotly_font(ct$text_muted, "axis_title")
    } else if (plotly_annotation_kind(a) == "strip") {
      # a facet strip: set in the label role at the left edge of its panel
      a$font <- plotly_font(ct$text, "label")
      for (d in domains) {
        if (length(d) == 2 && a$x >= d[1] && a$x <= d[2]) {
          a$x <- d[1]
          a$xanchor <- "left"
          break
        }
      }
    } else if (plotly_annotation_kind(a) == "row_strip") {
      # the strip of a row of facet_grid() stays beside the last panel, from
      # the top of its row, and the right margin holds it
      a$font <- plotly_font(ct$text, "label")
      for (d in rows) {
        if (length(d) == 2 && a$y >= d[1] && a$y <= d[2]) {
          a$y <- d[2]
          a$yanchor <- "top"
          break
        }
      }
      layout$margin$r <- 16 + plotly_room()$strip
    }
    keep <- c(keep, list(a))
  }
  layout$annotations <- keep
  layout
}

# the traces as plotly can draw them: a range drawn to the panel edge
# with an infinite coordinate takes the axis range instead, the dashes
# take the house pattern, the labels of a colour bar are set in the
# typeface, and a mark that converted to nothing goes
plotly_traces <- function(traces, layout, ct) {
  finite <- function(values, key) {
    if (is.null(values) || !is.numeric(values) || all(is.finite(values))) return(values)
    range <- layout[[key]]$range
    if (length(range) != 2) return(values)
    values[values == -Inf] <- range[1]
    values[values == Inf] <- range[2]
    values
  }
  axis_key <- function(ref, which) sub(paste0("^", which), paste0(which, "axis"), ref %||% which)
  traces <- lapply(traces, function(trace) {
    trace$x <- finite(trace$x, axis_key(trace$xaxis, "x"))
    trace$y <- finite(trace$y, axis_key(trace$yaxis, "y"))
    dash <- trace$line$dash
    name <- if (length(dash) == 1) plotly_dash_names[dash] else NA
    # a named dash, or a pattern ggplotly() passed on as ggplot2 wrote it
    # (a mapped "12", which plotly would read as a 12px dash)
    pattern <- if (!is.na(name)) {
      plotly_dashes[[name]]
    } else if (length(dash) == 1 && grepl("^([0-9a-fA-F]{2}){1,4}$", dash)) {
      dash
    }
    if (!is.null(pattern)) {
      width <- max(trace$line$width %||% 1, 1)
      digits <- strtoi(strsplit(pattern, "")[[1]], 16L)
      trace$line$dash <- paste0(round(digits * width), "px", collapse = ",")
    }
    # ggplotly() names the theme's own family, the weight in its name,
    # which no browser has
    if (!is.null(trace$marker$colorbar)) {
      trace$marker$colorbar$tickfont <- plotly_font(ct$label, "label")
    }
    trace
  })
  Filter(function(trace) !is.null(trace$type), traces)
}

# each series named as the scale's legend names it, in the order the legend
# has them: ggplotly() names a trace by its level and keys the traces in
# the order it drew them, so `labels` given to a colour or fill scale were
# lost from the legend and the hover label, and the order of its `limits`
# from the legend. The keys of a scale change places among themselves, in
# the places plotly has for them, and every other key stays where it was:
# plotly orders the keys by rank and then by trace, so when any key moves
# each is ranked for its place, the last at the rank plotly gives a trace
# with none, and a chart whose keys are already in order is given no rank.
# The rank moves the key and leaves the mark where it is drawn.
plotly_series_names <- function(traces, built) {
  shown <- which(vapply(traces, function(trace) isTRUE(trace$showlegend), logical(1)))
  keyed <- shown
  for (aes in c("colour", "fill")) {
    scale <- built$plot$scales$get_scales(aes)
    if (is.null(scale) || !isTRUE(scale$is_discrete())) next
    breaks <- scale$get_breaks()
    labels <- tryCatch(scale$get_labels(breaks), error = function(e) NULL)
    if (!is.character(labels) || length(labels) != length(breaks)) next
    breaks <- as.character(breaks)
    at <- vapply(traces, function(trace) {
      if (length(trace$name) == 1) match(trace$name, breaks) else NA_integer_
    }, integer(1))
    for (i in which(!is.na(at))) traces[[i]]$name <- labels[at[i]]
    place <- plotly_key_places(built, aes, breaks)
    slots <- which(!is.na(at[keyed]))
    keyed[slots] <- keyed[slots][order(place[at[keyed[slots]]])]
  }
  if (!identical(keyed, shown)) {
    for (k in seq_along(keyed)) traces[[keyed[k]]]$legendrank <- 1000 - length(keyed) + k
  }
  traces
}

# the place each break of a scale has in its legend: the order of the
# scale's breaks, or of the keys of the legend the static chart draws,
# which guide_legend(reverse = TRUE) turns round
plotly_key_places <- function(built, aes, breaks) {
  guides <- tryCatch(built$plot$guides$params, error = function(e) NULL)
  for (guide in guides) {
    key <- guide$key
    if (!is.data.frame(key) || !aes %in% names(key) || is.null(key$.value)) next
    at <- match(breaks, as.character(key$.value))
    if (!anyNA(at)) return(at)
  }
  seq_along(breaks)
}

# the hover label of each area of a map: its name, then its value in the
# fill scale's own labels. ggplotly() joins areas into traces by their fill
# and hover text and so loses which row a trace came from; the label is
# worked out here from the built data and carried through the conversion as
# a text aesthetic between two invisible marks, which plotly_hover() reads
# back. A layer with a text aesthetic of its own keeps that text.
plotly_mark <- "\u2063"

plotly_area_text <- function(plot, built, tooltip = "all") {
  for (i in seq_along(plot$layers)) {
    layer <- plot$layers[[i]]
    if (!inherits(layer$geom, "GeomSf")) next
    mapping <- layer$mapping
    if (isTRUE(layer$inherit.aes)) {
      mapping <- utils::modifyList(as.list(plot$mapping), as.list(mapping))
    }
    own <- "text" %in% names(mapping)
    # a text aesthetic of the caller's is theirs to show as they asked; when
    # it is all they asked for it is carried the same way, so it too shows
    # anywhere inside its area
    if (own && !identical(tooltip, "text")) next
    data <- layer$layer_data(plot$data)
    if (!is.data.frame(data) || nrow(data) != nrow(built$data[[i]])) next
    text <- if (own) {
      given <- tryCatch(rlang::eval_tidy(mapping$text, data), error = function(e) NULL)
      if (length(given) == nrow(data)) as.character(given)
    } else {
      area_text(data, mapping, built$plot$scales)
    }
    if (is.null(text)) next
    data$.gla_hover <- paste0(plotly_mark, text, plotly_mark)
    layer$data <- data
    layer$mapping$text <- ggplot2::aes(text = .data$.gla_hover)$text
  }
  plot
}

# every part of the label is read from the layer's own data, row by row:
# the built data is sorted by panel, so nothing in it can be paired with a
# row here by position
area_text <- function(data, mapping, scales) {
  evaluate <- function(aes) {
    if (is.null(mapping[[aes]])) return(NULL)
    out <- tryCatch(rlang::eval_tidy(mapping[[aes]], data), error = function(e) NULL)
    if (length(out) == nrow(data)) out
  }
  name <- evaluate("label") %||% area_names(data)
  value <- NULL
  for (aes in c("fill", "colour")) {
    scale <- scales$get_scales(aes)
    values <- if (!is.null(scale)) evaluate(aes)
    if (is.null(values)) next
    value <- area_value_labels(scale, values)
    title <- scale$name
    if (is.character(title) && nzchar(title)) value <- paste0(title, ": ", value)
    value[is.na(values)] <- NA
    break
  }
  if (is.null(name) && is.null(value)) return(NULL)
  esc <- function(x) {
    gsub("<", "&lt;", gsub("&", "&amp;", as.character(x), fixed = TRUE), fixed = TRUE)
  }
  if (!is.null(value)) value <- ifelse(is.na(value), "No data", value)
  if (is.null(name)) return(value)
  # an area with no name is its value alone
  named <- !is.na(name)
  name <- paste0("<b>", esc(name), "</b>")
  if (is.null(value)) return(ifelse(named, name, ""))
  ifelse(named, paste(name, value, sep = "<br>"), value)
}

# a column of names to call the areas by: one called name, or ending in it
# or in the NM of an ONS boundary file
area_names <- function(data) {
  cols <- grep("(^|_)name$|nm$", names(data), ignore.case = TRUE, value = TRUE)
  text <- vapply(cols, function(col) is.character(data[[col]]) || is.factor(data[[col]]),
                 logical(1))
  if (any(text)) as.character(data[[cols[text][1]]])
}

# a mapped value as the scale's labels write it. A house label function set
# to a fixed accuracy gives one more figure than it gives the legend, as the
# web charts' tips give one more than their axes; any other label function
# is given the value itself, so it is rounded once, by the function; and a
# scale with no labels of its own gives the number to four significant
# figures.
area_value_labels <- function(scale, values) {
  if (!is.numeric(values)) {
    # a level as the scale's legend names it
    values <- as.character(values)
    breaks <- scale$get_breaks()
    named <- tryCatch(as.character(scale$get_labels(breaks)), error = function(e) NULL)
    at <- match(values, as.character(breaks))
    if (length(named) != length(breaks)) return(values)
    return(ifelse(is.na(at), values, named[at]))
  }
  labels <- scale_labels(scale)
  refine <- attr(labels, "gla_refine")
  if (!is.null(refine) && !isTRUE(refine$short)) {
    return(refine$at(refine$accuracy / 10, drop0trailing = FALSE)(values))
  }
  if (is.function(labels)) {
    out <- tryCatch(as.character(labels(values)), error = function(e) NULL)
    if (length(out) == length(values)) return(out)
  }
  vapply(signif(values, 4), function(v) format(v, big.mark = ",", trim = TRUE), character(1))
}

# the traces of a map with the labels plotly_area_text() made read back
# out of them. A filled trace can show one label inside its boundary, and
# ggplotly() draws every area of one value as one trace with a label per
# vertex, so such a trace is split into a trace per area, the parts of one
# area kept together.
plotly_area_traces <- function(traces) {
  marked <- paste0("^.*", plotly_mark, "(.*?)", plotly_mark, ".*$")
  out <- list()
  for (trace in traces) {
    made <- is.character(trace$text) & grepl(plotly_mark, trace$text, fixed = TRUE)
    if (!any(made)) {
      # the graticule is not drawn but its points still take the pointer,
      # and an area under a meridian would show no label
      if (isTRUE(trace[["_isGraticule"]])) trace$hoverinfo <- "skip"
      out <- c(out, list(trace))
      next
    }
    # a gap between two parts has no label
    text <- ifelse(made, sub(marked, "\\1", trace$text, perl = TRUE), NA_character_)
    trace$hoverinfo <- "text"
    trace$.gla_area <- TRUE
    labels <- unique(text[made])
    if (is.null(trace$fill)) {
      trace$text <- text
      out <- c(out, list(trace))
      next
    }
    trace$hoveron <- "fills"
    if (length(labels) == 1 || length(text) != length(trace$x)) {
      # one area, or a trace whose labels cannot be placed: the first label
      trace$text <- labels[1]
      out <- c(out, list(trace))
      next
    }
    # a gap takes the label of the part before it
    gap <- !made
    part <- cumsum(gap) - gap
    text[gap] <- text[match(part[gap], part)]
    for (label in labels) {
      rows <- which(text == label)
      # the key the trace had in the legend stays with its first area
      if (label != labels[1]) trace$showlegend <- FALSE
      # no gap left at the end of an area
      if (gap[rows[length(rows)]]) rows <- rows[-length(rows)]
      area <- trace
      area$x <- trace$x[rows]
      area$y <- trace$y[rows]
      area$text <- label
      out <- c(out, list(area))
    }
  }
  out
}

# the hover label in the chart's own words: the series, then each axis as
# its title and the value formatted by that axis's scale, so a chart whose
# axis reads in pounds or per cent hovers in pounds or per cent too. Each
# trace is read through its own panel, whose free scale may differ from the
# first, and a value is written in the data's units, not the transformed
# ones a log or reversed axis is drawn in. An area of a map takes the label
# plotly_area_text() made for it, an area chart reads at the points of its
# top edge (plotly_area_edges), and a text layer of the chart's data keeps
# the text it draws and takes the label as its hover text. Other marks
# with a shape rather than a point (a treemap's tiles, a map with a text
# aesthetic of its own) keep the label ggplotly gave them, as do an
# annotation, a plain geom_text() and every mark when the caller chose the
# tooltip.
plotly_hover <- function(traces, built, tooltip = "all") {
  traces <- plotly_area_traces(traces)
  if (!identical(tooltip, "all")) {
    return(lapply(traces, function(trace) {
      trace$.gla_area <- NULL
      if (!is.null(trace$meta$.gla_text)) trace$meta <- NULL
      trace
    }))
  }
  scales <- built$plot$scales
  labels <- built$plot$labels
  # under coord_flip() the scales keep their names and the panel swaps its
  # views, so a trace's x is the y scale read through the panel's x
  flipped <- inherits(built$layout$coord, "CoordFlip")
  axis <- function(panel, aes, view = aes) {
    scale <- scales$get_scales(aes)
    if (is.null(scale)) return(NULL)
    title <- scale$name
    if (is.null(title) || inherits(title, "waiver")) title <- labels[[aes]]
    if (is.null(title) || inherits(title, "waiver")) title <- ""
    discrete <- isTRUE(scale$is_discrete())
    levels <- if (discrete) as.character(panel[[view]]$get_labels())
    timed <- inherits(scale, c("ScaleContinuousDate", "ScaleContinuousDatetime"))
    date <- inherits(scale, "ScaleContinuousDate") && inherits(scale$labels, "waiver")
    transformation <- if (!discrete) scale$get_transformation()
    breaks <- panel[[view]]$breaks
    breaks <- if (is.numeric(breaks)) breaks[is.finite(breaks)] else numeric()
    fmt <- function(values) {
      values <- as.numeric(unclass(values))
      if (discrete) {
        at <- round(values)
        ok <- !is.na(at) & at >= 1 & at <= length(levels)
        out <- rep(NA_character_, length(values))
        out[ok] <- levels[at[ok]]
        return(out)
      }
      if (date) return(trimws(format(as.Date(values, origin = "1970-01-01"), "%e %B %Y")))
      if (timed) {
        # a date or a time in the axis's own labels, never rounded: four
        # figures of a count of days or seconds is another day
        out <- tryCatch(as.character(scale$get_labels(values)), error = function(e) NULL)
        if (length(out) == length(values)) return(out)
      }
      data <- transformation$inverse(values)
      if (inherits(scale$labels, "waiver")) {
        # a plain number at the axis's own precision
        out <- label_gla_number()(c(data, transformation$inverse(breaks)))
        return(out[seq_along(values)])
      }
      # the axis's own labels of the value itself, so the rounding is the
      # label function's and is done once. A value turned back from a log
      # or other transformed axis picks up noise in its last places
      # (159.99999999999991 for 160), which twelve figures take off.
      given <- scale_labels(scale)
      at <- if (identical(transformation$name, "identity")) data else signif(data, 12)
      out <- tryCatch(as.character(if (is.function(given)) {
        given(at)
      } else {
        scale$get_labels(transformation$transform(at))
      }), error = function(e) NULL)
      if (length(out) != length(values)) return(format(data, big.mark = ",", trim = TRUE))
      out
    }
    list(title = as.character(title), format = fmt)
  }
  views <- lapply(built$layout$panel_params, function(panel) {
    list(x = if (flipped) axis(panel, "y", "x") else axis(panel, "x"),
         y = if (flipped) axis(panel, "x", "y") else axis(panel, "y"))
  })
  axes <- plotly_panel_axes(built)
  panel_of <- function(trace) {
    hit <- which(axes$x == (trace$xaxis %||% "x") & axes$y == (trace$yaxis %||% "y"))
    if (length(hit)) hit[1] else 1L
  }
  line <- function(axis, values) {
    values <- unclass(values)
    if (is.null(axis) || !is.numeric(values)) return(NULL)
    text <- axis$format(values)
    if (all(is.na(text))) return(NULL)
    if (nzchar(axis$title)) paste0(axis$title, ": ", text) else text
  }
  sideways <- function(trace) {
    !flipped && identical(trace$type, "bar") && !is.null(trace$width) && !is.null(trace$base) &&
      isTRUE(scales$get_scales("y")$is_discrete()) &&
      !isTRUE(scales$get_scales("x")$is_discrete())
  }
  # the values a text layer on the chart's data was given (text_values),
  # as the trace's axes have them: a value in the units its scale draws in,
  # and a level left to the trace, whose place on the axis names it
  own_values <- function(own, aes, drawn) {
    scale <- scales$get_scales(aes)
    values <- own[[aes]]
    if (is.null(values) || is.null(scale) || isTRUE(scale$is_discrete())) return(drawn)
    values <- tryCatch(as.numeric(scale$get_transformation()$transform(values)),
                       error = function(e) NULL)
    if (length(values) == length(drawn)) values else drawn
  }
  edges <- plotly_area_edges(built)
  out <- lapply(traces, function(trace) {
    if (isTRUE(trace$.gla_area)) {
      trace$.gla_area <- NULL
      return(trace)
    }
    own <- trace$meta$.gla_text
    if (!is.null(own)) trace$meta <- NULL
    # a mark set to take no pointer (a treemap's labels, a text standing
    # off from its point) stays so
    if (identical(trace$hoverinfo, "skip")) return(trace)
    view <- views[[panel_of(trace)]]
    x <- view$x
    y <- view$y
    series <- if (!is.null(trace$legendgroup) && !is.null(trace$name)) trace$name
    edge <- if (!is.null(trace$fill)) plotly_area_edge(trace, edges, flipped)
    if (!is.null(edge)) {
      # an area reads at the points of its top edge: its series, where it
      # is and its own value, which in a stack is its height. The outline
      # itself takes no pointer: the vertices of its base and the ones a
      # stack adds beside each point are nearer the pointer than the point
      # nearly everywhere, and plotly gives the pointer to the nearest. The
      # points are a trace of their own with nothing drawn, which the
      # pointer finds as it finds the points of a line.
      at <- line(if (flipped) y else x, edge$at)
      value <- line(if (flipped) x else y, edge$value)
      parts <- Filter(Negate(is.null), list(rep(series, length(edge$at)), at, value))
      points <- trace
      points[c("fill", "fillcolor", "hoveron")] <- NULL
      points$x <- trace$x[edge$vertex]
      points$y <- trace$y[edge$vertex]
      points$text <- do.call(paste, c(parts, sep = "<br>"))
      points$mode <- "lines"
      points$line <- list(width = 0, color = trace$line$color %||% trace$fillcolor)
      points$hoverinfo <- "text"
      points$showlegend <- FALSE
      trace$text <- NULL
      trace$hoverinfo <- "skip"
      return(list(trace, points))
    }
    # a text layer of the chart's data reads its own values, not where a
    # stack or a dodge drew it; any other text (an annotation, a plain
    # geom_text()) keeps the label ggplotly() gave it
    lettered <- grepl("text", trace$mode %||% "")
    shape <- !is.null(trace$fill) || !length(trace$x)
    if (shape || is.null(trace$text) || (lettered && is.null(own))) return(trace)
    at <- list(x = trace$x, y = trace$y)
    if (lettered) {
      at$x <- own_values(own, if (flipped) "y" else "x", trace$x)
      at$y <- own_values(own, if (flipped) "x" else "y", trace$y)
    }
    parts <- list(rep(series, length(trace$x)), line(x, at$x), line(y, at$y))
    if (identical(trace$type, "bar") && !is.null(trace$base)) {
      # a bar's value is its length from its base, which is below zero for
      # a fall
      along <- if (flipped) "x" else "y"
      length <- unclass(trace[[along]])
      fall <- unclass(trace$base) < 0 & unclass(trace$base) + length <= 1e-9
      value <- line(if (flipped) x else y, ifelse(fall, -length, length))
      parts[[if (flipped) 2 else 3]] <- value
    }
    # the category before its value, as an upright chart reads
    if (flipped) parts <- parts[c(1, 3, 2)]
    if (sideways(trace)) {
      # ggplotly() draws a horizontal bar as an upright one turned over: x
      # is the middle of its length, width the length, and base and y its
      # place and thickness on the category axis
      length <- abs(unclass(trace$width)) * sign(unclass(trace$x))
      level <- unclass(trace$base) + unclass(trace$y) / 2
      parts <- list(rep(series, length(trace$x)), line(y, level), line(x, length))
    }
    parts <- Filter(Negate(is.null), parts)
    if (!length(parts)) return(trace)
    label <- do.call(paste, c(parts, sep = "<br>"))
    # a text layer draws its text, so the label is its hover text
    if (lettered) trace$hovertext <- label else trace$text <- label
    trace$hoverinfo <- "text"
    trace
  })
  # the points of the areas go after every mark, so each trace keeps the
  # place ggplotly() gave it
  paired <- vapply(out, function(item) is.null(names(item)) && length(item) == 2, logical(1))
  points <- lapply(out[paired], function(item) item[[2]])
  out[paired] <- lapply(out[paired], function(item) item[[1]])
  c(out, points)
}

# the edges of each area of an area chart, one for each group of each
# panel in order along the axis: where each point is, the base and the top
# of the area there, and whether the point is one of the data's. A stacked
# area is built with points either side of each of the data's, to keep the
# stack flush where a series starts or ends, and those have no label.
plotly_area_edges <- function(built) {
  out <- list()
  for (i in seq_along(built$plot$layers)) {
    layer <- built$plot$layers[[i]]
    data <- built$data[[i]]
    if (!inherits(layer$geom, "GeomArea") || !all(c("x", "ymin", "ymax") %in% names(data))) next
    given <- if (!is.null(data$align_padding)) plotly_given_x(layer, built)
    for (piece in split(data, list(data$PANEL, data$group), drop = TRUE)) {
      piece <- piece[order(piece$x), , drop = FALSE]
      real <- !(piece$align_padding %||% rep(FALSE, nrow(piece)))
      if (!is.null(given)) {
        real <- real & vapply(piece$x, function(v) {
          any(abs(given - v) <= 1e-9 * max(1, abs(v)))
        }, logical(1))
      }
      out <- c(out, list(list(at = as.numeric(piece$x), base = piece$ymin, top = piece$ymax,
                              real = real)))
    }
  }
  out
}

# where a layer's own data lies along x, as the x scale places it; NULL
# where that cannot be worked out
plotly_given_x <- function(layer, built) {
  plot <- built$plot
  mapping <- as.list(layer$mapping)
  if (isTRUE(layer$inherit.aes)) mapping <- utils::modifyList(as.list(plot$mapping), mapping)
  scale <- plot$scales$get_scales("x")
  given <- tryCatch(suppressWarnings(as.numeric(scale$transform(
    rlang::eval_tidy(mapping$x, layer$layer_data(plot$data))
  ))), error = function(e) NULL)
  if (length(given) && !anyNA(given)) unique(given)
}

# the edge a filled trace is the outline of, if it is one: ggplotly()
# draws an area along its base and back along its top, so the trace's
# vertices are the edge's points at their base and at their top and nothing
# else. Gives the vertices of the top that are the data's points, with
# where each is and the area's value there.
plotly_area_edge <- function(trace, edges, flipped = FALSE) {
  key <- function(at, value) paste(signif(as.numeric(at), 10), signif(as.numeric(value), 10))
  vertices <- if (flipped) {
    key(unclass(trace$y), unclass(trace$x))
  } else {
    key(unclass(trace$x), unclass(trace$y))
  }
  for (edge in edges) {
    base <- key(edge$at, edge$base)
    top <- key(edge$at, edge$top)
    if (!all(vertices %in% c(base, top)) || !all(c(base, top) %in% vertices)) next
    rows <- which(edge$real)
    # the top is drawn after the base, so where an area has no height the
    # later of the two vertices is its top
    vertex <- length(vertices) + 1 - match(top[rows], rev(vertices))
    return(list(vertex = vertex, at = edge$at[rows], value = (edge$top - edge$base)[rows]))
  }
  NULL
}

# a treemap's labels as the static chart sets them: plotly centres text on
# its point, so a label set at the top left of its tile hangs below and to
# the right of it. The tile under a label keeps the pointer.
plotly_treemap_labels <- function(traces, built) {
  for (i in seq_along(built$plot$layers)) {
    layer <- built$plot$layers[[i]]
    if (!inherits(layer$geom, "GeomGlaTreemapLabel")) next
    params <- layer$geom_params
    labels <- treemap_labels(built$data[[i]], params$label_position %||% "centre",
                             params$min_label %||% 0.02)$label
    topleft <- identical(params$label_position, "topleft")
    traces <- lapply(traces, function(trace) {
      if (!treemap_text(trace, labels)) return(trace)
      if (topleft) trace$textposition <- "bottom right"
      trace$hoverinfo <- "skip"
      trace
    })
  }
  traces
}

# the labels of a treemap that fit their tiles, as the static chart sifts
# them when it is drawn (treemap_label_fits): a label wider or taller than
# its tile less a few pixels each side is left out. The label is measured
# in its type and the tile is its share of the panel, at the size the
# chart is laid out for. A text stands the height of its capitals, 0.79 of
# its size, with each line after the first 1.3 of the size below.
plotly_treemap_fit <- function(traces, layout, built) {
  axes <- plotly_panel_axes(built)
  for (i in seq_along(built$plot$layers)) {
    layer <- built$plot$layers[[i]]
    if (!inherits(layer$geom, "GeomGlaTreemapLabel")) next
    params <- layer$geom_params
    topleft <- identical(params$label_position, "topleft")
    rows <- treemap_labels(built$data[[i]], params$label_position %||% "centre",
                           params$min_label %||% 0.02)
    if (!nrow(rows)) next
    edges <- c("xmin", "xmax", "ymin", "ymax")
    tiles <- rows[edges]
    for (panel in unique(as.integer(rows$PANEL))) {
      at <- which(as.integer(rows$PANEL) == panel)
      tiles[at, ] <- built$layout$coord$transform(rows[at, , drop = FALSE],
                                                  built$layout$panel_params[[panel]])[edges]
    }
    angle <- rep_len(rows$angle %||% 0, nrow(rows))
    size <- rows$size * ggplot2::.pt * 96 / 72
    lines <- pmax(lengths(strsplit(as.character(rows$label), "\n", fixed = TRUE)), 1)
    across <- plotly_text_width(rows$label, size)
    up <- size * (0.79 + 1.3 * (lines - 1))
    fits <- rep(TRUE, nrow(rows))
    for (panel in unique(as.integer(rows$PANEL))) {
      at <- which(as.integer(rows$PANEL) == panel)
      px <- plotly_panel_px(layout, axes$x[panel], axes$y[panel])
      fits[at] <- treemap_label_fits(
        across[at], up[at], tiles[at, , drop = FALSE], px$width, px$height,
        inset = if (topleft) treemap_inset else 0, angle = angle[at], margin = 4
      )
    }
    if (all(fits)) next
    place <- function(label, x, y) paste(label, signif(as.numeric(x), 6), signif(as.numeric(y), 6))
    out <- place(treemap_markup(rows$label), rows$x, rows$y)[!fits]
    traces <- lapply(traces, function(trace) {
      if (!treemap_text(trace, rows$label)) return(trace)
      n <- length(trace$text)
      keep <- !place(trace$text, trace$x, trace$y) %in% out
      if (all(keep)) return(trace)
      if (!any(keep)) return(NULL)
      # whatever the trace has a value of for each label goes with it
      each <- function(item) {
        if (is.list(item)) lapply(item, each) else if (length(item) == n) item[keep] else item
      }
      lapply(trace, each)
    })
    traces <- Filter(Negate(is.null), traces)
  }
  traces
}

# whether a trace is the text of a treemap's labels. ggplotly() writes a
# line break as markup, so the labels are read as it writes them.
treemap_text <- function(trace, labels) {
  identical(trace$mode, "text") && length(trace$text) > 0 &&
    all(as.character(trace$text) %in% treemap_markup(labels))
}

treemap_markup <- function(labels) gsub("\n", "<br />", as.character(labels), fixed = TRUE)

# for each row of a text layer: the side of its point the text sits on,
# how far past the point it is pushed, in pixels, and the markup of its
# face. plotly centres text on its point and knows nothing of justification
# or face, so hjust and vjust become the side, a text pushed clear of its
# point (a justification outside 0 to 1) stands off by the push, and a bold
# or italic face becomes the markup plotly reads. A turned text is still
# drawn level, on the side its angle puts it.
text_setting <- function(rows) {
  n <- nrow(rows)
  just <- function(x) {
    x <- x %||% 0.5
    if (is.character(x)) {
      named <- c(left = 0, bottom = 0, center = 0.5, centre = 0.5, middle = 0.5,
                 right = 1, top = 1)[x]
      x <- ifelse(is.na(named), suppressWarnings(as.numeric(x)), named)
      # inward and outward depend on the panel: left on the point
      x[is.na(x)] <- 0.5
    }
    rep_len(as.numeric(x), n)
  }
  h <- just(rows$hjust)
  v <- just(rows$vjust)
  turn <- rep_len(as.numeric(rows$angle %||% 0), n) * pi / 180
  turn[is.na(turn)] <- 0
  # where the text lies from its point in its own frame, turned to the page
  turned <- function(x, y) {
    list(x = x * cos(turn) - y * sin(turn), y = x * sin(turn) + y * cos(turn))
  }
  lies <- turned(0.5 - h, 0.5 - v)
  # the left edge on the point (hjust 0) puts the text to its right
  across <- ifelse(lies$x > 0.25, "right", ifelse(lies$x < -0.25, "left", "center"))
  up <- ifelse(lies$y > 0.25, "top", ifelse(lies$y < -0.25, "bottom", "middle"))
  past <- function(x) pmax(-x, x - 1, 0)
  px <- rep_len(as.numeric(rows$size %||% 3.87), n) * ggplot2::.pt * 96 / 72
  label <- as.character(rows$label)
  longest <- vapply(strsplit(label, "\n", fixed = TRUE),
                    function(lines) max(c(nchar(lines), 0), na.rm = TRUE), numeric(1))
  push <- turned(past(h) * longest * 0.55 * px, past(v) * px)
  face <- rows$fontface %||% 1
  if (is.numeric(face)) face <- c("plain", "bold", "italic", "bold.italic")[face]
  face <- rep_len(as.character(face), n)
  bold <- grepl("bold", face)
  italic <- grepl("italic", face)
  list(
    side = paste(up, across),
    standoff = pmax(abs(push$x), abs(push$y)),
    open = paste0(ifelse(bold, "<b>", ""), ifelse(italic, "<i>", "")),
    close = paste0(ifelse(italic, "</i>", ""), ifelse(bold, "</b>", ""))
  )
}

# the trace of one group of a text layer, set as text_setting() says. A
# label that stands off is given an unseen marker as wide as the push to
# stand off from, which is how plotly moves a text from its point.
text_trace <- function(trace, rows) {
  if (!length(trace$text) || length(trace$text) != nrow(rows)) return(trace)
  set <- text_setting(rows)
  trace$textposition <- if (length(unique(set$side)) == 1) set$side[1] else set$side
  text <- as.character(trace$text)
  trace$text <- ifelse(is.na(text), text, paste0(set$open, text, set$close))
  if (any(set$standoff > 0)) {
    trace$mode <- "markers+text"
    trace$marker <- list(size = 2 * set$standoff, opacity = 0, color = "rgba(0,0,0,0)",
                         line = list(width = 0))
    trace$hoverinfo <- "skip"
  }
  trace
}

# the trace of a text layer on the chart's data, marked for plotly_hover()
# to write its label. Where a position moved the text (a stack, a dodge, a
# nudge) the trace has where it is drawn, so the values it was given go
# with it, which ggplotly() keeps beside each row in the data's units. The
# mark is carried in the trace's meta, the one place plotly lets a trace
# keep something of its own, and plotly_hover() takes it off again.
text_values <- function(trace, rows, params) {
  if (!length(trace$text) || length(trace$text) != nrow(rows)) return(trace)
  moved <- !identical(params$position, "identity")
  values <- if (moved) list(x = rows[["x_plotlyDomain"]], y = rows[["y_plotlyDomain"]])
  trace$meta <- list(.gla_text = c(list(on = TRUE), values))
  trace
}

# whether a trace is a text layer's stand off: its marker is there to be
# stood off from and not to be seen
text_standoff <- function(trace) {
  identical(trace$mode, "markers+text") && identical(trace$marker$opacity, 0)
}

# the marks that annotate rather than carry data take no pointer: a wash
# with no text would hover as "trace 0", a rule across the panel would give
# the coordinates of its two ends, and a label standing off from its point
# would take the pointer from the marks around it
plotly_quiet <- function(traces, built) {
  rules <- list(x = numeric(), y = numeric())
  for (i in seq_along(built$plot$layers)) {
    geom <- built$plot$layers[[i]]$geom
    data <- built$data[[i]]
    if (inherits(geom, "GeomHline")) rules$y <- c(rules$y, data$yintercept)
    if (inherits(geom, "GeomVline")) rules$x <- c(rules$x, data$xintercept)
  }
  on_rule <- function(values, at) {
    values <- unclass(values)
    is.numeric(values) && length(values) == 2 && values[1] == values[2] &&
      any(abs(at - values[1]) < 1e-9 * max(1, abs(values[1])))
  }
  lapply(traces, function(trace) {
    unnamed <- !nzchar(trace$name %||% "")
    wash <- !is.null(trace$fill) && !isTRUE(trace$.gla_area) &&
      all(!nzchar(as.character(trace$text %||% "")))
    rule <- identical(trace$mode, "lines") && is.null(trace$fill) &&
      (on_rule(trace$y, rules$y) || on_rule(trace$x, rules$x))
    if (unnamed && (wash || rule)) trace$hoverinfo <- "skip"
    # the unseen marker a label stands off from is wider than any mark and
    # would take the pointer from the marks near it; the label's own mark
    # carries the hover
    if (text_standoff(trace)) trace$hoverinfo <- "skip"
    trace
  })
}

# the labels a trace has no position for become annotations: an end label
# sits a few pixels off its point, marked to be dodged apart from its
# neighbours as the geom does, and the labels on reference lines are
# anchored to the panel's edge on one side and to the data on the other,
# marked to be put on the side of their rule that has room for them. Both
# are placed once the size of the panel is known (plotly_rule_labels,
# plotly_dodge). As in the static chart, an end label whose point the
# panel clips is left out, and coord_flip() sets an end label above the
# end of its line and stands a level rule upright.
plotly_edge_labels <- function(out, built, ct) {
  layers <- built$plot$layers
  axes <- plotly_panel_axes(built)
  coord <- built$layout$coord
  flipped <- inherits(coord, "CoordFlip")
  clip <- !identical(coord$clip, "off")
  for (i in seq_along(layers)) {
    geom <- layers[[i]]$geom
    kinds <- c(GeomGlaEndlabel = "end", GeomGlaEdgelabel = "edge", GeomGlaToplabel = "top")
    kind <- kinds[vapply(names(kinds), function(class) inherits(geom, class), logical(1))]
    if (!length(kind)) next
    kind <- kind[[1]]
    data <- built$data[[i]]
    if (!nrow(data)) next
    params <- layers[[i]]$geom_params
    # where each label's point is in its panel, as the static chart has it;
    # a rule has a place along one direction only
    if (kind == "edge") data$x <- NA_real_
    if (kind == "top") data$y <- NA_real_
    share <- plotly_panel_shares(data, built)
    if (kind == "end") {
      shown <- endlabel_in_panel(share$x, share$y, clip)
      data <- data[shown, , drop = FALSE]
      if (!nrow(data)) next
    }
    dodged <- kind == "end" && isTRUE(params$dodge %||% TRUE)
    dx <- params$dx %||% 8
    # the rule a reference label is on stands upright or lies level
    upright <- (kind == "top") != flipped
    for (r in seq_len(nrow(data))) {
      on <- axes[as.integer(data$PANEL[r]), ]
      alpha <- if (is.null(data$alpha) || is.na(data$alpha[r])) 1 else data$alpha[r]
      colour <- ggplot2::alpha(data$colour[r], alpha)
      a <- if (kind == "end" && flipped) {
        # above the end of its line and centred on it, where the lines run
        # up the panel
        list(text = data$label[r], x = as.numeric(data$y[r]), xref = on$x, xanchor = "center",
             y = as.numeric(data$x[r]), yref = on$y,
             yanchor = if ((data$hjust[r] %||% 0) >= 0.5) "top" else "bottom", yshift = dx)
      } else if (kind == "end") {
        # the lines of a label start together, on the side it is set from
        right <- (data$hjust[r] %||% 0) >= 0.5
        list(text = data$label[r], x = as.numeric(data$x[r]), xref = on$x,
             xanchor = if (right) "right" else "left", xshift = dx,
             align = if (right) "right" else "left",
             y = data$y[r], yref = on$y, yanchor = "middle")
      } else if (upright) {
        # at the top of the label's own panel, just right of its rule
        list(text = data$label[r],
             x = as.numeric(if (kind == "top") data$x[r] else data$y[r]), xref = on$x,
             xanchor = "left", xshift = 4, y = 1, yref = paste(on$y, "domain"),
             yanchor = "top", yshift = -4)
      } else {
        # at the edge of the label's own panel: the far end of its axis,
        # which in a faceted chart is not the edge of the plot
        list(text = data$label[r], x = 1, xref = paste(on$x, "domain"),
             xanchor = "right", xshift = -4,
             y = as.numeric(if (kind == "edge") data$y[r] else data$x[r]), yref = on$y,
             yanchor = "bottom", yshift = 4)
      }
      a$showarrow <- FALSE
      a$font <- plotly_font(colour, "label")
      # a label set smaller or larger than the label role keeps its size,
      # which the layer has in millimetres
      size <- data$size[r]
      if (is.numeric(size) && is.finite(size)) a$font$size <- round(size * ggplot2::.pt * 96 / 72)
      # the labels of this layer to push apart once the panel's size is
      # known: sideways under coord_flip(), up and down without
      if (dodged) {
        a$.gla_dodge <- list(layer = i, along = if (flipped) "x" else "y", gap = abs(dx))
      }
      # where the rule is along its panel, for the side its label takes.
      # The label of a rule moves to the side with room unless its layer
      # says not, as the projection's does.
      if (kind != "end") {
        a$.gla_rule <- list(
          upright = upright, at = if (upright) share$x[r] else share$y[r],
          fit = isTRUE(params$fit %||% (kind == "edge")), clip = clip
        )
      }
      out$x$layout$annotations <- c(out$x$layout$annotations, list(a))
    }
  }
  out
}

# where each row of a layer is drawn in its panel, as shares of the panel's
# width (`x`) and height (`y`), by the transform the static chart draws it
# with, so a flipped, reversed or transformed axis is read as it is drawn
plotly_panel_shares <- function(data, built) {
  coord <- built$layout$coord
  out <- data.frame(x = rep(NA_real_, nrow(data)), y = NA_real_)
  for (panel in unique(as.integer(data$PANEL))) {
    rows <- which(as.integer(data$PANEL) == panel)
    params <- built$layout$panel_params[[panel]]
    drawn <- tryCatch(coord$transform(data[rows, , drop = FALSE], params), error = function(e) NULL)
    if (is.null(drawn)) next
    out$x[rows] <- as.numeric(drawn$x)
    out$y[rows] <- as.numeric(drawn$y)
  }
  out
}

# the label of each reference line on the side of its rule the static chart
# puts it (reference_label_side): above a level rule and right of an
# upright one, and on the other side where it would run out of the panel
# and that side has room for it. A rule outside a panel that clips has no
# label. The label's size is the box plotly draws it in.
plotly_rule_labels <- function(layout) {
  kept <- rep(TRUE, length(layout$annotations))
  for (k in seq_along(layout$annotations)) {
    a <- layout$annotations[[k]]
    rule <- a$.gla_rule
    if (is.null(rule)) next
    a$.gla_rule <- NULL
    panel <- plotly_panel_px(layout, a$xref, a$yref)
    box <- plotly_label_box(a)
    room <- if (rule$upright) panel$width else panel$height
    size <- if (rule$upright) box$width else box$height
    side <- reference_label_side(rule$at * room, size, room, gap = 4, fit = rule$fit,
                                 clip = rule$clip)
    if (side == "none") kept[k] <- FALSE
    if (side == "before" && rule$upright) a[c("xanchor", "xshift")] <- list("right", -4)
    if (side == "before" && !rule$upright) a[c("yanchor", "yshift")] <- list("top", -4)
    layout$annotations[[k]] <- a
  }
  layout$annotations <- layout$annotations[kept]
  layout
}

# the size in pixels of the box plotly draws an annotation's text in: the
# text's width in its type, and a line a fifth taller than its type with
# each line after the first 1.3 of it below, both with the 2px plotly pads
# and borders a label with on every side
plotly_label_box <- function(a) {
  size <- as.numeric(a$font$size %||% gla_type()$label$size)
  lines <- max(lengths(strsplit(as.character(a$text), "\n|<br ?/?>")), 1)
  list(width = plotly_text_width(a$text, size) + 4, height = size * (1.2 + 1.3 * (lines - 1)) + 4)
}

# the width in pixels of each text set at a size in pixels: the width of
# its widest line in the family the labels are set in, Inter at the
# label's weight, measured without a device the user would see
plotly_text_width <- function(text, size, weight = "medium") {
  text <- as.character(text)
  size <- rep_len(as.numeric(size), length(text))
  lines <- strsplit(gsub("<(?!br)[^>]*>", "", text, perl = TRUE), "\n|<br ?/?>")
  count <- lengths(lines)
  out <- rep(0, length(text))
  if (!sum(count)) return(out)
  each <- unlist(lines)
  points <- rep(size, count) * 72 / 96
  wide <- text_width_fonts(each, points, inter_family(weight)) %||% text_width_device(each, points)
  out[count > 0] <- tapply(wide, rep(seq_along(text), count), max)
  out
}

# the width in pixels of each string in a family systemfonts knows, as the
# package's Inter is, at a size in points; nothing without systemfonts.
# Measured at twenty times the size, where the rounding of each letter to
# whole pixels is too small to add up.
text_width_fonts <- function(strings, points, family) {
  if (!requireNamespace("systemfonts", quietly = TRUE)) return(NULL)
  tryCatch(
    systemfonts::string_width(strings, family = family, size = points, res = 96 * 20) / 20,
    error = function(e) NULL
  )
}

# the same in the sans of a device that draws nothing, which is opened for
# the measuring and closed again, the device in use left as it was
text_width_device <- function(strings, points) {
  current <- grDevices::dev.cur()
  grDevices::pdf(NULL)
  on.exit({
    grDevices::dev.off()
    if (current > 1) grDevices::dev.set(current)
  })
  vapply(seq_along(strings), function(i) {
    one <- grid::textGrob(strings[i], gp = grid::gpar(fontsize = points[i]))
    grid::convertWidth(grid::grobWidth(one), "inches", valueOnly = TRUE) * 96
  }, numeric(1))
}

# the panel an annotation or a trace is drawn in, from the axes it is tied
# to: its width and height in pixels, which are the chart's less the
# margins the chrome has set, by the share of the plot each axis takes,
# and the axes themselves. plotly widens a margin for the labels of an
# axis as it draws, so the panel can be some pixels smaller than this.
plotly_panel_px <- function(layout, xref, yref) {
  axis <- function(ref, letter) {
    layout[[sub(paste0("^", letter), paste0(letter, "axis"), sub(" domain$", "", ref))]]
  }
  x <- axis(xref, "x")
  y <- axis(yref, "y")
  margin <- layout$margin
  across <- max(plotly_width(layout) - (margin$l %||% 0) - (margin$r %||% 0), 1)
  up <- max(plotly_height(layout) - (margin$t %||% 0) - (margin$b %||% 0), 1)
  list(width = across * diff(as.numeric(x$domain %||% c(0, 1))),
       height = up * diff(as.numeric(y$domain %||% c(0, 1))), x = x, y = y)
}

# the connectors of a paired dot plot as the static chart draws them: an
# arrow from the first value to the second in the context colour, stopping
# the inset short of both markers, which a trace's line cannot do. plotly
# leaves out an arrow shorter than its two insets, as the geom does.
plotly_connectors <- function(out, built) {
  layers <- built$plot$layers
  axes <- plotly_panel_axes(built)
  flipped <- inherits(built$layout$coord, "CoordFlip")
  for (i in seq_along(layers)) {
    if (!inherits(layers[[i]]$geom, "GeomGlaConnector")) next
    data <- built$data[[i]]
    params <- layers[[i]]$geom_params
    # the inset is kept in points, and plotly's stand off is in pixels
    inset <- (params$inset %||% 0) * 96 / 72
    for (r in seq_len(nrow(data))) {
      on <- axes[as.integer(data$PANEL[r]), ]
      from <- c(as.numeric(data$x[r]), as.numeric(data$y[r]))
      to <- c(as.numeric(data$xend[r]), as.numeric(data$yend[r]))
      if (anyNA(c(from, to))) next
      if (flipped) {
        from <- rev(from)
        to <- rev(to)
      }
      alpha <- if (is.null(data$alpha) || is.na(data$alpha[r])) 1 else data$alpha[r]
      width <- (data$linewidth[r] %||% 0.5) * ggplot2::.pt
      out$x$layout$annotations <- c(out$x$layout$annotations, list(list(
        x = to[1], y = to[2], ax = from[1], ay = from[2], xref = on$x, yref = on$y,
        axref = on$x, ayref = on$y, text = "", showarrow = TRUE,
        arrowcolor = ggplot2::alpha(params$context %||% data$colour[r], alpha),
        arrowwidth = width,
        # the nearest of plotly's heads to the open one of the static chart:
        # a chevron at the same angle, sized to the 15px its barbs are
        # there whatever the width (the head is 6.7 units of plotly's along
        # a barb), though plotly fills it thicker than the line
        arrowhead = if (is.null(params$arrow)) 0 else 5, arrowsize = 15 / (6.7 * width),
        standoff = inset, startstandoff = inset
      )))
    }
  }
  out
}

# the end labels of each layer pushed apart in each panel as the geom
# pushes them (makeContent.gla_dodge): by the tallest label's height, kept
# half of one inside the panel, and under coord_flip() sideways, by the
# widest label's width and the gap. Only labels that reach over each other
# the other way are pushed apart together, and more of them than the panel
# has room for close up to fit it. A line is a fifth taller than its type
# and plotly steps each line after the first down by 1.3 of it. The sizes
# are in pixels and the labels are placed in the data's units, so each is
# turned into them over the panel's size.
plotly_dodge <- function(layout) {
  marks <- lapply(layout$annotations, function(a) a$.gla_dodge)
  group <- vapply(seq_along(marks), function(k) {
    a <- layout$annotations[[k]]
    if (is.null(marks[[k]])) NA_character_ else paste(marks[[k]]$layer, a$xref, a$yref)
  }, character(1))
  for (g in unique(group[!is.na(group)])) {
    at <- which(group == g)
    labels <- layout$annotations[at]
    mark <- marks[[at[1]]]
    panel <- plotly_panel_px(layout, labels[[1]]$xref, labels[[1]]$yref)
    sideways <- identical(mark$along, "x")
    range <- sort(as.numeric(panel[[mark$along]]$range))
    if (length(range) != 2) next
    box <- plotly_label_boxes(labels, panel)
    room <- if (sideways) panel$width else panel$height
    spacing <- (if (sideways) max(box$width) + mark$gap else max(box$height)) * diff(range) / room
    lower <- range[1] + spacing / 2
    upper <- range[2] - spacing / 2
    together <- if (!all(is.finite(unlist(box)))) {
      list(seq_along(at))
    } else if (sideways) {
      label_runs(box$bottom, box$height)
    } else {
      label_runs(box$left, box$width)
    }
    value <- vapply(labels, function(a) as.numeric(a[[mark$along]]), numeric(1))
    for (rows in together) {
      fit <- max(upper - lower, 0) / max(length(rows) - 1, 1)
      value[rows] <- separate_labels(value[rows], min(spacing, fit), lower, upper)
    }
    for (k in seq_along(at)) layout$annotations[[at[k]]][[mark$along]] <- value[k]
  }
  layout$annotations <- lapply(layout$annotations, function(a) {
    a$.gla_dodge <- NULL
    a
  })
  layout
}

# the box each end label is set in, in pixels of its panel from the
# panel's left and bottom: its width in its type and its height by its
# lines, and where its anchor and its shift put it
plotly_label_boxes <- function(labels, panel) {
  field <- function(name, default) {
    vapply(labels, function(a) as.numeric(a[[name]] %||% default), numeric(1))
  }
  size <- vapply(labels, function(a) as.numeric(a$font$size), numeric(1))
  text <- vapply(labels, function(a) as.character(a$text), character(1))
  lines <- pmax(lengths(strsplit(text, "\n|<br ?/?>")), 1)
  width <- plotly_text_width(text, size)
  height <- size * (1.2 + 1.3 * (lines - 1))
  along <- function(value, axis, room) {
    range <- sort(as.numeric(axis$range))
    if (length(range) != 2) return(rep(NA_real_, length(value)))
    (value - range[1]) / diff(range) * room
  }
  anchored <- function(name, sides) {
    (match(vapply(labels, function(a) a[[name]] %||% sides[2], character(1)), sides) - 1) / 2
  }
  data.frame(
    width = width, height = height,
    left = along(field("x", NA), panel$x, panel$width) + field("xshift", 0) -
      anchored("xanchor", c("left", "center", "right")) * width,
    bottom = along(field("y", NA), panel$y, panel$height) + field("yshift", 0) -
      anchored("yanchor", c("bottom", "middle", "top")) * height
  )
}

# the axes ggplotly() draws each panel on, named as it names them: an x
# axis per column and a y axis per row, or one per panel for a scale that
# facet_wrap() frees. One row per panel, in panel order.
plotly_panel_axes <- function(built) {
  lay <- built$layout$layout
  x <- lay$COL
  y <- lay$ROW
  free <- built$plot$facet$params$free
  if (inherits(built$plot$facet, "FacetWrap")) {
    if (isTRUE(free$x)) x <- as.integer(lay$PANEL)
    if (isTRUE(free$y)) y <- as.integer(lay$PANEL)
  }
  id <- function(prefix, i) paste0(prefix, ifelse(i == 1, "", i))
  out <- data.frame(x = id("x", x), y = id("y", y), stringsAsFactors = FALSE)
  out[order(as.integer(lay$PANEL)), , drop = FALSE]
}

# the height in pixels a chart is laid out for: the one the caller gave,
# the one it is known to be shown at, or the height gla_save() draws at.
# plotly places a legend by a share of the plot's height, so a legend that
# is not against the plot can only be put right for one height.
plotly_height <- function(layout) {
  plotly_pixels(layout$height) %||% plotly_pixels(plotly_shown("height")) %||% 440
}

# the width in pixels a chart's labels are fitted for, found as its height
# is, with the width gla_save() draws at where nothing is known
plotly_width <- function(layout) {
  plotly_pixels(layout$width) %||% plotly_pixels(plotly_shown("width")) %||% 880
}

# a size in pixels, where that is what it is
plotly_pixels <- function(size) {
  if (is.numeric(size) && length(size) == 1 && is.finite(size) && size > 0) size
}

# the height or the width a chart made now is shown at, where that can be
# known as it is made: in a Shiny output, the size the browser reports for
# the output, read without waiting on it, so a chart is not made again each
# time its output is resized; in a knitr chunk, the size the chunk gives a
# widget. Anywhere else (a viewer pane, a browser window it fills) only the
# browser knows.
plotly_shown <- function(side) {
  if (isNamespaceLoaded("shiny")) {
    output <- tryCatch(shiny::getCurrentOutputInfo(), error = function(e) NULL)
    if (is.function(output[[side]])) {
      return(tryCatch(shiny::isolate(output[[side]]()), error = function(e) NULL))
    }
  }
  if (isTRUE(getOption("knitr.in.progress")) && isNamespaceLoaded("knitr")) {
    option <- paste0("out.", side, ".px")
    return(tryCatch(knitr::opts_current$get(option)[[1]], error = function(e) NULL))
  }
  NULL
}

# the room in pixels each part of the frame takes as plotly draws it: a line
# of tick labels with its 2px off the axis, an axis title with its stand
# off, a row of the legend with the padding plotly gives it, and a strip
plotly_room <- function() {
  px <- function(role) gla_type()[[role]]$size
  list(tick = px("tick") + 4, axis_title = px("axis_title") + 12, standoff = 8,
       legend = ceiling(1.3 * px("label")) + 13, strip = ceiling(1.3 * px("label")) + 2,
       footer = 16, gap = 18)
}

# the eyebrow and title as one title block, the subtitle under it, and the
# footer as an annotation below the plot with its labels in bold. plotly
# gives each margin the room of the largest thing in it, not of all of them,
# so the margins are added up here: above the plot the title block, a legend
# along the top, the strips of a facet and an x axis drawn at the top; below
# it the axis, its title, a legend along the bottom and the footer.
plotly_chrome <- function(out, labels, ct) {
  roles <- gla_type()
  px <- function(role) roles[[role]]$size
  weight <- function(role) css_weight(roles[[role]]$weight)
  esc <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    gsub(">", "&gt;", x, fixed = TRUE)
  }
  span <- function(text, size, colour, weight = 400) {
    sprintf("<span style='font-size:%dpx;color:%s;font-weight:%d'>%s</span>",
            size, colour, weight, text)
  }
  given <- function(x) {
    if (is.null(x) || inherits(x, "waiver")) "" else paste(as.character(x), collapse = "\n")
  }
  title <- given(labels$title)
  eyebrow <- given(attr(labels$title, "eyebrow"))
  subtitle <- given(labels$subtitle)
  lines <- c(
    if (nzchar(eyebrow)) span(esc(eyebrow), px("eyebrow"), ct$text_muted, weight("eyebrow")),
    if (nzchar(title)) span(esc(title), px("title"), ct$text, weight("title")),
    if (nzchar(subtitle)) span(esc(subtitle), px("subtitle"), ct$text_muted, weight("subtitle"))
  )
  caption <- labels$caption
  footer <- if (!is.null(caption) && !inherits(caption, "waiver")) {
    # a caption given as several strings is drawn a line each
    parts <- strsplit(paste(as.character(caption), collapse = "\n"), "\n", fixed = TRUE)[[1]]
    parts <- vapply(parts, function(line) {
      head <- regmatches(line, regexpr(footer_label, line))
      if (length(head)) {
        rest <- trimws(substring(line, nchar(head) + 1))
        paste0("<b>", head, "</b> ", esc(rest))
      } else {
        esc(line)
      }
    }, character(1))
    paste(parts, collapse = "<br>")
  }
  # the title block as plotly sets it: the first line's baseline at the
  # pad, which carries that line's cap height to leave 16px clear above it,
  # and every line after it 1.3 of the title's size below the last,
  # whatever its own size. A title of one line plotly lowers by 0.7 of the
  # title's size, to put its top at the pad, so the pad gives that back.
  # Under the last baseline go that line's descenders, a quarter of its
  # size, and an 8px step.
  set <- c(eyebrow = eyebrow, title = title, subtitle = subtitle)
  set <- set[nzchar(set)]
  count <- sum(lengths(regmatches(set, gregexpr("\n", set, fixed = TRUE))) + 1)
  first <- if (length(set)) names(set)[1] else "subtitle"
  last <- if (length(set)) names(set)[length(set)] else "subtitle"
  baseline <- 16 + round(0.72 * px(first))
  block <- baseline + (count - 1) * 1.3 * px("title") + round(0.25 * px(last)) + 8
  out$x$layout$title <- list(
    text = paste(lines, collapse = "<br>"), x = 0, xref = "container", xanchor = "left",
    y = 1, yref = "container", yanchor = "top",
    pad = list(t = baseline - if (count == 1) 0.7 * px("title") else 0, l = 16),
    font = plotly_font(ct$text, "title")
  )
  layout <- out$x$layout
  room <- plotly_room()
  # the side a legend is drawn on, if one is: along the top it hangs from
  # its bottom edge, along the bottom from its top
  keyed <- any(vapply(out$x$data, function(trace) isTRUE(trace$showlegend), logical(1)))
  legend <- if (!keyed || !isTRUE(layout$showlegend)) {
    "none"
  } else if (!identical(layout$legend$orientation, "h")) {
    "right"
  } else if (identical(layout$legend$yanchor, "top")) {
    "bottom"
  } else {
    "top"
  }
  x_axes <- lapply(grep("^xaxis", names(layout), value = TRUE), function(key) layout[[key]])
  # the room an x axis takes on one side of the plot: its tick labels, a
  # line more for each break in them, and its title
  axis_room <- function(side) {
    on <- Filter(function(axis) identical(axis$side %||% "bottom", side), x_axes)
    labelled <- Filter(function(axis) {
      !isFALSE(axis$showticklabels) && !isFALSE(axis$visible)
    }, on)
    rows <- vapply(labelled, function(axis) {
      max(c(1, lengths(strsplit(as.character(axis$ticktext), "<br ?/?>|\n"))))
    }, numeric(1))
    titled <- any(vapply(on, function(axis) nzchar(axis$title$text %||% ""), logical(1)))
    ticks <- if (length(rows)) room$tick + (max(rows) - 1) * 1.3 * px("tick") else 0
    list(drawn = length(on) > 0, ticks = ticks, title = if (titled) room$axis_title else 0)
  }
  above <- axis_room("top")
  below <- axis_room("bottom")
  kind <- vapply(layout$annotations, plotly_annotation_kind, character(1))
  # a faceted chart's axis titles are annotations: the x axis's goes past
  # the tick labels on the side the axis is drawn, and the left margin holds
  # the y axis's whole
  for (i in which(kind == "x_title")) {
    a <- layout$annotations[[i]]
    if (above$drawn && !below$drawn) {
      a$y <- 1
      a$yanchor <- "bottom"
      a$yshift <- above$ticks + room$standoff - 2
      above$title <- room$axis_title
    } else {
      a$yshift <- -(below$ticks + room$standoff - 2)
      below$title <- room$axis_title
    }
    layout$annotations[[i]] <- a
  }
  for (i in which(kind == "y_title")) {
    reach <- abs(layout$annotations[[i]]$xshift %||% 0) + room$axis_title
    layout$margin$l <- max(layout$margin$l %||% 0, reach)
  }
  for (key in grep("^xaxis", names(layout), value = TRUE)) {
    if (nzchar(layout[[key]]$title$text %||% "")) layout[[key]]$title$standoff <- room$standoff
  }
  # a strip stands clear of an axis drawn over its panel: the strips of the
  # top row above the axis and its title, and under facet_wrap() with a free
  # x scale, where every panel has an axis of its own, the strips of the
  # rows below above theirs, in the room ggplotly() left under each row for
  # an axis at the bottom
  strips <- which(kind == "strip")
  if (length(strips)) {
    y <- vapply(layout$annotations[strips], function(a) as.numeric(a$y), numeric(1))
    over <- function(a) {
      any(vapply(x_axes, function(axis) {
        row <- layout[[sub("^y", "yaxis", axis$anchor %||% "y")]]$domain
        identical(axis$side, "top") && length(row) == 2 && length(axis$domain) == 2 &&
          abs(a$y - row[2]) < 1e-6 && a$x >= axis$domain[1] - 1e-6 && a$x <= axis$domain[2] + 1e-6
      }, logical(1)))
    }
    for (i in strips) {
      top <- y[match(i, strips)] >= max(y) - 1e-6
      lift <- (if (top || over(layout$annotations[[i]])) above$ticks else 0) +
        if (top) above$title else 0
      if (top || lift > 0) layout$annotations[[i]]$yshift <- lift
    }
  }
  over <- above$ticks + above$title + if (length(strips)) room$strip else 0
  top <- if (length(lines)) block else if (legend == "top") 8 else 16
  # a legend's own padding is the step between it and the title block, and
  # with no legend the block stands the container's 8px above the chart
  top <- top + if (legend == "top") room$legend else if (length(lines)) 8 else 0
  under <- below$ticks + below$title
  bottom <- under + if (legend == "bottom") room$legend else 0
  if (!is.null(footer)) {
    layout$annotations <- c(layout$annotations, list(list(
      text = footer, x = 0, y = 0, xref = "paper", yref = "paper", xanchor = "left",
      yanchor = "top", yshift = -(bottom + room$gap), showarrow = FALSE, align = "left",
      font = plotly_font(ct$text_muted, "caption")
    )))
    bottom <- bottom + room$gap + room$footer * length(parts)
  }
  layout$margin$t <- top + over
  layout$margin$b <- if (legend == "bottom" || !is.null(footer)) {
    bottom + 16
  } else {
    max(layout$margin$b %||% 0, under)
  }
  # a legend stands off the plot by what lies between them, as a share of
  # the plot's height
  plot <- max(plotly_height(layout) - layout$margin$t - layout$margin$b, 1)
  if (legend == "top") layout$legend$y <- 1 + over / plot
  if (legend == "bottom") layout$legend$y <- -under / plot
  out$x$layout <- layout
  out
}

# what an annotation ggplotly() made is: the title of an x or a y axis of a
# faceted chart, a strip over a panel, a strip beside a row of them, or
# something else
plotly_annotation_kind <- function(a) {
  turned <- !is.null(a$textangle) && a$textangle != 0
  if (identical(a$annotationType, "axis")) return(if (turned) "y_title" else "x_title")
  if (!identical(a$xref, "paper") || !identical(a$yref, "paper")) return("other")
  if (turned) "row_strip" else "strip"
}

# a stepped colour scale's bins as legend entries: one hidden marker per
# bin in the bin's colour, labelled with its range, highest first
plotly_bin_legend <- function(out, built, ct) {
  scale <- built$plot$scales$get_scales("fill") %||% built$plot$scales$get_scales("colour")
  if (is.null(scale) || !inherits(scale, "ScaleBinned")) return(out)
  if (identical(built$plot$theme$legend.position, "none")) return(out)
  bins <- bin_ranges(scale)
  if (is.null(bins)) return(out)
  colours <- scale$map(bins$mid)
  ranges <- bins$label
  # set on the built object itself: a trace added with plotly::add_trace()
  # is built again when the widget prints and loses its name and its point,
  # and a trace with neither draws no legend entry
  axis <- out$x$data[[1]]
  keys <- lapply(rev(seq_along(ranges)), function(i) {
    list(
      x = I(NA_real_), y = I(NA_real_), type = "scatter", mode = "markers",
      marker = list(color = colours[i], symbol = "square", size = 14),
      name = ranges[i], showlegend = TRUE, hoverinfo = "none",
      xaxis = axis$xaxis %||% "x", yaxis = axis$yaxis %||% "y"
    )
  })
  out$x$data <- c(out$x$data, keys)
  out$x$layout$showlegend <- TRUE
  out$x$layout$legend <- utils::modifyList(out$x$layout$legend %||% list(), list(
    orientation = "v", x = 1, y = 0.5, xanchor = "left", yanchor = "middle",
    traceorder = "normal", itemclick = FALSE, itemdoubleclick = FALSE, bgcolor = ct$surface
  ))
  out
}
