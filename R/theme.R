#' The GLA ggplot2 theme
#'
#' The non-data ink of a chart, from the design system's `chart-*` colour
#' tokens and its type roles. The plot sits on `chart-surface`,
#' gridlines are `chart-grid`, the axis line `chart-axis`, tick labels
#' `chart-label-muted` and the title `text`. The sizes, weights and line
#' heights are the roles' ([gla_type()]: title 20px semibold, subtitle 16,
#' ticks 14, caption 12) so a chart saved at 96 dpi matches a chart drawn
#' by the visualisation team's web components pixel for pixel, and the
#' space between the eyebrow, title, subtitle and footer is the chart
#' container's. These are the same tokens the dashboards draw their charts
#' with, so a static chart and a live one on the same page read as one
#' system.
#'
#' Titles, subtitle and caption are left-aligned to the plot edge. One axis
#' carries gridlines (the value axis, y on most charts) and the other the
#' axis line. Four gridlines is the design intent; pass
#' `scale_y_continuous(breaks = scales::breaks_extended(4))` or
#' [gla_breaks()] to get them. The y axis has no title by default, as on the
#' web charts, where the subtitle names the unit; `axis_titles` turns it on.
#'
#' Data defaults come with the theme too: with ggplot2 4 the geoms read
#' their default colour, line width and point size from the theme, and here
#' those are the design system's marks, a 2px `data-primary` line, a 1px
#' `chart-surface` edge on a bar, 14px annotation text in `chart-label`.
#' The `geom_gla_*()` layers draw on them; so do the plain ggplot2 geoms.
#'
#' @param base_size The tick size in CSS pixels. The other roles scale from
#'   it in the design system's proportions.
#' @param base_family Font family. The design system's typeface is Inter,
#'   bundled with the package; see [gla_font()] for when it is used.
#' @param theme `"light"` or `"dark"`. Dark reads the `-dark` tokens and is
#'   for a chart on an inverse surface, not a dark-mode device setting.
#'   Defaults to the mode set by [gla_mode()].
#' @param gridlines Which axis carries gridlines: `"y"`, `"x"`, `"both"` or
#'   `"none"`. Use `"x"` for horizontal bars.
#' @param legend Legend position: `"top"`, `"right"`, `"bottom"` or `"none"`.
#' @param axis_titles Which axis titles to show: `"x"` (the default, as on
#'   the web charts), `"y"`, `"both"` or `"none"`.
#' @param ... gglaplot's arguments, for a script written against it:
#'   `gla_theme` (`"default"` or `"inverse"`), `x_axis_title`,
#'   `y_axis_title`, `xgridlines` (each `TRUE` or `FALSE`), and
#'   `free_y_facets` and `y_label_length`, which no longer do anything.
#'   `legend` may be `TRUE` or `FALSE` as it was. When any of these is
#'   given the rest take gglaplot's defaults, so the old chart keeps its
#'   shape.
#' @return A ggplot2 theme.
#' @examples
#' library(ggplot2)
#' ggplot(gla_monthly[gla_monthly$series == "Variable A", ], aes(month, value)) +
#'   geom_gla_line() +
#'   labs(title = "Variable A has fallen since 2017", subtitle = "Monthly value, GBP") +
#'   theme_gla()
#' @export
theme_gla <- function(base_size = 14, base_family = gla_font(), theme = gla_mode(),
                      gridlines = c("y", "x", "both", "none"),
                      legend = c("top", "right", "bottom", "none"),
                      axis_titles = c("x", "y", "both", "none"), ...) {
  # the theme's own element, registered again if a reset has cleared it
  ensure_gla_theme_elements()
  # no family asked for and none to draw Inter with: the device's sans,
  # noted in the theme so that saving through ragg or svglite can put
  # Inter back
  fell_back <- missing(base_family) && !nzchar(base_family) &&
    !identical(getOption("gglaplot2.font", "auto"), "sans")
  dots <- list(...)
  if (is.character(base_size)) {
    # gglaplot's first argument was the theme name
    dots$gla_theme <- base_size
    base_size <- 14
  }
  if (length(dots) || is.logical(legend)) {
    old <- compat_theme_args(dots, if (is.character(theme)) theme[1] else "light", legend)
    theme <- old$theme
    gridlines <- old$gridlines
    legend <- old$legend
    axis_titles <- old$axis_titles
  }
  theme <- match_mode(theme)
  gridlines <- match.arg(gridlines)
  legend <- match.arg(legend)
  axis_titles <- match.arg(axis_titles)
  ct <- chart_tokens(theme)
  roles <- gla_type()
  # roles in points, scaled from the tick role
  pt <- function(role) px_pt(base_size * roles[[role]]$size / roles$tick$size)
  lh <- function(role) roles[[role]]$line_height
  fam <- function(weight) weight_font(weight, base_family)
  title <- fam(roles$title$weight)
  eyebrow <- fam(roles$eyebrow$weight)
  axis_title <- fam(roles$axis_title$weight)
  label <- fam(roles$label$weight)
  body <- fam(roles$tick$weight)
  text <- function(role, colour, ...) {
    ggplot2::element_text(colour = colour, size = pt(role), ...)
  }

  grid <- ggplot2::element_line(colour = ct$grid, linewidth = px(1))
  none <- ggplot2::element_blank()
  axis_line <- ggplot2::element_line(colour = ct$axis, linewidth = px(1))
  gap <- function(x) px_pt(x)

  ggplot2::theme_minimal(base_size = px_pt(base_size), base_family = body$family) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = ct$surface, colour = NA),
      panel.background = ggplot2::element_rect(fill = ct$surface, colour = NA),
      text = ggplot2::element_text(colour = ct$text, family = body$family),
      # the title group as the chart container lays it out: the title one
      # tight step (4px) under the eyebrow, the subtitle on the title's line
      # height, and the group 8px above the chart; the footer 8px below it
      plot.title = element_gla_title(
        colour = ct$text, size = pt("title"), family = title$family, face = title$face,
        lineheight = lh("title"), margin = ggplot2::margin(b = gap(4)),
        eyebrow = list(size = pt("eyebrow"), colour = ct$text_muted, family = eyebrow$family,
                       face = eyebrow$face, gap = gap(4))
      ),
      plot.subtitle = text("subtitle", ct$text_muted, lineheight = lh("subtitle"),
                           margin = ggplot2::margin(b = gap(8))),
      plot.caption = element_gla_caption(
        colour = ct$text_muted, size = pt("caption"), hjust = 0, lineheight = lh("caption"),
        margin = ggplot2::margin(t = gap(8)),
        label = list(family = body$family, face = "bold"), gap = gap(4)
      ),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      axis.text = text("tick", ct$label_muted),
      axis.text.x = ggplot2::element_text(margin = ggplot2::margin(t = gap(6))),
      axis.text.y = ggplot2::element_text(margin = ggplot2::margin(r = gap(8)), hjust = 1),
      axis.title = text("axis_title", ct$text_muted, family = axis_title$family,
                        face = axis_title$face),
      axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = gap(8))),
      axis.title.y = ggplot2::element_text(margin = ggplot2::margin(r = gap(8)), angle = 90),
      axis.ticks = none,
      axis.ticks.length = grid::unit(0, "pt"),
      panel.grid.minor = none,
      panel.grid.major.y = if (gridlines %in% c("y", "both")) grid else none,
      panel.grid.major.x = if (gridlines %in% c("x", "both")) grid else none,
      # the axis line goes on the axis that has no gridlines, where nothing
      # else draws the baseline
      axis.line.x = if (gridlines %in% c("y", "both")) none else axis_line,
      axis.line.y = if (gridlines %in% c("x", "both")) none else axis_line,
      legend.position = legend,
      legend.title = none,
      legend.text = text("label", ct$label, family = label$family, face = label$face),
      legend.justification = if (legend %in% c("top", "bottom")) "left" else "center",
      legend.location = "plot",
      legend.key.size = grid::unit(gap(16), "pt"),
      legend.key.spacing.x = grid::unit(gap(16), "pt"),
      legend.margin = ggplot2::margin(0, 0, 0, 0),
      legend.box.spacing = grid::unit(gap(12), "pt"),
      strip.text = text("axis_title", ct$text, family = axis_title$family, face = axis_title$face,
                        hjust = 0, margin = ggplot2::margin(b = gap(8))),
      panel.spacing = grid::unit(gap(24), "pt"),
      plot.margin = ggplot2::margin(gap(16), gap(16), gap(16), gap(16)),
      geom = ggplot2::element_geom(
        ink = ct$label, paper = ct$surface, accent = ct$primary,
        linewidth = px(2), borderwidth = px(1), linetype = 1, bordertype = 1,
        family = label$family, fontsize = pt("label"),
        pointsize = 1.5, pointshape = 19
      ),
      gglaplot2.fallback = fell_back
    ) +
    do.call(ggplot2::theme, c(
      list(),
      if (!axis_titles %in% c("x", "both")) list(axis.title.x = none),
      if (!axis_titles %in% c("y", "both")) list(axis.title.y = none)
    ))
}

#' The GLA theme for a map
#'
#' [theme_gla()] with the axes, gridlines and panel chrome removed, which
#' is all a choropleth or an outline map wants. The legend sits on the
#' right.
#'
#' @inheritParams theme_gla
#' @param legend Where the legend goes: `"right"`, `"top"`, `"bottom"` or
#'   `"none"`. The key of a stepped scale, [guide_gla_bins()], stays on
#'   the right whichever side is given, and `"none"` removes it.
#' @return A ggplot2 theme.
#' @examples
#' library(ggplot2)
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   ggplot(gla_boroughs) + geom_gla_sf() + theme_gla_map()
#' }
#' @export
theme_gla_map <- function(base_size = 14, base_family = gla_font(), theme = gla_mode(),
                          legend = c("right", "top", "bottom", "none")) {
  theme <- match_mode(theme)
  legend <- match.arg(legend)
  # the family is passed on only when one was given, so theme_gla() knows
  # whether it was asked for
  base <- if (missing(base_family)) {
    theme_gla(base_size, theme = theme, gridlines = "none", legend = legend,
              axis_titles = "none")
  } else {
    theme_gla(base_size, base_family, theme, gridlines = "none", legend = legend,
              axis_titles = "none")
  }
  base +
    ggplot2::theme(
      axis.text = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_blank(),
      axis.line = ggplot2::element_blank(),
      axis.line.x = ggplot2::element_blank(),
      axis.line.y = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank()
    )
}

#' Four breaks on the value axis
#'
#' The web charts ask for four ticks on the value axis, which keeps the
#' gridlines to three, four or five. Without an `accuracy` this is
#' `scales::breaks_extended(4)` under a name that says why.
#'
#' On an axis of whole counts that runs from 0 to 2 the four ticks fall on
#' the halves, and labels to whole numbers then print 0, 0, 1, 2, 2. Give
#' `accuracy` the smallest step the labels tell apart and the breaks keep
#' to multiples of it: the same breaks where they already are, otherwise
#' about as many drawn from the multiples the axis holds. An axis that
#' holds fewer than two multiples is finer than the accuracy, and its
#' breaks are left as they are.
#'
#' @param n Breaks to aim for.
#' @param accuracy The smallest step the axis labels tell apart, in the
#'   units of the data: `1` for whole numbers. Where the labels rescale the
#'   data it is the step before rescaling, so `0.01` for proportions
#'   labelled as whole per cents by [label_gla_percent()]. `NULL`, the
#'   default, keeps every break.
#' @return A breaks function for a continuous scale.
#' @examples
#' library(ggplot2)
#' ggplot(gla_yearly, aes(year, average, colour = series)) +
#'   geom_gla_line() +
#'   scale_y_continuous(breaks = gla_breaks()) +
#'   theme_gla()
#'
#' # whole numbers only on a short count axis
#' gla_breaks()(c(0, 2))
#' gla_breaks(accuracy = 1)(c(0, 2))
#' @export
gla_breaks <- function(n = 4, accuracy = NULL) {
  breaks <- scales::breaks_extended(n = n)
  if (is.null(accuracy)) {
    return(breaks)
  }
  if (!is.numeric(accuracy) || length(accuracy) != 1 || !is.finite(accuracy) || accuracy <= 0) {
    stop("`accuracy` must be one number above 0, such as 1 or 0.1.", call. = FALSE)
  }
  aim <- n
  # `n` is an argument so a scale's `n.breaks` reaches it, as it reaches
  # the breaks with no accuracy
  function(x, n = aim) {
    out <- scales::breaks_extended(n = n)(x)
    limits <- suppressWarnings(range(x, na.rm = TRUE))
    if (!all(is.finite(limits)) || limits[1] == limits[2]) {
      return(out)
    }
    # in steps of the accuracy, where a multiple of it is a whole number
    whole <- function(v) abs(v - round(v)) <= 1e-8 * pmax(1, abs(v))
    if (all(whole(out / accuracy))) {
      return(out)
    }
    first <- ceiling(limits[1] / accuracy - 1e-8)
    last <- floor(limits[2] / accuracy + 1e-8)
    held <- last - first + 1
    if (held < 2) {
      return(out)
    }
    if (held <= n + 1) {
      return(seq(first, last) * accuracy)
    }
    # the nice steps that are whole at every size: 2.5 is left out
    steps <- scales::breaks_extended(n = n, Q = c(1, 5, 2, 4, 3))(limits / accuracy)
    steps <- round(steps[whole(steps)])
    if (sum(steps >= first & steps <= last) >= 2 && length(steps) <= n + 2) {
      return(steps * accuracy)
    }
    # failing that, every second, fifth or tenth multiple, counted from 0
    by <- held / (n + 1)
    by <- c(1, 2, 5, 10)[findInterval(by / 10^floor(log10(by)), c(1, 2, 5, 10),
                                      left.open = TRUE) + 1] * 10^floor(log10(by))
    seq(ceiling(first / by) * by, last, by = by) * accuracy
  }
}
