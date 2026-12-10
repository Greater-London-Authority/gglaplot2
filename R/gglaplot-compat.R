# The gglaplot API, kept so a script written against the old package runs
# against this one. Each function maps its old arguments onto the new one
# and says so once a session. The old theme names ("default", "inverse")
# and colour names ("blue", "ldndkpink") are translated to the tokens, so
# an old chart comes out in the current style rather than the 2019 colours.

# says once a session that a gglaplot name was used, and what it is now
superseded <- function(old, new, note = NULL) {
  rlang::inform(
    c(sprintf("`%s` is gglaplot's name. It still works; in gglaplot2 it is `%s`.", old, new),
      # where the new one is not a like for like swap
      "!" = note,
      i = "The Migrating from gglaplot article on the site has the full list."),
    class = "gglaplot2_superseded", .frequency = "once",
    .frequency_id = paste0("gglaplot2-superseded-", old)
  )
}

# "default"/"light" -> "light", "inverse"/"dark" -> "dark"
compat_theme <- function(gla_theme) {
  if (is.null(gla_theme)) return("light")
  switch(tolower(gla_theme),
    default = , light = "light",
    inverse = , dark = "dark",
    stop("gla_theme must be \"default\" or \"inverse\"", call. = FALSE)
  )
}

# gglaplot's colour names, under the names the tokens use
compat_colour_name <- function(x) {
  x <- tolower(x)
  aliases <- c(ldndkpink = "darkpink", dkpink = "darkpink", magenta = "darkpink",
               ldnpink = "pink", cyan = "blue", mustard = "yellow", mayoral = "blue")
  out <- ifelse(x %in% names(aliases), aliases[x], x)
  known <- c("blue", "darkpink", "green", "grey", "orange", "pink", "purple", "red",
             "turquoise", "yellow")
  bad <- out[!out %in% known]
  if (length(bad)) {
    stop("Unknown colour: ", paste(bad, collapse = ", "), ". Use one of ",
         paste(known, collapse = ", "), call. = FALSE)
  }
  unname(out)
}

# the token a colour name is drawn in on a chart
categorical_token <- function(colour) {
  ifelse(colour == "grey", "data-context", paste0("data-categorical-", colour))
}

# gla_pal() with gglaplot's arguments: palette_type, palette_name,
# main_colours, inc0, remove_margin and gla_theme. gla_pal() hands over n,
# theme and the dots; the type it was called with, and whether theme was
# given, are read from its frame, so a new argument beside an old one, or
# an old one given by position, is not lost.
compat_gla_pal <- function(n, theme, dots, caller = parent.frame()) {
  allowed <- c("gla_theme", "palette_type", "palette_name", "main_colours", "inc0", "remove_margin")
  types <- c("categorical", "quantitative", "highlight", "diverging")
  sets <- c("core", "light", "dark", "brand")
  named <- nzchar(rlang::names2(dots))
  rest <- dots[!named]
  dots <- dots[named]
  unknown <- setdiff(names(dots), allowed)
  if (length(unknown)) {
    stop("Unused arguments to gla_pal(): ", paste(unknown, collapse = ", "), call. = FALSE)
  }
  theme_given <- !eval(quote(missing(theme)), caller)
  if (is.character(n)) {
    # gglaplot's arguments by position, in its order. After the theme name
    # the palette type lands on n; with gla_theme given by name the type
    # comes first and it is the palette name that lands on n. Either way
    # the next is where theme is now.
    after <- c("palette_type", "palette_name", "main_colours", "n", "inc0", "remove_margin")
    if (length(n) == 1 && tolower(n) %in% sets) after <- after[-1]
    # theme as it was given, which may be a NULL for main_colours
    given <- c(list(n), if (theme_given) list(get("theme", caller)), rest)
    if (length(given) > length(after)) {
      stop("gla_pal() was given more arguments than gglaplot's gla_pal() took", call. = FALSE)
    }
    given <- stats::setNames(given, after[seq_along(given)])
    n <- given$n
    if (theme_given) {
      theme <- "light"
      theme_given <- FALSE
    }
    for (arg in setdiff(names(given), "n")) dots[[arg]] <- dots[[arg]] %||% given[[arg]]
  } else if (length(rest)) {
    stop("Name gglaplot's arguments to gla_pal(): ", paste(allowed, collapse = ", "), call. = FALSE)
  } else if (theme_given && is.null(dots$palette_type) && tolower(theme) %in% types) {
    # with n given by name, the palette type by position lands on theme
    dots$palette_type <- theme
    theme <- "light"
    theme_given <- FALSE
  }
  # the mode, where it was given, wins over the old theme name
  old_theme <- if (!is.null(dots$gla_theme)) compat_theme(dots$gla_theme)
  if (!is.null(old_theme) && !theme_given) theme <- old_theme
  theme <- match_mode(theme)
  if (is.null(dots$palette_type)) {
    # the type asked for stands for gglaplot's palette of that kind
    type <- get0("type", caller, inherits = FALSE)
    type <- if (is.character(type) && length(type) == 1) tolower(type) else "categorical"
    if (type %in% c("sex", "change")) {
      stop(sprintf("gglaplot had no \"%s\" palette, so its arguments do not apply to it. ", type),
           "Use theme = for the mode", call. = FALSE)
    }
    dots$palette_type <- if (type == "sequential") "quantitative" else type
  }
  palette_type <- tolower(dots$palette_type)
  palette_name <- tolower(dots$palette_name %||% "core")
  main <- dots$main_colours
  if (!is.null(main)) main <- compat_colour_name(main)
  inc0 <- isTRUE(dots$inc0)
  margin <- dots$remove_margin %||% "none"
  if (!palette_type %in% types) {
    stop("palette_type must be categorical, quantitative, highlight or diverging", call. = FALSE)
  }
  if (!palette_name %in% sets) {
    stop("palette_name must be core, light, dark or brand", call. = FALSE)
  }
  if (!is.null(dots$remove_margin) && !margin %in% c("left", "right", "both")) {
    stop("remove_margin must be left, right or both", call. = FALSE)
  }
  ramp <- palette_type %in% c("quantitative", "diverging")
  if (ramp && palette_name != "core") {
    # as in gglaplot, which built its ramps from the core colours alone
    stop("A ", palette_type, " palette is built from the core colours only, not palette_name = \"",
         palette_name, "\"", call. = FALSE)
  }
  superseded(
    sprintf("gla_pal(palette_type = \"%s\")", palette_type),
    switch(palette_type, categorical = "gla_pal(\"categorical\")",
           quantitative = "gla_pal(\"sequential\")", diverging = "gla_pal(\"diverging\")",
           highlight = "scale_colour_gla() with London against a comparator"),
    switch(palette_type,
           categorical = paste("Its colours are named, so a manual scale takes",
                               "`unname(gla_pal(\"categorical\", n))`."),
           quantitative = paste("That one runs light to dark and has 5 colours by default;",
                                "this runs dark to light and has 6."),
           diverging = paste("That one is red below and blue above, with a neutral middle",
                             "at an odd n; this is blue to dark pink."))
  )
  t <- function(x) unname(gla_token(x, theme))

  if (!ramp) {
    pal <- compat_colours(palette_name, main, theme)
    if (palette_type == "highlight") {
      n <- n %||% c(1, 5)
      if (length(n) != 2) {
        stop("For a highlight palette n is c(highlighted, context)", call. = FALSE)
      }
      if (n[1] > length(pal)) {
        warning("Only ", length(pal), " highlight colours are available; ", n[1],
                " were asked for", call. = FALSE)
        # the total holds, as it did in gglaplot: the rest are context
        n <- c(length(pal), sum(n) - length(pal))
      }
      return(c(pal[seq_len(n[1])], rep(t("data-context"), n[2])))
    }
    n <- n %||% min(6L, length(pal))
    if (length(n) != 1) stop("For a categorical palette n is one number", call. = FALSE)
    if (n > length(pal)) {
      warning("Only ", length(pal), " categorical colours are available; ", n, " were asked for",
              call. = FALSE)
      n <- length(pal)
    }
    return(pal[seq_len(n)])
  }
  if (palette_type == "quantitative") {
    main <- (main %||% "blue")[1]
    return(compat_ramp(main, n %||% 6, inc0, margin, theme))
  }
  main <- main %||% c("blue", "darkpink")
  if (length(main) != 2) stop("A diverging palette takes two colours", call. = FALSE)
  compat_diverge(main, n %||% 6, inc0, margin, theme)
}

# the colours a categorical or highlight palette draws on, the ones named
# in main_colours first. The light, dark and brand sets are gglaplot's, in
# its order and under its names, and main_colours picks from the set.
compat_colours <- function(palette_name, main, theme) {
  if (palette_name == "core") {
    pal <- unname(gla_pal("categorical", theme = theme))
    if (is.null(main)) return(pal)
    chosen <- unname(gla_token(categorical_token(main), theme))
    return(c(chosen, pal[!pal %in% chosen]))
  }
  set <- if (palette_name == "brand") {
    stats::setNames(gglaplot2::gla_brand[c("pink", "cyan", "darkpink", "mustard", "red")],
                    c("pink", "cyan", "dkpink", "mustard", "red"))
  } else {
    set <- unlist(gglaplot2::gla_colours)
    set <- set[grepl(paste0("_", palette_name, "$"), names(set))]
    stats::setNames(set, sub("_[a-z]+$", "", names(set)))
  }
  # main_colours has been put under the tokens' names, so the set is too
  own <- names(set)
  names(set) <- compat_colour_name(own)
  absent <- setdiff(main, names(set))
  if (length(absent)) {
    stop("The ", palette_name, " palette has no ", paste(absent, collapse = ", "), ". It has ",
         paste(own, collapse = ", "), call. = FALSE)
  }
  unname(c(set[main], set[!names(set) %in% main]))
}

# the palette-<colour>-* steps, dark to light as gglaplot ran them in both
# of its themes. The dark tokens are numbered the other way, 900 being the
# lightest, so the levels are counted from the other end there.
compat_steps <- function(colour, theme, drop_dark = FALSE, drop_light = FALSE) {
  levels <- seq(900, 200, by = -100)
  if (drop_dark) levels <- levels[-1]
  if (drop_light) levels <- levels[-length(levels)]
  compat_step(colour, levels, theme)
}

# the steps at the levels of the light ramp, or the dark ramp's steps of
# the same depth
compat_step <- function(colour, levels, theme) {
  if (theme == "dark") levels <- 1100 - levels
  unname(gla_token(paste0("palette-", colour, "-", levels), theme))
}

# n colours along a run of steps, in lower case as the tokens are
compat_blend <- function(steps, n) tolower(grDevices::colorRampPalette(steps)(n))

# a single-hue ramp of n colours, dark to light; with inc0 the last is the
# lightest step, standing for zero
compat_ramp <- function(colour, n, inc0, margin, theme) {
  steps <- compat_steps(colour, theme, drop_dark = margin %in% c("left", "both"),
                        drop_light = margin %in% c("right", "both"))
  if (inc0) {
    c(compat_blend(steps, n - 1), compat_step(colour, 100, theme))
  } else {
    compat_blend(steps, n)
  }
}

# two hues through the neutral midpoint; the midpoint is in the palette
# when inc0 is set. The counts are gglaplot's: a side with its margin off
# has one colour fewer than a side with it on, so n is odd when inc0 and
# the margins taken off add up to an odd number.
compat_diverge <- function(pair, n, inc0, margin, theme) {
  left <- margin %in% c("left", "both")
  right <- margin %in% c("right", "both")
  want_odd <- (inc0 + left + right) %% 2 == 1
  if ((n %% 2 == 1) != want_odd) {
    warning("For this combination of inc0 and remove_margin n must be ",
            if (want_odd) "odd" else "even", ". Returning ", n + 1, " colours instead of ", n,
            call. = FALSE)
    n <- n + 1
  }
  each <- n %/% 2 + ((left && right) || ((left || right) && !inc0))
  a <- compat_steps(pair[1], theme, drop_dark = left)
  b <- rev(compat_steps(pair[2], theme, drop_dark = right))
  c(compat_blend(a, each - left),
    if (inc0) unname(gla_token("data-neutral-0", theme)),
    compat_blend(b, each - right))
}

# theme_gla() with gglaplot's arguments. When any of them is given the
# others take gglaplot's defaults (no axis titles, no x gridlines), so a
# chart written against the old theme keeps its shape. theme_gla() hands
# over the dots, theme and legend; whether theme, gridlines and axis_titles
# were given is read from its frame, so a new argument beside an old one
# is kept.
compat_theme_args <- function(dots, theme, legend, caller = parent.frame()) {
  allowed <- c("gla_theme", "x_axis_title", "y_axis_title", "xgridlines", "free_y_facets",
               "y_label_length")
  unknown <- setdiff(names(dots), allowed)
  if (length(unknown)) {
    stop("Unused arguments to theme_gla(): ", paste(unknown, collapse = ", "), call. = FALSE)
  }
  if (!is.character(get0("base_family", caller, inherits = FALSE, ifnotfound = ""))) {
    # gglaplot's second argument was x_axis_title, where the family is now
    stop("After the theme name, name gglaplot's arguments to theme_gla(): ",
         "x_axis_title, y_axis_title, xgridlines, legend", call. = FALSE)
  }
  superseded("theme_gla(gla_theme = , x_axis_title = , xgridlines = )",
             "theme_gla(theme = , axis_titles = , gridlines = )")
  given <- function(arg) !eval(call("missing", as.name(arg)), caller)
  old_theme <- if (!is.null(dots$gla_theme)) compat_theme(dots$gla_theme)
  if (!is.null(old_theme) && !given("theme")) theme <- old_theme
  x <- isTRUE(dots$x_axis_title)
  y <- isTRUE(dots$y_axis_title)
  axis_titles <- if (given("axis_titles")) {
    get("axis_titles", caller)
  } else if (x && y) {
    "both"
  } else if (x) {
    "x"
  } else if (y) {
    "y"
  } else {
    "none"
  }
  gridlines <- if (given("gridlines")) {
    get("gridlines", caller)
  } else if (isTRUE(dots$xgridlines)) {
    "both"
  } else {
    "y"
  }
  if (is.logical(legend)) legend <- if (legend) "top" else "none"
  if (!is.null(dots$free_y_facets) || !is.null(dots$y_label_length)) {
    rlang::inform(
      "free_y_facets and y_label_length have no effect: tick labels sit beside the axis now.",
      .frequency = "once", .frequency_id = "gglaplot2-y-label-length"
    )
  }
  list(theme = theme, axis_titles = axis_titles, gridlines = gridlines, legend = legend)
}

#' gglaplot's functions
#'
#' The layers and helpers of gglaplot, kept so an old script runs here.
#' Each is the new function under the old name with the old arguments
#' translated, and each function says so once a session; `mm_to_pt`, the
#' ggproto objects and the plotly helpers ([ggla_plotly_settings()] and the
#' three it applies) say nothing. New code should use the gglaplot2 names,
#' which the Migrating from gglaplot article lists side by side. The old
#' names stay for the whole 0.x series: the last 0.x release warns on every
#' call and 1.0 removes them.
#'
#' @section What each one is now:
#' - `ggla_line()` is [geom_gla_line()].
#' - `ggla_highlight()` is [geom_gla_endpoint()] (`filter_type` is `where`),
#'   with `geom = GeomGLATextHighlight` it is [geom_gla_endlabel()].
#' - `ggla_labelline()` is [gla_reference_line()].
#' - `ggla_axisat0()` is [gla_zero_line()] with the axis extended to zero.
#' - `ggla_highlightarea()` is [annotate_gla_range()].
#' - `ggla_horizbar()` is [geom_gla_col()] with the category on `y` and
#'   `theme_gla(gridlines = "x")`.
#' - `ggla_sf()` is [geom_gla_sf()].
#' - `ggla_donut()` has no successor; it is kept as it was, on the tokens.
#' - `show_gla_pals()` is [gla_show_pal()].
#' - `left_align_labs()` does nothing: [theme_gla()] aligns the titles.
#' - `mm_to_pt` is the width of one CSS pixel in millimetres, the unit the
#'   design system specifies strokes in. It is 0.264, where gglaplot's was
#'   0.469, so a width written as a multiple of it is 56% of what it was.
#' - `GeomGLALine`, `GeomGLAPointHighlight`, `GeomGLATextHighlight`,
#'   `GeomGLAAnnotate` and `GeomGLASf` are the new ggproto objects under the
#'   old names. `StatHighlight` is [StatGlaEnd], taking `filter_type`,
#'   `x_filt` and `y_filt` as it did.
#'
#' `theme_gla()` and `gla_pal()` take their old arguments directly; see
#' their pages. A new argument given beside an old one is kept, so
#' `theme_gla(legend = FALSE, gridlines = "x")` has gridlines on x. In
#' `gla_pal()` the type given beside an old argument picks gglaplot's
#' palette of that kind, `"sequential"` being its `"quantitative"`, and the
#' old arguments may be given by position in gglaplot's order.
#'
#' @param mapping,data,stat,position,na.rm,show.legend,inherit.aes As in
#'   [ggplot2::layer()].
#' @param ... Passed on to the new function.
#' @param geom For `ggla_highlight()`, the geom that draws the point:
#'   `GeomGLAPointHighlight` (a marker) or `GeomGLATextHighlight` (a label).
#' @param filter_type Which point: `"end"`, `"start"`, `"max"`, `"min"` or
#'   `"xy"`.
#' @param x_filt,y_filt With `filter_type = "xy"`, the x and/or y value to
#'   keep.
#' @param x1,x2,y1,y2 For `ggla_labelline()`: `y1` alone is a horizontal
#'   line, `x1` alone a vertical one, all four a segment.
#' @param gla_theme `"default"` or `"inverse"`.
#' @param xmin,xmax,ymin,ymax The extent of a highlighted area.
#' @param to100 Draw a context bar to 100 behind each bar.
#' @param title Text for the centre of a donut.
#' @param base_size Font size for a donut's text.
#' @param inc_div Ignored; the diverging palette is always shown.
#' @param plot A ggplot.
#' @return A ggplot2 layer or list of layers, except `show_gla_pals()`, a
#'   ggplot, and `left_align_labs()`, its input.
#' @name gglaplot-compat
NULL

#' @rdname gglaplot-compat
#' @export
ggla_line <- function(mapping = NULL, data = NULL, stat = "identity", position = "identity",
                      na.rm = FALSE, show.legend = NA, inherit.aes = TRUE, ...) {
  superseded("ggla_line()", "geom_gla_line()")
  geom_gla_line(mapping = mapping, data = data, stat = stat, position = position, ...,
                na.rm = na.rm, show.legend = show.legend, inherit.aes = inherit.aes)
}

#' @rdname gglaplot-compat
#' @export
ggla_highlight <- function(mapping = NULL, data = NULL, geom = GeomGLAPointHighlight,
                           stat = "identity", position = "identity", ...,
                           filter_type = "end", x_filt = NULL, y_filt = NULL,
                           na.rm = FALSE, show.legend = FALSE, inherit.aes = TRUE) {
  superseded("ggla_highlight()", "geom_gla_endpoint() or geom_gla_endlabel()")
  if (!filter_type %in% c("end", "start", "max", "min", "xy")) {
    stop("filter_type must be end, start, max, min or xy", call. = FALSE)
  }
  ggplot2::layer(
    data = data, mapping = mapping, stat = StatGlaEnd, geom = geom, position = position,
    show.legend = show.legend, inherit.aes = inherit.aes,
    params = list(where = filter_type, x_filt = x_filt, y_filt = y_filt, na.rm = na.rm, ...)
  )
}

#' @rdname gglaplot-compat
#' @export
ggla_labelline <- function(x1 = NULL, x2 = NULL, y1 = NULL, y2 = NULL, gla_theme = "default") {
  superseded("ggla_labelline()", "gla_reference_line()")
  theme <- compat_theme(gla_theme)
  if (is.null(x1) && is.null(x2) && is.null(y2)) {
    return(gla_reference_line(y = y1, theme = theme))
  }
  if (is.null(y1) && is.null(y2) && is.null(x2)) {
    return(gla_reference_line(x = x1, theme = theme))
  }
  ggplot2::annotate("segment", x = x1, xend = x2, y = y1, yend = y2,
                    colour = unname(gla_token("data-context", theme)),
                    linewidth = px(2), linetype = "42")
}

#' @rdname gglaplot-compat
#' @export
ggla_axisat0 <- function(gla_theme = "default") {
  superseded("ggla_axisat0()", "gla_zero_line()")
  compat_theme(gla_theme)
  list(ggplot2::expand_limits(y = 0), gla_zero_line("y"))
}

#' @rdname gglaplot-compat
#' @export
ggla_highlightarea <- function(xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf,
                               gla_theme = "default") {
  superseded("ggla_highlightarea()", "annotate_gla_range()")
  annotate_gla_range(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
                     theme = compat_theme(gla_theme))
}

#' @rdname gglaplot-compat
#' @export
ggla_horizbar <- function(..., stat = "identity", position = "stack", to100 = FALSE,
                          gla_theme = "default") {
  superseded("ggla_horizbar()", "geom_gla_col() with the category on y")
  theme <- compat_theme(gla_theme)
  th <- theme_gla(theme = theme, gridlines = "x")
  c(
    if (isTRUE(to100)) {
      list(ggplot2::geom_col(ggplot2::aes(y = 100), width = 0.6,
                             fill = unname(gla_token("data-empty", theme))))
    },
    list(
      geom_gla_bar(..., stat = stat, position = position),
      ggplot2::coord_flip(),
      # after the flip the theme's x is the value axis across the page
      ggplot2::theme(
        panel.grid.major.x = th$panel.grid.major.x, panel.grid.major.y = th$panel.grid.major.y,
        axis.line.x = th$axis.line.x, axis.line.y = th$axis.line.y,
        axis.text.y = ggplot2::element_text(hjust = 1)
      )
    )
  )
}

#' @rdname gglaplot-compat
#' @export
ggla_sf <- function(mapping = ggplot2::aes(), data = NULL, stat = "sf", position = "identity",
                    na.rm = FALSE, show.legend = NA, inherit.aes = TRUE, ...) {
  superseded("ggla_sf()", "geom_gla_sf()")
  # the defaults by name or as the objects the names stand for
  default <- function(x, name, class) identical(x, name) || identical(class(x)[1], class)
  if (!default(stat, "sf", "StatSf") || !default(position, "identity", "PositionIdentity")) {
    warning("ggla_sf() draws with the sf stat at the identity position: `stat` and `position` ",
            "are ignored", call. = FALSE)
  }
  geom_gla_sf(mapping = mapping, data = data, ..., na.rm = na.rm, show.legend = show.legend,
              inherit.aes = inherit.aes)
}

#' @rdname gglaplot-compat
#' @export
ggla_donut <- function(mapping = NULL, data = NULL, stat = "count", title = NULL,
                       gla_theme = "default", base_size = 14, ...) {
  superseded("ggla_donut()", "ggla_donut() (it has no new name)")
  theme <- compat_theme(gla_theme)
  mapping <- mapping %||% ggplot2::aes()
  bar_mapping <- utils::modifyList(ggplot2::aes(x = 2), mapping)
  bar_mapping$label <- NULL
  label_mapping <- utils::modifyList(ggplot2::aes(x = 3), mapping)
  c(
    list(
      geom_gla_bar(mapping = bar_mapping, data = data, stat = stat, position = "stack",
                   width = 0.9, ...),
      ggplot2::coord_polar(theta = "y", direction = -1),
      ggplot2::xlim(0, 3.25),
      ggplot2::theme(
        panel.grid = ggplot2::element_blank(), axis.text = ggplot2::element_blank(),
        axis.line = ggplot2::element_blank(), axis.title = ggplot2::element_blank(),
        # theme_gla() sets the children of these, which a blank parent
        # does not reach
        panel.grid.major.x = ggplot2::element_blank(),
        panel.grid.major.y = ggplot2::element_blank(),
        panel.grid.minor = ggplot2::element_blank(),
        axis.text.x = ggplot2::element_blank(), axis.text.y = ggplot2::element_blank(),
        axis.line.x = ggplot2::element_blank(), axis.line.y = ggplot2::element_blank(),
        axis.title.x = ggplot2::element_blank(), axis.title.y = ggplot2::element_blank(),
        legend.position = "none"
      )
    ),
    if (!is.null(title)) {
      # the semibold of the theme's typeface, found when the plot is built
      list(ggplot2::annotate(
        text_geom("semibold"), x = 0, y = 0, label = title,
        colour = unname(gla_token("text", theme)), size = px_pt(base_size) / ggplot2::.pt,
        lineheight = 1.2
      ))
    },
    if ("label" %in% names(label_mapping)) {
      list(geom_gla_text(mapping = label_mapping, data = data, stat = stat,
                         position = ggplot2::position_stack(vjust = 0.5),
                         size = px_pt(base_size) / ggplot2::.pt))
    }
  )
}

#' @rdname gglaplot-compat
#' @export
show_gla_pals <- function(gla_theme = "default", inc_div = FALSE) {
  superseded("show_gla_pals()", "gla_show_pal()")
  gla_show_pal(theme = compat_theme(gla_theme))
}

#' @rdname gglaplot-compat
#' @export
left_align_labs <- function(plot) {
  superseded("left_align_labs()", "theme_gla(), which aligns the titles to the plot edge")
  plot
}

#' @rdname gglaplot-compat
#' @format NULL
#' @usage NULL
#' @export
mm_to_pt <- 0.75 / ggplot2::.pt

#' @rdname gglaplot-compat
#' @format NULL
#' @usage NULL
#' @export
GeomGLALine <- GeomGlaLine

#' @rdname gglaplot-compat
#' @format NULL
#' @usage NULL
#' @export
GeomGLAPointHighlight <- GeomGlaMarker

#' @rdname gglaplot-compat
#' @format NULL
#' @usage NULL
#' @export
GeomGLATextHighlight <- GeomGlaText

#' @rdname gglaplot-compat
#' @format NULL
#' @usage NULL
#' @export
GeomGLAAnnotate <- ggplot2::ggproto(
  "GeomGLAAnnotate", GeomGlaText,
  default_aes = ggplot2::aes(
    colour = ggplot2::from_theme(ink), family = ggplot2::from_theme(family),
    size = ggplot2::from_theme(fontsize), angle = 0, hjust = 0, vjust = 0,
    alpha = NA, fontface = 1, lineheight = 1.2
  )
)

# ggplot2's own object under gglaplot's name. It is bound when the package
# loads (zzz.R), so it is the geom of the ggplot2 installed and not a copy
# of the one this package was built against.
#' @rdname gglaplot-compat
#' @format NULL
#' @usage NULL
#' @export
GeomGLASf <- NULL

#' @rdname gglaplot-compat
#' @format NULL
#' @usage NULL
#' @export
StatHighlight <- ggplot2::ggproto(
  "StatHighlight", StatGlaEnd,
  # `filter_type` is gglaplot's name for `where`
  compute_group = function(data, scales, filter_type = NULL, x_filt = NULL, y_filt = NULL,
                           where = "end") {
    StatGlaEnd$compute_group(data, scales, where = filter_type %||% where, x_filt = x_filt,
                             y_filt = y_filt)
  }
)
