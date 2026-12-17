#' GLA colour and fill scales for ggplot2
#'
#' Discrete scales colour the series the way the visualisation team's charts
#' do. `type = "auto"`, the default, reads the level names: London against
#' one comparator is primary against context grey, Domestic against
#' International and Inner against Outer are primary against secondary, and
#' anything else takes the categorical palette in order (see
#' [gla_series_colours()]). `"categorical"` is the palette in order with no
#' reading of names. `"sex"` maps women and men by level name so the colours
#' never swap, and `"change"` a rise and a fall. Both read a name whatever
#' its case and the space around it. `"sex"` reads `Women`, `Woman`,
#' `Female`, `Females`, `Girls`, `Girl` and `F` as women, and `Men`, `Man`,
#' `Male`, `Males`, `Boys`, `Boy` and `M` as men. `"change"` reads `Up`,
#' `Rise`, `Rises`, `Rising`, `Rose`, `Increase`, `Increases`,
#' `Increasing`, `Increased` and `Higher` as up, and `Down`, `Fall`,
#' `Falls`, `Falling`, `Fell`, `Decrease`, `Decreases`, `Decreasing`,
#' `Decreased` and `Lower` as down. Any other level, `Persons`, `All`,
#' `Total` or `No change`, is the rest of the chart: it is drawn in the
#' `data-context` grey and has its key in the legend.
#'
#' Continuous scales, `scale_colour_gla_c()` and `scale_fill_gla_c()`, use
#' the sequential or diverging ramp. The diverging one puts its neutral grey
#' at `midpoint`, not at the middle of the data.
#'
#' Binned scales, `scale_colour_gla_b()` and `scale_fill_gla_b()`, are the
#' stepped ramps the web maps use and the choice for a choropleth, where a
#' reader matches an area to a step in the legend. The sequential one cuts
#' the blue ramp into as many steps as there are bins; `steps = 5` fixes
#' the count at five bins of one rounded width, from a round number at or
#' below the data. The diverging one
#' counts its bins out from `midpoint` in equal steps, so zero is always a
#' break, and colours each side from a ramp of the longer side's length:
#' one step below the midpoint is as deep a red as one step above is a
#' blue, and a side with fewer bins stops at a lighter colour rather than
#' stretching to the darkest. A bin that holds the midpoint takes the
#' neutral. A value on a break falls in the bin that ends at it, so an area
#' at exactly the midpoint is drawn with the falls; `right = FALSE` puts it
#' in the bin that starts there. Breaks, labels and limits are ggplot2's;
#' where one area is far from the rest, set `limits` and the values beyond
#' take the end step, which a note on the chart should say; a break
#' beyond the limits is left out, and limits with no width (every value
#' the same) are one bin, on a diverging scale in the colour of its side
#' of the midpoint. `steps` fixes how many bins each
#' side has: `steps = 3` is three below and three above, `steps = c(2, 4)`
#' two below and four above. Each side then takes its own step width,
#' rounded up to 1, 2, 2.5, 3, 4 or 5 times a power of ten, so a small rise
#' beside a large fall gets narrow blue steps rather than being stretched;
#' with `limits` set, the steps divide them exactly, and limits wholly on
#' one side of the midpoint are cut into that side's count. The count holds
#' as the data changes, where `breaks` would need resetting. Equal steps
#' are cut in the data's units, so on a log scale they need `limits` above
#' zero.
#'
#' `method` classes the bins by the distribution instead of in equal
#' steps: `"jenks"` natural breaks, `"quantile"`, `"boxplot"`, `"sd"`,
#' `"headtails"` or `"geometric"`, as [gla_class_breaks()] describes them,
#' with `steps` as the number of bins (three a side for a diverging scale
#' unless set). The breaks are put in the gaps between the classes at the
#' coarsest precision that moves no area, the limits widen to it, and the
#' legend prints at it. Classed breaks follow the data, so they suit a
#' one-off read of one month's map and not a series: the same value can
#' land in a different bin next month. For a series keep the default equal
#' steps, with `limits`, or set `breaks`.
#'
#' Both ramps draw their guide vertical on the right, whatever legend
#' position the theme sets, because a ramp reads top to bottom and the
#' theme's top position is for series keys. The binned scales draw
#' [guide_gla_bins()], a swatch per bin labelled with its range; the
#' continuous ones a colour bar. `theme_gla(legend = "none")` still hides
#' it, and a `guide` passed to the scale wins.
#'
#' Missing values take `data-empty` unless `na.value` says otherwise.
#' `scale_color_*` spellings are provided as aliases.
#'
#' @param type A palette as above. Discrete scales take `"auto"`,
#'   `"categorical"`, `"sex"` or `"change"`; continuous and binned ones
#'   `"sequential"` or `"diverging"`.
#' @param theme `"light"` or `"dark"`. Defaults to the mode set by [gla_mode()].
#' @param midpoint For the diverging scales, the value the neutral sits at
#'   and the bins are counted from. Default 0.
#' @param steps For the binned scales, how many bins to cut. The
#'   sequential scale takes one number. The diverging scale takes the count
#'   each side of the midpoint: one number for both sides or
#'   `c(below, above)`. `NULL`, the default, takes ggplot2's step; for the
#'   diverging scale it is counted out from the midpoint.
#' @param method For the binned scales, how the bins are cut: `"equal"`,
#'   the default, in equal steps; or a classification by the distribution,
#'   `"jenks"`, `"quantile"`, `"boxplot"`, `"sd"`, `"headtails"` or
#'   `"geometric"`, see [gla_class_breaks()].
#' @param ... Passed to the underlying ggplot2 scale.
#' @return A ggplot2 scale.
#' @examples
#' library(ggplot2)
#' ggplot(gla_yearly, aes(year, average, colour = series)) +
#'   geom_gla_line() +
#'   scale_colour_gla() +
#'   theme_gla()
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   b <- gla_boroughs
#'   b$change <- seq(-12, 4, length.out = nrow(b))
#'   ggplot(b) +
#'     geom_gla_sf(aes(fill = change)) +
#'     scale_fill_gla_b("diverging", name = NULL) +
#'     theme_gla_map()
#' }
#' @name scale_gla
NULL

# a discrete scale that colours by level name rather than by position, so
# the series rules can see what the levels are
ScaleDiscreteGla <- ggplot2::ggproto(
  "ScaleDiscreteGla", ggplot2::ScaleDiscrete,
  theme_mode = "light",
  map = function(self, x, limits = self$get_limits()) {
    limits <- limits[!is.na(limits)]
    pal <- gla_series_colours(limits, self$theme_mode)
    cols <- unname(pal[match(as.character(x), limits)])
    ifelse(is.na(cols), self$na.value, cols)
  }
)

# a discrete scale whose colours belong to level names, women and men or up
# and down, read whatever their case and the space around them. A level the
# palette does not read, "Persons" or "No change", is the rest of the chart
# and takes the context grey, with its key in the legend like any level.
ScaleDiscreteGlaNamed <- ggplot2::ggproto(
  "ScaleDiscreteGlaNamed", ggplot2::ScaleDiscrete,
  named = NULL,
  other = NA_character_,
  map = function(self, x, limits = self$get_limits()) {
    limits <- as.character(limits[!is.na(limits)])
    plain <- function(v) tolower(gsub("\\s+", " ", trimws(v)))
    cols <- unname(self$named)[match(plain(limits), names(self$named))]
    cols[is.na(cols)] <- self$other
    cols <- cols[match(as.character(x), limits)]
    ifelse(is.na(cols), self$na.value, cols)
  }
)

# the level names the sex and change palettes read, in lower case, under
# the palette name whose colour each takes
named_levels <- function(type) {
  switch(type,
    sex = list(
      Women = c("women", "woman", "female", "females", "girls", "girl", "f"),
      Men = c("men", "man", "male", "males", "boys", "boy", "m")
    ),
    change = list(
      up = c("up", "rise", "rises", "rising", "rose", "increase", "increases", "increasing",
             "increased", "higher"),
      down = c("down", "fall", "falls", "falling", "fell", "decrease", "decreases", "decreasing",
               "decreased", "lower")
    )
  )
}

.gla_discrete <- function(aesthetic, type, theme, ...) {
  args <- list(...)
  args$na.value <- args$na.value %||% unname(gla_token("data-empty", theme))
  if (type == "auto") {
    sc <- rlang::exec(ggplot2::discrete_scale, aesthetic,
                      palette = function(n) gla_pal("categorical", n, theme),
                      super = ScaleDiscreteGla, !!!args)
    sc$theme_mode <- theme
    return(sc)
  }
  if (type == "categorical") {
    pal <- gla_pal(type, theme = theme)
    return(rlang::exec(ggplot2::discrete_scale, aesthetic, palette = function(n) {
      if (n > length(pal)) {
        stop(sprintf("The categorical palette has %d colours; the data has %d levels. %s",
                     length(pal), n, "Fold the categories"), call. = FALSE)
      }
      unname(pal[seq_len(n)])
    }, !!!args))
  }
  pal <- gla_pal(type, theme = theme)
  sc <- rlang::exec(ggplot2::discrete_scale, aesthetic,
                    palette = function(n) unname(pal[seq_len(n)]),
                    super = ScaleDiscreteGlaNamed, !!!args)
  reads <- named_levels(type)
  sc$named <- stats::setNames(rep(unname(pal[names(reads)]), lengths(reads)),
                              unlist(reads, use.names = FALSE))
  sc$other <- unname(gla_token("data-context", theme))
  sc
}

#' @rdname scale_gla
#' @export
scale_colour_gla <- function(type = c("auto", "categorical", "sex", "change"),
                             theme = gla_mode(), ...) {
  .gla_discrete("colour", match.arg(type), match_mode(theme), ...)
}

#' @rdname scale_gla
#' @export
scale_fill_gla <- function(type = c("auto", "categorical", "sex", "change"),
                           theme = gla_mode(), ...) {
  .gla_discrete("fill", match.arg(type), match_mode(theme), ...)
}

# a ramp reads top to bottom, so its guide stands on the right whatever the
# theme's legend position; the theme's "none" still hides it. A scale given
# `breaks = NULL` has no guide, as ggplot2's own.
ramp_guide <- function(args, guide) {
  if ("breaks" %in% names(args) && is.null(args$breaks)) return(args$guide %||% "none")
  args$guide %||% guide
}

# a smooth ramp; the diverging one rescaled so the midpoint, not the middle
# of the data, is the neutral. The rescaler sees transformed values, so the
# midpoint is transformed to meet them.
.gla_continuous <- function(aesthetic, type, theme, midpoint, ...) {
  args <- list(...)
  args$guide <- ramp_guide(args, ggplot2::guide_colourbar(position = "right",
                                                          direction = "vertical"))
  args$na.value <- args$na.value %||% unname(gla_token("data-empty", theme))
  if (type == "diverging") {
    mid <- scales::as.transform(args$transform %||% args$trans %||% "identity")$transform(midpoint)
    args$rescaler <- args$rescaler %||% function(x, to = c(0, 1), from = range(x, na.rm = TRUE)) {
      scales::rescale_mid(x, to, from, mid = mid)
    }
  }
  rlang::exec(ggplot2::continuous_scale, aesthetic,
              palette = scales::pal_gradient_n(gla_pal(type, theme = theme)), !!!args)
}

#' @rdname scale_gla
#' @export
scale_colour_gla_c <- function(type = c("sequential", "diverging"),
                               theme = gla_mode(), midpoint = 0, ...) {
  .gla_continuous("colour", match.arg(type), match_mode(theme), midpoint, ...)
}

#' @rdname scale_gla
#' @export
scale_fill_gla_c <- function(type = c("sequential", "diverging"),
                             theme = gla_mode(), midpoint = 0, ...) {
  .gla_continuous("fill", match.arg(type), match_mode(theme), midpoint, ...)
}

# a binned scale cut into a fixed number of bins of one rounded width,
# starting from a multiple of that width at or below the data
ScaleBinnedGlaSequential <- ggplot2::ggproto(
  "ScaleBinnedGlaSequential", ggplot2::ScaleBinned,
  steps = NULL,
  method = "equal",
  seen = NULL,
  train = function(self, x) {
    ggplot2::ggproto_parent(ggplot2::ScaleBinned, self)$train(x)
    if (!identical(self$method, "equal")) self$seen <- c(self$seen, x[is.finite(x)])
  },
  get_breaks = function(self, limits = self$get_limits()) {
    if (!inherits(self$breaks, "waiver") || !self$nice.breaks) {
      return(ggplot2::ggproto_parent(ggplot2::ScaleBinned, self)$get_breaks(limits))
    }
    if (!identical(self$method, "equal") && length(self$seen)) {
      return(classed_breaks(self, NULL, 5))
    }
    if (is.null(self$steps)) {
      return(ggplot2::ggproto_parent(ggplot2::ScaleBinned, self)$get_breaks(limits))
    }
    if (self$is_empty() || !all(is.finite(limits))) return(numeric())
    transformation <- self$get_transformation()
    lim <- sort(transformation$inverse(limits))
    if (scales::zero_range(lim)) lim <- lim + c(-0.05, 0.05)
    n <- self$steps
    if (is.null(self$limits)) {
      # the rounded width whose grid, started at or below the data, still
      # reaches the top of it in n bins
      width <- nice_step(diff(lim) / n)
      lower <- floor(lim[1] / width + 1e-9) * width
      while (lower + n * width < lim[2] - 1e-9 * width) {
        width <- nice_step(width * (1 + 1e-6))
        lower <- floor(lim[1] / width + 1e-9) * width
      }
      lim <- snap(c(lower, lower + n * width), width)
      self$limits <- held_limits(transformation, lim)
    } else {
      width <- diff(lim) / n
    }
    breaks <- snap(lim[1] + width * seq_len(n - 1), width)
    self$breaks <- breaks
    transformation$transform(breaks)
  },
  # trained on nothing but missing values the limits are infinite, so the
  # rescaled edges would be NaN and cut() refuses them from R 4.6.1
  map = function(self, x, limits = self$get_limits()) {
    if (self$after.stat) return(x)
    if (!all(is.finite(limits))) return(rep(self$na.value, length(x)))
    breaks <- self$get_breaks(limits)
    if (missing(limits)) limits <- self$get_limits()
    edges <- bin_edges(limits, breaks)
    cuts <- self$rescale(edges, limits)
    pal <- self$palette.cache
    if (is.null(pal)) {
      # limits with no width hold one bin
      pal <- self$palette(if (length(cuts) > 1) cuts[-1] - diff(cuts) / 2 else 0.5)
      self$palette.cache <- pal
    }
    scaled <- pal[bin_index(self, x, limits, cuts)]
    ifelse(!is.na(scaled), scaled, self$na.value)
  }
)

# a binned scale whose bins count out from the midpoint and whose colours
# come from where each bin sits against it
ScaleBinnedGlaDiverging <- ggplot2::ggproto(
  "ScaleBinnedGlaDiverging", ggplot2::ScaleBinned,
  midpoint = 0,
  theme_mode = "light",
  steps = NULL,
  method = "equal",
  seen = NULL,
  train = function(self, x) {
    ggplot2::ggproto_parent(ggplot2::ScaleBinned, self)$train(x)
    if (!identical(self$method, "equal")) self$seen <- c(self$seen, x[is.finite(x)])
  },
  # ggplot2's default breaks, then the same step counted out from the
  # midpoint so it is always a break; without limits from the caller the
  # limits widen to whole bins, as ggplot2's do. With steps, each side is
  # cut into that many bins of its own rounded width, or of the width that
  # divides limits the caller set. With a method, each side is classed by
  # the values the scale was trained on.
  get_breaks = function(self, limits = self$get_limits()) {
    if (!inherits(self$breaks, "waiver") || !self$nice.breaks) {
      return(ggplot2::ggproto_parent(ggplot2::ScaleBinned, self)$get_breaks(limits))
    }
    if (!identical(self$method, "equal") && length(self$seen)) {
      return(classed_breaks(self, self$midpoint, c(3, 3)))
    }
    if (self$is_empty() || !all(is.finite(limits))) return(numeric())
    transformation <- self$get_transformation()
    lim <- sort(transformation$inverse(limits))
    if (scales::zero_range(lim)) lim <- lim + c(-0.05, 0.05)
    mid <- self$midpoint
    if (!is.null(self$steps)) {
      n <- rep_len(self$steps, 2)
      fixed <- !is.null(self$limits)
      # limits set wholly on one side of the midpoint leave the other side
      # no bins, and the side they hold is counted from its edge
      from <- if (fixed) min(max(mid, lim[1]), lim[2]) else mid
      width <- function(extent, k) if (fixed) extent / k else nice_step(extent / k)
      down <- width(max(from - lim[1], 0), n[1])
      up <- width(max(lim[2] - from, 0), n[2])
      if (!fixed) {
        lim <- snap(c(mid - n[1] * down, mid + n[2] * up), max(down, up))
        self$limits <- held_limits(transformation, lim)
      }
      breaks <- c(from - down * seq_len(n[1] - 1), from, from + up * seq_len(n[2] - 1))
      widths <- c(down, up)
      breaks <- snap(breaks, min(widths[widths > 0], Inf))
      breaks <- sort(unique(breaks[breaks > lim[1] & breaks < lim[2]]))
      self$breaks <- breaks
      return(transformation$transform(breaks))
    }
    step <- break_step(lim, self$n.breaks %||% 5)
    step <- snap(step, step)
    steps_out <- function(x, f) f(round((x - mid) / step, 8))
    if (is.null(self$limits)) {
      lim <- snap(mid + step * c(steps_out(lim[1], floor), steps_out(lim[2], ceiling)), step)
      self$limits <- held_limits(transformation, lim)
    }
    breaks <- snap(mid + step * seq(steps_out(lim[1], ceiling), steps_out(lim[2], floor)), step)
    breaks <- breaks[breaks > lim[1] & breaks < lim[2]]
    self$breaks <- breaks
    transformation$transform(breaks)
  },
  map = function(self, x, limits = self$get_limits()) {
    if (self$after.stat) return(x)
    breaks <- self$get_breaks(limits)
    if (missing(limits)) limits <- self$get_limits()
    if (!all(is.finite(limits))) return(rep(self$na.value, length(x)))
    edges <- bin_edges(limits, breaks)
    x_binned <- bin_index(self, x, limits, self$rescale(edges, limits))
    pal <- self$palette.cache
    if (is.null(pal)) {
      # each bin's ends in the data's units, the lower first, which a
      # reversing transformation swaps
      ends <- self$get_transformation()$inverse(edges)
      # limits with no width hold one bin
      if (length(ends) == 1) ends <- rep(ends, 2)
      a <- ends[-length(ends)]
      b <- ends[-1]
      pal <- diverging_bin_colours(pmin(a, b), pmax(a, b), self$midpoint, self$theme_mode)
      self$palette.cache <- pal
    }
    scaled <- pal[x_binned]
    ifelse(!is.na(scaled), scaled, self$na.value)
  }
)

# the edges of the bins a stepped scale draws, lowest first: its limits and
# the breaks between them. A break beyond the limits bounds no bin a value
# is drawn in. Kept as an edge it would take a step of the ramp, and with
# it the values squished onto the limit beside it, which the legend has no
# key for. Limits with no width, or a floating-point hair of it that
# rescaling reads as none, are one edge: the one value the scale holds.
bin_edges <- function(limits, breaks) {
  if (scales::zero_range(as.numeric(limits))) return(limits[1])
  breaks <- breaks[is.finite(breaks) & breaks > min(limits) & breaks < max(limits)]
  sort(unique(c(limits[1], breaks, limits[2])))
}

# the bin each value falls in, counted from the low end, given the rescaled
# edges; values beyond the limits go where the scale's `oob` sends them.
# Limits with no width are one bin, which holds the values on them.
bin_index <- function(scale, x, limits, cuts) {
  x <- scale$oob(x, range = limits)
  if (length(cuts) < 2) {
    on <- abs(x - limits[1]) <= abs(diff(limits)) + 1000 * .Machine$double.eps * abs(limits[1])
    bin <- rep(NA_integer_, length(x))
    bin[!is.na(x) & on] <- 1L
    return(bin)
  }
  cut(scale$rescale(x, limits), cuts, labels = FALSE, include.lowest = TRUE, right = scale$right)
}

# the breaks a classed scale draws, worked out once from the values it was
# trained on and then held as fixed breaks; the limits widen to the breaks'
# precision unless the caller set them, and stop at the data where that
# precision runs outside what the transformation takes (below one on a log
# scale)
classed_breaks <- function(self, midpoint, default_steps) {
  transformation <- self$get_transformation()
  fixed <- if (!is.null(self$limits)) sort(transformation$inverse(self$limits))
  values <- transformation$inverse(self$seen)
  breaks <- gla_class_breaks(values, self$method, n = self$steps %||% default_steps,
                             midpoint = midpoint, limits = fixed)
  if (is.null(self$limits)) {
    lim <- attr(breaks, "limits")
    out <- !is.finite(suppressWarnings(transformation$transform(lim)))
    lim[out] <- range(values)[out]
    self$limits <- sort(transformation$transform(lim))
  }
  self$breaks <- as.numeric(breaks)
  transformation$transform(self$breaks)
}

# limits worked out in the data's units, held as the scale holds them: in
# its own units, lowest first, so on a reversed scale the data's highest.
# Equal steps that run outside what the transformation takes, below zero
# on a log scale, stop with a message rather than paint every area missing.
held_limits <- function(transformation, lim) {
  out <- suppressWarnings(transformation$transform(lim))
  if (!all(is.finite(out))) {
    stop(sprintf(paste0("The equal steps run from %s to %s, outside what the %s transformation ",
                        "takes. Set `limits` inside it, or `breaks`."),
                 format(lim[1]), format(lim[2]), transformation$name), call. = FALSE)
  }
  sort(out)
}

# breaks worked out by arithmetic carry its error, 0.1 * 3 is not 0.3, and
# a value on a printed break would land on either side of it by chance;
# rounded far below the step they are the numbers the legend prints
snap <- function(x, step) {
  if (!length(x) || !is.finite(step) || step <= 0) return(x)
  round(x, max(0, 6 - floor(log10(step))))
}

# a step of 1, 2, 2.5, 3, 4 or 5 times a power of ten, the first at or
# above x, so a side of fixed bins wastes as little of its end bin as it can
nice_step <- function(x) {
  if (x <= 0) return(0)
  p <- 10^floor(log10(x))
  steps <- c(1, 2, 2.5, 3, 4, 5, 10)
  p * steps[which(steps >= x / p - 1e-9)[1]]
}

# the step ggplot2's extended breaks would use over these limits
break_step <- function(limits, n) {
  ext <- scales::breaks_extended(n)(limits)
  if (length(ext) >= 2) min(diff(ext)) else diff(limits)
}

# colours for bins by where they sit against the midpoint: those below it
# red, those above blue, a bin that holds it the neutral. Each side's steps
# run outward from the midpoint whatever order the bins come in.
diverging_bin_colours <- function(lo, hi, midpoint, theme) {
  tol <- 1e-8 * max(abs(c(lo, hi)), 1)
  down <- hi <= midpoint + tol
  up <- lo >= midpoint - tol
  # a bin with no width, on the midpoint itself, is on neither side
  on <- lo == hi & down & up
  down <- down & !on
  up <- up & !on
  steps <- diverging_steps(c(sum(down), sum(up)), theme)
  out <- rep(unname(gla_token("data-neutral-0", theme)), length(lo))
  out[down] <- steps[rank(lo[down], ties.method = "first")]
  out[up] <- steps[sum(down) + rank(lo[up], ties.method = "first")]
  out
}

.gla_binned <- function(aesthetic, type, theme, midpoint, steps, method, ...) {
  args <- list(...)
  args$guide <- ramp_guide(args, guide_gla_bins())
  args$na.value <- args$na.value %||% unname(gla_token("data-empty", theme))
  method <- match.arg(method, c("equal", "jenks", "quantile", "boxplot", "sd", "headtails",
                                "geometric"))
  if (!is.null(steps)) {
    sides <- if (type == "diverging") 1:2 else 1
    whole <- is.numeric(steps) && length(steps) %in% sides &&
      all(steps >= 1 & steps == round(steps))
    if (!whole) {
      stop(if (type == "diverging") {
        "`steps` must be a whole number of bins, one for both sides or c(below, above)"
      } else {
        "`steps` must be one whole number of bins for the sequential scale"
      }, call. = FALSE)
    }
  }
  if (type == "sequential") {
    sc <- rlang::exec(ggplot2::binned_scale, aesthetic,
                      palette = function(x) ramp_steps("blue", length(x), c(200, 900), theme),
                      super = ScaleBinnedGlaSequential, !!!args)
    sc$steps <- steps
    sc$method <- method
    return(sc)
  }
  sc <- rlang::exec(ggplot2::binned_scale, aesthetic,
                    palette = function(x) rep(NA_character_, length(x)),
                    super = ScaleBinnedGlaDiverging, !!!args)
  sc$midpoint <- midpoint
  sc$theme_mode <- theme
  sc$steps <- steps
  sc$method <- method
  sc
}

#' @rdname scale_gla
#' @export
scale_colour_gla_b <- function(type = c("sequential", "diverging"),
                               theme = gla_mode(), midpoint = 0, steps = NULL,
                               method = "equal", ...) {
  .gla_binned("colour", match.arg(type), match_mode(theme), midpoint, steps, method, ...)
}

#' @rdname scale_gla
#' @export
scale_fill_gla_b <- function(type = c("sequential", "diverging"),
                             theme = gla_mode(), midpoint = 0, steps = NULL,
                             method = "equal", ...) {
  .gla_binned("fill", match.arg(type), match_mode(theme), midpoint, steps, method, ...)
}

#' @rdname scale_gla
#' @export
scale_color_gla <- scale_colour_gla

#' @rdname scale_gla
#' @export
scale_color_gla_c <- scale_colour_gla_c

#' @rdname scale_gla
#' @export
scale_color_gla_b <- scale_colour_gla_b

#' Line styles for when colour cannot carry the series
#'
#' The web charts tell two sets of lines apart with a dash: solid for the
#' first, dashed for the second, as in a chart of a measure and its
#' average, or an actual and a target. `scale_linetype_gla()` maps a
#' variable to that set, solid first. `gla_linetypes()` is the set itself,
#' as ggplot2 linetype strings in units of the line's width, so a 2px line
#' dashes 4px on, 4px off as the web's does. The `projected` style is the
#' forecast dash [geom_gla_line()] draws.
#'
#' The web only has the two; the third and fourth styles are here so a
#' scale with more levels still draws, but a chart that needs them is
#' usually better faceted.
#'
#' @param n How many styles, or `NULL` for all of them.
#' @param ... Passed to [ggplot2::discrete_scale()].
#' @return `gla_linetypes()` a named character vector of linetypes;
#'   `scale_linetype_gla()` a ggplot2 scale.
#' @examples
#' library(ggplot2)
#' d <- rbind(
#'   cbind(gla_yearly, kind = "Yearly average"),
#'   cbind(transform(gla_yearly, average = mean(average)), kind = "Mean")
#' )
#' ggplot(d, aes(year, average, colour = series, linetype = kind)) +
#'   geom_gla_line() +
#'   scale_colour_gla() +
#'   scale_linetype_gla() +
#'   theme_gla()
#' @name scale_linetype_gla
NULL

#' @rdname scale_linetype_gla
#' @export
gla_linetypes <- function(n = NULL) {
  styles <- c(solid = "solid", dashed = "22", dotted = "12", dashdot = "4212", projected = "32")
  if (is.null(n)) return(styles)
  if (n > 4) stop("Four line styles are the most a chart can carry; facet instead", call. = FALSE)
  styles[seq_len(n)]
}

#' @rdname scale_linetype_gla
#' @export
scale_linetype_gla <- function(...) {
  ggplot2::discrete_scale("linetype", palette = function(n) unname(gla_linetypes(n)), ...)
}
