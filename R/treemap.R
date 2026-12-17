#' A treemap
#'
#' Part-to-whole data as nested rectangles, each sized to its value, as the
#' web charts draw them: squarified so the tiles stay close to square,
#' largest first from the top left, a one pixel gap of the surface colour
#' between tiles, and the label inside the tile where it fits. Map the
#' tile's size to `area` and its name to `label`; map `fill` to a parent
#' category and the tiles are laid out group by group, each group's tiles
#' together, with the categorical palette telling the groups apart.
#'
#' Labels are drawn centred, the layout the web charts prefer, or at the
#' top left with `label_position = "topleft"`. A tile too small for its
#' label gets none: a label wider or taller than its tile at the size the
#' chart is drawn is left out, and `min_label` is the share of the whole
#' below which the label is dropped whatever its length. A long name can
#' be broken over lines with `"\n"` to fit a narrow tile. The labels are
#' the theme's label size, so they follow `theme_gla_map(base_size = )`,
#' and a larger label fits fewer tiles. The axes carry nothing and
#' [theme_gla_map()] is the theme to use.
#'
#' @inheritParams ggplot2::layer
#' @param ... Other arguments passed on to [ggplot2::layer()].
#' @param label_position `"centre"` or `"topleft"`.
#' @param min_label The share of the total area below which a tile's label
#'   is left out.
#' @param aspect The width to height ratio the tiles are squarified for;
#'   the web charts draw treemaps at 16 by 6.
#' @param theme `"light"` or `"dark"`, for the gap between tiles. Defaults
#'   to the mode set by [gla_mode()].
#' @param na.rm Whether to drop missing values silently.
#' @return A list of two layers, the tiles and the labels.
#' @examples
#' library(ggplot2)
#' d <- data.frame(
#'   borough = c("Camden", "Hackney", "Islington", "Barnet", "Brent", "Ealing", "Harrow"),
#'   area = c("Inner", "Inner", "Inner", "Outer", "Outer", "Outer", "Outer"),
#'   value = c(42, 35, 28, 51, 44, 39, 22)
#' )
#' ggplot(d, aes(area = value, label = borough, fill = area)) +
#'   geom_gla_treemap() +
#'   scale_fill_gla() +
#'   gla_labs(title = "A treemap", subtitle = "Synthetic values") +
#'   theme_gla_map(legend = "top")
#' @export
geom_gla_treemap <- function(mapping = NULL, data = NULL, ...,
                             label_position = c("centre", "topleft"), min_label = 0.02,
                             aspect = 16 / 6, theme = gla_mode(), na.rm = FALSE,
                             show.legend = NA, inherit.aes = TRUE) {
  label_position <- match.arg(label_position)
  theme <- match_mode(theme)
  gap <- unname(gla_token("chart-surface", theme))
  list(
    ggplot2::layer(
      data = data, mapping = mapping, stat = StatGlaTreemap, geom = GeomGlaTreemap,
      position = "identity", show.legend = show.legend, inherit.aes = inherit.aes,
      params = layer_params(list(na.rm = na.rm, aspect = aspect, colour = gap), ...)
    ),
    ggplot2::layer(
      data = data, mapping = mapping, stat = StatGlaTreemap, geom = GeomGlaTreemapLabel,
      position = "identity", show.legend = FALSE, inherit.aes = inherit.aes,
      params = list(na.rm = na.rm, aspect = aspect, label_position = label_position,
                    min_label = min_label)
    ),
    ggplot2::scale_x_continuous(expand = c(0, 0), limits = c(0, 1)),
    ggplot2::scale_y_continuous(expand = c(0, 0), limits = c(0, 1)),
    ggplot2::labs(x = NULL, y = NULL)
  )
}

#' @rdname geom_gla_treemap
#' @format NULL
#' @usage NULL
#' @export
StatGlaTreemap <- ggplot2::ggproto(
  "StatGlaTreemap", ggplot2::Stat,
  required_aes = "area",
  default_aes = ggplot2::aes(fill = NULL, label = NULL),
  # tiles laid out in the unit square, groups first when fill is mapped,
  # then each group's tiles inside its rectangle
  compute_panel = function(data, scales, aspect = 16 / 6) {
    data <- data[!is.na(data$area) & data$area > 0, , drop = FALSE]
    if (nrow(data) == 0) return(data.frame())
    data$share <- data$area / sum(data$area)
    by_fill <- !is.null(data$fill) && length(unique(data$fill)) > 1
    if (!by_fill) {
      return(cbind(data, treemap_rects(data$share, c(0, 0, 1, 1), aspect)))
    }
    # a missing fill is a group of its own, drawn in the scale's colour for
    # missing values
    key <- addNA(factor(data$fill), ifany = TRUE)
    shares <- tapply(data$share, key, sum)
    groups <- data.frame(key = factor(names(shares), levels = levels(key), exclude = NULL),
                         share = as.numeric(shares))
    groups <- groups[order(-groups$share), , drop = FALSE]
    outer <- treemap_rects(groups$share, c(0, 0, 1, 1), aspect)
    pieces <- lapply(seq_len(nrow(groups)), function(i) {
      rows <- data[as.integer(key) == as.integer(groups$key[i]), , drop = FALSE]
      box <- c(outer$xmin[i], outer$ymin[i], outer$xmax[i], outer$ymax[i])
      inner <- treemap_rects(rows$share / sum(rows$share), box,
                             aspect * (box[3] - box[1]) / (box[4] - box[2]))
      cbind(rows, inner)
    })
    do.call(rbind, pieces)
  }
)

# the squarified treemap layout as d3 draws it (treemapSquarify with the
# golden ratio): values largest first, each row laid along the shorter
# side of what is left and closed when the next tile would make the row's
# worst aspect ratio worse, judged against the drawn shape of the chart
treemap_rects <- function(shares, box, aspect = 1) {
  ord <- order(-shares)
  values <- shares[ord]
  phi <- (1 + sqrt(5)) / 2
  # the box in drawn units: x stretched by the aspect so a square here is a
  # square on the chart; y runs downward as d3's does and is flipped at the end
  x0 <- box[1] * aspect
  x1 <- box[3] * aspect
  y0 <- 0
  y1 <- box[4] - box[2]
  value <- sum(values)
  n <- length(values)
  out <- matrix(NA_real_, n, 4)
  i0 <- 1
  while (i0 <= n) {
    dx <- x1 - x0
    dy <- y1 - y0
    i1 <- i0
    sum_value <- values[i1]
    min_value <- max_value <- sum_value
    alpha <- max(dy / dx, dx / dy) / (value * phi)
    beta <- sum_value^2 * alpha
    min_ratio <- max(max_value / beta, beta / min_value)
    while (i1 < n) {
      node <- values[i1 + 1]
      sum_try <- sum_value + node
      beta <- sum_try^2 * alpha
      new_ratio <- max(max(max_value, node) / beta, beta / min(min_value, node))
      if (new_ratio > min_ratio) break
      sum_value <- sum_try
      min_value <- min(min_value, node)
      max_value <- max(max_value, node)
      min_ratio <- new_ratio
      i1 <- i1 + 1
    }
    idx <- i0:i1
    if (dx < dy) {
      # a strip across the top, tiles side by side
      strip_y1 <- y0 + dy * sum_value / value
      pos <- x0
      for (k in idx) {
        width <- dx * values[k] / sum_value
        out[k, ] <- c(pos, y0, pos + width, strip_y1)
        pos <- pos + width
      }
      y0 <- strip_y1
    } else {
      # a strip down the left, tiles stacked
      strip_x1 <- x0 + dx * sum_value / value
      pos <- y0
      for (k in idx) {
        height <- dy * values[k] / sum_value
        out[k, ] <- c(x0, pos, strip_x1, pos + height)
        pos <- pos + height
      }
      x0 <- strip_x1
    }
    value <- value - sum_value
    i0 <- i1 + 1
  }
  # held to the box, as the last tile's edge can land a hair outside it
  # through floating point and the axis scale would censor it
  rects <- data.frame(
    xmin = pmax(out[, 1] / aspect, box[1]), xmax = pmin(out[, 3] / aspect, box[3]),
    ymin = pmax(box[4] - out[, 4], box[2]), ymax = pmin(box[4] - out[, 2], box[4])
  )
  rects[order(ord), , drop = FALSE]
}

#' @rdname geom_gla_treemap
#' @format NULL
#' @usage NULL
#' @export
GeomGlaTreemap <- ggplot2::ggproto(
  "GeomGlaTreemap", ggplot2::GeomRect,
  default_aes = ggplot2::aes(
    colour = ggplot2::from_theme(paper), fill = ggplot2::from_theme(accent),
    linewidth = ggplot2::from_theme(borderwidth), linetype = 1, alpha = NA
  ),
  draw_panel = function(self, data, panel_params, coord, lineend = "butt", linejoin = "mitre") {
    ggplot2::ggproto_parent(ggplot2::GeomRect, self)$draw_panel(
      data, panel_params, coord, lineend = lineend, linejoin = linejoin
    )
  }
)

#' @rdname geom_gla_treemap
#' @format NULL
#' @usage NULL
#' @export
GeomGlaTreemapLabel <- ggplot2::ggproto(
  "GeomGlaTreemapLabel", ggplot2::GeomText,
  required_aes = c("xmin", "xmax", "ymin", "ymax"),
  default_aes = ggplot2::aes(
    colour = ggplot2::from_theme(paper), size = ggplot2::from_theme(fontsize),
    angle = 0, hjust = 0.5, vjust = 0.5, alpha = NA, family = ggplot2::from_theme(family),
    fontface = 1, lineheight = 1.2
  ),
  draw_panel = function(data, panel_params, coord, label_position = "centre",
                        min_label = 0.02, na.rm = FALSE) {
    data <- treemap_labels(data, label_position, min_label)
    if (nrow(data) == 0) return(ggplot2::zeroGrob())
    text <- ggplot2::GeomText$draw_panel(data, panel_params, coord, na.rm = na.rm)
    tiles <- coord$transform(data, panel_params)[c("xmin", "xmax", "ymin", "ymax")]
    if (!inherits(text, "text") || length(text$label) != nrow(tiles)) return(text)
    # whether a label fits its tile is known when the panel is drawn and
    # has a size, so the labels are sifted then
    grid::gTree(children = grid::gList(text), tiles = tiles,
                inset = if (label_position == "topleft") treemap_inset else 0,
                cl = "gla_treemap_labels")
  }
)

# the labels that fit inside their tiles with a few pixels to spare on each
# side, or the top left inset where that is larger; the rest are left out
#' @exportS3Method grid::makeContent
makeContent.gla_treemap_labels <- function(x) {
  text <- x$children[[1]]
  n <- length(text$label)
  measured <- function(measure, convert) {
    vapply(seq_len(n), function(i) {
      one <- grid::textGrob(text$label[i], gp = text$gp[i])
      convert(measure(one), "pt", valueOnly = TRUE)
    }, numeric(1))
  }
  across <- measured(grid::grobWidth, grid::convertWidth)
  up <- measured(grid::grobHeight, grid::convertHeight)
  width <- grid::convertWidth(grid::unit(1, "npc"), "pt", valueOnly = TRUE)
  height <- grid::convertHeight(grid::unit(1, "npc"), "pt", valueOnly = TRUE)
  keep <- which(treemap_label_fits(across, up, x$tiles, width, height, inset = x$inset,
                                   angle = rep_len(text$rot %||% 0, n)))
  if (!length(keep)) return(grid::setChildren(x, grid::gList()))
  pick <- function(v) if (is.null(v)) v else rep_len(v, n)[keep]
  text <- grid::editGrob(text, label = text$label[keep], x = text$x[keep], y = text$y[keep],
                         hjust = pick(text$hjust), vjust = pick(text$vjust),
                         rot = pick(text$rot), gp = text$gp[keep])
  grid::setChildren(x, grid::gList(text))
}

# whether each treemap label fits its tile at the size it is drawn.
# `across` and `up` are the label's width and height as it is set, before
# any turn, and `width` and `height` the panel's, all in the same units;
# `tiles` has xmin, xmax, ymin and ymax as shares of the panel. A label
# needs `margin` to spare on each side of it, in those units, or the top
# left `inset`, a share of the panel, where that is larger. A label on its
# side (an `angle` of 90 or 270) takes its length from the tile's height,
# and one at any other angle is not measured and counts as fitting.
treemap_label_fits <- function(across, up, tiles, width, height, inset = 0, angle = 0,
                               margin = px_pt(4)) {
  turn <- angle %% 180
  sideways <- turn == 90
  room_across <- (tiles$xmax - tiles$xmin) * width - 2 * max(margin, inset * width)
  room_up <- (tiles$ymax - tiles$ymin) * height - 2 * max(margin, inset * height)
  fits <- ifelse(sideways, up, across) <= room_across & ifelse(sideways, across, up) <= room_up
  fits | !turn %in% c(0, 90)
}

# how far a top left label sits in from its tile's corner, as a share of
# the panel
treemap_inset <- 0.012

# the labels of the tiles big enough to carry one, placed centred or at the
# top left of their tile
treemap_labels <- function(data, label_position = "centre", min_label = 0.02) {
  if (is.null(data$label)) return(data[0, , drop = FALSE])
  data <- data[!is.na(data$label) & data$share >= min_label, , drop = FALSE]
  inset <- treemap_inset
  if (label_position == "topleft") {
    data$x <- data$xmin + inset
    data$y <- data$ymax - inset
    data$hjust <- rep(0, nrow(data))
    data$vjust <- rep(1, nrow(data))
  } else {
    data$x <- (data$xmin + data$xmax) / 2
    data$y <- (data$ymin + data$ymax) / 2
  }
  data
}
