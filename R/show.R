#' Show the palettes
#'
#' A swatch chart of the palettes in [gla_pal()], the way a palette page
#' in a style guide shows them, so a reader can see the colours before
#' choosing one.
#'
#' @param type Palette types to show. Default all.
#' @param theme `"light"` or `"dark"`. Defaults to the mode set by [gla_mode()].
#' @return A ggplot.
#' @examples
#' gla_show_pal()
#' gla_show_pal("sequential", theme = "dark")
#' @export
gla_show_pal <- function(type = c("categorical", "sequential", "diverging", "sex", "change"),
                         theme = gla_mode()) {
  type <- match.arg(type, several.ok = TRUE)
  theme <- match_mode(theme)
  rows <- lapply(type, function(ty) {
    pal <- gla_pal(ty, theme = theme)
    data.frame(palette = ty, position = seq_along(pal), colour = unname(pal),
               name = if (is.null(names(pal))) "" else names(pal), stringsAsFactors = FALSE)
  })
  d <- do.call(rbind, rows)
  d$palette <- factor(d$palette, levels = rev(type))
  ggplot2::ggplot(d, ggplot2::aes(.data$position, .data$palette)) +
    ggplot2::geom_tile(ggplot2::aes(fill = .data$colour), width = 0.92, height = 0.8) +
    swatch_text(ggplot2::aes(label = .data$name), vjust = 2.6,
                colour = unname(gla_token("chart-label-muted", theme))) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(add = 0.5)) +
    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = 0.6)) +
    theme_gla(theme = theme, gridlines = "none", legend = "none", axis_titles = "none") +
    ggplot2::theme(axis.text.x = ggplot2::element_blank(),
                   axis.text.y = ggplot2::element_text(hjust = 1, size = px_pt(14)),
                   axis.line = ggplot2::element_blank())
}

#' Show a group of tokens in both modes
#'
#' The light and dark values of the tokens matching a pattern, side by
#' side. The default shows the `data-*` group a chart draws with.
#'
#' @param pattern A regular expression matched against token names.
#' @return A ggplot.
#' @examples
#' gla_show_tokens("^data-")
#' gla_show_tokens("^chart-")
#' @export
gla_show_tokens <- function(pattern = "^data-") {
  tk <- gglaplot2::gla_tokens
  tk <- tk[grepl(pattern, tk$token), ]
  if (nrow(tk) == 0) stop("No tokens match ", pattern, call. = FALSE)
  d <- rbind(
    data.frame(token = tk$token, mode = "light", colour = tk$light, stringsAsFactors = FALSE),
    data.frame(token = tk$token, mode = "dark", colour = tk$dark, stringsAsFactors = FALSE)
  )
  d$token <- factor(d$token, levels = rev(tk$token))
  d$mode <- factor(d$mode, levels = c("light", "dark"))
  d$label <- toupper(d$colour)
  # the label sits on the swatch, so its colour follows the swatch, not the
  # mode: dark text on a light colour, white on a dark one
  d$text <- ifelse(contrast_dark(d$colour), gla_token("chart-label-muted", "light"),
                   gla_token("chart-surface", "light"))
  ggplot2::ggplot(d, ggplot2::aes(.data$mode, .data$token)) +
    ggplot2::geom_tile(ggplot2::aes(fill = .data$colour), width = 0.94, height = 0.86) +
    swatch_text(ggplot2::aes(label = .data$label, colour = .data$text)) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_colour_identity() +
    ggplot2::scale_x_discrete(position = "top", expand = ggplot2::expansion(add = 0.5)) +
    theme_gla(gridlines = "none", legend = "none", axis_titles = "none") +
    ggplot2::theme(axis.text.y = ggplot2::element_text(hjust = 1, size = px_pt(13)),
                   axis.line = ggplot2::element_blank())
}

# A text geom set in one weight of the typeface the theme's marks are in.
# The family is worked out from the theme when the plot is built, not when
# the layer is made, so a chart whose theme fell back to the device's sans
# is put back in Inter with the rest of it on saving.
text_geom <- function(weight) {
  ggplot2::ggproto(
    NULL, ggplot2::GeomText,
    use_defaults = function(self, data, params = list(), modifiers = ggplot2::aes(),
                            default_aes = NULL, theme = NULL, ...) {
      font <- layer_font(weight, theme)
      default_aes <- default_aes %||% self$default_aes
      default_aes$family <- font$family
      default_aes$fontface <- font$face
      ggplot2::ggproto_parent(ggplot2::GeomText, self)$use_defaults(
        data, params, modifiers, default_aes = default_aes, theme = theme, ...
      )
    }
  )
}

# The family and face a weight is set in under a theme: the typeface the
# theme gives its marks, or under a theme that names none, Inter where it
# can be drawn, as theme_gla() would choose it. A theme_gla() that fell
# back to the device's sans names none either, and its layers stay with it.
layer_font <- function(weight, theme) {
  geom <- if (!is.null(theme)) ggplot2::calc_element("geom", theme)
  family <- if (S7::S7_inherits(geom, ggplot2::element_geom)) geom@family
  family <- family %||% ""
  if (!nzchar(family) && !isTRUE(theme$gglaplot2.fallback)) family <- gla_font()
  weight_font(weight, family, drawable = TRUE)
}

# the 12px regular label on or under a swatch
swatch_text <- function(mapping, ...) {
  ggplot2::layer(
    mapping = mapping, stat = "identity", geom = text_geom("regular"), position = "identity",
    params = list(na.rm = FALSE, size = px_pt(12) / ggplot2::.pt, ...)
  )
}

# TRUE where a colour is light enough to carry dark text
contrast_dark <- function(hex) {
  rgb <- grDevices::col2rgb(hex) / 255
  lum <- 0.2126 * rgb[1, ] + 0.7152 * rgb[2, ] + 0.0722 * rgb[3, ]
  lum > 0.55
}
