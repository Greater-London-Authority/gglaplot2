#' Save a chart at the web charts' size
#'
#' The web charts are drawn 880 by 440 pixels, a 2:1 chart at half a page
#' width. This saves a plot at that size, doubled for a sharp image on a
#' high density screen, on the chart surface colour, through ragg where it
#' is installed so the bundled Inter is used. Any size in pixels works; the
#' type sizes stay the design system's whatever the scale.
#'
#' [theme_gla()] picks its typeface when it is called, and with no device
#' open it cannot tell that ragg or svglite will do the drawing, so it
#' falls back to the device's sans. A chart built that way is saved in
#' Inter all the same: a PNG, JPEG or TIFF drawn by ragg and an SVG drawn
#' by svglite take the Inter weight of each role, wherever the theme's
#' text is still as the fall back left it. A theme given a `base_family`,
#' a theme built under `options(gglaplot2.font = "sans")` and a save made
#' under that option keep the typeface they have.
#'
#' An SVG, written through svglite, declares Inter as a web font from the
#' Fontsource CDN, so it reads in the typeface in a browser or a document
#' on a machine without Inter installed. `web_fonts = FALSE` leaves that
#' out, for an SVG that must not reach the network.
#'
#' @param plot A ggplot.
#' @param filename Where to write it. The extension picks the format: png,
#'   svg, pdf, jpeg.
#' @param width,height Size in CSS pixels.
#' @param scale Device pixels per CSS pixel. 2 is a retina screen.
#' @param theme `"light"` or `"dark"`, for the background colour. Defaults
#'   to the mode set by [gla_mode()].
#' @param web_fonts Whether an SVG declares Inter as a web font.
#' @param ... Passed to [ggplot2::ggsave()]. `dpi` and `units` are set by
#'   `scale` and the size in pixels, and cannot be given. A `bg` is the
#'   device's background, behind the surface the theme draws.
#' @return The filename, invisibly.
#' @examples
#' library(ggplot2)
#' p <- ggplot(gla_yearly, aes(year, average, colour = series)) +
#'   geom_gla_line() +
#'   scale_colour_gla() +
#'   theme_gla()
#' gla_save(p, file.path(tempdir(), "chart.png"))
#' @export
gla_save <- function(plot, filename, width = 880, height = 440, scale = 2,
                     theme = gla_mode(), web_fonts = TRUE, ...) {
  theme <- match_mode(theme)
  ensure_gla_theme_elements()
  args <- list(...)
  if (is.null(args$device) && draws_inter(filename)) plot <- with_inter(plot)
  svg <- identical(tolower(tools::file_ext(filename)), "svg")
  # svglite takes web fonts from 2.2.0
  if (svg && isTRUE(web_fonts) && is.null(args$device) &&
        rlang::is_installed("svglite", version = "2.2.0")) {
    fonts <- gla_web_fonts()
    args$device <- function(filename, ...) {
      svglite::svglite(filename, ..., web_fonts = fonts)
    }
  }
  # the size is in pixels and the resolution is `scale`, so ggsave()'s
  # own arguments for them have nothing left to set
  taken <- intersect(names(args), c("dpi", "units"))
  if (length(taken)) {
    stop("gla_save() sets ", paste0("`", taken, "`", collapse = " and "), " itself: give the ",
         "size as `width` and `height` in pixels and the resolution as `scale`.", call. = FALSE)
  }
  # the device's background is the chart surface unless one is given
  args$bg <- args$bg %||% unname(gla_token("chart-surface", theme))
  rlang::exec(
    ggplot2::ggsave, filename, plot = plot, width = width * scale, height = height * scale,
    units = "px", dpi = 96 * scale, !!!args
  )
  invisible(filename)
}

# whether ggsave() writes this file through a device that draws the fonts
# registered with systemfonts: ragg for the raster formats, svglite for SVG
draws_inter <- function(filename) {
  ext <- tolower(tools::file_ext(filename))
  if (ext == "svg") return(rlang::is_installed("svglite"))
  ext %in% c("png", "jpg", "jpeg", "tif", "tiff") && rlang::is_installed("ragg")
}

# A plot whose theme_gla() fell back to the device's sans, with the Inter
# weight of each role put back. theme_gla() notes the fall back in the
# theme; a theme without the note, and any element the caller has since
# given a family or a face, is left alone.
with_inter <- function(plot) {
  if (!ggplot2::is_ggplot(plot)) return(plot)
  if (identical(getOption("gglaplot2.font", "auto"), "sans")) return(plot)
  if (!inter_registered()) return(plot)
  if (inherits(plot, "patchwork")) {
    # a patchwork is its last plot, holding the plots before it and the
    # theme of any title over them all, and adding to it reaches only the
    # last, so each of the others is put right in turn
    plot$patches$plots <- lapply(plot$patches$plots, with_inter)
    over <- plot$patches$annotation$theme
    set <- inter_theme(over)
    if (!is.null(set)) plot$patches$annotation$theme <- if (is.null(over)) set else over + set
  }
  if (inherits(plot, "wrapped_patch")) {
    # patchwork::wrap_elements() holds what it wraps beside an empty plot
    # that stands for it: a plot for the panel, the plot area and the whole
    grobs <- attr(plot, "grobs")
    if (is.list(grobs)) attr(plot, "grobs") <- lapply(grobs, with_inter)
  }
  set <- inter_theme(plot$theme)
  if (is.null(set)) plot else plot + set
}

# the settings that put Inter back on a theme that fell back, as a theme to
# add to it, or NULL for a theme that did not
inter_theme <- function(theme) {
  theme <- ggplot2::theme_get() + theme
  if (!isTRUE(theme$gglaplot2.fallback)) return(NULL)

  roles <- gla_type()
  inter <- function(weight) weight_font(weight, "Inter", drawable = TRUE)
  # an element that still has what the fall back gave it, on the role's weight
  refit <- function(element, weight) {
    if (!S7::S7_inherits(element, ggplot2::element_text)) return(NULL)
    was <- weight_font(weight, "")
    if (!is.null(element@family) && !identical(element@family, "")) return(NULL)
    if (!is.null(element@face) && !identical(element@face, was$face)) return(NULL)
    element@family <- inter(weight)$family
    element@face <- inter(weight)$face
    element
  }
  # the same for the eyebrow and footer label, which are lists on an element
  refit_list <- function(style, weight, face = NULL) {
    if (!identical(style$family %||% "", "")) return(style)
    style$family <- inter(weight)$family
    style$face <- face %||% inter(weight)$face
    style
  }
  set <- list(
    text = refit(theme$text, roles$tick$weight),
    plot.title = refit(theme$plot.title, roles$title$weight),
    axis.title = refit(theme$axis.title, roles$axis_title$weight),
    strip.text = refit(theme$strip.text, roles$axis_title$weight),
    legend.text = refit(theme$legend.text, roles$label$weight)
  )
  title <- set$plot.title %||% theme$plot.title
  if (S7::S7_inherits(title, element_gla_title)) {
    title@eyebrow <- refit_list(title@eyebrow, roles$eyebrow$weight)
    set$plot.title <- title
  }
  caption <- theme$plot.caption
  if (S7::S7_inherits(caption, element_gla_caption)) {
    # the labels are the body family in bold, as theme_gla() sets them
    caption@label <- refit_list(caption@label, roles$tick$weight, face = "bold")
    set$plot.caption <- caption
  }
  geom <- theme$geom
  if (S7::S7_inherits(geom, ggplot2::element_geom) && identical(geom@family %||% "", "")) {
    geom@family <- inter(roles$label$weight)$family
    set$geom <- geom
  }
  set$gglaplot2.fallback <- FALSE
  do.call(ggplot2::theme, Filter(Negate(is.null), set))
}

# whether every family the roles use can be drawn by ragg and svglite:
# registered by the package on load, or installed on the machine
inter_registered <- function() {
  if (!requireNamespace("systemfonts", quietly = TRUE)) return(FALSE)
  known <- c(systemfonts::registry_fonts()$family, systemfonts::system_fonts()$family)
  all(c("Inter", "Inter Medium", "Inter SemiBold") %in% known)
}

# Inter from the Fontsource CDN at each weight the chart roles use. svglite
# writes the medium and semibold text as the family "Inter" at weights 500
# and 600, so each weight is a face of that family.
gla_web_fonts <- function() {
  url <- function(weight) {
    sprintf("https://cdn.jsdelivr.net/npm/@fontsource/inter@5/files/inter-latin-%d-normal.woff2",
            weight)
  }
  lapply(c(400, 500, 600, 700), function(weight) {
    svglite::font_face("Inter", woff2 = url(weight), weight = weight)
  })
}
