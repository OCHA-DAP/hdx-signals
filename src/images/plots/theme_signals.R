box::use(
  gghdx,
  gg = ggplot2,
  showtext,
  sysfonts,
  rlang
)

box::use(
  src/images/pixels,
  src/images/plots/hdx_signals_palette
)

gghdx$gghdx()

# HDX 2025 redesign fonts: Merriweather for titles, Roboto for everything
# else, Roboto Mono for numeric legend/axis values. Loaded alongside (not
# replacing) gghdx's Source Sans 3 since gghdx still depends on it
# internally (e.g. geom_text_hdx()).
sysfonts$font_add_google("Merriweather", "Merriweather")
sysfonts$font_add_google("Roboto", "Roboto")
sysfonts$font_add_google("Roboto Mono", "Roboto Mono")

# Roboto weights between regular and bold, as families of their own: medium
# for legend titles and notes, semibold for labels inside marks
#' @export
medium_family <- "Roboto Medium"

#' @export
semibold_family <- "Roboto SemiBold"

sysfonts$font_add_google("Roboto", medium_family, regular.wt = 500)
sysfonts$font_add_google("Roboto", semibold_family, regular.wt = 600)
showtext$showtext_auto()

# line height the fonts have at a `lineheight` of 1
font_line <- 1.2

#' Text of the footer: source lines and notes
#'
#' Roboto 12 pixels with 17 pixel lines, in the muted grey that still reaches
#' a contrast of 4.5:1 on white, aligned to the left.
#'
#' @param scale Width of the canvas over 6 inches
#'
#' @returns ggplot2 text element
#'
#' @export
footer_text <- function(scale = 1) {
  gg$element_text(
    family = "Roboto",
    face = "plain",
    size = pixels$px_pt(12, scale),
    lineheight = 17 / 12 / font_line,
    hjust = 0,
    colour = hdx_signals_palette$text_muted,
    margin = gg$margin(t = pixels$px(12, scale), unit = "in")
  )
}

#' HDX Signals theme
#'
#' Creates the theme for HDX Signals. Based off of [gghdx::gghdx()], following
#' the HDX data visualization guidelines for images in emails. Sizes are in
#' pixels of the image as shown in the email (see `src/images/pixels`): title
#' in Merriweather Bold 23, subtitle in Roboto 14, all other text in Roboto 12
#' and never smaller. Gridlines are 1 pixel wide and there are no tick marks
#' by default. The image has no margin on the left, so its text lines up with
#' the text of the email.
#'
#' @param margin_location Where to place the margins in the plot. Don't want to
#' put margins after title if subtitle exists, because we would want to place
#' the margins between subtitle and plot.
#' @param x_axis_ticks Whether or not to place axis ticks on the x-axis. Used for
#'     some time series.
#' @param scale Width of the canvas over 6 inches, for canvases narrower than
#'     6 inches, which are shown at the same width
#'
#' @export
theme_signals <- function(
    margin_location = c("title", "subtitle"), x_axis_ticks = FALSE, scale = 1) {
  margin_location <- rlang$arg_match(margin_location)
  showtext$showtext_opts(dpi = 300)

  inches <- \(pixel_size) pixels$px(pixel_size, scale)
  small_text <- gg$element_text(
    size = pixels$px_pt(12, scale), colour = hdx_signals_palette$text_axis
  )
  # the space before the plot goes under the subtitle when there is one
  title_gap <- if (margin_location == "title") 16 else 6

  theme_obj <- gghdx$theme_hdx() +
    gg$theme(
      text = gg$element_text(family = "Roboto"),
      plot.title = gg$element_text(
        family = "Merriweather",
        face = "bold",
        size = pixels$px_pt(23, scale),
        lineheight = 1.3 / font_line,
        colour = hdx_signals_palette$text_headline,
        margin = gg$margin(b = inches(title_gap), unit = "in")
      ),
      plot.title.position = "plot",
      plot.subtitle = gg$element_text(
        family = "Roboto",
        face = "plain",
        size = pixels$px_pt(14, scale),
        lineheight = 18 / 14 / font_line,
        colour = hdx_signals_palette$text_axis,
        margin = gg$margin(b = inches(16), unit = "in")
      ),
      axis.text.x = gg$element_text(vjust = 1),
      axis.title = small_text,
      axis.text = small_text,
      axis.ticks = gg$element_blank(),
      plot.caption = footer_text(scale),
      plot.caption.position = "plot",
      legend.text = small_text,
      legend.title = gg$element_text(
        family = medium_family,
        size = pixels$px_pt(12, scale),
        hjust = 0,
        colour = hdx_signals_palette$text_axis
      ),
      panel.background = gg$element_rect(fill = "white", linewidth = 0),
      plot.background = gg$element_rect(fill = "white", linewidth = 0),
      panel.grid.major = gg$element_line(
        colour = hdx_signals_palette$gridline,
        linewidth = pixels$px_line(1, scale)
      ),
      # no margin on the left, where the text starts; a little on the right
      # for axis labels centred on the last tick
      plot.margin = gg$margin(
        t = inches(16), r = inches(8), b = inches(16), l = 0, unit = "in"
      )
    )

  if (x_axis_ticks) {
    theme_obj <- theme_obj +
      gg$theme(
        axis.ticks.x.bottom = gg$element_line(
          colour = hdx_signals_palette$gridline,
          linewidth = pixels$px_line(1, scale)
        ),
        axis.ticks.length = gg$unit(-0.05, "in")
      )
  }

  theme_obj
}
