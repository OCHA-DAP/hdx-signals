box::use(
  gg = ggplot2,
  dplyr
)

box::use(
  cs = src/utils/cloud_storage,
  src/images/pixels,
  src/images/plots/theme_signals
)

# Widest map canvas in inches, which the text sizes are tuned for
max_map_width <- 6

# start of the UN boundary disclaimer closing the caption of a map
disclaimer_start <- "\nThe boundaries and names shown"

#' Produces theme changes specific to maps
#'
#' Produces theme changes specific to maps, following the HDX data
#' visualization guidelines: the legend sits above the map, under the title,
#' aligned to the left, and the footer is in two parts, see `footer_labs()`.
#' Canvases narrower than 6 inches are shown at the same width in the email,
#' so their text is scaled down with the canvas to look the same size. The
#' `iso3` code is used to pull in the width of the canvas if
#' `use_map_settings` is `TRUE`.
#'
#' @param iso3 ISO3 code
#' @param use_map_settings Whether or not to use map settings in `input/iso3_map_settings.json`
#'     for the width of the canvas. If `FALSE`, the canvas is 6 inches wide.
#' @param margin_location Where to place the margin before the map, see
#'     `theme_signals$theme_signals()`
#'
#' @returns ggplot theme object
#'
#' @export
map_theme <- function(iso3, use_map_settings = TRUE, margin_location = c("title", "subtitle")) {
  canvas_width <- if (use_map_settings) {
    cs$read_az_file_cached("input/iso3_map_settings.json") |>
      dplyr$filter(iso3 == !!iso3) |>
      dplyr$pull(width)
  } else {
    max_map_width
  }
  scale <- min(canvas_width, max_map_width) / max_map_width

  theme_signals$theme_signals(margin_location = margin_location, scale = scale) +
    gg$theme(
      rect = gg$element_blank(),
      axis.ticks = gg$element_blank(),
      axis.ticks.length = gg$unit(0, "pt"),
      axis.text.x = gg$element_blank(),
      axis.text.y = gg$element_blank(),
      panel.grid.major = gg$element_blank(),
      panel.grid.minor = gg$element_blank(),
      panel.border = gg$element_blank(),
      panel.background = gg$element_blank(),
      axis.line.x = gg$element_blank(),
      # the key comes before the data: above the map, from the left
      legend.position = "top",
      legend.direction = "horizontal",
      legend.justification = "left",
      legend.title.position = "top",
      legend.key.size = gg$unit(pixels$px(16, scale), "in"),
      legend.margin = gg$margin(),
      legend.box.margin = gg$margin(),
      legend.box.spacing = gg$unit(pixels$px(8, scale), "in"),
      # footer: its lines are the title of the x axis, which sits right under
      # the map, and the disclaimer the caption, in italic
      axis.title.x = theme_signals$footer_text(scale),
      axis.title.y = gg$element_blank(),
      plot.caption = gg$merge_element(
        gg$element_text(
          face = "italic",
          margin = gg$margin(t = pixels$px(5, scale), unit = "in")
        ),
        theme_signals$footer_text(scale)
      )
    )
}

#' Labels of the footer of a map
#'
#' The UN boundary disclaimer closing the caption of a map is set in italic.
#' A plot has one style per label, so the footer is split in two labels: the
#' lines before the disclaimer become the title of the x axis, drawn right
#' under the map, and the disclaimer the caption. `map_theme()` styles both.
#'
#' @param caption Caption of the map, from `caption$caption(map = TRUE)`
#'
#' @returns ggplot2 labels to add to the map
#'
#' @export
footer_labs <- function(caption) {
  if (!is.character(caption)) {
    return(gg$labs(x = NULL, y = NULL))
  }
  parts <- strsplit(caption, disclaimer_start, fixed = TRUE)[[1]]
  gg$labs(
    x = parts[1],
    y = NULL,
    caption = if (length(parts) > 1) paste0(trimws(disclaimer_start), parts[2])
  )
}
