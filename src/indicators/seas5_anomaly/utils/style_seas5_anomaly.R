box::use(
  gg = ggplot2,
  grid,
  tools
)

box::use(
  src/images/pixels,
  src/images/plots/theme_signals,
  src/indicators/seas5_anomaly/utils/palette_seas5_anomaly
)

# Sizes of the SEAS5 anomaly images are given in pixels of the image as shown
# in the email, see `src/images/pixels`. Canvases narrower than 6 inches are
# shown at the same width, so their sizes are scaled down with `scale`, the
# width of the canvas over 6 inches.
#' @export
px <- pixels$px

#' @export
px_pt <- pixels$px_pt

#' @export
px_text <- pixels$px_text

#' @export
px_line <- pixels$px_line

#' @export
medium_family <- theme_signals$medium_family

#' @export
semibold_family <- theme_signals$semibold_family

# geometry of the legend, in pixels
chip_width <- 56
chip_height <- 12
legend_text_px <- 12
# line height the fonts have at a `lineheight` of 1
font_line <- 1.2
title_gap <- 8
label_gap <- 4
end_label_width <- 26
end_label_gap <- 6
extra_gap <- c(single = 20, both = 24)
extra_spacing <- 12
hatch_width <- 2
hatch_spacing <- 6

#' Theme shared by the SEAS5 anomaly images
#'
#' Text sizes and colours of the title, subtitle and footer, and the legend
#' drawn by `legend_guide()` above the panel, aligned to the left. Line
#' heights are given over the 1.2 the fonts already have. On maps the footer
#' has two parts: the title of the x axis holds its lines and the caption,
#' in italic, the disclaimer closing it.
#'
#' @param scale Width of the canvas over 6 inches
#' @param disclaimer Whether the caption is the disclaimer of a map
#'
#' @returns ggplot2 theme
#'
#' @export
theme_seas5 <- function(scale = 1, disclaimer = FALSE) {
  footer <- gg$element_text(
    family = "Roboto",
    size = px_pt(12, scale),
    lineheight = 17 / 12 / font_line,
    hjust = 0,
    colour = palette_seas5_anomaly$text_footer,
    margin = gg$margin(t = px(12, scale), unit = "in")
  )
  gg$theme(
    plot.title = gg$element_text(
      size = px_pt(23, scale), colour = palette_seas5_anomaly$text_data
    ),
    plot.subtitle = gg$element_text(
      family = "Roboto",
      face = "plain",
      size = px_pt(14, scale),
      lineheight = 18 / 14 / font_line,
      colour = palette_seas5_anomaly$text_label,
      margin = gg$margin(b = px(12, scale), unit = "in")
    ),
    axis.title.x = if (disclaimer) footer else gg$element_blank(),
    # nothing left of the panel, so the footer lines up with the title
    axis.title.y = gg$element_blank(),
    axis.ticks.length = gg$unit(0, "pt"),
    plot.caption = if (disclaimer) {
      gg$merge_element(
        gg$element_text(
          face = "italic", margin = gg$margin(t = px(5, scale), unit = "in")
        ),
        footer
      )
    } else {
      footer
    },
    legend.position = "top",
    legend.justification = "left",
    legend.margin = gg$margin(),
    legend.box.margin = gg$margin(),
    legend.box.spacing = gg$unit(px(6, scale), "in")
  )
}

#' Legend of the return period classes
#'
#' Draws the legend shared by the SEAS5 anomaly images as a custom guide: the
#' title, then one row of joined chips with the class labels centred under
#' them. With both directions the row runs from the rarest dry class to the
#' rarest wet class, with the class below the threshold in the middle and
#' "Dry" and "Wet" at its ends; with one direction it runs from the class
#' below the threshold to the rarest class, followed by "Dry" or "Wet".
#' Extra chips, such as off season or low skill, follow after a gap,
#' outlined.
#'
#' @param direction Direction of the classes, `"dry"` or `"wet"`, or `NULL`
#'     for both
#' @param extras List of extra chips, each a list with a `label`, a `fill`, a
#'     `border` colour and optionally `hatch = TRUE`
#' @param neutral_label Label of the class below the threshold, when it is
#'     not the usual one. It may have several lines.
#' @param scale Width of the canvas over 6 inches
#'
#' @returns ggplot2 guide, to pass to `ggplot2::guides(custom = )`
#'
#' @export
legend_guide <- function(
    direction = NULL,
    extras = list(),
    scale = 1,
    neutral_label = palette_seas5_anomaly$below_threshold_label) {
  both <- is.null(direction)
  fills <- if (both) {
    c(
      rev(palette_seas5_anomaly$class_fills("dry")),
      palette_seas5_anomaly$class_fills("wet")[-1]
    )
  } else {
    palette_seas5_anomaly$class_fills(direction)
  }
  labels <- names(fills)
  labels[labels == palette_seas5_anomaly$below_threshold_label] <- neutral_label

  inches <- \(pixels) grid$unit(px(pixels, scale), "in")
  text <- \(label, x, y, hjust, vjust, family = "Roboto") {
    grid$textGrob(
      label, x = inches(x), y = inches(y), hjust = hjust, vjust = vjust,
      gp = grid$gpar(
        fontfamily = family,
        fontsize = px_pt(legend_text_px, scale),
        lineheight = 1,
        col = palette_seas5_anomaly$text_label
      )
    )
  }

  # y runs up from the bottom of the legend: labels, chips, then the title
  line_height <- legend_text_px * font_line
  label_height <- line_height * max(lengths(strsplit(labels, "\n", fixed = TRUE)))
  chips_y <- label_height + label_gap
  height <- chips_y + chip_height + title_gap + line_height
  chips_x <- if (both) end_label_width + end_label_gap else 0
  chips_end <- chips_x + chip_width * length(fills)
  chip_starts <- chips_x + chip_width * (seq_along(fills) - 1)

  grobs <- list(
    text(palette_seas5_anomaly$legend_title, 0, height, 0, 1, medium_family),
    grid$rectGrob(
      x = inches(chip_starts), y = inches(chips_y),
      width = inches(chip_width), height = inches(chip_height),
      just = c("left", "bottom"),
      gp = grid$gpar(fill = unname(fills), col = NA)
    ),
    text(labels, chip_starts + chip_width / 2, label_height, 0.5, 1)
  )
  # the direction is named level with the chips: both at the ends of the
  # row, or the only one after its rarest class
  chips_middle <- chips_y + chip_height / 2
  end_label <- if (both) "Wet" else tools$toTitleCase(direction)
  grobs <- c(grobs, list(
    if (both) text("Dry", 0, chips_middle, 0, 0.5, medium_family),
    text(end_label, chips_end + end_label_gap, chips_middle, 0, 0.5, medium_family)
  ))
  chips_end <- chips_end + end_label_gap + end_label_width

  x <- chips_end + extra_gap[[if (both) "both" else "single"]]
  for (extra in extras) {
    box <- grid$viewport(
      x = inches(x), y = inches(chips_y),
      width = inches(chip_width), height = inches(chip_height),
      just = c("left", "bottom"), clip = "on"
    )
    grobs <- c(grobs, list(
      grid$rectGrob(gp = grid$gpar(fill = extra$fill, col = NA), vp = box),
      if (isTRUE(extra$hatch)) hatch_grob(box, scale),
      grid$rectGrob(
        # half of the outline is clipped by the box
        gp = grid$gpar(col = extra$border, fill = NA, lwd = px(2, scale) * 96),
        vp = box
      ),
      text(extra$label, x + chip_width / 2, label_height, 0.5, 1)
    ))
    x <- x + chip_width + extra_spacing
  }

  gg$guide_custom(
    grob = do.call(grid$grobTree, Filter(Negate(is.null), grobs)),
    width = inches(x - extra_spacing),
    height = inches(height)
  )
}

#' Hatching of a legend chip: lines at 45 degrees
#'
#' @param box Viewport of the chip, which clips the lines
#' @param scale Width of the canvas over 6 inches
#'
#' @returns grid grob
hatch_grob <- function(box, scale) {
  step <- hatch_spacing * sqrt(2)
  starts <- seq(-chip_height, chip_width, by = step)
  grid$segmentsGrob(
    x0 = grid$unit(px(starts, scale), "in"),
    x1 = grid$unit(px(starts + chip_height, scale), "in"),
    y0 = grid$unit(0, "npc"),
    y1 = grid$unit(1, "npc"),
    gp = grid$gpar(
      col = palette_seas5_anomaly$hatch_colour, lwd = px(hatch_width, scale) * 96
    ),
    vp = box
  )
}
