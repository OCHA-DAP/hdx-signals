box::use(
  dplyr,
  gg = ggplot2,
  scales
)

box::use(
  src/images/plots/hdx_signals_palette,
  src/indicators/seas5_anomaly/utils/alert_seas5_anomaly
)

#' Return period classes and colours shared by the SEAS5 anomaly images
#'
#' Return periods at or above the signal threshold fall in three classes, light
#' to dark. Dry anomalies use the HDX warning (orange) scale and wet anomalies
#' the HDX primary (blue) scale, at matching depths (steps 3, 5 and 7) so
#' neither direction reads as more severe. Return periods below the threshold
#' share the neutral `neutral_fill`. The classes are used by the country map;
#' the country plot and the global map use the same colours as a continuous
#' scale, see `rp_fill_scale()`.
#'
#' @export
rp_breaks <- c(alert_seas5_anomaly$seas5_rp_years, 10, 20, Inf)

#' @rdname rp_breaks
#' @export
rp_labels <- c(
  paste("Between", rp_breaks[1], "and", rp_breaks[2]),
  paste("Between", rp_breaks[2], "and", rp_breaks[3]),
  paste("Above", rp_breaks[3])
)

#' @rdname rp_breaks
#' @export
below_threshold_label <- paste("Below", rp_breaks[1])

#' @rdname rp_breaks
#' @export
off_season_label <- "Off season"

#' @rdname rp_breaks
#' @export
low_skill_label <- "Low skill"

#' @rdname rp_breaks
#' @export
class_levels <- c(
  below_threshold_label, rp_labels, off_season_label, low_skill_label
)

#' @rdname rp_breaks
#' @export
legend_title <- "Return period (years)"

# Size of the caption in points on a 6 inch wide canvas, the same in the
# country plot, the country map and the global map. Narrower canvases scale it
# down with their width, as they are shown at the same width in the campaign.
#' @rdname rp_breaks
#' @export
caption_text_size <- 8

#' @rdname rp_breaks
#' @export
direction_palettes <- list(
  dry = c(
    hdx_signals_palette$warning_orange_light,
    hdx_signals_palette$warning_orange,
    hdx_signals_palette$warning_orange_dark
  ),
  wet = c(
    hdx_signals_palette$primary_blue_light,
    hdx_signals_palette$primary_blue,
    hdx_signals_palette$primary_blue_dark
  )
)

# Fill of return periods below the signal threshold, in either direction
#' @rdname rp_breaks
#' @export
neutral_fill <- hdx_signals_palette$hairline

# Light grey of what is monitored but not assessed or not alerting: off-season
# and low-skill units on the country map, countries without a signal on the
# global map. Low-skill units are hatched on top of it with `low_skill_stripe`,
# the HDX dark neutral grey made lighter.
#' @rdname rp_breaks
#' @export
no_signal_fill <- "#E9EBE8"

#' @rdname rp_breaks
#' @export
low_skill_stripe <- "#AEB9BA"

# The continuous scale runs over the signed return period (dry negative, wet
# positive) and saturates at `rp_scale_limit` years. Colours are anchored where
# the classes of the country map sit: light at the threshold, the middle colour
# in the middle class and dark from `rp_scale_limit`. Between minus and plus the
# threshold the scale is flat at `neutral_fill`; `neutral_edge` is the width of
# the step from neutral to the first colour.
rp_scale_limit <- 30
rp_scale_middle <- 15
neutral_edge <- 0.01
rp_scale_anchors <- c(rp_breaks[1] - neutral_edge, rp_breaks[1], rp_scale_middle, rp_scale_limit)
rp_scale_breaks <- c(rp_breaks[1:3], rp_scale_limit)

#' Signed return period, negative for dry and positive for wet anomalies
#'
#' @param direction Direction of the anomaly, `"dry"` or `"wet"`
#' @param rp Return period in years
#'
#' @returns Numeric vector
#'
#' @export
signed_rp <- function(direction, rp) {
  dplyr$if_else(direction == "dry", -rp, rp)
}

#' Continuous fill scale of the signed return period
#'
#' Diverging scale for `signed_rp()` values shared by the country plot and the
#' global map: orange for dry and blue for wet anomalies, darker for rarer
#' ones, and `neutral_fill` for every return period below the signal threshold
#' in either direction. Return periods beyond 30 years take the darkest colour.
#' Drawn as a colour bar under `legend_title`.
#'
#' @param bar_width Width of the colour bar in inches
#' @param text_size Size of the legend title and labels in points
#'
#' @returns ggplot2 scale
#'
#' @export
rp_fill_scale <- function(bar_width = 2.6, text_size = 8) {
  gg$scale_fill_gradientn(
    colours = c(
      rev(direction_palettes$dry), neutral_fill, neutral_fill, direction_palettes$wet
    ),
    values = scales$rescale(
      c(-rev(rp_scale_anchors[-1]), -rp_scale_anchors[1], rp_scale_anchors),
      from = c(-rp_scale_limit, rp_scale_limit)
    ),
    limits = c(-rp_scale_limit, rp_scale_limit),
    oob = scales$squish,
    breaks = c(-rev(rp_scale_breaks), rp_scale_breaks),
    labels = \(x) {
      dplyr$case_when(
        x == -rp_scale_limit ~ paste0("Dry ", rp_scale_limit, "+"),
        x == rp_scale_limit ~ paste0(rp_scale_limit, "+ wet"),
        .default = as.character(abs(x))
      )
    },
    name = legend_title,
    guide = gg$guide_colourbar(
      theme = gg$theme(
        legend.key.width = gg$unit(bar_width, "in"),
        legend.key.height = gg$unit(0.09, "in"),
        legend.title.position = "top",
        legend.title = gg$element_text(size = text_size),
        legend.text = gg$element_text(size = text_size)
      ),
      frame.colour = hdx_signals_palette$hairline,
      ticks = FALSE
    )
  )
}

#' Classify return periods
#'
#' @param rp Return period in years
#'
#' @returns Factor with levels `rp_labels`, `NA` below the signal threshold
#'
#' @export
rp_class <- function(rp) {
  cut(rp, breaks = rp_breaks, labels = rp_labels, right = FALSE)
}

#' Class of an admin unit for the map legend
#'
#' Units outside their rainy season are `off_season_label`. Of the in-season
#' units, those with a return period below the signal threshold are
#' `below_threshold_label`, those at or above it with hindcast skill below
#' `seas5_r_min` (or no skill or return period available) are
#' `low_skill_label`, and the rest take their `rp_labels` class. The skill
#' check only applies to units that would otherwise alert, so the two grey
#' classes never overlap.
#'
#' @param rp Return period in the signal direction
#' @param pearson_r Detrended hindcast skill
#' @param in_season_flat Whether the trimester is in the unit's rainy season
#'
#' @returns Factor with levels `class_levels`
#'
#' @export
unit_class <- function(rp, pearson_r, in_season_flat) {
  skilled <- alert_seas5_anomaly$unit_qualifies(rp, pearson_r, in_season_flat)
  label <- dplyr$case_when(
    !(in_season_flat %in% TRUE) ~ off_season_label,
    rp < alert_seas5_anomaly$seas5_rp_years ~ below_threshold_label,
    skilled ~ as.character(rp_class(rp)),
    .default = low_skill_label
  )
  factor(label, levels = class_levels)
}
