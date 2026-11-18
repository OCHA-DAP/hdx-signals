box::use(dplyr)

box::use(
  src/images/plots/hdx_signals_palette,
  src/indicators/seas5_anomaly/utils/alert_seas5_anomaly
)

#' Return period classes and colours shared by the SEAS5 anomaly plot and map
#'
#' Return periods at or above the signal threshold fall in three classes, light
#' to dark. Dry anomalies use the HDX warning (orange) scale and wet anomalies
#' the HDX primary (blue) scale, at matching depths (steps 3, 5 and 7) so
#' neither direction reads as more severe. Return periods below the threshold
#' share the neutral `below_threshold_fill`.
#'
#' @export
rp_breaks <- c(alert_seas5_anomaly$seas5_rp_years, 10, 20, Inf)

# ≤ and ≥ are the less-than-or-equal and greater-than-or-equal signs,
# written as escapes so the file reads the same in any locale
#' @rdname rp_breaks
#' @export
rp_labels <- c(
  paste0(rp_breaks[1], " ≤ RP < ", rp_breaks[2]),
  paste0(rp_breaks[2], " ≤ RP < ", rp_breaks[3]),
  paste0("RP ≥ ", rp_breaks[3])
)

#' @rdname rp_breaks
#' @export
below_threshold_label <- paste0("RP < ", rp_breaks[1])

#' @rdname rp_breaks
#' @export
low_skill_label <- "Low skill"

#' @rdname rp_breaks
#' @export
off_season_label <- "Off season"

#' @rdname rp_breaks
#' @export
class_levels <- c(
  below_threshold_label, rp_labels, low_skill_label, off_season_label
)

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

#' @rdname rp_breaks
#' @export
below_threshold_fill <- hdx_signals_palette$map_fill

#' @rdname rp_breaks
#' @export
low_skill_fill <- hdx_signals_palette$map_boundary

#' @rdname rp_breaks
#' @export
off_season_fill <- hdx_signals_palette$map_fill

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

#' Labels of the return period classes of each direction
#'
#' One label per colour of `direction_palettes`, for legends showing both
#' directions at once, e.g. `"Dry, 5 ≤ RP < 10"`.
#'
#' @returns Named list with the `dry` and `wet` character vectors of labels
#'
#' @export
direction_labels <- list(
  dry = paste0("Dry, ", rp_labels),
  wet = paste0("Wet, ", rp_labels)
)

#' Class of a country alert, by direction and return period
#'
#' Countries are classed like the alerting admin 1 units of the map, on the
#' average return period of their assessed units. An alerting country whose
#' average falls below the signal threshold takes the lowest class.
#'
#' @param direction Direction of the alert, `"dry"` or `"wet"`
#' @param rp Average return period of the assessed units in that direction
#'
#' @returns Factor with levels `direction_labels`, dry then wet
#'
#' @export
direction_class <- function(direction, rp) {
  class_index <- as.integer(rp_class(pmax(rp, rp_breaks[1])))
  label <- ifelse(
    direction == "dry",
    direction_labels$dry[class_index],
    direction_labels$wet[class_index]
  )
  factor(label, levels = unlist(direction_labels, use.names = FALSE))
}

#' Class of an admin 1 unit for the map legend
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
