box::use(
  dplyr
)

box::use(
  src/images/plots/hdx_signals_palette,
  src/indicators/seas5_anomaly/utils/alert_seas5_anomaly
)

#' Return period classes and colours shared by the SEAS5 anomaly images
#'
#' The country plot, the country map, the global map and the web page use the
#' same return period classes, with breaks at the signal threshold, 10 and 30
#' years. A class includes its lower break and not its upper one. Each class
#' has one colour per direction: dry anomalies use the HDX warning (orange)
#' scale and wet anomalies the HDX primary (blue) scale, light to dark.
#' Return periods below the threshold share the neutral `neutral_fill`.
#'
#' The class is taken from the rounded return period, the value printed in
#' the labels of the country plot, so a "1-in-10-yr" bar is always in the
#' 10-30 class even when the average is 9.6.
#'
#' @export
rp_breaks <- c(alert_seas5_anomaly$seas5_rp_years, 10, 30, Inf)

#' @rdname rp_breaks
#' @export
rp_labels <- c(
  paste0(rp_breaks[1], "–", rp_breaks[2]),
  paste0(rp_breaks[2], "–", rp_breaks[3]),
  paste0(rp_breaks[3], "+")
)

#' @rdname rp_breaks
#' @export
below_threshold_label <- paste("Under", rp_breaks[1])

# Label of the class below the threshold on the global map, where its colour
# is also the one of the monitored countries without a signal
#' @rdname rp_breaks
#' @export
neutral_map_label <- paste0(below_threshold_label, " or\nno signal")

#' @rdname rp_breaks
#' @export
off_season_label <- "Off season"

#' @rdname rp_breaks
#' @export
low_skill_label <- "Low skill"

#' @rdname rp_breaks
#' @export
not_monitored_label <- "Not monitored"

#' @rdname rp_breaks
#' @export
class_levels <- c(
  below_threshold_label, rp_labels, off_season_label, low_skill_label
)

#' @rdname rp_breaks
#' @export
legend_title <- "Return period (years)"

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

# Fills on which labels are white; labels are `text_data` on all others
#' @rdname rp_breaks
#' @export
dark_fills <- c(
  hdx_signals_palette$warning_orange_dark,
  hdx_signals_palette$primary_blue,
  hdx_signals_palette$primary_blue_dark
)

# Countries that are not monitored on the global map; monitored ones
# without a signal take `neutral_fill`
#' @rdname rp_breaks
#' @export
not_monitored_fill <- "#FFFFFF"

# On the map, off-season admin units are white and low-skill ones white with light
# hatching in `hatch_colour`; both are outlined in `unit_border`
#' @rdname rp_breaks
#' @export
unassessed_fill <- "#FFFFFF"

#' @rdname rp_breaks
#' @export
hatch_colour <- hdx_signals_palette$hairline

#' @rdname rp_breaks
#' @export
unit_border <- hdx_signals_palette$map_boundary

#' @rdname rp_breaks
#' @export
chip_border <- "#B1C1C2"

# Text colours: data labels and titles, subtitles with legends and axis
# labels, footers and notes. All reach a contrast of 4.5:1 on white.
#' @rdname rp_breaks
#' @export
text_data <- "#1F2324"

#' @rdname rp_breaks
#' @export
text_label <- hdx_signals_palette$map_label

#' @rdname rp_breaks
#' @export
text_footer <- "#5E6A6B"

#' @rdname rp_breaks
#' @export
line_grey <- hdx_signals_palette$neutral_grey_dark

#' @rdname rp_breaks
#' @export
grid_colour <- "#EBEFF0"

#' Classify return periods
#'
#' @param rp Return period in years
#'
#' @returns Factor with levels `below_threshold_label` and `rp_labels`, from
#'     the rounded return period
#'
#' @export
rp_class <- function(rp) {
  cut(
    round(rp),
    breaks = c(-Inf, rp_breaks),
    labels = c(below_threshold_label, rp_labels),
    right = FALSE
  )
}

#' Colours of the return period classes in one direction
#'
#' @param direction Direction of the anomaly, `"dry"` or `"wet"`
#'
#' @returns Character vector of colours named by `below_threshold_label` and
#'     `rp_labels`
#'
#' @export
class_fills <- function(direction) {
  c(neutral_fill, direction_palettes[[direction]]) |>
    `names<-`(c(below_threshold_label, rp_labels))
}

#' Colour of a return period in a direction
#'
#' @param direction Direction of the anomaly, `"dry"` or `"wet"`
#' @param rp Return period in years
#'
#' @returns Character vector of colours, the one of the class of `rp`
#'
#' @export
rp_fill <- function(direction, rp) {
  class <- as.integer(rp_class(rp))
  unname(dplyr$if_else(
    direction == "dry",
    class_fills("dry")[class],
    class_fills("wet")[class]
  ))
}

#' Colour of an admin unit on the map
#'
#' @param direction Direction of the unit's anomaly, `"dry"` or `"wet"`
#' @param class Class of the unit, from `unit_class()`
#'
#' @returns Character vector of colours: the one of the class in the
#'     direction, or `unassessed_fill` for off-season and low-skill units
#'
#' @export
unit_fill <- function(direction, class) {
  class <- as.character(class)
  dplyr$coalesce(
    dplyr$if_else(
      direction == "dry",
      unname(class_fills("dry")[class]),
      unname(class_fills("wet")[class])
    ),
    unassessed_fill
  )
}

#' Class of an admin unit for the map legend
#'
#' Units outside their rainy season are `off_season_label`. Of the in-season
#' units, those with hindcast skill below `seas5_r_min` (or no skill or return
#' period available) are `low_skill_label`, whatever their return period, so
#' the units left on the map are those the signal assesses (see
#' `alert_seas5_anomaly$unit_assessed()`) and are the same in both directions.
#' Of these, units with a return period below the signal threshold are
#' `below_threshold_label` and the rest take their `rp_labels` class.
#'
#' @param rp Return period in the signal direction
#' @param pearson_r Detrended hindcast skill
#' @param in_season_flat Whether the trimester is in the unit's rainy season
#'
#' @returns Factor with levels `class_levels`
#'
#' @export
unit_class <- function(rp, pearson_r, in_season_flat) {
  assessed <- alert_seas5_anomaly$unit_assessed(pearson_r, in_season_flat)
  label <- dplyr$case_when(
    !(in_season_flat %in% TRUE) ~ off_season_label,
    !assessed | is.na(rp) ~ low_skill_label,
    rp < alert_seas5_anomaly$seas5_rp_years ~ below_threshold_label,
    .default = as.character(rp_class(rp))
  )
  factor(label, levels = class_levels)
}
