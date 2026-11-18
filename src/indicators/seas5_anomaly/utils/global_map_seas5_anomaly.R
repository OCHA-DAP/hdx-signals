box::use(
  dplyr,
  gg = ggplot2,
  sf,
  stats
)

box::use(
  src/images/maps/fit_canvas,
  src/images/maps/map_theme,
  src/images/plots/hdx_signals_palette,
  src/images/save_image,
  src/indicators/seas5_anomaly/utils/alert_seas5_anomaly,
  src/indicators/seas5_anomaly/utils/palette_seas5_anomaly,
  cs = src/utils/cloud_storage,
  src/utils/formatters
)

seas5_anomaly <- "seas5_anomaly"

# Equal Earth, the equal-area world projection encouraged by the UN General
# Assembly, so countries are shown at their true relative size
equal_earth <- "+proj=eqearth"

# tolerance in metres used to simplify the boundaries, which are far more
# detailed than a 6 inch world map can show
simplify_tolerance <- 10000

# canvas in inches: Equal Earth is about twice as wide as it is high, plus the
# title, legend and caption
map_width <- 6
map_height <- 4.4

# same colours as the country map: return period classes, light to dark, on
# the orange scale for dry alerts and the blue scale for wet alerts
class_fills <- stats$setNames(
  unlist(palette_seas5_anomaly$direction_palettes, use.names = FALSE),
  unlist(palette_seas5_anomaly$direction_labels, use.names = FALSE)
)

#' Global map of the SEAS5 anomaly alerts of a campaign
#'
#' Creates the image shown once per campaign, under the list of locations: a
#' world map colouring every alerting country by the direction of its alert,
#' uploaded to Mailchimp like the other campaign images. See
#' `seas5_anomaly_global_map()`.
#'
#' @param df_alerts Data frame of the alerts included in the campaign
#'
#' @returns List with the `id` and `url` of the uploaded image and its `alt`
#'     text
#'
#' @export
campaign_image <- function(df_alerts) {
  sf_world <- cs$read_az_file_cached("input/un_geodata_complex.geojson")
  data_source <- cs$read_az_file_cached("input/indicator_mapping.parquet") |>
    dplyr$filter(indicator_id == seas5_anomaly) |>
    dplyr$pull(data_source)

  df_image <- save_image$save_image(
    p = fit_canvas$fit_canvas(
      seas5_anomaly_global_map(df_alerts, sf_world, data_source),
      width = map_width,
      height = map_height
    ),
    iso3 = "global",
    indicator_id = seas5_anomaly,
    date = max(df_alerts$date),
    width = map_width,
    height = map_height
  )

  list(
    id = df_image$id,
    url = df_image$url,
    alt = "World map of the countries with an unusual seasonal rainfall forecast"
  )
}

#' Period covered by the trimesters of a set of alerts
#'
#' @param df_alerts Data frame of alerts, with the issuance `date` and the
#'     `lead` of each alerting trimester
#'
#' @returns String from the first month of the earliest trimester to the last
#'     month of the latest, e.g. `"Dec 2026 to May 2027"`
#'
#' @export
forecast_window <- function(df_alerts) {
  starts <- alert_seas5_anomaly$trimester_start(df_alerts$date, df_alerts$lead)
  paste(
    format(min(starts), "%b %Y"),
    "to",
    format(alert_seas5_anomaly$trimester_start(max(starts), 2), "%b %Y")
  )
}

#' World map of the countries with a SEAS5 anomaly alert
#'
#' Draws all countries in the Equal Earth projection and fills those with an
#' alert like the alerting areas of the country maps: by the return period
#' class of the alert, on the orange scale when dry and the blue scale when wet
#' (see `palette_seas5_anomaly$direction_class()`). A country has one alert per
#' issuance, on the first trimester meeting the signal threshold, so later
#' trimesters are not shown. When a country has alerts from several issuances,
#' the latest is shown. Antarctica is left out.
#'
#' @param df_alerts Data frame of alerts, with `iso3`, `date`, `direction`,
#'     `rp` and `lead`
#' @param sf_world Simple features of the world's countries, with the ISO3 code
#'     in `ISO3CD`
#' @param data_source Name of the data source, for the caption
#'
#' @returns ggplot object
#'
#' @export
seas5_anomaly_global_map <- function(df_alerts, sf_world, data_source) {
  df_direction <- df_alerts |>
    dplyr$slice_max(date, by = iso3, with_ties = FALSE) |>
    dplyr$transmute(
      ISO3CD = iso3,
      rp_class = palette_seas5_anomaly$direction_class(direction, rp)
    )

  sf_map <- sf_world |>
    dplyr$filter(ISO3CD != "ATA") |>
    # split the polygons crossing 180 degrees, otherwise their edges are drawn
    # as lines across the whole map
    sf$st_wrap_dateline(options = c("WRAPDATELINE=YES", "DATELINEOFFSET=10")) |>
    sf$st_transform(equal_earth) |>
    sf$st_simplify(preserveTopology = TRUE, dTolerance = simplify_tolerance)

  gg$ggplot() +
    gg$geom_sf(
      data = sf_map,
      fill = hdx_signals_palette$map_fill,
      color = hdx_signals_palette$map_boundary,
      linewidth = 0.1
    ) +
    gg$geom_sf(
      data = dplyr$inner_join(sf_map, df_direction, by = "ISO3CD"),
      mapping = gg$aes(fill = rp_class),
      color = "white",
      linewidth = 0.1,
      # draw every swatch, also for classes without a country
      show.legend = TRUE
    ) +
    gg$scale_fill_manual(values = class_fills, drop = FALSE) +
    # one row per direction
    gg$guides(fill = gg$guide_legend(nrow = 2, byrow = TRUE, title.position = "top")) +
    gg$coord_sf(crs = equal_earth, datum = NA) +
    gg$labs(
      x = "",
      y = "",
      fill = "Return period (RP, years)",
      title = paste0(
        "Countries with an unusual seasonal\nrainfall forecast, ",
        forecast_window(df_alerts)
      ),
      caption = paste0(
        "Data source: ", data_source, "; Boundaries - UN Geodata\n",
        "Forecast issued ", format(max(df_alerts$date), "%B %Y"),
        ", created ", formatters$format_date(Sys.Date()), "\n",
        "The boundaries and names shown and the designations used on this map\n",
        "do not imply official endorsement or acceptance by the United Nations."
      )
    ) +
    map_theme$map_theme(iso3 = NULL, use_map_settings = FALSE) +
    gg$theme(
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.justification = "left",
      legend.key = gg$element_rect(color = hdx_signals_palette$hairline, fill = NA)
    )
}
