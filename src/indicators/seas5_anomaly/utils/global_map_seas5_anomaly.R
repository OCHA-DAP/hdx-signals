box::use(
  dplyr,
  gg = ggplot2,
  sf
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
map_height <- 4.7

# latitudes shown: the empty polar oceans are cut off so the countries are
# drawn larger
latitude_range <- c(-56, 80)

#' Meaning of the two colours of the countries without an alert
#'
#' First line of the caption of the global map, also shown under the map of
#' the web page.
#'
#' @export
grey_note <- paste(
  "Light grey: no signal (forecast not unusual, low skill or off season).",
  "White: not monitored."
)

#' Global map of the SEAS5 anomaly alerts of a campaign
#'
#' Creates the image shown once per campaign, above the list of locations: a
#' world map colouring every alerting country by the direction and return
#' period of its alert, uploaded to Mailchimp like the other campaign images.
#' See `seas5_anomaly_global_map()`.
#'
#' @param df_alerts Data frame of the alerts included in the campaign
#' @param df_wrangled Wrangled data frame, whose countries are the monitored
#'     ones
#'
#' @returns List with the `id` and `url` of the uploaded image and its `alt`
#'     text
#'
#' @export
campaign_image <- function(df_alerts, df_wrangled) {
  sf_world <- cs$read_az_file_cached("input/un_geodata_complex.geojson")
  data_source <- cs$read_az_file_cached("input/indicator_mapping.parquet") |>
    dplyr$filter(indicator_id == seas5_anomaly) |>
    dplyr$pull(data_source)

  df_image <- save_image$save_image(
    p = fit_canvas$fit_canvas(
      seas5_anomaly_global_map(
        df_alerts, sf_world, data_source, monitored = unique(df_wrangled$iso3)
      ),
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

#' Countries of the world in the Equal Earth projection
#'
#' Prepares the boundaries for the global map and for the map of the web
#' page: Antarctica is left out, polygons crossing 180 degrees are split and
#' the boundaries are simplified.
#'
#' @param sf_world Simple features of the world's countries, with the ISO3 code
#'     in `ISO3CD`
#'
#' @returns Simple features in the Equal Earth projection
#'
#' @export
world_projected <- function(sf_world) {
  sf_world |>
    dplyr$filter(ISO3CD != "ATA") |>
    # split the polygons crossing 180 degrees, otherwise their edges are drawn
    # as lines across the whole map
    sf$st_wrap_dateline(options = c("WRAPDATELINE=YES", "DATELINEOFFSET=10")) |>
    sf$st_transform(equal_earth) |>
    sf$st_simplify(preserveTopology = TRUE, dTolerance = simplify_tolerance)
}

#' Vertical limits of the world map, in Equal Earth coordinates
#'
#' @returns Numeric vector with the bottom and top limit, at `latitude_range`
#'
#' @export
world_y_limits <- function() {
  sf$st_sfc(
    lapply(latitude_range, \(latitude) sf$st_point(c(0, latitude))),
    crs = "OGC:CRS84"
  ) |>
    sf$st_transform(equal_earth) |>
    sf$st_coordinates() |>
    _[, "Y"] |>
    unname()
}

#' World map of the countries with a SEAS5 anomaly alert
#'
#' Draws all countries in the Equal Earth projection. Countries with an alert
#' are filled by the average return period of the alert on the continuous
#' scale of the country plot (`palette_seas5_anomaly$rp_fill_scale()`): orange
#' when dry, blue when wet, darker when rarer. Monitored countries without an
#' alert (forecast not unusual, low skill or off season) are light grey, and
#' countries that are not monitored are white. A country has one alert per
#' issuance, on the first trimester meeting the signal threshold, so later
#' trimesters are not shown. When a country has alerts from several issuances,
#' the latest is shown. An alerting country whose average return period is
#' below the signal threshold is drawn at the threshold, so it does not look
#' like a country without an alert. Antarctica and the polar oceans are left
#' out.
#'
#' @param df_alerts Data frame of alerts, with `iso3`, `date`, `direction`,
#'     `rp` and `lead`
#' @param sf_world Simple features of the world's countries, with the ISO3 code
#'     in `ISO3CD`
#' @param data_source Name of the data source, for the caption
#' @param monitored ISO3 codes of the monitored countries
#'
#' @returns ggplot object
#'
#' @export
seas5_anomaly_global_map <- function(df_alerts, sf_world, data_source, monitored) {
  df_alerting <- df_alerts |>
    dplyr$slice_max(date, by = iso3, with_ties = FALSE) |>
    dplyr$transmute(
      ISO3CD = iso3,
      signed_rp = palette_seas5_anomaly$signed_rp(
        direction, pmax(rp, alert_seas5_anomaly$seas5_rp_years)
      )
    )

  sf_map <- world_projected(sf_world)

  gg$ggplot() +
    gg$geom_sf(
      data = sf_map,
      fill = "white",
      color = hdx_signals_palette$map_boundary,
      linewidth = 0.1
    ) +
    gg$geom_sf(
      data = dplyr$filter(sf_map, ISO3CD %in% monitored),
      fill = palette_seas5_anomaly$no_signal_fill,
      color = hdx_signals_palette$map_boundary,
      linewidth = 0.1
    ) +
    gg$geom_sf(
      data = dplyr$inner_join(sf_map, df_alerting, by = "ISO3CD"),
      mapping = gg$aes(fill = signed_rp),
      color = "white",
      linewidth = 0.1
    ) +
    palette_seas5_anomaly$rp_fill_scale(bar_width = 3) +
    gg$coord_sf(crs = equal_earth, datum = NA, ylim = world_y_limits(), expand = FALSE) +
    gg$labs(
      x = "",
      y = "",
      title = paste0(
        "Countries with an unusual seasonal\nrainfall forecast, ",
        forecast_window(df_alerts)
      ),
      caption = paste0(
        grey_note, "\n",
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
      # room for the first label of the colour bar, which is centred on its end
      legend.margin = gg$margin(l = 0.25, unit = "in"),
      plot.title = gg$element_text(margin = gg$margin(b = 0.08, unit = "in")),
      plot.caption = gg$element_text(size = palette_seas5_anomaly$caption_text_size)
    )
}
