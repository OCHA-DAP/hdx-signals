box::use(
  dplyr,
  gg = ggplot2,
  ggpattern,
  glue,
  logger,
  stats
)

box::use(
  src/images/create_images,
  src/images/plots/caption,
  src/images/plots/hdx_signals_palette,
  src/images/maps/sf_adm0,
  src/images/maps/map_theme,
  src/indicators/seas5_anomaly/utils/alert_seas5_anomaly,
  src/indicators/seas5_anomaly/utils/palette_seas5_anomaly,
  src/indicators/seas5_anomaly/utils/plot_seas5_anomaly,
  cs = src/utils/cloud_storage,
  src/utils/download_shapefile,
  src/utils/iso3_shift_longitude
)

# Classes come from `palette_seas5_anomaly`, ordered from the lowest return
# period: units below the threshold, the three return period classes of the
# alerting units (light to dark within each direction), then the off-season
# units and the in-season units held back by low skill, so every unit on the
# map is accounted for in the legend. Off-season units are light grey and
# low-skill units are the same grey, hatched.
class_levels <- palette_seas5_anomaly$class_levels
class_patterns <- stats$setNames(
  ifelse(class_levels == palette_seas5_anomaly$low_skill_label, "stripe", "none"),
  class_levels
)

# Legend text in points on the widest, 6 inch, canvas, as in the legend of the
# country plot. Narrower canvases are shown at the same width in the campaign,
# so their text is scaled down with the canvas to look the same size. The
# caption is scaled the same way.
legend_text_size <- 8
legend_title_size <- 9
legend_key_size <- 0.14
max_map_width <- 6

# stripe spacing and density, with the spacing in inches so the stripes look the
# same on every unit; the ggpattern default is relative to each unit's bounding
# box and collapses into solid grey on the small units of wide or crowded maps
stripe_spacing <- 0.06
stripe_density <- 0.35

#' Map SEAS5 anomaly
#'
#' Maps the admin 1 units alerting for the country's firing trimester, coloured
#' by the return period of the forecast anomaly in the signal direction.
#'
#' @param df_alerts Data frame of alerts
#' @param df_wrangled Wrangled data frame
#' @param df_raw Raw data frame
#' @param preview Whether or not to preview the plots
#'
#' @export
map <- function(df_alerts, df_wrangled, df_raw, preview = FALSE) {
  df_map <- df_alerts |>
    dplyr$mutate(
      # two lines so the title fits the narrower map canvases
      title = paste0(
        "Admin units forecasted as unusually\n", direction, " in the ",
        plot_seas5_anomaly$month_range(
          alert_seas5_anomaly$trimester_start(date, lead)
        ),
        " ", season_year, " season"
      )
    )

  create_images$create_images(
    df_alerts = df_map,
    df_wrangled = df_wrangled,
    df_raw = df_raw,
    image_fn = seas5_anomaly_map,
    image_use = "map",
    width = 6,
    height = 4,
    settings = "map"
  )
}

#' Map SEAS5 anomaly data for a single country
#'
#' Recomputes the alert of the latest issuance up to the alert date with
#' `alert_seas5_anomaly$monthly_signals()`: when several trimesters meet the
#' signal threshold, only the first, the one of the alert, is mapped. Shades
#' every admin 1 unit
#' that qualifies for that trimester and direction by its return period class,
#' using the direction's colour scale from `palette_seas5_anomaly`. Units
#' outside their rainy season for that trimester are light grey; in-season
#' units held back by low skill are light grey and hatched, and in-season
#' units below the return period threshold take the neutral colour of the
#' country plot. The legend text is sized for the canvas of the country, see
#' `legend_text_size`.
#' Boundaries come from the OCHA CODs on fieldmaps.io, the same source as the
#' pcodes in the data. Returns `NULL` when the boundaries cannot be downloaded
#' so the campaign is generated without a map.
#'
#' @param df_wrangled Wrangled data frame for plotting (single alerted country).
#' @param df_raw Raw data frame, not used.
#' @param title Plot title.
#' @param date Date of the alert.
#'
#' @returns Admin 1 choropleth ggplot object, or `NULL`
seas5_anomaly_map <- function(df_wrangled, df_raw, title, date) {
  iso3 <- unique(df_wrangled$iso3)
  df_issuance <- dplyr$filter(df_wrangled, date == max(date))
  signal <- alert_seas5_anomaly$monthly_signals(df_issuance)

  sf_adm1 <- tryCatch(
    download_shapefile$download_shapefile(
      url = glue$glue("https://data.fieldmaps.io/cod/originals/{tolower(iso3)}.gpkg.zip"),
      layer = glue$glue("{tolower(iso3)}_adm1")
    ),
    error = \(e) {
      logger$log_warn("No admin 1 boundaries for ", iso3, " on fieldmaps.io: ", e$message)
      NULL
    }
  )
  if (is.null(sf_adm1)) {
    return(NULL)
  }

  df_units <- df_issuance |>
    dplyr$filter(trimester == signal$trimester) |>
    dplyr$mutate(
      rp = if (signal$direction == "dry") dry_rp else wet_rp,
      rp_class = palette_seas5_anomaly$unit_class(rp, pearson_r, in_season_flat)
    )

  sf_units <- sf_adm1 |>
    dplyr$rename_with(tolower) |>
    dplyr$inner_join(df_units, by = c("adm1_pcode" = "pcode")) |>
    iso3_shift_longitude$iso3_shift_longitude(iso3)

  sf_list <- sf_adm0$sf_adm0(iso3 = iso3, action = "nothing")

  # the data source name is long, so the boundary source goes on its own line
  # to keep the caption inside the narrow map canvases
  map_caption <- caption$caption(
    indicator_id = "seas5_anomaly",
    iso3 = iso3,
    map = TRUE
  ) |>
    sub(pattern = "; Boundaries", replacement = "\nBoundaries", fixed = TRUE)

  class_fills <- stats$setNames(
    c(
      palette_seas5_anomaly$neutral_fill,
      palette_seas5_anomaly$direction_palettes[[signal$direction]],
      palette_seas5_anomaly$no_signal_fill,
      palette_seas5_anomaly$no_signal_fill
    ),
    class_levels
  )

  canvas_width <- cs$read_az_file_cached("input/iso3_map_settings.json") |>
    dplyr$filter(iso3 == !!iso3) |>
    dplyr$pull(width)
  legend_scale <- min(canvas_width, max_map_width) / max_map_width

  p <- gg$ggplot() +
    gg$geom_sf(
      data = sf_list$sf_adm0
    ) +
    ggpattern$geom_sf_pattern(
      data = sf_units,
      mapping = gg$aes(fill = rp_class, pattern = rp_class),
      color = "white",
      linewidth = 0.1,
      pattern_fill = palette_seas5_anomaly$low_skill_stripe,
      pattern_colour = palette_seas5_anomaly$low_skill_stripe,
      pattern_angle = 45,
      pattern_density = stripe_density,
      pattern_spacing = stripe_spacing,
      pattern_units = "in",
      pattern_key_scale_factor = 0.5,
      # draw a swatch for every class, including those absent from this
      # country, so the legend reads the same across campaigns
      show.legend = TRUE
    ) +
    gg$scale_fill_manual(
      values = class_fills,
      drop = FALSE
    ) +
    ggpattern$scale_pattern_manual(
      values = class_patterns,
      drop = FALSE
    ) +
    gg$coord_sf(
      clip = "off",
      crs = "OGC:CRS84"
    ) +
    gg$labs(
      x = "",
      y = "",
      fill = palette_seas5_anomaly$legend_title,
      pattern = palette_seas5_anomaly$legend_title,
      title = title,
      caption = map_caption
    ) +
    map_theme$map_theme(
      iso3 = iso3,
      use_map_settings = TRUE,
      margin_location = "title"
    ) +
    gg$theme(
      legend.key = gg$element_rect(color = hdx_signals_palette$hairline, fill = NA),
      legend.title = gg$element_text(size = legend_title_size * legend_scale, hjust = 0),
      legend.text = gg$element_text(size = legend_text_size * legend_scale),
      legend.key.size = gg$unit(legend_key_size * legend_scale, "in"),
      legend.margin = gg$margin(),
      plot.caption = gg$element_text(
        size = palette_seas5_anomaly$caption_text_size * legend_scale
      )
    )

  # wide countries get a horizontal legend under the map: one row with the
  # title on top, so the legend takes as little height from the map as possible
  if (identical(p$theme$legend.direction, "horizontal")) {
    legend_rows <- gg$guide_legend(nrow = 1, title.position = "top")
    p <- p + gg$guides(fill = legend_rows, pattern = legend_rows)
  }
  p
}
