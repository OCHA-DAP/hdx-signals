box::use(
  dplyr,
  gg = ggplot2,
  ggpattern,
  glue,
  logger,
  purrr,
  stats
)

box::use(
  src/images/create_images,
  src/images/plots/caption,
  src/images/maps/sf_adm0,
  src/images/maps/map_theme,
  src/indicators/seas5_anomaly/utils/alert_seas5_anomaly,
  src/indicators/seas5_anomaly/utils/palette_seas5_anomaly,
  src/indicators/seas5_anomaly/utils/plot_seas5_anomaly,
  src/indicators/seas5_anomaly/utils/style_seas5_anomaly,
  cs = src/utils/cloud_storage,
  src/utils/download_shapefile,
  src/utils/iso3_shift_longitude
)

# Classes come from `palette_seas5_anomaly`, ordered from the lowest return
# period: units below the threshold, the three return period classes of the
# alerting units (light to dark within each direction), then the off-season
# units and the in-season units with low skill, so every unit on the
# map is accounted for in the legend. Off-season units are white and
# low-skill units white with light hatching, both outlined in grey.
class_levels <- palette_seas5_anomaly$class_levels
class_patterns <- stats$setNames(
  ifelse(class_levels == palette_seas5_anomaly$low_skill_label, "stripe", "none"),
  class_levels
)

unassessed_classes <- c(
  palette_seas5_anomaly$off_season_label, palette_seas5_anomaly$low_skill_label
)

# Sizes are in pixels of the image as shown in the campaign, see
# `style_seas5_anomaly$px()`. Canvases narrower than the widest, 6 inch, one
# are shown at the same width, so their text and lines are scaled down with
# the canvas to look the same size.
max_map_width <- 6

# hatching of the low-skill units: lines `stripe_pixels` wide, one every
# `stripe_spacing` pixels. The spacing is absolute so the stripes look the same
# on every unit; the ggpattern default is relative to each unit's bounding box
stripe_pixels <- 2
stripe_spacing <- 6

#' Map SEAS5 anomaly
#'
#' Maps the admin 1 units alerting for the country's firing trimester, coloured
#' by the return period of the forecast anomaly in the signal direction, or in
#' both directions when the trimester fires dry and wet (see
#' `alert_seas5_anomaly$alert_directions()`).
#'
#' @param df_alerts Data frame of alerts
#' @param df_wrangled Wrangled data frame
#' @param df_raw Raw data frame
#' @param preview Whether or not to preview the plots
#'
#' @export
map <- function(df_alerts, df_wrangled, df_raw, preview = FALSE) {
  df_map <- df_alerts |>
    dplyr$left_join(
      alert_seas5_anomaly$alert_directions(df_wrangled),
      by = c("iso3", "date")
    ) |>
    dplyr$mutate(
      # two lines so the title fits the narrower map canvases
      title = paste0(
        "Admin units forecasted as unusually\n",
        purrr$map_chr(directions, paste, collapse = " or "), " in the ",
        plot_seas5_anomaly$season_range(
          alert_seas5_anomaly$trimester_start(date, lead)
        ),
        " season"
      ),
      directions = NULL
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
#' using the direction's colours from `palette_seas5_anomaly`. When the
#' trimester fires both dry and wet, one map shows both: each unit is shaded in
#' the direction of its larger return period and the legend has both scales.
#' Units
#' outside their rainy season for that trimester are white; in-season
#' units with low skill are white with light hatching whatever their return
#' period, and assessed units below the return period threshold take the
#' neutral colour of the country plot. The legend is drawn above the map by
#' `style_seas5_anomaly$legend_guide()`.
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
  both <- length(alert_seas5_anomaly$alert_directions(df_issuance)$directions[[1]]) > 1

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
      unit_direction = if (both) {
        dplyr$if_else(
          dplyr$coalesce(wet_rp, -Inf) > dplyr$coalesce(dry_rp, -Inf), "wet", "dry"
        )
      } else {
        signal$direction
      },
      rp = dplyr$if_else(unit_direction == "dry", dry_rp, wet_rp),
      rp_class = palette_seas5_anomaly$unit_class(rp, pearson_r, in_season_flat),
      fill = palette_seas5_anomaly$unit_fill(unit_direction, rp_class)
    )

  sf_units <- sf_adm1 |>
    dplyr$rename_with(tolower) |>
    dplyr$inner_join(df_units, by = c("adm1_pcode" = "pcode")) |>
    # unassessed units first, so the white borders of the units in season
    # are drawn over their grey ones
    dplyr$mutate(
      unassessed = rp_class %in% unassessed_classes,
      border = dplyr$if_else(
        unassessed, palette_seas5_anomaly$unit_border, "#FFFFFF"
      )
    ) |>
    dplyr$arrange(dplyr$desc(unassessed)) |>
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

  unassessed_chip <- list(
    fill = palette_seas5_anomaly$unassessed_fill,
    border = palette_seas5_anomaly$chip_border
  )

  canvas_width <- cs$read_az_file_cached("input/iso3_map_settings.json") |>
    dplyr$filter(iso3 == !!iso3) |>
    dplyr$pull(width)
  canvas_scale <- min(canvas_width, max_map_width) / max_map_width

  gg$ggplot() +
    gg$geom_sf(
      data = sf_list$sf_adm0
    ) +
    ggpattern$geom_sf_pattern(
      data = sf_units,
      mapping = gg$aes(fill = fill, pattern = rp_class, colour = border),
      linewidth = style_seas5_anomaly$px_line(1, canvas_scale),
      pattern_fill = palette_seas5_anomaly$hatch_colour,
      pattern_colour = NA,
      pattern_angle = 45,
      pattern_density = stripe_pixels / stripe_spacing,
      pattern_spacing = style_seas5_anomaly$px(stripe_spacing, canvas_scale),
      pattern_units = "in",
      show.legend = FALSE
    ) +
    gg$scale_fill_identity() +
    gg$scale_colour_identity() +
    ggpattern$scale_pattern_manual(values = class_patterns) +
    # the same legend on every map, including the classes absent from this
    # country
    gg$guides(
      custom = style_seas5_anomaly$legend_guide(
        direction = if (!both) signal$direction,
        extras = list(
          c(label = palette_seas5_anomaly$off_season_label, unassessed_chip),
          c(
            label = palette_seas5_anomaly$low_skill_label,
            unassessed_chip,
            hatch = TRUE
          )
        ),
        scale = canvas_scale
      )
    ) +
    gg$coord_sf(
      clip = "off",
      crs = "OGC:CRS84"
    ) +
    gg$labs(
      title = title
    ) +
    map_theme$footer_labs(map_caption) +
    map_theme$map_theme(
      iso3 = iso3,
      use_map_settings = TRUE,
      margin_location = "title"
    ) +
    style_seas5_anomaly$theme_seas5(canvas_scale, disclaimer = TRUE)
}
