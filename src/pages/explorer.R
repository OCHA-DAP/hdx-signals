box::use(
  dplyr,
  glue,
  jsonlite,
  purrr,
  sf
)

box::use(
  src/indicators/seas5_anomaly/utils/alert_seas5_anomaly,
  src/indicators/seas5_anomaly/utils/global_map_seas5_anomaly,
  src/indicators/seas5_anomaly/utils/page_seas5_anomaly,
  src/indicators/seas5_anomaly/utils/palette_seas5_anomaly
)

# width of the map in SVG units; coordinates are rounded to `svg_digits`
svg_width <- 1000
svg_digits <- 1

# return periods at which the colour bar of the legend is sampled and labelled
legend_stops <- seq(-30, 30, by = 0.5)
legend_labels <- c("dry 30+", "20", "10", "5", "5", "10", "20", "30+ wet")

#' Front page of the seasonal rainfall forecast site
#'
#' Builds the body of the page that lets a reader browse the signals: a menu
#' with the issuances, a world map of the locations with a signal in the chosen
#' issuance, a menu with those locations and a list of their headlines. The map
#' has the colours of the global map of the campaign
#' (`global_map_seas5_anomaly$seas5_anomaly_global_map()`). Picking a location
#' in the menu, on the map or in the list opens its page. The data of all
#' issuances is embedded in the page and `assets/explorer.js` switches between
#' them, so the page needs no server.
#'
#' @param title Title of the page
#' @param df_locations Data frame with one row per location and issuance with a
#'     signal: `iso3`, `location`, `date`, `direction`, `rp` and `summary_short`
#' @param sf_world Simple features of the world's countries, with the ISO3 code
#'     in `ISO3CD` and the name in `ROMNAM`
#' @param monitored ISO3 codes of the monitored countries
#'
#' @returns HTML string, a row of the HDX Signals template
#'
#' @export
explorer_body <- function(title, df_locations, sf_world, monitored) {
  glue$glue(
    '
<tr>
    <td style="padding:12px 24px" class="mceTextBlockContainer">
        <style>{read_asset("explorer.css")}</style>
        <div class="mceText">
            <h1>{title}</h1>
            <p>Seasonal rainfall forecasts that are unusually dry or wet, by
            forecast issuance. Choose an issuance, then a location in the menu
            or on the map to see its signal.</p>
            <div class="explorer-controls">
                <label for="explorer-issuance">Forecast issued
                    <select id="explorer-issuance"></select>
                </label>
                <label for="explorer-location">Location
                    <select id="explorer-location"></select>
                </label>
            </div>
            {world_svg(sf_world)}
            {legend_html()}
            <h2 id="explorer-heading"></h2>
            <ul id="explorer-list"></ul>
        </div>
        <script type="application/json" id="explorer-data">{explorer_json(df_locations, monitored)}</script>
        <script>{read_asset("explorer.js")}</script>
    </td>
</tr>
    '
  )
}

#' Data of the front page, as JSON
#'
#' One entry per issuance, latest first, with its locations in alphabetical
#' order: name, headline, path of the page and fill colour on the map, from
#' `palette_seas5_anomaly$rp_fill_scale()`. As on the global map, a location
#' whose average return period is below the signal threshold is coloured at the
#' threshold.
#'
#' @param df_locations Data frame with one row per location and issuance, see
#'     `explorer_body()`
#' @param monitored ISO3 codes of the monitored countries
#'
#' @returns JSON string, safe to embed in a `<script>` element
explorer_json <- function(df_locations, monitored) {
  fill_scale <- palette_seas5_anomaly$rp_fill_scale()
  issuances <- df_locations |>
    dplyr$arrange(dplyr$desc(date), location) |>
    dplyr$mutate(
      fill = fill_scale$map(palette_seas5_anomaly$signed_rp(
        direction, pmax(rp, alert_seas5_anomaly$seas5_rp_years)
      )),
      url = page_seas5_anomaly$location_path(date, iso3)
    ) |>
    dplyr$group_by(date) |>
    dplyr$group_map(\(df, key) {
      list(
        id = page_seas5_anomaly$issuance_id(key$date),
        label = format(key$date, "%B %Y"),
        locations = dplyr$select(
          df, iso3, name = location, headline = summary_short, fill, url
        )
      )
    }) |>
    rev()

  list(
    issuances = issuances,
    monitored = sort(unique(monitored)),
    fills = list(
      noSignal = palette_seas5_anomaly$no_signal_fill,
      notMonitored = "#FFFFFF"
    )
  ) |>
    jsonlite$toJSON(auto_unbox = TRUE) |>
    # keeps a "</script>" in the data from closing the element
    gsub(pattern = "</", replacement = "<\\/", fixed = TRUE)
}

#' World map as inline SVG
#'
#' One `<path>` per country, in the Equal Earth projection and cropped like the
#' global map of the campaign, carrying the ISO3 code and name of the country
#' so the page script can colour and link it. Territories sharing an ISO3 code
#' are separate paths.
#'
#' @param sf_world Simple features of the world's countries, with the ISO3 code
#'     in `ISO3CD` and the name in `ROMNAM`
#'
#' @returns SVG string
world_svg <- function(sf_world) {
  sf_map <- global_map_seas5_anomaly$world_projected(sf_world) |>
    dplyr$filter(!sf$st_is_empty(geometry)) |>
    sf$st_cast("MULTIPOLYGON")
  bbox <- sf$st_bbox(sf_map)
  y_limits <- global_map_seas5_anomaly$world_y_limits()
  svg_scale <- svg_width / (bbox[["xmax"]] - bbox[["xmin"]])

  # one row per vertex; L1 is the ring, L2 the polygon and L3 the country
  df_paths <- sf$st_coordinates(sf_map) |>
    dplyr$as_tibble() |>
    dplyr$mutate(
      x = round((X - bbox[["xmin"]]) * svg_scale, svg_digits),
      y = round((y_limits[2] - Y) * svg_scale, svg_digits)
    ) |>
    dplyr$summarise(
      ring = paste0("M", paste(x, y, collapse = "L"), "Z"),
      .by = c(L3, L2, L1)
    ) |>
    dplyr$summarise(d = paste(ring, collapse = ""), .by = L3)

  paths <- glue$glue(
    '<path data-iso3="{iso3}" data-name="{name}" fill="#FFFFFF" d="{d}"><title>{name}</title></path>',
    iso3 = sf_map$ISO3CD[df_paths$L3],
    name = escape_html(sf_map$ROMNAM[df_paths$L3]),
    d = df_paths$d
  )
  height <- round(diff(y_limits) * svg_scale, svg_digits)
  glue$glue(
    '<svg class="explorer-map" viewBox="0 0 {svg_width} {height}" role="group" ',
    'aria-label="World map of the locations with a signal">',
    "{paste(paths, collapse = '\n')}</svg>"
  )
}

#' Legend of the map: colour bar of the return period and the two greys
#'
#' @returns HTML string
legend_html <- function() {
  fill_scale <- palette_seas5_anomaly$rp_fill_scale()
  stops <- paste(fill_scale$map(legend_stops), collapse = ", ")
  no_signal_fill <- palette_seas5_anomaly$no_signal_fill
  labels <- paste0("<span>", legend_labels, "</span>", collapse = "")
  glue$glue(
    '
<div class="explorer-legend">
    <div>{palette_seas5_anomaly$legend_title}</div>
    <div class="explorer-bar" style="background:linear-gradient(to right, {stops})"></div>
    <div class="explorer-bar-labels">{labels}</div>
    <div class="explorer-swatches">
        <span><span class="explorer-swatch" style="background:{no_signal_fill}"></span>
            No signal: forecast not unusual, low skill or off season</span>
        <span><span class="explorer-swatch" style="background:#FFFFFF"></span>Not monitored</span>
    </div>
</div>
    '
  )
}

#' Escape text for use in HTML content and attributes
#'
#' @param text Character vector
#'
#' @returns Character vector
escape_html <- function(text) {
  purrr$reduce2(
    c("&", "<", ">", '"'),
    c("&amp;", "&lt;", "&gt;", "&quot;"),
    \(escaped, character, entity) gsub(character, entity, escaped, fixed = TRUE),
    .init = text
  )
}

#' Read a file of the `assets` folder as one string
#'
#' @param name File name
#'
#' @returns Character string
read_asset <- function(name) {
  paste(readLines(box::file("assets", name), warn = FALSE), collapse = "\n")
}
