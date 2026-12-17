box::use(
  dplyr,
  glue,
  logger,
  purrr
)

box::use(
  src/email/components/create_template,
  src/email/components/email_body,
  src/email/components/text_block,
  src/indicators/seas5_anomaly/utils/alert_seas5_anomaly,
  src/indicators/seas5_anomaly/utils/page_seas5_anomaly,
  src/indicators/seas5_anomaly/utils/raw_seas5_anomaly,
  src/indicators/seas5_anomaly/utils/wrangle_seas5_anomaly,
  src/pages/explorer,
  cs = src/utils/cloud_storage
)

seas5_anomaly <- "seas5_anomaly"

# row of the email template linking to the web version of the email, which
# has no place on a web page
email_header_row <- "(?m)^.*View this email in your browser.*\n"

# text of the links from a location page back to the front page
back_link_text <- "Back to all countries"

# direction of a signal as written in its plot title, used when the alert
# cannot be recomputed from the forecast data
title_direction <- "^Unusually (dry|wet) .*$"

#' Build the GitHub Pages site of the seasonal rainfall forecast signals
#'
#' The emails of the `seas5_anomaly` indicator only cover the locations with a
#' Humanitarian Response Plan. This builds the site they link to:
#'
#' - a front page (`index.html`) with a menu of the issuances, a world map of
#' the locations with a signal in the chosen issuance and a menu of those
#' locations, see `explorer$explorer_body()`;
#' - one page per location and issuance, at
#' `page_seas5_anomaly$location_path()`, with the signal of that location only,
#' opened from the front page.
#'
#' The whole site is rebuilt from the approved signals on every run, so nothing
#' is stored between runs.
#'
#' @param df_signals Data frame of approved signals, as in
#'     `output/signals.parquet`
#' @param df_ind Indicator mapping, as in `input/indicator_mapping.parquet`
#' @param df_alerts Data frame of `seas5_anomaly` alerts with the `rp` and
#'     `rp_direction` of each `iso3` and `date`, used to colour the map: for an
#'     alert firing both dry and wet they are those of the rarer signal
#' @param sf_world Simple features of the world's countries, with the ISO3 code
#'     in `ISO3CD` and the name in `ROMNAM`
#' @param monitored ISO3 codes of the monitored countries
#' @param dir Directory to write the site to
#'
#' @returns Paths of the files written, invisibly
#'
#' @export
build_pages <- function(df_signals, df_ind, df_alerts, sf_world, monitored, dir) {
  campaign_details <- df_ind |>
    dplyr$filter(indicator_id == seas5_anomaly) |>
    dplyr$transmute(title = indicator_subject, banner_url) |>
    as.list()

  df_locations <- df_signals |>
    dplyr$filter(indicator_id == seas5_anomaly) |>
    dplyr$left_join(
      dplyr$select(df_alerts, iso3, date, direction = rp_direction, rp),
      by = c("iso3", "date")
    ) |>
    dplyr$mutate(
      # an alert that can no longer be recomputed keeps its direction, at the
      # signal threshold
      direction = dplyr$coalesce(direction, sub(title_direction, "\\1", plot_title)),
      rp = dplyr$coalesce(rp, alert_seas5_anomaly$seas5_rp_years),
      path = page_seas5_anomaly$location_path(date, iso3)
    ) |>
    dplyr$arrange(dplyr$desc(date), location)

  htmls <- c(
    explorer$explorer_body(campaign_details$title, df_locations, sf_world, monitored) |>
      site_template(campaign_details, "index.html"),
    purrr$map_chr(
      split(df_locations, seq_len(nrow(df_locations))),
      \(df) location_html(campaign_details, df)
    )
  )
  files <- file.path(dir, c("index.html", df_locations$path))

  purrr$walk(unique(dirname(files)), dir.create, recursive = TRUE, showWarnings = FALSE)
  purrr$walk2(htmls, files, \(html, file) writeLines(html, file, useBytes = TRUE))
  logger$log_info("Wrote ", length(files), " pages to ", dir)
  invisible(files)
}

#' HTML of the page of a location and issuance
#'
#' Same body as the campaign, with that location only, between two links
#' back to the front page opened on the issuance: one at the top and one at
#' the bottom of the page.
#'
#' @param campaign_details List with the `title` and `banner_url` of the indicator
#' @param df_location Single-row data frame with the signal of the location
#'
#' @returns HTML string
location_html <- function(campaign_details, df_location) {
  # relative, so the site also works when served from another address
  front_page <- paste0(
    "../../?issuance=", page_seas5_anomaly$issuance_id(df_location$date)
  )
  back_link <- text_block$add_text(
    text = glue$glue("<a href='{front_page}'>{back_link_text}</a>")
  )
  paste0(
    back_link,
    email_body$create_body(
      campaign_details = campaign_details,
      df_campaign_content = df_location
    ),
    back_link
  ) |>
    site_template(campaign_details, df_location$path)
}

#' Wrap a body in the HDX Signals template, for the web
#'
#' Uses the email template, without the row linking to the web version of the
#' email and with the Mailchimp merge tags replaced or removed, as nothing
#' would fill them in outside of Mailchimp.
#'
#' @param body HTML body
#' @param campaign_details List with the `title` and `banner_url` of the indicator
#' @param path Path of the page within the site, to name it in errors
#'
#' @returns HTML string
site_template <- function(body, campaign_details, path) {
  html <- create_template$create_template(
    body = body,
    banner_url = campaign_details$banner_url,
    archive_url = ""
  ) |>
    sub(pattern = "*|MC:SUBJECT|*", replacement = campaign_details$title, fixed = TRUE)

  html <- sub(email_header_row, "", html, perl = TRUE)

  html <- gsub("<!--\\*\\|IF:MC_PREVIEW_TEXT\\|\\*-->.*?<!--\\*\\|END:IF\\|\\*-->", "", html)
  html <- sub("This email was sent to .*?unsubscribe</a>\\.", "", html)

  if (grepl("*|", html, fixed = TRUE)) {
    stop("Mailchimp merge tags left in the page ", path, call. = FALSE)
  }
  html
}

if (is.null(box::name())) {
  df_signals <- cs$read_az_file("output/signals.parquet")
  issuances <- unique(df_signals$date[df_signals$indicator_id == seas5_anomaly])

  # direction and return period of the signals are not stored with them, so
  # the alerts of the issuances are recomputed from the forecast history
  df_wrangled <- raw_seas5_anomaly$raw(full_history = TRUE) |>
    wrangle_seas5_anomaly$wrangle()

  build_pages(
    df_signals = df_signals,
    df_ind = cs$read_az_file("input/indicator_mapping.parquet"),
    df_alerts = df_wrangled |>
      dplyr$filter(date %in% issuances) |>
      alert_seas5_anomaly$alert(),
    sf_world = cs$read_az_file("input/un_geodata_complex.geojson"),
    monitored = unique(df_wrangled$iso3),
    dir = "_site"
  )
}
