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
  src/indicators/seas5_anomaly/utils/page_seas5_anomaly,
  cs = src/utils/cloud_storage
)

seas5_anomaly <- "seas5_anomaly"

#' Build the GitHub Pages site of the seasonal rainfall forecast signals
#'
#' The emails of the `seas5_anomaly` indicator only cover the locations with a
#' Humanitarian Response Plan. This builds the pages they link to: one page per
#' issuance showing the signals of all locations, at
#' `page_seas5_anomaly$page_path()`, and an index listing the issuances. The
#' whole site is rebuilt from the approved signals on every run, so nothing is
#' stored between runs.
#'
#' @param df_signals Data frame of approved signals, as in
#'     `output/signals.parquet`
#' @param df_ind Indicator mapping, as in `input/indicator_mapping.parquet`
#' @param dir Directory to write the site to
#'
#' @returns Paths of the files written, invisibly
#'
#' @export
build_pages <- function(df_signals, df_ind, dir) {
  campaign_details <- df_ind |>
    dplyr$filter(indicator_id == seas5_anomaly) |>
    dplyr$transmute(title = indicator_subject, banner_url) |>
    as.list()

  pages <- df_signals |>
    dplyr$filter(indicator_id == seas5_anomaly) |>
    dplyr$arrange(location) |>
    dplyr$group_by(date) |>
    dplyr$group_split() |>
    # latest issuance first
    rev()

  dates <- as.Date(purrr$map_vec(pages, \(df) unique(df$date)))
  paths <- page_seas5_anomaly$page_path(dates)

  htmls <- c(
    index_html(campaign_details, dates, paths),
    purrr$map2_chr(pages, paths, \(df, path) page_html(campaign_details, df, path))
  )
  files <- file.path(dir, c("index.html", paths))

  purrr$walk(unique(dirname(files)), dir.create, recursive = TRUE, showWarnings = FALSE)
  purrr$walk2(htmls, files, \(html, file) writeLines(html, file, useBytes = TRUE))
  logger$log_info("Wrote ", length(files), " pages to ", dir)
  invisible(files)
}

#' HTML of the page of an issuance
#'
#' Same body as the campaign archive, so all locations are shown.
#'
#' @param campaign_details List with the `title` and `banner_url` of the indicator
#' @param df_signals Signals of the issuance
#' @param path Path of the page within the site
#'
#' @returns HTML string
page_html <- function(campaign_details, df_signals, path) {
  email_body$create_body(
    campaign_details = campaign_details,
    df_campaign_content = df_signals
  ) |>
    site_template(campaign_details, path)
}

#' HTML of the index, listing the issuances from the latest
#'
#' @param campaign_details List with the `title` and `banner_url` of the indicator
#' @param dates Dates of the issuances
#' @param paths Paths of their pages within the site
#'
#' @returns HTML string
index_html <- function(campaign_details, dates, paths) {
  items <- glue$glue("<li><p><a href='{paths}'>{format(dates, '%B %Y')}</a></p></li>")
  text_block$add_text(
    text = paste0("<ul>", paste(items, collapse = "\n"), "</ul>"),
    header = paste0(campaign_details$title, ", by forecast issuance"),
    header_level = 1
  ) |>
    site_template(campaign_details, "index.html")
}

#' Wrap a body in the HDX Signals template, for the web
#'
#' Uses the email template, with the Mailchimp merge tags replaced or removed
#' as nothing would fill them in outside of Mailchimp.
#'
#' @param body HTML body
#' @param campaign_details List with the `title` and `banner_url` of the indicator
#' @param path Path of the page within the site, for its own link
#'
#' @returns HTML string
site_template <- function(body, campaign_details, path) {
  html <- create_template$create_template(
    body = body,
    banner_url = campaign_details$banner_url,
    archive_url = paste(page_seas5_anomaly$pages_url, path, sep = "/")
  ) |>
    sub(pattern = "*|MC:SUBJECT|*", replacement = campaign_details$title, fixed = TRUE)

  html <- gsub("<!--\\*\\|IF:MC_PREVIEW_TEXT\\|\\*-->.*?<!--\\*\\|END:IF\\|\\*-->", "", html)
  html <- sub("This email was sent to .*?unsubscribe</a>\\.", "", html)

  if (grepl("*|", html, fixed = TRUE)) {
    stop("Mailchimp merge tags left in the page ", path, call. = FALSE)
  }
  html
}

if (is.null(box::name())) {
  build_pages(
    df_signals = cs$read_az_file("output/signals.parquet"),
    df_ind = cs$read_az_file("input/indicator_mapping.parquet"),
    dir = "_site"
  )
}
