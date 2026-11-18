#' GitHub Pages site of this repository, built by `src/pages/build_pages.R`
#'
#' @export
pages_url <- "https://ocha-dap.github.io/hdx-signals"

#' Path of the page of an issuance within the GitHub Pages site
#'
#' @param date Date of the issuance
#'
#' @returns Path relative to the root of the site, e.g.
#'     `"seas5_anomaly/2026-11.html"`
#'
#' @export
page_path <- function(date) {
  paste("seas5_anomaly", format(date, "%Y-%m.html"), sep = "/")
}

#' URL of the page showing the signals of all locations of a campaign
#'
#' The email of the campaign only covers the locations with a Humanitarian
#' Response Plan and links to this page, published once the signals are
#' approved. When the alerts span several issuances, the page is the one of the
#' latest.
#'
#' @param df_alerts Data frame of the alerts included in the campaign
#'
#' @returns URL of the page
#'
#' @export
campaign_page_url <- function(df_alerts) {
  paste(pages_url, page_path(max(df_alerts$date)), sep = "/")
}
