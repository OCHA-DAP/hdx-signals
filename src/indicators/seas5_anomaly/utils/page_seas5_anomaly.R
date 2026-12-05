#' GitHub Pages site of this repository, built by `src/pages/build_pages.R`
#'
#' @export
pages_url <- "https://ocha-dap.github.io/hdx-signals"

#' Identifier of an issuance on the site, e.g. `"2026-11"`
#'
#' @param date Date of the issuance
#'
#' @returns Character vector
#'
#' @export
issuance_id <- function(date) {
  format(date, "%Y-%m")
}

#' Path of the page of a location and issuance within the GitHub Pages site
#'
#' @param date Date of the issuance
#' @param iso3 ISO3 code of the location
#'
#' @returns Path relative to the root of the site, e.g.
#'     `"seas5_anomaly/2026-11/AFG.html"`
#'
#' @export
location_path <- function(date, iso3) {
  paste0("seas5_anomaly/", issuance_id(date), "/", iso3, ".html")
}

#' URL of the page showing the signals of all locations of a campaign
#'
#' The email of the campaign only covers the locations with a Humanitarian
#' Response Plan and links to the site, published once the signals are
#' approved: its front page opens on the issuance given in the URL, with a map
#' of all locations with a signal and links to the page of each of them. When
#' the alerts span several issuances, the issuance is the latest.
#'
#' @param df_alerts Data frame of the alerts included in the campaign
#'
#' @returns URL of the page
#'
#' @export
campaign_page_url <- function(df_alerts) {
  paste0(pages_url, "/?issuance=", issuance_id(max(df_alerts$date)))
}
