box::use(
  dplyr,
  glue
)

#' Add campaign info to SEAS5 anomaly alerts
#'
#' @returns Data frame with campaign information
#'
#' @export
info <- function(df, df_wrangled, df_raw) {
  source_url <- "https://data.humdata.org/dataset/ecmwf-anomalous-precipitation"

  dplyr$tibble(
    hdx_url = source_url,
    source_url = source_url,
    other_urls = NA_character_,
    further_information = as.character(
      glue$glue(
        'Refer to the <a href="{source_url}">ECMWF SEAS5 seasonal forecasts</a> ',
        "for more detailed information."
      )
    ),
    .rows = nrow(df)
  )
}
