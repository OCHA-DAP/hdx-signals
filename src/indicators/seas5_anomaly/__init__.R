#' @export
box::use(
  src/indicators/seas5_anomaly/utils/wrangle_seas5_anomaly[...],
  src/indicators/seas5_anomaly/utils/info_seas5_anomaly[...],
  src/indicators/seas5_anomaly/utils/plot_seas5_anomaly[...],
  src/indicators/seas5_anomaly/utils/map_seas5_anomaly[...],
  src/indicators/seas5_anomaly/utils/raw_seas5_anomaly[...],
  src/indicators/seas5_anomaly/utils/summary_seas5_anomaly[...],
  src/indicators/seas5_anomaly/utils/global_map_seas5_anomaly[...],
  src/indicators/seas5_anomaly/utils/page_seas5_anomaly[...],
)

box::use(
  src/indicators/seas5_anomaly/utils/alert_seas5_anomaly,
  src/utils/hs_first_run
)

#' @export
indicator_id <- "seas5_anomaly"

#' Alerts of the indicator
#'
#' On the first run (`HS_FIRST_RUN`) only the first issuance alerts, so the
#' archive holds that issuance alone and later issuances in the history file
#' are left to the monthly run, which sends them out.
#'
#' @param df_wrangled Wrangled data frame
#'
#' @returns Alerts dataset
#'
#' @export
alert <- function(df_wrangled) {
  if (hs_first_run$hs_first_run()) {
    df_wrangled <- df_wrangled[df_wrangled$date == alert_seas5_anomaly$seas5_first_issuance, ]
  }
  alert_seas5_anomaly$alert(df_wrangled)
}

if (is.null(box::name())) {
  box::use(
    module = src/indicators/seas5_anomaly,
    src/signals
  )

  signals$generate_signals(
    ind_module = module,
    dry_run_filter = c("ETH", "SOM")
  )
}
