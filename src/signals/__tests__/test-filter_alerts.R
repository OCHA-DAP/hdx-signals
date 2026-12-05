# alerts of a monthly indicator dated relative to today, so they fall inside
# the 90 days window
make_alerts <- function(iso3, days_ago) {
  data.frame(
    iso3 = iso3,
    location = iso3,
    date = Sys.Date() - days_ago
  )
}

local_monitoring <- function(env = parent.frame()) {
  local_envvar(HS_FIRST_RUN = "FALSE", HS_DRY_RUN = "FALSE", .local_envir = env)
}

# not exported, and `stub()` cannot reach it through `filter_alerts()` because
# the module environment is locked
filter_alerts_monthly <- environment(filter_alerts)$filter_alerts_monthly

test_that("monthly indicators are not spaced out by 180 days", {
  local_monitoring()
  df_alerts <- make_alerts(c("ETH", "ETH"), c(40, 10))
  df_sent <- data.frame(
    indicator_id = "seas5_anomaly",
    iso3 = "ETH",
    date = Sys.Date() - 70
  )
  stub(filter_alerts_monthly, "cs$read_az_file", df_sent)

  expect_equal(filter_alerts_monthly(df_alerts, "seas5_anomaly"), df_alerts)
})

test_that("monthly indicators drop alerts already sent or older than 90 days", {
  local_monitoring()
  df_alerts <- make_alerts(c("ETH", "SOM", "KEN"), c(10, 10, 120))
  df_sent <- data.frame(
    indicator_id = c("seas5_anomaly", "acled_conflict"),
    iso3 = c("ETH", "SOM"),
    date = Sys.Date() - 10
  )
  stub(filter_alerts_monthly, "cs$read_az_file", df_sent)

  expect_equal(filter_alerts_monthly(df_alerts, "seas5_anomaly")$iso3, "SOM")
})

test_that("monthly indicators keep every alert on the first run", {
  local_envvar(HS_FIRST_RUN = "TRUE", HS_DRY_RUN = "FALSE")
  df_alerts <- make_alerts(c("ETH", "ETH"), c(400, 370))

  expect_equal(filter_alerts(df_alerts, "seas5_anomaly"), df_alerts)
})

test_that("other indicators keep the 180 days spacing on the first run", {
  local_envvar(HS_FIRST_RUN = "TRUE", HS_DRY_RUN = "FALSE")
  df_alerts <- make_alerts(c("ETH", "ETH"), c(400, 370))
  df_alerts$alert_level_numeric <- 1L

  expect_equal(nrow(filter_alerts(df_alerts, "acled_conflict")), 1)
})
