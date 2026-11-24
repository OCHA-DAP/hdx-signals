box::use(
  sf
)

box::use(
  src/indicators/seas5_anomaly/utils/global_map_seas5_anomaly
)

# one square country per ISO3 code, side by side along the equator
make_world <- function(iso3) {
  squares <- lapply(
    seq_along(iso3),
    \(i) sf$st_polygon(list(cbind(
      c(0, 5, 5, 0, 0) + 10 * i,
      c(0, 0, 5, 5, 0)
    )))
  )
  sf$st_sf(ISO3CD = iso3, geometry = sf$st_sfc(squares, crs = 4326))
}

make_alerts <- function(iso3, date, direction, lead, rp = 7) {
  data.frame(
    iso3 = iso3, date = as.Date(date), direction = direction, lead = lead, rp = rp
  )
}

test_that("the forecast window runs from the first to the last trimester month", {
  df_alerts <- make_alerts(c("ETH", "SOM"), "2026-11-01", c("dry", "wet"), c(0, 3))
  expect_equal(
    global_map_seas5_anomaly$forecast_window(df_alerts),
    "Nov 2026 to Apr 2027"
  )
})

test_that("the global map is equal area and colours the alerting countries", {
  df_alerts <- make_alerts(
    iso3 = c("ETH", "ETH", "SOM"),
    date = c("2026-10-01", "2026-11-01", "2026-11-01"),
    direction = c("wet", "dry", "wet"),
    lead = c(1, 0, 2),
    rp = c(30, 3, 25)
  )
  p <- global_map_seas5_anomaly$seas5_anomaly_global_map(
    df_alerts = df_alerts,
    sf_world = make_world(c("ETH", "SOM", "KEN", "USA", "ATA")),
    data_source = "Source",
    monitored = c("ETH", "SOM", "KEN")
  )

  expect_s3_class(p, "ggplot")
  expect_equal(p$coordinates$crs, "+proj=eqearth")

  # all countries but Antarctica in the white base layer
  expect_setequal(p$layers[[1]]$data$ISO3CD, c("ETH", "SOM", "KEN", "USA"))
  expect_equal(p$layers[[1]]$aes_params$fill, "white")

  # monitored countries in light grey on top of it
  expect_setequal(p$layers[[2]]$data$ISO3CD, c("ETH", "SOM", "KEN"))

  # alerting countries on top, with the signed return period of their latest
  # alert: an average return period below the threshold is drawn at it
  df_alerting <- sf$st_drop_geometry(p$layers[[3]]$data)
  expect_equal(df_alerting$ISO3CD, c("ETH", "SOM"))
  expect_equal(df_alerting$signed_rp, c(-5, 25))
})
