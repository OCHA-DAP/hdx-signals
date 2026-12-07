box::use(
  src/indicators/seas5_anomaly/utils/summary_seas5_anomaly
)

impl <- environment(summary_seas5_anomaly$summary)

test_that("season_months spells the trimester out, also across the year end", {
  expect_equal(
    impl$season_months(as.Date(c("2026-11-01", "2026-11-01")), c(0, 2)),
    c("November to January", "January to March")
  )
})

test_that("trimester_months gives both years when the trimester spans two", {
  expect_equal(
    impl$trimester_months(as.Date("2026-11-01"), 0:2),
    c("Nov 2026–Jan 2027", "Dec 2026–Feb 2027", "Jan–Mar 2027")
  )
})

test_that("summary_rp does not give return periods above 30 years", {
  expect_equal(impl$summary_rp(c(11.4, 30, 30.5, 46)), c("11.4", "30", "more than 30", "more than 30"))
})

test_that("headline names the season and at most two admin units with a name", {
  expect_equal(
    impl$headline(
      c("dry", "wet", "dry"),
      as.Date(c("2026-11-01", "2026-10-01", "2026-11-01")),
      c(0, 1, 0),
      list(c("Cortes", "Atlantida", "Yoro"), c(NA, "Awdal"), c(NA_character_, NA))
    ),
    c(
      "Drier November to January forecast, strongest in Cortes and Atlantida",
      "Wetter November to January forecast, strongest in Awdal",
      "Drier November to January forecast, in most admin units in season"
    )
  )
})

test_that("strongest_units keeps the qualifying units of the alert, rarest first", {
  df_wrangled <- data.frame(
    iso3 = "HND",
    date = as.Date("2026-11-01"),
    trimester = c("NDJ", "NDJ", "NDJ", "DJF"),
    name = c("Cortes", "Yoro", "Atlantida", "Cortes"),
    dry_rp = c(8, 2, 12, 40),
    wet_rp = 1,
    pearson_r = 0.5,
    in_season_flat = TRUE
  )
  alert <- data.frame(iso3 = "HND", date = as.Date("2026-11-01"), trimester = "NDJ", direction = "dry")
  expect_equal(
    impl$strongest_units(alert, df_wrangled),
    data.frame(name = c("Atlantida", "Cortes"), rp = c(12, 8))
  )
})
