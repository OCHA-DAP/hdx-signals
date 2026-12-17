# one in-season admin 1 unit per row, all qualifying (rp and skill above cut-offs)
make_unit <- function(iso3, date, trimester, season_year, lead, dry_rp = 10,
                      wet_rp = 1, pearson_r = 0.5) {
  data.frame(
    iso3 = iso3,
    date = as.Date(date),
    trimester = trimester,
    season_year = season_year,
    lead = lead,
    dry_rp = dry_rp,
    wet_rp = wet_rp,
    pearson_r = pearson_r,
    in_season_flat = TRUE
  )
}

test_that("a country alerts once per issuance, on the shortest lead", {
  df <- rbind(
    make_unit("ETH", "2027-07-01", "JAS", 2026, 0),
    make_unit("ETH", "2027-07-01", "ASO", 2026, 1),
    make_unit("ETH", "2027-07-01", "SON", 2026, 2)
  )
  alerts <- alert(df)
  expect_equal(nrow(alerts), 1)
  expect_equal(alerts$trimester, "JAS")
})

test_that("countries and issuances are screened independently", {
  df <- rbind(
    make_unit("ETH", "2027-06-01", "JAS", 2026, 1),
    make_unit("ETH", "2027-07-01", "JAS", 2026, 0),
    make_unit("SOM", "2027-07-01", "JAS", 2026, 0)
  )
  alerts <- alert(df)
  expect_equal(nrow(alerts), 3)
  expect_equal(unique(alerts$direction), "dry")
})

test_that("low-skill units are left out of the denominator", {
  # one skilful qualifying unit and two in-season units with low skill:
  # 1 of 1 assessed units qualify, so the country alerts
  df <- rbind(
    make_unit("GAB", "2027-07-01", "SON", 2026, 2),
    make_unit("GAB", "2027-07-01", "SON", 2026, 2, pearson_r = 0.1),
    make_unit("GAB", "2027-07-01", "SON", 2026, 2, pearson_r = 0.1)
  )
  alerts <- alert(df)
  expect_equal(nrow(alerts), 1)
  expect_equal(alerts$n_units, 1)
  expect_equal(alerts$value, 1)
})

test_that("a trimester with no skilful in-season unit is not assessed", {
  df <- make_unit("GAB", "2027-07-01", "NDJ", 2026, 4, pearson_r = 0.1)
  expect_equal(nrow(alert(df)), 0)
})

test_that("dry and wet are one signal with one alert per country and month", {
  df <- rbind(
    make_unit("ETH", "2027-07-01", "JAS", 2026, 0, dry_rp = 1, wet_rp = 10),
    make_unit("ETH", "2027-07-01", "ASO", 2026, 1, dry_rp = 10, wet_rp = 1)
  )
  alerts <- alert(df)
  expect_equal(nrow(alerts), 1)
  expect_equal(alerts$indicator_id, "seas5_anomaly")
  expect_equal(alerts$trimester, "JAS")
  expect_equal(alerts$direction, "wet")
})

test_that("alerts of different months are not spaced out", {
  df <- rbind(
    make_unit("ETH", "2027-06-01", "JJA", 2026, 0),
    make_unit("ETH", "2027-07-01", "JAS", 2026, 0, dry_rp = 1, wet_rp = 10)
  )
  alerts <- alert(df)
  expect_equal(alerts$date, as.Date(c("2027-06-01", "2027-07-01")))
  expect_equal(alerts$direction, c("dry", "wet"))
})

test_that("issuances before November 2026 do not alert", {
  df <- rbind(
    make_unit("ETH", "2026-10-01", "OND", 2026, 0),
    make_unit("ETH", "2026-11-01", "NDJ", 2026, 0)
  )
  expect_equal(alert(df)$date, as.Date("2026-11-01"))
})

test_that("an alert firing dry and wet has both directions and the rarer return period", {
  df <- rbind(
    make_unit("GUY", "2026-12-01", "AMJ", 2027, 4, dry_rp = 9, wet_rp = 1),
    make_unit("GUY", "2026-12-01", "AMJ", 2027, 4, dry_rp = 1, wet_rp = 46)
  )
  alerts <- alert(df)
  expect_equal(alerts$direction, "both")
  expect_equal(alerts$rp_direction, "wet")
  expect_equal(alerts$rp, 23.5)
  expect_equal(alerts$value, 0.5)
})

test_that("an alert firing in one direction has it as the direction of its return period", {
  alerts <- alert(make_unit("ETH", "2026-12-01", "DJF", 2026, 0))
  expect_equal(alerts$direction, "dry")
  expect_equal(alerts$rp_direction, "dry")
  expect_equal(alerts$rp, 10)
})

test_that("the alert trimester can fire in both directions", {
  df <- rbind(
    # half of the units dry and half wet in the first firing trimester
    make_unit("GUY", "2026-12-01", "AMJ", 2027, 4),
    make_unit("GUY", "2026-12-01", "AMJ", 2027, 4, dry_rp = 1, wet_rp = 10),
    # a later trimester firing wet does not add a direction to the alert
    make_unit("ETH", "2026-12-01", "DJF", 2026, 0),
    make_unit("ETH", "2026-12-01", "JFM", 2027, 1, dry_rp = 1, wet_rp = 10)
  )
  signals <- alert_signals(df)
  expect_equal(signals$iso3, c("ETH", "GUY", "GUY"))
  expect_equal(signals$trimester, c("DJF", "AMJ", "AMJ"))
  expect_equal(signals$direction, c("dry", "dry", "wet"))
})

test_that("the title gives the share of each direction of the alert", {
  df <- rbind(
    make_unit("GUY", "2026-12-01", "AMJ", 2027, 4),
    make_unit("GUY", "2026-12-01", "AMJ", 2027, 4, dry_rp = 1, wet_rp = 10),
    make_unit("ETH", "2026-12-01", "DJF", 2026, 0)
  )
  alerts <- alert(df)
  expect_equal(alerts$direction, c("dry", "both"))
  expect_equal(
    alerts$title,
    c(
      paste(
        "100% of in-season admin units with acceptable skill forecast an",
        "unusually dry DJF 2026 season (1-in-5-year event or rarer) - only 1",
        "assessed"
      ),
      paste(
        "50% of in-season admin units with acceptable skill forecast an",
        "unusually dry and 50% an unusually wet AMJ 2027 season (1-in-5-year",
        "event or rarer) - only 2 assessed"
      )
    )
  )
})
