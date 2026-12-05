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

test_that("uniform_headline rewrites the start and keeps the admin units", {
  expect_equal(
    impl$uniform_headline(
      c(
        "Drier Nov–Jan forecast, strongest in Tongatapu",
        "Drier November to January rains, strongest in Cortes",
        "Dry season ahead",
        "Drier November to January forecast, strongest in the region"
      ),
      "dry", as.Date("2026-11-01"), 0
    ),
    c(
      "Drier November to January forecast, strongest in Tongatapu",
      "Drier November to January forecast, strongest in Cortes",
      "Drier November to January forecast, in most admin units in season",
      "Drier November to January forecast, in most admin units in season"
    )
  )
})

test_that("headline_info puts the season of the signal before the summary", {
  expect_equal(
    impl$headline_info("wet", as.Date("2026-10-01"), 1, "Long summary."),
    paste0(
      "Season of the signal: wetter than usual November to January rains. ",
      "Headline starts with 'Wetter'.\nSummary: Long summary."
    )
  )
})
