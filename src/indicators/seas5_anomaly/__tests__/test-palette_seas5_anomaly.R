box::use(src/indicators/seas5_anomaly/utils/palette_seas5_anomaly)

test_that("return period labels use the comparison symbols", {
  expect_equal(
    palette_seas5_anomaly$rp_labels,
    c("5 ≤ RP < 10", "10 ≤ RP < 20", "RP ≥ 20")
  )
  expect_equal(palette_seas5_anomaly$below_threshold_label, "RP < 5")
})

test_that("legend classes run from the lowest return period", {
  expect_equal(
    palette_seas5_anomaly$class_levels,
    c(
      "RP < 5", "5 ≤ RP < 10", "10 ≤ RP < 20", "RP ≥ 20",
      "Low skill", "Off season"
    )
  )
})

test_that("units are classed by season, return period and skill", {
  classes <- palette_seas5_anomaly$unit_class(
    rp = c(30, 12, 7, 2, 2, 46, 46, NA),
    pearson_r = c(0.5, 0.5, 0.5, 0.5, 0.1, 0.1, 0.5, 0.5),
    in_season_flat = c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE)
  )
  expect_equal(
    as.character(classes),
    c(
      "RP ≥ 20", "10 ≤ RP < 20", "5 ≤ RP < 10", "RP < 5",
      "RP < 5", "Low skill", "Off season", "Low skill"
    )
  )
  expect_equal(levels(classes), palette_seas5_anomaly$class_levels)
})

test_that("a missing season flag counts as off season", {
  expect_equal(
    as.character(palette_seas5_anomaly$unit_class(10, 0.5, NA)),
    "Off season"
  )
})
