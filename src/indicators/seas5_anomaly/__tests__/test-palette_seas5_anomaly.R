box::use(src/indicators/seas5_anomaly/utils/palette_seas5_anomaly)

test_that("return period labels are written in words", {
  expect_equal(
    palette_seas5_anomaly$rp_labels,
    c("Between 5 and 10", "Between 10 and 20", "Above 20")
  )
  expect_equal(palette_seas5_anomaly$below_threshold_label, "Below 5")
})

test_that("legend classes run from the lowest return period", {
  expect_equal(
    palette_seas5_anomaly$class_levels,
    c(
      "Below 5", "Between 5 and 10", "Between 10 and 20", "Above 20",
      "Off season", "Low skill"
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
      "Above 20", "Between 10 and 20", "Between 5 and 10", "Below 5",
      "Below 5", "Low skill", "Off season", "Low skill"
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

test_that("signed return periods are negative for dry anomalies", {
  expect_equal(
    palette_seas5_anomaly$signed_rp(c("dry", "wet"), c(12, 7)),
    c(-12, 7)
  )
})

test_that("the fill scale is neutral below the threshold in both directions", {
  fill_scale <- palette_seas5_anomaly$rp_fill_scale()
  fills <- fill_scale$map(c(-46, -30, -5, -4.9, 0, 4.9, 5, 30, 46))
  directions <- palette_seas5_anomaly$direction_palettes

  expect_equal(toupper(fills[4:6]), rep(palette_seas5_anomaly$neutral_fill, 3))
  # the scale saturates at 30 years and starts at the light colour
  expect_equal(toupper(fills[c(1, 2, 3)]), directions$dry[c(3, 3, 1)])
  expect_equal(toupper(fills[c(7, 8, 9)]), directions$wet[c(1, 3, 3)])
  expect_equal(fill_scale$name, "Return period (years)")
})
