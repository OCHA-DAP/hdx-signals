box::use(src/indicators/seas5_anomaly/utils/palette_seas5_anomaly)

test_that("return period classes break at 5, 10 and 30 years", {
  expect_equal(palette_seas5_anomaly$rp_labels, c("5–10", "10–30", "30+"))
  expect_equal(palette_seas5_anomaly$below_threshold_label, "Under 5")
})

test_that("legend classes run from the lowest return period", {
  expect_equal(
    palette_seas5_anomaly$class_levels,
    c("Under 5", "5–10", "10–30", "30+", "Off season", "Low skill")
  )
})

test_that("a class includes its lower break and uses the rounded value", {
  expect_equal(
    as.character(palette_seas5_anomaly$rp_class(c(3.5, 4.4, 4.6, 9.4, 9.6, 29.4, 29.6, 46))),
    c("Under 5", "Under 5", "5–10", "5–10", "10–30", "10–30", "30+", "30+")
  )
})

test_that("each class has one colour per direction", {
  expect_equal(
    palette_seas5_anomaly$rp_fill(
      direction = c("dry", "dry", "dry", "dry", "wet", "wet", "wet", "wet"),
      rp = c(3, 7, 10, 30, 3, 7, 10, 30)
    ),
    c(
      "#D8E0E1", "#E5BC7F", "#D48F2A", "#7F5619",
      "#D8E0E1", "#74A1E8", "#1862D8", "#0E3B82"
    )
  )
  expect_equal(
    names(palette_seas5_anomaly$class_fills("wet")),
    c("Under 5", "5–10", "10–30", "30+")
  )
})

test_that("units are classed by season, return period and skill", {
  classes <- palette_seas5_anomaly$unit_class(
    rp = c(30, 12, 7, 2, 2, 46, 46, NA, 4.7),
    pearson_r = c(0.5, 0.5, 0.5, 0.5, 0.1, 0.1, 0.5, 0.5, 0.5),
    in_season_flat = c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE)
  )
  expect_equal(
    as.character(classes),
    c(
      "30+", "10–30", "5–10", "Under 5",
      "Low skill", "Low skill", "Off season", "Low skill", "Under 5"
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

test_that("units take the colour of their class in their direction", {
  expect_equal(
    palette_seas5_anomaly$unit_fill(
      direction = c("dry", "wet", "dry", "wet", "dry"),
      class = c("10–30", "10–30", "Under 5", "Low skill", "Off season")
    ),
    c("#D48F2A", "#1862D8", "#D8E0E1", "#FFFFFF", "#FFFFFF")
  )
})
