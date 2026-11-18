make_signals <- function(indicator_id, iso3, date) {
  data.frame(
    indicator_id = indicator_id,
    iso3 = iso3,
    location = paste("Location", iso3),
    date = as.Date(date),
    plot_title = "Plot",
    plot_url = "https://example.org/plot.png",
    map_title = "Map",
    map_url = "https://example.org/map.png",
    plot2_title = NA_character_,
    plot2_url = NA_character_,
    table_title = NA_character_,
    table_url = NA_character_,
    other_images_urls = NA_character_,
    other_images_captions = NA_character_,
    summary_long = "Long summary",
    summary_short = "Short summary",
    summary_source = "Source",
    further_information = "Further information"
  )
}

df_ind <- data.frame(
  indicator_id = c("seas5_anomaly", "acled_conflict"),
  indicator_subject = c("Unusual seasonal rainfall forecast", "Conflict"),
  banner_url = "https://example.org/banner.png"
)

test_that("one page per issuance with all locations, plus an index", {
  local_envvar(HS_EMAIL = "test@example.org", HS_SURVEY_LINK = "https://example.org")
  dir <- local_tempdir()
  df_signals <- rbind(
    make_signals("seas5_anomaly", c("ETH", "FRA"), "2026-11-01"),
    make_signals("seas5_anomaly", "SOM", "2026-10-01"),
    make_signals("acled_conflict", "KEN", "2026-11-01")
  )

  files <- build_pages(df_signals, df_ind, dir)

  expect_equal(
    files,
    file.path(dir, c("index.html", "seas5_anomaly/2026-11.html", "seas5_anomaly/2026-10.html"))
  )
  expect_true(all(file.exists(files)))

  htmls <- vapply(files, \(f) paste(readLines(f, warn = FALSE), collapse = "\n"), character(1))

  # nothing left for Mailchimp to fill in
  expect_false(any(grepl("*|", htmls, fixed = TRUE)))

  # index links to the issuances, latest first
  expect_match(htmls[1], "seas5_anomaly/2026-11.html.*seas5_anomaly/2026-10.html")

  # all locations of the issuance, and only those of the indicator
  expect_match(htmls[2], "Location ETH", fixed = TRUE)
  expect_match(htmls[2], "Location FRA", fixed = TRUE)
  expect_no_match(htmls[2], "Location KEN", fixed = TRUE)
  expect_no_match(htmls[2], "Location SOM", fixed = TRUE)
})
