box::use(src/pages/build_pages[...])

box::use(
  jsonlite,
  sf,
  withr[...]
)

make_signals <- function(indicator_id, iso3, date) {
  data.frame(
    indicator_id = indicator_id,
    iso3 = iso3,
    location = paste("Location", iso3),
    date = as.Date(date),
    plot_title = "Unusually wet Nov-Jan 2026 season forecast",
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
    summary_short = paste("Headline", iso3),
    summary_source = "Source",
    further_information = "Further information"
  )
}

# one square country per ISO3 code, side by side along the equator
make_world <- function(iso3) {
  squares <- lapply(
    seq_along(iso3),
    \(i) sf$st_polygon(list(cbind(c(0, 5, 5, 0, 0) + 10 * i, c(0, 0, 5, 5, 0))))
  )
  sf$st_sf(
    ISO3CD = iso3,
    ROMNAM = paste("Country", iso3),
    geometry = sf$st_sfc(squares, crs = 4326)
  )
}

df_ind <- data.frame(
  indicator_id = c("seas5_anomaly", "acled_conflict"),
  indicator_subject = c("Unusual seasonal rainfall forecast", "Conflict"),
  banner_url = "https://example.org/banner.png"
)

df_signals <- rbind(
  make_signals("seas5_anomaly", c("FRA", "ETH"), "2026-11-01"),
  make_signals("seas5_anomaly", "SOM", "2026-10-01"),
  make_signals("acled_conflict", "KEN", "2026-11-01")
)

# no alert for SOM: its direction then comes from the plot title
df_alerts <- data.frame(
  iso3 = c("ETH", "FRA"),
  date = as.Date("2026-11-01"),
  rp_direction = c("dry", "wet"),
  rp = c(46, 2)
)

build_site <- function(dir) {
  local_envvar(HS_EMAIL = "test@example.org", HS_SURVEY_LINK = "https://example.org")
  build_pages(
    df_signals = df_signals,
    df_ind = df_ind,
    df_alerts = df_alerts,
    sf_world = make_world(c("ETH", "FRA", "SOM", "KEN", "USA", "ATA")),
    monitored = c("ETH", "FRA", "SOM", "KEN"),
    dir = dir
  )
}

read_page <- function(file) paste(readLines(file, warn = FALSE), collapse = "\n")

test_that("a front page plus one page per location and issuance", {
  dir <- local_tempdir()
  files <- build_site(dir)

  expect_equal(
    files,
    file.path(
      dir,
      c(
        "index.html", "seas5_anomaly/2026-11/ETH.html",
        "seas5_anomaly/2026-11/FRA.html", "seas5_anomaly/2026-10/SOM.html"
      )
    )
  )
  expect_true(all(file.exists(files)))

  # nothing left for Mailchimp to fill in, and no link to an email
  htmls <- vapply(files, read_page, character(1))
  expect_false(any(grepl("*|", htmls, fixed = TRUE)))
  expect_false(any(grepl("View this email", htmls, fixed = TRUE)))
  # the banner under the removed row is still there
  expect_true(all(grepl("https://example.org/banner.png", htmls, fixed = TRUE)))
})

test_that("a location page shows that location only and links back twice", {
  dir <- local_tempdir()
  html <- read_page(build_site(dir)[2])

  expect_match(html, "Location ETH", fixed = TRUE)
  expect_match(html, "Long summary", fixed = TRUE)
  expect_no_match(html, "Location FRA", fixed = TRUE)
  back_link <- "<a href='../../?issuance=2026-11'>Back to all countries</a>"
  positions <- gregexpr(back_link, html, fixed = TRUE)[[1]]
  expect_length(positions, 2)
  # one above the signal and one at the bottom, after the closing text
  closing_text <- regexpr("Signals represent", html, fixed = TRUE)
  expect_lt(positions[1], regexpr("Long summary", html, fixed = TRUE))
  expect_gt(positions[2], closing_text)
})

test_that("the front page embeds the issuances, map and menus", {
  dir <- local_tempdir()
  html <- read_page(build_site(dir)[1])

  expect_match(html, 'id="explorer-issuance"', fixed = TRUE)
  expect_match(html, 'id="explorer-location"', fixed = TRUE)

  # every country but Antarctica is on the map
  drawn <- regmatches(html, gregexpr('data-iso3="[A-Z]{3}"', html))[[1]]
  expect_setequal(drawn, sprintf('data-iso3="%s"', c("ETH", "FRA", "SOM", "KEN", "USA")))

  json <- regmatches(
    html,
    regexpr('(?s)(?<=id="explorer-data">).*?(?=</script>)', html, perl = TRUE)
  )
  data <- jsonlite$fromJSON(json, simplifyVector = FALSE)

  # latest issuance first, locations in alphabetical order, other indicators
  # left out
  expect_equal(vapply(data$issuances, \(x) x$id, character(1)), c("2026-11", "2026-10"))
  expect_equal(data$issuances[[1]]$label, "November 2026")
  november <- data$issuances[[1]]$locations
  expect_equal(vapply(november, \(x) x$iso3, character(1)), c("ETH", "FRA"))
  expect_equal(november[[1]]$url, "seas5_anomaly/2026-11/ETH.html")
  expect_equal(november[[1]]$headline, "Headline ETH")

  # dry in the rarest class is the darkest orange, a wet alert below the
  # threshold is neutral and one without a recomputed alert, drawn at the
  # threshold, takes the lightest blue
  expect_equal(toupper(november[[1]]$fill), "#7F5619")
  expect_equal(toupper(november[[2]]$fill), "#D8E0E1")
  expect_equal(toupper(data$issuances[[2]]$locations[[1]]$fill), "#74A1E8")

  # the legend has the seven classes and the chip of the other countries
  expect_length(gregexpr('class="explorer-chip"', html, fixed = TRUE)[[1]], 7)
  expect_match(html, "Not monitored", fixed = TRUE)
  expect_match(html, "Under 5 or<br>no signal", fixed = TRUE)
  expect_equal(toupper(data$fills$noSignal), "#D8E0E1")
  expect_equal(toupper(data$fills$notMonitored), "#FFFFFF")

  expect_equal(unlist(data$monitored), c("ETH", "FRA", "KEN", "SOM"))
})
