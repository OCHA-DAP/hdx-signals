box::use(
  here
)

test_that("Runs and returns single string", {
  # create data frames to pass to email body
  df_details <- data.frame(
    title = "TITLE"
  )

  df_content <- data.frame(
    iso3 = "A",
    location = "B",
    plot_title = "C",
    plot_url = "D",
    map_title = "E",
    map_url = "F",
    plot2_title = "G",
    plot2_url = "H",
    other_images_urls = "I",
    other_images_titles = "J",
    summary_short = "K",
    summary_long = "L",
    further_info = "M"
  )

  # ensure working directory correctly set to load HTML
  local_dir(here$here())

  email_body <- create_body(
    campaign_details = df_details,
    df_campaign_content = df_content
  )

  expect_type(email_body, "character")
  expect_length(email_body, 1)
})

test_that("Campaign image sits between the title and the list of locations", {
  df_content <- data.frame(
    iso3 = "AAA",
    location = "Location",
    summary_short = "Short",
    summary_long = "Long"
  )
  local_dir(here$here())

  email_body <- create_body(
    campaign_details = data.frame(title = "TITLE"),
    df_campaign_content = df_content,
    campaign_image = list(url = "https://example.org/global.png", alt = "World map"),
    all_locations_url = "https://example.org/all.html"
  )

  position <- function(text) max(gregexpr(text, email_body, fixed = TRUE)[[1]])
  expect_gt(position("https://example.org/global.png"), position("TITLE"))
  expect_gt(position("#AAA"), position("https://example.org/global.png"))
  expect_gt(position("https://example.org/all.html"), position("#AAA"))
  # both come before the closing text of the email
  expect_gt(position("Signals represent"), position("https://example.org/all.html"))
  expect_match(email_body, 'alt="World map"', fixed = TRUE)

  plain_body <- create_body(
    campaign_details = data.frame(title = "TITLE"),
    df_campaign_content = df_content
  )
  expect_no_match(plain_body, "View the signals for all locations", fixed = TRUE)
})
