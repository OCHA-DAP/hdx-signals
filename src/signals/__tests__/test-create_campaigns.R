# stands in for `create_campaign()`: the campaign ID lists the locations it covers
mock_create_campaign <- function(
    indicator_id,
    campaign_details,
    df_campaign_content,
    archive,
    archive_url,
    names_paste,
    ...) {
  df <- tibble(
    template_id = "template",
    campaign_id = paste(df_campaign_content$iso3, collapse = "+"),
    campaign_url = "url",
    .rows = nrow(df_campaign_content)
  )
  names(df) <- paste0(names(df), names_paste)
  df
}

df_content <- data.frame(
  iso3 = c("ETH", "FRA"),
  location = c("Ethiopia", "France"),
  date = as.Date("2026-11-01"),
  hrp_location = c(TRUE, FALSE)
)

stub_campaigns <- function() {
  local_envvar(HS_FIRST_RUN = "FALSE", .local_envir = parent.frame())
  stub(create_campaigns, "get_campaign_details", list())
  stub(create_campaigns, "create_campaign", mock_create_campaign)
  stub(create_campaigns, "get_signals_version$get_signals_version", "0.0.0.0")
  create_campaigns
}

test_that("the email covers all locations by default", {
  create_campaigns <- stub_campaigns()
  df_campaigns <- create_campaigns(df_content, "seas5_anomaly")

  expect_equal(df_campaigns$campaign_id_archive, c("ETH+FRA", "ETH+FRA"))
  expect_equal(df_campaigns$campaign_id_email, c("ETH+FRA", "ETH+FRA"))
})

test_that("with a page for all locations the email only covers HRP locations", {
  create_campaigns <- stub_campaigns()
  df_campaigns <- create_campaigns(
    df_content, "seas5_anomaly",
    all_locations_url = "https://example.org"
  )

  expect_equal(df_campaigns$campaign_id_archive, c("ETH+FRA", "ETH+FRA"))
  expect_equal(df_campaigns$campaign_id_email, c("ETH", "ETH"))
  expect_equal(df_campaigns$campaign_url_archive, c("url#ETH", "url#FRA"))
})

test_that("no email is created when no location has a response plan", {
  create_campaigns <- stub_campaigns()
  df_campaigns <- create_campaigns(
    df_content[2, ], "seas5_anomaly",
    all_locations_url = "https://example.org"
  )

  expect_equal(df_campaigns$campaign_id_archive, "FRA")
  expect_true(is.na(df_campaigns$campaign_id_email))
})
