box::use(
  jsonlite,
  httr2,
  logger,
  stringr,
  dplyr
)

box::use(
  src/email/mailchimp/campaigns,
  src/indicators/seas5_anomaly/utils/page_seas5_anomaly,
  src/utils/get_env,
  src/utils/formatters,
  src/utils/hs_dry_run,
  cs = src/utils/cloud_storage
)

#' Builds and posts a message to Slack, using incoming webhooks
#' See API docs: https://api.slack.com/messaging/webhooks
#'
#' Posts to different Slack channels if `HS_DRY_RUN` is `TRUE` or `FALSE`.
#'
#' @param header_text Text for the message header
#' @param status_text Text for the GitHub actions status report
#' @param signals_text Text for the signals status report
#'
#' @returns Nothing. Message is posted to slack and will log an error if not successful
slack_post_message <- function(header_text, status_text, signals_text) {
  dry_run <- hs_dry_run$hs_dry_run()
  slack_url <- ifelse(dry_run, get_env$get_env("HS_SLACK_URL_TEST"), get_env$get_env("HS_SLACK_URL"))

  # See https://app.slack.com/block-kit-builder for prototyping layouts in JSON
  msg <- list(
    blocks = list(
      list(
        type = "section",
        text = list(
          type = "mrkdwn",
          text = header_text
        )
      ),
      list(
        type = "section",
        text = list(
          type = "mrkdwn",
          text = signals_text
        )
      ),
      list(type = "divider"),
      list(
        type = "context",
        elements = list(
          list(
            type = "mrkdwn",
            text = status_text
          )
        )
      ),
      list(type = "divider")
    )
  )

  # Create and perform the POST request using httr2
  response <- httr2$request(slack_url) |>
    httr2$req_body_json(msg) |>
    httr2$req_perform()

  if (response$status_code != 200) {
    stop("Error posting Slack message")
  }
}



#' Builds the header text, depending on how many signals are reported
#'
#' @param n_signals Number of signals reported
#'
#' @returns String header text
slack_build_header <- function(n_signals) {
  if (n_signals == 0) {
    paste0(formatters$format_date(Sys.Date()), ": No signals identified")
  } else {
    paste0(
      ":rotating_light: <!channel> ",
      formatters$format_date(Sys.Date()),
      ": ",
      n_signals,
      " signal(s) identified"
    )
  }
}

# Indicators whose email only covers locations with a Humanitarian Response
# Plan, with the function giving the URL of their page with all locations
campaign_page_urls <- list(
  seas5_anomaly = page_seas5_anomaly$campaign_page_url
)

#' Builds the signal alert text
#'
#' For indicators in `campaign_page_urls`, the text also gives the number of
#' locations covered by the email and links to the draft email, when there is
#' one, and to the page with all locations.
#'
#' @param indicator_id Indicator ID
#' @param df DataFrame with all the signals for the given indicator
#'
#' @returns String signal alert text
slack_build_alert <- function(indicator_id, df) {
  page_url <- campaign_page_urls[[indicator_id]]
  email_url <- df$campaign_url_email[1]
  paste0(
    "*",
    indicator_id,
    "* - ",
    nrow(df),
    " location(s) impacted",
    if (!is.null(page_url)) paste0(", ", sum(df$hrp_location), " in the email (HRP only)"),
    " - ",
    email_recipients(df$campaign_id_email[1]),
    " recipients <",
    df$campaign_url_archive[1],
    " | See draft campaign>",
    if (!is.null(page_url) && !is.na(email_url)) paste0(" <", email_url, " | See draft email (HRP only)>"),
    if (!is.null(page_url)) paste0(" <", page_url(df), " | Page with all locations, live once approved>"),
    "\n"
  )
}

#' Number of recipients of an email campaign
#'
#' @param campaign_id ID of the email campaign, `NA` when the signals have no
#'     email, as when none of the locations is covered by it
#'
#' @returns Number of recipients, 0 without a campaign
email_recipients <- function(campaign_id) {
  if (is.na(campaign_id)) {
    0
  } else {
    campaigns$mc_campaign_info(campaign_id)$recipients$recipient_count
  }
}

#' Returns a DataFrame of all workflow runs on GitHub actions
#' for monitoring a given indicator
#'
#' @param indicator_id ID of the indicator
#'
#' @returns DataFrame with metadata for all runs
query_github <- function(indicator_id) {
  workflow_id <- paste0("monitor_", indicator_id, ".yaml")
  httr2$request(
    "https://api.github.com/repos/ocha-dap/hdx-signals/actions/workflows"
  ) |>
    httr2$req_url_path_append(
      workflow_id,
      "runs"
    ) |>
    httr2$req_auth_bearer_token(
      token = get_env$get_env("GH_TOKEN")
    ) |>
    httr2$req_perform() |>
    httr2$resp_body_string() |>
    jsonlite$fromJSON(flatten = TRUE) |>
    as.data.frame()
}

#' Takes the response from a GitHub Actions run of a single indicator
#' and outputs a status message to be posted to Slack
#'
#' @param indicator_id ID of the indicator
#'
#' @returns String status message to be posted to Slack
slack_build_workflow_status <- function(indicator_id) {
  df_runs <- tryCatch({
    query_github(indicator_id)
  },
  error = function(e) {
    logger$log_error(e$message)
    e$message
  })

  if (is.character(df_runs)) {
    return(paste0(
      ":red_circle: ",
      indicator_id,
      ": Failed request for workflow status -",
      df_runs,
      "\n"
    ))
  }
  # Get today's scheduled runs from the main branch
  df_runs$date <- as.Date(df_runs$workflow_runs.created_at)
  df_sel <- dplyr$filter(
    df_runs,
    workflow_runs.event == "schedule",
    workflow_runs.head_branch == "main",
    date == Sys.Date()
  )

  if (nrow(df_sel) == 1) {
    status <- df_sel$workflow_runs.conclusion
    if (status == "failure") {
      base_logs_url <- "https://github.com/ocha-dap/hdx-signals/actions/runs/"
      run_id <- df_sel$workflow_runs.id
      run_link <- paste0(base_logs_url, run_id)
      paste0(":red_circle: ", indicator_id, ": Failed update - <", run_link, "|Check logs> \n")
    } else if (status == "success") {
      paste0(":large_green_circle: ", indicator_id, ": Successful update \n")
    }
    # If no scheduled runs happened off of main today
  } else if (nrow(df_sel) == 0) {
    paste0(":heavy_minus_sign: ", indicator_id, ": No scheduled update \n")
  } else {
    paste0(":red_circle: ", indicator_id, ": More than one scheduled run today \n")
  }
}

# Get the indicator ids of all workflows
indicators <- ".github/workflows" |>
  list.files(
    pattern = "^monitor_"
  ) |>
  stringr$str_remove_all(
    "^monitor_|\\.yaml$"
  )

full_status <- ""
n_signals <- 0
# Needs to have at least 1 character for the Slack API
signals <- " "
dry_run <- hs_dry_run$hs_dry_run()

for (ind in indicators) {
  logger$log_info(paste0("Checking GitHub Actions status for ", ind, "..."))
  workflow_status <- slack_build_workflow_status(ind)
  full_status <- paste0(full_status, workflow_status)
  logger$log_info("Successfully checked")

  logger$log_info(paste0("Checking for signals: ", ind, "..."))
  fn_signals <- cs$signals_path(ind, dry_run)
  df <- cs$read_az_file(fn_signals)
  if (nrow(df) > 0) {
    logger$log_info(paste0("Found signal for ", ind))
    alert <- slack_build_alert(ind, df)
    signals <- paste0(signals, alert)
    n_signals <- n_signals + 1
  }
}
logger$log_info(paste0("Found ", n_signals, " signals"))

header <- slack_build_header(n_signals)
slack_post_message(header, full_status, signals)
logger$log_info("Successfully posted message to Slack")
