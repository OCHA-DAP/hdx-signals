box::use(
  dplyr,
  glue,
  purrr,
  scales
)

box::use(
  src/indicators/seas5_anomaly/utils/alert_seas5_anomaly,
  src/indicators/seas5_anomaly/utils/plot_seas5_anomaly,
  src/signals/track_summary_input,
  src/utils/get_prompts,
  src/utils/python_setup
)

seas5_anomaly <- "seas5_anomaly"

# admin units named in the summariser input, strongest anomaly first
max_units <- 5L

# return periods above this are not given precisely in the summary: the record
# caps them at 46 years, so larger values only say the anomaly is very rare
max_rp_years <- 30

# start of a headline, up to the comma before the admin units, the form of
# an ending that names admin units and the ending used when none is named
headline_start <- "^[^,]*"
headline_units <- "^, strongest in [^a-z]"
headline_no_units <- ", in most admin units in season"

# first word of the headline, by direction of the alert
headline_directions <- c(dry = "Drier", wet = "Wetter")

#' Add summary to SEAS5 anomaly alerts
#'
#' Generates the long and short AI summaries for every alert. Unlike the other
#' indicators there is no narrative source text: the model is given only a
#' structured description of the signal built by `alert_info()` from the alerts
#' and wrangled data of the alerting country. The input and outputs are logged
#' with `track_summary_input`. The short summary is built from the long one,
#' preceded by the season of the signal spelled out by `headline_info()`, so all
#' headlines name the season in the same way.
#'
#' @param df_alerts Data frame of alerts, with `location` and the signal columns
#'     carried by `alert_seas5_anomaly$alert()`
#' @param df_wrangled Wrangled data frame
#' @param df_raw Raw data frame, not used
#'
#' @returns Data frame with `summary_long`, `summary_short` and `summary_source`
#'
#' @export
summary <- function(df_alerts, df_wrangled, df_raw) {
  prompts <- get_prompts$get_prompts(seas5_anomaly)

  df_summary <- df_alerts |>
    dplyr$mutate(
      info = purrr$map_chr(
        split(df_alerts, seq_len(nrow(df_alerts))),
        alert_info,
        df_wrangled = df_wrangled
      ),
      summary_long = purrr$pmap_chr(
        .l = list(
          system_prompt = prompts$system,
          user_prompt = prompts$long,
          info = info
        ),
        .f = python_setup$get_summary_r
      ),
      summary_short = purrr$pmap_chr(
        .l = list(
          system_prompt = prompts$system,
          user_prompt = prompts$short,
          info = headline_info(direction, date, lead, summary_long),
          location = location
        ),
        .f = python_setup$get_summary_r
      ),
      summary_short = uniform_headline(summary_short, direction, date, lead),
      summary_source = "ECMWF SEAS5 seasonal forecasts",
      # deterministic caveat so it never depends on the model keeping it
      summary_long = dplyr$if_else(
        few_units,
        paste(summary_long, few_units_caveat(n_units)),
        summary_long
      )
    )

  df_summary |>
    dplyr$transmute(
      location_iso3 = iso3,
      date_generated = date,
      indicator_id,
      info,
      manual_info = NA_character_,
      use_manual_info = FALSE,
      summary_long,
      summary_short,
      summary_source
    ) |>
    track_summary_input$append_tracking_data()

  dplyr$select(df_summary, summary_long, summary_short, summary_source)
}

#' Months spanned by a trimester in full, e.g. `"November to January"`
#'
#' @param date Date of the issuance
#' @param lead Months between the issuance and the start of the trimester
#'
#' @returns Character vector
season_months <- function(date, lead) {
  paste(
    format(alert_seas5_anomaly$trimester_start(date, lead), "%B"),
    "to",
    format(alert_seas5_anomaly$trimester_start(date, lead + 2), "%B")
  )
}

#' Return period as given to the summariser
#'
#' Return periods above `max_rp_years` are given as `"more than 30"` rather
#' than their value, so the summary never quotes them precisely.
#'
#' @param rp Return period in years
#'
#' @returns Character vector
summary_rp <- function(rp) {
  dplyr$if_else(
    rp > max_rp_years,
    paste("more than", max_rp_years),
    alert_seas5_anomaly$format_rp(rp)
  )
}

#' Abbreviated months and years spanned by a trimester, e.g.
#' `"Nov 2026-Jan 2027"`, as in the titles of the images
#'
#' @param date Date of the issuance
#' @param lead Months between the issuance and the start of the trimester
#'
#' @returns Character vector
trimester_months <- function(date, lead) {
  plot_seas5_anomaly$season_range(alert_seas5_anomaly$trimester_start(date, lead))
}

#' Input for the headline of an alert
#'
#' Puts the season and direction of the signal, with full month names, in front
#' of the long summary, so the headline does not depend on how the long summary
#' refers to the season.
#'
#' @param direction Direction of the alert, `"dry"` or `"wet"`
#' @param date Date of the issuance
#' @param lead Months between the issuance and the start of the trimester
#' @param summary_long Long summary of the alert
#'
#' @returns Character vector
headline_info <- function(direction, date, lead, summary_long) {
  paste0(
    "Season of the signal: ", tolower(headline_directions[direction]),
    " than usual ", season_months(date, lead), " rains. Headline starts",
    " with '", headline_directions[direction], "'.\nSummary: ",
    summary_long
  )
}

#' Make the start of a headline uniform
#'
#' The short prompt asks for headlines starting with
#' `"<Drier or Wetter> <first month> to <last month> forecast"`, short so the
#' list of locations does not repeat "unusually dry" or "unusually wet" on
#' every line. The model occasionally abbreviates the months or uses a dash, so
#' the start of the headline, up to its first comma, is replaced by the exact
#' wording. What follows, usually the admin units with the strongest anomaly,
#' is kept. An ending that names no admin unit ("strongest in the region")
#' is replaced by `headline_no_units`.
#'
#' @param headline Headline generated by the model
#' @param direction Direction of the alert, `"dry"` or `"wet"`
#' @param date Date of the issuance
#' @param lead Months between the issuance and the start of the trimester
#'
#' @returns Character vector
uniform_headline <- function(headline, direction, date, lead) {
  headline_end <- sub(headline_start, "", headline)
  paste0(
    headline_directions[direction], " ", season_months(date, lead), " forecast",
    dplyr$if_else(
      grepl(headline_units, headline_end),
      headline_end,
      headline_no_units
    )
  )
}

#' Caveat for signals resting on few assessed admin units
#'
#' @param n_units Number of admin units in season with acceptable skill
#'
#' @returns Character vector
few_units_caveat <- function(n_units) {
  glue$glue(
    "Note: only {n_units} of the country's admin units ",
    "{ifelse(n_units == 1, 'is', 'are')} in season with acceptable forecast ",
    "skill for this trimester, so the ",
    "signal rests on very few admin units."
  )
}

#' Describe an alert for the summariser
#'
#' Builds the plain-text input for the AI summary of one alert: the signal
#' (share of admin units, direction, trimester), the outlook for every
#' forecast trimester from `plot_seas5_anomaly$summarise_trimesters()` and the
#' `max_units` alerting admin units with the largest return period.
#' Trimesters are named by their months with `trimester_months()`, as in the
#' plot title (NDJ is `"Nov-Jan"`), so the summary uses the same names.
#'
#' @param alert Single-row alerts data frame
#' @param df_wrangled Wrangled data frame
#'
#' @returns Character string
alert_info <- function(alert, df_wrangled) {
  df_country <- dplyr$filter(df_wrangled, iso3 == alert$iso3, date == alert$date)

  trimester_lines <- df_country |>
    plot_seas5_anomaly$summarise_trimesters() |>
    dplyr$mutate(
      months = trimester_months(alert$date, lead),
      status = dplyr$case_when(
        alerting ~ "in season, alerting",
        assessed ~ "in season, not alerting",
        in_season ~ "in season, low forecast skill, not assessed",
        .default = "off season, not assessed"
      ),
      line = glue$glue(
        "- {months} ({status}): forecast {round(forecast_mm)} mm ",
        "vs {round(hist_mean_mm)} mm historical average, {direction}, ",
        "return period {summary_rp(rp)} years."
      )
    ) |>
    dplyr$pull(line)

  unit_line <- df_country |>
    dplyr$filter(trimester == alert$trimester) |>
    dplyr$mutate(rp = if (alert$direction == "dry") dry_rp else wet_rp) |>
    dplyr$filter(alert_seas5_anomaly$unit_qualifies(rp, pearson_r, in_season_flat)) |>
    dplyr$slice_max(rp, n = max_units, with_ties = FALSE) |>
    dplyr$mutate(unit = paste0(name, " (", summary_rp(rp), " years)")) |>
    dplyr$pull(unit) |>
    paste(collapse = ", ")

  paste(
    glue$glue(
      "Seasonal rainfall forecast for {alert$location}, ECMWF SEAS5 issued ",
      "{format(alert$date, '%B %Y')}."
    ),
    glue$glue(
      "Signal: {alert$n_qualifying} of the {alert$n_units} admin units in ",
      "season with at least moderate forecast skill ({share}) forecast an ",
      "unusually {alert$direction} {alert_months} rainy ",
      "season, a 1-in-{rp_years}-year occurrence or rarer.",
      share = scales$label_percent(accuracy = 1)(alert$value),
      rp_years = alert_seas5_anomaly$seas5_rp_years,
      alert_months = trimester_months(alert$date, alert$lead)
    ),
    paste(
      "Outlook by trimester (mean over the admin units in season with",
      "acceptable forecast skill, or over the in-season or all units when none",
      "is; forecast vs historical average rainfall; average return period of",
      "the anomaly):"
    ),
    paste(trimester_lines, collapse = "\n"),
    glue$glue(
      "Admin units with the strongest anomaly for {alert_months}, ",
      "with return period: {units}.",
      units = unit_line,
      alert_months = trimester_months(alert$date, alert$lead)
    ),
    sep = "\n"
  )
}
