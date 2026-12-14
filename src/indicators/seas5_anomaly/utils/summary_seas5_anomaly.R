box::use(
  dplyr,
  glue,
  purrr,
  scales,
  tidyr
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

# admin units named in the headline, strongest anomaly first
headline_units <- 2L

# end of the headline when the source has no names for the admin units
headline_no_units <- ", in most admin units in season"

# first words of the headline, by direction of the alert; the second
# direction of an alert firing in both follows in lower case
headline_directions <- c(dry = "Drier", wet = "Wetter")

# the summary restates a short structured input, which needs little reasoning:
# low effort is several times faster and cheaper than the default of the model
summary_effort <- "low"

# seconds after which a request without reply is retried, instead of the 10
# minutes of the client
summary_timeout <- 90

#' Add summary to SEAS5 anomaly alerts
#'
#' Generates the long AI summary and the headline of every alert. Unlike the
#' other indicators there is no narrative source text: the model is given only
#' a structured description of the signal built by `alert_info()` from the
#' alerts and wrangled data of the alerting country. The summaries of all
#' alerts are requested at the same time. The headline needs no model: it is
#' built by `headline()` from the direction, season and strongest admin units
#' of the signal, so all headlines have the same form. When the alert
#' trimester fires both dry and wet (see `alert_seas5_anomaly$alert_signals()`),
#' the input, the headline and the admin units cover both directions. The
#' input and outputs are logged with `track_summary_input`.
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
  prompts <- get_prompts$get_prompts(seas5_anomaly, c("long", "system"))
  alerts <- split(df_alerts, seq_len(nrow(df_alerts)))
  df_signals <- alert_seas5_anomaly$alert_signals(df_wrangled)
  signals <- purrr$map(
    alerts, \(alert) dplyr$filter(df_signals, iso3 == alert$iso3, date == alert$date)
  )
  units <- purrr$map2(
    alerts, signals,
    \(alert, signal) strongest_units(alert, df_wrangled, signal$direction)
  )

  df_summary <- df_alerts |>
    dplyr$mutate(
      info = purrr$pmap_chr(
        list(alerts, units, signals), alert_info, df_wrangled = df_wrangled
      ),
      summary_long = python_setup$get_summaries_r( # nolint: box_usage_linter.
        system_prompt = prompts$system,
        user_prompt = prompts$long,
        info = info,
        reasoning_effort = summary_effort,
        timeout = summary_timeout
      ),
      summary_short = headline(
        purrr$map(signals, "direction"), date, lead, purrr$map(units, "name")
      ),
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

#' Headline of an alert
#'
#' `"<Drier or Wetter> <first month> to <last month> forecast, strongest in
#' <one or two admin units>"`, short so the list of locations does not repeat
#' "unusually dry" or "unusually wet" on every line.
#'
#' @param directions List with, for each alert, its directions: `"dry"`,
#'     `"wet"` or both, giving `"Drier and wetter"`
#' @param date Date of the issuance
#' @param lead Months between the issuance and the start of the trimester
#' @param unit_names List with, for each alert, the names of its admin units
#'     with the strongest anomaly, strongest first. Missing names are skipped,
#'     and the headline ends with `headline_no_units` when all are missing.
#'
#' @returns Character vector, e.g. `"Drier November to January forecast,
#'     strongest in Cortes and Atlantida"`
headline <- function(directions, date, lead, unit_names) {
  first_words <- purrr$map_chr(directions, \(direction) {
    words <- headline_directions[direction]
    paste(c(words[1], tolower(words[-1])), collapse = " and ")
  })
  named <- unit_names |>
    purrr$map(stats::na.omit) |>
    purrr$map(utils::head, n = headline_units) |>
    purrr$map_chr(paste, collapse = " and ")
  paste0(
    first_words, " ", season_months(date, lead), " forecast",
    dplyr$if_else(named == "", headline_no_units, paste0(", strongest in ", named))
  )
}

#' Admin units with the strongest anomaly of an alert
#'
#' The `max_units` admin units qualifying for the trimester of the alert, in
#' any of its directions, with the largest return period. An alert has at
#' least one.
#'
#' @param alert Single-row alerts data frame
#' @param df_wrangled Wrangled data frame
#' @param directions Directions of the alert, `"dry"`, `"wet"` or both
#'
#' @returns Data frame with the `name`, return period `rp` and `direction` of
#'     the admin units, strongest first
strongest_units <- function(alert, df_wrangled, directions = alert$direction) {
  df_wrangled |>
    dplyr$filter(iso3 == alert$iso3, date == alert$date, trimester == alert$trimester) |>
    tidyr$pivot_longer(
      cols = c(dry_rp, wet_rp),
      names_to = "direction",
      names_pattern = "(dry|wet)_rp",
      values_to = "rp"
    ) |>
    dplyr$filter(
      direction %in% directions,
      alert_seas5_anomaly$unit_qualifies(rp, pearson_r, in_season_flat)
    ) |>
    dplyr$slice_max(rp, n = max_units, with_ties = FALSE) |>
    dplyr$select(name, rp, direction) |>
    as.data.frame()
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
#' (share of admin units, direction, trimester), once per direction when the
#' alert trimester fires both dry and wet, the outlook for every
#' forecast trimester from `plot_seas5_anomaly$summarise_trimesters()` and the
#' admin units with the strongest anomaly.
#' Trimesters are named by their months with `trimester_months()`, as in the
#' plot title (NDJ is `"Nov-Jan"`), so the summary uses the same names.
#'
#' @param alert Single-row alerts data frame
#' @param units Admin units of the alert from `strongest_units()`
#' @param signals Signals of the alert trimester, one row per direction, from
#'     `alert_seas5_anomaly$alert_signals()`
#' @param df_wrangled Wrangled data frame
#'
#' @returns Character string
alert_info <- function(alert, units, signals, df_wrangled) {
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

  both <- nrow(signals) > 1
  unit_line <- paste0(
    units$name, " (", summary_rp(units$rp), " years",
    if (both) paste0(", ", units$direction), ")",
    collapse = ", "
  )
  months <- trimester_months(alert$date, alert$lead)

  # one line per element; the line on both directions is left out otherwise
  lines <- c(
    glue$glue(
      "Seasonal rainfall forecast for {alert$location}, ECMWF SEAS5 issued ",
      "{format(alert$date, '%B %Y')}."
    ),
    glue$glue(
      "Signal: {signals$n_qualifying} of the {signals$n_units} admin units in ",
      "season with at least moderate forecast skill ({share}) forecast an ",
      "unusually {signals$direction} {alert_months} rainy ",
      "season, a 1-in-{rp_years}-year occurrence or rarer.",
      share = scales$label_percent(accuracy = 1)(signals$frac_qualifying),
      rp_years = alert_seas5_anomaly$seas5_rp_years,
      alert_months = months
    ),
    if (both) {
      paste(
        "The signal fires in both directions: part of the admin units is",
        "forecast unusually dry and part unusually wet for the same season."
      )
    },
    paste(
      "Outlook by trimester (mean over the admin units in season with",
      "acceptable forecast skill, or over the in-season or all units when none",
      "is; forecast vs historical average rainfall; average return period of",
      "the anomaly):"
    ),
    trimester_lines,
    glue$glue(
      "Admin units with the strongest anomaly for {alert_months}, ",
      "with return period: {units}.",
      units = unit_line,
      alert_months = months
    )
  )
  paste(lines, collapse = "\n")
}
