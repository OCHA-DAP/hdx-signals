box::use(
  dplyr,
  scales,
  tidyr
)

# Signal parameters from the ds-seas5-skill hand-over specification
# (https://ocha-dap.github.io/ds-seas5-skill/hdx-signal/). Leads below 0 are
# in-season trimesters that blend observations into the forecast; they are
# excluded so alerts stay anticipatory and avoid the inflated in-season skill.
#' @export
seas5_frac_units <- 0.5

#' @export
seas5_rp_years <- 5

#' @export
seas5_r_min <- 0.3

#' @export
seas5_min_lead <- 0L

#' @export
seas5_min_units <- 3L

# First issuance that can alert. The history file goes back much further, and
# a first run (`HS_FIRST_RUN`) would otherwise create signals for all of it.
#' @export
seas5_first_issuance <- as.Date("2026-11-01")

#' Format a return period for labels and text
#'
#' @param rp Return period in years
#'
#' @returns Character vector, one decimal at most, e.g. `"7.7"` or `"46"`
#'
#' @export
format_rp <- function(rp) {
  scales$number(rp, accuracy = 0.1, drop0trailing = TRUE)
}

#' First day of a trimester
#'
#' @param date Date of the issuance
#' @param lead Months between the issuance and the start of the trimester
#'
#' @returns Date vector
#'
#' @export
trimester_start <- function(date, lead) {
  lt <- as.POSIXlt(date)
  lt$mon <- lt$mon + lead
  as.Date(lt)
}

#' Is an admin 1 unit assessed by the signal
#'
#' A unit is assessed when the trimester is in its rainy season and its
#' hindcast skill is at least `seas5_r_min`. Assessed units form the
#' denominator of the signal share; units with low skill are left out rather
#' than counted as not qualifying. Missing values are never assessed.
#'
#' @param pearson_r Detrended hindcast skill
#' @param in_season_flat Whether the trimester is in the unit's rainy season
#'
#' @returns Logical vector
#'
#' @export
unit_assessed <- function(pearson_r, in_season_flat) {
  (pearson_r >= seas5_r_min & in_season_flat) %in% TRUE
}

#' Does an admin 1 unit qualify for the signal
#'
#' A unit qualifies when it is assessed (see `unit_assessed()`) and its return
#' period in the signal direction is at least `seas5_rp_years`. Missing values
#' never qualify.
#'
#' @param rp Return period in the signal direction (`dry_rp` or `wet_rp`)
#' @param pearson_r Detrended hindcast skill
#' @param in_season_flat Whether the trimester is in the unit's rainy season
#'
#' @returns Logical vector
#'
#' @export
unit_qualifies <- function(rp, pearson_r, in_season_flat) {
  (rp >= seas5_rp_years & unit_assessed(pearson_r, in_season_flat)) %in% TRUE
}

#' Share of assessed admin 1 units qualifying for each candidate signal
#'
#' Pivots `dry_rp` and `wet_rp` into a `direction` column and, for every
#' country, issuance, trimester and direction, counts the units that satisfy
#' `unit_qualifies()` as a share of the assessed units (in their rainy season
#' with acceptable skill, see `unit_assessed()`) for that trimester, so a
#' country only partly in season can still signal. Trimesters with no assessed
#' unit are dropped. `few_units` flags signals resting on fewer than
#' `seas5_min_units` assessed units. Only leads of at least
#' `seas5_min_lead` are kept. Rows are ordered so the first row per `iso3` and
#' `date` is the strongest signal: largest qualifying share, then shortest
#' lead, then dry before wet.
#'
#' @param df_wrangled Wrangled data frame
#'
#' @returns Data frame with `iso3`, `date`, `trimester`, `season_year`, `lead`,
#'     `direction`, `n_units` (assessed), `n_qualifying`, `rp` (average return
#'     period of the assessed units), `frac_qualifying` and `few_units`
#'
#' @export
signal_shares <- function(df_wrangled) {
  df_wrangled |>
    dplyr$filter(lead >= seas5_min_lead) |>
    tidyr$pivot_longer(
      cols = c(dry_rp, wet_rp),
      names_to = "direction",
      names_pattern = "(dry|wet)_rp",
      values_to = "rp"
    ) |>
    dplyr$group_by(iso3, date, trimester, season_year, lead, direction) |>
    dplyr$summarise(
      n_units = sum(unit_assessed(pearson_r, in_season_flat)),
      n_qualifying = sum(unit_qualifies(rp, pearson_r, in_season_flat)),
      # last, as it replaces the unit return periods used above
      rp = mean(rp[unit_assessed(pearson_r, in_season_flat)], na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr$filter(n_units > 0) |>
    dplyr$mutate(
      frac_qualifying = n_qualifying / n_units,
      few_units = n_units < seas5_min_units
    ) |>
    dplyr$arrange(iso3, date, dplyr$desc(frac_qualifying), lead, direction)
}

#' Firing SEAS5 anomaly signals, one per country, issuance and direction
#'
#' Evaluates the dry and wet signals separately for every country, issuance and
#' forecast trimester with `signal_shares()`. A signal fires when at least 50% of
#' the country's assessed admin 1 units qualify. When several trimesters fire in
#' the same direction, only the first is kept, meaning the shortest lead, then
#' the largest qualifying share.
#'
#' @param df_wrangled Wrangled data frame
#'
#' @returns Data frame in the format of `signal_shares()`, at most one row per
#'     `iso3`, `date` and `direction`
#'
#' @export
firing_signals <- function(df_wrangled) {
  df_wrangled |>
    signal_shares() |>
    dplyr$filter(frac_qualifying >= seas5_frac_units) |>
    dplyr$arrange(iso3, date, direction, lead, dplyr$desc(frac_qualifying)) |>
    dplyr$distinct(iso3, date, direction, .keep_all = TRUE)
}

#' The single SEAS5 anomaly signal of each country and issuance
#'
#' Dry and wet are one signal: of the `firing_signals()` of a country and
#' issuance, whatever their direction, only the first is kept, meaning the
#' shortest lead, then the largest qualifying share, then dry before wet. A
#' country has therefore at most one alert per issuance month.
#'
#' @param df_wrangled Wrangled data frame
#'
#' @returns Data frame in the format of `signal_shares()`, at most one row per
#'     `iso3` and `date`
#'
#' @export
monthly_signals <- function(df_wrangled) {
  df_wrangled |>
    firing_signals() |>
    dplyr$arrange(iso3, date, lead, dplyr$desc(frac_qualifying), direction) |>
    dplyr$distinct(iso3, date, .keep_all = TRUE)
}

#' Signals of the alert trimester of each country and issuance
#'
#' The alert trimester, the firing one with the shortest lead, can fire both
#' dry and wet when half of the assessed units qualify each way. The alert
#' then has the direction `"both"` and its title, images and summary cover
#' the two signals.
#'
#' @param df_wrangled Wrangled data frame
#'
#' @returns Data frame in the format of `signal_shares()`, one row per `iso3`,
#'     `date` and firing direction of the alert trimester, the direction of
#'     the alert first
#'
#' @export
alert_signals <- function(df_wrangled) {
  df_wrangled |>
    firing_signals() |>
    dplyr$slice_min(lead, n = 1, with_ties = TRUE, by = c(iso3, date)) |>
    dplyr$arrange(iso3, date, dplyr$desc(frac_qualifying), direction)
}

#' Directions of the alert of each country and issuance, as text
#'
#' @param df_wrangled Wrangled data frame
#' @param collapse Text joining the two directions of an alert firing in both
#'
#' @returns Data frame with `iso3`, `date` and `directions`, e.g. `"wet"` or
#'     `"dry and wet"`
#'
#' @export
alert_directions <- function(df_wrangled, collapse) {
  df_wrangled |>
    alert_signals() |>
    dplyr$summarise(
      directions = paste(direction, collapse = collapse),
      .by = c(iso3, date)
    )
}

#' Shares of assessed admin units of an alert, for its title
#'
#' @param frac_qualifying Shares of the `alert_signals()` of one alert
#' @param direction Their directions
#'
#' @returns Character string, e.g. `"75% of in-season admin units with
#'     acceptable skill forecast an unusually wet"`, followed by `" and 50% an
#'     unusually wet"` for a second direction
title_shares <- function(frac_qualifying, direction) {
  percent <- scales$label_percent(accuracy = 1)(frac_qualifying)
  paste0(
    percent[1],
    " of in-season admin units with acceptable skill forecast an unusually ",
    direction[1],
    if (length(direction) > 1) {
      paste0(" and ", percent[-1], " an unusually ", direction[-1], collapse = "")
    }
  )
}

#' Creates SEAS5 anomaly alerts dataset
#'
#' Dry and wet are a single indicator, `seas5_anomaly`, with at most one alert
#' per country and issuance month (see `monthly_signals()`). Signals resting on
#' fewer than `seas5_min_units` assessed units still fire but are flagged with
#' `few_units`, which the title and the summary caveat. When the alert
#' trimester fires dry and wet (see `alert_signals()`), `direction` is
#' `"both"`, the title gives the share of each and `value`, `n_qualifying`
#' are those of one direction, half of the assessed units. `rp` is the average
#' return period of the rarer of the two signals and `rp_direction` its
#' direction, `"dry"` or `"wet"`, which colours the country on the global map;
#' with one signal it equals `direction`. The chosen `direction`,
#' `trimester`, `season_year`, `lead`, unit counts, average return period `rp`
#' and `few_units` are carried alongside the required alert columns.
#'
#' Issuances before `seas5_first_issuance` do not alert, so a first run over
#' the full history only creates signals from that issuance on.
#'
#' @param df_wrangled Wrangled data frame
#'
#' @returns Alerts dataset
#'
#' @export
alert <- function(df_wrangled) {
  df_wrangled |>
    dplyr$filter(date >= seas5_first_issuance) |>
    alert_signals() |>
    dplyr$group_by(iso3, date) |>
    dplyr$mutate(
      shares = title_shares(frac_qualifying, direction),
      # the rarer signal, which colours the country on the global map
      rarest = which.max(rp),
      rp_direction = direction[rarest],
      rp = rp[rarest],
      direction = if (dplyr$n() > 1) "both" else direction
    ) |>
    dplyr$slice(1) |>
    dplyr$ungroup() |>
    dplyr$transmute(
      iso3,
      indicator_name = "anomaly",
      indicator_source = "seas5",
      indicator_id = "seas5_anomaly",
      date,
      alert_level_numeric = 1L,
      value = frac_qualifying,
      direction,
      trimester,
      season_year,
      lead,
      n_units,
      n_qualifying,
      rp,
      rp_direction,
      few_units,
      title = paste0(
        shares, " ", trimester, " ", season_year, " season (1-in-", seas5_rp_years,
        "-year event or rarer)",
        dplyr$if_else(few_units, paste0(" - only ", n_units, " assessed"), "")
      ),
      extreme_case = FALSE
    )
}

#' Alert of a single country and issuance
#'
#' Lets the image functions find the alert they draw: the wrangled data passed
#' to them is already filtered to one country and to the dates up to the alert.
#'
#' @param df_alerts Data frame of alerts
#' @param iso3 ISO3 code of the country
#' @param date Date of the alert
#'
#' @returns Single-row data frame
#'
#' @export
alert_of <- function(df_alerts, iso3, date) {
  dplyr$filter(df_alerts, iso3 == !!iso3, date == !!date)
}
