box::use(
  dplyr,
  gg = ggplot2
)

box::use(
  src/images/create_images,
  src/images/plots/caption,
  src/images/plots/hdx_signals_palette,
  src/images/plots/theme_signals,
  src/indicators/seas5_anomaly/utils/alert_seas5_anomaly,
  src/indicators/seas5_anomaly/utils/palette_seas5_anomaly
)

# Trimesters are bars on a calendar axis, one row per trimester in lead order.
# Bars are filled by the average return period of the anomaly on the continuous
# scale shared with the global map (`palette_seas5_anomaly$rp_fill_scale()`):
# orange for dry, blue for wet, neutral below the signal threshold. Firing
# trimesters are outlined in red, all with the same line; the first one, which
# the alert reports and the map shows, carries a note. Trimesters with no
# assessed admin unit are dashed and empty.
# return periods from here on take white labels; the orange scale is lighter
# than the blue one at the same return period
dark_fill_rp <- c(dry = 18, wet = 8)
row_height <- 0.78
alert_red <- "#E3000F"
alert_linewidth <- 0.7
map_note <- "trimester details shown\nin the map below"
# leads up to this one have the note on the right of the bar, later ones on
# the left, where there is room on the calendar axis; `note_gap` days apart
max_lead_note_right <- 2
note_gap <- 3
en_dash <- "–"

#' Plot SEAS5 anomaly
#'
#' Plots the lead-time timeline of the trimesters of the issuance of the
#' country. See `seas5_anomaly_plot()`.
#'
#' @param df_alerts Data frame of alerts
#' @param df_wrangled Wrangled data frame
#' @param df_raw Raw data frame
#' @param preview Whether or not to preview the plots
#'
#' @export
plot <- function(df_alerts, df_wrangled, df_raw, preview = FALSE) {
  df_plot <- df_alerts |>
    dplyr$mutate(
      title = paste0(
        "Unusually ", direction, " ",
        month_range(alert_seas5_anomaly$trimester_start(date, lead)), " ", season_year,
        " season forecast"
      )
    )

  create_images$create_images(
    df_alerts = df_plot,
    df_wrangled = df_wrangled,
    df_raw = df_raw,
    image_fn = \(df_wrangled, df_raw, title, date) {
      seas5_anomaly_plot(
        df_wrangled,
        df_raw,
        title,
        date,
        alert_seas5_anomaly$alert_of(df_alerts, unique(df_wrangled$iso3), date)
      )
    },
    image_use = "plot",
    # taller than the usual 4 inches so every trimester row fits its label
    height = 4.6,
    width = 6
  )
}

#' Months spanned by a trimester, e.g. `"Aug-Oct"`
#'
#' @param start First day of the trimester
#'
#' @returns Character vector
#'
#' @export
month_range <- function(start) {
  paste0(format(start, "%b"), en_dash, format(alert_seas5_anomaly$trimester_start(start, 2), "%b"))
}

#' Summarise the issuance to one row per trimester
#'
#' Averages `forecast_mm`, `hist_mean_mm` and the dry and wet
#' return periods across the assessed admin 1 units of each trimester (in their
#' rainy season with acceptable skill, see `alert_seas5_anomaly$unit_assessed()`),
#' the same units the signal uses, for the latest issuance up to the alert date
#' and fully forecast trimesters only. A trimester with no assessed unit is not
#' assessed by the signal; it is then summarised over its in-season units, or
#' over all units when none is in season, so it can still be drawn. The return period
#' shown for a trimester is in the direction of the country signal when the
#' trimester alerts (50% or more of assessed units qualifying, see
#' `alert_seas5_anomaly$alert()`), otherwise in the direction of the mean
#' forecast relative to the historical average.
#'
#' @param df_wrangled Wrangled data frame for a single country
#'
#' @returns Data frame ordered by `lead` with `trimester`, `season_year`,
#'     `forecast_mm`, `hist_mean_mm`, `in_season`, `assessed`, `direction`, `rp` and
#'     `alerting`
#'
#' @export
summarise_trimesters <- function(df_wrangled) {
  df_issuance <- dplyr$filter(
    df_wrangled,
    date == max(date),
    lead >= alert_seas5_anomaly$seas5_min_lead
  )

  df_alerting <- df_issuance |>
    alert_seas5_anomaly$signal_shares() |>
    dplyr$filter(frac_qualifying >= alert_seas5_anomaly$seas5_frac_units) |>
    # a trimester firing in both directions keeps the larger share
    dplyr$arrange(dplyr$desc(frac_qualifying), direction) |>
    dplyr$distinct(trimester, alert_direction = direction)

  df_issuance |>
    dplyr$group_by(lead, trimester, season_year) |>
    dplyr$mutate(
      unit_assessed = alert_seas5_anomaly$unit_assessed(pearson_r, in_season_flat),
      assessed = any(unit_assessed),
      in_season = any(in_season_flat %in% TRUE)
    ) |>
    # assessed units only; without any, in-season units, else all units
    dplyr$filter(dplyr$case_when(
      assessed ~ unit_assessed,
      in_season ~ in_season_flat %in% TRUE,
      .default = TRUE
    )) |>
    dplyr$summarise(
      forecast_mm = mean(forecast_mm, na.rm = TRUE),
      hist_mean_mm = mean(hist_mean_mm, na.rm = TRUE),
      dry_rp = mean(dry_rp, na.rm = TRUE),
      wet_rp = mean(wet_rp, na.rm = TRUE),
      in_season = dplyr$first(in_season),
      assessed = dplyr$first(assessed),
      .groups = "drop"
    ) |>
    dplyr$left_join(df_alerting, by = "trimester") |>
    dplyr$mutate(
      alerting = !is.na(alert_direction),
      direction = dplyr$coalesce(
        alert_direction,
        dplyr$if_else(forecast_mm < hist_mean_mm, "dry", "wet")
      ),
      rp = dplyr$if_else(direction == "dry", dry_rp, wet_rp)
    ) |>
    dplyr$arrange(lead)
}

#' Plot SEAS5 anomaly data for a single country
#'
#' Lead-time timeline of the trimesters of the issuance. Every trimester is a
#' bar spanning its months, from the issuance at the top to the longest lead at
#' the bottom, coloured and labelled by the average return period of its
#' anomaly over the assessed admin units. Trimesters in which the signal fires
#' are outlined in red, and the first of them, the one the alert reports, has a
#' note pointing to the map. Trimesters not assessed (off season, or no
#' in-season admin unit with acceptable skill) are dashed. See
#' `summarise_trimesters()` for the aggregation.
#'
#' @param df_wrangled Wrangled data frame for plotting (single alerted country).
#' @param df_raw Raw data frame, not used.
#' @param title Plot title.
#' @param date Date of the alert.
#' @param alert Single-row alerts data frame of the alert.
#'
#' @returns Timeline of the forecast trimesters
seas5_anomaly_plot <- function(df_wrangled, df_raw, title, date, alert) {
  df_bars <- summarise_trimesters(df_wrangled) |>
    dplyr$mutate(
      start = alert_seas5_anomaly$trimester_start(date, lead),
      end = alert_seas5_anomaly$trimester_start(date, lead + 3L),
      ymax = rev(seq_along(lead)),
      ymin = ymax - row_height,
      signed_rp = palette_seas5_anomaly$signed_rp(direction, rp),
      chosen = trimester == alert$trimester & season_year == alert$season_year,
      border = dplyr$case_when(
        alerting ~ alert_red,
        !assessed ~ hdx_signals_palette$text_muted,
        .default = NA_character_
      ),
      label = dplyr$if_else(
        assessed,
        paste0("1-in-", round(rp), "-yr ", direction),
        "no skilful admin unit in season"
      ),
      label_color = dplyr$case_when(
        !assessed ~ hdx_signals_palette$text_muted,
        rp >= dark_fill_rp[direction] ~ "white",
        .default = hdx_signals_palette$text_headline
      )
    )
  df_note <- df_bars |>
    dplyr$filter(chosen) |>
    dplyr$mutate(
      note_right = lead <= max_lead_note_right,
      note_x = dplyr$if_else(note_right, end + note_gap, start - note_gap),
      note_hjust = dplyr$if_else(note_right, 0, 1)
    )
  x_end <- max(df_bars$end)
  subtitle <- paste(
    strwrap(
      paste0(
        alert$location, " · ", alert$n_qualifying, " of ", alert$n_units,
        " in-season admin units with acceptable skill forecast a 1-in-",
        alert_seas5_anomaly$seas5_rp_years, "-year ", alert$direction,
        " season or rarer",
        dplyr$if_else(alert$few_units, " · very few admin units in season", "")
      ),
      width = 85
    ),
    collapse = "\n"
  )

  gg$ggplot(df_bars) +
    gg$geom_rect(
      data = dplyr$filter(df_bars, assessed),
      mapping = gg$aes(
        xmin = start, xmax = end, ymin = ymin, ymax = ymax, fill = signed_rp,
        colour = border
      ),
      linewidth = alert_linewidth
    ) +
    gg$geom_rect(
      data = dplyr$filter(df_bars, !assessed),
      mapping = gg$aes(
        xmin = start, xmax = end, ymin = ymin, ymax = ymax, colour = border
      ),
      fill = "white",
      linetype = "dashed",
      linewidth = 0.3
    ) +
    gg$geom_vline(
      xintercept = date, linewidth = 0.4, colour = hdx_signals_palette$text_muted
    ) +
    gg$annotate(
      "text",
      x = date,
      y = max(df_bars$ymax) + 0.25,
      label = paste0(" Forecast issued in ", format(date, "%B")),
      hjust = 0,
      vjust = 0,
      size = 2.6,
      family = "Roboto",
      colour = hdx_signals_palette$text_muted
    ) +
    gg$geom_text(
      mapping = gg$aes(
        x = start + (end - start) / 2,
        y = (ymin + ymax) / 2,
        label = label,
        colour = label_color,
        fontface = dplyr$if_else(alerting, "bold", "plain")
      ),
      size = 2.6,
      family = "Roboto"
    ) +
    gg$geom_text(
      data = df_note,
      mapping = gg$aes(
        x = note_x, y = (ymin + ymax) / 2, hjust = note_hjust
      ),
      label = map_note,
      colour = alert_red,
      size = 2.3,
      lineheight = 0.95,
      family = "Roboto"
    ) +
    palette_seas5_anomaly$rp_fill_scale() +
    gg$scale_colour_identity(na.value = NA) +
    gg$scale_x_date(
      limits = c(date, x_end),
      breaks = seq(date, x_end, by = "month"),
      labels = \(x) {
        dplyr$if_else(
          x == date | format(x, "%m") == "01",
          format(x, "%b\n%Y"),
          format(x, "%b")
        )
      },
      expand = gg$expansion(mult = c(0.01, 0.02))
    ) +
    gg$scale_y_continuous(expand = gg$expansion(add = c(0.15, 0.8))) +
    gg$labs(
      x = "",
      y = "",
      title = title,
      subtitle = subtitle,
      caption = caption$caption(
        indicator_id = "seas5_anomaly",
        iso3 = unique(df_wrangled$iso3),
        extra_caption = paste(
          "Average return period over the in-season admin units with",
          "acceptable skill."
        )
      )
    ) +
    theme_signals$theme_signals() +
    gg$theme(
      axis.line.x = gg$element_blank(),
      axis.text.y = gg$element_blank(),
      axis.ticks.y = gg$element_blank(),
      panel.grid.major.x = gg$element_blank(),
      panel.grid.major.y = gg$element_blank(),
      plot.subtitle = gg$element_text(size = 10),
      plot.caption = gg$element_text(size = palette_seas5_anomaly$caption_text_size),
      legend.position = "top",
      legend.justification = "left",
      legend.margin = gg$margin(b = 0),
      legend.box.spacing = gg$unit(0.05, "in")
    )
}
