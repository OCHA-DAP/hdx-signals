box::use(
  dplyr,
  gg = ggplot2
)

box::use(
  src/images/create_images,
  src/images/plots/caption,
  src/images/plots/theme_signals,
  src/indicators/seas5_anomaly/utils/alert_seas5_anomaly,
  src/indicators/seas5_anomaly/utils/palette_seas5_anomaly,
  src/indicators/seas5_anomaly/utils/style_seas5_anomaly
)

# Trimesters are bars on a calendar axis, one row per trimester in lead order.
# Bars are filled by the class of the average return period of the anomaly
# (`palette_seas5_anomaly$rp_fill()`): orange for dry, blue for wet, neutral
# below the signal threshold. A trimester firing both dry and wet is one bar
# split between the two. The first alerting trimester, which the alert
# reports and the map shows, is ringed and carries a note. Trimesters that are not assessed are
# empty dashed boxes, labelled as off season or as having no in-season
# admin unit with acceptable skill.
#
# Sizes are in pixels of the image as shown in the campaign, see
# `style_seas5_anomaly$px()`. A row is `row_pixels` high, of which the bar
# takes `bar_pixels`; the panel is about `panel_pixels` wide.
row_pixels <- 38
bar_pixels <- 30
panel_pixels <- 600
row_height <- bar_pixels / row_pixels
# the ring of the signal bar: its line is centred this far outside the bar
ring_offset <- 4
ring_width <- 2
unassessed_inset <- 2
map_note <- "trimester details shown in the map below"
map_note_lines <- "trimester details shown\nin the map below"
# room the note needs beside the ring on one line, and its gap to the ring
note_pixels <- 250
note_gap <- 10
# space above the first row for the issuance label, and below the last row
# for the month labels
issue_label_gap <- 8
month_label_gap <- 18
text_line <- 15
unassessed_labels <- c(
  off_season = "off season",
  low_skill = "no skilful admin unit in season"
)
en_dash <- "\u2013"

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
    dplyr$left_join(
      alert_seas5_anomaly$alert_directions(df_wrangled, collapse = " and "),
      by = c("iso3", "date")
    ) |>
    dplyr$mutate(
      title = paste0(
        "Unusually ", directions, " ",
        season_range(alert_seas5_anomaly$trimester_start(date, lead)),
        " season forecast"
      ),
      directions = NULL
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
    height = 4.9,
    width = 6
  )
}

#' Months and years spanned by a trimester
#'
#' The year is given once when the trimester lies within one year, e.g.
#' `"Mar-May 2027"`, and for both ends otherwise, e.g. `"Nov 2026-Jan 2027"`.
#'
#' @param start First day of the trimester
#'
#' @returns Character vector
#'
#' @export
season_range <- function(start) {
  end <- alert_seas5_anomaly$trimester_start(start, 2)
  paste0(
    format(start, "%b"),
    dplyr$if_else(format(start, "%Y") == format(end, "%Y"), "", format(start, " %Y")),
    en_dash,
    format(end, "%b %Y")
  )
}

#' Summarise the issuance to one row per trimester
#'
#' A trimester firing in both directions has two rows, dry then wet, each with
#' the average return period in its direction.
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
    # two rows for a trimester firing in both directions
    dplyr$left_join(df_alerting, by = "trimester") |>
    dplyr$mutate(
      alerting = !is.na(alert_direction),
      direction = dplyr$coalesce(
        alert_direction,
        dplyr$if_else(forecast_mm < hist_mean_mm, "dry", "wet")
      ),
      rp = dplyr$if_else(direction == "dry", dry_rp, wet_rp)
    ) |>
    dplyr$arrange(lead, direction)
}

#' Plot SEAS5 anomaly data for a single country
#'
#' Lead-time timeline of the trimesters of the issuance. Every trimester is a
#' bar spanning its months, from the issuance at the top to the longest lead at
#' the bottom, coloured by the class of the average return period of its
#' anomaly over the assessed admin units and labelled with it. A trimester
#' firing both dry and wet is split in two halves, dry then wet. The first
#' trimester in which the signal fires, the one the alert reports, is ringed
#' and has a note pointing to the map.
#' Trimesters not assessed are empty dashed boxes, labelled as off season or
#' as having no in-season admin unit with acceptable skill. See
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
      ymax = dplyr$dense_rank(dplyr$desc(lead)),
      ymin = ymax - row_height,
      chosen = trimester == alert$trimester & season_year == alert$season_year,
      fill = palette_seas5_anomaly$rp_fill(direction, rp),
      label = dplyr$case_when(
        assessed ~ paste0("1-in-", round(rp), "-yr ", direction),
        in_season ~ unassessed_labels[["low_skill"]],
        .default = unassessed_labels[["off_season"]]
      ),
      label_colour = dplyr$case_when(
        !assessed ~ palette_seas5_anomaly$text_footer,
        fill %in% palette_seas5_anomaly$dark_fills ~ "#FFFFFF",
        .default = palette_seas5_anomaly$text_data
      ),
      label_family = dplyr$if_else(
        assessed & fill != palette_seas5_anomaly$neutral_fill,
        style_seas5_anomaly$semibold_family,
        "Roboto"
      ),
      label_size = style_seas5_anomaly$px_text(dplyr$if_else(assessed, 13, 12))
    ) |>
    # the rows of a trimester share its bar in equal parts
    dplyr$mutate(
      bar_start = start + (end - start) * (dplyr$row_number() - 1) / dplyr$n(),
      bar_end = start + (end - start) * dplyr$row_number() / dplyr$n(),
      .by = lead
    )
  signals <- df_wrangled |>
    dplyr$filter(date == max(date)) |>
    alert_seas5_anomaly$alert_signals()
  x_end <- max(df_bars$end)
  y_bottom <- min(df_bars$ymin)
  y_top <- max(df_bars$ymax)
  # data units per pixel on each axis
  x_pixel <- as.numeric(x_end - date) / panel_pixels
  y_pixel <- 1 / row_pixels

  df_unassessed <- df_bars |>
    dplyr$filter(!assessed) |>
    dplyr$mutate(
      ymin = ymin + unassessed_inset * y_pixel,
      ymax = ymax - unassessed_inset * y_pixel
    )
  df_ring <- df_bars |>
    dplyr$filter(chosen) |>
    dplyr$distinct(lead, .keep_all = TRUE) |>
    dplyr$mutate(
      ring_start = start - ring_offset * x_pixel,
      ring_end = end + ring_offset * x_pixel,
      # the note goes on one line right of the ring, else left of it, else on
      # two lines on the right
      room_right = as.numeric(x_end - end) / x_pixel,
      room_left = as.numeric(start - date) / x_pixel,
      note_right = room_right >= note_pixels | room_left < note_pixels,
      note = dplyr$if_else(
        pmax(room_right, room_left) >= note_pixels, map_note, map_note_lines
      ),
      note_x = dplyr$if_else(
        note_right,
        ring_end + note_gap * x_pixel,
        ring_start - note_gap * x_pixel
      ),
      note_hjust = dplyr$if_else(note_right, 0, 1)
    )
  months <- seq(date, x_end, by = "month")
  subtitle <- paste(
    strwrap(
      paste0(
        alert$location, " · ", signals$n_qualifying[1], " of ",
        signals$n_units[1],
        " in-season admin units with acceptable skill forecast a 1-in-",
        alert_seas5_anomaly$seas5_rp_years, "-year ", signals$direction[1],
        " season or rarer",
        if (nrow(signals) > 1) {
          paste0(
            ", and ", signals$n_qualifying[-1], " of ", signals$n_units[-1],
            " a ", signals$direction[-1], " one",
            collapse = ""
          )
        },
        dplyr$if_else(alert$few_units, " · very few admin units in season", "")
      ),
      width = 85
    ),
    collapse = "\n"
  )
  one_pixel <- style_seas5_anomaly$px_line(1)

  gg$ggplot(df_bars) +
    gg$annotate(
      "segment",
      x = months, xend = months, y = y_bottom, yend = y_top,
      colour = palette_seas5_anomaly$grid_colour,
      linewidth = one_pixel
    ) +
    gg$geom_rect(
      data = df_unassessed,
      mapping = gg$aes(xmin = start, xmax = end, ymin = ymin, ymax = ymax),
      fill = palette_seas5_anomaly$unassessed_fill,
      colour = palette_seas5_anomaly$line_grey,
      linetype = "43",
      linewidth = one_pixel
    ) +
    gg$geom_rect(
      data = df_ring,
      mapping = gg$aes(
        xmin = ring_start,
        xmax = ring_end,
        ymin = ymin - ring_offset * y_pixel,
        ymax = ymax + ring_offset * y_pixel
      ),
      fill = "#FFFFFF",
      colour = palette_seas5_anomaly$text_data,
      linewidth = style_seas5_anomaly$px_line(ring_width),
      linejoin = "mitre"
    ) +
    gg$geom_rect(
      data = dplyr$filter(df_bars, assessed),
      mapping = gg$aes(
        xmin = bar_start, xmax = bar_end, ymin = ymin, ymax = ymax, fill = fill
      )
    ) +
    gg$annotate(
      "segment",
      x = date, xend = date,
      y = y_bottom, yend = y_top + (issue_label_gap + text_line) * y_pixel,
      colour = palette_seas5_anomaly$line_grey,
      linewidth = one_pixel
    ) +
    gg$annotate(
      "text",
      x = date + 4 * x_pixel,
      y = y_top + issue_label_gap * y_pixel,
      label = paste("Forecast issued in", format(date, "%B")),
      hjust = 0,
      vjust = 0,
      size = style_seas5_anomaly$px_text(12),
      family = "Roboto",
      colour = palette_seas5_anomaly$text_footer
    ) +
    gg$geom_text(
      mapping = gg$aes(
        x = bar_start + (bar_end - bar_start) / 2,
        y = (ymin + ymax) / 2,
        label = label,
        colour = label_colour,
        family = label_family,
        size = label_size
      )
    ) +
    gg$geom_label(
      data = df_ring,
      mapping = gg$aes(
        x = note_x, y = (ymin + ymax) / 2, label = note, hjust = note_hjust
      ),
      colour = palette_seas5_anomaly$text_data,
      fill = "#FFFFFF",
      border.colour = NA,
      label.padding = gg$unit(style_seas5_anomaly$px(2), "in"),
      size = style_seas5_anomaly$px_text(12),
      lineheight = 1,
      family = style_seas5_anomaly$medium_family
    ) +
    gg$annotate(
      "text",
      x = months,
      y = y_bottom - month_label_gap * y_pixel,
      label = dplyr$if_else(
        months == date | format(months, "%m") == "01",
        format(months, "%b %Y"),
        format(months, "%b")
      ),
      hjust = c(0, rep(0.5, length(months) - 2), 1),
      vjust = 1,
      size = style_seas5_anomaly$px_text(12),
      family = "Roboto",
      colour = palette_seas5_anomaly$text_label
    ) +
    gg$scale_fill_identity() +
    gg$scale_colour_identity() +
    gg$scale_size_identity() +
    gg$scale_x_date(expand = gg$expansion(mult = c(0.012, 0.012))) +
    gg$scale_y_continuous(
      expand = gg$expansion(add = c(
        (month_label_gap + text_line) * y_pixel,
        (issue_label_gap + text_line + 2) * y_pixel
      ))
    ) +
    # limits on the coordinates, so the ring reaching past them is still drawn
    gg$coord_cartesian(xlim = c(date, x_end), clip = "off") +
    gg$guides(custom = style_seas5_anomaly$legend_guide()) +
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
      axis.text.x = gg$element_blank(),
      axis.text.y = gg$element_blank(),
      axis.ticks = gg$element_blank(),
      axis.title.y = gg$element_blank(),
      panel.grid.major = gg$element_blank()
    ) +
    style_seas5_anomaly$theme_seas5()
}
