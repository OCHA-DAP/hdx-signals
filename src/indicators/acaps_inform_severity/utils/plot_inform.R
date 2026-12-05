box::use(
         dplyr,
         gg = ggplot2)

box::use(
  src/images/pixels,
  src/images/plots/hdx_signals_palette,
  src/images/plots/theme_signals,
  src/images/plots/caption,
  src/images/create_images
)

#' Plot ACAPS INFORM index
#'
#' Creates time series of INFORM index
#'
#' @param df_alerts Data frame of alerts
#' @param df_wrangled Wrangled data frame
#' @param df_raw
#' @param preview Whether or not to preview the plots
#'
#' @export
plot <- function(df_alerts, df_wrangled, df_raw, preview = FALSE) {
  # add title for use in the plot
  df_plot <- df_alerts |>
    dplyr$mutate(
      title = paste0("Inform Severity Index - ", format(as.Date(df_alerts$date), "%B %Y"), ": ", df_alerts$value
      )
    )

  create_images$create_images(
    df_alerts = df_plot,
    df_wrangled = df_wrangled,
    df_raw = df_raw,
    image_fn = inform_ts,
    image_use = "plot",
    settings = "plot"
  )
}

#' Plot ACAPS INFORM index data and sub-indicators.
#'
#' @param df_wrangled Wrangled data frame for plotting.
#' @param df_raw Raw data frame for plotting, not used to plot displacement time
#'      series
#' @param title Plot title.
#' @param date Date of the alert. Not used in the plot.
#'
#' @returns Plot of cholera for that wrangled data
inform_ts <- function(df_wrangled, df_raw, title, date) {
  max_value_inform <- 10
  min_value_high_severity <- 8
  caption <- caption$caption(
    indicator_id = "acaps_inform_severity",
    iso3 = unique(df_wrangled$iso3)
  )

  # only plot the points that are comparable to the latest
  df_plot <- df_wrangled |>
    dplyr$filter(country_level == "Yes")
  df_plot$date <- as.Date(df_plot$date)

  # Determine dynamic y-axis minimum
  y_min <- floor(min(df_plot$inform_severity_index, na.rm = TRUE) - 1)

  # min, max and latest points are marked and labelled, the minimum below the
  # line and the others above it
  min_row <- which.min(df_plot$inform_severity_index)
  df_points <- df_plot[c(min_row, which.max(df_plot$inform_severity_index), nrow(df_plot)), ]
  df_points$label_vjust <- c(1.8, -1, -1)
  df_points <- df_points[!duplicated(df_points$date), ]

  # Create the plot
  gg$ggplot(df_plot, gg$aes(x = date)) +
    # Background shading for High Severity range
    gg$geom_ribbon(gg$aes(ymin = min_value_high_severity, ymax = max_value_inform), fill = "#FDEFEF") +

    # Inform Severity Index line
    gg$geom_line(
      gg$aes(y = inform_severity_index),
      color = hdx_signals_palette$primary_blue,
      linewidth = pixels$px_line(3)
    ) +

    gg$geom_point(
      data = df_points,
      mapping = gg$aes(y = inform_severity_index),
      color = hdx_signals_palette$primary_blue,
      size = 2.4
    ) +
    gg$geom_text(
      data = df_points,
      mapping = gg$aes(
        y = inform_severity_index,
        label = round(inform_severity_index, 2),
        vjust = label_vjust
      ),
      color = hdx_signals_palette$primary_blue,
      size = pixels$px_text(12),
      family = "Roboto"
    ) +

    # Axis and title labels
    gg$labs(
      x = "",
      y = "Index value",
      title = title,
      caption = caption
    ) +

    # Customize x-axis for one tick per year
    gg$scale_x_date(date_breaks = "1 year", date_labels = "%Y") +

    # Set y-axis limits dynamically
    gg$coord_cartesian(ylim = c(y_min, max_value_inform)) +
    gg$scale_y_continuous(expand = c(0, 0)) +

    # Custom theme
    theme_signals$theme_signals() +
    gg$theme(
      legend.position = "none",
      axis.line.x = gg$element_blank()
    )

}
