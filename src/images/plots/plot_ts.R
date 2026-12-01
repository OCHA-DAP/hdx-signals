box::use(
  gg = ggplot2,
  scales,
  gghdx,
  dplyr
)

box::use(
  src/images/pixels,
  src/images/plots/theme_signals,
  src/images/plots/breaks_date,
  src/images/plots/hdx_signals_palette
)

#' Plot time series data
#'
#' Plots time series data. Requires date column and value to be passed in, which
#' will be visualized as a line plot. Adds in the basic Signals theme as well.
#' Follows the HDX data visualization guidelines for a single line: a 3 pixel
#' line in the primary blue with its last point marked, no fill, shadow or
#' gradient under it, and no tick marks.
#'
#' @param df Data frame to plot
#' @param val_col Values column to plot
#' @param y_axis Title for the Y axis
#' @param title Title for the plot
#' @param subtitle Subtitle for the plot
#' @param caption Caption for the plot
#'
#' @returns Time series plot
#'
#' @export
plot_ts <- function(
    df,
    val_col,
    y_axis,
    title,
    alerts,
    subtitle = gg$waiver(),
    caption = gg$waiver()) {
  # data frame for plotting that is filtered to only 5 years of data at most
  plot_df <- df |>
    dplyr$filter(
      max(date, as.Date("1500-01-01")) - date <= 365 * 5
    )


  p <- plot_df |>
    gg$ggplot(
      mapping = gg$aes(
        x = date,
        y = .data[[val_col]]
      )
    ) +
    gg$geom_line(
      linewidth = pixels$px_line(3),
      color = hdx_signals_palette$primary_blue
    )

  endpoint <- dplyr$filter(df, date == max(date, as.Date("1500-01-01")))

  # the last point is marked with a solid dot
  p <- p +
    gg$geom_point(
      data = endpoint,
      size = 2.4,
      color = hdx_signals_palette$primary_blue
    )
  p <- p +
    gghdx$scale_y_continuous_hdx(
      labels = gghdx$label_number_hdx(),
    ) +
    gg$scale_x_date(
      breaks = breaks_date$breaks_date,
      labels = scales$label_date_short()
    ) +
    gg$coord_cartesian(
      clip = "off"
    ) +
    gg$expand_limits(
      y = 0
    ) +
    gg$labs(
      x = "",
      y = y_axis,
      title = title,
      subtitle = subtitle,
      caption = caption
    )

  # determine where to place the margin
  margin_location <- if (inherits(subtitle, "waiver")) "title" else "subtitle"
  p +
    theme_signals$theme_signals(margin_location = margin_location) +
    # a line chart needs no axis line
    gg$theme(axis.line.x = gg$element_blank())
}
