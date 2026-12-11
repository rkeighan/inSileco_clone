#' Plot the watersheds reached each year with the fitted logistic curve
#'
#' Shows the cumulative number of watersheds reached by the end of each year
#' as points, and the logistic curve from [fit_spread()] as a line, labelled
#' directly instead of with a legend.
#'
#' @param spread A data frame with columns `year` and `watersheds`, as
#'   returned by [summarize_spread()].
#' @param fit The fitted logistic model, as returned by [fit_spread()].
#' @param point_colour Colour of the points (reported watersheds).
#' @param line_colour Colour of the fitted curve.
#' @param watershed_label Name of the watershed unit, shown in the subtitle.
#'   Should match the `watershed` used in [summarize_spread()].
#'
#' @return A ggplot object.
#' @export
plot_spread <- function(spread, fit,
                        point_colour = "#666666",
                        line_colour = "#257de0",
                        watershed_label = "HydroBASINS") {
  curve <- data.frame(year = seq(min(spread$year), max(spread$year),
                                 by = 0.1))
  curve$watersheds <- stats::predict(fit, newdata = curve)

  # Label positions come from the data, so they stay clear of the marks if the
  # data change: "Logistic fit" sits above-left of the curve's midpoint, and
  # "Reported" sits below the points where the curve flattens (3 time scales
  # after the midpoint), clear of both the curve and the axis.
  par <- stats::coef(fit)
  offset <- 0.08 * max(spread$watersheds)
  fit_label <- list(x = par[["xmid"]] - 2, y = par[["asym"]] / 2 + offset)
  late <- spread[which.min(abs(spread$year - (par[["xmid"]] + 3 * par[["scal"]]))), ]
  point_label <- list(x = late$year, y = late$watersheds - offset)

  ggplot2::ggplot(spread, ggplot2::aes(x = year, y = watersheds)) +
    ggplot2::geom_line(data = curve, colour = line_colour, linewidth = 0.6) +
    ggplot2::geom_point(colour = point_colour, size = 1.8) +
    ggplot2::annotate("text", x = point_label$x, y = point_label$y,
                      label = "Reported", hjust = 0.5, size = 3.2,
                      colour = "#191919") +
    ggplot2::annotate("text", x = fit_label$x, y = fit_label$y,
                      label = "Logistic fit", hjust = 1, size = 3.2,
                      colour = "#191919") +
    ggplot2::scale_y_continuous(limits = c(0, NA),
                                expand = ggplot2::expansion(mult = c(0, 0.05))) +
    ggplot2::labs(
      title = "Watersheds with a round goby record, by year",
      subtitle = paste("Cumulative", watershed_label,
                       "watersheds reported by the end of each year"),
      x = "Year", y = "Watersheds reached",
      caption = paste("Reported records only.", max(spread$year),
                      "may be a partial year.")
    ) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(colour = "#e6e6e6"),
      plot.title = ggplot2::element_text(colour = "#191919"),
      plot.subtitle = ggplot2::element_text(colour = "#666666"),
      plot.caption = ggplot2::element_text(colour = "#666666"),
      axis.text = ggplot2::element_text(colour = "#666666")
    )
}
