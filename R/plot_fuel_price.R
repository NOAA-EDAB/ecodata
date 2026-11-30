#' Plot fuel price indicator
#'
#' uses ecodata::fuel_price
#'
#' @param shadedRegion Numeric vector. Years denoting the shaded region of the plot (most recent 10)
#' @param report Character string. Which SOE report ("MidAtlantic", "NewEngland")
#' @param n Numeric scalar. Number of years used (from most recent year) to estimate short term trend . Default = 0 (No trend calculated)
#'
#' @return ggplot object
#'
#' @export

plot_fuel_price <- function(
  shadedRegion = NULL,
  report = "MidAtlantic",
  varName = "Average Monthly Diesel Price_Legacy No. 2 Diesel",
  n = 0
) {
  # generate plot setup list (same for all plot functions)
  setup <- ecodata::plot_setup(shadedRegion = NULL, report = "MidAtlantic")

  # which report? this may be bypassed for some figures
  # if (report == "MidAtlantic") {
  #   filterEPUs <- c("MAB")
  # } else {
  #   message("This indicator is only present in the `MidAtlantic` report")
  #   filterEPUs <- c("GB", "GOM")
  # }

  fix <- ecodata::fuel_price |>
    dplyr::mutate(hline = mean(Value, na.rm = TRUE))

  p <- fix |>
    ggplot2::ggplot(ggplot2::aes(x = Time, y = Value)) +
    ggplot2::geom_line() +
    ggplot2::geom_point() +
    ecodata::geom_lm(n = 0) +
    ggplot2::scale_x_date(
      breaks = seq(
        as.Date("1990-01-01"),
        as.Date("2020-01-01"),
        by = "10 years"
      ),
      date_labels = "%Y"
    ) +
    ggplot2::ggtitle("Average Monthly Diesel Price") +
    ggplot2::ylab("2025 $USD") +
    ggplot2::xlab(NULL) +
    ggplot2::geom_hline(
      ggplot2::aes(yintercept = hline),
      linewidth = setup$hline.size,
      alpha = setup$hline.alpha,
      linetype = setup$hline.lty
    ) +
    ecodata::theme_facet() +
    ggplot2::theme(
      panel.border = ggplot2::element_rect(color = "gray80"),
      panel.spacing = ggplot2::unit(0.1, "lines"),
      plot.margin = ggplot2::unit(c(0.1, 0, 0, 0), "cm"),
      text = ggplot2::element_text(size = 16),
      axis.text.x = ggplot2::element_text(size = 12),
      axis.title.y = ggplot2::element_text(size = 12)
    ) +
    ecodata::theme_title()

  if (report == "NewEngland") {
    p <- "This indicator is only present in the `MidAtlantic` report"
  }

  return(p)
}


attr(plot_fuel_price, "report") <- c("MidAtlantic", "NewEngland")
