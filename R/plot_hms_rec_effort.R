#' plot hms_rec_effort
#'
#' Plots time series of recreational fishing effort for Highly Migratory Species (HMS).
#'
#' @param shadedRegion Numeric vector. Years denoting the shaded region of the plot (most recent 10)
#' @param report Character string. Which SOE report ("MidAtlantic", "NewEngland")
#' @param n Numeric scalar. Number of years used (from most recent year) to estimate short term trend . Default = 0 (No trend calculated)
#'
#' @return ggplot object
#'
#'
#' @export
#'

plot_hms_rec_effort <- function(
    shadedRegion = NULL,
    report = "MidAtlantic",
    n = 0
) {
  # generate plot setup list (same for all plot functions)
  setup <- ecodata::plot_setup(shadedRegion = shadedRegion, report = report)
  
  # which report? this may be bypassed for some figures
  if (report == "MidAtlantic") {
    filterEPUs <- c("MA")
  } else {
    filterEPUs <- c("NE")
  }
  
  # optional code to wrangle ecodata object prior to plotting
  # e.g., calculate mean, max or other needed values to join below
  fix <- ecodata::hms_rec_effort |>
    dplyr::filter(EPU %in% filterEPUs) |>
    dplyr::mutate(hline = mean(Value))
  
  # code for generating plot object p
  # ensure that setup list objects are called as setup$...
  # e.g. fill = setup$shade.fill, alpha = setup$shade.alpha,
  # xmin = setup$x.shade.min , xmax = setup$x.shade.max
  #
  p <- fix |>
    ggplot2::ggplot(ggplot2::aes(x = Time, y = Value)) +
    ggplot2::annotate(
      "rect",
      fill = setup$shade.fill,
      alpha = setup$shade.alpha,
      xmin = setup$x.shade.min,
      xmax = setup$x.shade.max,
      ymin = -Inf,
      ymax = Inf
    ) +
    ggplot2::geom_point(size = setup$pcex) +
    ggplot2::geom_line(linewidth = setup$lwd) +
    ggplot2::ggtitle("HMS Recreational Effort") +
    ggplot2::ylab(unique(fix$Units)) +
    ggplot2::xlab(ggplot2::element_blank()) +
    ggplot2::geom_hline(
      ggplot2::aes(yintercept = hline),
      linewidth = setup$hline.size,
      alpha = setup$hline.alpha,
      linetype = setup$hline.lty
    ) +
    ggplot2::scale_x_continuous(expand = c(0.01, 0.01)) +
    ggplot2::scale_y_continuous(
      labels = function(x) format(x, big.mark = ",", scientific = FALSE)
    ) +
    # geom_gls (long term trend) omitted because the time series is short
    ecodata::geom_lm(n = n) +
    ecodata::theme_ts() +
    ecodata::theme_title()
  
  return(p)
}

attr(plot_hms_rec_effort, "report") <- c("MidAtlantic", "NewEngland")