#' plot extreme events (marine heatwaves and cold spells)
#'
#' plots extreme_events
#'
#' @param shadedRegion Numeric vector. Years denoting the shaded region of the plot (most recent 10)
#' @param report Character string. Which SOE report ("MidAtlantic", "NewEngland")
#' @param varName Character string. Which variable to plot ("Intensity","Intensity_Active","Intensity_Cumulative","Duration","Duration_Active","Area")
#' @param plottype Character string. Which type of plot ('Surface_MHW','Bottom_MHW','Surface_MCS')
#' @param n Numeric scalar. Number of years used (from most recent year) to estimate short term trend . Default = 0 (No trend calculated)
#'
#' @return ggplot object
#'
#'
#' @export
#'

plot_extreme_events <- function(
  shadedRegion = NULL,
  report = "MidAtlantic",
  varName = "Area",
  plottype = 'Surface_MHW',
  n = 0
) {
  # generate plot setup list (same for all plot functions)
  setup <- ecodata::plot_setup(shadedRegion = shadedRegion, report = report)

  # which report? this may be bypassed for some figures
  if (report == "MidAtlantic") {
    filterEPUs <- c("MAB")
  } else {
    filterEPUs <- c("GB", "GOM")
  }

  if (varName == 'Intensity') {
    filterVar <- 'Annual_Mean_Intensity'
  } else if (varName == 'Intensity_Active') {
    filterVar <- 'Mean_Intensity_Active'
  } else if (varName == 'Intensity_Cumulative') {
    filterVar <- 'Cumulative_Intensity_Active'
  } else if (varName == 'Duration') {
    filterVar <- 'Annual_Mean_Duration'
  } else if (varName == 'Duration_Active') {
    filterVar <- 'Mean_Duration_Active'
  } else if (varName == 'Area') {
    filterVar <- 'Annual_Mean_Area_Fraction'
  } else {
    stop(
      "varName must be one of 'Intensity','Intensity_Active','Intensity_Cumulative','Duration','Duration_Active','Area'"
    )
  }

  if (plottype == 'Surface_MHW') {
    plot_str <- 'Surface Marine Heat Wave'
  } else if (plottype == 'Bottom_MHW') {
    plot_str <- 'Bottom Marine Heat Wave'
  } else if (plottype == 'Surface_MCS') {
    plot_str <- 'Surface Marine Cold Spell'
  } else if (plottype == 'Bottom_MCS') {
    plot_str <- 'Bottom Marine Cold Spell'
  } else {
    stop(
      "plottype must be one of 'Surface_MHW','Bottom_MHW','Surface_MCS','Bottom_MCS'"
    )
  }
  plot_title <- paste0(
    setup$region,
    ': ',
    plot_str,
    ' : ',
    gsub('_', ' ', filterVar)
  )

  # optional code to wrangle ecodata object prior to plotting
  # e.g., calculate mean, max or other needed values to join below

  fix <- ecodata::extreme_events |>
    dplyr::filter(
      Var == filterVar & Var_Group == plottype,
      EPU %in% filterEPUs
    ) |>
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
    ggplot2::geom_point() +
    ggplot2::geom_line() +
    ggplot2::ggtitle(plot_title) +
    ggplot2::ylab(stringr::str_to_title(fix$Units[1])) +
    ggplot2::xlab(ggplot2::element_blank()) +
    ecodata::geom_gls() +
    ecodata::geom_lm(n = n) +
    ecodata::theme_ts() +
    ggplot2::geom_hline(
      ggplot2::aes(yintercept = hline),
      linewidth = setup$hline.size,
      alpha = setup$hline.alpha,
      linetype = setup$hline.lty
    ) +
    ecodata::theme_title()

  if (report == 'NewEngland') {
    p <- p +
      ggplot2::facet_wrap(~EPU, ncol = 1)
  }

  return(p)
}


attr(plot_extreme_events, "report") <- c("MidAtlantic", "NewEngland")
attr(plot_extreme_events, "varName") <- c(
  "Intensity",
  "Intensity_Active",
  "Intensity_Cumulative",
  "Duration",
  "Duration_Active",
  "Area"
)
attr(plot_extreme_events, 'plottype') <- c(
  'Surface_MHW',
  'Bottom_MHW',
  'Surface_MCS'
)
