#' plot phyto_bloom
#'
#' Plots time series of phytoplankton bloom metrics by season
#'
#' @param shadedRegion Numeric vector. Years denoting the shaded region of the plot (most recent 10)
#' @param report Character string. Which SOE report ("MidAtlantic", "NewEngland")
#' @param varName Character string. Which variable to plot (Start_DOY, Peak_DOY, End_DOY, Duration_days, Num_peaks, Max_CHL, or Integrated_CHL)
#' @param plottype Character string. Which season to plot (Winter, Spring, Summer, or Fall)
#' @param n Numeric scalar. Number of years used (from most recent year) to estimate short term trend . Default = 0 (No trend calculated)
#'
#' @return ggplot object
#'
#'
#' @export
#'

plot_phyto_bloom <- function(
  shadedRegion = NULL,
  report = "MidAtlantic",
  varName = "Start_DOY",
  plottype = 'Fall',
  n = 0
) {
  # generate plot setup list (same for all plot functions)
  setup <- ecodata::plot_setup(shadedRegion = shadedRegion, report = report)

  if (!(plottype %in% attr(plot_phyto_bloom, "plottype"))) {
    stop(
      'Invalid plottype. Please choose from: Winter, Spring, Summer, or Fall'
    )
  }
  # which report? this may be bypassed for some figures
  if (report == "MidAtlantic") {
    filterEPUs <- c("MAB")
  } else {
    filterEPUs <- c("GB", "GOM")
  }

  if (varName == 'Start_DOY') {
    plot_var <- 'Bloom Start DOY'
  } else if (varName == 'Peak_DOY') {
    plot_var <- 'Bloom Peak DOY'
  } else if (varName == 'End_DOY') {
    plot_var <- 'Bloom End DOY'
  } else if (varName == 'Duration_days') {
    plot_var <- 'Bloom Duration'
  } else if (varName == 'Num_peaks') {
    plot_var <- 'Number of Blooms'
  } else if (varName == 'Max_CHL') {
    plot_var <- 'Maximum Chlorophyll'
  } else if (varName == 'Integrated_CHL') {
    plot_var <- 'Integrated Chlorophyll'
  } else {
    stop(
      'Invalid varName. Please choose from: Start_DOY, Peak_DOY, End_DOY, Duration_days, Num_peaks, Max_CHL, or Integrated_CHL'
    )
  }

  plot_title <- paste0(setup$region, ": ", plottype, ' ', plot_var)

  # optional code to wrangle ecodata object prior to plotting
  # e.g., calculate mean, max or other needed values to join below
  fix <- ecodata::phyto_bloom |>
    dplyr::filter(
      EPU %in% filterEPUs & Var == varName & Var_Season == plottype
    ) |>
    dplyr::group_by(EPU) |>
    dplyr::mutate(hline = mean(Value, na.rm = T)) |>
    dplyr::ungroup()

  if (nrow(fix) == 0) {
    return(
      paste0(
        'No data available for this combination: ',
        report,
        ', ',
        plottype,
        ', ',
        varName
      )
    )
  }

  if (grepl('CHL', varName)) {
    plot_units <- expression('Chlorophyll (mg m'^-3 * ')')
  } else {
    plot_units <- stringr::str_to_title(fix$Units[1])
  }

  # code for generating plot object p
  # ensure that setup list objects are called as setup$...
  # e.g. fill = setup$shade.fill, alpha = setup$shade.alpha,
  # xmin = setup$x.shade.min , xmax = setup$x.shade.max
  #
  p <-
    ggplot2::ggplot(data = fix, ggplot2::aes(x = Time, y = Value)) +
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
    ggplot2::ylab(plot_units) +
    ggplot2::xlab(ggplot2::element_blank()) +
    # ecodata::geom_gls() +
    # ecodata::geom_lm(n = n) +
    ecodata::theme_ts() +
    ecodata::theme_title()

  # optional code for New England specific (2 panel) formatting
  if (report == "NewEngland") {
    p <- p +
      ggplot2::facet_wrap(~EPU) +
      ecodata::theme_facet()
  }

  return(p)
}

attr(plot_phyto_bloom, "plottype") <- c('Winter', 'Spring', 'Summer', 'Fall')
attr(plot_phyto_bloom, "varName") <- c(
  'Start_DOY',
  'Peak_DOY',
  'End_DOY',
  'Duration_days',
  'Num_peaks',
  'Max_CHL',
  'Integrated_CHL'
)
attr(plot_phyto_bloom, "report") <- c("MidAtlantic", "NewEngland")
