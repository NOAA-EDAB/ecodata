#' plot phyto_bloom
#'
#' Plots time series of phytoplankton bloom metrics by season
#'
#' @param shadedRegion Numeric vector. Years denoting the shaded region of the plot (most recent 10)
#' @param report Character string. Which SOE report ("MidAtlantic", "NewEngland")
#' @param varName Character string. Which variable to plot (DOY, CHL, count)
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
  varName = "DOY",
  plottype = 'Fall',
  n = 0
) {
  # generate plot setup list (same for all plot functions)
  setup <- ecodata::plot_setup(shadedRegion = shadedRegion, report = report)

  if (!(plottype %in% c('Winter', 'Spring', 'Summer', 'Fall'))) {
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

  if (varName == 'DOY') {
    filterVars <- c('Start_DOY', 'Peak_DOY', 'End_DOY')
    plot_var <- 'Bloom Timing'
  } else if (varName == 'CHL') {
    filterVars <- c('Max_CHL', 'Integrated_CHL')
    plot_var <- 'Bloom Chlorophyll'
  } else if (varName == 'Count') {
    filterVars <- 'Bloom_Count'
    plot_var <- 'Number of Blooms'
  } else {
    stop(
      'Invalid varName. Please choose from: DOY, CHL, or Count'
    )
  }

  plot_title <- paste0(setup$region, ": ", plottype, ' ', plot_var)

  # wrangle ecodata object prior to plotting
  fix <- ecodata::phyto_bloom |>
    dplyr::filter(
      EPU %in% filterEPUs & Var %in% filterVars & Var_Season == plottype
    )

  if (nrow(na.omit(fix)) == 0) {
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

  if (varName == 'CHL') {
    plot_units <- expression('log-Chlorophyll (mg m'^-3 * ')')
    fix <- fix |>
      dplyr::mutate(Value = log10(Value))
  } else if (varName == 'DOY') {
    plot_units <- stringr::str_to_title(fix$Units[1])

    # Compute circular mean of DOY (in radians, then back to 0-365)
    angles <- fix$Value * (2 * pi / 365)
    mid <- (atan2(
      mean(sin(angles), na.rm = TRUE),
      mean(cos(angles), na.rm = TRUE)
    ) *
      365 /
      (2 * pi)) %%
      365

    # Shift DOY values to be centered on the data's circular midpoint
    fix <- fix |>
      dplyr::mutate(
        Value = mid + (((Value - mid + 182.5) %% 365) - 182.5)
      )
  } else {
    plot_units <- stringr::str_to_title(fix$Units[1])
  }

  # calculate mean after any log or DOY shift transformations
  fix <- fix |>
    dplyr::group_by(EPU) |>
    dplyr::mutate(hline = mean(Value, na.rm = TRUE)) |>
    dplyr::ungroup()

  # code for generating plot object p
  p <-
    ggplot2::ggplot(
      data = fix,
      ggplot2::aes(x = Time, y = Value, color = Var)
    ) +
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

  # wrap y-axis labels back to 1-365 for DOY plots
  if (varName == 'DOY') {
    wrap_doy <- function(x) {
      ((round(x) - 1) %% 365) + 1
      # To display calendar dates instead of DOY numbers, use:
      # format(as.Date(((round(x) - 1) %% 365) + 1, origin = "2021-12-31"), "%b %d")
    }
    p <- p + ggplot2::scale_y_continuous(labels = wrap_doy)
  }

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
  'DOY',
  'CHL',
  'Count'
)
attr(plot_phyto_bloom, "report") <- c("MidAtlantic", "NewEngland")
