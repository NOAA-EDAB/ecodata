#' plot water mass time series
#'
#' plots water_mass data set. This is a shelf wide product
#'
#' @param shadedRegion Numeric vector. Years denoting the shaded region of the plot (most recent 10)
#' @param report Character string. Which SOE report ("MidAtlantic", "NewEngland")
#' @param n Numeric scalar. Number of years used (from most recent year) to estimate short term trend . Default = 0 (No trend calculated)
#' @param varName Character string. Which variable to plot ('coverage','coverage_anomaly','dominant','number')
#'
#' @return ggplot object
#'
#'
#' @export
#'

plot_water_mass <- function(
  shadedRegion = NULL,
  report = "MidAtlantic",
  varName = 'coverage',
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

  if (varName == 'coverage') {
    filterVars <- 'Monthly Percent Coverage'
    plot_var <- 'Proportion of Area Coverage'
    plot_colors <- c(RColorBrewer::brewer.pal(8, 'Paired'), 'grey70')
    plot_units <- 'Proportion'
  } else if (varName == 'coverage_anomaly') {
    filterVars <- 'Monthly Percent Coverage'
    plot_var <- 'Proportion of Area Coverage Anomaly'
    plot_colors <- c(RColorBrewer::brewer.pal(8, 'Paired'), 'grey70')
    plot_units <- 'Proportion (anomaly)'
  } else if (varName == 'dominant') {
    filterVars <- c(
      'Mean Percent Dominant Water Mass',
      'Standard Deviation Percent Dominant Water Mass'
    )
    plot_var <- 'Proportion of Area in Dominant Water Mass'
    plot_units <- 'Proportion'
  } else if (varName == 'number') {
    filterVars <- c(
      'Mean Number of Water Masses per Pixel',
      'Standard Deviation Number of Water Masses per Pixel'
    )
    plot_var <- 'Number of Water Masses'
    plot_units <- 'Count'
  } else {
    stop('varName not found: choose one of "coverage", "dominant", "number"')
  }
  plot_title <- paste0(setup$region, ': ', plot_var)

  # optional code to wrangle ecodata object prior to plotting
  # e.g., calculate mean, max or other needed values to join below

  if (varName == 'coverage') {
    fix <- ecodata::water_mass |>
      dplyr::filter(EPU %in% filterEPUs & Var %in% filterVars) |>
      dplyr::mutate(
        Var_Group = gsub('_', ' ', Var_Group)
      )
  } else if (varName == 'coverage_anomaly') {
    fix <- ecodata::water_mass |>
      dplyr::filter(EPU %in% filterEPUs & Var %in% filterVars) |>
      dplyr::mutate(
        Var_Group = gsub('_', ' ', Var_Group),
        Year = as.numeric(format(Time, format = "%Y")),
        Month = as.numeric(format(Time, format = '%m'))
      )

    coverage_mean <- fix |>
      dplyr::filter(Year %in% 2000:2025) |>
      dplyr::group_by(Month, EPU, Var, Var_Group) |>
      dplyr::summarise(Value_Mean = mean(Value, na.rm = T))

    fix <- fix |>
      dplyr::left_join(coverage_mean) |>
      dplyr::mutate(Value_anom = Value - Value_Mean) |>
      dplyr::group_by(Year, EPU, Var, Var_Group) |>
      dplyr::summarise(Value_anom = mean(Value_anom, na.rm = T)) |>
      dplyr::mutate(Units = 'percent area (anomaly)')
  } else {
    fix <- ecodata::water_mass |>
      dplyr::filter(EPU %in% filterEPUs & Var %in% filterVars) |>
      tidyr::pivot_wider(names_from = Var, values_from = Value) |>
      dplyr::rename(
        Mean = dplyr::starts_with('Mean '),
        SD = dplyr::starts_with('Standard Deviation ')
      ) |>
      dplyr::mutate(
        Time = as.numeric(format(Time, format = "%Y")),
        Var = plot_var,
        hline = mean(Mean, na.rm = T)
      )
  }

  if ('Var_Group' %in% colnames(fix)) {
    fix$Var_Group <- factor(
      fix$Var_Group,
      levels = c(
        'Sargasso Sea',
        'Gulf Stream',
        'Slope Sea',
        'Shelfbreak transition',
        'Mid Atlantic Shelf',
        'Gulf of Maine',
        'Scotian Shelf',
        'Offshore Shelf',
        'Well Mixed Regions'
      )
    )
  }

  # code for generating plot object p
  # ensure that setup list objects are called as setup$...
  # e.g. fill = setup$shade.fill, alpha = setup$shade.alpha,
  # xmin = setup$x.shade.min , xmax = setup$x.shade.max
  #

  if (varName == 'coverage') {
    p <- ggplot2::ggplot(
      data = fix,
      ggplot2::aes(x = Time, y = Value, fill = Var_Group)
    ) +
      ggplot2::geom_area(stat = 'identity', position = 'stack') +
      ggplot2::ggtitle(plot_title) +
      ggplot2::ylab(plot_units) +
      ggplot2::xlab(ggplot2::element_blank()) +
      ecodata::theme_ts() +
      ecodata::theme_title() +
      ggplot2::scale_fill_manual(values = plot_colors) +
      ggplot2::scale_color_manual(values = plot_colors) +
      ggplot2::guides(fill = ggplot2::guide_legend(nrow = 3))
  } else if (varName == 'coverage_anomaly') {
    p <- ggplot2::ggplot(
      data = fix,
      ggplot2::aes(x = Year, y = Value_anom, fill = Var_Group)
    ) +
      ggplot2::geom_bar(stat = 'identity', position = 'stack') +
      ggplot2::geom_hline(yintercept = 0, color = 'black') +
      ggplot2::ggtitle(plot_title) +
      ggplot2::ylab(plot_units) +
      ggplot2::xlab(ggplot2::element_blank()) +
      ecodata::theme_ts() +
      ecodata::theme_title() +
      ggplot2::scale_fill_manual(values = plot_colors) +
      ggplot2::scale_color_manual(values = plot_colors) +
      ggplot2::guides(fill = ggplot2::guide_legend(nrow = 3))
  } else {
    p <- ggplot2::ggplot(data = fix, ggplot2::aes(x = Time, y = Mean)) +
      ggplot2::annotate(
        "rect",
        fill = setup$shade.fill,
        alpha = setup$shade.alpha,
        xmin = setup$x.shade.min,
        xmax = setup$x.shade.max,
        ymin = -Inf,
        ymax = Inf
      ) +
      ggplot2::geom_ribbon(
        ggplot2::aes(ymin = Mean - SD, ymax = Mean + SD),
        fill = setup$shade.fill
      ) +
      ggplot2::geom_point() +
      ggplot2::geom_line() +
      ggplot2::ggtitle(plot_title) +
      ggplot2::ylab(plot_units) +
      ggplot2::xlab(ggplot2::element_blank()) +
      ecodata::geom_gls() +
      ecodata::geom_lm(n = n) +
      ecodata::theme_ts() +
      ecodata::theme_title()
  }

  if (report == 'NewEngland') {
    p <- p +
      ggplot2::facet_wrap(~EPU, nrow = 1)
  }

  return(p)
}

attr(plot_water_mass, "report") <- c("MidAtlantic", 'NewEngland')
attr(plot_water_mass, "varName") <- c(
  "coverage",
  "coverage_anomaly",
  "dominant",
  "number"
)
