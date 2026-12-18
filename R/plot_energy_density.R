#' plot energy_density
#'
#' Creates multiplanel plot of energy density time series by species.
#'
#' @param shadedRegion Numeric vector. Years denoting the shaded region of the plot (most recent 10)
#' @param report Character String. Which report ("MidAtlantic" or "NewEngland")
#' @param EPU Character string. Which EPU to show ('MAB','GB', or 'GOM')
#'
#' @return ggplot object
#'
#'
#' @export
#'

plot_energy_density <- function(
  shadedRegion = NULL,
  report = 'MidAtlantic',
  EPU = 'MAB'
) {
  # generate plot setup list (same for all plot functions)

  if (report == 'MidAtlantic' & EPU %in% c("GB", "GOM")) {
    return('Only "MAB" EPU available in Mid-Atlantic Report')
  }
  if (report == 'NewEngland' & EPU == 'MAB') {
    return('Only "GB" and "GOM" EPU available in New England Report')
  }

  setup <- ecodata::plot_setup(shadedRegion = shadedRegion, report = report)

  filterVars <- c('mean_ED', 'sd_ED', 'Mean_catch_per_tow')
  filterEPU <- EPU
  # optional code to wrangle ecodata object prior to plotting
  # e.g., calculate mean, max or other needed values to join below
  fix <- ecodata::energy_density |>
    dplyr::filter(EPU == filterEPU & Var %in% filterVars) |>
    dplyr::select(-Units) |>
    tidyr::pivot_wider(names_from = Var, values_from = Value) |>
    dplyr::mutate(Var_Species = stringr::str_to_title(Var_Species))

  plot_years <- min(fix$Time):max(fix$Time)
  even_years <- plot_years[plot_years %% 2 == 0]
  # code for generating plot object p
  # ensure that setup list objects are called as setup$...
  # e.g. fill = setup$shade.fill, alpha = setup$shade.alpha,
  # xmin = setup$x.shade.min , xmax = setup$x.shade.max
  #
  p <- fix |>
    ggplot2::ggplot(
      ggplot2::aes(
        x = Time,
        y = mean_ED,
        color = Var_Season,
        group = Var_Season
      )
    ) +
    ggplot2::geom_errorbar(
      ggplot2::aes(ymin = mean_ED - sd_ED, ymax = mean_ED + sd_ED),
      width = .3,
      alpha = 0.5,
      lwd = 0.6
    ) +
    ggplot2::geom_line() +
    ggplot2::geom_point(
      data = fix,
      ggplot2::aes(size = Mean_catch_per_tow),
      pch = 19,
      alpha = 0.67
    ) +
    ggplot2::facet_wrap(~Var_Species, scales = 'fixed', nrow = 2) +
    ggplot2::scale_y_continuous(breaks = c(5, 7, 9, 11)) +
    ggplot2::scale_x_continuous(
      limits = range(plot_years),
      breaks = even_years
    ) +
    ggplot2::coord_cartesian(
      ylim = c(min(fix$mean_ED) * 0.95, max(fix$mean_ED) * 1.05)
    ) +
    ggplot2::xlab('') +
    ggplot2::ylab('Mean Enegry Density (kJ/g)') +
    ggplot2::guides(
      color = ggplot2::guide_legend(
        title = 'Season',
        order = 1,
        title.position = "top",
        title.hjust = 0,
        override.aes = list(pt.vjust = 0)
      ),
      size = ggplot2::guide_legend(
        title = 'Mean catch per tow (kg/tow)',
        order = 2,
        title.position = "top",
        title.hjust = 0,
        nrow = 1,
        override.aes = list(shape = 21, fill = "white", color = "black")
      )
    ) +
    ggplot2::ggtitle(paste0(EPU, ": Forage Fish Energy Density")) +
    ecodata::theme_facet() +
    ecodata::theme_title() +
    ggplot2::theme(
      legend.position = 'bottom'
    )

  return(p)
}

attr(plot_energy_density, 'report') <- c('MidAtlantic', 'NewEngland')
attr(plot_energy_density, "EPU") <- c("MAB", "GB", "GOM")
