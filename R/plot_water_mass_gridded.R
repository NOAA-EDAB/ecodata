#' plot water_mass_gridded
#'
#' @param varName character string. Metric to plot ('stability','water_mass')
#'
#'
#' @return ggplot object
#'
#' @export

plot_water_mass_gridded <- function(
  varName = 'stability'
) {
  if (varName == 'stability') {
    filterVars <- c('Water mass stability')
    plot_units <- 'Stability (%)'
  } else if (varName == 'water_mass') {
    filterVars <- 'Dominant water mass'
    plot_units <- 'Water Mass'
  } else {
    stop('Error: varName must be either "stability" or "dominant"')
  }

  #EPU shapefile
  ne_epu_sf <- ecodata::epu_sf |>
    sf::st_as_sf()
  coords <- sf::st_bbox(ne_epu_sf)

  fix <- ecodata::water_mass_gridded |>
    dplyr::filter(Var %in% filterVars)
  if (varName == 'stability') {
    fix <- fix |>
      dplyr::mutate(Value = as.numeric(Value))
  } else {
    fix <- fix |>
      dplyr::mutate(
        month = format(Time, format = '%B'),
        month = factor(month, levels = intersect(month.name, month))
      )
  }

  p <-
    ggplot2::ggplot() +
    ggplot2::geom_tile(
      data = fix,
      ggplot2::aes(x = Longitude, y = Latitude, fill = Value)
    ) +
    ggplot2::geom_sf(data = ecodata::coast, size = setup$map.lwd) +
    ggplot2::geom_sf(
      data = ne_epu_sf,
      fill = "transparent",
      size = setup$map.lwd
    ) +
    ggplot2::coord_sf(
      xlim = c(coords$xmin, coords$xmax),
      ylim = c(coords$ymin, coords$ymax)
    ) +
    ecodata::theme_map() +
    ggplot2::xlab("Longitude") +
    ggplot2::ylab("Latitude") +
    ggplot2::theme(
      panel.border = ggplot2::element_rect(
        colour = "black",
        fill = NA,
        linewidth = 0.75
      ),
      legend.key = ggplot2::element_blank(),
      axis.title = ggplot2::element_text(size = 11),
      strip.background = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(hjust = 0),
      axis.text = ggplot2::element_text(size = 8),
      axis.title.y = ggplot2::element_text(angle = 90)
    ) +
    ggplot2::ggtitle(paste0(
      filterVars,
      ': ',
      format(fix$Time[1], format = '%Y')
    )) +
    ecodata::theme_title()

  if (varName == 'stability') {
    p <- p + ggplot2::scale_fill_viridis_c(name = plot_units)
  } else {
    plot_colors <- c(RColorBrewer::brewer.pal(8, 'Paired'), 'grey50')
    p <- p +
      ggplot2::scale_fill_manual(values = plot_colors, name = plot_units) +
      ggplot2::facet_wrap(~month)
  }

  return(p)
}

attr(plot_water_mass_gridded, "varName") <- c(
  "stability",
  "water_mass"
)
