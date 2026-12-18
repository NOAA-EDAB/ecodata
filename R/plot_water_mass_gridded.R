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
  setup <- ecodata::plot_setup(shadedRegion = NULL, report = 'MidAtlantic')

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

  this_year <- format(fix$Time, format = '%Y')[1]
  if (varName == 'stability') {
    fix <- fix |>
      dplyr::mutate(Value = as.numeric(Value))
  } else {
    season_key <- data.frame(
      month = month.name,
      season = rep(c('Winter', 'Spring', 'Summer', 'Fall'), each = 3)
    )
    pick_seasonal_mass <- function(x, tie_label = "Well Mixed Regions") {
      x <- x[!is.na(x)]
      if (length(x) == 0) {
        return(NA_character_)
      }
      if (length(x) == 1) {
        return(x)
      }

      dup_idx <- anyDuplicated(x)
      if (dup_idx > 0) {
        x[dup_idx] # Appears 2 or 3 times in a 3-month season
      } else {
        tie_label # All values in the season are unique (1-1-1 tie, or 1-1 if 2 months)
      }
    }

    fix <- fix |>
      dplyr::mutate(
        year = format(Time, format = '%Y'),
        month = format(Time, format = '%B'),
        month = factor(month, levels = intersect(month.name, month))
      ) |>
      dplyr::left_join(season_key) |>
      dplyr::group_by(Longitude, Latitude, season, year, EPU) |>
      dplyr::summarise(Value = pick_seasonal_mass(Value))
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
      this_year
    )) +
    ecodata::theme_title()

  if (varName == 'stability') {
    p <- p + ggplot2::scale_fill_viridis_c(name = plot_units)
  } else {
    plot_colors <- c(RColorBrewer::brewer.pal(8, 'Paired'), 'grey50')
    p <- p +
      ggplot2::scale_fill_manual(values = plot_colors, name = plot_units) +
      ggplot2::facet_wrap(~season, nrow = 2)
  }

  return(p)
}

attr(plot_water_mass_gridded, "varName") <- c(
  "stability",
  "water_mass"
)
