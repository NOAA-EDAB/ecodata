#' plot cold_pool_gridded
#'
#' Creates a map of annual cold pool area highlighting a selected or most recent
#' year over the full historical time series.
#'
#' @param shadedRegion Numeric vector. Years denoting the shaded region of the plot (most recent 10)
#' @param report Character string. Which SOE report ("MidAtlantic" only, default)
#' @param varName Character string or numeric. `"current"` (default) highlights the most recent
#'   year; otherwise a specific year (e.g., `2012` or `"2012"`) to highlight.
#'
#' @return ggplot object
#'
#' @export

plot_cold_pool_gridded <- function(
  shadedRegion = NULL,
  report = "MidAtlantic",
  varName = "current"
) {
  # generate plot setup list (same for all plot functions)
  setup <- ecodata::plot_setup(shadedRegion = shadedRegion, report = report)

  target_crs <- sf::st_crs(ecodata::coast)

  data <- ecodata::cold_pool_gridded

  # Determine which year to highlight based on varName
  available_years <- sort(unique(data$Time))

  if (identical(tolower(as.character(varName)), "current")) {
    highlight_year <- max(available_years, na.rm = TRUE)
  } else {
    highlight_year <- suppressWarnings(as.numeric(as.character(varName)))
    if (is.na(highlight_year) || !(highlight_year %in% available_years)) {
      stop(
        sprintf(
          "`varName` must be 'current' or a valid year in %d-%d (got '%s').",
          min(available_years),
          max(available_years),
          as.character(varName)
        ),
        call. = FALSE
      )
    }
  }

  data <- data |>
    dplyr::mutate(highlight = Time == highlight_year)

  # Labels: historical spans full time series (including max year); highlight shows target year
  hist_label <- paste0(
    min(available_years),
    "-",
    max(available_years),
    " Extent"
  )
  curr_label <- paste0(highlight_year, " Extent")

  # 1. Infer regular grid spacing from cell centers
  dx <- min(diff(sort(unique(data$Longitude))))
  dy <- min(diff(sort(unique(data$Latitude))))

  # 2. Snap cell bounds so adjacent edges match cleanly during union
  xmin <- round(data$Longitude - dx / 2, 6)
  xmax <- round(data$Longitude + dx / 2, 6)
  ymin <- round(data$Latitude - dy / 2, 6)
  ymax <- round(data$Latitude + dy / 2, 6)

  # 3. Build closed 5-node polygon rings for each grid cell
  polys <- Map(
    function(x0, x1, y0, y1) {
      sf::st_polygon(list(cbind(
        c(x0, x1, x1, x0, x0),
        c(y0, y0, y1, y1, y0)
      )))
    },
    xmin,
    xmax,
    ymin,
    ymax
  )

  # Temporarily disable s2 inside the enclosing function so planar grid edges dissolve cleanly
  old_s2 <- sf::sf_use_s2()
  on.exit(sf::sf_use_s2(old_s2), add = TRUE)
  suppressMessages(sf::sf_use_s2(FALSE))

  # 4. Dissolve touching cells per year and transform to match ecodata::coast
  yearly_sf <- sf::st_sf(
    data[, c("Time", "highlight"), drop = FALSE],
    geometry = sf::st_sfc(polys, crs = 4326)
  ) |>
    dplyr::group_by(Time, highlight) |>
    dplyr::summarise(.groups = "drop") |>
    sf::st_transform(target_crs)

  # Pad bounding box (in degrees) so surrounding coastline is visible around the Cold Pool
  bbox <- sf::st_bbox(yearly_sf)
  pad <- 1.0

  # 5. Plot full time series footprints, highlighted year on top, and ecodata::coast
  p <- ggplot2::ggplot() +
    ggplot2::geom_sf(
      data = yearly_sf,
      ggplot2::aes(
        group = Time,
        fill = "hist",
        color = "hist"
      ),
      alpha = 0.06,
      linewidth = 0.35
    ) +
    ggplot2::geom_sf(
      data = dplyr::filter(yearly_sf, highlight),
      ggplot2::aes(
        fill = "curr",
        color = "curr"
      ),
      alpha = 0.25,
      linewidth = 1.0
    ) +
    ggplot2::geom_sf(
      data = ecodata::coast,
      fill = "grey85",
      color = "grey40",
      linewidth = 0.3,
      inherit.aes = FALSE
    ) +
    ggplot2::coord_sf(
      crs = target_crs,
      xlim = c(bbox["xmin"] - pad, bbox["xmax"] + pad),
      ylim = c(bbox["ymin"] - pad, bbox["ymax"] + pad),
      expand = FALSE
    ) +
    ggplot2::scale_fill_manual(
      name = NULL,
      breaks = c("hist", "curr"),
      values = c("hist" = "#6baed6", "curr" = "#d94801"),
      labels = c("hist" = hist_label, "curr" = curr_label)
    ) +
    ggplot2::scale_color_manual(
      name = NULL,
      breaks = c("hist", "curr"),
      values = c("hist" = "#3182bd", "curr" = "#a63603"),
      labels = c("hist" = hist_label, "curr" = curr_label)
    ) +
    ecodata::theme_map() +
    ggplot2::ggtitle("Cold Pool Area") +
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
    ecodata::theme_title()

  return(p)
}

attr(plot_cold_pool_gridded, "report") <- "MidAtlantic"
attr(plot_cold_pool_gridded, "varName") <- "current"
