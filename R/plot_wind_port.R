#' Plot Port Revenue Percentages from Offshore Wind Lease Areas
#'
#' @description
#' `plot_wind_port()` generates a multi-series `ggplot2` line and point chart
#' displaying the annual percentage of commercial fishing port revenue derived
#' from offshore wind lease areas, stratified by region, lease activity status,
#' and regional management view.
#'
#' @details
#' Depending on `plottype`, the function subsets and formats the input data as follows:
#' \itemize{
#'   \item **`"standard"`**: Filters for the specified `region` and lease category,
#'         selects the top 10 ports ranked by highest single-year revenue percentage,
#'         and generates a region-specific title.
#'   \item **`"opposite_region"`**: Filters for landings flagged as originating from
#'         species managed by the opposite region (`Var_Opp == TRUE`) within the
#'         selected lease category, displaying all matching ports.
#' }
#' Port labels formatted as `"CITY, ST"` are automatically converted to title case
#' (e.g., `"New Bedford, MA"`) in the legend. **Note that plot labels may not
#' render properly in the RStudio graphical interface. Save plots and view outside of Rstudio.**
#' @param report Character string specifying the target region when `plottype = "standard"`.
#'   Must be one of `"MidAtlantic"` (default) or `"NewEngland"`.
#' @param varName Character string specifying the wind lease status filter. Must be one of ("active", "no_turbines", "all")
#' @param plottype Character string specifying the analytical view. Must be one of
#'   `"standard"` (default; top 10 ports within `region`) or `"opposite_region"`
#'   (all ports landing species managed by the opposite region).
#' @param n Numeric scalar. Number of years used (from most recent year) to estimate short term trend . Default = 0 (No trend calculated)

#'
#' @return A `ggplot` object depicting annual percentage of port revenue by port.
#'
#' @importFrom dplyr case_when filter full_join arrange pull
#' @importFrom ggplot2 ggplot aes geom_line geom_point geom_path ylab xlab
#'   scale_color_discrete ggtitle theme element_blank element_line element_rect
#'   element_text guides guide_legend
#' @importFrom stringr str_to_lower
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Plot top 10 Mid-Atlantic ports for active wind leases
#' plot_wind_port(
#'   report = "MidAtlantic",
#'   varName = "active",
#'   plottype = "standard"
#' )
#'
#' # Plot ports landing opposite-region managed species across all leases
#' plot_wind_port(
#'   varName = "all",
#'   plottype = "opposite_region"
#' )
#' }
plot_wind_port <- function(
  report = c("MidAtlantic", "NewEngland"),
  varName = c("active", "no_turbines", "all"),
  plottype = c("standard", "opposite_region"),
  n = 0
) {
  report <- match.arg(report)
  varName <- match.arg(varName)
  plottype <- match.arg(plottype)

  data <- ecodata::wind_port

  lease_cat <- dplyr::case_when(
    varName == "active" ~ "Leases, construction in progress or complete",
    varName == "no_turbines" ~ "Leases, construction not in progress",
    varName == "all" ~ "All leases"
  )

  # Avoid column/variable name collision inside dplyr::filter()
  region_name <- dplyr::case_when(
    report == "NewEngland" ~ "NE",
    report == "MidAtlantic" ~ "MAB"
  )

  if (plottype == "standard") {
    plt_dat <- data |>
      dplyr::filter(
        EPU == region_name,
        Var_Lease == lease_cat
      )
  } else if (plottype == "opposite_region") {
    plt_dat <- data |>
      dplyr::filter(
        Var_Opp == TRUE,
        Var_Lease == lease_cat
      )
  }

  ## add symbols for gent/demographics
  ## this has to be done before 0 padding
  plt_dat <- plt_dat |>
    dplyr::mutate(
      Var = ifelse(
        Var_Gent,
        paste(Var, "*"),
        Var
      )
    ) |>
    dplyr::mutate(
      Var = ifelse(
        Var_Demo,
        paste(Var, "+"),
        Var
      )
    ) |>
    # Pad missing Time x Var combinations with NAs for plotting
    tidyr::complete(
      Time = tidyr::full_seq(Time, period = 1),
      Var,
      fill = list(Value = NA)
    )

  # pad0 <- expand.grid(
  #   Time = unique(plt_dat$Time),
  #   Var = unique(plt_dat$Var)
  # )
  #
  # plt_dat <- plt_dat |>
  #   dplyr::full_join(pad0, by = c("Time", "Var")) |>
  #   dplyr::arrange(Time)

  ordered_ports <- plt_dat |>
    dplyr::arrange(-Value) |>
    dplyr::pull(Var) |>
    unique()

  # For standard plot, restrict to top 10 ports
  if (plottype == "standard") {
    plt_dat <- plt_dat |>
      dplyr::filter(Var %in% ordered_ports[1:10])

    new_reg <- ifelse(report == "MidAtlantic", "Mid-Atlantic", "New England")

    title <- paste(
      new_reg,
      "top 10 ports with revenue from",
      stringr::str_to_lower(lease_cat) |>
        stringr::str_replace(", ", " with ")
    )
  } else if (plottype == "opposite_region") {
    title <- paste(
      "Ports landing species managed by the opposite region in",
      stringr::str_to_lower(lease_cat) |>
        stringr::str_replace(", ", " with ")
    )
  }

  gent <- nrow(plt_dat |> dplyr::filter(Var_Gent)) > 0
  demo <- nrow(plt_dat |> dplyr::filter(Var_Demo)) > 0

  cap <- dplyr::case_when(
    gent & !demo ~ "* Med-High to High Gentrification",
    demo & !gent ~ "+ Med-High to High Demographics",
    gent & demo ~
      "* Med-High to High Gentrification + Med-High to High Demographics",
    TRUE ~ NA
  )

  ## get colors (too many for using palette directly)
  n_colors <- length(unique(plt_dat$Var))
  expanded_pal <- grDevices::colorRampPalette(RColorBrewer::brewer.pal(
    12,
    "Paired"
  ))(n_colors)

  plt <- plt_dat |>

    ## plot
    ggplot2::ggplot(ggplot2::aes(
      x = Time,
      y = Value,
      color = Var
    )) +
    ggplot2::geom_line() +
    ggplot2::geom_point(size = 3) +
    ggplot2::geom_path(linewidth = 0.2) +
    ## TODO: these are both erroring
    # ecodata::geom_gls() +
    # ecodata::geom_lm(n = n) +
    ggplot2::ylab("Proportion of port revenue") +
    ggplot2::xlab("Year") +
    ggplot2::scale_color_manual(
      labels = ~ gsub(
        "\\b([A-Z])([A-Z]+)(?=.*,)",
        "\\U\\1\\L\\2",
        .x,
        perl = TRUE
      ),
      values = expanded_pal
    ) +
    ggplot2::ggtitle(title) +
    ggplot2::theme(
      legend.position = "bottom",
      legend.box = "horizontal",
      legend.text = ggplot2::element_text(size = 12),
      panel.grid.major = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_line(
        color = "#8ccde3",
        linewidth = 0.2,
        linetype = 2
      ),
      panel.background = ggplot2::element_blank(),
      panel.border = ggplot2::element_rect(
        colour = "black",
        fill = NA,
        linewidth = 0.75
      ),
      plot.title = ggplot2::element_text(size = 12),
      axis.title.y = ggplot2::element_text(size = 12),
      axis.text = ggplot2::element_text(size = 10),
      axis.title.x = ggplot2::element_blank()
    ) +
    ggplot2::guides(color = ggplot2::guide_legend(ncol = 3, title = NULL)) +
    ggplot2::labs(caption = cap)

  return(plt)
}

attr(plot_wind_port, "report") <- c("MidAtlantic", "NewEngland")
attr(plot_wind_port, "varName") <- c("active", "no_turbines", "all")
attr(plot_wind_port, "plottype") <- c("standard", "opposite_region")
