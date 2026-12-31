#' plot port activity
#'
#' plots port activity dataset by EPU
#'
#' @param shadedRegion Numeric vector. Years denoting the shaded region of the plot (most recent 10)
#' @param report Character string. Which SOE report ("MidAtlantic", "NewEngland")
#' @param varName Character string. Which variable to plot ("all","overall","permit","transaction", "volume").
#' @param n Numeric scalar. Number of years used (from most recent year) to estimate short term trend . Default = 0 (No trend calculated)
#' @param plottype Character string. Shows the top 9 ports ranked by input ('overall','permit','transaction','volume')
#'
#' @return ggplot object
#'
#'
#' @export
#'

plot_port_activity <- function(
  shadedRegion = NULL,
  report = "MidAtlantic",
  n = 0,
  plottype = 'overall',
  varName = 'all'
) {
  # generate plot setup list (same for all plot functions)
  setup <- ecodata::plot_setup(shadedRegion = shadedRegion, report = report)

  # which report? this may be bypassed for some figures
  if (report == "MidAtlantic") {
    filterEPUs <- c("MAB")
    plot.title <- 'Mid-Atlantic Port Activity'
  } else {
    filterEPUs <- setup$region_abbr
    plot.title <- 'New England Port Activity'
  }

  if (varName == 'overall') {
    filtervars <- 'port_overall_score'
    plot.cols <- 'black'
    plot.title <- paste0(plot.title, ': Overall Score')
  } else if (varName == 'permit') {
    filtervars <- 'port_permit_score'
    plot.cols <- 'black'
    plot.title <- paste0(plot.title, ': Permit Score')
  } else if (varName == 'transaction') {
    filtervars <- 'port_transaction_score'
    plot.cols <- 'black'
    plot.title <- paste0(plot.title, ': Transaction Score')
  } else if (varName == 'volume') {
    filtervars <- 'port_volume_score'
    plot.cols <- 'black'
    plot.title <- paste0(plot.title, ': Volume Score')
  } else if (varName == 'all') {
    filtervars <- c(
      'port_overall_score',
      'port_permit_score',
      'port_transaction_score',
      'port_volume_score'
    )
    plot.cols <- RColorBrewer::brewer.pal(4, 'Set1')
  } else {
    stop(
      "plottype must be one of 'all',overall', 'permit', 'transaction', or 'volume'"
    )
  }

  if (plottype == 'overall') {
    rankvar <- 'port_overall_score'
  } else if (plottype == 'permit') {
    rankvar <- 'port_permit_score'
  } else if (plottype == 'transaction') {
    rankvar <- 'port_transaction_score'
  } else if (plottype == 'volume') {
    rankvar <- 'port_volume_score'
  } else {
    stop("plottype must be one of 'overall', 'permit', or 'transaction'")
  }

  data <- ecodata::port_activity |>
    dplyr::filter(EPU %in% filterEPUs)

  data.rank <- data |>
    dplyr::filter(Var == rankvar & Time == max(Time, na.rm = T)) |>
    dplyr::mutate(
      Value_rank = rank(-Value, ties.method = 'min'),
      is.top = ifelse(Value_rank <= 9, TRUE, FALSE)
    ) |>
    dplyr::select(City, State, is.top)

  fix <- data |>
    dplyr::left_join(data.rank) |>
    dplyr::mutate(is.top = ifelse(is.na(is.top), FALSE, is.top)) |>
    dplyr::filter(is.top) |>
    dplyr::filter(Var %in% filtervars) |>
    tidyr::unite(Port_name, c('City', 'State'), sep = ', ') |>
    dplyr::group_by(EPU, Port_name, Var) |>
    dplyr::mutate(hline = mean(Value, na.rm = T))

  #make plot

  p <- ggplot2::ggplot(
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
    ggplot2::geom_line() +
    ggplot2::geom_point() +
    ggplot2::geom_hline(
      ggplot2::aes(yintercept = hline, color = Var),
      linewidth = setup$hline.size,
      alpha = setup$hline.alpha,
      linetype = setup$hline.lty
    ) +
    ggplot2::facet_wrap(~Port_name) +
    ecodata::geom_lm(n = n) +
    ggplot2::ggtitle(plot.title) +
    ecodata::theme_ts() +
    ecodata::theme_title() +
    ggplot2::ylab(NULL)

  p <- suppressMessages(
    p +
      ggplot2::scale_color_manual(
        values = plot.cols,
        labels = ecodata:::format_legend_labels
      )
  )
  if (varName != 'all') {
    p <- p +
      ggplot2::guides(color = 'none')
  }
  return(p)
}

attr(plot_port_activity, "report") <- c("MidAtlantic", "NewEngland")
attr(plot_port_activity, "varName") <- c(
  'all',
  'overall',
  'permit',
  'transaction',
  'volume'
)
