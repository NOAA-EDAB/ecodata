#' plots communities_at_sea dataset. This is a regional indicator
#'
#' @param shadedRegion Numeric vector. Years denoting the shaded region of the plot (most recent 10)
#' @param report Character string. Which SOE report
#' @param varName Character string. Which variable to plot ("n_communities","fisherdays","total_fisherdays","active_ports","diversity_catch","diversity_fisherdays","port_activity_prop","port_activity_count")
#' @param plottype Character string. Which type of plot to use ("region", "state")
#' @param n Numeric scalar. Number of years used (from most recent year) to estimate short term trend . Default = 0 (No trend calculated)
#'
#' @return ggplot object
#'
#'
#' @export
#'

plot_communities_at_sea <- function(
  shadedRegion = NULL,
  report = "MidAtlantic",
  plottype = 'region',
  varName = "n_communities",
  n = 0
) {
  # generate plot setup list (same for all plot functions)
  setup <- ecodata::plot_setup(shadedRegion = shadedRegion, report = report)

  # which report? this may be bypassed for some figures
  if (report == "MidAtlantic") {
    filterEPUs <- c("MAB")
  } else {
    filterEPUs <- c("NE")
  }

  if (varName == 'n_communities') {
    filtervar <- 'n_communities'
    var <- 'number of communities'
  } else if (varName == 'fisherdays') {
    filtervar <- c('mean_fisherdays')
    var <- 'mean fisher days'
  } else if (varName == 'total_fisherdays') {
    filtervar <- c('total_fisherdays', 'se_total_fisherdays')
    var <- 'total fisher days'
  } else if (varName == 'diversity_catch') {
    filtervar <- 'diversity_catch'
    var <- 'catch diversity'
  } else if (varName == 'active_ports') {
    filtervar <- 'active_ports'
    var <- 'active port count'
  } else if (varName == 'diversity_fisherdays') {
    filtervar <- 'diversity_fisherdays'
    var <- 'fisherday diversity'
  } else if (varName == 'port_activity_prop') {
    filtervar <- 'port_activity_prop'
    var <- 'proportion of port activity'
  } else if (varName == 'port_activity_count') {
    filtervar <- 'port_activity_count'
    var <- 'count of port activity'
  }

  plot.title <- paste0(setup$region, ': ', stringr::str_to_title(var))
  # optional code to wrangle ecodata object prior to plotting

  fix <- ecodata::communities_at_sea |>
    dplyr::filter(Var %in% filtervar & EPU %in% filterEPUs) |>
    dplyr::arrange(Time)

  if (plottype == 'region') {
    fix <- fix |>
      dplyr::filter(State == 'all')
  } else {
    if (varName != 'active_ports') {
      fix <- fix |>
        dplyr::filter(State != 'all')
    }

    if (
      !(varName %in%
        c('diversity_catch', 'diversity_fisherdays', 'active_ports'))
    ) {
      fix <- fix |> dplyr::filter(Var.Group != 'all')
    }
  }

  if (!(varName %in% c('port_activity_prop', 'port_activity_count'))) {
    fix <- fix |>
      dplyr::group_by(EPU, Var, State, Var.Group) |>
      tidyr::complete(Time = seq(min(Time), max(Time), by = 1)) |>
      dplyr::ungroup()
  }

  if (
    varName %in%
      c('fisherdays', 'total_fisherdays', 'n_communities', 'active_ports')
  ) {
    if (plottype == 'region' | varName == 'active_ports') {
      if (varName == 'active_ports') {
        message(
          "Active ports is only available as a regional plot. State level plots are not available."
        )
      }
      p <- ggplot2::ggplot(data = fix, ggplot2::aes(x = Time, y = Value))
    } else {
      p <- ggplot2::ggplot(
        data = fix,
        ggplot2::aes(x = Time, y = Value, color = State)
      )
    }
    p <- p +
      ggplot2::facet_wrap(~Var.Group, scale = 'free_y') +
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
      ggplot2::ggtitle(plot.title) +
      ggplot2::ylab(var) +
      ggplot2::xlab(ggplot2::element_blank()) +
      ecodata::geom_gls() +
      ecodata::geom_lm(n = n) +
      ecodata::theme_ts() +
      ecodata::theme_title() +
      ggplot2::scale_color_discrete(labels = toupper)
  } else if (varName %in% c('diversity_catch', 'diversity_fisherdays')) {
    if (plottype == 'region') {
      p <- ggplot2::ggplot(data = fix, ggplot2::aes(x = Time, y = Value))
    } else {
      p <- ggplot2::ggplot(
        data = fix,
        ggplot2::aes(x = Time, y = Value, color = State)
      )
    }

    p <- p +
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
      ggplot2::ggtitle(plot.title) +
      ggplot2::ylab(var) +
      ggplot2::xlab(ggplot2::element_blank()) +
      ecodata::geom_gls() +
      ecodata::geom_lm(n = n) +
      ecodata::theme_ts() +
      ecodata::theme_title() +
      ggplot2::scale_color_discrete(labels = toupper)
  } else if (varName %in% c('port_activity_prop', 'port_activity_count')) {
    p <- ggplot2::ggplot(
      data = fix,
      ggplot2::aes(x = Var.Group, y = Value, fill = Var.Answer)
    ) +
      ggplot2::geom_bar(stat = 'identity', position = 'stack')

    if (plottype == 'state') {
      p <- p +
        ggplot2::facet_wrap(~State, ncol = 2)
    }
    p <- p +
      ggplot2::ggtitle(plot.title) +
      ggplot2::ylab(var) +
      ggplot2::xlab(ggplot2::element_blank()) +
      ecodata::theme_ts() +
      ecodata::theme_title() +
      ggplot2::theme(axis.text = ggplot2::element_text(angle = 45, hjust = 1)) +
      ggplot2::guides(fill = ggplot2::guide_legend(ncol = 2, byrow = T))
  }

  return(p)
}


attr(plot_communities_at_sea, "report") <- c("MidAtlantic", "NewEngland")
attr(plot_communities_at_sea, "varName") <- c(
  "n_communities",
  "fisherdays",
  "total_fisherdays",
  "active_ports",
  "diversity_catch",
  "diversity_fisherdays",
  "port_activity_prop",
  "port_activity_count"
)
attr(plot_communities_at_sea, "plottype") <- c("region", "state")
