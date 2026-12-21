#' plot stock status time series
#'
#' Plot time series of stock status
#' @param shadedRegion Numeric vector. Years denoting the shaded region of the plot (most recent 10)
#' @param report Character string. Which SOE report ("MidAtlantic", "NewEngland")
#' @param varName Character string. Which variable to plot ("b_present", "b_historic", "f_present", "f_historic", "b_kobe", "f_kobe")
#' @param plottype Character string. Which plot ("log" = log y-axis, "raw" = untransformed y-axis, "percent" = proportion of stocks meeting target)
#' @param n Numeric scalar. Number of years used (from most recent year) to estimate short term trend . Default = 0 (No trend calculated)
#'
#' @return ggplot object
#' @export
#'
plot_stock_status_timeseries <- function(
  data,
  ## TODO: add n variable to calculate short term trend (default = 0, no trend calculated)
  varName = c(
    "b_bmsy",
    "f_fmsy"
  ),
  plottype = c("timeseries", "percent"),
  report = c("MidAtlantic", "NewEngland"),
  shadedRegion = NULL
) {
  varName <- match.arg(varName)
  plottype <- match.arg(plottype)
  report <- match.arg(report)

  setup <- ecodata::plot_setup(shadedRegion = shadedRegion, report = report)

  ### set variables
  filter_vars <- varName
  juris <- dplyr::case_when(
    report == "MidAtlantic" ~ "MAFMC",
    report == "NewEngland" ~ "NEFMC"
  )
  title_region <- ifelse(
    report == "MidAtlantic",
    "Mid-Atlantic",
    "New England"
  )

  ### wrangle data
  ## temp fix -- pull data before it's integrated from workflows
  source(
    "https://raw.githubusercontent.com/NEFSC/READ_EDAB_SOE_Workflows/refs/heads/feature/i95-format-stock-status/R/create_stock_status_timeseries.R"
  )
  source(
    "https://raw.githubusercontent.com/NEFSC/READ_EDAB_SOE_Workflows/refs/heads/feature/i95-format-stock-status/R/msys_helpers.R"
  )
  stock_status_timeseries <- create_stock_status_timeseries(
    input_path_present_key = "\\\\nefscdata\\EDAB_Resources\\static_workflow_inputs\\msy_conversions_present_reviewed.csv",
    input_path_historic_key = "\\\\nefscdata\\EDAB_Resources\\static_workflow_inputs\\msy_conversions_historic_reviewed.csv"
  )
  plt_dat <- stock_status_timeseries |>
    dplyr::filter(
      Var == varName,
      Var_Group != "historic_perception",
      stringr::str_detect(Jurisdiction, juris),
      !is.na(Value)
    )

  # min x for plotting
  min_x <- min(plt_dat$Time, na.rm = TRUE) < 1970

  ### plot based on plottype
  if (plottype == "timeseries") {
    msy <- ifelse(filter_vars[1] == "b_bmsy", "B/BMSY", "F/FMSY")
    title <- paste(
      title_region,
      "recent assessment timeseries of",
      msy
    )

    ts_dat <- plt_dat |>
      dplyr::filter(stringr::str_detect(Var_Group, "present")) |>
      dplyr::group_by(Time, Var_Group) |>
      dplyr::mutate(n_stocks = dplyr::n()) |>
      dplyr::ungroup()

    plt <- ts_dat |>
      ggplot2::ggplot(ggplot2::aes(
        x = Time,
        y = Value
      )) +
      ggplot2::geom_point() +
      ggplot2::geom_line(ggplot2::aes(group = Var_Stock)) +
      ggplot2::geom_hline(yintercept = 1) +
      viridis::scale_color_viridis() +
      ggplot2::scale_y_continuous(transform = "log10") +
      ggplot2::ggtitle(title) +
      ggplot2::ylab(msy) +
      ggplot2::guides(
        color = ggplot2::guide_colorbar(title = "Number\nof stocks")
      ) +
      ecodata::theme_facet()

    if (stringr::str_detect(varName, "^b_")) {
      plt <- plt +
        ggplot2::geom_hline(yintercept = 0.5, lty = 2)
    }

    # Lower bar plot of stock counts per year/group
    n_dat <- ts_dat |>
      dplyr::distinct(Time, Var_Group, n_stocks)

    plt_n <- n_dat |>
      ggplot2::ggplot(ggplot2::aes(
        x = Time,
        y = n_stocks,
        fill = Var_Group
      )) +
      ggplot2::geom_col(position = "dodge") +
      viridis::scale_fill_viridis(discrete = TRUE) +
      ggplot2::ylab("N stocks") +
      ggplot2::xlab("Time") +
      ggplot2::guides(fill = "none") +
      ecodata::theme_facet()
  }

  if (plottype == "percent") {
    msy <- ifelse(varName == "b_bmsy", "B/BMSY", "F/FMSY")

    title <- paste(
      title_region,
      "proportion of stocks meeting",
      msy,
      "targets"
    )

    plt_dat <- plt_dat |>
      dplyr::mutate(
        over1 = ifelse(Value > 1, 1, 0),
        over0.5 = ifelse(Value > 0.5, 1, 0)
      ) |>
      dplyr::group_by(Time, Var, Var_Group) |>
      dplyr::summarise(
        number_over_1 = sum(over1),
        number_over_0.5 = sum(over0.5),
        n_stocks = dplyr::n(),
        .groups = "drop"
      ) |>
      dplyr::mutate(
        proportion_over_1 = number_over_1 / n_stocks,
        proportion_over_0.5 = number_over_0.5 / n_stocks
      ) |>
      dplyr::filter(n_stocks > 1)

    if (unique(plt_dat$Var) == "b_bmsy") {
      plt <- plt_dat |>
        tidyr::pivot_longer(
          cols = c("proportion_over_1", "proportion_over_0.5")
        ) |>
        dplyr::mutate(
          name = name |>
            stringr::str_replace_all("_", " ") |>
            stringr::str_to_sentence()
        ) |>
        ggplot2::ggplot(ggplot2::aes(
          x = Time,
          y = value,
          color = Var_Group
        )) +
        ggplot2::guides(
          color = ggplot2::guide_legend(title = ggplot2::element_blank())
        ) +
        ggplot2::facet_wrap(~name)
    } else {
      plt <- plt_dat |>
        ggplot2::ggplot(ggplot2::aes(
          x = Time,
          y = 1 - proportion_over_1,
          color = Var_Group
        ))
    }

    plt <- plt +
      ggplot2::geom_point() +
      ggplot2::geom_line() +
      viridis::scale_color_viridis(discrete = TRUE) +
      ggplot2::ylim(c(0, 1)) +
      ggplot2::ylab("Proportion") +
      ggplot2::ggtitle(title) +
      ecodata::theme_facet()

    # Lower bar plot of stock counts per year and Var_Group
    plt_n <- plt_dat |>
      ggplot2::ggplot(ggplot2::aes(
        x = Time,
        y = n_stocks,
        fill = Var_Group
      )) +
      ggplot2::geom_col(position = "dodge") +
      viridis::scale_fill_viridis(discrete = TRUE) +
      ggplot2::ylab("N stocks") +
      ggplot2::xlab("Time") +
      ggplot2::guides(fill = ggplot2::guide_legend(title = NULL)) +
      ecodata::theme_facet()
  }

  # Sync x-axis limits if needed
  if (min_x) {
    plt <- plt + ggplot2::xlim(c(1970, NA))
    plt_n <- plt_n + ggplot2::xlim(c(1970, NA))
  }

  # Remove redundant x-axis text/title on the top plot
  plt <- plt +
    ggplot2::theme(
      axis.title.x = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_blank(),
      axis.ticks.x = ggplot2::element_blank()
    )

  # Combine top and bottom plots using ggpubr::ggarrange
  if (plottype == "percent") {
    combined_plt <- ggpubr::ggarrange(
      plt,
      plt_n,
      ncol = 1,
      heights = c(3, 1),
      align = "v",
      common.legend = TRUE,
      legend = "bottom"
    )
  } else {
    combined_plt <- ggpubr::ggarrange(
      plt,
      plt_n,
      ncol = 1,
      heights = c(3, 1),
      align = "v"
    )
  }

  return(combined_plt)
}

attr(plot_stock_status_timeseries, "report") <- c("NewEngland", "MidAtlantic")
attr(plot_stock_status_timeseries, "plottype") <- c("timeseries", "percent")
attr(plot_stock_status_timeseries, "varName") <- c(
  "b_bmsy",
  'f_fmsy'
)

# ggpubr::ggarrange(
#   plot_stock_status_timeseries(
#     report = 'NewEngland',
#     plottype = 'timeseries',
#     varName = 'b_bmsy'
#   ),
#   plot_stock_status_timeseries(
#     report = 'NewEngland',
#     plottype = 'percent',
#     varName = 'b_bmsy'
#   ),
#   plot_stock_status_timeseries(
#     report = 'NewEngland',
#     plottype = 'timeseries',
#     varName = 'f_fmsy'
#   ),
#   plot_stock_status_timeseries(
#     report = 'NewEngland',
#     plottype = 'percent',
#     varName = 'f_fmsy'
#   )
# )
#
#
# ggpubr::ggarrange(
#   plot_stock_status_timeseries(
#     report = 'MidAtlantic',
#     plottype = 'timeseries',
#     varName = 'b_bmsy'
#   ),
#   plot_stock_status_timeseries(
#     report = 'MidAtlantic',
#     plottype = 'percent',
#     varName = 'b_bmsy'
#   ),
#   plot_stock_status_timeseries(
#     report = 'MidAtlantic',
#     plottype = 'timeseries',
#     varName = 'f_fmsy'
#   ),
#   plot_stock_status_timeseries(
#     report = 'MidAtlantic',
#     plottype = 'percent',
#     varName = 'f_fmsy'
#   )
# )
