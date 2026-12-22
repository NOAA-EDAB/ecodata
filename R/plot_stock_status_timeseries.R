#' Plot stock status time series and stock counts
#'
#' Creates time series or proportion plots of fishery stock status relative to
#' management reference points (\eqn{B/B_{MSY}} or \eqn{F/F_{MSY}}) for
#' Mid-Atlantic (MAFMC) or New England (NEFMC) managed stocks, along with an
#' optional lower bar plot showing the number of stocks included each year by
#' group.
#'
#' @param varName Character string specifying the stock status metric to plot.
#'   Options are \code{"b_bmsy"} (default; biomass relative to \eqn{B_{MSY}}) or
#'   \code{"f_fmsy"} (fishing mortality relative to \eqn{F_{MSY}}).
#' @param plottype Character string specifying the plot layout and content to
#'   return:
#'   \describe{
#'     \item{\code{"timeseries"}}{Combined plot of log10-scaled stock status
#'       values over time with a lower bar plot of stock counts (default).}
#'     \item{\code{"timeseries_values"}}{Standalone time series plot of stock
#'       status values.}
#'     \item{\code{"timeseries_nstocks"}}{Standalone bar plot of the number of
#'       stocks per year and group for the time series view.}
#'     \item{\code{"percent"}}{Combined plot of the proportion of stocks
#'       meeting target thresholds over time with a lower bar plot of stock
#'       counts.}
#'     \item{\code{"percent_values"}}{Standalone plot of the proportion of
#'       stocks meeting target thresholds.}
#'     \item{\code{"percent_nstocks"}}{Standalone bar plot of the number of
#'       stocks per year and group for the proportion view.}
#'   }
#' @param report Character string specifying the region/report to filter for.
#'   Options are \code{"MidAtlantic"} (default; maps to MAFMC) or
#'   \code{"NewEngland"} (maps to NEFMC).
#' @param shadedRegion Optional numeric vector of length 2 passed to
#'   \code{ecodata::plot_setup()} to define a shaded time region on the plot.
#'   Default is \code{NULL}.
#'
#' @return A \code{ggplot} object when \code{plottype} is one of
#'   \code{"timeseries_values"}, \code{"timeseries_nstocks"},
#'   \code{"percent_values"}, or \code{"percent_nstocks"}; or a
#'   \code{ggarrange} object (via \code{ggpubr::ggarrange()}) when
#'   \code{plottype} is \code{"timeseries"} or \code{"percent"}.
#'
#' @importFrom dplyr case_when distinct filter group_by mutate n summarise
#'   ungroup
#' @importFrom ecodata plot_setup theme_facet
#' @importFrom ggplot2 aes element_blank geom_col geom_hline geom_line
#'   geom_point ggplot ggtitle guide_colorbar guide_legend guides scale_y_continuous
#'   theme xlab xlim ylab ylim
#' @importFrom ggpubr ggarrange
#' @importFrom stringr str_detect str_replace str_replace_all str_starts
#'   str_to_lower str_to_sentence
#' @importFrom tidyr pivot_longer
#' @importFrom viridis scale_color_viridis scale_fill_viridis
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Combined B/BMSY time series and stock count plot for the Mid-Atlantic
#' plot_stock_status_timeseries(
#'   varName = "b_bmsy",
#'   plottype = "timeseries",
#'   report = "MidAtlantic"
#' )
#'
#' # Standalone bar plot of stock counts for the New England F/FMSY percent view
#' plot_stock_status_timeseries(
#'   varName = "f_fmsy",
#'   plottype = "percent_nstocks",
#'   report = "NewEngland"
#' )
#' }
#'
plot_stock_status_timeseries <- function(
  ## TODO: add n variable to calculate short term trend (default = 0, no trend calculated)
  varName = c(
    "b_bmsy",
    "f_fmsy"
  ),
  plottype = c(
    "timeseries",
    "timeseries_values",
    "timeseries_nstocks",
    "percent",
    "percent_values",
    "percent_nstocks"
  ),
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

  ### plot based on base plottype
  if (stringr::str_starts(plottype, "timeseries")) {
    msy <- ifelse(filter_vars[1] == "b_bmsy", "B/BMSY", "F/FMSY")
    title <- paste(
      title_region,
      unique(plt_dat$Var_Group) |>
        stringr::str_replace_all("_", " ") |>
        stringr::str_to_lower(),
      "of",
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

  if (stringr::str_starts(plottype, "percent")) {
    msy <- ifelse(varName == "b_bmsy", "B/BMSY", "F/FMSY")

    title <- paste(
      title_region,
      unique(plt_dat$Var_Group) |>
        stringr::str_replace_all("_", " ") |>
        stringr::str_to_lower() |>
        stringr::str_replace("timeseries", "proportion"),
      "of stocks meeting",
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

  ### return requested plot
  if (plottype %in% c("timeseries_values", "percent_values")) {
    return(plt)
  }

  if (plottype %in% c("timeseries_nstocks", "percent_nstocks")) {
    return(plt_n + ggplot2::ggtitle(paste0(title, ": number of stocks")))
  }

  # Remove redundant x-axis text/title on the top plot only when combining
  plt <- plt +
    ggplot2::theme(
      axis.title.x = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_blank(),
      axis.ticks.x = ggplot2::element_blank()
    )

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
