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
  ## TODO: add option for time series of kobe plot data
  ## TODO: add n variable to calculate short term trend (default = 0, no trend calculated)
  varName = c("b_present", "b_historic", "f_present", "f_historic"),
  plottype = c("log", "raw", "percent"),
  report = c("MidAtlantic", "NewEngland"),
  shadedRegion = NULL
) {
  setup <- ecodata::plot_setup(shadedRegion = shadedRegion, report = report)

  ### set variables
  filter_vars <- dplyr::case_when(
    varName == "b_present" ~ c("b_bmsy", "present_perception"),
    varName == "b_historic" ~ c("b_bmsy", "historic_perception"),
    varName == "f_present" ~ c("f_fmsy", "present_perception"),
    varName == "f_historic" ~ c("f_fmsy", "historic_perception"),
    varName == "b_kobe" ~ c("b_bmsy", "kobe_plot_timeseries"),
    varName == "f_kobe" ~ c("f_fmsy", "kobe_plot_timeseries")
  )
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
      Var == filter_vars[1],
      Var_Group == filter_vars[2],
      stringr::str_detect(Jurisdiction, juris)
    )

  if (plottype == "log") {
    plt_dat <- plt_dat |>
      dplyr::mutate(Value = log10(Value))
  }

  ### plot based on plottype
  if (plottype == "log" | plottype == "raw") {
    msy <- paste0(
      ifelse(filter_vars[1] == "b_bmsy", "B/BMSY", "F/FMSY"),
      paste0(" (", plottype, " scale)")
    )
    title <- paste(
      title_region,
      unique(plt_dat$Var_Group) |>
        stringr::str_replace_all("_", " ") |>
        stringr::str_to_lower(),
      "of",
      msy
    )

    plt <- plt_dat |>
      dplyr::filter(!is.na(Value)) |>
      dplyr::group_by(Time) |>
      dplyr::mutate(n_stocks = dplyr::n()) |>
      ggplot2::ggplot(ggplot2::aes(
        x = Time,
        y = Value,
        color = n_stocks
      )) +
      ggplot2::geom_point() +
      ggplot2::geom_hline(yintercept = 0) +
      viridis::scale_color_viridis() +
      ggplot2::xlim(c(1970, NA)) +
      ggplot2::ggtitle(title) +
      ggplot2::ylab(msy) +
      ggplot2::guides(
        color = ggplot2::guide_colorbar(title = "Number\nof stocks")
      ) +
      ecodata::theme_facet()
  }

  if (plottype == "percent") {
    msy <- ifelse(filter_vars[1] == "b_bmsy", "B/BMSY", "F/FMSY")

    title <- paste(
      title_region,
      unique(plt_dat$Var_Group) |>
        stringr::str_replace_all("_", " ") |>
        stringr::str_to_lower(),
      "of stocks meeting",
      msy,
      "targets"
    )

    plt_dat <- plt_dat |>
      dplyr::filter(!is.na(Value)) |>
      dplyr::mutate(
        over1 = ifelse(Value > 1, 1, 0),
        over0.5 = ifelse(Value > 0.5, 1, 0)
      ) |>
      dplyr::group_by(Time, Var) |>
      dplyr::summarise(
        number_over_1 = sum(over1),
        number_over_0.5 = sum(over0.5),
        n_stocks = dplyr::n()
      ) |>
      dplyr::mutate(
        proportion_over_1 = number_over_1 / n_stocks,
        proportion_over_0.5 = number_over_0.5 / n_stocks
      )

    if (plt_dat$Var[1] == "b_bmsy") {
      plt <- plt_dat |>
        tidyr::pivot_longer(
          cols = c("proportion_over_1", "proportion_over_0.5")
        ) |>
        ggplot2::ggplot(ggplot2::aes(
          x = Time,
          y = value,
          color = name |>
            stringr::str_replace_all("_", " ") |>
            stringr::str_to_sentence()
        )) +
        ggplot2::guides(
          color = ggplot2::guide_legend(title = ggplot2::element_blank())
        )
    } else {
      plt <- plt_dat |>
        ggplot2::ggplot(ggplot2::aes(
          x = Time,
          y = 1 - proportion_over_1,
          color = Var
        )) +
        ggplot2::theme(legend.position = "none")
    }

    plt <- plt +
      ggplot2::geom_point() +
      ggplot2::geom_line() +
      viridis::scale_color_viridis(discrete = TRUE) +
      ggplot2::xlim(c(1970, NA)) +
      ggplot2::ylim(c(0, 1)) +
      ggplot2::ylab("Proportion") +
      ggplot2::ggtitle(title) +
      ecodata::theme_facet()
  }

  return(plt)
}

attr(plot_stock_status_timeseries, "report") <- c("NewEngland", "MidAtlantic")
attr(plot_stock_status_timeseries, "plottype") <- c("log", "raw", "percent")
attr(plot_stock_status_timeseries, "varName") <- c(
  "b_present",
  "b_historic",
  "f_present",
  "f_historic",
  "b_kobe",
  "f_kobe"
)
