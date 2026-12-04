## plotting functions ----

plot_stock_status_timeseries <- function(
  data,
  ##TODO: add option for time series of kobe plot data
  varName = c("b_present", "b_historic", "f_present", "f_historic"),
  plottype = c("log", "raw", "percent"),
  region = c("MidAtlantic", "NewEngland")
) {
  ### set variables
  filter_vars <- dplyr::case_when(
    varName == "b_present" ~ c("b_bmsy", "present_perception"),
    varName == "b_historic" ~ c("b_bmsy", "historic_perception"),
    varName == "f_present" ~ c("f_fmsy", "present_perception"),
    varName == "f_historic" ~ c("f_fmsy", "historic_perception")
  )
  juris <- dplyr::case_when(
    region == "MidAtlantic" ~ "MAFMC",
    region == "NewEngland" ~ "NEFMC"
  )
  title_region <- ifelse(
    region == "MidAtlantic",
    "Mid-Atlantic",
    "New England"
  )

  ### wrangle data
  plt_dat <- data |>
    dplyr::filter(
      Var == filter_vars[1],
      Var.Group == filter_vars[2],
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
      unique(plt_dat$Var.Group) |>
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
      unique(plt_dat$Var.Group) |>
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

## Mid

# params <- expand.grid(
#   plottype = c("log", "percent"),
#   varName = c("b_present", "b_historic", "f_present", "f_historic"),
#   region = c("MidAtlantic", "NewEngland")
# )
#
# dat <- create_stock_status_timeseries()
# plts_out <- list()
# purrr::pwalk(
#   .l = params,
#   .f = function(region, varName, plottype) {
#     plt <- plot_stock_status_timeseries(
#       data = dat,
#       region = region,
#       varName = varName,
#       plottype = plottype
#     )
#     plts_out <<- append(plts_out, list(plt))
#   }
# )
#
# ggpubr::ggarrange(plotlist = plts_out, ncol = 4, nrow = 4)
#
# plot_stock_status_timeseries(
#   data = stock_status_timeseries,
#   region = "MidAtlantic",
#   varName = "b_present",
#   plottype = "log"
# )
#
# plot_stock_status_timeseries(
#   data = stock_status_timeseries,
#   region = "MidAtlantic",
#   varName = "b_historic",
#   plottype = "log"
# )
#
# plot_stock_status_timeseries(
#   data = stock_status_timeseries,
#   region = "MidAtlantic",
#   varName = "b_present",
#   plottype = "percent"
# )
#
# plot_stock_status_timeseries(
#   data = stock_status_timeseries,
#   region = "MidAtlantic",
#   varName = "b_historic",
#   plottype = "percent"
# )
#
# plot_stock_status_timeseries(
#   data = stock_status_timeseries,
#   region = "MidAtlantic",
#   varName = "f_present",
#   plottype = "log"
# )
#
# plot_stock_status_timeseries(
#   data = stock_status_timeseries,
#   region = "MidAtlantic",
#   varName = "f_historic",
#   plottype = "log"
# )
#
# plot_stock_status_timeseries(
#   data = stock_status_timeseries,
#   region = "MidAtlantic",
#   varName = "f_present",
#   plottype = "percent"
# )
#
# plot_stock_status_timeseries(
#   data = stock_status_timeseries,
#   region = "MidAtlantic",
#   varName = "f_historic",
#   plottype = "percent"
# )
