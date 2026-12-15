#' plot zooplankton_energy
#'
#' Plot time series of GOM zooplankton energy content. Plot options include "monthly" and "year" (median monthly energy content). The "year" plot shows quartiles and mean values over all years.
#'
#' @param shadedRegion Numeric vector. Years denoting the shaded region of the plot (most recent 10)
#' @param report Character string. Which SOE report ("MidAtlantic", "NewEngland")
#' @param plottype Character string. Which plot ("monthly", "year")
#' @param n Numeric scalar. Number of years used (from most recent year) to estimate short term trend . Default = 0 (No trend calculated)
#'
#' @return ggplot object
#' @export
#'

plot_zooplankton_energy <- function(
  report = "NewEngland",
  plottype = "monthly",
  n = 0,
  shadedRegion = NULL
) {
  if (report != "NewEngland") {
    stop(
      "This indicator is only available for the Gulf of Maine EPU in the New England State of the Ecosystem Report."
    )
  }
  # setup <- ecodata::plot_setup(shadedRegion = NULL, report = "NewEngland")
  setup <- ecodata::plot_setup(shadedRegion = shadedRegion, report = report)

  ## data wrangling
  dat <- ecodata::zooplankton_energy |>
    dplyr::mutate(
      month = lubridate::month(Time),
      month_name = month.abb[lubridate::month(Time)],
      year = lubridate::year(Time)
    ) |>
    dplyr::select(-Units) |>
    tidyr::pivot_wider(names_from = Var, values_from = Value)

  if (plottype == "monthly") {
    dat$month_name <- factor(dat$month_name, levels = month.abb)

    month_means <- dat |>
      dplyr::group_by(month_name) |>
      dplyr::summarise(
        mean_e = mean(mean_energy, na.rm = TRUE),
        .groups = "drop"
      )

    plt <- dat |>
      ggplot2::ggplot(ggplot2::aes(year, mean_energy / 1000)) +
      ggplot2::geom_line(linewidth = 0.4) +
      ggplot2::geom_hline(
        data = month_means,
        ggplot2::aes(yintercept = mean_e / 1000),
        linewidth = setup$hline.size,
        alpha = setup$hline.alpha,
        linetype = setup$hline.lty
      ) +
      ecodata::geom_gls() +
      ecodata::geom_lm(n = n) +
      ggplot2::facet_wrap(~month_name, nrow = 1) +
      ggplot2::scale_x_continuous(n.breaks = 3) +
      ggplot2::scale_y_continuous(transform = "log10") +
      ggplot2::labs(x = "Year", y = expression(Energy ~ (kJ / 100 ~ m^3))) +
      ecodata::theme_ts() +
      ggplot2::theme(
        panel.grid = ggplot2::element_blank(),
        strip.background = ggplot2::element_blank(),
        axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
      ) +
      ggplot2::ggtitle("GOM Zooplankton Energy Content")
  }

  if (plottype == "year") {
    season <- dat |>
      dplyr::group_by(month) |>
      dplyr::summarise(
        mean_e = mean(mean_energy, na.rm = TRUE),
        sd_e = sd(mean_energy, na.rm = TRUE),
        med_e = median(mean_energy, na.rm = TRUE),
        q1 = quantile(mean_energy, 0.25, na.rm = TRUE),
        q3 = quantile(mean_energy, 0.75, na.rm = TRUE),
        .groups = "drop"
      )

    plt <- season |>
      ggplot2::ggplot(ggplot2::aes(month, med_e / 1000)) +
      ggplot2::geom_ribbon(
        ggplot2::aes(ymin = q1 / 1000, ymax = q3 / 1000),
        alpha = 0.25,
        fill = "#1C7293"
      ) +
      ggplot2::geom_line(colour = "#0A2540", linewidth = 0.7) +
      ggplot2::geom_point(colour = "#0A2540") +
      ggplot2::geom_line(
        ggplot2::aes(y = mean_e / 1000),
        linetype = "dashed",
        colour = "#B5651D"
      ) +
      ggplot2::scale_y_continuous(transform = "log10") +
      ggplot2::scale_x_continuous(breaks = 1:12, labels = month.abb) +
      ggplot2::labs(
        x = NULL,
        y = expression(Energy ~ (kJ / 100 ~ m^3))
      ) +
      ecodata::theme_ts() +
      ggplot2::theme(
        panel.grid.minor.x = ggplot2::element_line(color = "gray80"),
        panel.grid.major.y = ggplot2::element_line(color = "gray80")
      ) +
      ggplot2::ggtitle(
        "GOM Zooplankton Median Monthly Energy Content"
      )
  }
  return(plt)
}

attr(plot_zooplankton_energy, "report") <- c("NewEngland")
attr(plot_zooplankton_energy, "plottype") <- c("monthly", "year")
