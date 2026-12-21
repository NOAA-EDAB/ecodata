#' plot zooplankton_energy
#'
#' Plot time series of GOM zooplankton energy content. Plot options include "monthly" and "year" (median monthly energy content). The "year" plot shows quartiles and mean values over all years.
#'
#' @param shadedRegion Numeric vector. Years denoting the shaded region of the plot (most recent 10)
#' @param report Character string. Which SOE report ("MidAtlantic", "NewEngland")
#' @param plottype Character string. Which plot ("monthly", "year", "spaghetti", "seasonal")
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

  ## for annual/spaghetti
  season <- dat |>
    dplyr::group_by(month) |>
    dplyr::summarise(
      mean_e = mean(mean_energy, na.rm = TRUE),
      sd_e = sd(mean_energy, na.rm = TRUE),
      med_e = median(mean_energy, na.rm = TRUE),
      q1 = quantile(mean_energy, 0.25, na.rm = TRUE),
      q3 = quantile(mean_energy, 0.75, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(group = "long-term")

  this_year <- max(dat$year, na.rm = TRUE)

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

  if (plottype == "seasonal") {
    season_dat <- dat |>
      dplyr::mutate(
        season = dplyr::case_when(
          month %in% 1:3 ~ "Winter",
          month %in% 4:6 ~ "Spring",
          month %in% 7:9 ~ "Summer",
          month %in% 10:12 ~ "Fall"
        )
      ) |>
      dplyr::group_by(season, year) |>
      dplyr::summarise(mean_e = mean(mean_energy)) |>
      dplyr::ungroup() |>
      tidyr::complete(
        season,
        year = full_seq(year, period = 1),
        fill = list(mean_e = NA)
      )

    season_dat$season <- factor(
      season_dat$season,
      levels = c("Winter", "Spring", "Summer", "Fall")
    )

    season_means <- season_dat |>
      dplyr::group_by(season) |>
      dplyr::summarise(
        mean_e = mean(mean_e, na.rm = TRUE),
        .groups = "drop"
      )

    plt <- season_dat |>
      ggplot2::ggplot(ggplot2::aes(x = year, y = mean_e / 1000)) +
      ggplot2::geom_line(linewidth = 0.4) +
      ggplot2::geom_hline(
        data = season_means,
        ggplot2::aes(yintercept = mean_e / 1000),
        linewidth = setup$hline.size,
        alpha = setup$hline.alpha,
        linetype = setup$hline.lty
      ) +
      ecodata::geom_gls() +
      ecodata::geom_lm(n = n) +
      ggplot2::facet_wrap(~season, nrow = 1) +
      ggplot2::scale_x_continuous(n.breaks = 3) +
      ggplot2::scale_y_continuous(transform = "log10") +
      ggplot2::labs(
        x = "Year",
        y = expression("Mean Monthly Energy " ~ (kJ / 100 ~ m^3))
      ) +
      ecodata::theme_ts() +
      ggplot2::theme(
        panel.grid = ggplot2::element_blank(),
        strip.background = ggplot2::element_blank(),
        axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
      ) +
      ggplot2::ggtitle("GOM Zooplankton Energy Content")
  }

  if (plottype == "year") {
    recent_year <- dat |>
      dplyr::filter(year == this_year) |>
      dplyr::select(month, mean_energy) |>
      # renaming for data wrangling purposes
      dplyr::rename(med_e = mean_energy) |>
      dplyr::mutate(group = as.character(this_year))

    total_dat <- dplyr::full_join(season, recent_year)

    plt <- total_dat |>
      ggplot2::ggplot(ggplot2::aes(
        x = month,
        y = med_e / 1000,
        color = group
      )) +
      ggplot2::geom_ribbon(
        data = ~ subset(.x, group != "2024"),
        ggplot2::aes(
          ymin = q1 / 1000,
          ymax = q3 / 1000,
          fill = "Q1-Q3" # Maps fill inside aes() to generate a legend item
        ),
        alpha = 0.25,
        color = NA
      ) +
      ggplot2::geom_line(
        data = ~ subset(.x, group != "2024")
      ) +
      ggplot2::geom_point() +
      ggplot2::scale_y_continuous(transform = "log10") +
      ggplot2::scale_x_continuous(breaks = 1:12, labels = month.abb) +
      ggplot2::labs(
        x = NULL,
        y = expression(Energy ~ (kJ / 100 ~ m^3)),
        color = NULL, # Optional: removes the "group" legend title for a cleaner look
        fill = NULL # Removes the "fill" legend title so it only reads "Q1-Q3"
      ) +
      ecodata::theme_ts() +
      ggplot2::scale_color_manual(
        values = c("long-term" = "#0A2540", "2024" = "#B5651D"),
        labels = c("long-term" = "Time Series Median", "2024" = "2024")
      ) +
      ggplot2::scale_fill_manual(
        values = c("Q1-Q3" = "#1C7293"),
        labels = c("Q1-Q3" = "First-Third Quartiles")
      ) +
      ggplot2::theme(
        panel.grid.minor.x = ggplot2::element_line(color = "gray80"),
        panel.grid.major.y = ggplot2::element_line(color = "gray80")
      ) +
      ggplot2::ggtitle(
        "GOM Zooplankton Median Monthly Energy Content"
      )
  }

  if (plottype == "spaghetti") {
    total_dat <- dat |>
      dplyr::mutate(
        group = ifelse(year == this_year, as.character(this_year), "other")
      ) |>
      dplyr::select(month, year, mean_energy, group) |>
      dplyr::bind_rows(
        season |>
          dplyr::select(month, med_e, group) |>
          dplyr::rename(mean_energy = med_e) |>
          dplyr::mutate(year = 999)
      )

    plt <- total_dat |>
      ggplot2::ggplot(ggplot2::aes(
        x = month,
        y = mean_energy,
        color = group,
        linewidth = group,
        group = year
      )) +
      ggplot2::geom_line(
        data = ~ subset(.x, group == "other") # Drawn first (in the background)
      ) +
      ggplot2::geom_line(
        data = ~ subset(.x, group != "other") # Drawn second (on top of other years)
      ) +
      ggplot2::scale_y_continuous(transform = "log10") +
      ggplot2::scale_x_continuous(breaks = 1:12, labels = month.abb) +
      ggplot2::labs(
        x = NULL,
        y = expression(Energy ~ (kJ / 100 ~ m^3))
      ) +
      ecodata::theme_ts() +
      ggplot2::scale_color_manual(
        values = c(
          "2024" = "#B5651D",
          "long-term" = "#0A2540",
          "other" = "gray75"
        ),
        labels = c(
          "2024" = "2024",
          "long-term" = "Time Series Median",
          "other" = "Other years"
        )
      ) +
      ggplot2::scale_linewidth_manual(
        values = c("2024" = 2, "long-term" = 2, "other" = 0.4),
        labels = c(
          "2024" = "2024",
          "long-term" = "Time Series Median",
          "other" = "Other years"
        )
      ) +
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
attr(plot_zooplankton_energy, "plottype") <- c(
  "monthly",
  "year",
  "seasonal",
  "spaghetti"
)
