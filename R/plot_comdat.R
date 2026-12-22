#' plot comdat
#'
#' Plot time series of commercial landings or revenue for various aggregations.
#'
#' @param shadedRegion Numeric vector. Years denoting the shaded region of the plot (most recent 10)
#' @param report Character string. Which SOE report ("MidAtlantic", "NewEngland")
#' @param varName Character string. Which Variable to plot ("landings", "revenue", "landings_guild", "revenue_guild")
#' @param plottype Character string. Which plot ("total", "managed_species", "proportion")
#' @param NAFOyear Numeric value. Year that NAFO landings are separated.
#' Defaults to 2019, as NAFO data was missing 2019-2021 in 2022.
#' @param n Numeric scalar. Number of years used (from most recent year) to estimate short term trend . Default = 0 (No trend calculated)
#'
#' @return ggplot object
#'
#'
#' @export
#'

plot_comdat <- function(
  shadedRegion = NULL,
  report = "MidAtlantic",
  varName = "landings",
  plottype = "total",
  NAFOyear = 2019,
  n = 0
) {
  # generate plot setup list (same for all plot functions)
  setup <- ecodata::plot_setup(shadedRegion = shadedRegion, report = report)

  # Dynamic label for council seafood ("MAFMC seafood" or "NEFMC seafood")
  council_seafood_label <- paste(setup$council_abbr, "seafood")

  # which report? this may be bypassed for some figures
  if (report == "MidAtlantic") {
    filterEPUs <- c("MAB")
  } else {
    filterEPUs <- c("GB", "GOM")
  }

  ### colors
  series.col2 <- stats::setNames(
    c("indianred", "steelblue4", "black", "black"),
    c("Seafood Landings", council_seafood_label, "Total Landings", "Revenue")
  )

  ### consolidated data wrangling to prep for plots ----
  ### this should probably be transferred to the workflow
  new_comdat <- ecodata::comdat |>
    dplyr::mutate(
      category = dplyr::case_when(
        stringr::str_detect(Var, "Landings") ~ "Landings",
        stringr::str_detect(Var, "Revenue") ~ "Revenue",
        TRUE ~ "Other"
      ),
      details = dplyr::case_when(
        stringr::str_detect(Var, "US only") ~ "US only",
        stringr::str_detect(Var, "Seafood Landings") ~ "Seafood Landings",
        stringr::str_detect(Var, "Landings weight$") ~ "Landings weight",
        stringr::str_detect(Var, "Revenue") ~ "Revenue",
        TRUE ~ NA_character_
      ),
      managed_by = dplyr::case_when(
        stringr::str_detect(Var, "NEFMC") ~ "NEFMC",
        stringr::str_detect(Var, "MAFMC") ~ "MAFMC",
        stringr::str_detect(Var, "JOINT") ~ "JOINT",
        # "Other managed" is the species not managed by NE or Mid
        # https://github.com/NEFSC/READ_EDAB_SOE_Workflows/blob/main/R/comdat.R#L206
        # could be state managed or unmanaged
        stringr::str_detect(Var, "Other managed") ~ "Other",
        TRUE ~ NA_character_
      ),
      guild = dplyr::case_when(
        stringr::str_detect(Var, "Apex Predator") ~ "Apex Predator",
        stringr::str_detect(Var, "Benthivore") ~ "Benthivore",
        stringr::str_detect(Var, "Benthos") ~ "Benthos",
        stringr::str_detect(Var, "Other Other") ~ "Other",
        stringr::str_detect(Var, "Piscivore") ~ "Piscivore",
        stringr::str_detect(Var, "Planktivore") ~ "Planktivore",
        TRUE ~ "All"
      )
    ) |>
    dplyr::filter(
      !EPU %in% c("SS", "OTHER", "Other"),
      Time > 1981,
      !is.na(managed_by),
      guild != "All"
    )

  #### preserve guild in wrangling. will combine before plotting if needed

  comdat_council_epu <- new_comdat |>
    dplyr::filter(
      !is.na(managed_by),
      details == "Landings weight" |
        details == "Revenue"
    ) |>
    dplyr::group_by(Time, EPU, managed_by, category, guild) |>
    dplyr::summarise(total_value = sum(Value, na.rm = TRUE)) |>
    dplyr::ungroup()

  non_seafood_landings <- new_comdat |>
    dplyr::filter(
      !is.na(managed_by),
      details == "Landings weight" |
        details == "Seafood Landings"
    ) |>
    dplyr::select(-Var) |>
    tidyr::pivot_wider(names_from = details, values_from = Value) |>
    dplyr::mutate(
      Value = `Landings weight` - `Seafood Landings`,
      details = "Non-Seafood Landings"
    ) |>
    dplyr::select(-`Landings weight`, -`Seafood Landings`)

  seafood_landings <- new_comdat |>
    dplyr::filter(
      !is.na(managed_by),
      details == "Seafood Landings"
    )

  ### distinguish council seafood
  council_filter <- c("JOINT", setup$council_abbr)

  council_seafood <- new_comdat |>
    dplyr::filter(
      managed_by %in% council_filter,
      details == "Seafood Landings"
    ) |>
    dplyr::mutate(
      details = council_seafood_label
    )

  seafood_dat <- dplyr::bind_rows(
    non_seafood_landings,
    seafood_landings,
    council_seafood
  ) |>
    dplyr::filter(
      !is.na(managed_by),
      details == "Seafood Landings" |
        details == "Non-Seafood Landings" |
        details == council_seafood_label
    ) |>
    dplyr::group_by(Time, EPU, managed_by, details, guild) |>
    dplyr::summarise(total_value = sum(Value, na.rm = TRUE)) |>
    dplyr::ungroup()

  new_dat <- comdat_council_epu |>
    dplyr::bind_rows(
      seafood_dat |>
        dplyr::filter(
          details == "Seafood Landings" | details == council_seafood_label
        ) |>
        dplyr::mutate(category = "Landings")
    ) |>
    dplyr::mutate(
      details = dplyr::case_when(
        category == "Landings" & is.na(details) ~ "Total Landings",
        category == "Revenue" ~ "Revenue",
        TRUE ~ details
      )
    ) |>
    dplyr::rename(Var = category, Value = total_value)

  ### filter by Var based on varName ----
  ### also do unit conversions and create ylabs
  ### options are landings, revenue, landings_guild, revenue_guild
  if (stringr::str_detect(varName, "revenue")) {
    plt_dat <- new_dat |>
      dplyr::filter(Var == "Revenue") |>
      dplyr::mutate(Value = Value / 1000000) # convert to millions

    ylabdat <- expression("Revenue (10"^6 * " USD)")
    plt_title_beginning <- "Revenue"
  } else if (stringr::str_detect(varName, "landings")) {
    plt_dat <- new_dat |>
      dplyr::filter(Var == "Landings") |>
      dplyr::mutate(Value = Value / 1000) # convert to thousands

    ylabdat <- expression("Landings (10"^3 * " metric tons)")
    plt_title_beginning <- "Landings"
  }

  ### filter by council or EPU based on plottype ----
  ### options are total, managed_species, proportion
  ### create plot titles
  if (plottype == "total") {
    plt_dat <- plt_dat |>
      dplyr::filter(EPU %in% filterEPUs)
    plt_title_ending <- ifelse(
      report == "MidAtlantic",
      "in the Mid-Atlantic Bight",
      "in New England"
    )
  } else if (plottype == "managed_species") {
    plt_dat <- plt_dat |>
      dplyr::filter(
        managed_by %in% council_filter,
        details != council_seafood_label
      )

    plt_title_ending <- paste0("of ", setup$council_abbr, "-managed species")
  } else if (plottype == "proportion") {
    # overwrite ylabdat
    ylabdat <- "Proportion"
    var <- ifelse(
      stringr::str_detect(varName, "revenue"),
      "revenue",
      "landings"
    )
    plot_title <- paste("Proportion of", var, "by council jurisdiction and EPU")

    series.col.prop <- c(
      "JOINT" = "indianred",
      "MAFMC" = "darkolivegreen4",
      "NEFMC" = "steelblue4",
      "Other" = "grey65"
    )
  }

  if (plottype != "proportion") {
    plot_title <- paste(plt_title_beginning, plt_title_ending)
  }

  ### final data wrangling -- group and summarise, add hline value ----
  if (plottype == "proportion") {
    plt_dat <- plt_dat |>
      dplyr::filter(!details %in% c(council_seafood_label, "Seafood Landings"))

    if (stringr::str_detect(varName, "guild")) {
      totdat <- plt_dat |>
        dplyr::group_by(Time, EPU, guild, managed_by) |>
        dplyr::summarise(
          Value = sum(Value, na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::group_by(Time, EPU, guild) |>
        dplyr::mutate(
          proportion = Value / sum(Value, na.rm = TRUE)
        ) |>
        dplyr::ungroup() |>
        tidyr::complete(
          Time,
          EPU,
          guild,
          managed_by,
          fill = list(proportion = 0)
        )
    } else {
      totdat <- plt_dat |>
        dplyr::group_by(Time, EPU, managed_by) |>
        dplyr::summarise(
          Value = sum(Value, na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::group_by(Time, EPU) |>
        dplyr::mutate(
          proportion = Value / sum(Value, na.rm = TRUE)
        ) |>
        dplyr::ungroup() |>
        tidyr::complete(
          Time,
          EPU,
          managed_by,
          fill = list(proportion = 0)
        )
    }
  } else {
    vars1 <- c("Time", "Var", "details")
    vars2 <- c("details")

    # add guild grouping if needed
    if (stringr::str_detect(varName, "guild")) {
      vars1 <- c(vars1, "guild")
      vars2 <- c(vars2, "guild")
    }

    # keep EPU if plottype == "total"
    if (plottype == "total") {
      vars1 <- c(vars1, "EPU")
      vars2 <- c(vars2, "EPU")
    }

    totdat <- plt_dat |>
      dplyr::group_by(dplyr::across(dplyr::all_of(vars1))) |>
      dplyr::summarise(
        Value = sum(Value, na.rm = TRUE),
        .groups = "drop"
      ) |>
      dplyr::group_by(dplyr::across(dplyr::all_of(vars2))) |>
      dplyr::mutate(hline = mean(Value, na.rm = TRUE)) |>
      dplyr::ungroup()
  }

  ### create point and line time series with same plotting code ----
  if (plottype != "proportion") {
    p <- totdat |>
      ggplot2::ggplot(ggplot2::aes(x = Time, y = Value)) +

      # Trend lines
      ecodata::geom_gls(
        ggplot2::aes(group = details),
        alpha = setup$trend.alpha,
        size = setup$trend.size
      ) +
      ecodata::geom_lm(
        n = n,
        ggplot2::aes(group = details),
        alpha = setup$trend.alpha,
        size = setup$trend.size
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
      ggplot2::geom_line(
        ggplot2::aes(color = details),
        linewidth = setup$lwd
      ) +
      ggplot2::geom_point(
        ggplot2::aes(color = details),
        size = setup$pcex
      ) +
      ggplot2::geom_hline(
        ggplot2::aes(yintercept = hline, color = details),
        linewidth = setup$hline.size,
        alpha = setup$hline.alpha,
        linetype = setup$hline.lty
      ) +
      ggplot2::scale_x_continuous(
        breaks = seq(1980, 2020, by = 5),
        expand = c(0.01, 0.01)
      ) +
      ggplot2::scale_y_continuous(labels = scales::comma) +
      ggplot2::ylab(ylabdat) +
      ggplot2::xlab(ggplot2::element_blank()) +
      ecodata::theme_ts() +
      ggplot2::scale_color_manual(values = series.col2) +
      ggplot2::theme(
        legend.position = ifelse(
          stringr::str_detect(varName, "revenue"),
          "none",
          "bottom"
        ),
        legend.title = ggplot2::element_blank()
      ) +
      ggplot2::ggtitle(plot_title) +
      ecodata::theme_title()
  }

  ### create proportion plot in its own if chunk ----
  if (plottype == "proportion") {
    p <- totdat |>
      ggplot2::ggplot(ggplot2::aes(
        x = Time,
        y = proportion,
        fill = managed_by
      )) +
      ggplot2::geom_area(position = "stack") +
      ggplot2::facet_wrap(~EPU) +
      ggplot2::scale_x_continuous(
        breaks = seq(1980, 2020, by = 10),
        limits = c(1980, 2025),
        expand = c(0.01, 0.01)
      ) +
      ggplot2::scale_y_continuous(
        breaks = seq(0, 1, by = 0.25),
        expand = c(0.01, 0.01)
      ) +
      ggplot2::ylab(ylabdat) +
      ggplot2::xlab(ggplot2::element_blank()) +
      ecodata::theme_ts() +
      ecodata::theme_facet() +
      ggplot2::scale_fill_manual(values = series.col.prop) +
      ggplot2::theme(
        legend.position = "bottom",
        legend.title = ggplot2::element_blank()
      ) +
      ggplot2::ggtitle(plot_title) +
      ecodata::theme_title()
  }

  ### add facets with if() ----
  if (plottype == "proportion") {
    if (stringr::str_detect(varName, "guild")) {
      p <- p + ggplot2::facet_grid(EPU ~ guild)
    } else {
      p <- p + ggplot2::facet_wrap(~EPU)
    }
  } else if (report == "NewEngland" & plottype == "total") {
    if (stringr::str_detect(varName, "guild")) {
      p <- p +
        ggplot2::facet_grid(guild ~ EPU, scales = "free_y") +
        ggplot2::theme(strip.text.y = ggplot2::element_text(size = 8))
    } else {
      p <- p + ggplot2::facet_wrap(~EPU)
    }
  } else {
    if (stringr::str_detect(varName, "guild")) {
      p <- p + ggplot2::facet_wrap(~guild, scales = "free_y")
    }
  }

  # Rotate x-axis labels for all guild-faceted plots
  if (stringr::str_detect(varName, "guild")) {
    p <- p +
      ggplot2::theme(
        axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
      )
  }

  return(p)
}


attr(plot_comdat, "report") <- c("MidAtlantic", "NewEngland")
attr(plot_comdat, "varName") <- c(
  "landings",
  "revenue",
  "landings_guild",
  "revenue_guild"
)
attr(plot_comdat, "plottype") <- c(
  "total",
  "managed_species",
  "proportion"
)
attr(plot_comdat, "NAFOyear") <- 2019
