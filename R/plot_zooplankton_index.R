#' plot zooplankton index
#'
#' Description should be here. This needs to be reworked to uncouple GB and GOM
#'
#' @param shadedRegion Numeric vector. Years denoting the shaded region of the plot (most recent 10)
#' @param report Character string. Which SOE report ("MidAtlantic", "NewEngland")
#' @param varName Character string. Zooplankton group ("Calfin", "Euph", "Smallcopesoe","Lgcalanoida", "Smcalanoida", "Total")
#' @param plottype Character string. Zooplankton biomass index by region, or coastwide center of gravity ("index", "cog")
#' @param n Numeric scalar. Number of years used (from most recent year) to estimate short term trend . Default = 0 (No trend calculated)
#'
#' @return ggplot object
#'
#'
#' @export
#'

plot_zooplankton_index <- function(
  shadedRegion = NULL,
  report = "MidAtlantic",
  varName = "calfin",
  plottype = "index",
  n = 0
) {
  setup <- ecodata::plot_setup(shadedRegion = shadedRegion, report = report)

  # convert to leading capital
  varName <- stringr::str_to_sentence(varName)
  if (
    !(varName %in%
      c(
        "Calfin",
        "Euph",
        "Smallcopesoe",
        "Lgcalanoida",
        "Smcalanoida",
        "Total"
      ))
  ) {
    stop(
      "varName should be one of the following: either Calfin, Euph, Smallcope Soe, Lgcalanoida, Smcalanoida, Total"
    )
  }

  # Recode existin varNames to match new dataset variables
  if (varName == "Calfin") {
    varName <- "Calanus Finmarchicus"
  } else if (varName == "Euph") {
    varName <- "Euphausiacea"
  } else if (varName == "Total") {
    varName <- "Total Abundance"
  } else if (varName == "Smallcopesoe") {
    varName <- "Smallcope Soe"
  }

  if (plottype == "index") {
    if (report == "MidAtlantic") {
      filterEPUs <- c("MAB")
    } else {
      filterEPUs <- c("GB", "GOM")
    }

    fix <- ecodata::zooplankton_index |>
      dplyr::filter(
        Var %in%
          c(
            paste0("Log Abundance Index Estimate_Fall_", varName),
            paste0("Log Abundance Index Estimate_Spring_", varName)
          ),
        EPU %in% filterEPUs
      ) |>
      dplyr::group_by(EPU) |>
      dplyr::summarise(max = max(Value, na.rm = T))

    p <- ecodata::zooplankton_index |>
      dplyr::filter(
        Var %in%
          c(
            paste0("Log Abundance Index Estimate_Fall_", varName),
            paste0("Log Abundance Index Estimate SE_Fall_", varName),
            paste0("Log Abundance Index Estimate_Spring_", varName),
            paste0("Log Abundance Index Estimate SE_Spring_", varName)
          ),
        EPU %in% filterEPUs
      ) |>
      dplyr::group_by(EPU) |>
      tidyr::separate(Var, c("Var", "Season", "Species"), sep = "_") |>
      dplyr::mutate(Var = gsub("Log Abundance Index Estimate SE", "SE", Var)) |>
      dplyr::mutate(Var = gsub("Log Abundance Index Estimate", "Mean", Var)) |>
      #max = as.numeric(Value)) |>
      tidyr::pivot_wider(names_from = Var, values_from = Value) |>
      dplyr::left_join(fix) |>
      dplyr::mutate(
        #Value = Value/resca,
        Mean = as.numeric(Mean),
        #max = as.numeric(Value),
        Mean = Mean / max,
        SE = SE / max,
        Upper = Mean + SE,
        Lower = Mean - SE
      ) |>
      ggplot2::ggplot(ggplot2::aes(x = Time, y = Mean, group = Season)) +
      ggplot2::annotate(
        "rect",
        fill = setup$shade.fill,
        alpha = setup$shade.alpha,
        xmin = setup$x.shade.min,
        xmax = setup$x.shade.max,
        ymin = -Inf,
        ymax = Inf
      ) +
      ggplot2::geom_ribbon(
        ggplot2::aes(ymin = Lower, ymax = Upper, fill = Season),
        alpha = 0.5
      ) +
      ggplot2::geom_point() +
      ggplot2::geom_line() +
      ggplot2::theme(
        strip.text.x = ggplot2::element_blank(),
        plot.background = ggplot2::element_rect(fill = "white")
      ) +
      ggplot2::ggtitle("") +
      ggplot2::ylab(paste("Relative", varName, "Biomass")) +
      ggplot2::xlab(ggplot2::element_blank()) +
      ggplot2::facet_wrap(. ~ EPU) +
      ecodata::geom_gls() +
      ecodata::geom_lm(n = n) +
      ecodata::theme_ts() +
      ecodata::theme_facet() +
      ecodata::theme_title()

    if (report == "NewEngland") {
      p <- p +
        ggplot2::theme(
          legend.position = "bottom",
          legend.title = ggplot2::element_blank()
        )
    }
  } else {
    # As of 12/08/2026, center of gravity plots are unavailable due to dataset overhaul. This stop should be removed when overhaul is complete.
    stop(
      "Center of gravity plots are being redesigned. Please use plottype = `index`"
    )
  }

  if (plottype == "cog") {
    p <- ecodata::zooplankton_index |>
      dplyr::filter(
        Var %in%
          c(
            paste("Fall", varName, "Eastward Center of Gravity"),
            paste("Fall", varName, "Eastward Center of Gravity SE"),
            paste("Fall", varName, "Northward Center of Gravity"),
            paste("Fall", varName, "Northward Center of Gravity SE"),
            paste("Spring", varName, "Eastward Center of Gravity"),
            paste("Spring", varName, "Eastward Center of Gravity SE"),
            paste("Spring", varName, "Northward Center of Gravity"),
            paste("Spring", varName, "Northward Center of Gravity SE")
          )
      ) |>
      tidyr::separate(
        Var,
        into = c("Season", "A", "Direction", "B", "C", "D", "Var")
      ) |>
      dplyr::mutate(Var = tidyr::replace_na(Var, "Mean")) |>
      tidyr::pivot_wider(names_from = Var, values_from = Value) |>
      dplyr::mutate(
        Mean = as.numeric(Mean),
        Upper = Mean + SE,
        Lower = Mean - SE
      ) |>
      ggplot2::ggplot(ggplot2::aes(x = Time, y = Mean, group = Season)) +
      ggplot2::annotate(
        "rect",
        fill = setup$shade.fill,
        alpha = setup$shade.alpha,
        xmin = setup$x.shade.min,
        xmax = setup$x.shade.max,
        ymin = -Inf,
        ymax = Inf
      ) +
      ggplot2::geom_ribbon(
        ggplot2::aes(ymin = Lower, ymax = Upper, fill = Season),
        alpha = 0.3
      ) + #
      ggplot2::geom_point() +
      ggplot2::geom_line() +
      ggplot2::ggtitle("") +
      ggplot2::ylab(paste(varName, "Center of Gravity, km")) +
      ggplot2::xlab(ggplot2::element_blank()) +
      ggplot2::theme(legend.position = 'bottom') +
      ggplot2::facet_grid(
        cols = ggplot2::vars(Season),
        rows = ggplot2::vars(Direction),
        scales = "free_y"
      ) +
      ecodata::geom_gls() +
      ecodata::geom_lm(n = n) +
      ecodata::theme_ts() +
      ecodata::theme_facet() +
      ecodata::theme_title()
  }

  return(p)
}

attr(plot_zooplankton_index, "report") <- c("MidAtlantic", "NewEngland")
attr(plot_zooplankton_index, "varName") <- c(
  "Calfin",
  "Euph",
  "Smallcopesoe",
  "Lgcalanoida",
  "Smcalanoida",
  "Total"
)
attr(plot_zooplankton_index, "plottype") <- c("index") # As of 12/08/2026, "cog" was removed whilst undergoing an overhaul. Should be replaced upon completion.
