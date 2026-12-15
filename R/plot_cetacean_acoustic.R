#' Plot Monthly Cetacean Acoustic Presence by Region
#'
#' @description
#' `plot_cetacean_acoustic()` generates a multi-panel acoustic scene plot depicting
#' the seasonal (monthly) presence of six baleen and toothed whale species across
#' regions, wrapping \code{\link[PAMscapes]{plotAcousticScene}} with custom `ecodata`
#' styling and color palettes.
#'
#' @details
#' The function reads the `cetacean_acoustic` dataset directly from the package or
#' global environment and prepares it for \code{\link[PAMscapes]{plotAcousticScene}} by:
#' \itemize{
#'   \item Mapping six species codes (`"SPWH"`, `"HUWH"`, `"RIWH"`, `"SEWH"`,
#'         `"FIWH"`, `"BLWH"`) to a 6-color `RColorBrewer` `"Set1"` palette.
#'   \item Extracting distinct `sound_source_code` and `sound_source_name` pairs
#'         to populate human-readable legend labels (wrapped to 15 characters).
#'   \item Renaming `date` to `UTC` and `sound_source_code` to `species` as
#'         required by `PAMscapes::plotAcousticScene()`, faceting by `region`, and
#'         aggregating detections across years (`combineYears = TRUE`).
#' }
#'
#' @return A `ggplot` object displaying monthly acoustic presence faceted by `region`,
#'   with month abbreviations along the x-axis and a bottom species legend.
#'
#' @note
#' \strong{Data & Color Alignment Notes:}
#' \itemize{
#'   \item Relies on an external/package dataset named `cetacean_acoustic` containing
#'         at least `date`, `region`, `sound_source_code`, and `sound_source_name`.
#' }
#'
#' @importFrom dplyr select distinct rename
#' @importFrom ggplot2 scale_x_date theme_bw theme element_text element_blank
#'   element_rect ylab xlab scale_fill_manual labs
#' @importFrom PAMscapes plotAcousticScene
#' @importFrom RColorBrewer brewer.pal
#' @importFrom stringr str_wrap
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Generate monthly cetacean acoustic presence plot across regions
#' p <- plot_cetacean_acoustic()
#' print(p)
#' }

plot_cetacean_acoustic <- function() {
  # plot data
  plt_data <- cetacean_acoustic |>
    dplyr::rename(
      UTC = Time,
      species = Var,
      presence = Value
    ) |>
    dplyr::mutate(
      Var_name = dplyr::case_when(
        species == "HUWH" ~ "Humpback Whale",
        species == "FIWH" ~ "Fin Whale",
        species == "RIWH" ~ "North Atlantic Right Whale",
        species == "SEWH" ~ "Sei Whale",
        species == "SPWH" ~ "Sperm Whale",
        species == "BLWH" ~ "Blue Whale"
      )
    )

  # color palette
  speciesColors <- data.frame(
    species = unique(plt_data$species),
    name = unique(plt_data$Var_name),
    # color = c('#0D4C5B', '#CC79A7', '#E69F00', '#800000', '#009E73', '#08519c')
    # RColorBrewer palette to go with ecodata best practices
    color = RColorBrewer::brewer.pal(6, "Set1")
  )

  ## create plot
  plt <- PAMscapes::plotAcousticScene(
    plt_data,
    facet = "EPU",
    combineYears = TRUE,
    freqMap = speciesColors
  ) +
    ggplot2::scale_x_date(
      expand = c(0.02, -0.02),
      date_breaks = "1 month",
      date_labels = "%b"
    ) +
    ggplot2::theme_bw() +
    ggplot2::theme(
      axis.title.y = ggplot2::element_text(size = 12),
      axis.title.x = ggplot2::element_text(size = 12),
      axis.text.x = ggplot2::element_text(size = 10),
      strip.text.y = ggplot2::element_text(size = 10),
      axis.text.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(), #remove y axis values
      panel.grid.major = ggplot2::element_blank(),
      panel.grid.minor.y = ggplot2::element_blank(),
      panel.border = ggplot2::element_rect(
        colour = "black",
        fill = NA,
        size = 0.75
      ),
      legend.title = ggplot2::element_blank(),
      legend.position = "bottom"
    ) +
    ggplot2::ylab(ggplot2::element_blank()) +
    ggplot2::xlab(ggplot2::element_blank()) +
    # ggplot2::guides(fill = ggplot2::guide_legend(title = "Species")) +
    ggplot2::scale_fill_manual(
      labels = speciesColors$name |> stringr::str_wrap(15),
      values = speciesColors$color
    ) +
    ggplot2::labs(title = "Monthly Cetacean Presence")
  # plt

  return(plt)
}
