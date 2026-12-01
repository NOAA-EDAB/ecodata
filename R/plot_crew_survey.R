#' plot indicators from the NEFSC crew survey
#'
#' plots crew_survey dataset. This is a regional indicator
#'
#' @param shadedRegion Numeric vector. Years denoting the shaded region of the plot (most recent 10)
#' @param report Character string. Which SOE report ("MidAtlantic", "NewEngland")
#' @param varName Character string. Which Var_Group to plot (port, fishery, demographic, personal_life, history, employment_history, employment_conditions, compensation, expenses, satisfaction, perceptions)
#' @param plottype Character string. Which type of plot metric to use ('time_series','bar')
#' @param n Numeric scalar. Number of years used (from most recent year) to estimate short term trend . Default = 0 (No trend calculated)
#'
#' @return ggplot object
#'
#' @export
#'

#plottype based on Var_Group
#Separate plots into barplots for proportions and timeseries for means
# unique(ecodata::crew_survey$Var_Group)

plot_crew_survey <- function(
  shadedRegion = NULL,
  report = "MidAtlantic",
  varName = "port",
  plottype = "bar",
  n = 0
) {
  # generate plot setup list (same for all plot functions)
  setup <- ecodata::plot_setup(shadedRegion = shadedRegion, report = report)

  #maximum number of categorical variables shown
  max_n <- 6
  plot_cols <- RColorBrewer::brewer.pal(n = max_n + 1, name = 'Set2')

  # which report? this may be bypassed for some figures
  if (report == "MidAtlantic") {
    filterEPUs <- c("MA")
  } else {
    filterEPUs <- c("NE")
  }

  crew_survey_key <- read.csv(system.file(
    'extdata',
    'crew_survey_key.csv',
    package = 'ecodata'
  ))
  possible_types <- unique(crew_survey_key$plot_group)
  individual_types <- unique(crew_survey_key$var_short)

  group_plot <- varName %in% possible_types
  individual_plot <- varName %in% individual_types

  if (!(group_plot | individual_plot)) {
    stop(
      "Unexpected varName. Needs to be one of: 
      Var_Group: ",
      paste(na.omit(possible_types), collapse = ', '),
      "\n\n or Var: ",
      paste(na.omit(individual_types), collapse = ', ')
    )
  }

  #Isolate Var_Group and define type of plot to use
  data <- ecodata::crew_survey |>
    dplyr::left_join(crew_survey_key, by = c('Var' = 'var_short')) |>
    dplyr::filter(
      (plot_group == varName | Var == varName) & EPU %in% filterEPUs
    ) |>
    dplyr::mutate(
      plot_type = dplyr::case_when(
        grepl('proportion', Units) ~ 'bar',
        grepl('mean', Units) ~ 'time_series',
        TRUE ~ NA
      )
    ) |>
    dplyr::filter(!is.na(plot_type))

  #over ride plottype argument if not a suitable combination in the data
  plottype_key <- data |>
    dplyr::distinct(plot_group, plot_type)

  override_plottype <- ifelse(plottype %in% plottype_key$plot_type, F, T)

  if (override_plottype) {
    plottype_final <- plottype_key$plot_type[1]
    warning(
      "No variables in ",
      varName,
      " available for plot type: '",
      plottype,
      "'. Using: '",
      plottype_final,
      "' instead"
    )
  } else {
    plottype_final <- plottype
  }

  #format data depending on plottype
  if (plottype_final == 'time_series') {
    data_plot <- data |>
      dplyr::filter(plot_type == 'time_series') |>
      dplyr::group_by(var_long) |>
      dplyr::mutate(hline = mean(Value, na.rm = T))
  } else {
    data_plot <- data |>
      dplyr::filter(plot_type == 'bar')
  }

  #Generate Timeseries plots
  if (plottype_final == 'time_series') {
    units_used <- unique(data_plot$Units)

    if (any(grepl(':', units_used))) {
      unit.direction <- strsplit(units_used, split = ':')[[1]][2] |>
        paste(collapse = '/')
      plot_ylab <- stringr::str_to_title(paste0('Mean (', unit.direction, ')'))
    } else {
      plot_ylab <- 'Mean'
    }

    p <- ggplot2::ggplot(
      data = data_plot,
      ggplot2::aes(x = as.numeric(Time), y = Value)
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
      ggplot2::geom_point() +
      ggplot2::geom_line() +
      ggplot2::facet_wrap(
        ~ (var_long |>
          stringr::str_remove("Combined") |>
          stringr::str_trim()),
        scale = 'free_y',
        ncol = 1
      ) +
      ggplot2::ylab(plot_ylab) +
      ggplot2::xlab(ggplot2::element_blank()) +
      ecodata::geom_gls() +
      ecodata::geom_lm(n = n) +
      ecodata::theme_ts() +
      ggplot2::geom_hline(
        ggplot2::aes(yintercept = hline),
        linewidth = setup$hline.size,
        alpha = setup$hline.alpha,
        linetype = setup$hline.lty
      ) +
      ecodata::theme_title()
  }

  if (plottype_final == 'bar') {
    data_bar_group <- data_plot |>
      dplyr::distinct(var_long, Var_Answer) |>
      dplyr::group_by(var_long) |>
      dplyr::summarise(n_answer = dplyr::n())

    #If too many answer categories, group to top max_n + bundled other

    if (any(data_bar_group$n_answer > max_n)) {
      data_plot <- data_plot |>
        dplyr::group_by(var_long) |>
        dplyr::mutate(
          Var_Answer = forcats::fct_lump_n(
            f = Var_Answer,
            n = max_n,
            w = Value,
            other_level = "Other"
          )
        ) |>
        dplyr::group_by(
          Time,
          EPU,
          Var,
          plot_group,
          var_long,
          Var_Answer,
          Units,
          plot_type
        ) |>
        dplyr::summarise(Value = sum(Value, na.rm = TRUE), .groups = "drop")

      # refactor Var_Answer -- messed up by forcats::fct_lump_n
      data_plot$Var_Answer <- factor(
        data_plot$Var_Answer,
        levels = levels(ecodata::crew_survey$Var_Answer)
      )
    }

    plot_list <- data_plot |>
      dplyr::group_split(var_long) |>
      purrr::map(
        ~ {
          question_name <- unique(.x$var_long)

          ggplot2::ggplot(
            .x,
            ggplot2::aes(x = Time, y = Value, fill = Var_Answer)
          ) +
            ggplot2::geom_col(position = "stack") +
            ggplot2::theme_minimal() +
            ggplot2::labs(
              title = question_name |>
                stringr::str_remove("Combined") |>
                stringr::str_trim(),
              x = '',
              y = "Proportion",
              fill = "Answer"
            ) +
            ggplot2::scale_fill_manual(values = plot_cols) +
            ggplot2::theme(
              plot.title = ggplot2::element_text(size = 10, face = "bold"),
              legend.position = "right",
              legend.text = ggplot2::element_text(size = 8)
            )
        }
      )

    if (length(plot_list) > 1) {
      p <- patchwork::wrap_plots(plot_list, ncol = 2)
    } else {
      p <- plot_list[[1]]
    }
  }

  return(p)
}

attr(plot_crew_survey, "report") <- c("MidAtlantic", "NewEngland")
attr(plot_crew_survey, "varName") <- c(
  # Var_Group
  'port',
  'fishery',
  'demographic',
  'personal_life',
  'history',
  'employment_history',
  'employment_conditions',
  'compensation',
  'expenses',
  'satisfaction',
  'perceptions'
)
attr(plot_crew_survey, 'plottype') <- c('time_series', 'bar')
