#' Compute 5-point summary statistics across detected plot groupings
#'
#' Dynamically detects canonical (`Var`, `EPU`, `Source`, `Units`) and plot-specific
#' categorical grouping columns in extracted plot data, returning a 5-point summary
#' (`min`, `q25`, `median`, `q75`, `max`) alongside `n`, `mean`, and `sd`.
#'
#' @param df A standardized `data.frame` produced by `get_plot_info()`.
#' @return A `data.frame` of summary statistics per grouping, or an empty `data.frame()`
#'   if `df` is empty or lacks numeric `Value` entries.
#' @keywords internal
summarize_plot_data <- function(df) {
  if (
    is.null(df) ||
      !is.data.frame(df) ||
      nrow(df) == 0 ||
      !"Value" %in% names(df)
  ) {
    return(data.frame())
  }

  # Ensure Value is numeric before summarizing
  val_num <- suppressWarnings(as.numeric(df$Value))
  if (all(is.na(val_num))) {
    return(data.frame())
  }
  df$Value <- val_num

  # 1. Identify appropriate grouping columns:
  # Canonical metadata columns + any extra character/factor grouping columns
  canonical_groups <- intersect(c("Var", "EPU", "Source", "Units"), names(df))

  non_group_cols <- c(
    "Time",
    "Value",
    "SD",
    "SE",
    "CV",
    "upper",
    "lower",
    "ymin",
    "ymax",
    "xmin",
    "xmax",
    "x",
    "y"
  )
  extra_cat_cols <- names(df)[vapply(
    names(df),
    function(col) {
      !(col %in% c(canonical_groups, non_group_cols)) &&
        (is.character(df[[col]]) || is.factor(df[[col]]))
    },
    logical(1)
  )]

  group_cols <- c(canonical_groups, extra_cat_cols)

  # 2. Group (if grouping columns exist) and calculate 5-point summary + n/mean/sd
  grouped_df <- if (length(group_cols) > 0) {
    dplyr::group_by(df, dplyr::across(dplyr::all_of(group_cols)))
  } else {
    df
  }

  grouped_df |>
    dplyr::summarise(
      n = sum(!is.na(.data$Value)),
      min = if (sum(!is.na(.data$Value)) > 0) {
        min(.data$Value, na.rm = TRUE)
      } else {
        NA_real_
      },
      q25 = if (sum(!is.na(.data$Value)) > 0) {
        stats::quantile(.data$Value, probs = 0.25, na.rm = TRUE, names = FALSE)
      } else {
        NA_real_
      },
      median = if (sum(!is.na(.data$Value)) > 0) {
        stats::median(.data$Value, na.rm = TRUE)
      } else {
        NA_real_
      },
      q75 = if (sum(!is.na(.data$Value)) > 0) {
        stats::quantile(.data$Value, probs = 0.75, na.rm = TRUE, names = FALSE)
      } else {
        NA_real_
      },
      max = if (sum(!is.na(.data$Value)) > 0) {
        max(.data$Value, na.rm = TRUE)
      } else {
        NA_real_
      },
      mean = if (sum(!is.na(.data$Value)) > 0) {
        mean(.data$Value, na.rm = TRUE)
      } else {
        NA_real_
      },
      sd = if (sum(!is.na(.data$Value)) > 1) {
        stats::sd(.data$Value, na.rm = TRUE)
      } else {
        NA_real_
      },
      .groups = "drop"
    ) |>
    as.data.frame()
}


#' Extract standardized plot data, trend statistics, and summary metrics from an ecodata plot
#'
#' Inspects a `ggplot` object—or attached `attr(p, "subplots")` on multi-panel
#' `ggpubr::ggarrange` plots—and returns the standardized underlying dataset(s)
#' (`Time`, `Var`, `EPU`, `Source`, `Value`, `Units`), any long-term (`geom_gls`)
#' or short-term (`geom_lm`) trend model statistics, and a grouped 5-point summary
#' of the plotted data.
#'
#' @param p A `ggplot` (or `ggarrange`) object returned by an `ecodata` plot function.
#' @param var Character string. Optional fallback `Var` name if missing from data.
#' @param epu Character string. Optional fallback `EPU` name if missing from data.
#' @param units Character string. Optional fallback `Units` string if missing from data.
#' @param value_col Character string. Primary measurement column to rename to `"Value"`
#'   if `"Value"` is not present. Default is `"Value"` (also auto-detects `"Mean"`).
#' @param drop_cols Character vector of internal plotting helper columns to strip
#'   from the extracted dataset. Default is `c("hline")`.
#'
#' @return A named `list` with three elements:
#'   \describe{
#'     \item{data}{A standardized `data.frame` (or `tibble`) of plotted data, or `NULL` if unavailable.}
#'     \item{stats}{A `data.frame` of long-term and short-term trend statistics (empty `data.frame()` if no trends were evaluated).}
#'     \item{summary}{A `data.frame` containing a 5-point summary (`min`, `q25`, `median`, `q75`, `max`, plus `n`, `mean`, `sd`) for each grouping in `data` (empty `data.frame()` if unavailable).}
#'   }
#'
#' @export
#'
#' @examples
#' \dontrun{
#' p <- ecodata::plot_gsi(n = 10)
#' out <- get_plot_info(p)
#' out$data
#' out$stats
#' out$summary
#' }
get_plot_stats <- function(
  p,
  var = NULL,
  epu = NULL,
  units = NULL,
  value_col = "Value",
  drop_cols = c("hline")
) {
  # Internal worker handles subplot recursion so summarize_plot_data() runs once at top level
  extract_core <- function(p_obj, var_arg, epu_arg, units_arg) {
    if (!inherits(p_obj, "ggplot")) {
      return(list(data = NULL, stats = data.frame()))
    }

    series_labels <- attr(p_obj, "series")
    subplots <- attr(p_obj, "subplots")

    # 1. Handle multi-panel subplots recursively in a single pass
    if (!is.null(subplots) && is.list(subplots)) {
      parent_units <- units_arg
      if (
        is.null(parent_units) &&
          !is.null(p_obj$layers) &&
          length(p_obj$layers) > 0
      ) {
        for (lyr in p_obj$layers) {
          grob <- lyr$geom_params$grob
          if (inherits(grob, "gTree") && !is.null(grob$children)) {
            for (child in grob$children) {
              if (
                inherits(child, "text") &&
                  is.character(child$label) &&
                  nzchar(child$label)
              ) {
                parent_units <- child$label
                break
              }
            }
          }
        }
      }

      sub_results <- purrr::imap(subplots, function(sp, idx) {
        attr(sp, "subplots") <- NULL
        if (is.null(attr(sp, "series")) && !is.null(series_labels)) {
          attr(sp, "series") <- series_labels
        }

        res <- extract_core(
          p_obj = sp,
          var_arg = var_arg,
          epu_arg = epu_arg,
          units_arg = parent_units
        )

        has_name <- is.character(idx) && nzchar(idx)
        if (!is.null(res$data) && has_name && !"Var" %in% names(res$data)) {
          res$data$Var <- idx
        }
        if (nrow(res$stats) > 0 && has_name && !"Var" %in% names(res$stats)) {
          res$stats <- cbind(Panel = idx, res$stats)
        }
        res
      })

      data_list <- Filter(Negate(is.null), lapply(sub_results, `[[`, "data"))
      combined_data <- if (length(data_list) > 0) {
        dplyr::distinct(dplyr::bind_rows(data_list))
      } else {
        NULL
      }
      combined_stats <- dplyr::bind_rows(lapply(sub_results, `[[`, "stats"))

      return(list(data = combined_data, stats = combined_stats))
    }

    # Guardrail warning if a ggarrange plot forgot to attach attr(p, "subplots")
    if (
      (inherits(p_obj, "ggarrange") ||
        is.null(p_obj$data) ||
        length(p_obj$data) == 0) &&
        length(p_obj$layers) <= 1 &&
        !is.data.frame(p_obj$data)
    ) {
      warning(
        "Plot appears to be a composite `ggarrange`/`annotate_figure` object without ",
        "`attr(p, 'subplots')` attached. Attach subplots before returning `p`."
      )
      return(list(data = NULL, stats = data.frame()))
    }

    # -----------------------------------------------------------------------
    # PART A: Extract and standardize underlying plot data
    # -----------------------------------------------------------------------
    normalize_layer_df <- function(d, source_label = NULL) {
      d <- dplyr::ungroup(d)

      if (!"Time" %in% names(d) && "x" %in% names(d)) {
        d <- dplyr::rename(d, Time = x)
      }
      if (!"Value" %in% names(d)) {
        if (value_col %in% names(d)) {
          d <- dplyr::rename(d, Value = dplyr::all_of(value_col))
        } else if ("Mean" %in% names(d)) {
          d <- dplyr::rename(d, Value = Mean)
        } else if ("y" %in% names(d)) {
          d <- dplyr::rename(d, Value = y)
        }
      }

      if (!is.null(source_label) && !"Source" %in% names(d)) {
        d$Source <- source_label
      }

      dplyr::mutate(d, dplyr::across(dplyr::where(is.factor), as.character))
    }

    raw_datasets <- list()
    if (is.data.frame(p_obj$data) && nrow(p_obj$data) > 0) {
      raw_datasets[[1]] <- p_obj$data
    }

    for (i in seq_along(p_obj$layers)) {
      lyr <- p_obj$layers[[i]]
      ld <- lyr$data

      is_non_series_annot <- inherits(
        lyr$geom,
        c(
          "GeomRect",
          "GeomText",
          "GeomLabel",
          "GeomHline",
          "GeomVline",
          "GeomCustomAnn",
          "GeomGLS",
          "GeomLM"
        )
      )

      if (is.data.frame(ld) && nrow(ld) > 0 && !is_non_series_annot) {
        is_dup <- any(vapply(raw_datasets, identical, logical(1), ld))
        if (!is_dup) {
          raw_datasets[[length(raw_datasets) + 1]] <- ld
        }
      }
    }

    if (length(raw_datasets) == 0) {
      plot_df <- NULL
    } else {
      if (length(raw_datasets) == 1 && is.null(series_labels)) {
        df <- normalize_layer_df(raw_datasets[[1]], source_label = NULL)
      } else {
        default_names <- c(
          "primary",
          paste0("overlay_", seq_len(max(0, length(raw_datasets) - 1)))
        )
        if (!is.null(series_labels)) {
          idx <- seq_len(min(length(series_labels), length(default_names)))
          default_names[idx] <- series_labels[idx]
        }
        names(raw_datasets) <- default_names
        df <- purrr::imap_dfr(raw_datasets, normalize_layer_df)
      }

      fallback_var <- if (!is.null(var_arg)) var_arg else p_obj$labels$title
      fallback_units <- if (!is.null(units_arg)) units_arg else p_obj$labels$y

      if (
        !"Var" %in% names(df) &&
          is.character(fallback_var) &&
          length(fallback_var) == 1 &&
          nzchar(fallback_var)
      ) {
        df$Var <- fallback_var
      }
      if (!"EPU" %in% names(df) && !is.null(epu_arg)) {
        df$EPU <- epu_arg
      }
      if (
        !"Units" %in% names(df) &&
          is.character(fallback_units) &&
          length(fallback_units) == 1 &&
          nzchar(fallback_units)
      ) {
        df$Units <- fallback_units
      }

      df <- dplyr::select(df, -dplyr::any_of(drop_cols))
      core_cols <- intersect(
        c("Time", "Var", "EPU", "Source", "Value", "Units"),
        names(df)
      )
      plot_df <- dplyr::select(
        df,
        dplyr::all_of(core_cols),
        dplyr::everything()
      )
    }

    # -----------------------------------------------------------------------
    # PART B: Extract long-term and short-term trend statistics
    # -----------------------------------------------------------------------
    has_trend_layer <- any(vapply(
      p_obj$layers,
      function(lyr) {
        inherits(lyr$stat, c("StatGLS", "StatLM")) ||
          inherits(lyr$geom, c("GeomGLS", "GeomLM"))
      },
      logical(1)
    ))

    if (!has_trend_layer) {
      stats_df <- data.frame()
    } else {
      built_p <- ggplot2::ggplot_build(p_obj)

      panel_layout <- built_p$layout$layout
      facet_cols <- setdiff(
        names(panel_layout),
        c("PANEL", "ROW", "COL", "SCALE_X", "SCALE_Y")
      )

      attach_facet_cols <- function(df, panel_id) {
        if (length(facet_cols) > 0 && !is.null(panel_id)) {
          meta <- panel_layout[
            panel_layout$PANEL == panel_id,
            facet_cols,
            drop = FALSE
          ]
          meta <- dplyr::mutate(
            meta,
            dplyr::across(dplyr::where(is.factor), as.character)
          )
          df <- cbind(meta[rep(1, nrow(df)), , drop = FALSE], df)
          rownames(df) <- NULL
        }
        df
      }

      stats_list <- list()

      for (layer_data in built_p$data) {
        # Long-Term GLS stats
        if ("norm_aicc" %in% names(layer_data)) {
          gls_cols <- intersect(
            c(
              "PANEL",
              "group",
              "norm_aicc",
              "norm_pval",
              "norm_slope",
              "ar1_aicc",
              "ar1_pval",
              "ar1_slope",
              "is_autocorrelated",
              "is_plotted"
            ),
            names(layer_data)
          )
          raw_gls <- unique(layer_data[, gls_cols, drop = FALSE])

          for (i in seq_len(nrow(raw_gls))) {
            r <- raw_gls[i, ]
            df_i <- data.frame(
              type = c("long", "long"),
              model = c("linear_norm", "linear_ar1"),
              aicc = c(r$norm_aicc, r$ar1_aicc),
              pval = c(r$norm_pval, r$ar1_pval),
              pval_chi2 = c(NA_real_, NA_real_),
              slope = c(r$norm_slope, r$ar1_slope),
              is_winning_model = c(!r$is_autocorrelated, r$is_autocorrelated),
              is_plotted = if ("is_plotted" %in% names(r)) {
                rep(r$is_plotted, 2)
              } else {
                NA
              }
            )
            stats_list[[length(stats_list) + 1]] <- attach_facet_cols(
              df_i,
              r$PANEL
            )
          }
        }

        # Short-Term LM Boot stats
        if ("pval_chi2" %in% names(layer_data)) {
          lm_cols <- intersect(
            c("PANEL", "group", "pval", "pval_chi2", "slope", "is_plotted"),
            names(layer_data)
          )
          raw_lm <- unique(layer_data[, lm_cols, drop = FALSE])

          for (i in seq_len(nrow(raw_lm))) {
            r <- raw_lm[i, ]
            df_i <- data.frame(
              type = "short",
              model = "linear_ar1_boot",
              aicc = NA_real_,
              pval = r$pval,
              pval_chi2 = r$pval_chi2,
              slope = r$slope,
              is_winning_model = TRUE,
              is_plotted = if ("is_plotted" %in% names(r)) r$is_plotted else NA
            )
            stats_list[[length(stats_list) + 1]] <- attach_facet_cols(
              df_i,
              r$PANEL
            )
          }
        }
      }

      stats_df <- if (length(stats_list) == 0) {
        data.frame()
      } else {
        dplyr::bind_rows(stats_list)
      }
    }

    list(data = plot_df, stats = stats_df)
  }

  # Run extraction once, then compute 5-point summary on the final assembled dataset
  core <- extract_core(
    p_obj = p,
    var_arg = var,
    epu_arg = epu,
    units_arg = units
  )

  list(
    data = core$data,
    stats = core$stats,
    summary = summarize_plot_data(core$data)
  )
}
