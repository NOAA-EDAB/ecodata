#' Compute 5-point summary statistics across detected plot groupings
#'
#' Groups standardized plot data by `Var`, `EPU`, `Source`, and any extra
#' categorical columns (excluding `Units`), returning a 5-point summary
#' (`min`, `q25`, `median`, `q75`, `max`) alongside `n`, `mean`, and `sd`.
#'
#' @param df A standardized `data.frame` produced by `get_plot_stats()`.
#' @return A `data.frame` of summary statistics per grouping.
#' @keywords internal
summarize_plot_data <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
    return(data.frame())
  }

  df$Value <- suppressWarnings(as.numeric(df$Value))
  df_valid <- df[!is.na(df$Value), , drop = FALSE]
  if (nrow(df_valid) == 0) {
    return(data.frame())
  }

  canonical_groups <- intersect(c("Var", "EPU", "Source"), names(df_valid))
  non_group_cols <- c(
    "Units",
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

  extra_cat_cols <- names(df_valid)[vapply(
    names(df_valid),
    function(col) {
      !(col %in% c(canonical_groups, non_group_cols)) &&
        (is.character(df_valid[[col]]) || is.factor(df_valid[[col]]))
    },
    logical(1)
  )]

  group_cols <- c(canonical_groups, extra_cat_cols)

  grouped_df <- if (length(group_cols) > 0) {
    dplyr::group_by(df_valid, dplyr::across(dplyr::all_of(group_cols)))
  } else {
    df_valid
  }

  grouped_df |>
    dplyr::summarise(
      n = dplyr::n(),
      min = min(.data$Value, na.rm = TRUE),
      q25 = stats::quantile(
        .data$Value,
        probs = 0.25,
        na.rm = TRUE,
        names = FALSE
      ),
      median = stats::median(.data$Value, na.rm = TRUE),
      q75 = stats::quantile(
        .data$Value,
        probs = 0.75,
        na.rm = TRUE,
        names = FALSE
      ),
      max = max(.data$Value, na.rm = TRUE),
      mean = mean(.data$Value, na.rm = TRUE),
      sd = if (dplyr::n() > 1) {
        stats::sd(.data$Value, na.rm = TRUE)
      } else {
        NA_real_
      },
      .groups = "drop"
    ) |>
    as.data.frame()
}


#' Validate and standardize a single plot dataframe against the required schema
#' @keywords internal
validate_and_clean_df <- function(d, layer_label = "plot$data") {
  d <- dplyr::ungroup(d)
  cols <- names(d)

  missing_meta <- setdiff(c("Time", "EPU", "Var", "Units"), cols)
  has_val_col <- any(c("Value", "Mean") %in% cols)

  missing_all <- c(
    missing_meta,
    if (!has_val_col) "Value (or Mean)" else character(0)
  )

  if (length(missing_all) > 0) {
    stop(
      "`get_plot_stats()` does not support this plot type yet. ",
      "Missing required column(s) in ",
      layer_label,
      ": ",
      paste(missing_all, collapse = ", "),
      ".",
      call. = FALSE
    )
  }

  if (!"Value" %in% cols && "Mean" %in% cols) {
    d <- dplyr::rename(d, Value = Mean)
  }

  dplyr::mutate(d, dplyr::across(dplyr::where(is.factor), as.character))
}


#' Extract standardized plot data, trend statistics, and summary metrics from an ecodata plot
#'
#' Inspects a `ggplot` object—or attached `attr(p, "subplots")` on multi-panel
#' `ggpubr::ggarrange` plots—requiring underlying data layers to contain at least
#' `Time`, `EPU`, `Var`, `Units`, and `Value` (or `Mean`). Returns the standardized
#' dataset, any long-term (`geom_gls`) or short-term (`geom_lm`) trend statistics,
#' and a grouped 5-point summary.
#'
#' @param p A `ggplot` (or `ggarrange`) object returned by an `ecodata` plot function.
#' @param drop_cols Character vector of internal plotting helper columns to strip
#'   from the extracted dataset. Default is `c("hline")`.
#'
#' @return A named `list` with three elements:
#'   \describe{
#'     \item{data}{A standardized `data.frame` ordered with `Time`, `Var`, `EPU`, `Source`, `Value`, `Units` first.}
#'     \item{stats}{A `data.frame` of long-term and short-term trend statistics (empty `data.frame()` if no trends were evaluated).}
#'     \item{summary}{A `data.frame` containing a 5-point summary (`min`, `q25`, `median`, `q75`, `max`, plus `n`, `mean`, `sd`) for each grouping in `data`.}
#'   }
#'
#' @export
get_plot_stats <- function(p, drop_cols = c("hline")) {
  if (!inherits(p, "ggplot")) {
    stop(
      "`get_plot_stats()` does not support this plot type yet. ",
      "Expected a `ggplot` object, but received class: ",
      paste(class(p), collapse = "/"),
      ".",
      call. = FALSE
    )
  }

  extract_core <- function(p_obj) {
    series_labels <- attr(p_obj, "series")
    subplots <- attr(p_obj, "subplots")

    # 1. Handle multi-panel subplots recursively
    if (!is.null(subplots) && is.list(subplots)) {
      sub_results <- purrr::imap(subplots, function(sp, idx) {
        if (!inherits(sp, "ggplot")) {
          stop(
            "`get_plot_stats()` does not support non-ggplot elements in `attr(p, 'subplots')`.",
            call. = FALSE
          )
        }
        attr(sp, "subplots") <- NULL
        if (is.null(attr(sp, "series")) && !is.null(series_labels)) {
          attr(sp, "series") <- series_labels
        }
        extract_core(sp)
      })

      combined_data <- dplyr::distinct(dplyr::bind_rows(lapply(
        sub_results,
        `[[`,
        "data"
      )))
      combined_stats <- dplyr::bind_rows(lapply(sub_results, `[[`, "stats"))
      return(list(data = combined_data, stats = combined_stats))
    }

    # Fail fast on ggarrange objects missing the subplots attribute
    if (
      (inherits(p_obj, "ggarrange") ||
        is.null(p_obj$data) ||
        length(p_obj$data) == 0) &&
        length(p_obj$layers) <= 1 &&
        !is.data.frame(p_obj$data)
    ) {
      stop(
        "`get_plot_stats()` does not support composite `ggarrange`/`annotate_figure` plots ",
        "unless `attr(p, 'subplots')` is attached prior to returning `p`.",
        call. = FALSE
      )
    }

    # -----------------------------------------------------------------------
    # PART A: Validate and extract standardized plot data
    # -----------------------------------------------------------------------
    is_duplicate_dataset <- function(cand_df, existing_list) {
      if (length(existing_list) == 0) {
        return(FALSE)
      }
      cand_cmp <- dplyr::select(cand_df, -dplyr::any_of(c("Source", drop_cols)))

      any(vapply(
        existing_list,
        function(ref_df) {
          ref_cmp <- dplyr::select(
            ref_df,
            -dplyr::any_of(c("Source", drop_cols))
          )
          if (isTRUE(all.equal(cand_cmp, ref_cmp, check.attributes = FALSE))) {
            return(TRUE)
          }
          shared <- intersect(names(cand_cmp), names(ref_cmp))
          if (
            all(c("Time", "Value") %in% shared) &&
              all(names(cand_cmp) %in% names(ref_cmp))
          ) {
            diff_rows <- tryCatch(
              suppressMessages(dplyr::anti_join(
                cand_cmp,
                ref_cmp,
                by = shared
              )),
              error = function(e) NULL
            )
            if (!is.null(diff_rows) && nrow(diff_rows) == 0) return(TRUE)
          }
          FALSE
        },
        logical(1)
      ))
    }

    datasets <- list()

    if (is.data.frame(p_obj$data) && nrow(p_obj$data) > 0) {
      datasets[[1]] <- validate_and_clean_df(
        p_obj$data,
        layer_label = "plot$data"
      )
    }

    skip_geoms <- c(
      "GeomRect",
      "GeomText",
      "GeomLabel",
      "GeomHline",
      "GeomVline",
      "GeomAbline",
      "GeomCustomAnn",
      "GeomPolygon",
      "GeomSf",
      "GeomGLS",
      "GeomLM"
    )

    for (i in seq_along(p_obj$layers)) {
      lyr <- p_obj$layers[[i]]
      ld <- lyr$data

      if (
        is.data.frame(ld) && nrow(ld) > 0 && !inherits(lyr$geom, skip_geoms)
      ) {
        # Skip standalone uncertainty-band layers that carry only ribbon/errorbar bounds
        is_band_only <- inherits(
          lyr$geom,
          c("GeomRibbon", "GeomErrorbar", "GeomLinerange", "GeomPointrange")
        ) &&
          !any(c("Value", "Mean") %in% names(ld))

        if (!is_band_only) {
          lbl <- paste0("layer ", i, " (", class(lyr$geom)[1], ")")
          cand <- validate_and_clean_df(ld, layer_label = lbl)

          if (
            any(!is.na(cand$Value)) && !is_duplicate_dataset(cand, datasets)
          ) {
            datasets[[length(datasets) + 1]] <- cand
          }
        }
      }
    }

    if (length(datasets) == 0) {
      stop(
        "`get_plot_stats()` does not support this plot type yet. ",
        "No extractable data layers found containing required columns: ",
        "Time, EPU, Var, Units, Value (or Mean).",
        call. = FALSE
      )
    }

    if (length(datasets) == 1 && is.null(series_labels)) {
      df <- datasets[[1]]
    } else {
      default_names <- c(
        "primary",
        paste0("overlay_", seq_len(max(0, length(datasets) - 1)))
      )
      if (!is.null(series_labels)) {
        idx <- seq_len(min(length(series_labels), length(default_names)))
        default_names[idx] <- series_labels[idx]
      }
      names(datasets) <- default_names
      df <- purrr::imap_dfr(datasets, function(d, src_nm) {
        if (!"Source" %in% names(d)) {
          d$Source <- src_nm
        }
        d
      })
    }

    # Drop any unpopulated (all-NA) Source / Var / EPU combinations
    if ("Source" %in% names(df)) {
      df <- df |>
        dplyr::group_by(dplyr::across(dplyr::all_of(c(
          "Source",
          "Var",
          "EPU"
        )))) |>
        dplyr::filter(any(!is.na(.data$Value))) |>
        dplyr::ungroup()
    }

    plot_df <- df |>
      dplyr::select(-dplyr::any_of(drop_cols)) |>
      dplyr::relocate(dplyr::any_of(c(
        "Time",
        "Var",
        "EPU",
        "Source",
        "Value",
        "Units"
      )))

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

      attach_facet_cols <- function(d_stat, panel_id) {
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
          d_stat <- cbind(meta[rep(1, nrow(d_stat)), , drop = FALSE], d_stat)
          rownames(d_stat) <- NULL
        }
        d_stat
      }

      stats_list <- list()

      for (layer_data in built_p$data) {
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

  core <- extract_core(p)

  list(
    data = core$data,
    stats = core$stats,
    summary = summarize_plot_data(core$data)
  )
}
