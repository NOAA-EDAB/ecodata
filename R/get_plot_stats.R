#' Known categorical grouping columns across plotted ecodata datasets
#' @noRd
ECODATA_GROUP_COLS <- c(
  "Var",
  "EPU",
  "Source",
  "Season",
  "State",
  "Council",
  "Jurisdiction",
  "temp.threshold",
  "Stock"
)

#' Match column names against ECODATA_GROUP_COLS case-insensitively
#' @noRd
match_group_cols <- function(col_names, known = ECODATA_GROUP_COLS) {
  matched <- col_names[tolower(col_names) %in% tolower(known)]
  matched[order(match(tolower(matched), tolower(known)))]
}

#' Safely extract variable symbols from quosures, formulas, strings, or expressions
#' @noRd
safe_extract_vars <- function(x) {
  if (is.null(x)) {
    return(character(0))
  }
  if (rlang::is_quosure(x)) {
    return(all.vars(rlang::quo_get_expr(x)))
  }
  if (inherits(x, "formula")) {
    return(all.vars(x))
  }
  if (is.character(x)) {
    return(x)
  }
  if (is.symbol(x) || is.language(x)) {
    return(all.vars(x))
  }
  character(0)
}

#' Emit warnings (never errors) for plotting standard issues on a ggplot object
#' @noRd
warn_plotting_standards <- function(p_obj, label = "plot") {
  if (!inherits(p_obj, "ggplot")) {
    warning(
      sprintf(
        "[%s] Expected a `ggplot` object (Standard 4), got %s.",
        label,
        paste(class(p_obj), collapse = "/")
      ),
      call. = FALSE
    )
    return(invisible(NULL))
  }

  subplots <- attr(p_obj, "subplots")
  is_composite <- inherits(p_obj, "ggarrange") ||
    (!is.data.frame(p_obj$data) &&
      (is.null(p_obj$data) || length(p_obj$data) == 0) &&
      length(p_obj$layers) <= 1)

  if (is_composite && (is.null(subplots) || !is.list(subplots))) {
    warning(
      sprintf(
        "[%s] Composite `ggarrange` plot is missing `attr(p, 'subplots')` (Standard 5).",
        label
      ),
      call. = FALSE
    )
  }

  if (!is.data.frame(p_obj$data) || nrow(p_obj$data) == 0) {
    warning(
      sprintf(
        "[%s] `ggplot(data = ...)` is empty; pass primary series in `ggplot(data = df)` (Standards 1 & 2).",
        label
      ),
      call. = FALSE
    )
  } else {
    d_cols <- names(p_obj$data)
    miss_core <- c(
      setdiff(c("Time", "Var", "EPU"), d_cols),
      if (!any(c("Value", "Mean") %in% d_cols)) {
        "Value (or Mean)"
      } else {
        character(0)
      }
    )
    if (length(miss_core) > 0) {
      warning(
        sprintf(
          "[%s] Missing core column(s) in plot data (Standard 1): %s.",
          label,
          paste(miss_core, collapse = ", ")
        ),
        call. = FALSE
      )
    }
    if (!("Units" %in% d_cols)) {
      warning(
        sprintf(
          "[%s] Optional `Units` column is absent from plot data (Standard 1).",
          label
        ),
        call. = FALSE
      )
    }
  }

  skip_ann_geoms <- c(
    "GeomRect",
    "GeomText",
    "GeomLabel",
    "GeomHline",
    "GeomVline",
    "GeomAbline",
    "GeomCustomAnn",
    "GeomPolygon",
    "GeomSf",
    "GeomBlank"
  )

  for (i in seq_along(p_obj$layers)) {
    lyr <- p_obj$layers[[i]]
    geom_cls <- class(lyr$geom)[1]

    if (
      is.data.frame(lyr$data) &&
        nrow(lyr$data) > 0 &&
        !inherits(lyr$geom, c(skip_ann_geoms, "GeomGLS", "GeomLM"))
    ) {
      is_band_only <- inherits(
        lyr$geom,
        c("GeomRibbon", "GeomErrorbar", "GeomLinerange", "GeomPointrange")
      ) &&
        !any(c("Value", "Mean") %in% names(lyr$data))

      if (!is_band_only) {
        warning(
          sprintf(
            "[%s] Layer %d (%s) supplies its own `data`; bind series with `Source` into `ggplot(data = ...)` (Standard 2).",
            label,
            i,
            geom_cls
          ),
          call. = FALSE
        )
      }
    }

    if (
      inherits(lyr$geom, c("GeomLM", "GeomGLS")) ||
        inherits(lyr$stat, c("StatLM", "StatGLS"))
    ) {
      all_params <- c(lyr$aes_params, lyr$geom_params, lyr$stat_params)
      if ("linetype" %in% names(all_params) && !is.null(all_params$linetype)) {
        warning(
          sprintf(
            "[%s] Layer %d (%s) hardcodes `linetype`; let trend geoms set linetype dynamically (Standard 4).",
            label,
            i,
            geom_cls
          ),
          call. = FALSE
        )
      }
    }
  }

  discrete_aes <- c("group", "colour", "color", "fill", "linetype", "shape")
  extract_mapped <- function(m) {
    if (is.null(m)) {
      return(character(0))
    }
    keep <- intersect(names(m), discrete_aes)
    unlist(lapply(keep, function(k) safe_extract_vars(m[[k]])))
  }

  mapped_syms <- extract_mapped(p_obj$mapping)
  for (lyr in p_obj$layers) {
    if (!inherits(lyr$geom, skip_ann_geoms)) {
      mapped_syms <- c(mapped_syms, extract_mapped(lyr$mapping))
    }
  }
  facet_p <- p_obj$facet$params
  if (!is.null(facet_p)) {
    for (sl in c("facets", "rows", "cols")) {
      sv <- facet_p[[sl]]
      if (!is.null(sv)) {
        mapped_syms <- c(
          mapped_syms,
          if (is.list(sv)) {
            unlist(lapply(sv, safe_extract_vars))
          } else {
            safe_extract_vars(sv)
          }
        )
      }
    }
  }

  if (is.data.frame(p_obj$data)) {
    mapped_in_df <- intersect(unique(mapped_syms), names(p_obj$data))
    allowed_lower <- tolower(c(
      ECODATA_GROUP_COLS,
      "Time",
      "Value",
      "Mean",
      "Units"
    ))
    unlisted_grps <- mapped_in_df[!tolower(mapped_in_df) %in% allowed_lower]
    if (length(unlisted_grps) > 0) {
      warning(
        sprintf(
          "[%s] Grouping/facet column(s) not in `ECODATA_GROUP_COLS` (Standard 3): %s.",
          label,
          paste(unlisted_grps, collapse = ", ")
        ),
        call. = FALSE
      )
    }
  }

  invisible(NULL)
}

#' Validate/standardize plot data while warning (not erroring) on standard gaps
#' @noRd
validate_plot_df <- function(df, drop_cols = c("hline"), label = "plot") {
  if (!is.data.frame(df) || nrow(df) == 0) {
    warning(
      sprintf(
        "[%s] Plot data is empty; returning empty data.frame fallback.",
        label
      ),
      call. = FALSE
    )
    return(data.frame())
  }

  df <- dplyr::ungroup(df)

  if (!"Value" %in% names(df) && "Mean" %in% names(df)) {
    df <- dplyr::rename(df, Value = Mean)
  }

  for (req_col in c("Time", "Var", "EPU", "Value")) {
    if (!req_col %in% names(df)) {
      df[[req_col]] <- NA
    }
  }
  df$Value <- suppressWarnings(as.numeric(df$Value))

  active_groups <- match_group_cols(names(df))

  df |>
    dplyr::mutate(dplyr::across(dplyr::where(is.factor), as.character)) |>
    dplyr::select(-dplyr::any_of(drop_cols)) |>
    dplyr::relocate(dplyr::any_of(c("Time", active_groups, "Value", "Units")))
}

#' Extract trend stats using ggplot2's own (PANEL, group) engine
#' @noRd
extract_trend_stats <- function(p_obj, plot_df, group_cols) {
  if (
    !is.data.frame(p_obj$data) ||
      nrow(p_obj$data) == 0 ||
      length(group_cols) == 0
  ) {
    return(data.frame())
  }

  is_trend <- vapply(
    p_obj$layers,
    function(l) {
      inherits(l$stat, c("StatGLS", "StatLM")) ||
        inherits(l$geom, c("GeomGLS", "GeomLM"))
    },
    logical(1)
  )
  if (!any(is_trend)) {
    return(data.frame())
  }

  # Tag the ORIGINAL p_obj$data so Mean / hline / factor levels remain intact for ggplot_build()
  p_tagged <- p_obj
  raw_df <- dplyr::ungroup(p_obj$data)
  present_groups <- intersect(group_cols, names(raw_df))
  if (length(present_groups) == 0) {
    return(data.frame())
  }

  p_tagged$data <- raw_df |>
    dplyr::mutate(
      .gg_meta_id = do.call(
        paste,
        c(lapply(raw_df[present_groups], as.character), sep = "\r")
      )
    )
  p_tagged <- p_tagged +
    ggplot2::geom_blank(ggplot2::aes(label = .data$.gg_meta_id))

  built <- tryCatch(
    ggplot2::ggplot_build(p_tagged),
    error = function(e) {
      warning(
        sprintf(
          "Could not build trend layer metadata: %s",
          conditionMessage(e)
        ),
        call. = FALSE
      )
      NULL
    }
  )
  if (is.null(built)) {
    return(data.frame())
  }

  key_raw <- unique(built$data[[length(built$data)]][,
    c("PANEL", "group", "label"),
    drop = FALSE
  ])
  key_tbl <- tidyr::separate_wider_delim(
    key_raw,
    cols = "label",
    delim = "\r",
    names = present_groups
  )

  stats_rows <- lapply(which(is_trend), function(idx) {
    ld <- built$data[[idx]]
    if (nrow(ld) == 0) {
      return(NULL)
    }

    if ("norm_aicc" %in% names(ld)) {
      d <- unique(ld[, c(
        "PANEL",
        "group",
        "n_years",
        "norm_aicc",
        "norm_pval",
        "norm_slope",
        "ar1_aicc",
        "ar1_pval",
        "ar1_slope",
        "is_autocorrelated",
        "is_plotted"
      )])
      dplyr::bind_rows(
        dplyr::transmute(
          d,
          PANEL,
          group,
          type = "long",
          model = "linear_norm",
          n_years = if ("n_years" %in% names(d)) d$n_years else NA_integer_,
          aicc = norm_aicc,
          pval = norm_pval,
          pval_chi2 = NA_real_,
          slope = norm_slope,
          is_winning_model = !is_autocorrelated,
          is_plotted
        ),
        dplyr::transmute(
          d,
          PANEL,
          group,
          type = "long",
          model = "linear_ar1",
          n_years = if ("n_years" %in% names(d)) d$n_years else NA_integer_,
          aicc = ar1_aicc,
          pval = ar1_pval,
          pval_chi2 = NA_real_,
          slope = ar1_slope,
          is_winning_model = is_autocorrelated,
          is_plotted
        )
      )
    } else if ("pval_chi2" %in% names(ld)) {
      d <- unique(ld[, intersect(
        c(
          "PANEL",
          "group",
          "n_years",
          "pval",
          "pval_chi2",
          "slope",
          "is_plotted"
        ),
        names(ld)
      )])
      dplyr::transmute(
        d,
        PANEL,
        group,
        n_years = if ("n_years" %in% names(d)) d$n_years else NA_integer_,
        type = "short",
        model = "linear_ar1_boot",
        aicc = NA_real_,
        pval,
        pval_chi2,
        slope,
        is_winning_model = TRUE,
        is_plotted
      )
    }
  })

  out <- dplyr::bind_rows(stats_rows)
  if (nrow(out) == 0) {
    return(data.frame())
  }

  joined <- dplyr::left_join(out, key_tbl, by = c("PANEL", "group"))
  if (any(is.na(joined[[present_groups[1]]]))) {
    panel_only <- dplyr::distinct(key_tbl, .data$PANEL, .keep_all = TRUE) |>
      dplyr::select(-"group")
    joined <- dplyr::left_join(
      dplyr::select(out, -dplyr::any_of(present_groups)),
      panel_only,
      by = "PANEL"
    )
  }

  joined |>
    dplyr::select(
      dplyr::all_of(present_groups),
      "type",
      "model",
      "n_years",
      "aicc",
      "pval",
      "pval_chi2",
      "slope",
      "is_winning_model",
      "is_plotted"
    ) |>
    as.data.frame()
}

#' Compute 5-point summary across active ECODATA_GROUP_COLS
#' @noRd
summarize_plot_data <- function(df, group_cols) {
  if (!is.data.frame(df) || nrow(df) == 0 || !"Value" %in% names(df)) {
    return(data.frame())
  }

  df_valid <- df[!is.na(df$Value), , drop = FALSE]
  if (nrow(df_valid) == 0) {
    return(data.frame())
  }

  has_time <- "Time" %in% names(df_valid)

  grouped_df <- if (length(group_cols) > 0) {
    dplyr::group_by(df_valid, dplyr::across(dplyr::all_of(group_cols)))
  } else {
    df_valid
  }

  grouped_df |>
    dplyr::summarise(
      n_years = dplyr::n(),
      min = min(.data$Value, na.rm = TRUE),
      q25 = stats::quantile(.data$Value, 0.25, na.rm = TRUE, names = FALSE),
      median = stats::median(.data$Value, na.rm = TRUE),
      q75 = stats::quantile(.data$Value, 0.75, na.rm = TRUE, names = FALSE),
      max = max(.data$Value, na.rm = TRUE),
      mean = mean(.data$Value, na.rm = TRUE),
      sd = if (dplyr::n() > 1) {
        stats::sd(.data$Value, na.rm = TRUE)
      } else {
        NA_real_
      },
      first_year = if (has_time) {
        min(.data$Time, na.rm = T)
      },
      recent_year = if (has_time) {
        max(.data$Time, na.rm = TRUE)
      },
      recent_value = if (has_time && any(!is.na(.data$Time))) {
        .data$Value[which.max(.data$Time)]
      } else {
        dplyr::last(.data$Value)
      },
      .groups = "drop"
    ) |>
    as.data.frame()
}

#' Extract standardized data, trend statistics, and summary metrics from an ecodata plot
#'
#' Inspects a `ggplot` object—or attached `attr(p, "subplots")` on multi-panel
#' `ggpubr::ggarrange` composites—and extracts the standardized time-series
#' dataset, any evaluated long-term (`geom_gls()`) or short-term (`geom_lm()`)
#' trend statistics, and grouped summary metrics. Issues non-blocking warnings
#' if the input plot does not conform to `ecodata` plotting standards.
#'
#' @param p A `ggplot` (or `ggarrange`) object returned by an `ecodata` plotting function.
#' @param drop_cols Character vector of internal plotting helper columns to remove
#'   from the extracted `$data` table. Defaults to `c("hline")`.
#'
#' @return A named `list` with three elements:
#' \describe{
#'   \item{data}{A standardized `data.frame` with `Time`, active grouping columns, `Value`, and optional `Units` ordered first.}
#'   \item{stats}{A `data.frame` of long-term and short-term trend statistics matched to active grouping columns (empty `data.frame()` if no trend layers are present).}
#'   \item{summary}{A `data.frame` containing per-group summary metrics (`n`, `min`, `q25`, `median`, `q75`, `max`, `mean`, `sd`, `recent_year`, and `recent_value`).}
#' }
#'
#' @export
#'
#' @examples
#' \dontrun{
#' p <- ecodata::plot_gsi()
#' out <- get_plot_stats(p)
#' out$stats
#' out$summary
#' }
get_plot_stats <- function(p, drop_cols = c("hline")) {
  warn_plotting_standards(p, label = "plot")

  if (!inherits(p, "ggplot")) {
    return(list(
      data = data.frame(),
      stats = data.frame(),
      summary = data.frame()
    ))
  }

  extract_one <- function(p_obj, lbl = "plot") {
    subplots <- attr(p_obj, "subplots")
    if (!is.null(subplots) && is.list(subplots)) {
      res <- lapply(seq_along(subplots), function(i) {
        sp <- subplots[[i]]
        attr(sp, "subplots") <- NULL
        warn_plotting_standards(sp, label = sprintf("%s[[%d]]", lbl, i))
        extract_one(sp, lbl = sprintf("%s[[%d]]", lbl, i))
      })
      return(list(
        data = dplyr::distinct(dplyr::bind_rows(lapply(res, `[[`, "data"))),
        stats = dplyr::bind_rows(lapply(res, `[[`, "stats"))
      ))
    }

    plot_df <- validate_plot_df(p_obj$data, drop_cols = drop_cols, label = lbl)
    group_cols <- match_group_cols(names(plot_df))
    stats_df <- extract_trend_stats(p_obj, plot_df, group_cols)
    list(data = plot_df, stats = stats_df)
  }

  core <- extract_one(p, lbl = "plot")
  group_cols <- match_group_cols(names(core$data))

  list(
    data = core$data,
    stats = core$stats,
    summary = summarize_plot_data(core$data, group_cols)
  )
}
