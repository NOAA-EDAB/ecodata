#' Extract and standardize underlying data from an ecodata ggplot object
#'
#' Extracts plotted datasets directly from a `ggplot` object—or from attached
#' `attr(p, "subplots")` on multi-panel `ggpubr::ggarrange` plots—and normalizes
#' them into a consistent schema (`Time`, `Var`, `EPU`, `Source`, `Value`, `Units`).
#'
#' @param p A `ggplot` (or `ggarrange`) object returned by an `ecodata` plot function.
#' @param var Character string. Optional fallback `Var` name if missing from data.
#' @param epu Character string. Optional fallback `EPU` name if missing from data.
#' @param units Character string. Optional fallback `Units` string if missing from data.
#' @param value_col Character string. Primary measurement column to rename to `"Value"`
#'   if `"Value"` is not present. Default is `"Value"` (also auto-detects `"Mean"`).
#' @param drop_cols Character vector of internal plotting helper columns to strip.
#'   Default is `c("hline")`.
#'
#' @return A standardized `data.frame` (or `tibble`), or `NULL` if no data can be extracted.
#' @export
get_plot_data <- function(
  p,
  var = NULL,
  epu = NULL,
  units = NULL,
  value_col = "Value",
  drop_cols = c("hline")
) {
  if (!inherits(p, "ggplot")) {
    return(NULL)
  }

  # Pull optional series names attached via attr(p, "series") <- c("NEFSC", "NEAMAP")
  series_labels <- attr(p, "series")

  # 1. Handle multi-panel subplots recursively, passing down series_labels
  subplots <- attr(p, "subplots")
  if (!is.null(subplots) && is.list(subplots)) {
    parent_units <- units
    if (is.null(parent_units) && !is.null(p$layers) && length(p$layers) > 0) {
      for (lyr in p$layers) {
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

    combined <- purrr::imap_dfr(subplots, function(sp, idx) {
      attr(sp, "subplots") <- NULL
      if (is.null(attr(sp, "series")) && !is.null(series_labels)) {
        attr(sp, "series") <- series_labels
      }
      out <- get_plot_data(
        sp,
        var = var,
        epu = epu,
        units = parent_units,
        value_col = value_col,
        drop_cols = drop_cols
      )
      if (
        !is.null(out) &&
          is.character(idx) &&
          nzchar(idx) &&
          !"Var" %in% names(out)
      ) {
        out$Var <- idx
      }
      out
    })

    return(dplyr::distinct(combined))
  }

  # Helper to standardize individual layer dataframes (including annotate() x/y vectors)
  normalize_layer_df <- function(d, source_label = NULL) {
    d <- dplyr::ungroup(d)

    # If layer came from annotate("line", x = ..., y = ...), map x -> Time and y -> Value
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

  # 2. Gather base data + distinct overlay layer dataframes
  raw_datasets <- list()
  if (is.data.frame(p$data) && nrow(p$data) > 0) {
    raw_datasets[[1]] <- p$data
  }

  for (i in seq_along(p$layers)) {
    lyr <- p$layers[[i]]
    ld <- lyr$data

    # Skip non-series annotation shapes (shaded rects, text labels, hlines/vlines)
    is_non_series_annot <- inherits(
      lyr$geom,
      c(
        "GeomRect",
        "GeomText",
        "GeomLabel",
        "GeomHline",
        "GeomVline",
        "GeomCustomAnn"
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
    return(NULL)
  }

  # 3. Assign Source names from attr(p, "series") if provided, or default fallback
  if (length(raw_datasets) == 1 && is.null(series_labels)) {
    df <- normalize_layer_df(raw_datasets[[1]], source_label = NULL)
  } else {
    default_names <- c(
      "primary",
      paste0("overlay_", seq_len(max(0, length(raw_datasets) - 1)))
    )
    if (!is.null(series_labels)) {
      # Overwrite defaults up to the number of labels supplied
      idx <- seq_len(min(length(series_labels), length(default_names)))
      default_names[idx] <- series_labels[idx]
    }
    names(raw_datasets) <- default_names
    df <- purrr::imap_dfr(raw_datasets, normalize_layer_df)
  }

  # 4. Backfill metadata
  fallback_var <- if (!is.null(var)) var else p$labels$title
  fallback_units <- if (!is.null(units)) units else p$labels$y

  if (
    !"Var" %in% names(df) &&
      is.character(fallback_var) &&
      length(fallback_var) == 1 &&
      nzchar(fallback_var)
  ) {
    df$Var <- fallback_var
  }
  if (!"EPU" %in% names(df) && !is.null(epu)) {
    df$EPU <- epu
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
  dplyr::select(df, dplyr::all_of(core_cols), dplyr::everything())
}
