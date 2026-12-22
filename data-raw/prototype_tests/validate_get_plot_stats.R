library(ecodata)
library(dplyr)
library(purrr)
library(tibble)

# Ensure the refactored get_plot_stats() (and ECODATA_GROUP_COLS) is loaded:
# source("R/get_plot_stats.R")

# Fallback if ECODATA_GROUP_COLS is not exported into global env
if (!exists("ECODATA_GROUP_COLS", inherits = TRUE)) {
  ECODATA_GROUP_COLS <- tryCatch(
    get("ECODATA_GROUP_COLS", envir = asNamespace("ecodata")),
    error = function(e) c("Var", "EPU", "Source", "Season")
  )
}

# Optional exclusion list for non-timeseries/spatial plots we intentionally skip
EXCLUDED_TARGETS <- c(
  # "stock_status", "wind_port"
)
EXCLUDED_TARGETS <- unique(sub("^plot_", "", EXCLUDED_TARGETS))

# ---------------------------------------------------------------------------
# 1. Discover exported plot_* functions and map their associated ecodata objects
# ---------------------------------------------------------------------------
pkg_env <- asNamespace("ecodata")
pkg_exports <- getNamespaceExports("ecodata")
pkg_datasets <- sub(" .*$", "", data(package = "ecodata")$results[, "Item"])

plot_fns <- setdiff(grep("^plot_", pkg_exports, value = TRUE), "plot_setup")
plot_targets <- setdiff(sort(sub("^plot_", "", plot_fns)), EXCLUDED_TARGETS)

# Resolve primary + secondary ecodata tabular datasets associated with plot_<target>
get_associated_datasets <- function(target) {
  fn_nm <- paste0("plot_", target)
  fn_obj <- tryCatch(get(fn_nm, envir = pkg_env), error = function(e) NULL)

  refs <- character(0)
  if (target %in% pkg_datasets) {
    refs <- c(refs, target)
  }

  if (is.function(fn_obj)) {
    body_syms <- all.names(body(fn_obj), unique = TRUE)
    refs <- unique(c(refs, intersect(pkg_datasets, body_syms)))
  }

  # Keep only tabular data.frames (exclude sf / Spatial shapefiles)
  keep <- vapply(
    refs,
    function(nm) {
      obj <- tryCatch(get(nm, envir = pkg_env), error = function(e) NULL)
      is.data.frame(obj) && !inherits(obj, c("sf", "Spatial"))
    },
    logical(1)
  )

  refs[keep]
}

# ---------------------------------------------------------------------------
# 2. Expected Contract Constants
# ---------------------------------------------------------------------------
EXPECTED_LIST_NAMES <- c("data", "stats", "summary")
REQUIRED_DATA_COLS <- c("Time", "Var", "EPU", "Value") # Units is optional metadata
REQUIRED_STATS_COLS <- c(
  "type",
  "model",
  "aicc",
  "pval",
  "pval_chi2",
  "slope",
  "is_winning_model",
  "is_plotted"
)
REQUIRED_SUMMARY_COLS <- c(
  "n",
  "min",
  "q25",
  "median",
  "q75",
  "max",
  "mean",
  "sd"
)

SKIP_ANNOTATION_GEOMS <- c(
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

# ---------------------------------------------------------------------------
# 3. Diagnostic Audit of Plotting Standards (Standards 1 - 5) on `p`
# ---------------------------------------------------------------------------
audit_plotting_standards <- function(p, target, assoc_datasets, res_or_err) {
  violations <- character(0)
  fixes <- character(0)

  # Standard 4A: Pure ggplot return
  if (!inherits(p, "ggplot")) {
    violations <- c(violations, "Std 4: Did not return a `ggplot` object")
    fixes <- c(
      fixes,
      sprintf(
        "Refactor `plot_%s()` to return a `ggplot` object (received `%s`).",
        target,
        paste(class(p), collapse = "/")
      )
    )
    return(list(violations = violations, fixes = fixes))
  }

  # Standard 5: Multi-panel ggarrange composite missing attr(p, "subplots")
  subplots <- attr(p, "subplots")
  is_composite <- (inherits(p, "ggarrange") ||
    ((is.null(p$data) || length(p$data) == 0) &&
      !is.data.frame(p$data) &&
      length(p$layers) <= 1))

  if (is_composite && (is.null(subplots) || !is.list(subplots))) {
    violations <- c(
      violations,
      "Std 5: Composite `ggarrange` missing `attr(p, 'subplots')`"
    )
    fixes <- c(
      fixes,
      sprintf(
        "In `plot_%s()`, attach `attr(p, 'subplots') <- list(p1, p2, ...)` before returning `p`.",
        target
      )
    )
    return(list(violations = violations, fixes = fixes))
  }

  panels_to_check <- if (!is.null(subplots) && is.list(subplots)) {
    subplots
  } else {
    list(p)
  }

  for (idx in seq_along(panels_to_check)) {
    sp <- panels_to_check[[idx]]
    panel_lbl <- if (length(panels_to_check) > 1) {
      paste0("subplot[[", idx, "]]")
    } else {
      "plot"
    }

    if (!inherits(sp, "ggplot")) {
      violations <- c(
        violations,
        sprintf(
          "Std 5: %s in `attr(p, 'subplots')` is not a `ggplot`",
          panel_lbl
        )
      )
      fixes <- c(
        fixes,
        sprintf(
          "Ensure every element of `attr(p, 'subplots')` in `plot_%s()` is a `ggplot`.",
          target
        )
      )
      next
    }

    # Standard 1: Required core columns in ggplot(data = ...)
    if (!is.data.frame(sp$data) || nrow(sp$data) == 0) {
      violations <- c(
        violations,
        sprintf("Std 1 & 2: %s has empty `ggplot(data = ...)`", panel_lbl)
      )
      fixes <- c(
        fixes,
        sprintf(
          "Pass the primary indicator table directly into `ggplot(data = df)` in `plot_%s()` instead of only inside `geom_*(data = ...)`.",
          target
        )
      )
    } else {
      d_cols <- names(sp$data)
      miss_core <- c(
        setdiff(c("Time", "Var", "EPU"), d_cols),
        if (!any(c("Value", "Mean") %in% d_cols)) "Value/Mean" else character(0)
      )
      if (length(miss_core) > 0) {
        violations <- c(
          violations,
          sprintf(
            "Std 1: %s missing core column(s) [%s]",
            panel_lbl,
            paste(miss_core, collapse = ", ")
          )
        )
        fixes <- c(
          fixes,
          sprintf(
            "Preserve `%s` in `group_by()` / `mutate()` before calling `ggplot(data = ...)` in `plot_%s()`.",
            paste(miss_core, collapse = ", "),
            target
          )
        )
      }

      # Check if `Units` existed in source ecodata dataset(s) but was dropped during wrangling
      src_has_units <- any(vapply(
        assoc_datasets,
        function(nm) {
          "Units" %in% names(get(nm, envir = pkg_env))
        },
        logical(1)
      ))
      if (src_has_units && !("Units" %in% d_cols)) {
        violations <- c(
          violations,
          sprintf(
            "Std 1 (Units): %s dropped `Units` present in `ecodata::%s`",
            panel_lbl,
            target
          )
        )
        fixes <- c(
          fixes,
          sprintf(
            "Include `Units` in `group_by()` / `select()` inside `plot_%s()` so unit metadata is preserved.",
            target
          )
        )
      }
    }

    # Standard 2 & Standard 4B: Layer-level checks
    for (l_idx in seq_along(sp$layers)) {
      lyr <- sp$layers[[l_idx]]
      geom_cls <- class(lyr$geom)[1]

      # Std 2: Secondary time-series data passed directly into a data geom layer
      if (
        is.data.frame(lyr$data) &&
          nrow(lyr$data) > 0 &&
          !inherits(lyr$geom, c(SKIP_ANNOTATION_GEOMS, "GeomGLS", "GeomLM"))
      ) {
        is_band_only <- inherits(
          lyr$geom,
          c("GeomRibbon", "GeomErrorbar", "GeomLinerange", "GeomPointrange")
        ) &&
          !any(c("Value", "Mean") %in% names(lyr$data))

        # Flag if layer dataset differs from sp$data
        is_distinct_series <- !is.data.frame(sp$data) ||
          !identical(nrow(lyr$data), nrow(sp$data)) ||
          !identical(names(lyr$data), names(sp$data))

        if (!is_band_only && is_distinct_series) {
          violations <- c(
            violations,
            sprintf(
              "Std 2: %s layer %d (%s) passes separate `data = ...`",
              panel_lbl,
              l_idx,
              geom_cls
            )
          )
          fixes <- c(
            fixes,
            sprintf(
              "Pre-combine secondary series using `bind_rows()` with a `Source` column into `ggplot(data = df)` instead of `%s(data = ...)` in `plot_%s()`.",
              geom_cls,
              target
            )
          )
        }
      }

      # Std 4B: Fixed `linetype` hardcoded inside geom_lm() or geom_gls()
      if (
        inherits(lyr$geom, c("GeomLM", "GeomGLS")) ||
          inherits(lyr$stat, c("StatLM", "StatGLS"))
      ) {
        all_params <- c(lyr$aes_params, lyr$geom_params, lyr$stat_params)
        if (
          "linetype" %in% names(all_params) && !is.null(all_params$linetype)
        ) {
          violations <- c(
            violations,
            sprintf(
              "Std 4: %s layer %d (%s) hardcodes fixed `linetype`",
              panel_lbl,
              l_idx,
              geom_cls
            )
          )
          fixes <- c(
            fixes,
            sprintf(
              "Remove fixed `linetype = ...` from `geom_lm()`/`geom_gls()` in `plot_%s()` so dynamic significance linetypes work.",
              target
            )
          )
        }
      }
    }

    # Helper: Safely extract variable names from quosures, formulas, strings, or constants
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

    # Standard 3: Unregistered discrete grouping aesthetics not in ECODATA_GROUP_COLS
    discrete_aes <- c("group", "colour", "color", "fill", "linetype", "shape")
    extract_mapped_cols <- function(m) {
      if (is.null(m)) {
        return(character(0))
      }
      keep <- intersect(names(m), discrete_aes)
      unlist(lapply(keep, function(k) safe_extract_vars(m[[k]])))
    }
    mapped_syms <- extract_mapped_cols(sp$mapping)
    for (lyr in sp$layers) {
      if (!inherits(lyr$geom, SKIP_ANNOTATION_GEOMS)) {
        mapped_syms <- c(mapped_syms, extract_mapped_cols(lyr$mapping))
      }
    }
    facet_p <- sp$facet$params
    if (!is.null(facet_p)) {
      for (sl in c("facets", "rows", "cols")) {
        slot_val <- facet_p[[sl]]
        if (!is.null(slot_val)) {
          if (is.list(slot_val)) {
            mapped_syms <- c(
              mapped_syms,
              unlist(lapply(slot_val, safe_extract_vars))
            )
          } else {
            mapped_syms <- c(mapped_syms, safe_extract_vars(slot_val))
          }
        }
      }
    }
    if (is.data.frame(sp$data)) {
      mapped_in_df <- intersect(unique(mapped_syms), names(sp$data))
      unapproved_grps <- setdiff(
        mapped_in_df,
        c(ECODATA_GROUP_COLS, "Time", "Value", "Mean", "Units")
      )
      if (length(unapproved_grps) > 0) {
        violations <- c(
          violations,
          sprintf(
            "Std 3: %s groups/facets by non-standard column(s) [%s]",
            panel_lbl,
            paste(unapproved_grps, collapse = ", ")
          )
        )
        fixes <- c(
          fixes,
          sprintf(
            "Rename `[%s]` in `plot_%s()` to a standard column (`Var`, `Source`, `Season`) or add it to `ECODATA_GROUP_COLS`.",
            paste(unapproved_grps, collapse = ", "),
            target
          )
        )
      }
    }
  }

  list(
    violations = unique(violations),
    fixes = unique(fixes)
  )
}

# ---------------------------------------------------------------------------
# 4. Compare Output Groupings Against Source `ecodata` Data Objects (Goal #3)
# ---------------------------------------------------------------------------
audit_ecodata_object_alignment <- function(res, target, assoc_datasets) {
  if (length(assoc_datasets) == 0) {
    return(list(
      ok = TRUE,
      expected_obj_groups = "<no_tabular_dataset>",
      actual_groups = paste(
        setdiff(names(res$summary), REQUIRED_SUMMARY_COLS),
        collapse = ","
      ),
      notes = "No direct tabular ecodata object matched"
    ))
  }

  # Collect ECODATA_GROUP_COLS present across associated package datasets
  raw_objs <- lapply(assoc_datasets, get, envir = pkg_env)
  names(raw_objs) <- assoc_datasets

  primary_nm <- if (target %in% assoc_datasets) target else assoc_datasets[1]
  primary_df <- raw_objs[[primary_nm]]

  expected_grps <- intersect(ECODATA_GROUP_COLS, names(primary_df))
  # If multiple ecodata datasets are combined in this plot, `Source` is expected
  if (length(assoc_datasets) > 1 && "Source" %in% names(res$data)) {
    expected_grps <- unique(c(
      intersect(c("Var", "EPU"), expected_grps),
      "Source",
      setdiff(expected_grps, c("Var", "EPU"))
    ))
  }

  actual_grps <- setdiff(names(res$summary), REQUIRED_SUMMARY_COLS)
  issues <- character(0)

  # A. Were any expected grouping columns from ecodata::<target> dropped in $data/$summary?
  dropped_grps <- setdiff(expected_grps, actual_grps)
  if (length(dropped_grps) > 0) {
    issues <- c(
      issues,
      sprintf(
        "Dropped dataset grouping col(s) [%s] from `ecodata::%s`",
        paste(dropped_grps, collapse = ","),
        primary_nm
      )
    )
  }

  # B. Are there extra grouping columns in $summary not in ecodata::<target>?
  # (`Source` is valid whenever multiple series/datasets are stacked)
  extra_grps <- setdiff(actual_grps, c(expected_grps, "Source"))
  if (length(extra_grps) > 0) {
    issues <- c(
      issues,
      sprintf(
        "Extra grouping col(s) [%s] not in `ecodata::%s`",
        paste(extra_grps, collapse = ","),
        primary_nm
      )
    )
  }

  # C. Value-level domain check: are plotted EPU values valid or derived aggregations?
  if ("EPU" %in% intersect(names(res$data), names(primary_df))) {
    raw_epus <- unique(as.character(primary_df$EPU[!is.na(primary_df$EPU)]))
    plot_epus <- unique(as.character(res$data$EPU[!is.na(res$data$EPU)]))
    novel_epus <- setdiff(plot_epus, c(raw_epus, "All", "ALL", "Shelf", "NE"))
    if (length(novel_epus) > 0 && length(assoc_datasets) == 1) {
      issues <- c(
        issues,
        sprintf(
          "Plotted EPU values [%s] not found in `ecodata::%s`",
          paste(head(novel_epus, 3), collapse = ","),
          primary_nm
        )
      )
    }
  }

  list(
    ok = length(issues) == 0,
    expected_obj_groups = paste(expected_grps, collapse = ","),
    actual_groups = paste(actual_grps, collapse = ","),
    notes = if (length(issues) == 0) "OK" else paste(issues, collapse = " | ")
  )
}

# ---------------------------------------------------------------------------
# 5. Master Validator for a Single Plot Variation
# ---------------------------------------------------------------------------
classify_error <- function(msg) {
  if (grepl("Missing required column", msg)) {
    return("failed_std1_missing_cols")
  }
  if (grepl("`plot\\$data` is empty", msg)) {
    return("failed_std2_or_std5_empty_data")
  }
  if (grepl("composite `ggarrange`", msg)) {
    return("failed_std5_ggarrange_no_subplots")
  }
  if (grepl("expects a `ggplot`|Expected a `ggplot`", msg)) {
    return("failed_std4_not_ggplot")
  }
  "unexpected_runtime_error"
}

validate_single_plot <- function(p, target, call_str, assoc_datasets) {
  res <- tryCatch(
    suppressWarnings(get_plot_stats(p)),
    error = function(e) e
  )

  std_audit <- audit_plotting_standards(p, target, assoc_datasets, res)
  stds_met <- length(std_audit$violations) == 0

  # Case A: get_plot_stats() threw a fail-fast validation error
  if (inherits(res, "error")) {
    err_code <- classify_error(res$message)
    if (length(std_audit$violations) == 0) {
      std_audit$violations <- paste0("Runtime error: ", res$message)
      std_audit$fixes <- paste0(
        "Inspect `",
        call_str,
        "` for `get_plot_stats()` compatibility."
      )
    }

    return(tibble(
      target = target,
      call = call_str,
      associated_datasets = paste(assoc_datasets, collapse = ","),
      outcome = err_code,
      check_1_structure_ok = FALSE,
      check_2_groupings_ok = FALSE,
      check_3_dataset_match_ok = FALSE,
      check_4_standards_met = FALSE,
      expected_dataset_groups = NA_character_,
      actual_output_groups = NA_character_,
      structure_issues = res$message,
      grouping_issues = NA_character_,
      dataset_match_issues = NA_character_,
      standards_violated = paste(std_audit$violations, collapse = " | "),
      recommended_fixes = paste(std_audit$fixes, collapse = " | ")
    ))
  }

  # =========================================================================
  # CHECK 1: Return Data Structure & Canonical Column Schema
  # =========================================================================
  struct_issues <- character(0)

  if (
    !is.list(res) ||
      is.data.frame(res) ||
      !identical(names(res), EXPECTED_LIST_NAMES)
  ) {
    struct_issues <- c(
      struct_issues,
      "Return is not `list(data, stats, summary)`"
    )
  } else {
    if (!is.data.frame(res$data) || nrow(res$data) == 0) {
      struct_issues <- c(struct_issues, "$data is empty or not a data.frame")
    } else {
      d_cols <- names(res$data)
      miss_d <- setdiff(REQUIRED_DATA_COLS, d_cols)
      if (length(miss_d) > 0) {
        struct_issues <- c(
          struct_issues,
          sprintf("$data missing [%s]", paste(miss_d, collapse = ","))
        )
      }
      if ("Mean" %in% d_cols && !"Value" %in% d_cols) {
        struct_issues <- c(
          struct_issues,
          "$data did not rename `Mean` -> `Value`"
        )
      }
      if ("hline" %in% d_cols) {
        struct_issues <- c(
          struct_issues,
          "$data retained dropped helper `hline`"
        )
      }
      active_g <- intersect(ECODATA_GROUP_COLS, d_cols)
      expected_lead <- unique(c(
        "Time",
        active_g,
        "Value",
        intersect("Units", d_cols)
      ))
      actual_lead <- d_cols[seq_along(expected_lead)]
      if (!identical(actual_lead, expected_lead)) {
        struct_issues <- c(
          struct_issues,
          sprintf(
            "$data col order [%s] != expected [%s]",
            paste(actual_lead, collapse = ","),
            paste(expected_lead, collapse = ",")
          )
        )
      }
    }

    if (!is.data.frame(res$stats)) {
      struct_issues <- c(struct_issues, "$stats is not a data.frame")
    } else if (nrow(res$stats) > 0) {
      tail_s <- tail(names(res$stats), length(REQUIRED_STATS_COLS))
      if (!identical(tail_s, REQUIRED_STATS_COLS)) {
        struct_issues <- c(
          struct_issues,
          "$stats trailing metric columns mismatch"
        )
      }
    }

    if (!is.data.frame(res$summary) || nrow(res$summary) == 0) {
      struct_issues <- c(struct_issues, "$summary is empty or not a data.frame")
    } else {
      tail_sum <- tail(names(res$summary), length(REQUIRED_SUMMARY_COLS))
      if (!identical(tail_sum, REQUIRED_SUMMARY_COLS)) {
        struct_issues <- c(
          struct_issues,
          "$summary trailing metric columns mismatch"
        )
      }
    }
  }

  # =========================================================================
  # CHECK 2: Grouping Correctness & Consistency Across $data, $stats, $summary
  # =========================================================================
  grp_issues <- character(0)
  expected_active_groups <- intersect(ECODATA_GROUP_COLS, names(res$data))
  summary_groups <- setdiff(names(res$summary), REQUIRED_SUMMARY_COLS)

  if (!identical(summary_groups, expected_active_groups)) {
    grp_issues <- c(
      grp_issues,
      sprintf(
        "$summary groups [%s] != active ECODATA_GROUP_COLS [%s]",
        paste(summary_groups, collapse = ","),
        paste(expected_active_groups, collapse = ",")
      )
    )
  }
  if ("Units" %in% summary_groups) {
    grp_issues <- c(grp_issues, "`Units` leaked into grouping columns")
  }
  if (any(grepl("(SD|SE|CV)$", summary_groups))) {
    grp_issues <- c(
      grp_issues,
      "Uncertainty helper (*SD/*SE/*CV) leaked into grouping columns"
    )
  }

  # Check for NAs in grouping keys of $summary and duplicate group combinations
  if (length(summary_groups) > 0 && nrow(res$summary) > 0) {
    na_grp_sum <- summary_groups[
      colSums(is.na(res$summary[, summary_groups, drop = FALSE])) > 0
    ]
    if (length(na_grp_sum) > 0) {
      grp_issues <- c(
        grp_issues,
        sprintf(
          "$summary has NA in group key(s) [%s]",
          paste(na_grp_sum, collapse = ",")
        )
      )
    }
    if (anyDuplicated(res$summary[, summary_groups, drop = FALSE]) > 0) {
      grp_issues <- c(
        grp_issues,
        "$summary has duplicate rows for the same group key"
      )
    }
  }

  # When trends exist, $stats must have identical grouping columns & join cleanly to $summary
  if (is.data.frame(res$stats) && nrow(res$stats) > 0) {
    stats_groups <- setdiff(names(res$stats), REQUIRED_STATS_COLS)
    if (!identical(stats_groups, summary_groups)) {
      grp_issues <- c(
        grp_issues,
        sprintf(
          "$stats groups [%s] != $summary groups [%s]",
          paste(stats_groups, collapse = ","),
          paste(summary_groups, collapse = ",")
        )
      )
    } else if (length(stats_groups) > 0) {
      na_grp_st <- stats_groups[
        colSums(is.na(res$stats[, stats_groups, drop = FALSE])) > 0
      ]
      if (length(na_grp_st) > 0) {
        grp_issues <- c(
          grp_issues,
          sprintf(
            "$stats has NA in group key(s) [%s]",
            paste(na_grp_st, collapse = ",")
          )
        )
      }
      unmatched_stats <- suppressMessages(
        dplyr::anti_join(res$stats, res$summary, by = stats_groups)
      )
      if (nrow(unmatched_stats) > 0) {
        grp_issues <- c(
          grp_issues,
          sprintf(
            "%d row(s) in $stats failed to match a group key in $summary",
            nrow(unmatched_stats)
          )
        )
      }
    }
  }

  # =========================================================================
  # CHECK 3: Grouping Columns Match Associated `ecodata` Data Object
  # =========================================================================
  obj_align <- audit_ecodata_object_alignment(res, target, assoc_datasets)

  c1 <- length(struct_issues) == 0
  c2 <- length(grp_issues) == 0
  c3 <- obj_align$ok
  c4 <- stds_met

  outcome_lbl <- if (c1 && c2 && c3 && c4) {
    "passed_all"
  } else if (c1 && c2 && !c4) {
    "extracted_but_violates_standards"
  } else if (c1 && c2 && !c3) {
    "extracted_with_dataset_group_diff"
  } else {
    "supported_with_schema_or_group_flags"
  }

  tibble(
    target = target,
    call = call_str,
    associated_datasets = paste(assoc_datasets, collapse = ","),
    outcome = outcome_lbl,
    check_1_structure_ok = c1,
    check_2_groupings_ok = c2,
    check_3_dataset_match_ok = c3,
    check_4_standards_met = c4,
    expected_dataset_groups = obj_align$expected_obj_groups,
    actual_output_groups = obj_align$actual_groups,
    structure_issues = if (c1) "OK" else paste(struct_issues, collapse = " | "),
    grouping_issues = if (c2) "OK" else paste(grp_issues, collapse = " | "),
    dataset_match_issues = obj_align$notes,
    standards_violated = if (c4) {
      "NONE"
    } else {
      paste(std_audit$violations, collapse = " | ")
    },
    recommended_fixes = if (c4) {
      "NONE"
    } else {
      paste(std_audit$fixes, collapse = " | ")
    }
  )
}

# ---------------------------------------------------------------------------
# 6. Execute Across All Exported plot_* Functions & Variations
# ---------------------------------------------------------------------------
SHORT_TERM_N <- 10

test_results <- map_dfr(plot_targets, function(tgt) {
  message("Auditing plot_", tgt)
  assoc_ds <- get_associated_datasets(tgt)

  call_strings <- tryCatch(
    ecodata::create_all_plots(
      ecodata_name = tgt,
      write_only = TRUE,
      print = FALSE,
      n = SHORT_TERM_N
    ),
    error = function(e) NULL
  )

  plots <- tryCatch(
    suppressWarnings(suppressMessages(
      ecodata::create_all_plots(
        ecodata_name = tgt,
        write_only = FALSE,
        print = FALSE,
        n = SHORT_TERM_N
      )
    )),
    error = function(e) e
  )

  if (inherits(plots, "error") || length(plots) == 0) {
    fn_obj <- get(paste0("plot_", tgt), envir = pkg_env)
    fn_args <- if ("n" %in% names(formals(fn_obj))) {
      paste0("n = ", SHORT_TERM_N)
    } else {
      ""
    }
    fn_call <- paste0("ecodata::plot_", tgt, "(", fn_args, ")")

    single_res <- tryCatch(
      suppressWarnings(suppressMessages(eval(parse(text = fn_call)))),
      error = function(e2) e2
    )

    if (inherits(single_res, "error")) {
      return(tibble(
        target = tgt,
        call = fn_call,
        associated_datasets = paste(assoc_ds, collapse = ","),
        outcome = "plot_execution_error",
        check_1_structure_ok = NA,
        check_2_groupings_ok = NA,
        check_3_dataset_match_ok = NA,
        check_4_standards_met = FALSE,
        expected_dataset_groups = NA_character_,
        actual_output_groups = NA_character_,
        structure_issues = paste0("PLOT_EXECUTION_ERROR: ", single_res$message),
        grouping_issues = NA_character_,
        dataset_match_issues = NA_character_,
        standards_violated = "Plot threw error during execution",
        recommended_fixes = paste0(
          "Fix runtime error in `",
          fn_call,
          "`: ",
          single_res$message
        )
      ))
    }

    plots <- list(single_res)
    call_strings <- list(fn_call)
  }

  map2_dfr(
    plots,
    call_strings,
    ~ validate_single_plot(
      .x,
      target = tgt,
      call_str = .y,
      assoc_datasets = assoc_ds
    )
  )
})

# ---------------------------------------------------------------------------
# 7. Summary Reports & Contributor Remediation Punch-List
# ---------------------------------------------------------------------------
cat("\n=== 1. Outcome Breakdown Across All Plot Variations ===\n")
print(test_results |> count(outcome, sort = TRUE), n = Inf)

evaluated <- test_results |> filter(outcome != "plot_execution_error")
n_eval <- max(nrow(evaluated), 1L)

scorecard <- tibble(
  Criterion = c(
    "Total plot variations evaluated (excluding plot runtime errors)",
    "1. Structure valid (`list(data, stats, summary)` & canonical column order)",
    "2. Groupings consistent (`$stats` == `$summary` keys, 1:1 join, zero NA keys)",
    "3. Grouping columns match associated `ecodata::<dataset>` object",
    "4. Meets all 5 contributor plotting standards",
    "FULLY COMPLIANT (Checks 1 + 2 + 3 + 4)"
  ),
  Pass_Count = c(
    nrow(evaluated),
    sum(evaluated$check_1_structure_ok, na.rm = TRUE),
    sum(evaluated$check_2_groupings_ok, na.rm = TRUE),
    sum(evaluated$check_3_dataset_match_ok, na.rm = TRUE),
    sum(evaluated$check_4_standards_met, na.rm = TRUE),
    sum(
      evaluated$check_1_structure_ok &
        evaluated$check_2_groupings_ok &
        evaluated$check_3_dataset_match_ok &
        evaluated$check_4_standards_met,
      na.rm = TRUE
    )
  ),
  Pass_Rate = c(
    "100.0%",
    sprintf(
      "%.1f%%",
      100 * sum(evaluated$check_1_structure_ok, na.rm = TRUE) / n_eval
    ),
    sprintf(
      "%.1f%%",
      100 * sum(evaluated$check_2_groupings_ok, na.rm = TRUE) / n_eval
    ),
    sprintf(
      "%.1f%%",
      100 * sum(evaluated$check_3_dataset_match_ok, na.rm = TRUE) / n_eval
    ),
    sprintf(
      "%.1f%%",
      100 * sum(evaluated$check_4_standards_met, na.rm = TRUE) / n_eval
    ),
    sprintf(
      "%.1f%%",
      100 *
        sum(
          evaluated$check_1_structure_ok &
            evaluated$check_2_groupings_ok &
            evaluated$check_3_dataset_match_ok &
            evaluated$check_4_standards_met,
          na.rm = TRUE
        ) /
        n_eval
    )
  )
)

cat("\n=== 2. Four-Point Validation Scorecard ===\n")
print(scorecard, width = Inf)

# Function-level remediation punch-list (deduplicated per plot_* target)
standards_punchlist <- test_results |>
  filter(
    !check_4_standards_met |
      !check_3_dataset_match_ok |
      !check_2_groupings_ok |
      !check_1_structure_ok
  ) |>
  group_by(target, associated_datasets) |>
  summarise(
    n_failing_calls = n(),
    outcomes = paste(unique(outcome), collapse = ", "),
    expected_groups = first(
      na.omit(expected_dataset_groups),
      default = NA_character_
    ),
    actual_groups = first(
      na.omit(actual_output_groups),
      default = NA_character_
    ),
    dataset_group_diff = paste(
      unique(dataset_match_issues[
        dataset_match_issues != "OK" & !is.na(dataset_match_issues)
      ]),
      collapse = " || "
    ),
    standards_violated = paste(
      unique(standards_violated[
        standards_violated != "NONE" & !is.na(standards_violated)
      ]),
      collapse = " || "
    ),
    how_to_fix = paste(
      unique(recommended_fixes[
        recommended_fixes != "NONE" & !is.na(recommended_fixes)
      ]),
      collapse = " || "
    ),
    .groups = "drop"
  ) |>
  arrange(target)

cat(sprintf(
  "\n=== 3. Remediation Punch-List (%d plot_* functions needing updates) ===\n",
  nrow(standards_punchlist)
))
print(
  standards_punchlist |>
    select(
      target,
      outcomes,
      standards_violated,
      dataset_group_diff,
      how_to_fix
    ),
  n = 50,
  width = Inf
)

# Write full detailed results and actionable punch-list CSVs
readr::write_csv(test_results, "ecodata_plot_stats_validation_full.csv")
readr::write_csv(
  standards_punchlist,
  "ecodata_plotting_standards_punchlist.csv"
)
