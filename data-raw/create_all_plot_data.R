library(ecodata)
library(dplyr)
library(purrr)
library(tibble)
library(rlang)

# Make sure get_plot_data() is loaded in your environment if not yet built into ecodata:
# source("R/get_plot_data.R")

# 1. Map all prebuilt data objects and exported plot_* functions in ecodata
pkg_data <- data(package = "ecodata")$results[, "Item"]
pkg_exports <- getNamespaceExports("ecodata")
plot_fns <- setdiff(grep("^plot_", pkg_exports, value = TRUE), "plot_setup")
plot_targets <- sub("^plot_", "", plot_fns)
all_targets <- sort(unique(c(pkg_data, plot_targets)))

# Helper: Extract resolved (x, y) coordinate pairs from a layer or dataset
extract_xy_pairs <- function(df, layer_mapping = NULL, base_mapping = NULL) {
  if (!is.data.frame(df) || nrow(df) == 0) {
    return(NULL)
  }

  # If auditing get_plot_data() output directly, use standardized Time & Value if present
  if (is.null(layer_mapping) && is.null(base_mapping)) {
    if (all(c("Time", "Value") %in% names(df))) {
      xy <- tibble::tibble(
        x = as.character(df$Time),
        y = as.character(df$Value)
      ) |>
        dplyr::filter(!is.na(x) & !is.na(y)) |>
        dplyr::distinct()
      return(if (nrow(xy) > 0) xy else NULL)
    }
    return(NULL)
  }

  eff_map <- base_mapping
  if (!is.null(layer_mapping)) {
    for (nm in names(layer_mapping)) {
      eff_map[[nm]] <- layer_mapping[[nm]]
    }
  }
  if (is.null(eff_map$x) || is.null(eff_map$y)) {
    return(NULL)
  }

  xy <- tryCatch(
    {
      x_val <- rlang::eval_tidy(eff_map$x, data = df)
      y_val <- rlang::eval_tidy(eff_map$y, data = df)
      tibble::tibble(
        x = as.character(x_val),
        y = as.character(y_val)
      ) |>
        dplyr::filter(!is.na(x) & !is.na(y)) |>
        dplyr::distinct()
    },
    error = function(e) NULL
  )

  if (is.null(xy) || nrow(xy) == 0) {
    return(NULL)
  }
  xy
}

# Helper: Check if a candidate layer's series is already present in a reference dataframe
is_same_series <- function(cand_df, cand_xy, ref_df, ref_xy = NULL) {
  if (!is.data.frame(ref_df) || nrow(ref_df) == 0) {
    return(FALSE)
  }

  cand_clean <- dplyr::ungroup(cand_df) |>
    dplyr::mutate(dplyr::across(dplyr::where(is.factor), as.character))
  ref_clean <- dplyr::ungroup(ref_df) |>
    dplyr::mutate(dplyr::across(dplyr::where(is.factor), as.character))

  # Normalize common value renames so we recognize Mean/y after get_plot_data renames them to Value
  cand_norm <- cand_clean
  if (!"Time" %in% names(cand_norm) && "x" %in% names(cand_norm)) {
    cand_norm <- dplyr::rename(cand_norm, Time = x)
  }
  if (!"Value" %in% names(cand_norm)) {
    if ("Mean" %in% names(cand_norm)) {
      cand_norm <- dplyr::rename(cand_norm, Value = Mean)
    } else if ("y" %in% names(cand_norm)) {
      cand_norm <- dplyr::rename(cand_norm, Value = y)
    }
  }

  # 1. Exact dataframe match
  if (isTRUE(all.equal(cand_clean, ref_clean, check.attributes = FALSE))) {
    return(TRUE)
  }

  # 2. Subset match on shared columns (handles both raw p$data and combined get_plot_data output)
  shared_cols <- setdiff(intersect(names(cand_norm), names(ref_clean)), "hline")
  if (length(shared_cols) >= 2) {
    unmatched <- tryCatch(
      suppressMessages(dplyr::anti_join(
        dplyr::select(cand_norm, dplyr::all_of(shared_cols)),
        dplyr::select(ref_clean, dplyr::all_of(shared_cols)),
        by = shared_cols
      )),
      error = function(e) NULL
    )
    if (!is.null(unmatched) && nrow(unmatched) == 0) {
      return(TRUE)
    }
  }

  # 3. Coordinate (x, y) subset match (excludes geom_point + geom_line of same series)
  if (!is.null(cand_xy) && !is.null(ref_xy)) {
    unmatched_xy <- dplyr::anti_join(cand_xy, ref_xy, by = c("x", "y"))
    if (nrow(unmatched_xy) == 0) {
      return(TRUE)
    }
  }

  FALSE
}

# Helper: Collect all distinct series layers actually drawn on plot `p`
collect_distinct_plot_layers <- function(p) {
  distinct_layers <- list()

  if (is.data.frame(p$data) && nrow(p$data) > 0) {
    distinct_layers[[1]] <- list(
      desc = paste0("Base p$data (n=", nrow(p$data), ")"),
      data = p$data,
      xy = extract_xy_pairs(p$data, NULL, p$mapping)
    )
  }

  for (i in seq_along(p$layers)) {
    lyr <- p$layers[[i]]
    ld <- lyr$data
    geom_class <- class(lyr$geom)[1]

    is_chrome_or_stat <- inherits(
      lyr$geom,
      c(
        "GeomRect",
        "GeomHline",
        "GeomVline",
        "GeomText",
        "GeomLabel",
        "GeomCustomAnn",
        "GeomGLS",
        "GeomLM"
      )
    )

    if (is.data.frame(ld) && nrow(ld) > 0 && !is_chrome_or_stat) {
      cand_xy <- extract_xy_pairs(ld, lyr$mapping, p$mapping)
      already_seen <- any(vapply(
        distinct_layers,
        function(prev) is_same_series(ld, cand_xy, prev$data, prev$xy),
        logical(1)
      ))

      if (!already_seen) {
        distinct_layers[[length(distinct_layers) + 1]] <- list(
          desc = paste0(
            "Layer ",
            i,
            " (",
            geom_class,
            ", n=",
            nrow(ld),
            ": ",
            paste(names(ld), collapse = ","),
            ")"
          ),
          data = ld,
          xy = cand_xy
        )
      }
    }
  }

  distinct_layers
}

# Helper: Evaluate ANY extracted dataframe (`p$data` OR `get_plot_data(p)`) on Flags 1, 2, & 3
evaluate_extracted_df <- function(
  extracted_df,
  p,
  distinct_layers,
  aes_strings,
  is_gpd = FALSE
) {
  issues <- character()

  # Catch extraction runtime error if get_plot_data failed (e.g., incompatible column types across layers)
  if (inherits(extracted_df, "error")) {
    return(list(
      flag_1 = TRUE,
      flag_2 = TRUE,
      flag_3 = length(distinct_layers) > 0,
      cols = NA_character_,
      summary = paste0("EXTRACTION_ERROR: ", extracted_df$message)
    ))
  }

  # --- FLAG 1: Absent data ---
  has_data <- is.data.frame(extracted_df) && nrow(extracted_df) > 0
  flag_1 <- !has_data
  if (flag_1) {
    if (inherits(p, "ggarrange")) {
      issues <- c(issues, "1_ABSENT: ggarrange without subplots attr")
    } else {
      issues <- c(issues, "1_ABSENT: empty/NULL data")
    }
  }

  # --- FLAG 2: Ambiguous or missing canonical columns ---
  flag_2 <- FALSE
  cols <- if (has_data) names(extracted_df) else character()

  if (has_data) {
    missing_canonical <- setdiff(c("Time", "Var", "EPU", "Value"), cols)
    nonstandard_val <- !"Value" %in% cols
    generic_names <- intersect(
      c(
        "x",
        "y",
        "group",
        "color",
        "colour",
        "fill",
        "Val",
        "Var1",
        "stat",
        "value",
        "variable"
      ),
      cols
    )
    # Flag generic fallback Source names ("primary" / "overlay_1") if multiple series lack attr(p, "series")
    generic_source <- is_gpd &&
      "Source" %in% cols &&
      any(grepl("^(primary|overlay_\\d+)$", unique(extracted_df$Source)))

    inline_group_transforms <- if (!is_gpd) {
      grep("^(colour|color|fill|group)=.*\\(", aes_strings, value = TRUE)
    } else {
      character()
    }

    ambig_reasons <- character()
    if (nonstandard_val) {
      ambig_reasons <- c(ambig_reasons, "no 'Value' col")
    }
    if (length(missing_canonical) > 0) {
      ambig_reasons <- c(
        ambig_reasons,
        paste0("missing [", paste(missing_canonical, collapse = ","), "]")
      )
    }
    if (length(generic_names) > 0) {
      ambig_reasons <- c(
        ambig_reasons,
        paste0("generic cols [", paste(generic_names, collapse = ","), "]")
      )
    }
    if (generic_source) {
      ambig_reasons <- c(
        ambig_reasons,
        "generic Source labels (needs attr(p,'series'))"
      )
    }
    if (length(inline_group_transforms) > 0) {
      ambig_reasons <- c(
        ambig_reasons,
        paste0(
          "inline aes [",
          paste(inline_group_transforms, collapse = ","),
          "]"
        )
      )
    }

    if (length(ambig_reasons) > 0) {
      flag_2 <- TRUE
      issues <- c(
        issues,
        paste0("2_AMBIGUOUS: ", paste(ambig_reasons, collapse = "; "))
      )
    }
  }

  # --- FLAG 3: Plotted series layers missing from extracted_df ---
  ext_xy <- if (has_data) {
    if (is_gpd) {
      extract_xy_pairs(extracted_df)
    } else {
      extract_xy_pairs(extracted_df, NULL, p$mapping)
    }
  } else {
    NULL
  }

  missing_layers <- Filter(
    function(lyr_info) {
      !has_data ||
        !is_same_series(lyr_info$data, lyr_info$xy, extracted_df, ext_xy)
    },
    distinct_layers
  )

  # Note: When flag_1 is TRUE on a ggarrange object, distinct_layers on outer wrapper is 0,
  # so only flag missing layers when distinct_layers exist and weren't captured
  flag_3 <- length(missing_layers) > 0
  if (flag_3) {
    desc <- paste(
      vapply(missing_layers, `[[`, character(1), "desc"),
      collapse = " ; "
    )
    issues <- c(
      issues,
      paste0("3_MISSING_LAYERS (", length(missing_layers), "): ", desc)
    )
  }

  list(
    flag_1 = flag_1,
    flag_2 = flag_2,
    flag_3 = flag_3,
    cols = if (has_data) paste(cols, collapse = ", ") else NA_character_,
    summary = if (length(issues) == 0) {
      "CLEAN"
    } else {
      paste(issues, collapse = " || ")
    }
  )
}

# Compare p$data vs get_plot_data(p) on a single plot object
audit_plot_comparison <- function(p, target, call_str) {
  if (!inherits(p, "ggplot")) {
    return(tibble(
      target = target,
      call = call_str,
      return_class = paste(class(p), collapse = "/"),
      pdata_flag1_absent = TRUE,
      pdata_flag2_ambig = NA,
      pdata_flag3_layers = NA,
      gpd_flag1_absent = TRUE,
      gpd_flag2_ambig = NA,
      gpd_flag3_layers = NA,
      pdata_cols = NA_character_,
      gpd_cols = NA_character_,
      pdata_issues = paste0("Non-ggplot return (", class(p)[1], ")"),
      gpd_issues = paste0("Non-ggplot return (", class(p)[1], ")")
    ))
  }

  all_mappings <- Filter(
    Negate(is.null),
    c(list(p$mapping), lapply(p$layers, `[[`, "mapping"))
  )
  aes_strings <- unique(unlist(lapply(all_mappings, function(m) {
    vapply(
      names(m),
      function(k) paste0(k, "=", rlang::as_label(m[[k]])),
      character(1)
    )
  })))

  distinct_layers <- collect_distinct_plot_layers(p)

  # 1. Evaluate raw p$data
  raw_pdata <- if (is.data.frame(p$data)) p$data else NULL
  eval_pdata <- evaluate_extracted_df(
    raw_pdata,
    p,
    distinct_layers,
    aes_strings,
    is_gpd = FALSE
  )

  # 2. Evaluate get_plot_data(p) (automatically forwarding EPU from call_str if present, or testing raw)
  gpd_out <- tryCatch(
    suppressWarnings(get_plot_data(p)),
    error = function(e) e
  )
  eval_gpd <- evaluate_extracted_df(
    gpd_out,
    p,
    distinct_layers,
    aes_strings,
    is_gpd = TRUE
  )

  tibble(
    target = target,
    call = call_str,
    return_class = paste(class(p), collapse = "/"),
    pdata_flag1_absent = eval_pdata$flag_1,
    pdata_flag2_ambig = eval_pdata$flag_2,
    pdata_flag3_layers = eval_pdata$flag_3,
    gpd_flag1_absent = eval_gpd$flag_1,
    gpd_flag2_ambig = eval_gpd$flag_2,
    gpd_flag3_layers = eval_gpd$flag_3,
    pdata_cols = eval_pdata$cols,
    gpd_cols = eval_gpd$cols,
    pdata_issues = eval_pdata$summary,
    gpd_issues = eval_gpd$summary
  )
}

# 2. Run across all plot_* functions via create_all_plots()
comparison_audit <- map_dfr(all_targets, function(tgt) {
  has_data_obj <- tgt %in% pkg_data
  has_plot_fn <- tgt %in% plot_targets

  if (!has_plot_fn) {
    return(tibble(
      target = tgt,
      has_prebuilt_data = has_data_obj,
      call = NA_character_,
      return_class = NA_character_,
      pdata_flag1_absent = NA,
      pdata_flag2_ambig = NA,
      pdata_flag3_layers = NA,
      gpd_flag1_absent = NA,
      gpd_flag2_ambig = NA,
      gpd_flag3_layers = NA,
      pdata_cols = NA_character_,
      gpd_cols = NA_character_,
      pdata_issues = "No matching plot_* function",
      gpd_issues = "No matching plot_* function"
    ))
  }

  message("Auditing: plot_", tgt)

  call_strings <- tryCatch(
    ecodata::create_all_plots(
      ecodata_name = tgt,
      write_only = TRUE,
      print = FALSE
    ),
    error = function(e) NULL
  )

  plots <- tryCatch(
    suppressWarnings(suppressMessages(
      ecodata::create_all_plots(
        ecodata_name = tgt,
        write_only = FALSE,
        print = FALSE
      )
    )),
    error = function(e) e
  )

  if (inherits(plots, "error") || length(plots) == 0) {
    fn_call <- paste0("ecodata::plot_", tgt, "()")
    single_res <- tryCatch(
      suppressWarnings(suppressMessages(eval(parse(text = fn_call)))),
      error = function(e2) e2
    )

    if (inherits(single_res, "error")) {
      return(tibble(
        target = tgt,
        has_prebuilt_data = has_data_obj,
        call = fn_call,
        return_class = "error",
        pdata_flag1_absent = NA,
        pdata_flag2_ambig = NA,
        pdata_flag3_layers = NA,
        gpd_flag1_absent = NA,
        gpd_flag2_ambig = NA,
        gpd_flag3_layers = NA,
        pdata_cols = NA_character_,
        gpd_cols = NA_character_,
        pdata_issues = paste0("EXECUTION_ERROR: ", single_res$message),
        gpd_issues = paste0("EXECUTION_ERROR: ", single_res$message)
      ))
    }

    plots <- list(single_res)
    call_strings <- list(fn_call)
  }

  map2_dfr(
    plots,
    call_strings,
    ~ audit_plot_comparison(.x, target = tgt, call_str = .y)
  ) |>
    mutate(has_prebuilt_data = has_data_obj, .after = target)
})

# 3. Side-by-Side Scorecard: Raw p$data vs. get_plot_data(p)
valid_plots <- comparison_audit |>
  filter(
    !is.na(call),
    !return_class %in% c("error", "character", "flextable", "list")
  )

scorecard <- tibble(
  Metric = c(
    "Total ggplot variations audited",
    "100% Clean (0 flags)",
    "Flag 1: Absent data",
    "Flag 2: Ambiguous / missing core columns",
    "Flag 3: Missing secondary data layers"
  ),
  Raw_p_data = c(
    nrow(valid_plots),
    sum(
      !valid_plots$pdata_flag1_absent &
        !valid_plots$pdata_flag2_ambig &
        !valid_plots$pdata_flag3_layers,
      na.rm = TRUE
    ),
    sum(valid_plots$pdata_flag1_absent, na.rm = TRUE),
    sum(valid_plots$pdata_flag2_ambig, na.rm = TRUE),
    sum(valid_plots$pdata_flag3_layers, na.rm = TRUE)
  ),
  get_plot_data = c(
    nrow(valid_plots),
    sum(
      !valid_plots$gpd_flag1_absent &
        !valid_plots$gpd_flag2_ambig &
        !valid_plots$gpd_flag3_layers,
      na.rm = TRUE
    ),
    sum(valid_plots$gpd_flag1_absent, na.rm = TRUE),
    sum(valid_plots$gpd_flag2_ambig, na.rm = TRUE),
    sum(valid_plots$gpd_flag3_layers, na.rm = TRUE)
  )
) |>
  mutate(Resolved_Delta = Raw_p_data - get_plot_data)

print(scorecard)

# Save full side-by-side audit table
readr::write_csv(comparison_audit, "ecodata_pdata_vs_get_plot_data_audit.csv")

case2_issues <- comparison_audit |>
  filter(pdata_flag2_ambig == T & gpd_flag2_ambig == T) |>
  distinct(target, gpd_issues, gpd_issues, .keep_all = T) |>
  select(target, call, gpd_issues, gpd_cols)

write.csv(case2_issues, 'data-raw/ecodata_ambiguous_columns.csv')
