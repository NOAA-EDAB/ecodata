library(ecodata)
library(dplyr)
library(purrr)
library(tibble)

# Ensure the revised get_plot_stats() is loaded if not yet installed in ecodata:
# source("R/get_plot_stats.R")

# 1. Discover all exported plot_* functions in ecodata
pkg_exports <- getNamespaceExports("ecodata")
plot_fns <- setdiff(grep("^plot_", pkg_exports, value = TRUE), "plot_setup")
plot_targets <- sort(sub("^plot_", "", plot_fns))

# Expected schemas aligned with the strict get_plot_stats(p, drop_cols = c("hline")) contract
EXPECTED_LIST_NAMES <- c("data", "stats", "summary")
REQUIRED_DATA_COLS <- c("Time", "Var", "EPU", "Value", "Units")
CANONICAL_DATA_ORDER <- c("Time", "Var", "EPU", "Source", "Value", "Units")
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

# Helper: Categorize fail-fast stop() messages from get_plot_stats()
classify_error <- function(msg) {
  if (grepl("Missing required column\\(s\\)", msg)) {
    return("unsupported_missing_cols")
  }
  if (grepl("composite `ggarrange`", msg)) {
    return("unsupported_ggarrange_no_attr")
  }
  if (grepl("Expected a `ggplot` object", msg)) {
    return("non_ggplot_return")
  }
  if (grepl("No extractable data layers", msg)) {
    return("unsupported_no_data_layers")
  }
  "unexpected_runtime_error"
}

# Helper: Identify columns containing NAs (optionally masking structural long/short stat padding)
find_na_cols <- function(df, ignore_structural_stats_pad = FALSE) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0 || ncol(df) == 0) {
    return(character(0))
  }

  check_df <- df
  if (
    ignore_structural_stats_pad &&
      all(c("type", "aicc", "pval_chi2") %in% names(check_df))
  ) {
    is_long <- !is.na(check_df$type) & check_df$type == "long"
    is_short <- !is.na(check_df$type) & check_df$type == "short"
    check_df$pval_chi2[is_long] <- 0
    check_df$aicc[is_short] <- 0
  }

  na_counts <- colSums(is.na(check_df))
  bad_cols <- na_counts[na_counts > 0]
  if (length(bad_cols) == 0) {
    return(character(0))
  }
  paste0(names(bad_cols), "(", bad_cols, ")")
}

# Helper: Validate a single plot variation through get_plot_stats(p)
validate_plot_stats <- function(p, target, call_str) {
  res <- tryCatch(
    suppressWarnings(get_plot_stats(p)),
    error = function(e) e
  )

  # Handle fail-fast validation errors cleanly
  if (inherits(res, "error")) {
    err_type <- classify_error(res$message)
    missing_cols <- if (err_type == "unsupported_missing_cols") {
      sub(
        "^.*Missing required column\\(s\\) in [^:]+: (.*)\\.$",
        "\\1",
        res$message
      )
    } else {
      NA_character_
    }

    return(tibble(
      target = target,
      call = call_str,
      plot_class = paste(class(p), collapse = "/"),
      outcome = err_type,
      missing_required_cols = missing_cols,
      check_1_structure_ok = FALSE,
      check_2_colnames_ok = FALSE,
      check_3_no_unexpected_na = FALSE,
      check_3_strict_zero_na = FALSE,
      structure_issues = res$message,
      colname_issues = NA_character_,
      na_issues = NA_character_
    ))
  }

  struct_issues <- character()
  col_issues <- character()
  na_issues <- character()

  # =========================================================================
  # CHECK 1: Expected list structure & element types
  # =========================================================================
  if (!is.list(res) || is.data.frame(res)) {
    struct_issues <- c(struct_issues, "Return object is not a plain list")
  } else {
    if (!identical(names(res), EXPECTED_LIST_NAMES)) {
      struct_issues <- c(
        struct_issues,
        paste0(
          "List names [",
          paste(names(res), collapse = ","),
          "] != [data,stats,summary]"
        )
      )
    }
    if (!is.data.frame(res$data) || nrow(res$data) == 0) {
      struct_issues <- c(struct_issues, "$data is NULL or 0-row")
    }
    if (!is.data.frame(res$stats)) {
      struct_issues <- c(struct_issues, "$stats is not a data.frame")
    }
    if (!is.data.frame(res$summary) || nrow(res$summary) == 0) {
      struct_issues <- c(
        struct_issues,
        "$summary is not a non-empty data.frame"
      )
    }
  }

  # =========================================================================
  # CHECK 2: Column names and canonical column ordering in $data, $stats, $summary
  # =========================================================================
  if (is.list(res) && identical(names(res), EXPECTED_LIST_NAMES)) {
    # 2A. $data columns (Time, Var, EPU, [Source], Value, Units must all exist & lead in order)
    if (is.data.frame(res$data) && nrow(res$data) > 0) {
      d_cols <- names(res$data)
      missing_d <- setdiff(REQUIRED_DATA_COLS, d_cols)
      if (length(missing_d) > 0) {
        col_issues <- c(
          col_issues,
          paste0(
            "$data missing required [",
            paste(missing_d, collapse = ","),
            "]"
          )
        )
      }
      if ("Mean" %in% d_cols && !"Value" %in% d_cols) {
        col_issues <- c(col_issues, "$data failed to rename 'Mean' to 'Value'")
      }
      if ("hline" %in% d_cols) {
        col_issues <- c(col_issues, "$data retained dropped helper col 'hline'")
      }

      expected_prefix <- intersect(CANONICAL_DATA_ORDER, d_cols)
      actual_prefix <- d_cols[seq_along(expected_prefix)]
      if (!identical(actual_prefix, expected_prefix)) {
        col_issues <- c(
          col_issues,
          paste0(
            "$data leading cols [",
            paste(actual_prefix, collapse = ","),
            "] != expected [",
            paste(expected_prefix, collapse = ","),
            "]"
          )
        )
      }
    }

    # 2B. $stats columns (when trend layers were evaluated)
    if (is.data.frame(res$stats) && nrow(res$stats) > 0) {
      s_cols <- names(res$stats)
      missing_s <- setdiff(REQUIRED_STATS_COLS, s_cols)
      if (length(missing_s) > 0) {
        col_issues <- c(
          col_issues,
          paste0("$stats missing [", paste(missing_s, collapse = ","), "]")
        )
      } else {
        tail_s <- tail(s_cols, length(REQUIRED_STATS_COLS))
        if (!identical(tail_s, REQUIRED_STATS_COLS)) {
          col_issues <- c(
            col_issues,
            "$stats metric columns out of expected order"
          )
        }
      }
    }

    # 2C. $summary columns (Units must NOT be a grouping column; metrics must trail in exact order)
    if (is.data.frame(res$summary) && nrow(res$summary) > 0) {
      sum_cols <- names(res$summary)
      missing_sum <- setdiff(REQUIRED_SUMMARY_COLS, sum_cols)
      if (length(missing_sum) > 0) {
        col_issues <- c(
          col_issues,
          paste0("$summary missing [", paste(missing_sum, collapse = ","), "]")
        )
      } else {
        tail_sum <- tail(sum_cols, length(REQUIRED_SUMMARY_COLS))
        if (!identical(tail_sum, REQUIRED_SUMMARY_COLS)) {
          col_issues <- c(
            col_issues,
            "$summary metric columns out of expected order"
          )
        }
      }

      grp_cols <- setdiff(sum_cols, REQUIRED_SUMMARY_COLS)
      if ("Units" %in% grp_cols) {
        col_issues <- c(col_issues, "$summary erroneously grouped by 'Units'")
      }
      if (is.data.frame(res$data) && !all(grp_cols %in% names(res$data))) {
        col_issues <- c(
          col_issues,
          "$summary contains grouping cols absent from $data"
        )
      }
    }
  }

  # =========================================================================
  # CHECK 3: No NA fields across $data, $stats, and $summary
  # =========================================================================
  strict_zero_na <- TRUE
  if (is.list(res) && identical(names(res), EXPECTED_LIST_NAMES)) {
    data_nas <- find_na_cols(res$data, ignore_structural_stats_pad = FALSE)
    stats_nas_unexp <- find_na_cols(
      res$stats,
      ignore_structural_stats_pad = TRUE
    )
    stats_nas_strict <- find_na_cols(
      res$stats,
      ignore_structural_stats_pad = FALSE
    )
    summary_nas <- find_na_cols(
      res$summary,
      ignore_structural_stats_pad = FALSE
    )

    if (length(data_nas) > 0) {
      na_issues <- c(
        na_issues,
        paste0("$data NAs: ", paste(data_nas, collapse = ", "))
      )
    }
    if (length(stats_nas_unexp) > 0) {
      na_issues <- c(
        na_issues,
        paste0("$stats NAs: ", paste(stats_nas_unexp, collapse = ", "))
      )
    }
    if (length(summary_nas) > 0) {
      na_issues <- c(
        na_issues,
        paste0("$summary NAs: ", paste(summary_nas, collapse = ", "))
      )
    }

    strict_zero_na <- (length(data_nas) == 0) &&
      (length(stats_nas_strict) == 0) &&
      (length(summary_nas) == 0)
  } else {
    strict_zero_na <- FALSE
  }

  c1 <- length(struct_issues) == 0
  c2 <- length(col_issues) == 0
  c3 <- length(na_issues) == 0

  tibble(
    target = target,
    call = call_str,
    plot_class = paste(class(p), collapse = "/"),
    outcome = if (c1 && c2 && c3) "passed_all" else "supported_with_flags",
    missing_required_cols = NA_character_,
    check_1_structure_ok = c1,
    check_2_colnames_ok = c2,
    check_3_no_unexpected_na = c3,
    check_3_strict_zero_na = strict_zero_na,
    structure_issues = if (c1) "OK" else paste(struct_issues, collapse = " | "),
    colname_issues = if (c2) "OK" else paste(col_issues, collapse = " | "),
    na_issues = if (c3) "OK" else paste(na_issues, collapse = " | ")
  )
}

# 2. Run across every plot_* function and variation with n = 10
SHORT_TERM_N <- 10

test_results <- map_dfr(plot_targets, function(tgt) {
  message("Validating get_plot_stats on: plot_", tgt)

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

  # Fallback for plot_* functions with no attributes attached
  if (inherits(plots, "error") || length(plots) == 0) {
    fn_obj <- get(paste0("plot_", tgt), envir = asNamespace("ecodata"))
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
        plot_class = "plot_error",
        outcome = "plot_execution_error",
        missing_required_cols = NA_character_,
        check_1_structure_ok = NA,
        check_2_colnames_ok = NA,
        check_3_no_unexpected_na = NA,
        check_3_strict_zero_na = NA,
        structure_issues = paste0("PLOT_EXECUTION_ERROR: ", single_res$message),
        colname_issues = NA_character_,
        na_issues = NA_character_
      ))
    }

    plots <- list(single_res)
    call_strings <- list(fn_call)
  }

  map2_dfr(
    plots,
    call_strings,
    ~ validate_plot_stats(.x, target = tgt, call_str = .y)
  )
})

# 3. Overall Outcome Breakdown (Supported vs. Fail-Fast Guardrails)
cat("\n=== Outcome Breakdown Across All Plot Variations ===\n")
print(test_results |> count(outcome, sort = TRUE))

# 4. Detailed Validation Scorecard on Supported Plots (where get_plot_stats succeeded)
supported_runs <- test_results |>
  filter(outcome %in% c("passed_all", "supported_with_flags"))

n_supp <- max(nrow(supported_runs), 1L)

validation_summary <- tibble(
  Check = c(
    "Total plot variations evaluated",
    "Supported plots (passed strict schema gate)",
    "1. Structure valid (list of data, stats, summary)",
    "2. Column names & ordering valid (Units excluded from summary groups)",
    "3a. Zero unexpected NAs (allowing long/short stat padding)",
    "3b. Strict zero NAs anywhere in data, stats, or summary",
    "ALL CHECKS PASSED (1 + 2 + 3a)"
  ),
  Count = c(
    nrow(test_results),
    nrow(supported_runs),
    sum(supported_runs$check_1_structure_ok, na.rm = TRUE),
    sum(supported_runs$check_2_colnames_ok, na.rm = TRUE),
    sum(supported_runs$check_3_no_unexpected_na, na.rm = TRUE),
    sum(supported_runs$check_3_strict_zero_na, na.rm = TRUE),
    sum(
      supported_runs$check_1_structure_ok &
        supported_runs$check_2_colnames_ok &
        supported_runs$check_3_no_unexpected_na,
      na.rm = TRUE
    )
  ),
  Rate_Among_Supported = c(
    NA_character_,
    "100.0%",
    sprintf(
      "%.1f%%",
      100 * sum(supported_runs$check_1_structure_ok, na.rm = TRUE) / n_supp
    ),
    sprintf(
      "%.1f%%",
      100 * sum(supported_runs$check_2_colnames_ok, na.rm = TRUE) / n_supp
    ),
    sprintf(
      "%.1f%%",
      100 * sum(supported_runs$check_3_no_unexpected_na, na.rm = TRUE) / n_supp
    ),
    sprintf(
      "%.1f%%",
      100 * sum(supported_runs$check_3_strict_zero_na, na.rm = TRUE) / n_supp
    ),
    sprintf(
      "%.1f%%",
      100 *
        sum(
          supported_runs$check_1_structure_ok &
            supported_runs$check_2_colnames_ok &
            supported_runs$check_3_no_unexpected_na,
          na.rm = TRUE
        ) /
        n_supp
    )
  )
)

cat("\n=== Validation Scorecard (Supported Plots) ===\n")
print(validation_summary)

# 5. Punch-list of unsupported plots and the exact columns they are missing
unsupported_punchlist <- test_results |>
  filter(grepl("^unsupported_", outcome)) |>
  distinct(target, outcome, missing_required_cols, structure_issues)

cat("\n=== Unsupported Plot Punch-List ===\n")
print(unsupported_punchlist, n = 50)

readr::write_csv(test_results, "ecodata_get_plot_stats_strict_validation.csv")
readr::write_csv(
  unsupported_punchlist,
  "ecodata_unsupported_plots_punchlist.csv"
)
