library(ggplot2)
library(dplyr)
library(tibble)

# Ensure your updated shortTermTrend.R is loaded in the current session:
# source("R/shortTermTrend.R")

# ---------------------------------------------------------------------------
# 1. Generate synthetic time-series datasets targeting each branch
# ---------------------------------------------------------------------------
years <- 2012:2026

# Case 1: Steep, clean linear trend -> both AR1 bootstrap & OLS have p < 0.05
# Expected: Solid line (linetype = 1 / "solid")
set.seed(101)
df_case1 <- tibble(
  Time = years,
  Value = 0.8 * seq_along(years) + rnorm(length(years), sd = 0.25)
)

# Case 2: Autocorrelated drift -> AR1 boot p >= 0.10, OLS p < 0.03
# Expected: Dashed line (linetype = 2 / "dashed")
find_case2_series <- function(n_boot = 199) {
  for (s in 1:500) {
    set.seed(s)
    e <- rnorm(10, sd = 0.35)
    y <- numeric(10)
    y[1] <- e[1]
    for (t in 2:10) {
      y[t] <- 0.85 * y[t - 1] + 0.12 + e[t]
    }

    d_win <- data.frame(x = 1:10, y = y)
    ols_p <- as.numeric(summary(lm(y ~ x, data = d_win))$coefficients[
      "x",
      "Pr(>|t|)"
    ])

    if (!is.na(ols_p) && ols_p < 0.03) {
      set.seed(1234) # match internal seed used inside StatLM
      ar1_res <- try(
        arfit::fit_real_data(d_win, nBootSims = n_boot),
        silent = TRUE
      )
      ar1_p <- if (!inherits(ar1_res, "try-error")) {
        as.numeric(ar1_res$pValue)[1]
      } else {
        NA_real_
      }

      if (!is.na(ar1_p) && ar1_p >= 0.10) {
        full_df <- tibble(
          Time = years,
          Value = c(rep(y[1], 5) + rnorm(5, sd = 0.2), y)
        )
        return(list(data = full_df, seed = s, ols_p = ols_p, ar1_p = ar1_p))
      }
    }
  }
  stop(
    "Could not find a synthetic series separating AR1 boot and OLS p-values."
  )
}

case2_sim <- find_case2_series(n_boot = 199)
df_case2 <- case2_sim$data

# Case 3: Pure stationary noise -> neither significant -> No line
set.seed(303)
df_case3 <- tibble(
  Time = years,
  Value = c(
    rnorm(5, sd = 0.5),
    c(0.4, -0.3, 0.2, -0.5, 0.3, -0.1, 0.4, -0.4, 0.1, -0.2)
  )
)

# Edge Case 5: Missing intermediate year (NA gap inside 10-year window)
df_case5_na <- df_case1 |>
  mutate(Value = ifelse(Time == 2021, NA_real_, Value))

# ---------------------------------------------------------------------------
# 2. Helper to safely inspect built geom_lm layer from a ggplot object
# ---------------------------------------------------------------------------
normalize_lty <- function(x) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) {
    return(NA_character_)
  }
  val <- as.character(x[1])
  if (val %in% c("1", "solid")) {
    return("solid")
  }
  if (val %in% c("2", "dashed", "22", "44")) {
    return("dashed")
  }
  val
}

inspect_geom_lm <- function(p, lm_layer_index = 3) {
  built <- ggplot_build(p)
  ld <- built$data[[lm_layer_index]]

  if (is.null(ld) || nrow(ld) == 0) {
    return(list(
      plotted = FALSE,
      n_rows = 0L,
      linetype = NA_character_,
      pval = NA_real_,
      xmin = NA_real_,
      xmax = NA_real_,
      slope_dir = "none"
    ))
  }

  raw_pval <- if ("pval" %in% names(ld) && !is.null(ld$pval)) {
    suppressWarnings(as.numeric(ld$pval[1]))
  } else {
    NA_real_
  }

  slope_dir <- if (ld$y[1] < ld$y[which.max(ld$x)]) "positive" else "negative"

  list(
    plotted = TRUE,
    n_rows = nrow(ld),
    linetype = normalize_lty(ld$linetype),
    pval = if (length(raw_pval) == 1) raw_pval else NA_real_,
    xmin = as.numeric(min(ld$x, na.rm = TRUE)),
    xmax = as.numeric(max(ld$x, na.rm = TRUE)),
    slope_dir = slope_dir
  )
}

build_test_plot <- function(
  df,
  n = 10,
  nBootSamples = 199,
  pValThreshold = 0.05
) {
  ggplot(df, aes(x = Time, y = Value)) +
    geom_line(color = "grey50") +
    geom_point(size = 1.8) +
    geom_lm(n = n, nBootSamples = nBootSamples, pValThreshold = pValThreshold) +
    theme_bw()
}

# ---------------------------------------------------------------------------
# 3. Execute tests and verify assertions
# ---------------------------------------------------------------------------
p1 <- build_test_plot(
  df_case1,
  n = 10,
  nBootSamples = 199,
  pValThreshold = 0.05
)
p2 <- build_test_plot(
  df_case2,
  n = 10,
  nBootSamples = 199,
  pValThreshold = 0.05
)
p3 <- build_test_plot(
  df_case3,
  n = 10,
  nBootSamples = 199,
  pValThreshold = 0.05
)
p4_strict <- build_test_plot(
  df_case2,
  n = 10,
  nBootSamples = 199,
  pValThreshold = 1e-6
)
p4_loose <- build_test_plot(
  df_case2,
  n = 10,
  nBootSamples = 199,
  pValThreshold = 0.95
)
p5_na <- build_test_plot(
  df_case5_na,
  n = 10,
  nBootSamples = 199,
  pValThreshold = 0.05
)
p6_short <- build_test_plot(
  df_case1,
  n = 6,
  nBootSamples = 199,
  pValThreshold = 0.05
)

res_list <- list(
  r1 = inspect_geom_lm(p1),
  r2 = inspect_geom_lm(p2),
  r3 = inspect_geom_lm(p3),
  r4_strict = inspect_geom_lm(p4_strict),
  r4_loose = inspect_geom_lm(p4_loose),
  r5_na = inspect_geom_lm(p5_na),
  r6_short = inspect_geom_lm(p6_short)
)

pvals_num <- vapply(res_list, function(x) as.numeric(x$pval[1]), numeric(1))

results_tbl <- tibble(
  Test_Case = c(
    "1. Significant AR1 boot (p < 0.05) -> Solid line",
    "2. Non-sig AR1 boot + Sig OLS (p < 0.05) -> Dashed line",
    "3. Flat noise (neither significant) -> No line",
    "4a. Custom pValThreshold = 1e-6 -> Suppresses Case 2 line",
    "4b. Custom pValThreshold = 0.95 -> Promotes Case 2 to Solid AR1",
    "5. NA gap inside 10-yr window -> Handled cleanly without crash",
    "6. n <= nlimit (n = 6) -> No line plotted"
  ),
  Plotted = vapply(res_list, `[[`, logical(1), "plotted"),
  Linetype = vapply(res_list, `[[`, character(1), "linetype"),
  Reported_Pval = round(pvals_num, 4),
  Pass = c(
    isTRUE(res_list$r1$plotted) &&
      identical(res_list$r1$linetype, "solid") &&
      res_list$r1$xmin == 2017 &&
      res_list$r1$xmax == 2026,
    isTRUE(res_list$r2$plotted) &&
      identical(res_list$r2$linetype, "dashed") &&
      res_list$r2$xmin == 2017 &&
      res_list$r2$xmax == 2026,
    isFALSE(res_list$r3$plotted) && res_list$r3$n_rows == 0L,
    isFALSE(res_list$r4_strict$plotted),
    isTRUE(res_list$r4_loose$plotted) &&
      identical(res_list$r4_loose$linetype, "solid"),
    isTRUE(res_list$r5_na$plotted) &&
      res_list$r5_na$linetype %in% c("solid", "dashed"),
    isFALSE(res_list$r6_short$plotted)
  )
)

cat(sprintf(
  "\nCase 2 calibration (seed = %d): AR1 boot p = %.4f | OLS p = %.4f\n\n",
  case2_sim$seed,
  case2_sim$ar1_p,
  case2_sim$ols_p
))
print(results_tbl, n = Inf, width = Inf)

if (all(results_tbl$Pass)) {
  message("\nALL SHORT-TERM TREND TESTS PASSED.")
} else {
  stop("One or more short-term trend assertions failed! Check `results_tbl`.")
}
