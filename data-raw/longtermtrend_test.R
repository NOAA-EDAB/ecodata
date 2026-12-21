library(ggplot2)
library(dplyr)
library(tibble)
library(nlme)
library(AICcmodavg)

# Ensure your updated LongTermTrend.R is loaded in the current session:
# source("R/LongTermTrend.R")

# ---------------------------------------------------------------------------
# 1. Generate synthetic time-series datasets targeting each branch
# ---------------------------------------------------------------------------
years_35 <- 1992:2026 # N = 35 (>= 30)
years_25 <- 2002:2026 # N = 25 (< 30)

# Helper: Evaluate exact OLS & AR1 ML LRT p-values and AICc matching StatGLS
eval_gls_models <- function(df) {
  d <- data.frame(x = df$Time, y = df$Value) |>
    dplyr::arrange(x) |>
    tidyr::complete(x = tidyr::full_seq(min(x):max(x), 1))

  c_norm <- nlme::gls(y ~ 1, data = d, na.action = na.omit)
  l_norm <- nlme::gls(y ~ x, data = d, na.action = na.omit)
  c_ar1 <- try(
    nlme::gls(
      y ~ 1,
      data = d,
      correlation = nlme::corAR1(form = ~x),
      na.action = na.omit
    ),
    silent = TRUE
  )
  l_ar1 <- try(
    nlme::gls(
      y ~ x,
      data = d,
      correlation = nlme::corAR1(form = ~x),
      na.action = na.omit
    ),
    silent = TRUE
  )

  ar1_ok <- !inherits(c_ar1, "try-error") && !inherits(l_ar1, "try-error")
  ols_p <- anova(
    update(c_norm, method = "ML"),
    update(l_norm, method = "ML")
  )$`p-value`[2]
  ar1_p <- if (ar1_ok) {
    anova(update(c_ar1, method = "ML"), update(l_ar1, method = "ML"))$`p-value`[
      2
    ]
  } else {
    NA_real_
  }

  list(
    ols_aicc = AICcmodavg::AICc(l_norm),
    ar1_aicc = if (ar1_ok) AICcmodavg::AICc(l_ar1) else NA_real_,
    ols_pval = as.numeric(ols_p),
    ar1_pval = as.numeric(ar1_p),
    ols_slope = as.numeric(coef(l_norm)[2]),
    ar1_slope = if (ar1_ok) as.numeric(coef(l_ar1)[2]) else NA_real_
  )
}

# Case 1: Clean positive trend (N = 35) -> Both OLS and AR1 p < 0.05
# Expected: Trendline plotted, positive slope
set.seed(101)
df_case1 <- tibble(
  Time = years_35,
  Value = 0.15 * seq_along(years_35) + rnorm(length(years_35), sd = 0.6)
)

# Case 2 (CRITICAL): Autocorrelated drift (N = 35) where:
#   - AR1 has LOWER AICc than OLS (old code picked AR1)
#   - AR1 p-value >= 0.10 (old code did NOT plot)
#   - OLS p-value < 0.02  (new code MUST plot using OLS fit)
find_ols_only_sig_series <- function(yrs) {
  n <- length(yrs)
  for (s in 1:500) {
    set.seed(s)
    e <- rnorm(n, sd = 0.5)
    y <- numeric(n)
    y[1] <- e[1]
    for (t in 2:n) {
      y[t] <- 0.82 * y[t - 1] + 0.04 + e[t]
    }

    cand <- tibble(Time = yrs, Value = y)
    m <- eval_gls_models(cand)

    if (
      !is.null(m) &&
        m$ar1_aicc < (m$ols_aicc - 4) &&
        m$ols_pval < 0.02 &&
        m$ar1_pval >= 0.12
    ) {
      return(list(data = cand, seed = s, metrics = m))
    }
  }
  stop("Could not find synthetic series separating OLS and AR1 GLS fits.")
}

case2_sim <- find_ols_only_sig_series(years_35)
df_case2 <- case2_sim$data

# Case 3 (Reverse check): Series where AR1 p < 0.05 (or flat), OLS p >= 0.10 -> No line
# Pure stationary noise (N = 35) -> OLS p >= 0.05 -> Expected: No line
set.seed(303)
df_case3 <- tibble(
  Time = years_35,
  Value = sin(seq_along(years_35) * 0.9) + rnorm(length(years_35), sd = 0.4)
)

# Case 4: Significant negative trend (N = 35) -> Verify negative slope direction
set.seed(404)
df_case4_neg <- tibble(
  Time = years_35,
  Value = -0.15 * seq_along(years_35) + rnorm(length(years_35), sd = 0.6)
)

# Case 5: Strong significant trend, but N < 30 (N = 25)
# Expected: Models fit silently (NO "N < 30" message), NO trendline plotted
set.seed(505)
df_case5_short <- tibble(
  Time = years_25,
  Value = 0.4 * seq_along(years_25) + rnorm(length(years_25), sd = 0.3)
)

# Case 6: Span >= 30 years via tidyr::complete() padding with intermediate NA gaps
# 28 observed rows spanning 35 calendar years (1992:2026 with 7 missing years)
# Note: StatGLS runs tidyr::complete() BEFORE checking nrow(data) >= 30
df_case6_gaps <- df_case1 |>
  filter(!Time %in% c(1998, 1999, 2005, 2010, 2015, 2020, 2021))

# ---------------------------------------------------------------------------
# 2. Helper to dynamically locate and inspect built GeomGLS layer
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

inspect_geom_gls <- function(p) {
  gls_idx <- which(vapply(
    p$layers,
    function(lyr) {
      inherits(lyr$geom, "GeomGLS") || inherits(lyr$stat, "StatGLS")
    },
    logical(1)
  ))[1]

  if (is.na(gls_idx)) {
    stop("No `geom_gls()` layer found on plot `p`.")
  }

  # Capture any console messages emitted during StatGLS$compute_group
  emitted_msgs <- character(0)
  built <- withCallingHandlers(
    ggplot_build(p),
    message = function(m) {
      emitted_msgs <<- c(emitted_msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )

  ld <- built$data[[gls_idx]]

  if (is.null(ld) || nrow(ld) == 0) {
    return(list(
      plotted = FALSE,
      n_rows = 0L,
      linetype = NA_character_,
      fitted_slope = NA_real_,
      xmin = NA_real_,
      xmax = NA_real_,
      slope_dir = "none",
      messages = emitted_msgs
    ))
  }

  # Estimate slope of the returned trendline endpoints to verify it matches OLS (not AR1)
  dx <- ld$x[which.max(ld$x)] - ld$x[which.min(ld$x)]
  dy <- ld$y[which.max(ld$x)] - ld$y[which.min(ld$x)]
  est_slope <- as.numeric(dy / dx)

  list(
    plotted = TRUE,
    n_rows = nrow(ld),
    linetype = normalize_lty(ld$linetype),
    fitted_slope = est_slope,
    xmin = as.numeric(min(ld$x, na.rm = TRUE)),
    xmax = as.numeric(max(ld$x, na.rm = TRUE)),
    slope_dir = if (dy > 0) "positive" else "negative",
    messages = emitted_msgs
  )
}

build_gls_plot <- function(df) {
  ggplot(df, aes(x = Time, y = Value)) +
    geom_line(color = "grey50") +
    geom_point(size = 1.8) +
    geom_gls() +
    theme_bw()
}

# ---------------------------------------------------------------------------
# 3. Execute tests and verify assertions
# ---------------------------------------------------------------------------
m1 <- eval_gls_models(df_case1)
m2 <- case2_sim$metrics
m3 <- eval_gls_models(df_case3)
m4 <- eval_gls_models(df_case4_neg)
m5 <- eval_gls_models(df_case5_short)
m6 <- eval_gls_models(df_case6_gaps)

res_list <- list(
  r1 = inspect_geom_gls(build_gls_plot(df_case1)),
  r2 = inspect_geom_gls(build_gls_plot(df_case2)),
  r3 = inspect_geom_gls(build_gls_plot(df_case3)),
  r4 = inspect_geom_gls(build_gls_plot(df_case4_neg)),
  r5 = inspect_geom_gls(build_gls_plot(df_case5_short)),
  r6 = inspect_geom_gls(build_gls_plot(df_case6_gaps))
)

results_tbl <- tibble(
  Test_Case = c(
    "1. N=35, Both OLS & AR1 sig -> Plots OLS line",
    "2. N=35, AR1 wins AICc (non-sig) + OLS sig -> Plots OLS line",
    "3. N=35, Stationary noise (OLS non-sig) -> No line",
    "4. N=35, Negative sig OLS trend -> Plots negative line",
    "5. N=25 (< 30), Steep sig trend -> No line & no 'N < 30' msg",
    "6. 35-yr span with 7 missing NA years -> Pads & plots cleanly"
  ),
  OLS_Pval = round(
    c(
      m1$ols_pval,
      m2$ols_pval,
      m3$ols_pval,
      m4$ols_pval,
      m5$ols_pval,
      m6$ols_pval
    ),
    4
  ),
  AR1_Pval = round(
    c(
      m1$ar1_pval,
      m2$ar1_pval,
      m3$ar1_pval,
      m4$ar1_pval,
      m5$ar1_pval,
      m6$ar1_pval
    ),
    4
  ),
  Plotted = vapply(res_list, `[[`, logical(1), "plotted"),
  Slope_Dir = vapply(res_list, `[[`, character(1), "slope_dir"),
  Fitted_Slope = round(vapply(res_list, `[[`, numeric(1), "fitted_slope"), 4),
  Pass = c(
    # 1. Plotted positive solid line matching exact OLS slope
    isTRUE(res_list$r1$plotted) &&
      res_list$r1$slope_dir == "positive" &&
      abs(res_list$r1$fitted_slope - m1$ols_slope) < 1e-6,

    # 2. Plotted even though AR1 won AICc and had p >= 0.12, and uses OLS slope (not AR1 slope)
    isTRUE(res_list$r2$plotted) &&
      abs(res_list$r2$fitted_slope - m2$ols_slope) < 1e-6,

    # 3. Not plotted when OLS p >= 0.05
    isFALSE(res_list$r3$plotted) && res_list$r3$n_rows == 0L,

    # 4. Negative trend plotted with negative slope
    isTRUE(res_list$r4$plotted) &&
      res_list$r4$slope_dir == "negative" &&
      abs(res_list$r4$fitted_slope - m4$ols_slope) < 1e-6,

    # 5. N < 30 suppressed AND zero "N < 30" console messages emitted
    isFALSE(res_list$r5$plotted) &&
      !any(grepl("N < 30", res_list$r5$messages)),

    # 6. Intermediate NA gaps handled across 1992:2026 (35 padded rows)
    isTRUE(res_list$r6$plotted) &&
      res_list$r6$n_rows == 35L &&
      res_list$r6$xmin == 1992 &&
      res_list$r6$xmax == 2026
  )
)

cat(sprintf(
  "\nCase 2 calibration (seed = %d):\n  OLS: AICc = %.2f, p = %.4f, slope = %.4f\n  AR1: AICc = %.2f, p = %.4f, slope = %.4f\n\n",
  case2_sim$seed,
  m2$ols_aicc,
  m2$ols_pval,
  m2$ols_slope,
  m2$ar1_aicc,
  m2$ar1_pval,
  m2$ar1_slope
))
print(results_tbl, n = Inf, width = Inf)

if (all(results_tbl$Pass)) {
  message("\nALL LONG-TERM TREND TESTS PASSED.")
} else {
  stop("One or more long-term trend assertions failed! Check `results_tbl`.")
}
