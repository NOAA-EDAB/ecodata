# Local helpers for geom_lm() tests
build_lm_layer <- function(
  df,
  n = 10,
  nBootSamples = 199,
  pValThreshold = 0.05
) {
  p <- ggplot2::ggplot(df, ggplot2::aes(x = Time, y = Value)) +
    geom_lm(n = n, nBootSamples = nBootSamples, pValThreshold = pValThreshold)
  ggplot2::ggplot_build(p)$data[[1]]
}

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

create_ols_only_series <- function(n_boot = 199, max_iter = 500) {
  years <- 2012:2026
  for (s in seq_len(max_iter)) {
    set.seed(s)
    e <- stats::rnorm(10, sd = 0.35)
    y <- numeric(10)
    y[1] <- e[1]
    for (t in 2:10) {
      y[t] <- 0.85 * y[t - 1] + 0.12 + e[t]
    }

    d_win <- data.frame(x = 1:10, y = y)
    ols_p <- as.numeric(summary(stats::lm(y ~ x, data = d_win))$coefficients[
      "x",
      "Pr(>|t|)"
    ])
    if (is.na(ols_p) || ols_p >= 0.03) {
      next
    }

    set.seed(1234)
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
      return(data.frame(
        Time = years,
        Value = c(rep(y[1], 5) + stats::rnorm(5, sd = 0.2), y)
      ))
    }
  }
  stop(sprintf("No matching series found after %d iterations.", max_iter))
}

test_that("geom_lm() plots a solid line when AR1 bootstrap is significant", {
  years <- 2012:2026
  set.seed(101)
  df <- data.frame(
    Time = years,
    Value = 0.8 * seq_along(years) + stats::rnorm(15, sd = 0.25)
  )

  ld <- build_lm_layer(df)

  expect_gt(nrow(ld), 0L)
  expect_identical(normalize_lty(ld$linetype), "solid")
  expect_equal(min(ld$x), 2017)
  expect_equal(max(ld$x), 2026)
})

test_that("geom_lm() falls back to a dashed OLS line and respects pValThreshold", {
  df_ols <- create_ols_only_series()
  expect_false(is.null(df_ols))

  # Default threshold (0.05): non-sig AR1 + sig OLS -> dashed line
  ld_default <- build_lm_layer(df_ols, pValThreshold = 0.05)
  expect_gt(nrow(ld_default), 0L)
  expect_identical(normalize_lty(ld_default$linetype), "dashed")
  expect_equal(min(ld_default$x), 2017)
  expect_equal(max(ld_default$x), 2026)

  # Strict threshold (1e-6): suppresses line completely
  expect_equal(nrow(build_lm_layer(df_ols, pValThreshold = 1e-6)), 0L)

  # Loose threshold (0.95): promotes AR1 bootstrap to solid line
  ld_loose <- build_lm_layer(df_ols, pValThreshold = 0.95)
  expect_gt(nrow(ld_loose), 0L)
  expect_identical(normalize_lty(ld_loose$linetype), "solid")
})

test_that("geom_lm() suppresses line for stationary noise and n <= nlimit", {
  years <- 2012:2026
  set.seed(303)
  df_noise <- data.frame(
    Time = years,
    Value = c(
      stats::rnorm(5, sd = 0.5),
      0.4,
      -0.3,
      0.2,
      -0.5,
      0.3,
      -0.1,
      0.4,
      -0.4,
      0.1,
      -0.2
    )
  )
  expect_equal(nrow(build_lm_layer(df_noise)), 0L)

  set.seed(101)
  df_trend <- data.frame(
    Time = years,
    Value = 0.8 * seq_along(years) + stats::rnorm(15, sd = 0.25)
  )

  suppressWarnings(
    expect_equal(nrow(build_lm_layer(df_trend, n = 6)), 0L)
  )
})

test_that("geom_lm() handles intermediate NA gaps inside the window cleanly", {
  years <- 2012:2026
  set.seed(101)
  df_na <- data.frame(
    Time = years,
    Value = 0.8 * seq_along(years) + stats::rnorm(15, sd = 0.25)
  )
  df_na$Value[df_na$Time == 2021] <- NA_real_

  suppressWarnings(
    expect_warning(ld <- build_lm_layer(df_na), "missing data")
  )

  expect_gt(nrow(ld), 0L)
  expect_true(normalize_lty(ld$linetype) %in% c("solid", "dashed"))
})
