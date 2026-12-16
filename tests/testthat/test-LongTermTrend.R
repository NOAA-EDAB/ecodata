# Local helpers for geom_gls() tests
build_gls_layer <- function(df) {
  p <- ggplot2::ggplot(df, ggplot2::aes(x = Time, y = Value)) +
    geom_gls()
  ggplot2::ggplot_build(p)$data[[1]]
}

fitted_slope <- function(ld) {
  dx <- ld$x[which.max(ld$x)] - ld$x[which.min(ld$x)]
  dy <- ld$y[which.max(ld$x)] - ld$y[which.min(ld$x)]
  as.numeric(dy / dx)
}

ols_slope <- function(df) {
  as.numeric(stats::coef(stats::lm(Value ~ Time, data = df))[["Time"]])
}

test_that("geom_gls() plots significant positive and negative OLS trends (N >= 30)", {
  years <- 1992:2026

  set.seed(101)
  df_pos <- data.frame(
    Time = years,
    Value = 0.15 * seq_along(years) + stats::rnorm(35, sd = 0.6)
  )
  ld_pos <- build_gls_layer(df_pos)

  expect_equal(nrow(ld_pos), 35L)
  expect_gt(fitted_slope(ld_pos), 0)
  expect_equal(fitted_slope(ld_pos), ols_slope(df_pos), tolerance = 1e-6)

  set.seed(404)
  df_neg <- data.frame(
    Time = years,
    Value = -0.15 * seq_along(years) + stats::rnorm(35, sd = 0.6)
  )
  ld_neg <- build_gls_layer(df_neg)

  expect_equal(nrow(ld_neg), 35L)
  expect_lt(fitted_slope(ld_neg), 0)
  expect_equal(fitted_slope(ld_neg), ols_slope(df_neg), tolerance = 1e-6)
})

test_that("geom_gls() plots OLS fit even when AR1 wins AICc and is non-significant", {
  years <- 1992:2026
  df_ar1 <- NULL

  for (s in 1:500) {
    set.seed(s)
    e <- stats::rnorm(35, sd = 0.5)
    y <- numeric(35)
    y[1] <- e[1]
    for (t in 2:35) {
      y[t] <- 0.82 * y[t - 1] + 0.04 + e[t]
    }

    d <- data.frame(Time = years, Value = y)
    c_norm <- nlme::gls(Value ~ 1, data = d)
    l_norm <- nlme::gls(Value ~ Time, data = d)
    c_ar1 <- try(
      nlme::gls(Value ~ 1, data = d, correlation = nlme::corAR1(form = ~Time)),
      silent = TRUE
    )
    l_ar1 <- try(
      nlme::gls(
        Value ~ Time,
        data = d,
        correlation = nlme::corAR1(form = ~Time)
      ),
      silent = TRUE
    )

    if (inherits(c_ar1, "try-error") || inherits(l_ar1, "try-error")) {
      next
    }

    ols_p <- stats::anova(
      stats::update(c_norm, method = "ML"),
      stats::update(l_norm, method = "ML")
    )$`p-value`[2]
    ar1_p <- stats::anova(
      stats::update(c_ar1, method = "ML"),
      stats::update(l_ar1, method = "ML")
    )$`p-value`[2]

    if (
      AICcmodavg::AICc(l_ar1) < AICcmodavg::AICc(l_norm) - 4 &&
        ols_p < 0.02 &&
        ar1_p >= 0.12
    ) {
      df_ar1 <- d
      break
    }
  }

  expect_false(is.null(df_ar1))
  ld <- build_gls_layer(df_ar1)

  expect_equal(nrow(ld), 35L)
  expect_equal(fitted_slope(ld), ols_slope(df_ar1), tolerance = 1e-6)
})

test_that("geom_gls() suppresses line for non-significant stationary noise", {
  years <- 1992:2026
  set.seed(303)
  df_noise <- data.frame(
    Time = years,
    Value = sin(seq_along(years) * 0.9) + stats::rnorm(35, sd = 0.4)
  )

  expect_equal(nrow(build_gls_layer(df_noise)), 0L)
})

test_that("geom_gls() suppresses line silently when N < 30", {
  years_short <- 2002:2026
  set.seed(505)
  df_short <- data.frame(
    Time = years_short,
    Value = 0.4 * seq_along(years_short) + stats::rnorm(25, sd = 0.3)
  )

  expect_warning(
    ld <- build_gls_layer(df_short),
    "minimum 30 required"
  )
  expect_equal(nrow(ld), 0L)
})

test_that("geom_gls() pads intermediate missing years across a >= 30-year span", {
  years <- 1992:2026
  set.seed(101)
  df_gaps <- data.frame(
    Time = years,
    Value = 0.15 * seq_along(years) + stats::rnorm(35, sd = 0.6)
  )
  df_gaps <- df_gaps[
    !df_gaps$Time %in% c(1998, 1999, 2005, 2010, 2015, 2020, 2021),
  ]

  ld <- build_gls_layer(df_gaps)

  expect_equal(nrow(ld), 35L)
  expect_equal(min(ld$x), 1992)
  expect_equal(max(ld$x), 2026)
})
