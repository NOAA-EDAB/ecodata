#' Internal trend fitting engine shared by StatGLS and StatLM
#'
#' @param data Data frame containing at least `x` and `y` columns.
#' @param type Character. Either `"long"` (GLS normal + AR1) or `"short"` (AR1 bootstrap + OLS fallback).
#' @param warn Logical. If `TRUE`, emits an informative warning when non-NA sample size is below threshold.
#' @param n Numeric. Number of trailing years for short-term trend (default = 10).
#' @param pValThreshold Numeric. Significance threshold for short-term trend (default = 0.05).
#' @param nBootSamples Numeric. Number of bootstrap simulations for `arfit` (default = 499).
#'
#' @return A `data.frame` of fitted coordinates (`x`, `y`, plus `pval`/`linetype` for short-term),
#'   or `NULL` if insufficient data or no significant trend is plotted.
#' @keywords internal
compute_trend_group <- function(
  data,
  type = c("long", "short"),
  warn = TRUE,
  n = 10,
  pValThreshold = 0.05,
  nBootSamples = 499
) {
  type <- match.arg(type)

  if (is.null(data) || nrow(data) == 0 || all(is.na(data$x))) {
    return(NULL)
  }

  # Long-term trend ("long") ------------------------------------------------
  if (type == "long") {
    `%>%` <- magrittr::`%>%`
    data <- data %>%
      dplyr::arrange(x) %>%
      tidyr::complete(
        x = tidyr::full_seq(
          min(data$x, na.rm = TRUE):max(data$x, na.rm = TRUE),
          1
        )
      )

    n_valid <- sum(!is.na(data$y))
    if (n_valid < 30) {
      if (isTRUE(warn)) {
        warning(
          sprintf(
            "Long-term trend (`geom_gls()`): skipping trend fit because only %d non-NA data point(s) are available (minimum 30 required).",
            n_valid
          ),
          call. = FALSE
        )
      }
      return(NULL)
    }

    # Model fitting ---------------------------------------------------------
    constant_norm <- nlme::gls(y ~ 1, data = data, na.action = na.omit)
    constant_ar1 <- try(
      nlme::gls(
        y ~ 1,
        data = data,
        correlation = nlme::corAR1(form = ~x),
        na.action = na.omit
      ),
      silent = TRUE
    )

    linear_norm <- nlme::gls(y ~ x, data = data, na.action = na.omit)
    linear_ar1 <- try(
      nlme::gls(
        y ~ x,
        data = data,
        correlation = nlme::corAR1(form = ~x),
        na.action = na.omit
      ),
      silent = TRUE
    )

    ar1_ok <- !inherits(constant_ar1, "try-error") &&
      !inherits(linear_ar1, "try-error")

    # Calculate AICc and ML LRT p-values (preserving NA for AR1 on convergence error)
    df_aicc <- data.frame(
      model = c("linear_norm", "linear_ar1"),
      aicc = c(
        AICcmodavg::AICc(linear_norm),
        if (ar1_ok) AICcmodavg::AICc(linear_ar1) else NA_real_
      ),
      coefs = rbind(
        c(coef(linear_norm), NA),
        if (ar1_ok) c(coef(linear_ar1), NA) else c(NA_real_, NA_real_, NA_real_)
      ),
      pval = c(
        anova(
          update(constant_norm, method = "ML"),
          update(linear_norm, method = "ML")
        )$`p-value`[2],
        if (ar1_ok) {
          anova(
            update(constant_ar1, method = "ML"),
            update(linear_ar1, method = "ML")
          )$`p-value`[2]
        } else {
          NA_real_
        }
      )
    )

    best_lm <- df_aicc %>%
      dplyr::filter(model == "linear_norm")

    model <- if (best_lm$model == "linear_norm") linear_norm else linear_ar1

    if (!is.na(best_lm$pval) && best_lm$pval < 0.05) {
      newtime <- seq(min(data$x), max(data$x), length.out = length(data$x))
      newdata <- data.frame(x = newtime, x2 = newtime^2)
      lm_pred <- AICcmodavg::predictSE(model, newdata = newdata, se.fit = TRUE)
      return(data.frame(x = data$x, y = lm_pred$fit))
    }

    return(NULL)
  }

  # Short-term trend ("short") ----------------------------------------------
  nlimit <- 7
  n_req <- n

  if (n <= nlimit) {
    if (isTRUE(warn)) {
      warning(
        sprintf(
          "Short-term trend (`geom_lm(n = %s)`): skipping trend fit because requested window `n` must be > %d.",
          as.character(n_req),
          nlimit
        ),
        call. = FALSE
      )
    }
    return(NULL)
  }

  if (n > nrow(data)) {
    n <- nrow(data)
  }

  xmax <- max(data$x, na.rm = TRUE)
  xmin <- xmax - n + 1

  dataUse <- data |>
    dplyr::arrange(x) |>
    dplyr::filter(x %in% xmin:xmax) |>
    dplyr::mutate(x = x - min(x) + 1)

  n_valid_short <- sum(!is.na(dataUse$y))
  if (n_valid_short < nlimit) {
    if (isTRUE(warn)) {
      warning(
        sprintf(
          "Short-term trend (`geom_lm(n = %s)`): skipping trend fit because only %d non-NA data point(s) are available in window [%s, %s] (minimum %d required).",
          as.character(n_req),
          n_valid_short,
          as.character(xmin),
          as.character(xmax),
          nlimit
        ),
        call. = FALSE
      )
    }
    return(NULL)
  }

  set.seed(1234)
  linear_ar1 <- try(
    arfit::fit_real_data(dataUse, nBootSims = nBootSamples),
    silent = TRUE
  )

  ar1_ok <- !inherits(linear_ar1, "try-error") && !is.na(linear_ar1$pValue)

  # Case 1: Bootstrapped AR1 p-value < pValThreshold -> solid line (linetype = 1)
  if (ar1_ok && linear_ar1$pValue < pValThreshold) {
    dataNAs <- linear_ar1$data
    coefs <- linear_ar1$alt$betaEst
    xMat <- as.matrix(cbind(rep(1, n), dataNAs$x))
    predy <- xMat %*% coefs
    newtime <- seq(xmin, xmax, length.out = n)

    return(data.frame(
      x = newtime,
      y = predy,
      pval = linear_ar1$pValue,
      linetype = 1
    ))
  }

  # Case 2: Otherwise fit OLS -> dashed line (linetype = 2) if p < pValThreshold
  if (nrow(dataUse) >= 3 && n_valid_short >= 3) {
    ols_fit <- stats::lm(y ~ x, data = dataUse)
    ols_pval <- summary(ols_fit)$coefficients["x", "Pr(>|t|)"]

    if (!is.na(ols_pval) && ols_pval < pValThreshold) {
      new_x <- seq(1, max(dataUse$x), length.out = n)
      predy <- stats::predict(ols_fit, newdata = data.frame(x = new_x))
      newtime <- seq(xmin, xmax, length.out = n)

      return(data.frame(
        x = newtime,
        y = predy,
        pval = ols_pval,
        linetype = 2
      ))
    }
  }

  # Case 3: Neither < pValThreshold -> no line plotted
  NULL
}
