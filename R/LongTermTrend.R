#'A geom to fit a GLS model to a time series
#'
#'@param mapping Set of aesthetic mappings created by \code{aes()}. By default \code{inherit.aes = TRUE}, which
#'assigns the top-level plotting \code{aes()} to the GLS geom.
#'@param data Input series to be analyzed. If NULL, data is inherited from previous layer or \code{ggplot} call.
#'@param stat stat
#'@param position position
#'@param na.rm remove NAs
#'@param show.legend show legend
#'@param inherit.aes inherit aesthetics
#'@param warn Conditional. If \code{TRUE}, a warning message will be returned when N < 30.
#'
#'@param ... Other arguments may be passed to the stat, including fixed aesthetics.
#'
#'
#'@export
#'
#'@return If slope is significantly different from 0 (p < 0.05), then a line of best fit is returned. Otherwise output
#'is \code{NULL}.
#'
#'
#'@examples
#'library(ggplot2)
#'
#'#Generate series
#'
#'m <- 0.1
#'x <- 1:30
#'y <-  m*x + rnorm(30, sd = 0.35)
#'
#'data <- data.frame(x = x,
#'                   y = y)
#'
#'#Plot series with trend
#'ggplot(data = data) +
#'   geom_line(aes(x = x, y = y)) +
#'   geom_gls(aes(x = x, y = y))

geom_gls <- function(
  mapping = NULL,
  data = NULL,
  stat = "GLS",
  position = "identity",
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE,
  warn = TRUE,
  ...
) {
  ggplot2::layer(
    geom = GeomGLS,
    mapping = mapping,
    data = data,
    stat = stat,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = list(na.rm = na.rm, warn = warn, ...)
  )
}


# defines line appearance
GeomGLS <- ggplot2::ggproto(
  "GeomGLS",
  ggplot2::Geom,
  required_aes = c("x", "y"),

  default_aes = ggplot2::aes(
    size = 2,
    color = NA,
    fill = NA,
    linetype = 1,
    alpha = 0.5
  ),

  draw_key = ggplot2::draw_key_path,

  draw_group = function(data, panel_params, coord) {
    coords <- coord$transform(data, panel_params)
    first_row <- coords[1, , drop = FALSE]

    # Hide line if best model was not significant (p >= 0.05) or failed convergence
    if (!is.null(first_row$is_plotted) && !isTRUE(first_row$is_plotted)) {
      return(grid::nullGrob())
    }

    #Select default color based on positive/negative trend
    if (coords$y[1] < coords$y[which.max(coords$x)]) {
      first_row$color <- "orange"
    } else {
      first_row$color <- "purple"
    }

    grid::linesGrob(
      coords$x,
      coords$y,
      gp = grid::gpar(
        col = first_row$color,
        alpha = first_row$alpha,
        lwd = first_row$size * ggplot2::.pt,
        lty = first_row$linetype
      )
    )
  }
)

# where all the computation takes place
StatGLS <- ggplot2::ggproto(
  "StatGLS",
  ggplot2::Stat,
  required_aes = c("x", "y"),
  compute_group = function(data, scales, warn) {
    `%>%` <- magrittr::`%>%`
    data <- data %>%
      dplyr::arrange(x) %>%
      #Fill in time steps if there are missing values
      tidyr::complete(x = tidyr::full_seq(min(data$x):max(data$x), 1))

    n_years <- sum(!is.na(data$y))

    if (warn & nrow(data) < 30) {
      message("N < 30")
    }

    # Helper to preserve NA stats in ggplot_build without plotting on AR1 convergence errors
    pass_na_stats <- function() {
      valid_idx <- which(!is.na(data$y))[1]
      data.frame(
        x = if (!is.na(valid_idx)) data$x[valid_idx] else data$x[1],
        y = if (!is.na(valid_idx)) data$y[valid_idx] else 0,
        n_years = n_years,
        is_sig = FALSE,
        is_plotted = FALSE,
        is_autocorrelated = NA,
        norm_aicc = NA_real_,
        norm_pval = NA_real_,
        norm_slope = NA_real_,
        ar1_aicc = NA_real_,
        ar1_pval = NA_real_,
        ar1_slope = NA_real_
      )
    }

    #Model fitting -------------------------------------------------------
    constant_norm <-
      nlme::gls(y ~ 1, data = data, na.action = na.omit)
    constant_ar1 <-
      try(nlme::gls(
        y ~ 1,
        data = data,
        correlation = nlme::corAR1(form = ~x),
        na.action = na.omit
      ))
    if (inherits(constant_ar1, "try-error")) {
      return(pass_na_stats())
    }

    # Linear model with normal error
    linear_norm <- nlme::gls(y ~ x, data = data, na.action = na.omit)

    # Linear model with AR1 error
    linear_ar1 <-
      try(nlme::gls(
        y ~ x,
        data = data,
        correlation = nlme::corAR1(form = ~x),
        na.action = na.omit
      ))
    if (inherits(linear_ar1, "try-error")) {
      return(pass_na_stats())
    }

    # Calculate AICs and p-values for both models (using ML for LRT)
    norm_aicc <- AICcmodavg::AICc(linear_norm)
    ar1_aicc <- AICcmodavg::AICc(linear_ar1)

    norm_pval <- anova(
      update(constant_norm, method = "ML"),
      update(linear_norm, method = "ML")
    )$`p-value`[2]
    ar1_pval <- anova(
      update(constant_ar1, method = "ML"),
      update(linear_ar1, method = "ML")
    )$`p-value`[2]

    norm_slope <- as.numeric(coef(linear_norm)["x"])
    ar1_slope <- as.numeric(coef(linear_ar1)["x"])

    df_aicc <- data.frame(
      model = c("linear_norm", "linear_ar1"),
      aicc = c(norm_aicc, ar1_aicc),
      pval = c(norm_pval, ar1_pval)
    )

    best_lm <- df_aicc %>%
      dplyr::filter(aicc == min(aicc)) # Select model with lowest AICc

    if (best_lm$model[1] == "linear_norm") {
      model <- linear_norm
      sys_autocorrelated <- FALSE
    } else {
      model <- linear_ar1
      sys_autocorrelated <- TRUE
    }

    is_significant <- !is.na(best_lm$pval[1]) && best_lm$pval[1] < 0.05

    # Always compute coordinates from the winning AICc model so stats survive ggplot_build
    newtime <- seq(min(data$x), max(data$x), length.out = length(data$x))
    newdata <- data.frame(x = newtime, x2 = newtime^2)
    lm_pred <- AICcmodavg::predictSE(model, newdata = newdata, se.fit = TRUE)

    return(data.frame(
      x = data$x,
      y = lm_pred$fit,
      n_years = n_years,
      is_sig = is_significant,
      is_plotted = is_significant,
      is_autocorrelated = sys_autocorrelated,
      norm_aicc = norm_aicc,
      norm_pval = norm_pval,
      norm_slope = norm_slope,
      ar1_aicc = ar1_aicc,
      ar1_pval = ar1_pval,
      ar1_slope = ar1_slope
    ))
  }
)
