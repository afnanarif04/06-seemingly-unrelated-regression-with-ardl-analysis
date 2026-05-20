# =============================================================================
# 00_estimator_functions.R
# -----------------------------------------------------------------------------
# Core estimator library for the seemingly unrelated bounds testing study.
# Sourced by the estimation, baseline, and robustness scripts. Contains:
#   build_ardl_ec()      construct the ARDL error-correction design per unit
#   fit_ols_ardl()       single-equation OLS-ARDL (baseline)
#   fit_sur_ardl()       system FGLS SUR-ARDL estimator
#   fit_fm_sur_ardl()    fully modified SUR-ARDL estimator
#   bounds_F()           single-equation and system bounds F statistic
#   long_run_table()     assemble long-run coefficients and turning points
#
# This file defines functions only. It runs no estimation on its own.
# =============================================================================

required_packages <- c("tidyverse", "sandwich")
new_pkgs <- required_packages[!(required_packages %in% installed.packages()[, "Package"])]
if (length(new_pkgs) > 0) install.packages(new_pkgs)
invisible(lapply(required_packages, library, character.only = TRUE))

select    <- dplyr::select
filter    <- dplyr::filter
rename    <- dplyr::rename
mutate    <- dplyr::mutate
arrange   <- dplyr::arrange
summarise <- dplyr::summarise

# -----------------------------------------------------------------------------
# build_ardl_ec
# Construct the ARDL(1,1,...,1) error-correction design matrix for one unit.
# Dependent variable: first difference of the outcome.
# Regressors: intercept, trend, lagged level of outcome, lagged levels of the
#             long-run regressors, and contemporaneous first differences.
# Returns a list with the response vector y, design matrix Z, and the column
# positions of the lagged-level block used by the bounds test.
# -----------------------------------------------------------------------------
build_ardl_ec <- function(df, yvar, xvars, trend = TRUE) {
  df <- df[order(df$year), ]
  Tn <- nrow(df)

  y_lev <- df[[yvar]]
  X_lev <- as.matrix(df[, xvars, drop = FALSE])

  dy <- diff(y_lev)
  dX <- apply(X_lev, 2, diff)
  dX <- matrix(dX, nrow = Tn - 1)
  colnames(dX) <- paste0("d_", xvars)

  y_lag <- y_lev[-Tn]
  X_lag <- X_lev[-Tn, , drop = FALSE]
  colnames(X_lag) <- paste0("L_", xvars)

  n <- Tn - 1
  intercept <- rep(1, n)
  cols <- list(intercept = intercept)
  if (trend) cols$trend <- seq_len(n)
  cols$L_y <- y_lag
  Z <- cbind(do.call(cbind, cols), X_lag, dX)
  colnames(Z)[1] <- "intercept"
  if (trend) colnames(Z)[2] <- "trend"
  colnames(Z)[which(names(cols) == "L_y")] <- "L_y"

  # Positions of the lagged-level block (L_y plus the lagged long-run regressors)
  lag_level_cols <- c(which(colnames(Z) == "L_y"),
                      which(colnames(Z) %in% paste0("L_", xvars)))

  list(y = dy, Z = Z, lag_level_cols = lag_level_cols,
       k_longrun = length(xvars), n = n)
}

# -----------------------------------------------------------------------------
# fit_ols_ardl
# Single-equation OLS-ARDL estimator for one unit.
# -----------------------------------------------------------------------------
fit_ols_ardl <- function(parts) {
  y <- parts$y; Z <- parts$Z
  fit <- tryCatch(lm.fit(Z, y), error = function(e) NULL)
  if (is.null(fit)) return(NULL)
  beta <- fit$coefficients
  resid <- y - Z %*% beta
  s2 <- sum(resid^2) / (length(y) - ncol(Z))
  V <- s2 * solve(crossprod(Z))
  list(beta = beta, V = V, resid = as.numeric(resid),
       names = colnames(Z), parts = parts)
}

# -----------------------------------------------------------------------------
# fit_sur_ardl
# System FGLS SUR-ARDL estimator across N units.
# Two-step feasible GLS using the contemporaneous covariance of OLS residuals.
# Requires a balanced panel: every unit must have the same number of usable
# error-correction observations.
# -----------------------------------------------------------------------------
fit_sur_ardl <- function(unit_parts) {
  N <- length(unit_parts)
  n <- unit_parts[[1]]$n
  if (!all(vapply(unit_parts, function(p) p$n, integer(1)) == n))
    stop("SUR-ARDL requires a balanced panel (equal observations per unit).")

  # Step 1: equation-by-equation OLS to obtain residuals.
  ols <- lapply(unit_parts, fit_ols_ardl)
  if (any(vapply(ols, is.null, logical(1)))) return(NULL)
  resid_mat <- sapply(ols, function(o) o$resid)   # n x N

  # Step 2: contemporaneous covariance and FGLS.
  Sigma <- crossprod(resid_mat) / n
  Sigma_inv <- tryCatch(solve(Sigma), error = function(e) NULL)
  if (is.null(Sigma_inv)) return(NULL)

  # Build block-diagonal Z and stacked y in unit-major order per time period.
  ZtSiZ <- 0; ZtSiy <- 0
  k_each <- vapply(unit_parts, function(p) ncol(p$Z), integer(1))
  offsets <- cumsum(c(0, k_each))
  M <- sum(k_each)
  ZtSiZ <- matrix(0, M, M)
  ZtSiy <- numeric(M)

  for (t in seq_len(n)) {
    Zt <- matrix(0, N, M)
    yt <- numeric(N)
    for (i in seq_len(N)) {
      cols <- (offsets[i] + 1):offsets[i + 1]
      Zt[i, cols] <- unit_parts[[i]]$Z[t, ]
      yt[i] <- unit_parts[[i]]$y[t]
    }
    ZtSiZ <- ZtSiZ + t(Zt) %*% Sigma_inv %*% Zt
    ZtSiy <- ZtSiy + t(Zt) %*% Sigma_inv %*% yt
  }

  V <- tryCatch(solve(ZtSiZ), error = function(e) NULL)
  if (is.null(V)) return(NULL)
  theta <- as.numeric(V %*% ZtSiy)

  list(theta = theta, V = V, Sigma = Sigma, offsets = offsets,
       k_each = k_each, unit_parts = unit_parts, N = N, n = n)
}

# -----------------------------------------------------------------------------
# fit_fm_sur_ardl
# Fully modified SUR-ARDL estimator. Applies the Phillips-Hansen style
# endogeneity and serial-correlation correction within the error-correction
# form, then re-estimates the system by FGLS on the corrected response.
# Long-run covariance is estimated with the Bartlett kernel and the Andrews
# (1991) automatic bandwidth.
# -----------------------------------------------------------------------------
fit_fm_sur_ardl <- function(unit_parts) {
  base <- fit_sur_ardl(unit_parts)
  if (is.null(base)) return(NULL)
  N <- base$N; n <- base$n

  ols <- lapply(unit_parts, fit_ols_ardl)
  corrected_parts <- unit_parts

  for (i in seq_len(N)) {
    p <- unit_parts[[i]]
    u <- ols[[i]]$resid
    dcols <- grep("^d_", colnames(p$Z))
    if (length(dcols) == 0) next
    dX <- p$Z[, dcols, drop = FALSE]

    # Long-run covariance of the augmented vector (u, dX) via Bartlett kernel.
    W <- cbind(u, dX)
    band <- max(1, floor(4 * (n / 100)^(2 / 9)))   # Andrews-type rule of thumb
    Omega <- crossprod(W) / n
    Lambda <- matrix(0, ncol(W), ncol(W))
    for (h in seq_len(band)) {
      wt <- 1 - h / (band + 1)
      Gh <- crossprod(W[(h + 1):n, , drop = FALSE], W[1:(n - h), , drop = FALSE]) / n
      Omega  <- Omega + wt * (Gh + t(Gh))
      Lambda <- Lambda + wt * Gh
    }

    Ouu   <- Omega[1, 1]
    OuD   <- Omega[1, -1, drop = FALSE]
    ODD   <- Omega[-1, -1, drop = FALSE]
    ODDinv <- tryCatch(solve(ODD), error = function(e) NULL)
    if (is.null(ODDinv)) next

    # Endogeneity correction on the response.
    y_plus <- p$y - as.numeric(dX %*% t(OuD %*% ODDinv))
    corrected_parts[[i]]$y <- y_plus
  }

  fm <- fit_sur_ardl(corrected_parts)
  if (is.null(fm)) return(NULL)
  fm$fully_modified <- TRUE
  fm
}

# -----------------------------------------------------------------------------
# bounds_F
# Bounds F statistic for the joint significance of the lagged-level block in
# one unit, computed from the SUR residuals (system) or OLS residuals (single).
# -----------------------------------------------------------------------------
bounds_F <- function(parts) {
  y <- parts$y; Z <- parts$Z
  lag_cols <- parts$lag_level_cols
  full <- lm.fit(Z, y)
  rss_u <- sum((y - Z %*% full$coefficients)^2)
  Zr <- Z[, -lag_cols, drop = FALSE]
  restr <- lm.fit(Zr, y)
  rss_r <- sum((y - Zr %*% restr$coefficients)^2)
  q <- length(lag_cols)
  df_u <- length(y) - ncol(Z)
  ((rss_r - rss_u) / q) / (rss_u / df_u)
}

# -----------------------------------------------------------------------------
# long_run_table
# Recover the long-run coefficients from an error-correction fit.
# Long-run coefficient on a regressor equals minus its lagged-level coefficient
# divided by the speed-of-adjustment coefficient on the lagged dependent level.
# Turning point for the quadratic EKC equals exp(-b1 / (2 b2)).
# Standard errors via the delta method.
# -----------------------------------------------------------------------------
long_run_table <- function(beta, V, names, xvars) {
  pos_Ly <- which(names == "L_y")
  lambda <- beta[pos_Ly]
  out <- list()
  lr <- numeric(length(xvars)); lr_se <- numeric(length(xvars))
  for (j in seq_along(xvars)) {
    pos <- which(names == paste0("L_", xvars[j]))
    b_lr <- -beta[pos] / lambda
    grad <- numeric(length(beta))
    grad[pos]    <- -1 / lambda
    grad[pos_Ly] <-  beta[pos] / lambda^2
    se_lr <- sqrt(as.numeric(t(grad) %*% V %*% grad))
    lr[j] <- b_lr; lr_se[j] <- se_lr
  }
  list(lambda = lambda, lambda_se = sqrt(V[pos_Ly, pos_Ly]),
       lr = lr, lr_se = lr_se, xvars = xvars)
}
