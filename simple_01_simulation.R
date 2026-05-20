# =============================================================================
# simple_01_simulation.R
# -----------------------------------------------------------------------------
# A short, self-contained simulation that demonstrates the efficiency gain of
# the system SUR-ARDL estimator over single-equation OLS-ARDL when the equation
# disturbances are contemporaneously correlated across units. This script is
# written for easy replication: it depends on base R only, runs in seconds, and
# prints a small summary table.
#
# Data-generating process. For each of N units the outcome follows an ARDL
# error-correction process driven by an integrated regressor. The disturbances
# across units share an equicorrelation rho. As rho rises, joint estimation that
# exploits the cross-equation covariance becomes more efficient than estimating
# each equation on its own.
# =============================================================================
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

set.seed(20240501)

# -----------------------------------------------------------------------------
# 1. Settings
# -----------------------------------------------------------------------------
N      <- 5       # number of units (equations)
Tn     <- 100     # time-series length per unit
reps   <- 500     # Monte Carlo replications
rhos   <- c(0.0, 0.4, 0.8)   # cross-equation correlation values to compare
lambda <- -0.4    # true speed of adjustment
beta   <- 1.0     # true long-run coefficient

# Equicorrelated covariance matrix for the N disturbances.
make_sigma <- function(N, rho) {
  S <- matrix(rho, N, N); diag(S) <- 1; S
}

# Draw correlated normal disturbances (n rows, N columns) without extra packages.
rmvn <- function(n, Sigma) {
  L <- chol(Sigma)
  matrix(rnorm(n * ncol(Sigma)), n) %*% L
}

# -----------------------------------------------------------------------------
# 2. Generate one panel and return the OLS and SUR estimates of lambda
# -----------------------------------------------------------------------------
simulate_once <- function(N, Tn, rho) {
  Sigma <- make_sigma(N, rho)
  U <- rmvn(Tn, Sigma)   # Tn x N disturbances

  Y <- matrix(0, Tn, N); X <- matrix(0, Tn, N)
  for (i in seq_len(N)) {
    x <- cumsum(rnorm(Tn))            # integrated regressor
    y <- numeric(Tn)
    for (t in 2:Tn) {
      y[t] <- y[t - 1] + lambda * (y[t - 1] - beta * x[t - 1]) +
              0.5 * (x[t] - x[t - 1]) + U[t, i]
    }
    Y[, i] <- y; X[, i] <- x
  }

  # Build the error-correction design per unit.
  parts <- vector("list", N)
  for (i in seq_len(N)) {
    dy   <- diff(Y[, i])
    yL   <- Y[-Tn, i]
    xL   <- X[-Tn, i]
    dx   <- diff(X[, i])
    Z    <- cbind(1, yL, xL, dx)
    parts[[i]] <- list(y = dy, Z = Z)
  }
  n <- Tn - 1

  # Single-equation OLS, store lambda estimate (coefficient on yL).
  lam_ols <- numeric(N); resid <- matrix(0, n, N)
  for (i in seq_len(N)) {
    b <- lm.fit(parts[[i]]$Z, parts[[i]]$y)$coefficients
    lam_ols[i] <- b[2]
    resid[, i] <- parts[[i]]$y - parts[[i]]$Z %*% b
  }

  # Two-step FGLS (SUR) using the residual covariance.
  Sig    <- crossprod(resid) / n
  Siginv <- solve(Sig)
  k_each <- sapply(parts, function(p) ncol(p$Z))
  off    <- cumsum(c(0, k_each)); M <- sum(k_each)
  A <- matrix(0, M, M); g <- numeric(M)
  for (t in seq_len(n)) {
    Zt <- matrix(0, N, M); yt <- numeric(N)
    for (i in seq_len(N)) {
      cols <- (off[i] + 1):off[i + 1]
      Zt[i, cols] <- parts[[i]]$Z[t, ]
      yt[i] <- parts[[i]]$y[t]
    }
    A <- A + t(Zt) %*% Siginv %*% Zt
    g <- g + t(Zt) %*% Siginv %*% yt
  }
  theta <- solve(A, g)
  lam_sur <- sapply(seq_len(N), function(i) theta[off[i] + 2])

  c(ols = mean(lam_ols), sur = mean(lam_sur))
}

# -----------------------------------------------------------------------------
# 3. Run the experiment and summarise root mean squared error
# -----------------------------------------------------------------------------
summary_tab <- data.frame()
for (rho in rhos) {
  est <- replicate(reps, simulate_once(N, Tn, rho))
  rmse_ols <- sqrt(mean((est["ols", ] - lambda)^2))
  rmse_sur <- sqrt(mean((est["sur", ] - lambda)^2))
  summary_tab <- rbind(summary_tab, data.frame(
    rho = rho,
    rmse_ols = round(rmse_ols, 4),
    rmse_sur = round(rmse_sur, 4),
    efficiency_gain = round(rmse_ols / rmse_sur, 3)))
}

cat("\nSimulation summary (speed-of-adjustment estimate)\n")
cat("N =", N, " T =", Tn, " replications =", reps, "\n\n")
print(summary_tab, row.names = FALSE)
cat("\nEfficiency gain above 1 means SUR-ARDL has lower error than OLS-ARDL.\n")
cat("The gain rises with the cross-equation correlation rho.\n")

write.csv(summary_tab, "simple_simulation_results.csv", row.names = FALSE)
cat("\nSaved simple_simulation_results.csv. Run simple_02_estimation.R next.\n")
