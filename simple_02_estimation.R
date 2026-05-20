# =============================================================================
# simple_02_estimation.R
# -----------------------------------------------------------------------------
# A short, self-contained example showing how to apply the SUR-ARDL estimator to
# real data read from the Excel workbook. Any researcher can point this script
# at their own panel by changing the country list and variable names. It reads
# the prepared workbook, builds the error-correction design for a small group of
# economies, estimates the system by two-step feasible GLS, and prints the
# long-run coefficients and turning points.
# =============================================================================
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

if (!requireNamespace("readxl", quietly = TRUE)) install.packages("readxl")
library(readxl)

# -----------------------------------------------------------------------------
# 1. Settings — edit these to apply the method to a different group
# -----------------------------------------------------------------------------
DATA_FILE  <- "ekc_panel_data.xlsx"
GROUP      <- "High"        # renewable adoption group to estimate
YVAR       <- "co2_pcap"    # outcome (logged below)
XVARS      <- c("gdp_pcap") # regressor levels (logged, plus square, below)
START_YEAR <- 1990
END_YEAR   <- 2022

# -----------------------------------------------------------------------------
# 2. Read and prepare
# -----------------------------------------------------------------------------
raw <- as.data.frame(read_excel(DATA_FILE, sheet = "panel_data"))
raw <- raw[raw$year >= START_YEAR & raw$year <= END_YEAR &
           !is.na(raw$re_group) & raw$re_group == GROUP, ]
raw$lco2  <- log(raw$co2_pcap)
raw$lgdp  <- log(raw$gdp_pcap)
raw$lgdp2 <- raw$lgdp^2

isos <- unique(raw$iso3)
cat("Estimating SUR-ARDL for the", GROUP, "group:",
    paste(isos, collapse = ", "), "\n\n")

# -----------------------------------------------------------------------------
# 3. Build the error-correction design per economy
#    Dependent variable : first difference of log CO2
#    Long-run regressors: lagged log GDP and lagged squared log GDP
#    Short-run regressors: differenced log GDP and differenced squared log GDP
# -----------------------------------------------------------------------------
build_parts <- function(d) {
  d  <- d[order(d$year), ]
  Tn <- nrow(d)
  dy <- diff(d$lco2)
  Z  <- cbind(
    intercept = 1,
    trend     = seq_len(Tn - 1),
    L_y       = d$lco2[-Tn],
    L_lgdp    = d$lgdp[-Tn],
    L_lgdp2   = d$lgdp2[-Tn],
    d_lgdp    = diff(d$lgdp),
    d_lgdp2   = diff(d$lgdp2))
  list(y = dy, Z = Z)
}

# Restrict to the common year window so the panel is balanced.
yr_counts <- tapply(raw$iso3, raw$year, function(z) length(unique(z)))
common_years <- as.integer(names(yr_counts)[yr_counts == length(isos)])
raw <- raw[raw$year %in% common_years, ]

parts <- lapply(isos, function(cc) build_parts(raw[raw$iso3 == cc, ]))
N <- length(parts); n <- nrow(parts[[1]]$Z)

# -----------------------------------------------------------------------------
# 4. Two-step feasible GLS (SUR-ARDL)
# -----------------------------------------------------------------------------
resid <- matrix(0, n, N)
for (i in seq_len(N)) {
  b <- lm.fit(parts[[i]]$Z, parts[[i]]$y)$coefficients
  resid[, i] <- parts[[i]]$y - parts[[i]]$Z %*% b
}
Sigma  <- crossprod(resid) / n
Siginv <- solve(Sigma)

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
V     <- solve(A)
theta <- as.numeric(V %*% g)

# -----------------------------------------------------------------------------
# 5. Recover long-run coefficients and turning points
#    Long-run coefficient = - (lagged-level coefficient) / (speed of adjustment)
#    Turning point        = exp( - b1 / (2 b2) )
# -----------------------------------------------------------------------------
results <- data.frame()
for (i in seq_len(N)) {
  cols <- (off[i] + 1):off[i + 1]
  b    <- theta[cols]
  nm   <- colnames(parts[[i]]$Z)
  lam  <- b[which(nm == "L_y")]
  b1   <- -b[which(nm == "L_lgdp")]  / lam
  b2   <- -b[which(nm == "L_lgdp2")] / lam
  results <- rbind(results, data.frame(
    country = isos[i],
    lambda  = round(lam, 3),
    b1_gdp  = round(b1, 3),
    b2_gdp2 = round(b2, 3),
    turning_point_usd = round(exp(-b1 / (2 * b2)), 0)))
}

cat("Long-run SUR-ARDL estimates\n")
cat("---------------------------\n")
print(results, row.names = FALSE)
cat("\nA negative b2_gdp2 with a positive b1_gdp indicates an inverted-U,",
    "the environmental Kuznets curve shape.\n")

write.csv(results, "simple_estimation_results.csv", row.names = FALSE)
cat("\nSaved simple_estimation_results.csv. Run simple_03_figure.R next.\n")
