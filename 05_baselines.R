# =============================================================================
# 05_baselines.R
# -----------------------------------------------------------------------------
# Single-equation OLS-ARDL baseline. Each economy is estimated independently by
# OLS on the same error-correction specification, with no cross-equation
# weighting. Provides the Panel C comparison in the main results table.
# Output: baseline_ols_ardl_long_run.csv
# =============================================================================
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

required_packages <- c("tidyverse")
new_pkgs <- required_packages[!(required_packages %in% installed.packages()[, "Package"])]
if (length(new_pkgs) > 0) install.packages(new_pkgs)
invisible(lapply(required_packages, library, character.only = TRUE))

select    <- dplyr::select
filter    <- dplyr::filter
rename    <- dplyr::rename
mutate    <- dplyr::mutate
arrange   <- dplyr::arrange
summarise <- dplyr::summarise

source("00_estimator_functions.R")

panel <- readRDS("panel.rds")$main
XVARS <- c("lgdp", "lgdp2")
GROUPS <- c("High", "Mid", "Low")

rows <- list()
for (g in GROUPS) {
  d_group <- panel %>% filter(re_group == g)
  lr1 <- c(); lr2 <- c(); lam <- c(); group_rows <- list()
  for (cc in unique(d_group$iso3)) {
    d <- d_group %>% filter(iso3 == cc) %>% arrange(year)
    parts <- tryCatch(build_ardl_ec(d, "lco2", XVARS, trend = TRUE),
                      error = function(e) NULL)
    if (is.null(parts)) next
    fit <- tryCatch(fit_ols_ardl(parts), error = function(e) NULL)
    if (is.null(fit)) next
    lr <- long_run_table(fit$beta, fit$V, fit$names, XVARS)
    b1 <- lr$lr[1]; b2 <- lr$lr[2]
    group_rows[[length(group_rows) + 1]] <- tibble(
      group = g, estimator = "OLS-ARDL", country = d$country[1],
      b1 = b1, b1_se = lr$lr_se[1], b2 = b2, b2_se = lr$lr_se[2],
      turning_point = exp(-b1 / (2 * b2)),
      lambda = lr$lambda, lambda_se = lr$lambda_se)
    lr1 <- c(lr1, b1); lr2 <- c(lr2, b2); lam <- c(lam, lr$lambda)
  }
  mg <- tibble(
    group = g, estimator = "OLS-ARDL", country = "Mean-group",
    b1 = mean(lr1), b1_se = sd(lr1) / sqrt(length(lr1)),
    b2 = mean(lr2), b2_se = sd(lr2) / sqrt(length(lr2)),
    turning_point = exp(-mean(lr1) / (2 * mean(lr2))),
    lambda = mean(lam), lambda_se = sd(lam) / sqrt(length(lam)))
  rows[[g]] <- bind_rows(bind_rows(group_rows), mg)
}

write_csv(bind_rows(rows), "baseline_ols_ardl_long_run.csv")

cat("Baseline estimation done. Run 06_robustness.R next.\n")
