# =============================================================================
# 04_sur_ardl.R
# -----------------------------------------------------------------------------
# Main estimation. For each renewable adoption group (High, Mid, Low) the
# SUR-ARDL system and its fully modified extension are estimated jointly across
# the five member economies. Long-run coefficients, turning points, and the
# speed-of-adjustment coefficient are recovered per country, with a within-group
# mean-group summary appended.
# Output: sur_ardl_long_run.csv, fm_sur_ardl_long_run.csv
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

# Build the balanced common-year window within a group, then per-unit parts.
group_parts <- function(d_group) {
  yrs <- d_group %>%
    group_by(year) %>%
    summarise(n = dplyr::n_distinct(iso3), .groups = "drop") %>%
    filter(n == dplyr::n_distinct(d_group$iso3)) %>%
    pull(year)
  d_group <- d_group %>% filter(year %in% yrs)
  isos <- unique(d_group$iso3)
  parts <- lapply(isos, function(cc) {
    d <- d_group %>% filter(iso3 == cc) %>% arrange(year)
    build_ardl_ec(d, "lco2", XVARS, trend = TRUE)
  })
  names(parts) <- isos
  list(parts = parts,
       names = sapply(isos, function(cc)
         d_group$country[d_group$iso3 == cc][1]))
}

# Assemble a per-country long-run table from a fitted system.
extract_group <- function(fit, country_names, estimator, group) {
  if (is.null(fit)) return(tibble())
  rows <- list()
  lr1 <- c(); lr2 <- c(); lam <- c()
  for (i in seq_len(fit$N)) {
    cols <- (fit$offsets[i] + 1):fit$offsets[i + 1]
    beta <- if (!is.null(fit$theta)) fit$theta[cols] else NA
    V    <- fit$V[cols, cols, drop = FALSE]
    nm   <- colnames(fit$unit_parts[[i]]$Z)
    lr   <- long_run_table(beta, V, nm, XVARS)
    b1 <- lr$lr[1]; b2 <- lr$lr[2]
    tp <- exp(-b1 / (2 * b2))
    rows[[i]] <- tibble(
      group = group, estimator = estimator, country = country_names[i],
      b1 = b1, b1_se = lr$lr_se[1],
      b2 = b2, b2_se = lr$lr_se[2],
      turning_point = tp,
      lambda = lr$lambda, lambda_se = lr$lambda_se)
    lr1 <- c(lr1, b1); lr2 <- c(lr2, b2); lam <- c(lam, lr$lambda)
  }
  mg <- tibble(
    group = group, estimator = estimator, country = "Mean-group",
    b1 = mean(lr1), b1_se = sd(lr1) / sqrt(length(lr1)),
    b2 = mean(lr2), b2_se = sd(lr2) / sqrt(length(lr2)),
    turning_point = exp(-mean(lr1) / (2 * mean(lr2))),
    lambda = mean(lam), lambda_se = sd(lam) / sqrt(length(lam)))
  bind_rows(bind_rows(rows), mg)
}

sur_all <- list(); fm_all <- list()
for (g in GROUPS) {
  gp <- group_parts(panel %>% filter(re_group == g))
  sur <- tryCatch(fit_sur_ardl(gp$parts),    error = function(e) NULL)
  fm  <- tryCatch(fit_fm_sur_ardl(gp$parts), error = function(e) NULL)
  sur_all[[g]] <- extract_group(sur, gp$names, "SUR-ARDL",    g)
  fm_all[[g]]  <- extract_group(fm,  gp$names, "FM-SUR-ARDL", g)
}

write_csv(bind_rows(sur_all), "sur_ardl_long_run.csv")
write_csv(bind_rows(fm_all),  "fm_sur_ardl_long_run.csv")

cat("Main estimation done. Run 05_baselines.R next.\n")
