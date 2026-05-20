# =============================================================================
# 06_robustness.R
# -----------------------------------------------------------------------------
# Two robustness checks reported in the empirical section.
#   Check 1 (EU climate policy regime): the same economies are regrouped by
#           climate policy regime rather than renewable adoption, and the
#           SUR-ARDL system is re-estimated within each regime group.
#   Check 2 (cubic specification): the quadratic long-run relationship is
#           replaced by a cubic one on the separate nine-economy panel.
# Output: robustness_eu_regime_long_run.csv, robustness_cubic_long_run.csv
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

dat <- readRDS("panel.rds")

# -----------------------------------------------------------------------------
# Helper: estimate SUR-ARDL within each level of a grouping variable.
# -----------------------------------------------------------------------------
estimate_by_group <- function(panel, group_var, xvars, group_levels) {
  out <- list()
  for (g in group_levels) {
    d_group <- panel %>% filter(.data[[group_var]] == g)
    yrs <- d_group %>%
      group_by(year) %>%
      summarise(n = dplyr::n_distinct(iso3), .groups = "drop") %>%
      filter(n == dplyr::n_distinct(d_group$iso3)) %>%
      pull(year)
    d_group <- d_group %>% filter(year %in% yrs)
    isos <- unique(d_group$iso3)
    parts <- lapply(isos, function(cc) {
      d <- d_group %>% filter(iso3 == cc) %>% arrange(year)
      build_ardl_ec(d, "lco2", xvars, trend = TRUE)
    })
    nm <- sapply(isos, function(cc) d_group$country[d_group$iso3 == cc][1])
    fit <- tryCatch(fit_sur_ardl(parts), error = function(e) NULL)
    if (is.null(fit)) next
    lr1 <- c(); lr2 <- c(); lam <- c(); grp <- list()
    for (i in seq_len(fit$N)) {
      cols <- (fit$offsets[i] + 1):fit$offsets[i + 1]
      lr <- long_run_table(fit$theta[cols], fit$V[cols, cols, drop = FALSE],
                           colnames(fit$unit_parts[[i]]$Z), xvars)
      b1 <- lr$lr[1]; b2 <- lr$lr[2]
      grp[[i]] <- tibble(
        group = g, country = nm[i],
        b1 = b1, b1_se = lr$lr_se[1], b2 = b2, b2_se = lr$lr_se[2],
        turning_point = exp(-b1 / (2 * b2)),
        lambda = lr$lambda, lambda_se = lr$lambda_se)
      lr1 <- c(lr1, b1); lr2 <- c(lr2, b2); lam <- c(lam, lr$lambda)
    }
    mg <- tibble(group = g, country = "Mean-group",
                 b1 = mean(lr1), b1_se = sd(lr1) / sqrt(length(lr1)),
                 b2 = mean(lr2), b2_se = sd(lr2) / sqrt(length(lr2)),
                 turning_point = exp(-mean(lr1) / (2 * mean(lr2))),
                 lambda = mean(lam), lambda_se = sd(lam) / sqrt(length(lam)))
    out[[g]] <- bind_rows(bind_rows(grp), mg)
  }
  bind_rows(out)
}

# -----------------------------------------------------------------------------
# Check 1: EU climate policy regime
# -----------------------------------------------------------------------------
eu_levels <- c("EU-ETS", "Post2004", "Non-EU")
eu_res <- estimate_by_group(dat$eu, "eu_group", c("lgdp", "lgdp2"), eu_levels)
write_csv(eu_res, "robustness_eu_regime_long_run.csv")

# -----------------------------------------------------------------------------
# Check 2: cubic specification on the nine-economy panel
# -----------------------------------------------------------------------------
cubic_panel <- dat$cubic %>% mutate(cubic_all = "Cubic")
cubic_res <- estimate_by_group(cubic_panel, "cubic_all",
                               c("lgdp", "lgdp2", "lgdp3"), "Cubic")
write_csv(cubic_res, "robustness_cubic_long_run.csv")

cat("Robustness checks done. Run 07_all_results_excel.R next.\n")
