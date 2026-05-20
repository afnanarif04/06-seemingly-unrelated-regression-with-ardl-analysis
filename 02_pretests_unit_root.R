# =============================================================================
# 02_pretests_unit_root.R
# -----------------------------------------------------------------------------
# Augmented Dickey-Fuller and KPSS unit root tests for the outcome and the
# income regressors, country by country, on the main 15-economy sample.
# Output: unit_root_adf_country.csv, unit_root_kpss_country.csv
# =============================================================================
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

required_packages <- c("tidyverse", "urca")
new_pkgs <- required_packages[!(required_packages %in% installed.packages()[, "Package"])]
if (length(new_pkgs) > 0) install.packages(new_pkgs)
invisible(lapply(required_packages, library, character.only = TRUE))

select    <- dplyr::select
filter    <- dplyr::filter
rename    <- dplyr::rename
mutate    <- dplyr::mutate
arrange   <- dplyr::arrange
summarise <- dplyr::summarise

panel <- readRDS("panel.rds")$main
VARS  <- c("lco2", "lgdp", "lgdp2")

adf_one <- function(x, type = "trend") {
  t <- tryCatch(ur.df(x, type = type, selectlags = "AIC"),
                error = function(e) NULL)
  if (is.null(t)) return(c(stat = NA, crit5 = NA))
  c(stat = as.numeric(t@teststat[1]), crit5 = as.numeric(t@cval[1, "5pct"]))
}
kpss_one <- function(x) {
  t <- tryCatch(ur.kpss(x, type = "tau", lags = "short"),
                error = function(e) NULL)
  if (is.null(t)) return(c(stat = NA, crit5 = NA))
  c(stat = as.numeric(t@teststat[1]), crit5 = as.numeric(t@cval[1, "5pct"]))
}

adf_rows <- list(); kpss_rows <- list()
for (cc in unique(panel$iso3)) {
  d <- panel %>% filter(iso3 == cc) %>% arrange(year)
  for (v in VARS) {
    x  <- d[[v]]
    a0 <- adf_one(x, "trend");      a1 <- adf_one(diff(x), "drift")
    k0 <- kpss_one(x);              k1 <- kpss_one(diff(x))
    adf_rows[[length(adf_rows) + 1]] <- tibble(
      country = d$country[1], variable = v,
      adf_level = a0["stat"], adf_level_c5 = a0["crit5"],
      adf_diff  = a1["stat"], adf_diff_c5  = a1["crit5"])
    kpss_rows[[length(kpss_rows) + 1]] <- tibble(
      country = d$country[1], variable = v,
      kpss_level = k0["stat"], kpss_level_c5 = k0["crit5"],
      kpss_diff  = k1["stat"], kpss_diff_c5  = k1["crit5"])
  }
}

write_csv(bind_rows(adf_rows),  "unit_root_adf_country.csv")
write_csv(bind_rows(kpss_rows), "unit_root_kpss_country.csv")

cat("Unit root tests done. Run 03_pretests_cd_homogeneity_bounds.R next.\n")
