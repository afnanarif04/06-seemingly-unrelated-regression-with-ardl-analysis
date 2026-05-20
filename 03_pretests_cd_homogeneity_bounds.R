# =============================================================================
# 03_pretests_cd_homogeneity_bounds.R
# -----------------------------------------------------------------------------
# Cross-sectional dependence (Pesaran CD), slope homogeneity (Pesaran-Yamagata),
# and the single-equation bounds F statistic for each unit on the main sample.
# Output: cd_test_results.csv, slope_homogeneity.csv, bounds_F_country.csv
# =============================================================================
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

required_packages <- c("tidyverse", "plm")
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

# -----------------------------------------------------------------------------
# Cross-sectional dependence and slope homogeneity
# -----------------------------------------------------------------------------
pdat <- pdata.frame(panel, index = c("iso3", "year"))
form <- lco2 ~ lgdp + lgdp2

cd <- tryCatch(pcdtest(form, data = pdat, test = "cd"),
               error = function(e) NULL)
cd_out <- tibble(
  test = "Pesaran CD",
  statistic = if (!is.null(cd)) as.numeric(cd$statistic) else NA,
  p_value   = if (!is.null(cd)) as.numeric(cd$p.value)   else NA)
write_csv(cd_out, "cd_test_results.csv")

sh <- tryCatch(phtest(form, data = pdat, method = "aux"),
               error = function(e) NULL)
sh_out <- tibble(
  test = "Slope homogeneity",
  statistic = if (!is.null(sh)) as.numeric(sh$statistic) else NA,
  p_value   = if (!is.null(sh)) as.numeric(sh$p.value)   else NA)
write_csv(sh_out, "slope_homogeneity.csv")

# -----------------------------------------------------------------------------
# Single-equation bounds F statistic per unit
# -----------------------------------------------------------------------------
rows <- list()
for (cc in unique(panel$iso3)) {
  d <- panel %>% filter(iso3 == cc) %>% arrange(year)
  parts <- tryCatch(build_ardl_ec(d, "lco2", XVARS, trend = TRUE),
                    error = function(e) NULL)
  if (is.null(parts)) next
  Fstat <- tryCatch(bounds_F(parts), error = function(e) NA)
  rows[[length(rows) + 1]] <- tibble(country = d$country[1], bounds_F = Fstat)
}
write_csv(bind_rows(rows), "bounds_F_country.csv")

cat("Pre-tests done. Run 04_sur_ardl.R next.\n")
