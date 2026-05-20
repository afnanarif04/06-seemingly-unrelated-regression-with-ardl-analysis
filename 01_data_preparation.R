# =============================================================================
# 01_data_preparation.R
# -----------------------------------------------------------------------------
# Build the analysis panel for the seemingly unrelated bounds testing study.
# Reads the prepared Excel workbook, filters to the study period, constructs
# the log transformations, assigns the renewable adoption groups, and saves a
# single .rds object consumed by every downstream script.
#
# Sample : 15 European economies, 1990-2022 (main application)
#          9 additional economies flagged for the cubic robustness panel
# Source : Our World in Data (CO2 per capita), World Bank WDI (GDP per capita,
#          renewable share). Exact download links are in the data dictionary
#          sheet of ekc_panel_data.xlsx and in the README.
# =============================================================================
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

required_packages <- c("tidyverse", "readxl")
new_pkgs <- required_packages[!(required_packages %in% installed.packages()[, "Package"])]
if (length(new_pkgs) > 0) install.packages(new_pkgs)
invisible(lapply(required_packages, library, character.only = TRUE))

select    <- dplyr::select
filter    <- dplyr::filter
rename    <- dplyr::rename
mutate    <- dplyr::mutate
arrange   <- dplyr::arrange
summarise <- dplyr::summarise

DATA_FILE  <- "ekc_panel_data.xlsx"
START_YEAR <- 1990
END_YEAR   <- 2022

# -----------------------------------------------------------------------------
# 1. Read prepared panel
# -----------------------------------------------------------------------------
raw <- read_excel(DATA_FILE, sheet = "panel_data")

# -----------------------------------------------------------------------------
# 2. Filter to study period and construct transformations
# -----------------------------------------------------------------------------
panel <- raw %>%
  filter(year >= START_YEAR, year <= END_YEAR) %>%
  filter(!is.na(co2_pcap), !is.na(gdp_pcap), co2_pcap > 0, gdp_pcap > 0) %>%
  mutate(
    lco2  = log(co2_pcap),
    lgdp  = log(gdp_pcap),
    lgdp2 = log(gdp_pcap)^2,
    lgdp3 = log(gdp_pcap)^3
  ) %>%
  arrange(iso3, year)

# -----------------------------------------------------------------------------
# 3. Define the three analysis samples
# -----------------------------------------------------------------------------
# Main sample: the 15 European economies carrying a renewable adoption group.
panel_main <- panel %>% filter(!is.na(re_group))

# EU climate policy regime sample: same economies, regrouped by policy regime.
panel_eu <- panel %>% filter(!is.na(eu_group))

# Cubic robustness sample: the 9 economies flagged for the cubic panel.
panel_cubic <- panel %>% filter(cubic_panel == "Yes")

# -----------------------------------------------------------------------------
# 4. Report and save
# -----------------------------------------------------------------------------
report <- function(d, label) {
  cat(sprintf("%-22s N = %2d   T = %2d   (%d-%d)\n",
              label,
              dplyr::n_distinct(d$iso3),
              dplyr::n_distinct(d$year),
              min(d$year), max(d$year)))
}
cat("Analysis samples\n")
cat("----------------\n")
report(panel_main,  "Main (renewable):")
report(panel_eu,    "EU policy regime:")
report(panel_cubic, "Cubic robustness:")

saveRDS(list(main = panel_main, eu = panel_eu, cubic = panel_cubic),
        "panel.rds")

cat("\nData preparation done. Run 02_pretests_unit_root.R next.\n")
