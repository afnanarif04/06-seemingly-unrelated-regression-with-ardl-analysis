# =============================================================================
# 07_all_results_excel.R
# -----------------------------------------------------------------------------
# Consolidate every result table into a single Excel workbook with one sheet
# per result. This is the only script that writes Excel output.
# Output: ALL_RESULTS.xlsx
# =============================================================================
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

required_packages <- c("tidyverse", "openxlsx")
new_pkgs <- required_packages[!(required_packages %in% installed.packages()[, "Package"])]
if (length(new_pkgs) > 0) install.packages(new_pkgs)
invisible(lapply(required_packages, library, character.only = TRUE))

select    <- dplyr::select
filter    <- dplyr::filter
rename    <- dplyr::rename
mutate    <- dplyr::mutate
arrange   <- dplyr::arrange
summarise <- dplyr::summarise

rd <- function(f) if (file.exists(f)) read_csv(f, show_col_types = FALSE) else tibble()

wb <- createWorkbook()
hdr_st  <- createStyle(textDecoration = "bold", halign = "center",
                       fgFill = "#D9E1F2", border = "Bottom")
note_st <- createStyle(fontSize = 9, fontColour = "#555555",
                       textDecoration = "italic")

add_sheet <- function(wb, nm, data, note = NULL) {
  addWorksheet(wb, nm)
  if (nrow(data) == 0) { writeData(wb, nm, "No data."); return(invisible()) }
  writeData(wb, nm, data, startRow = 1, headerStyle = hdr_st)
  setColWidths(wb, nm, cols = seq_along(data), widths = "auto")
  if (!is.null(note)) {
    nr <- nrow(data) + 3
    writeData(wb, nm, note, startRow = nr, startCol = 1)
    addStyle(wb, nm, note_st, rows = nr, cols = 1)
  }
}

add_sheet(wb, "1.UnitRoot ADF",  rd("unit_root_adf_country.csv"),
          "ADF test, intercept and trend in levels, drift in differences. AIC lag selection.")
add_sheet(wb, "1b.UnitRoot KPSS", rd("unit_root_kpss_country.csv"),
          "KPSS test, trend stationary null in levels.")
add_sheet(wb, "2.CD Test",       rd("cd_test_results.csv"),
          "Pesaran cross-sectional dependence test.")
add_sheet(wb, "2b.Slope Homog",  rd("slope_homogeneity.csv"),
          "Slope homogeneity test.")
add_sheet(wb, "3.Bounds F",      rd("bounds_F_country.csv"),
          "Single-equation bounds F statistic, joint significance of lagged levels.")
add_sheet(wb, "4.SUR-ARDL",      rd("sur_ardl_long_run.csv"),
          "SUR-ARDL long-run coefficients, turning points, speed of adjustment.")
add_sheet(wb, "4b.FM-SUR-ARDL",  rd("fm_sur_ardl_long_run.csv"),
          "Fully modified SUR-ARDL long-run coefficients.")
add_sheet(wb, "5.Baseline OLS",  rd("baseline_ols_ardl_long_run.csv"),
          "Single-equation OLS-ARDL baseline.")
add_sheet(wb, "6.Robust EU",     rd("robustness_eu_regime_long_run.csv"),
          "Robustness: EU climate policy regime regrouping.")
add_sheet(wb, "7.Robust Cubic",  rd("robustness_cubic_long_run.csv"),
          "Robustness: cubic long-run specification, nine-economy panel.")

saveWorkbook(wb, "ALL_RESULTS.xlsx", overwrite = TRUE)

cat("All results consolidated to ALL_RESULTS.xlsx.",
    "Run 08_figures.R next.\n")
