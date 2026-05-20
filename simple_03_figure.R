# =============================================================================
# simple_03_figure.R
# -----------------------------------------------------------------------------
# A short, self-contained figure that plots the environmental Kuznets curve for
# the economies estimated in simple_02_estimation.R. For each economy it shows
# the scatter of log CO2 against log GDP per capita with a fitted quadratic
# curve. Base graphics only, so no plotting packages are required.
# Output: simple_ekc_figure.png
# =============================================================================
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

if (!requireNamespace("readxl", quietly = TRUE)) install.packages("readxl")
library(readxl)

DATA_FILE  <- "ekc_panel_data.xlsx"
GROUP      <- "High"
START_YEAR <- 1990
END_YEAR   <- 2022

raw <- as.data.frame(read_excel(DATA_FILE, sheet = "panel_data"))
raw <- raw[raw$year >= START_YEAR & raw$year <= END_YEAR &
           !is.na(raw$re_group) & raw$re_group == GROUP, ]
raw$lco2 <- log(raw$co2_pcap)
raw$lgdp <- log(raw$gdp_pcap)

isos <- unique(raw$iso3)
ncol_grid <- ceiling(sqrt(length(isos)))
nrow_grid <- ceiling(length(isos) / ncol_grid)

png("simple_ekc_figure.png", width = 7, height = 4.5, units = "in", res = 300)
op <- par(mfrow = c(nrow_grid, ncol_grid),
          mar = c(4, 4, 2, 1), cex = 0.7)

for (cc in isos) {
  d <- raw[raw$iso3 == cc, ]
  d <- d[order(d$lgdp), ]
  plot(d$lgdp, d$lco2, pch = 1, col = "black",
       xlab = "Log GDP per capita", ylab = "Log CO2 per capita",
       main = cc)
  fit <- lm(lco2 ~ lgdp + I(lgdp^2), data = d)
  xs  <- seq(min(d$lgdp), max(d$lgdp), length.out = 100)
  ys  <- predict(fit, newdata = data.frame(lgdp = xs))
  lines(xs, ys, col = "black", lwd = 1.5)
}

par(op)
dev.off()

cat("Saved simple_ekc_figure.png.\n")
cat("Simple example complete. See README for the full replication pipeline.\n")
