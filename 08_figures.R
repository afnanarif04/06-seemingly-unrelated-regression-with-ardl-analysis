# =============================================================================
# 08_figures.R
# -----------------------------------------------------------------------------
# Publication figures for the empirical section. Country-level scatter of log
# CO2 against log GDP per capita with a fitted quadratic curve, faceted by
# economy within each renewable adoption group. Black and white, line based,
# no in-figure titles.
# Output: figure1_ekc_high.png, figure1_ekc_mid.png, figure1_ekc_low.png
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

panel <- readRDS("panel.rds")$main

fig_theme <- theme_bw() +
  theme(legend.position = "none",
        strip.background = element_rect(fill = "grey90"),
        panel.grid.minor = element_blank())

make_group_fig <- function(g, file) {
  d <- panel %>% filter(re_group == g)
  p <- ggplot(d, aes(x = lgdp, y = lco2)) +
    geom_point(shape = 1, size = 1.2, colour = "black") +
    geom_smooth(method = "lm", formula = y ~ poly(x, 2),
                se = FALSE, colour = "black", linewidth = 0.6) +
    facet_wrap(~ country, scales = "free") +
    labs(x = "Log GDP per capita", y = "Log CO2 per capita") +
    fig_theme
  ggsave(file, p, width = 7, height = 4.5, dpi = 300)
}

make_group_fig("High", "figure1_ekc_high.png")
make_group_fig("Mid",  "figure1_ekc_mid.png")
make_group_fig("Low",  "figure1_ekc_low.png")

cat("Figures saved. Replication pipeline complete.\n")
