# Shared visual style: clean, high-contrast, colorblind-safe
library(ggplot2)

col_warm <- "#c2410c"   # burnt orange (warm)
col_cold <- "#1d4ed8"   # strong blue (cold)
col_grey <- "#4b5563"

theme_ithaca <- function(base_size = 14) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title.position = "plot",
      plot.title    = element_text(face = "bold", size = base_size + 2),
      plot.subtitle = element_text(color = col_grey),
      plot.caption  = element_text(color = col_grey, size = base_size - 4, hjust = 0),
      panel.grid.minor = element_blank(),
      legend.position  = "bottom",
      text = element_text(color = "#111827")
    )
}
theme_set(theme_ithaca())

caption_noaa <- "Data: NOAA NCEI GHCN-Daily, station USC00304174 (Ithaca Cornell Univ.)"
