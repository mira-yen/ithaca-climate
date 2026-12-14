# How much has Ithaca warmed?
Scrollytelling data story (Quarto + Closeread + ggplot2) using NOAA GHCN-Daily data
for station USC00304174 (Ithaca Cornell Univ.).

## Reproduce
1. Install R packages: `install.packages(c("tidyverse", "scales"))`
2. Install [Quarto](https://quarto.org) (>= 1.3).
3. `quarto render` (the first run downloads the data into `data/`).
4. Output goes to `docs/`.
