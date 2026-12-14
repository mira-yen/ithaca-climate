# R/prep.R -- download + clean NOAA GHCN-Daily data for Ithaca (Cornell Univ.)
# Station: USC00304174. Source: NOAA NCEI Global Historical Climatology Network - Daily
library(tidyverse)

station_id <- "USC00304174"
raw_path   <- file.path("data", paste0(station_id, ".csv"))
url <- paste0(
  "https://www.ncei.noaa.gov/data/global-historical-climatology-network-daily/access/",
  station_id, ".csv"
)

# Download once, then reuse the local copy (commit data/ to GitHub for reproducibility)
if (!file.exists(raw_path)) {
  dir.create("data", showWarnings = FALSE)
  download.file(url, raw_path, mode = "wb", quiet = TRUE)
}

raw <- read_csv(raw_path, show_col_types = FALSE)

# Keep only the columns we need; add a TMAX/TMIN column if one is missing
for (col in c("TMAX", "TMIN")) if (!col %in% names(raw)) raw[[col]] <- NA_real_

daily <- raw |>
  transmute(
    date = as.Date(DATE),
    tmax = as.numeric(TMAX),
    tmin = as.numeric(TMIN)
  )

# GHCN-D temperatures are sometimes stored in tenths of a degree C.
# If values look too large to be degrees C, convert.
if (median(abs(daily$tmax), na.rm = TRUE) > 60) {
  daily <- daily |> mutate(tmax = tmax / 10, tmin = tmin / 10)
}

daily <- daily |>
  filter(!is.na(tmax) | !is.na(tmin)) |>
  mutate(
    tmean = (tmax + tmin) / 2,
    year  = lubridate::year(date),
    month = lubridate::month(date),
    # Winter season = Dec of year Y + Jan/Feb of year Y+1, labelled Y+1
    winter_year = if_else(month == 12, year + 1L, year)
  )

# ---- Annual summaries (only years with good coverage) ----
annual <- daily |>
  filter(!is.na(tmean)) |>
  group_by(year) |>
  summarise(n_days = n(), mean_temp = mean(tmean), .groups = "drop") |>
  filter(n_days >= 330)   # require ~90% of days observed

# ---- Winter (Dec-Feb) summaries ----
winter <- daily |>
  filter(month %in% c(12, 1, 2), !is.na(tmean)) |>
  group_by(winter_year) |>
  summarise(n_days = n(), mean_temp = mean(tmean), .groups = "drop") |>
  filter(n_days >= 80)    # ~90% of ~90 winter days

# ---- Extreme-day counts ----
extremes <- daily |>
  group_by(year) |>
  summarise(
    n_obs        = sum(!is.na(tmin) & !is.na(tmax)),
    freezing_nights = sum(tmin < 0, na.rm = TRUE),
    hot_days        = sum(tmax >= 30, na.rm = TRUE),
    .groups = "drop"
  ) |>
  filter(n_obs >= 330) |>
  pivot_longer(c(freezing_nights, hot_days),
               names_to = "type", values_to = "days") |>
  mutate(type = recode(type,
    freezing_nights = "Freezing nights (low below 0 °C)",
    hot_days        = "Hot days (high 30 °C or above)"))

# ---- Month x year anomaly (vs. 1991-2020-style baseline from the record itself) ----
monthly <- daily |>
  filter(!is.na(tmean)) |>
  group_by(year, month) |>
  summarise(n = n(), mean_temp = mean(tmean), .groups = "drop") |>
  filter(n >= 25)

baseline <- monthly |>
  filter(year >= 1961, year <= 1990) |>
  group_by(month) |>
  summarise(base = mean(mean_temp), .groups = "drop")

monthly <- monthly |>
  inner_join(baseline, by = "month") |>
  mutate(anomaly = mean_temp - base)

# ---- Headline numbers used in the narrative ----
fit <- lm(mean_temp ~ year, data = annual)
slope_decade <- unname(coef(fit)["year"]) * 10

winter_fit <- lm(mean_temp ~ winter_year, data = winter)
winter_slope_decade <- unname(coef(winter_fit)["winter_year"]) * 10

first_year <- min(annual$year)
last_year  <- max(annual$year)

early_mean  <- mean(annual$mean_temp[annual$year < first_year + 30])
recent_mean <- mean(annual$mean_temp[annual$year > last_year - 30])
warmest_year <- annual$year[which.max(annual$mean_temp)]
