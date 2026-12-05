# =====================================================================
# Step 1 (FINAL): Load, clean, merge weather, and export shareable data
# Project: NYC 311 Heating Complaints, Temperature, and Resolution Speed
# Scope  : HPD complaints of type HEAT/HOT WATER, created 2025-10-01 to 2026-05-31
#
# Inputs  (downloaded automatically on first run, then cached in data/):
#   data/311_heat_raw_snapshot.csv   raw 311 snapshot (Socrata, dataset erm2-nwe9)
#   data/weather_daily.csv           daily weather (Open-Meteo, Central Park)
#
# Outputs (folder shared_data/, each dataset as CSV and RDS):
#   complaints_sample   50,000 random complaints with weather   -> Tasks 2, 3B
#   daily_counts        borough-day counts with weather + lags  -> Tasks 1, 3A
#   complaints_full     all cleaned complaints with weather     -> optional
#   weather_daily       daily weather                           -> reference
#   data_dictionary.csv variable descriptions
#   cleaning_log.csv    row counts after each cleaning step
# =====================================================================

library(tidyverse)
library(lubridate)

options(scipen = 999)   # never write large integers in scientific notation
set.seed(2026)          # fixed seed for the random sample

# ---------------------------------------------------------------------
# 0. Settings
# ---------------------------------------------------------------------
START_DATE    <- as.Date("2025-10-01")
END_DATE      <- as.Date("2026-05-31")
TRAIN_END     <- as.Date("2026-01-31")   # train: Oct 2025 - Jan 2026; test: Feb - May 2026
TZ_NY         <- "America/New_York"
# SNAPSHOT_TIME (time the raw data was downloaded) is recorded automatically in section 1.
SAMPLE_N      <- 50000
BOROUGHS      <- c("BRONX", "BROOKLYN", "MANHATTAN", "QUEENS", "STATEN ISLAND")

dir.create("data",        showWarnings = FALSE)
dir.create("shared_data", showWarnings = FALSE)

# ---------------------------------------------------------------------
# 1. Download the 311 data (first run only; later runs read the cached file)
# ---------------------------------------------------------------------
raw_path <- "data/311_heat_raw_snapshot.csv"

if (!file.exists(raw_path)) {
  base   <- "https://data.cityofnewyork.us/resource/erm2-nwe9.csv"
  select <- "unique_key,created_date,closed_date,agency,complaint_type,borough,status"
  where  <- sprintf(
    "agency='HPD' AND complaint_type='HEAT/HOT WATER' AND created_date >= '%sT00:00:00' AND created_date < '%sT00:00:00'",
    START_DATE, END_DATE + 1
  )
  enc  <- function(x) URLencode(x, reserved = TRUE)
  page <- 50000

  fetch_page <- function(offset) {
    url <- paste0(base,
                  "?$select=", enc(select),
                  "&$where=",  enc(where),
                  "&$order=unique_key",
                  "&$limit=",  format(page,   scientific = FALSE),
                  "&$offset=", format(offset, scientific = FALSE))
    read_csv(url, col_types = cols(.default = "c"), progress = FALSE)
  }

  pages  <- list()
  offset <- 0
  repeat {
    df <- fetch_page(offset)
    pages[[length(pages) + 1]] <- df
    message("downloaded rows: ", offset + nrow(df))
    if (nrow(df) < page) break
    offset <- offset + page
  }
  write_csv(bind_rows(pages), raw_path)
}

raw <- read_csv(raw_path, col_types = cols(.default = "c"), show_col_types = FALSE)
cat("Raw rows:", nrow(raw), "\n")

# Record when the raw file was downloaded (saved once, then reused on every later run)
snapshot_path <- "data/snapshot_time.txt"
if (!file.exists(snapshot_path)) {
  writeLines(format(file.info(raw_path)$mtime, "%Y-%m-%d %H:%M:%S", tz = TZ_NY), snapshot_path)
}
SNAPSHOT_TIME <- ymd_hms(readLines(snapshot_path), tz = TZ_NY)
cat("Snapshot (download) time:", format(SNAPSHOT_TIME, "%Y-%m-%d %H:%M:%S"), "\n")

# ---------------------------------------------------------------------
# 2. Clean the 311 data (with a row-count log after each step)
# ---------------------------------------------------------------------
d <- raw %>%
  mutate(
    created_date = ymd_hms(created_date, tz = TZ_NY),
    closed_date  = ymd_hms(closed_date,  tz = TZ_NY),
    borough      = str_to_upper(str_trim(borough)),
    status       = str_to_title(status)
  )

n_raw <- nrow(d)

d <- d %>% distinct(unique_key, .keep_all = TRUE)
n_dedup <- nrow(d)

d <- d %>% filter(!is.na(created_date))
n_created <- nrow(d)

d <- d %>% filter(borough %in% BOROUGHS)
n_borough <- nrow(d)

d <- d %>% filter(is.na(closed_date) | closed_date >= created_date)
n_order <- nrow(d)

d <- d %>% filter(is.na(closed_date) | closed_date > created_date)   # drops zero-duration rows
n_zero <- nrow(d)

d <- d %>% filter(as.Date(created_date, tz = TZ_NY) >= START_DATE,
                  as.Date(created_date, tz = TZ_NY) <= END_DATE)
n_final <- nrow(d)

cleaning_log <- tibble(
  step = c("Raw download",
           "Drop duplicate unique_key",
           "Drop missing created_date",
           "Drop missing/unspecified borough",
           "Drop closed_date earlier than created_date",
           "Drop zero-duration requests",
           "Keep created date within study window"),
  rows_remaining = c(n_raw, n_dedup, n_created, n_borough, n_order, n_zero, n_final)
) %>%
  mutate(rows_removed = lag(rows_remaining, default = first(rows_remaining)) - rows_remaining)

print(cleaning_log)

# ---------------------------------------------------------------------
# 3. Construct variables (closed date missing = right-censored)
# ---------------------------------------------------------------------
dow_labels <- c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")   # locale-independent

d <- d %>%
  mutate(
    created_day = as.Date(created_date, tz = TZ_NY),
    event       = as.integer(!is.na(closed_date)),                    # 1 = closed, 0 = still open (censored)
    end_time    = if_else(event == 1L, closed_date, SNAPSHOT_TIME),   # censored requests: time until snapshot
    time_hours  = as.numeric(difftime(end_time, created_date, units = "hours")),
    time_days   = time_hours / 24,
    log_time    = if_else(event == 1L, log(time_hours), NA_real_),    # log closing time (closed requests only)
    closed_3d   = case_when(
      event == 1L & time_days <= 3 ~ 1L,
      event == 1L & time_days >  3 ~ 0L,
      event == 0L & time_days >  3 ~ 0L,   # still open after more than 3 days
      TRUE                         ~ NA_integer_
    ),
    borough     = factor(borough, levels = BOROUGHS),
    dow         = factor(wday(created_day, week_start = 1), levels = 1:7, labels = dow_labels),
    day_index   = as.integer(created_day - START_DATE),               # 0 = 2025-10-01
    split       = if_else(created_day <= TRAIN_END, "train", "test")
  )

cat("\nStill open at snapshot:", sum(d$event == 0),
    sprintf("(%.1f%%)\n", 100 * mean(d$event == 0)))
cat("Closing time in hours (closed requests):\n")
print(summary(d$time_hours[d$event == 1]))

# ---------------------------------------------------------------------
# 4. Weather data (Open-Meteo, Central Park coordinates)
# ---------------------------------------------------------------------
weather_path <- "data/weather_daily.csv"

if (!file.exists(weather_path)) {
  w_url <- paste0(
    "https://archive-api.open-meteo.com/v1/archive",
    "?latitude=40.7794&longitude=-73.9632",
    "&start_date=", START_DATE, "&end_date=", END_DATE,
    "&daily=temperature_2m_mean,temperature_2m_min,temperature_2m_max,precipitation_sum",
    "&temperature_unit=fahrenheit&precipitation_unit=inch",
    "&timezone=America%2FNew_York&format=csv"
  )
  # The first 3 lines of the Open-Meteo CSV are metadata
  write_csv(read_csv(w_url, skip = 3, show_col_types = FALSE), weather_path)
}

weather_raw <- read_csv(weather_path, show_col_types = FALSE)
names(weather_raw) <- sub(" \\(.*\\)$", "", names(weather_raw))   # strip units such as " (°F)"

weather <- weather_raw %>%
  transmute(
    date      = as.Date(time),
    temp_mean = temperature_2m_mean,   # degrees Fahrenheit
    temp_min  = temperature_2m_min,
    temp_max  = temperature_2m_max,
    precip    = precipitation_sum      # inches
  )

cat("\nWeather days:", nrow(weather), " missing values:", sum(is.na(weather)), "\n")

# ---------------------------------------------------------------------
# 5. Analysis datasets
# ---------------------------------------------------------------------
# 5.1 Complaint-level data (Tasks 2 and 3B)
complaints_full <- d %>%
  left_join(weather, by = c("created_day" = "date")) %>%
  arrange(created_date, unique_key) %>%        # fixed order so the sample is reproducible
  select(unique_key, created_date, closed_date, created_day, borough, status,
         event, time_hours, time_days, log_time, closed_3d,
         dow, day_index, split, temp_mean, temp_min, temp_max, precip)

stopifnot(!anyNA(complaints_full$temp_mean))

complaints_sample <- complaints_full %>% slice_sample(n = SAMPLE_N)

# 5.2 Borough-day counts (Tasks 1 and 3A), built from ALL cleaned complaints
lag_mean <- function(x, k = 7) {
  # mean of the previous k days (excluding the current day); NA for the first k days
  vapply(seq_along(x),
         function(i) if (i <= k) NA_real_ else mean(x[(i - k):(i - 1)]),
         numeric(1))
}

daily_counts <- d %>%
  count(borough, created_day, name = "n_complaints") %>%
  complete(borough,
           created_day = seq(START_DATE, END_DATE, by = "day"),
           fill = list(n_complaints = 0L)) %>%
  arrange(borough, created_day) %>%
  group_by(borough) %>%
  mutate(n_lag1       = dplyr::lag(n_complaints, 1),      # same borough, previous day
         n_lag7_mean  = lag_mean(n_complaints, 7)) %>%    # same borough, previous 7 days
  ungroup()

city_daily <- daily_counts %>%
  group_by(created_day) %>%
  summarise(city_n = sum(n_complaints), .groups = "drop") %>%
  arrange(created_day) %>%
  mutate(city_n_lag1      = dplyr::lag(city_n, 1),        # citywide, previous day
         city_n_lag7_mean = lag_mean(city_n, 7)) %>%      # citywide, previous 7 days
  select(-city_n)

daily_counts <- daily_counts %>%
  left_join(city_daily, by = "created_day") %>%
  left_join(weather, by = c("created_day" = "date")) %>%
  mutate(
    dow       = factor(wday(created_day, week_start = 1), levels = 1:7, labels = dow_labels),
    day_index = as.integer(created_day - START_DATE),
    split     = if_else(created_day <= TRAIN_END, "train", "test")
  )

# ---------------------------------------------------------------------
# 6. Data dictionary
# ---------------------------------------------------------------------
data_dictionary <- tribble(
  ~dataset,             ~variable,         ~description,
  "complaints_*",       "unique_key",      "311 request ID",
  "complaints_*",       "created_date",    "Request creation time (New York local time)",
  "complaints_*",       "closed_date",     "Request closing time (New York local time); empty if still open at snapshot",
  "complaints_*",       "created_day",     "Calendar date of created_date",
  "complaints_*",       "borough",         "BRONX, BROOKLYN, MANHATTAN, QUEENS, STATEN ISLAND",
  "complaints_*",       "status",          "Request status at snapshot (Closed or Open)",
  "complaints_*",       "event",           "1 = closed (event observed), 0 = still open at snapshot (right-censored)",
  "complaints_*",       "time_hours",      paste0("Hours from creation to closing; for open requests, hours from creation to snapshot (",
         format(SNAPSHOT_TIME, "%Y-%m-%d"), ")"),
  "complaints_*",       "time_days",       "time_hours / 24",
  "complaints_*",       "log_time",        "log(time_hours) for closed requests; empty for open requests",
  "complaints_*",       "closed_3d",       "Task 3B label: 1 = closed within 3 days, 0 = not",
  "complaints_*",       "dow",             "Day of week of creation (Mon-Sun)",
  "complaints_*",       "day_index",       "Days since 2025-10-01 (time trend)",
  "complaints_*",       "split",           "train = created through 2026-01-31; test = created from 2026-02-01",
  "complaints_*",       "temp_mean",       "Daily mean temperature (deg F), Central Park, Open-Meteo (model-based)",
  "complaints_*",       "temp_min",        "Daily minimum temperature (deg F)",
  "complaints_*",       "temp_max",        "Daily maximum temperature (deg F)",
  "complaints_*",       "precip",          "Daily precipitation (inches)",
  "daily_counts",       "borough",         "Borough",
  "daily_counts",       "created_day",     "Calendar date",
  "daily_counts",       "n_complaints",    "Number of complaints in that borough on that day (0 if none)",
  "daily_counts",       "n_lag1",          "Same borough, previous day count (empty on the first day)",
  "daily_counts",       "n_lag7_mean",     "Same borough, mean count of the previous 7 days (empty for the first 7 days)",
  "daily_counts",       "city_n_lag1",     "Citywide count on the previous day",
  "daily_counts",       "city_n_lag7_mean","Citywide mean count of the previous 7 days",
  "daily_counts",       "temp_mean, temp_min, temp_max, precip", "Same-day weather (same as above)",
  "daily_counts",       "dow, day_index, split", "Same definitions as above"
)

# ---------------------------------------------------------------------
# 7. Export (CSV for everyone, RDS for R users)
# ---------------------------------------------------------------------
# Date-times are written as text in New York local time, because write_csv()
# would otherwise convert POSIXct values to UTC.
fmt_dt <- function(df) {
  df %>% mutate(across(where(is.POSIXct), ~ format(.x, "%Y-%m-%d %H:%M:%S", tz = TZ_NY)))
}

save_both <- function(df, name) {
  saveRDS(df, file.path("shared_data", paste0(name, ".rds")))
  write_csv(fmt_dt(df), file.path("shared_data", paste0(name, ".csv")), na = "")
}

save_both(complaints_sample, "complaints_sample")
save_both(daily_counts,      "daily_counts")
save_both(complaints_full,   "complaints_full")
save_both(weather,           "weather_daily")
write_csv(data_dictionary,   "shared_data/data_dictionary.csv")
write_csv(cleaning_log,      "shared_data/cleaning_log.csv")

# ---------------------------------------------------------------------
# 8. Final checks
# ---------------------------------------------------------------------
checks <- tribble(
  ~check,                           ~expected, ~actual,
  "Raw rows",                       341824,    n_raw,
  "Rows removed in cleaning",       23,        n_raw - n_final,
  "Open (censored) requests",       11149,     sum(complaints_full$event == 0),
  "Weather days",                   243,       nrow(weather),
  "Borough-day rows",               1215,      nrow(daily_counts),
  "Sample size",                    50000,     nrow(complaints_sample),
  "Sum of daily counts = clean n",  n_final,   sum(daily_counts$n_complaints)
) %>% mutate(match = expected == actual)

cat("\n--- Final checks ---\n")
print(checks)

cat("\nBorough shares:\n")
print(daily_counts %>%
        group_by(borough) %>%
        summarise(total = sum(n_complaints), .groups = "drop") %>%
        mutate(share = round(total / sum(total), 4)))

cat("\nFiles written to shared_data/:\n")
print(list.files("shared_data"))
