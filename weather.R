# weather data wrangling script
# requires .rds files from 01_clean_accident_data.R:
# - accident_state_monthly.rds
# - accident_daily.rds

pacman::p_load(
  tidyverse,
  lubridate,
  stringr,
  purrr
)

### setting directories,
### simplifies function
weather_folder <- "weather_raw"
app_dir <- getwd()

#### reading in the accident data for merging after weather 
### data processing is finished
accident_state_monthly <- readRDS(file.path(app_dir, "accident_state_monthly.rds"))
accident_daily <- readRDS(file.path(app_dir, "accident_daily.rds"))

#### these were some helpers needed because of mismatched file names that caused problems
### reading the raw data
standardize_weather_state <- function(x) {
  x <- str_to_upper(str_trim(as.character(x)))
  case_when(
    x == "ATL" ~ "GA",
    x == "MEM" ~ "TN",
    x == "BHM" ~ "AL",
    x == "ARK" ~ "AR",
    TRUE ~ x
  )
}

state_lookup <- tibble(
  state = str_to_upper(state.abb),
  state_name = state.name
)

#### reading in the raw weather files
read_weather_file <- function(file_path) {
  df <- read.csv(file_path, header = TRUE, sep = ",", stringsAsFactors = FALSE)

  state_code <- toupper(tools::file_path_sans_ext(basename(file_path)))
  df$state <- standardize_weather_state(state_code)

  if ("valid" %in% names(df)) {
    df$valid <- as.POSIXct(df$valid, format = "%Y-%m-%d %H:%M", tz = "UTC")
    df$date <- as.Date(df$valid)
  }

  num_cols <- c(
    "lon", "lat", "elevation", "tmpf", "dwpf", "relh", "drct", "sknt",
    "p01i", "alti", "mslp", "vsby", "gust", "skyl1", "skyl2", "skyl3",
    "skyl4", "ice_accretion_1hr", "ice_accretion_3hr", "ice_accretion_6hr",
    "peak_wind_gust", "peak_wind_drct", "feel", "snowdepth"
  )

  existing_num_cols <- intersect(num_cols, names(df))

  for (col in existing_num_cols) {
    df[[col]][df[[col]] == "null"] <- NA
    df[[col]] <- as.numeric(df[[col]])
  }

  df %>%
    mutate(across(where(is.character), ~ na_if(.x, "null")))
}

weather_files <- list.files(weather_folder, pattern = "\\.txt$", full.names = TRUE)

weather_df <- map_dfr(weather_files, read_weather_file) %>%
  mutate(state = standardize_weather_state(state)) %>%
  select(state, station, everything())

#### renaming weather variables
weather_clean <- weather_df %>%
  select(
    state,
    station,
    valid,
    date,
    lon,
    lat,
    tmpf,
    dwpf,
    relh,
    drct,
    sknt,
    gust,
    p01i,
    alti,
    mslp,
    vsby,
    feel,
    wxcodes
  ) %>%
  rename(
    longitude = lon,
    latitude = lat,
    temperature_f = tmpf,
    dewpoint_f = dwpf,
    humidity_pct = relh,
    wind_direction_deg = drct,
    wind_speed_kt = sknt,
    wind_gust_kt = gust,
    precipitation_in = p01i,
    altimeter_in = alti,
    sea_level_pressure_mb = mslp,
    visibility_mi = vsby,
    apparent_temperature_f = feel,
    weather_codes = wxcodes,
    observation_time = valid
  ) %>%
  filter(state %in% state.abb, !is.na(date))

#### monthly weather dataset
weather_state_monthly <- weather_clean %>%
  mutate(month = as.Date(format(date, "%Y-%m-01"))) %>%
  group_by(state, month) %>%
  summarise(
    avg_temperature_f = mean(temperature_f, na.rm = TRUE),
    avg_dewpoint_f = mean(dewpoint_f, na.rm = TRUE),
    avg_humidity_pct = mean(humidity_pct, na.rm = TRUE),
    avg_wind_speed_kt = mean(wind_speed_kt, na.rm = TRUE),
    max_wind_gust_kt = if_else(all(is.na(wind_gust_kt)), NA_real_, max(wind_gust_kt, na.rm = TRUE)),
    total_precipitation_in = sum(precipitation_in, na.rm = TRUE),
    avg_visibility_mi = mean(visibility_mi, na.rm = TRUE),
    avg_pressure_mb = mean(sea_level_pressure_mb, na.rm = TRUE),
    avg_apparent_temperature_f = mean(apparent_temperature_f, na.rm = TRUE),
    .groups = "drop"
  )

weather_monthly_clean_app <- weather_state_monthly %>%
  mutate(
    state = standardize_weather_state(state),
    month = as.Date(month),
    year = lubridate::year(month),
    month_num = lubridate::month(month)
  ) %>%
  left_join(state_lookup, by = "state") %>%
  filter(!is.na(state_name))

#### daily weather type dataset
weather_daily_type <- weather_clean %>%
  mutate(
    weather_type = case_when(
      str_detect(weather_codes, "TS") ~ "Thunderstorm",
      str_detect(weather_codes, "SQ") ~ "Squall",
      str_detect(weather_codes, "FC") ~ "Funnel Cloud",
      str_detect(weather_codes, "GR|GS") ~ "Hail",
      str_detect(weather_codes, "FZRA") ~ "Freezing Rain",
      str_detect(weather_codes, "RA") ~ "Rain",
      str_detect(weather_codes, "SN") ~ "Snow",
      str_detect(weather_codes, "FG|FZFG") ~ "Fog",
      str_detect(weather_codes, "BR") ~ "Mist",
      str_detect(weather_codes, "HZ") ~ "Haze",
      TRUE ~ "None"
    )
  ) %>%
  filter(!is.na(date), !is.na(state)) %>%
  group_by(state, date, weather_type) %>%
  summarise(obs = n(), .groups = "drop") %>%
  group_by(state, date) %>%
  slice_max(order_by = obs, n = 1, with_ties = FALSE) %>%
  ungroup()

#### merged daily accident and weather data
accident_weather_daily_app <- accident_daily %>%
  left_join(
    weather_daily_type,
    by = c("state" = "state", "event_day" = "date")
  ) %>%
  mutate(
    weather_type = coalesce(weather_type, "None"),
    accidents = as.numeric(accidents),
    fatal = as.numeric(fatal)
  ) %>%
  select(state, event_day, accidents, fatal, weather_type)

#### saving cleaned datasets as .rds files for app functionality
saveRDS(weather_monthly_clean_app, file.path(app_dir, "weather_monthly_clean_app.rds"))
saveRDS(accident_weather_daily_app, file.path(app_dir, "accident_weather_daily_app.rds"))