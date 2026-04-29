# accident data wrangling script
# expected folders (up to 2025):
# - 2015data/
# - 2016data/

### loading libraries
pacman::p_load(
  tidyverse,
  lubridate,
  janitor,
  readr,
  stringr,
  purrr
)

#### setting folders
year_folders <- paste0(2015:2025, "data")

# saving app ready files here
app_dir <- getwd()

### state lookup
state_lookup <- tibble(
  state_name = toupper(state.name),
  state = state.abb
) %>%
  bind_rows(
    tibble(state_name = "DISTRICT OF COLUMBIA", state = "DC")
  )

### reading raw accident files pulled from NSTB
read_one_accident_file <- function(file_path) {
  read_csv(
    file_path,
    show_col_types = FALSE,
    na = c("", "NA", "N/A"),
    col_types = readr::cols(.default = readr::col_character())
  ) %>%
    clean_names() %>%
    mutate(
      event_date = coalesce(
        ymd_hms(event_date, tz = "UTC", quiet = TRUE),
        ymd(event_date, quiet = TRUE)
      ),
      event_day = as.Date(event_date),
      year = lubridate::year(event_day),
      month = lubridate::month(event_day),
      country = str_to_upper(str_trim(country)),
      state = str_to_upper(str_trim(state)),
      fatal_injury_count = as.integer(fatal_injury_count),
      serious_injury_count = as.integer(serious_injury_count),
      minor_injury_count = as.integer(minor_injury_count),
      fatal_flag = if_else(
        str_to_upper(highest_injury_level) == "FATAL" |
          coalesce(fatal_injury_count, 0L) > 0L,
        1L,
        0L
      )
    ) %>%
    filter(!is.na(event_day))
}

load_year_folder <- function(folder) {
  files <- list.files(
    folder,
    pattern = "\\.csv$",
    full.names = TRUE,
    recursive = TRUE
  )

  if (length(files) == 0) {
    warning(paste("No CSV files found in", folder))
    return(tibble())
  }

  map_dfr(files, read_one_accident_file)
}

accident_raw <- map_dfr(year_folders, load_year_folder)

df_all <- accident_raw

#### renaming observation values for dashboard readability
purpose_lookup <- c(
  "AAPL" = "Aerial Application",
  "ADRP" = "Air Drop",
  "AOBV" = "Aerial Observation",
  "ASHO" = "Air Race/Show",
  "BANT" = "Banner Tow",
  "BUS" = "Business",
  "EXEC" = "Executive/Corporate",
  "FERY" = "Ferry",
  "FLTS" = "Flight Test",
  "EXLD" = "External Load",
  "FIRF" = "Firefighting",
  "GLDT" = "Glider Tow",
  "INST" = "Instructional",
  "OTH" = "Other",
  "OWRK" = "Other Work Use",
  "PERS" = "Personal",
  "POSI" = "Positioning",
  "PUBL" = "Public",
  "PUBU" = "Public Use",
  "SKYD" = "Skydiving",
  "UNK" = "Unknown"
)

purpose_duplicate_lookup <- c(
  "AAPL, AAPL" = "Aerial Application",
  "AAPL, FIRF" = "Aerial Application / Firefighting",
  "AAPL, PERS" = "Aerial Application / Personal",
  "AOBV, AOBV" = "Aerial Observation",
  "AOBV, PERS" = "Aerial Observation / Personal",
  "ASHO, ASHO" = "Air Race/Show",
  "BUS, BUS" = "Business",
  "BUS, INST" = "Business / Instructional",
  "FIRF, FIRF" = "Firefighting",
  "FIRF, UNK" = "Firefighting / Unknown",
  "FLTS, FLTS" = "Flight Test",
  "INST, EXEC" = "Instructional / Executive/Corporate",
  "INST, INST" = "Instructional",
  "INST, OWRK" = "Instructional / Other Work Use",
  "INST, PERS" = "Instructional / Personal",
  "INST, PUBF" = "Instructional / Public Use",
  "OWRK, BUS" = "Other Work Use / Business",
  "OWRK, OWRK" = "Other Work Use",
  "PERS, AOBV" = "Personal / Aerial Observation",
  "PERS, BUS" = "Personal / Business",
  "PERS, EXEC" = "Personal / Executive/Corporate",
  "PERS, INST" = "Personal / Instructional",
  "PERS, OWRK" = "Personal / Other Work Use",
  "PERS, PERS" = "Personal",
  "PERS, SKYD" = "Personal / Skydiving",
  "PERS, UNK" = "Personal / Unknown",
  "POSI, BUS" = "Positioning / Business",
  "POSI, PERS" = "Positioning / Personal",
  "POSI, POSI" = "Positioning",
  "PUBS, PERS" = "Public Use / Personal",
  "PUBS, PUBS" = "Public Use",
  "UNK, PERS" = "Unknown / Personal",
  "UNK, UNK" = "Unknown"
)

weather_condition_lookup <- c(
  "VMC" = "Visual",
  "IMC" = "Instrument",
  "VISUAL METEOROLOGICAL CONDITIONS" = "Visual",
  "INSTRUMENT METEOROLOGICAL CONDITIONS" = "Instrument",
  "UNK" = "Unknown",
  "UNKNOWN" = "Unknown"
)

acft_category_lookup <- c(
  "AIR" = "Airplane",
  "AIRPLANE" = "Airplane",
  "BALL" = "Balloon",
  "BALLOON" = "Balloon",
  "BLIM" = "Blimp",
  "BLIMP" = "Blimp",
  "GLI" = "Glider",
  "GLIDER" = "Glider",
  "GYRO" = "Gyrocraft",
  "GYROCRAFT" = "Gyrocraft",
  "HELI" = "Helicopter",
  "HELICOPTER" = "Helicopter",
  "PLFT" = "Powered-Lift",
  "POWERED-LIFT" = "Powered-Lift",
  "PPAR" = "Powered Parachute",
  "POWERED PARACHUTE" = "Powered Parachute",
  "WSFT" = "Weight-Shift",
  "WEIGHT-SHIFT" = "Weight-Shift",
  "ULTR" = "Ultralight",
  "ULTRALIGHT" = "Ultralight",
  "UNMANNED" = "Unmanned",
  "MULTI" = "Multiple",
  "MULTIPLE" = "Multiple",
  "UNK" = "Unknown",
  "UNKNOWN" = "Unknown"
)

acft_category_duplicate_lookup <- c(
  "AIR, AIR" = "Airplane",
  "AIR, AIR, AIR" = "Airplane",
  "AIR, HELI" = "Multiple",
  "AIR, ULTR" = "Multiple",
  "AIR, UNK" = "Multiple",
  "AIR, UNK, AIR" = "Multiple",
  "AIR, UNMANNED" = "Multiple",
  "BALL, BALL" = "Balloon",
  "BALL, UNMANNED" = "Multiple",
  "GLI, AIR" = "Multiple",
  "GLI, GLI" = "Glider",
  "HELI, AIR" = "Multiple",
  "HELI, HELI" = "Helicopter",
  "HELI, ULTR" = "Multiple",
  "HELI, UNMANNED" = "Multiple",
  "PPAR, PPAR" = "Powered Parachute",
  "ULTR, AIR" = "Multiple",
  "UNMANNED, HELI" = "Multiple",
  "UNMANNED, UNMANNED" = "Unmanned"
)

#### standardizing labels 
df_all <- df_all %>%
  mutate(
    purpose_of_flight = str_to_upper(str_trim(purpose_of_flight)),
    event_type = str_to_upper(str_trim(event_type)),
    weather_condition = str_to_upper(str_trim(weather_condition)),
    air_craft_category = str_to_upper(str_trim(air_craft_category)),
    purpose_of_flight = recode(purpose_of_flight, !!!purpose_lookup, .default = purpose_of_flight),
    purpose_of_flight = recode(purpose_of_flight, !!!purpose_duplicate_lookup, .default = purpose_of_flight),
    weather_condition = recode(weather_condition, !!!weather_condition_lookup, .default = weather_condition),
    air_craft_category = recode(air_craft_category, !!!acft_category_lookup, .default = air_craft_category),
    air_craft_category = recode(air_craft_category, !!!acft_category_duplicate_lookup, .default = air_craft_category),
    purpose_of_flight = str_to_title(purpose_of_flight),
    weather_condition = str_to_title(weather_condition),
    weather_condition = recode(
      weather_condition,
      "Visual" = "Visual (VMC)",
      "Instrument" = "Instrument (IMC)",
      "Visual (Vmc)" = "Visual (VMC)",
      "Instrument (Imc)" = "Instrument (IMC)",
      .default = weather_condition
    )
  )

#### dataset for the app
df_clean_app <- df_all %>%
  mutate(
    country = str_to_upper(str_trim(country)),
    state_raw = str_to_upper(str_trim(state)),
    event_type = str_to_upper(str_trim(event_type)),
    accident_flag = if_else(event_type == "ACC", 1L, 0L),
    incident_flag = if_else(event_type == "INC", 1L, 0L),
    latitude = as.numeric(latitude),
    longitude = as.numeric(longitude),
    fatal_flag = as.numeric(coalesce(fatal_flag, 0)),
    fatal_injury_count = as.numeric(coalesce(fatal_injury_count, 0)),
    event_day = as.Date(event_day),
    year = lubridate::year(event_day),
    month_num = lubridate::month(event_day),
    state_raw = na_if(state_raw, "")
  ) %>%
  filter(country == "UNITED STATES", !is.na(state_raw)) %>%
  mutate(
    state_abbr = case_when(
      state_raw %in% state.abb ~ state_raw,
      state_raw %in% toupper(state.name) ~ state.abb[match(state_raw, toupper(state.name))],
      TRUE ~ NA_character_
    ),
    state_name = case_when(
      state_raw %in% state.abb ~ state.name[match(state_raw, state.abb)],
      state_raw %in% toupper(state.name) ~ str_to_title(state_raw),
      TRUE ~ NA_character_
    ),
    purpose_of_flight = coalesce(purpose_of_flight, "Unknown"),
    air_craft_category = coalesce(air_craft_category, "Unknown"),
    weather_condition = coalesce(weather_condition, "Unknown"),
    make = coalesce(make, ""),
    model = coalesce(model, ""),
    airport_name = coalesce(airport_name, "Unknown"),
    report_url = na_if(report_url, "")
  ) %>%
  filter(!is.na(state_abbr), !is.na(state_name), state_name %in% state.name) %>%
  select(
    event_day,
    year,
    month_num,
    state,
    state_abbr,
    state_name,
    event_type,
    accident_flag,
    incident_flag,
    latitude,
    longitude,
    fatal_flag,
    fatal_injury_count,
    purpose_of_flight,
    air_craft_category,
    weather_condition,
    make,
    model,
    airport_name,
    report_url
  )

### daily and monthly accident summary datasets
accident_state_monthly <- df_clean_app %>%
  mutate(month = as.Date(format(event_day, "%Y-%m-01"))) %>%
  group_by(state = state_abbr, month) %>%
  summarise(
    accident_count = sum(accident_flag, na.rm = TRUE),
    fatal_accidents = sum(fatal_flag, na.rm = TRUE),
    total_fatal_injuries = sum(fatal_injury_count, na.rm = TRUE),
    .groups = "drop"
  )

accident_daily <- df_clean_app %>%
  filter(event_type == "ACC") %>%
  group_by(state = state_abbr, event_day) %>%
  summarise(
    accidents = n(),
    fatal = sum(fatal_flag, na.rm = TRUE),
    .groups = "drop"
  )

### saving app ready
saveRDS(df_clean_app, file.path(app_dir, "df_clean_app.rds"))
saveRDS(accident_state_monthly, file.path(app_dir, "accident_state_monthly.rds"))
saveRDS(accident_daily, file.path(app_dir, "accident_daily.rds"))
