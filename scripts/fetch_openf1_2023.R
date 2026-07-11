# Download 2023 race data from OpenF1 and save locally for the STAT 385 app.

suppressPackageStartupMessages({
  library(httr)
  library(jsonlite)
  library(dplyr)
  library(purrr)
  library(tibble)
  library(lubridate)
  library(readr)
  library(stringr)
  library(glue)
})

API_BASE <- "https://api.openf1.org/v1"
`%||%` <- function(x, y) if (is.null(x)) y else x
safe_min <- function(x) {
  values <- x[!is.na(x)]
  if (length(values) == 0) return(NA_real_)
  min(values)
}

fetch_openf1 <- function(endpoint, query = list()) {
  endpoint <- sub("^v1", "", endpoint)
  url <- paste0(API_BASE, endpoint)
  resp <- httr::RETRY(
    "GET",
    url,
    query = query,
    httr::user_agent("stat385-driver-tracker/1.0"),
    httr::accept("application/json"),
    httr::timeout(20)
  )
  httr::stop_for_status(resp)
  raw_text <- httr::content(resp, as = "text", encoding = "UTF-8")
  parsed <- jsonlite::fromJSON(raw_text, flatten = TRUE)
  if (is.null(parsed) || length(parsed) == 0) return(tibble())
  if (is.data.frame(parsed)) return(as_tibble(parsed))
  if (is.list(parsed)) {
    if (!is.null(parsed$error)) {
      detail <- parsed$detail %||% ""
      stop(glue("OpenF1 API error: {parsed$error} {detail}"))
    }
    return(bind_rows(parsed))
  }
  tibble()
}

parse_gap <- function(gap_value) {
  if (is.null(gap_value) || identical(gap_value, list()) || is.na(gap_value)) return(NA_real_)
  if (is.numeric(gap_value)) return(gap_value)
  string_gap <- as.character(gap_value)
  if (string_gap == "0") return(0)
  if (stringr::str_detect(string_gap, "\\+\\d+ LAP")) return(NA_real_)
  cleaned <- stringr::str_remove(string_gap, "^\\+")
  as.numeric(cleaned)
}

build_session_result <- function(session_row) {
  session_info <- as.list(session_row)
  laps_tbl <- fetch_openf1("/laps", list(session_key = session_info$session_key))
  fastest_lap_tbl <- laps_tbl %>%
    select(driver_number, lap_duration) %>%
    filter(!is.na(lap_duration)) %>%
    group_by(driver_number) %>%
    summarise(fastest_lap = min(lap_duration, na.rm = TRUE), .groups = "drop")

  driver_meta <- fetch_openf1(
    "/drivers",
    list(session_key = session_info$session_key, meeting_key = session_info$meeting_key)
  ) %>%
    distinct(driver_number, .keep_all = TRUE) %>%
    select(driver_number, broadcast_name, full_name, team_name, team_colour, country_code)

  session_result <- fetch_openf1("/session_result", list(session_key = session_info$session_key))
  if (nrow(session_result) == 0) return(tibble())

  session_result <- as_tibble(session_result) %>%
    mutate(
      gap_to_leader = as.character(gap_to_leader),
      gap_to_leader_sec = purrr::map_dbl(gap_to_leader, parse_gap)
    )

  session_result %>%
    left_join(fastest_lap_tbl, by = "driver_number") %>%
    left_join(driver_meta, by = "driver_number") %>%
    mutate(
      season = session_info$year,
      race_date = session_info$race_date,
      race_label = session_info$race_label,
      session_name = session_info$session_name,
      country = session_info$country_name,
      circuit = session_info$circuit_short_name,
      total_time_sec = duration,
      total_time_min = duration / 60
    ) %>%
    select(
      season, race_label, session_name, race_date, country, circuit,
      driver_number, full_name, broadcast_name, team_name, team_colour,
      points, position, number_of_laps, dnf, dns, dsq,
      gap_to_leader, gap_to_leader_sec, fastest_lap, total_time_sec, total_time_min,
      everything()
    )
}

build_season_dataset <- function(session_tbl) {
  session_list <- split(session_tbl, session_tbl$session_key)
  purrr::map_dfr(session_list, build_session_result)
}

season <- 2023
sessions <- fetch_openf1("/sessions", list(year = season, session_type = "Race"))
meetings <- fetch_openf1("/meetings", list(year = season))

session_tbl <- sessions %>%
  as_tibble() %>%
  left_join(
    meetings %>% select(meeting_key, meeting_name, meeting_official_name),
    by = "meeting_key"
  ) %>%
  mutate(
    race_label = coalesce(meeting_official_name, meeting_name, location, circuit_short_name),
    race_date = ymd_hms(date_start, quiet = TRUE),
    session_name = coalesce(session_name, "Race")
  ) %>%
  arrange(race_date)

message("Fetching race data for season ", season, " (", nrow(session_tbl), " races)...")
season_data <- build_season_dataset(session_tbl)

out_dir <- "stat385-driver-tracker/data"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

saveRDS(season_data, file.path(out_dir, "openf1_season_2023.rds"))
readr::write_csv(season_data, file.path(out_dir, "openf1_season_2023.csv"))

message("Saved ", nrow(season_data), " rows to ", out_dir)
