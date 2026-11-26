# Fetches current conditions and the surrounding 48 hourly forecast values from Open-Meteo.
get_live_weather <- function(lat, lon) {
  tryCatch({
    response <- httr::GET(
      "https://api.open-meteo.com/v1/forecast",
      query = list(
        latitude = lat,
        longitude = lon,
        current = paste(c(
          "temperature_2m", "apparent_temperature", "relative_humidity_2m",
          "wind_speed_10m"
        ), collapse = ","),
        hourly = "temperature_2m",
        past_days = 1,
        forecast_days = 1,
        timezone = "auto"
      ),
      httr::timeout(20)
    )
    httr::stop_for_status(response)
    payload <- jsonlite::fromJSON(
      httr::content(response, as = "text", encoding = "UTF-8"),
      simplifyVector = TRUE
    )
    current <- payload$current
    hourly <- data.frame(
      time = as.POSIXct(payload$hourly$time, tz = payload$timezone),
      temperature = as.numeric(payload$hourly$temperature_2m)
    )
    list(
      current = data.frame(
        temperature = as.numeric(current$temperature_2m),
        apparent_temperature = as.numeric(current$apparent_temperature),
        humidity = as.numeric(current$relative_humidity_2m),
        wind = as.numeric(current$wind_speed_10m)
      ),
      hourly = hourly,
      request_url = response$url,
      error = NULL
    )
  # Converts forecast transport, status, and parsing errors into a friendly result.
  }, error = function(error) {
    list(current = NULL, hourly = NULL, request_url = NULL,
         error = paste("Live weather is unavailable:", conditionMessage(error)))
  })
}

# Fetches the last 30 complete daily means and available wind/humidity history from Open-Meteo.
get_history <- function(lat, lon) {
  tryCatch({
    end_date <- Sys.Date() - 1
    start_date <- end_date - 29
    response <- httr::GET(
      "https://archive-api.open-meteo.com/v1/archive",
      query = list(
        latitude = lat,
        longitude = lon,
        start_date = format(start_date, "%Y-%m-%d"),
        end_date = format(end_date, "%Y-%m-%d"),
        daily = "temperature_2m_mean",
        hourly = "relative_humidity_2m,wind_speed_10m",
        timezone = "auto"
      ),
      httr::timeout(30)
    )
    httr::stop_for_status(response)
    payload <- jsonlite::fromJSON(
      httr::content(response, as = "text", encoding = "UTF-8"),
      simplifyVector = TRUE
    )
    daily <- data.frame(
      date = as.Date(payload$daily$time),
      temperature = as.numeric(payload$daily$temperature_2m_mean)
    )
    if (NROW(daily) == 0 || all(is.na(daily$temperature))) {
      stop("The archive returned no daily temperature observations.")
    }

    hourly_wind <- as.numeric(payload$hourly$wind_speed_10m)
    hourly_humidity <- as.numeric(payload$hourly$relative_humidity_2m)
    elevation <- if (is.null(payload$elevation)) NA_real_ else as.numeric(payload$elevation)
    list(
      daily = daily,
      mean_temperature = mean(daily$temperature, na.rm = TRUE),
      mean_wind = if (all(is.na(hourly_wind))) NA_real_ else mean(hourly_wind, na.rm = TRUE),
      mean_humidity = if (all(is.na(hourly_humidity))) NA_real_ else mean(hourly_humidity, na.rm = TRUE),
      elevation = elevation,
      request_url = response$url,
      error = NULL
    )
  # Converts archive transport, status, and parsing errors into a friendly result.
  }, error = function(error) {
    list(daily = NULL, mean_temperature = NA_real_, mean_wind = NA_real_,
         mean_humidity = NA_real_, elevation = NA_real_, request_url = NULL,
         error = paste("Historical weather is unavailable:", conditionMessage(error)))
  })
}
