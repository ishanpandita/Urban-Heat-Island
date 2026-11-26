# Returns NULL as a clearly marked placeholder for a future, not-yet-implemented LLM integration.
call_llm <- function(stats) {
  NULL
}

# Builds a short rule-based heat explanation and practical mitigation actions.
generate_summary <- function(stats) {
  api_key <- Sys.getenv("LLM_API_KEY")
  llm_result <- NULL
  if (nzchar(api_key)) {
    llm_result <- call_llm(stats)
  }

  tier <- ifelse(is.null(stats$risk_tier), "unavailable", as.character(stats$risk_tier))
  temperature <- suppressWarnings(as.numeric(stats$temperature))
  feels_like <- suppressWarnings(as.numeric(stats$apparent_temperature))
  humidity <- suppressWarnings(as.numeric(stats$humidity))
  wind <- suppressWarnings(as.numeric(stats$wind))

  temperature_line <- if (is.finite(temperature) && is.finite(feels_like)) {
    paste0("Current air temperature is ", round(temperature, 1),
           " C, with a feels-like temperature of ", round(feels_like, 1), " C.")
  } else {
    "Current temperature readings are unavailable, so live heat load cannot be described."
  }
  humidity_line <- if (is.finite(humidity) && humidity >= 60) {
    paste0("Relative humidity is ", round(humidity),
           "%; moist air can make sweat evaporation less effective.")
  } else if (is.finite(humidity)) {
    paste0("Relative humidity is ", round(humidity),
           "%; humidity is lower, but sun-exposed hard surfaces can still store heat.")
  } else {
    "Humidity data are unavailable, limiting assessment of evaporative cooling."
  }
  wind_line <- if (is.finite(wind) && wind < 5) {
    paste0("Wind is ", round(wind, 1),
           " km/h, so limited air movement may slow local heat dispersion.")
  } else if (is.finite(wind)) {
    paste0("Wind is ", round(wind, 1),
           " km/h and may help disperse heat where streets remain permeable.")
  } else {
    "Wind data are unavailable, so local heat dispersion cannot be assessed."
  }

  lines <- c(
    paste0("Relative 30-day heat-risk tier: ", tolower(tier), "."),
    temperature_line,
    paste(humidity_line, wind_line),
    "Prioritize reflective cool roofs to reduce heat absorbed by buildings.",
    "Expand connected tree cover and shaded walking corridors, especially along exposed routes.",
    "Preserve open wind corridors so neighborhood air can circulate."
  )
  list(
    text = paste(lines, collapse = "\n"),
    ai_mode_badge = if (!nzchar(api_key)) "AI mode: future work" else NULL,
    used_llm = !is.null(llm_result)
  )
}
