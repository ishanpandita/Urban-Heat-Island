geocode_cache <- new.env(parent = emptyenv())
geocode_rate <- new.env(parent = emptyenv())
geocode_rate$last_request <- as.POSIXct(NA)

# Geocodes an Indian place name with Nominatim, caching results and pacing requests.
geocode_area <- function(name) {
  clean_name <- trimws(as.character(name))
  if (!nzchar(clean_name)) {
    return(list(lat = NULL, lon = NULL, display_name = NULL,
                error = "Enter an area to search."))
  }

  cache_key <- tolower(clean_name)
  if (exists(cache_key, envir = geocode_cache, inherits = FALSE)) {
    return(get(cache_key, envir = geocode_cache, inherits = FALSE))
  }

  result <- tryCatch({
    now <- Sys.time()
    if (!is.na(geocode_rate$last_request)) {
      elapsed <- as.numeric(difftime(now, geocode_rate$last_request, units = "secs"))
      if (elapsed < 1) {
        Sys.sleep(1 - elapsed)
      }
    }

    geocode_rate$last_request <- Sys.time()
    response <- httr::GET(
      "https://nominatim.openstreetmap.org/search",
      query = list(q = clean_name, format = "json", limit = 1, countrycodes = "in"),
      httr::user_agent("urban-heat-dashboard/1.0 (MBA class project)"),
      httr::timeout(15)
    )
    httr::stop_for_status(response)
    records <- jsonlite::fromJSON(httr::content(response, as = "text", encoding = "UTF-8"))
    if (NROW(records) == 0) {
      stop("No matching Indian location was found.")
    }
    list(
      lat = as.numeric(records$lat[[1]]),
      lon = as.numeric(records$lon[[1]]),
      display_name = as.character(records$display_name[[1]]),
      request_url = response$url,
      error = NULL
    )
  # Converts transport, status, and parsing errors into a displayable search result.
  }, error = function(error) {
    list(lat = NULL, lon = NULL, display_name = NULL, request_url = NULL,
         error = paste("Location search failed:", conditionMessage(error)))
  })

  if (is.null(result$error)) {
    assign(cache_key, result, envir = geocode_cache)
  }
  result
}
