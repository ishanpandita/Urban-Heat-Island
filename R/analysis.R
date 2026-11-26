# Loads cached NCR history and fetches missing 30-day records for each reference location.
load_ncr_history <- function(points_path = "data/ncr_points.csv",
                             cache_path = "data/ncr_history.csv") {
  points <- read.csv(points_path, stringsAsFactors = FALSE)
  cached <- if (file.exists(cache_path)) {
    read.csv(cache_path, stringsAsFactors = FALSE)
  } else {
    data.frame()
  }
  if (NROW(cached) > 0) {
    cached <- dplyr::distinct(cached, name, .keep_all = TRUE)
  }

  errors <- character()
  for (i in seq_len(NROW(points))) {
    point <- points[i, ]
    cached_row <- if (NROW(cached) > 0) cached[cached$name == point$name, , drop = FALSE] else data.frame()
    cached_ok <- NROW(cached_row) == 1 &&
      all(c("mean_temperature", "wind", "humidity", "elevation", "fetched_on") %in% names(cached_row)) &&
      !is.na(as.Date(cached_row$fetched_on[[1]])) &&
      as.Date(cached_row$fetched_on[[1]]) >= Sys.Date() - 1 &&
      is.finite(cached_row$mean_temperature[[1]])

    if (!cached_ok) {
      history <- get_history(point$lat, point$lon)
      if (is.null(history$error)) {
        new_row <- data.frame(
          name = point$name,
          lat = point$lat,
          lon = point$lon,
          type = point$type,
          mean_temperature = history$mean_temperature,
          wind = history$mean_wind,
          humidity = history$mean_humidity,
          elevation = history$elevation,
          fetched_on = Sys.Date(),
          stringsAsFactors = FALSE
        )
        cached <- cached[cached$name != point$name, , drop = FALSE]
        cached <- dplyr::bind_rows(cached, new_row)
      } else {
        errors <- c(errors, paste(point$name, history$error))
      }
      if (i < NROW(points)) {
        Sys.sleep(0.25)
      }
    }
  }

  if (NROW(cached) > 0) {
    cached <- dplyr::semi_join(cached, points, by = c("name", "lat", "lon", "type"))
    write.csv(cached, cache_path, row.names = FALSE)
  }
  list(data = cached, errors = errors)
}

# Assigns a relative heat-risk tier from the searched value's percentile in the reference distribution.
risk_tier <- function(value, reference_values) {
  reference_values <- reference_values[is.finite(reference_values)]
  if (length(reference_values) == 0 || !is.finite(value)) {
    return(list(
      data = data.frame(percentile = NA_real_, tier = "Unavailable"),
      interpretation = "A relative tier cannot be calculated without comparable temperature data."
    ))
  }

  percentile <- mean(reference_values <= value) * 100
  tier <- if (percentile >= 75) {
    "Very high"
  } else if (percentile >= 50) {
    "High"
  } else if (percentile >= 25) {
    "Moderate"
  } else {
    "Low"
  }
  list(
    data = data.frame(percentile = percentile, tier = tier),
    interpretation = paste0(
      "The 30-day mean is warmer than or equal to ",
      round(percentile), "% of NCR reference locations (", tolower(tier), " tier)."
    )
  )
}

# Ranks a searched location alongside the NCR reference locations by 30-day mean temperature.
rank_locations <- function(name, mean_temperature, reference_data) {
  searched <- data.frame(
    name = paste("Searched area:", name),
    type = "Searched area",
    mean_temperature = mean_temperature,
    stringsAsFactors = FALSE
  )
  reference <- reference_data[, c("name", "type", "mean_temperature"), drop = FALSE]
  ranking <- dplyr::bind_rows(searched, reference)
  ranking <- ranking[is.finite(ranking$mean_temperature), , drop = FALSE]
  ranking$rank <- rank(-ranking$mean_temperature, ties.method = "min")
  ranking$percentile <- rank(ranking$mean_temperature, ties.method = "average") /
    NROW(ranking) * 100
  ranking <- ranking[order(ranking$rank), , drop = FALSE]
  searched_rank <- ranking[ranking$type == "Searched area", , drop = FALSE]
  interpretation <- if (NROW(searched_rank) == 0) {
    "The searched area could not be ranked because its 30-day mean is unavailable."
  } else {
    paste0(
      name, " ranks ", searched_rank$rank[[1]], " of ", NROW(ranking),
      " entries by 30-day mean temperature."
    )
  }
  list(data = ranking, interpretation = interpretation)
}

# Runs a one-way ANOVA comparing 30-day mean temperatures across area types.
run_area_anova <- function(data) {
  model_data <- data[stats::complete.cases(data[, c("mean_temperature", "type")]), , drop = FALSE]
  if (length(unique(model_data$type)) < 2 || NROW(model_data) < 3) {
    return(list(
      data = data.frame(result = "Insufficient complete observations across area types."),
      interpretation = "ANOVA was not estimable because fewer than two area types had usable data."
    ))
  }

  fit <- stats::aov(mean_temperature ~ type, data = model_data)
  result <- as.data.frame(stats::anova(fit))
  result$term <- rownames(result)
  rownames(result) <- NULL
  result <- result[, c("term", setdiff(names(result), "term")), drop = FALSE]
  p_value <- result$`Pr(>F)`[result$term == "type"][[1]]
  interpretation <- if (is.finite(p_value) && p_value < 0.05) {
    paste0("Mean temperatures differ across area types in this sample (ANOVA p = ",
           signif(p_value, 3), ").")
  } else {
    paste0("This sample does not show a statistically significant difference across area types (ANOVA p = ",
           ifelse(is.finite(p_value), signif(p_value, 3), "unavailable"), ").")
  }
  list(data = result, interpretation = interpretation)
}

# Fits the requested linear model and returns coefficient estimates plus an honest model summary.
run_temperature_lm <- function(data) {
  variables <- c("mean_temperature", "wind", "humidity", "elevation")
  model_data <- data[stats::complete.cases(data[, variables]), variables, drop = FALSE]
  if (NROW(model_data) <= 4) {
    return(list(
      data = data.frame(result = "Insufficient complete observations to estimate four model parameters."),
      interpretation = "The linear model was not estimable because too few complete observations were available."
    ))
  }

  fit <- stats::lm(mean_temperature ~ wind + humidity + elevation, data = model_data)
  coefficients <- as.data.frame(summary(fit)$coefficients)
  coefficients$term <- rownames(coefficients)
  rownames(coefficients) <- NULL
  names(coefficients) <- sub("^Pr\\(>\\|t\\|\\)$", "p_value", names(coefficients))
  names(coefficients) <- sub("^Estimate$", "estimate", names(coefficients))
  names(coefficients) <- sub("^Std\\. Error$", "std_error", names(coefficients))
  names(coefficients) <- sub("^t value$", "t_value", names(coefficients))
  coefficients <- coefficients[, c("term", "estimate", "std_error", "t_value", "p_value")]

  model_summary <- summary(fit)
  overall_p <- if (is.finite(model_summary$fstatistic[[1]])) {
    stats::pf(
      model_summary$fstatistic[[1]],
      model_summary$fstatistic[[2]],
      model_summary$fstatistic[[3]],
      lower.tail = FALSE
    )
  } else {
    NA_real_
  }
  interpretation <- paste0(
    "The model explains ", round(model_summary$r.squared * 100, 1),
    "% of observed variation (overall p = ",
    ifelse(is.finite(overall_p), signif(overall_p, 3), "unavailable"),
    "); associations do not establish causation."
  )
  list(data = coefficients, interpretation = interpretation)
}

# Returns pairwise correlations among temperature, wind, humidity, and elevation.
run_correlation <- function(data) {
  variables <- c("mean_temperature", "wind", "humidity", "elevation")
  complete <- data[, variables, drop = FALSE]
  correlations <- stats::cor(complete, use = "pairwise.complete.obs")
  pairs <- data.frame()
  for (i in seq_len(NROW(correlations))) {
    for (j in seq_len(NCOL(correlations))) {
      if (i < j) {
        pairs <- rbind(pairs, data.frame(
          variable_1 = rownames(correlations)[[i]],
          variable_2 = colnames(correlations)[[j]],
          correlation = correlations[i, j]
        ))
      }
    }
  }

  available <- pairs[is.finite(pairs$correlation), , drop = FALSE]
  interpretation <- if (NROW(available) == 0) {
    "Pairwise correlations were unavailable because there were too few complete observations."
  } else {
    strongest <- available[which.max(abs(available$correlation)), , drop = FALSE]
    paste0(
      "The strongest available pairwise association is between ",
      strongest$variable_1, " and ", strongest$variable_2,
      " (r = ", round(strongest$correlation, 2), ")."
    )
  }
  list(data = pairs, interpretation = interpretation)
}
