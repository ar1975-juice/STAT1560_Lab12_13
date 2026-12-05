library(dplyr)
library(lubridate)
estimate_arrival_rates <- function(data, window_start, window_end) {
  required <- c("start_station", "end_station",
                "start_time", "end_time")
  if (!all(required %in% names(data))) {
    stop("Missing columns")
  }
  if (any(is.na(data[, required]))) {
    stop("Missing info")
  }
  window_start <- ymd_hms(paste0(window_start, " 00:00:00"),
                          tz = "America/New_York")
  window_end <- ymd_hms(paste0(window_end, " 00:00:00"),
                        tz = "America/New_York")
  if (is.na(window_start) || is.na(window_end) ||
      window_end <= window_start) {
    stop("Invalid window")
  }
  n_days <- as.numeric(difftime(window_end, window_start,
                                units = "days"))
  if (n_days %% 1 != 0) {
    stop("must contain complete days")
  }
  bike <- data %>%
    mutate(
      start_station = as.character(start_station),
      end_station = as.character(end_station),
      start_time = ymd_hms(start_time, tz = "America/New_York"),
      end_time = ymd_hms(end_time, tz = "America/New_York"),
      row_id = row_number()
    )
  if (any(is.na(bike$start_time)) ||
      any(is.na(bike$end_time)) ||
      any(bike$end_time < bike$start_time)) {
    stop("Invalid times")
  }
  if (any(bike$start_time < window_start &
          bike$end_time >= window_start &
          bike$start_station != "R" &
          bike$end_station != "R")) {
    stop("need initial inventory")
  }
  # Departures
  departures <- bike %>%
    filter(start_station != "R", end_station != "R") %>%
    transmute(
      station = start_station,
      time = start_time,
      inventory_change = -1,
      event_type = "C",
      priority = 2,
      row_id = row_id
    )
  # Arrivals
  arrivals <- bike %>%
    filter(start_station != "R", end_station != "R") %>%
    transmute(
      station = end_station,
      time = end_time,
      inventory_change = 1,
      event_type = "C",
      priority = 3,
      row_id = row_id
    )
  # Rebalancing additions
  rebalancing_add <- bike %>%
    filter(start_station == "R", end_station != "R") %>%
    transmute(
      station = end_station,
      time = end_time,
      inventory_change = 1,
      event_type = "R",
      priority = 1,
      row_id = row_id
    )
  # Rebalancing removals
  rebalancing_remove <- bike %>%
    filter(end_station == "R", start_station != "R") %>%
    transmute(
      station = start_station,
      time = start_time,
      inventory_change = -1,
      event_type = "R",
      priority = 4,
      row_id = row_id
    )
  # Sort events
  events <- bind_rows(
    rebalancing_add,
    departures,
    arrivals,
    rebalancing_remove
  ) %>%
    arrange(time, priority, row_id) %>%
    select(station, time, inventory_change, event_type)
  stations <- unique(events$station)
  inventory <- setNames(rep(0, length(stations)), stations)
  events$bike_count <- NA_integer_
  for (i in seq_len(nrow(events))) {
    station <- events$station[i]
    change <- events$inventory_change[i]
    inventory[station] <- inventory[station] + change
    events$bike_count[i] <- inventory[station]
  }
  if (any(events$bike_count < 0)) {
    stop("Negative station inventory")
  }
  # Availability
  hours <- seq(window_start, window_end, by = "hour")
  availability_results <- data.frame()
  for (s in stations) {
    station_events <- events %>%
      filter(station == s) %>%
      arrange(time)
    for (j in seq_len(length(hours) - 1)) {
      hour_start <- hours[j]
      hour_end <- hours[j + 1]
      # Inventory at beginning of hour
      previous <- station_events %>%
        filter(time < hour_start)
      if (nrow(previous) == 0) {
        current_inventory <- 0
      } else {
        current_inventory <- tail(previous$bike_count, 1)
      }
      hour_events <- station_events %>%
        filter(time >= hour_start, time < hour_end)
      last_time <- hour_start
      available_seconds <- 0
      for (k in seq_len(nrow(hour_events))) {
        event_time <- hour_events$time[k]
        if (current_inventory > 0) {
          available_seconds <- available_seconds +
            as.numeric(difftime(event_time, last_time,
                                units = "secs"))
        }
        current_inventory <- hour_events$bike_count[k]
        last_time <- event_time
      }
      if (current_inventory > 0) {
        available_seconds <- available_seconds +
          as.numeric(difftime(hour_end, last_time,
                              units = "secs"))
      }
      availability_results <- bind_rows(
        availability_results,
        data.frame(
          origin = s,
          hour = hour(hour_start),
          available_seconds = available_seconds
        )
      )
    }
  }
  # Average availability
  availability_table <- availability_results %>%
    group_by(origin, hour) %>%
    summarise(
      availability = sum(available_seconds) / (n_days * 3600),
      .groups = "drop"
    )
  # Departures during window
  trips <- bike %>%
    filter(start_station != "R",
           end_station != "R",
           start_time >= window_start,
           start_time < window_end) %>%
    mutate(hour = hour(start_time))
  counts <- trips %>%
    group_by(start_station, end_station, hour) %>%
    summarise(departures = n(), .groups = "drop") %>%
    rename(origin = start_station,
           destination = end_station)
  # 24 hours for observed station pairs
  pairs <- trips %>%
    distinct(start_station, end_station) %>%
    rename(origin = start_station,
           destination = end_station)
  results <- merge(pairs, data.frame(hour = 0:23),
                   by = NULL)
  results <- results %>%
    left_join(counts, by = c("origin", "destination", "hour")) %>%
    mutate(
      departures = ifelse(is.na(departures), 0, departures),
      observed_rate = departures / n_days
    ) %>%
    left_join(availability_table, by = c("origin", "hour")) %>%
    mutate(
      rate = ifelse(availability == 0,
                    NA_real_,
                    observed_rate / availability)
    ) %>%
    select(origin, destination, hour,
           observed_rate, availability, rate) %>%
    arrange(origin, destination, hour)
  return(results)
}
simulate_arrivals <- function(rates, start_time, end_time) {
  required <- c("origin", "destination", "hour", "rate")
  if (!all(required %in% names(rates))) {
    stop("missing columns")
  }
  start_time <- ymd_hms(start_time, tz = "America/New_York")
  end_time <- ymd_hms(end_time, tz = "America/New_York")
  if (length(start_time) != 1 || length(end_time) != 1 ||
      is.na(start_time) || is.na(end_time) ||
      end_time <= start_time) {
    stop("Invalid window")
  }
  if (any(is.na(rates$origin)) ||
      any(is.na(rates$destination)) ||
      any(is.na(rates$hour)) ||
      any(!is.finite(rates$hour)) ||
      any(rates$hour < 0) || any(rates$hour > 23) ||
      any(rates$hour %% 1 != 0)) {
    stop("invalid station/hour")
  }
  if (!is.numeric(rates$rate) ||
      any(!is.finite(rates$rate[!is.na(rates$rate)])) ||
      any(rates$rate < 0, na.rm = TRUE)) {
    stop("invalid arrival rates")
  }
  if (any(duplicated(rates[, c("origin", "destination", "hour")]))) {
    stop("duplicate combinations")
  }
  # Create empty arrival table
  arrivals <- data.frame(
    origin = character(),
    destination = character(),
    arrival_time = as.POSIXct(character(),
                              tz = "America/New_York")
  )
  # Identify pairs
  pairs <- rates %>%
    distinct(origin, destination)
  for (i in seq_len(nrow(pairs))) {
    s <- pairs$origin[i]
    t <- pairs$destination[i]
    pair_rates <- rates %>%
      filter(origin == s, destination == t)
    # NA rates represent unidentified demand, not measured zero
    # For this simulation, treat those hours as zero
    hourly_rates <- rep(0, 24)
    hourly_rates[pair_rates$hour + 1] <-
      ifelse(is.na(pair_rates$rate), 0, pair_rates$rate)
    # Find maximum hourly rate
    M <- max(hourly_rates)
    if (M == 0) {
      next
    }
    # Generate candidate arrivals
    candidate_time <- start_time
    candidates <- as.POSIXct(character(),
                             tz = "America/New_York")
    repeat {
      # Waiting time converted to seconds
      waiting_time <- rexp(1, rate = M) * 3600
      candidate_time <- candidate_time + waiting_time
      if (candidate_time >= end_time) {
        break
      }
      candidates <- c(candidates, candidate_time)
    }
    # Apply thinning
    for (j in seq_along(candidates)) {
      u <- candidates[j]
      h <- hour(u)
      hourly_rate <- hourly_rates[h + 1]
      acceptance_probability <- hourly_rate / M
      if (runif(1) < acceptance_probability) {
        arrivals <- bind_rows(
          arrivals,
          data.frame(
            origin = s,
            destination = t,
            arrival_time = u
          )
        )
      }
    }
  }
  # Sort by arrival time
  arrivals <- arrivals %>%
    arrange(arrival_time)
  return(arrivals)
}

#' Create an even bike placement
#' @param stations Vector of station labels.
#' @param fleet_size Total number of bikes.
#' @return Named vector of initial bike counts.
even_placement <- function(stations, fleet_size) {
  n_stations <- length(stations)
  
  if (n_stations == 0 || fleet_size < 0 ||
      fleet_size %% 1 != 0) {
    stop("Invalid stations or fleet size")
  }
  
  base <- floor(fleet_size / n_stations)
  remainder <- fleet_size %% n_stations
  
  placement <- setNames(
    rep(base, n_stations), stations
  )
  
  if (remainder > 0) {
    for (i in seq_len(remainder)) {
      placement[i] <- placement[i] + 1
    }
  }
  
  return(placement)
}
#' Create a demand-based bike placement
#' @param rates Data frame of estimated hourly arrival rates.
#' @param stations Vector of station labels.
#' @param fleet_size Total number of bikes.
#' @return Named vector of initial bike counts.
demand_placement <- function(rates, stations, fleet_size) {
  demand <- setNames(
    rep(0, length(stations)), stations
  )

  for (s in stations) {
    demand[s] <- sum(rates$rate[rates$origin == s])
  }

  if (sum(demand) == 0) {
    return(even_placement(stations, fleet_size))
  }

  proportions <- demand / sum(demand)
  allocation <- proportions * fleet_size
  placement <- floor(allocation)
  remaining <- fleet_size - sum(placement)
  fractions <- allocation - placement
  ranking <- order(fractions, decreasing = TRUE)
  if (remaining > 0) {
    for (i in seq_len(remaining)) {
      placement[ranking[i]] <- placement[ranking[i]] + 1
    }
  }

  return(placement)
}
#' Evaluate a bike placement
#' @param requests Data frame of simulated customer requests.
#' @param placement Named vector of initial bike counts.
#' @return List containing served requests, unserved requests,
#' and final station inventories.
evaluate_placement <- function(requests, placement) {
  
  inventory <- placement
  served <- 0
  unserved <- 0
  
  requests <- requests %>%
    arrange(arrival_time)
  
  for (i in seq_len(nrow(requests))) {
    
    origin <- requests$origin[i]
    destination <- requests$destination[i]
    if (inventory[origin] > 0) {
      inventory[origin] <- inventory[origin] - 1
      inventory[destination] <- inventory[destination] + 1
      served <- served + 1
    } else {
      unserved <- unserved + 1
    }
    stopifnot(
      all(inventory >= 0),
      sum(inventory) == sum(placement)
    )
  }
  return(list(
    served = served,
    unserved = unserved,
    final_inventory = inventory
  ))
}