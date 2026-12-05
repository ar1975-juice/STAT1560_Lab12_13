source("bike_functions.R")

# Test even placement
test_stations <- c("A", "B", "C")

test_even <- even_placement(test_stations, 10)

stopifnot(
  test_even["A"] == 4,
  test_even["B"] == 3,
  test_even["C"] == 3,
  sum(test_even) == 10,
  all(test_even >= 0)
)

print("Even placement test passed")

# Test demand-based placement

test_rates <- data.frame(
  origin = c("A", "B", "C"),
  destination = c("B", "C", "A"),
  hour = c(9, 9, 9),
  rate = c(5, 3, 2)
)

test_demand <- demand_placement(
  test_rates,
  c("A", "B", "C"),
  100
)

stopifnot(
  test_demand["A"] == 50,
  test_demand["B"] == 30,
  test_demand["C"] == 20,
  sum(test_demand) == 100,
  all(test_demand >= 0)
)

print("Demand placement test passed")
# Test placement evaluation

test_placement <- c(A = 2, B = 1, C = 0)

test_requests <- data.frame(
  origin = c("A", "C", "B", "A"),
  destination = c("B", "A", "C", "A"),
  arrival_time = ymd_hms(c(
    "2022-02-22 09:00:00",
    "2022-02-22 10:00:00",
    "2022-02-22 11:00:00",
    "2022-02-22 12:00:00"
  ), tz = "America/New_York")
)

test_eval <- evaluate_placement(
  test_requests,
  test_placement
)

stopifnot(
  test_eval$served == 3,
  test_eval$unserved == 1,
  test_eval$final_inventory["A"] == 1,
  test_eval$final_inventory["B"] == 1,
  test_eval$final_inventory["C"] == 1,
  all(test_eval$final_inventory >= 0),
  sum(test_eval$final_inventory) == sum(test_placement),
  test_eval$served + test_eval$unserved == nrow(test_requests)
)

print("Placement evaluation test passed")

# Test acceptance probability
acceptance_probability <- test_eval$served / nrow(test_requests)

stopifnot(
  acceptance_probability == 0.75
)

print("Acceptance probability test passed")

# Test rate estimation

tiny <- data.frame(
  start_station = c("R", "A"),
  end_station = c("A", "B"),
  start_time = c(
    "2022-02-15 12:00:00",
    "2022-02-17 09:00:00"
  ),
  end_time = c(
    "2022-02-15 12:00:00",
    "2022-02-17 09:00:00"
  )
)

test_rates <- estimate_arrival_rates(
  tiny, "2022-02-16", "2022-02-18"
)

test_row <- test_rates %>%
  filter(origin == "A", destination == "B", hour == 9)

stopifnot(
  nrow(test_row) == 1,
  test_row$observed_rate == 0.5,
  test_row$availability == 0.5,
  test_row$rate == 1
)

print("Rate estimation test passed")
# Test zero bike availability

tiny_zero <- data.frame(
  start_station = c("R", "A"),
  end_station = c("A", "B"),
  start_time = c(
    "2022-02-16 09:00:00",
    "2022-02-16 10:00:00"
  ),
  end_time = c(
    "2022-02-16 09:00:00",
    "2022-02-16 10:00:00"
  )
)

zero_test_rates <- estimate_arrival_rates(
  tiny_zero, "2022-02-16", "2022-02-18"
)

zero_availability <- zero_test_rates %>%
  filter(availability == 0)

stopifnot(
  nrow(zero_availability) > 0,
  all(is.na(zero_availability$rate))
)

print("Zero availability test passed")

constant_rates <- data.frame(
  origin = "A",
  destination = "B",
  hour = 0:23,
  rate = rep(10, 24)
)

set.seed(1560)

counts <- numeric(200)

for (i in seq_len(200)) {
  simulated <- simulate_arrivals(
    constant_rates,
    "2022-02-22 09:00:00",
    "2022-02-22 10:00:00"
  )
  
  counts[i] <- nrow(simulated)
}

print(mean(counts))

stopifnot(
  abs(mean(counts) - 10) < 1
)

print("Expected arrival count test passed")

# Test zero arrival rates
zero_rates <- constant_rates
zero_rates$rate <- 0

zero_requests <- simulate_arrivals(
  zero_rates,
  "2022-02-22 09:00:00",
  "2022-02-22 10:00:00"
)

stopifnot(nrow(zero_requests) == 0)

print("Zero arrival rate test passed")

# Test arrival times and stations
stopifnot(
  nrow(simulated) > 0,
  all(simulated$origin == "A"),
  all(simulated$destination == "B"),
  all(simulated$arrival_time >=
        ymd_hms("2022-02-22 09:00:00",
                tz = "America/New_York")),
  all(simulated$arrival_time <
        ymd_hms("2022-02-22 10:00:00",
                tz = "America/New_York"))
)

print("Arrival time and station tests passed")