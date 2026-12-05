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
