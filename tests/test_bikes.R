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

