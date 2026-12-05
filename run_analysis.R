library(dplyr)
library(lubridate)

source("bike_functions.R")
bike <- read.csv("data/sample_bike.csv")
head(bike)

rates <- estimate_arrival_rates(
  bike,
  window_start = "2022-02-16",
  window_end = "2022-02-22"
)

head(rates)
summary(rates$rate)
sum(is.na(rates$rate))
mean(is.na(rates$rate))

rates_clean <- rates %>%
  group_by(origin, destination) %>%
  mutate(rate = ifelse(
    is.na(rate),
    mean(rate, na.rm = TRUE),
    rate
  )) %>%
  ungroup()
sum(is.na(rates_clean$rate))
rates_clean <- rates_clean %>%
  mutate(rate = ifelse(is.na(rate), 0, rate))
stations <- sort(unique(c(
  rates_clean$origin,
  rates_clean$destination
)))

length(stations)
library(dplyr)
library(lubridate)

source("bike_functions.R")
bike <- read.csv("data/sample_bike.csv")
head(bike)

rates <- estimate_arrival_rates(
  bike,
  window_start = "2022-02-16",
  window_end = "2022-02-22"
)

head(rates)
summary(rates$rate)
sum(is.na(rates$rate))
mean(is.na(rates$rate))

rates_clean <- rates %>%
  group_by(origin, destination) %>%
  mutate(rate = ifelse(
    is.na(rate),
    mean(rate, na.rm = TRUE),
    rate
  )) %>%
  ungroup()
sum(is.na(rates_clean$rate))
rates_clean <- rates_clean %>%
  mutate(rate = ifelse(is.na(rate), 0, rate))
stations <- sort(unique(c(
  rates_clean$origin,
  rates_clean$destination
)))

length(stations)
station_demand <- rates_clean %>%
  group_by(origin) %>%
  summarise(
    demand = sum(rate),
    .groups = "drop"
  ) %>%
  arrange(desc(demand))

print(station_demand)

source("bike_functions.R")

even <- even_placement(stations, fleet_size)

demand <- demand_placement(
  rates_clean,
  stations,
  fleet_size
)

comparison <- data.frame(
  station = stations,
  even = as.numeric(even),
  demand = as.numeric(demand)
)

print(comparison)

sum(even)
sum(demand)

source("bike_functions.R")

set.seed(1560)

requests <- simulate_arrivals(
  rates_clean,
  start_time,
  end_time
)

head(requests)
nrow(requests)
even_result <- evaluate_placement(requests, even)

demand_result <- evaluate_placement(requests, demand)

print(even_result)
print(demand_result)

daily_comparison <- data.frame(
  placement = c("Even", "Demand-based"),
  served = c(
    even_result$served,
    demand_result$served
  ),
  unserved = c(
    even_result$unserved,
    demand_result$unserved
  )
)

daily_comparison <- daily_comparison %>%
  mutate(
    total = served + unserved,
    service_rate = served / total
  )

print(daily_comparison)
#200 days
set.seed(1560)

results <- data.frame(
  simulation = seq_len(n_sims),
  total_requests = numeric(n_sims),
  even_served = numeric(n_sims),
  even_unserved = numeric(n_sims),
  demand_served = numeric(n_sims),
  demand_unserved = numeric(n_sims)
)

for (i in seq_len(n_sims)) {
  
  requests <- simulate_arrivals(
    rates_clean,
    start_time,
    end_time
  )
  
  even_result <- evaluate_placement(requests, even)
  
  demand_result <- evaluate_placement(requests, demand)
  
  results$total_requests[i] <- nrow(requests)
  
  results$even_served[i] <- even_result$served
  results$even_unserved[i] <- even_result$unserved
  
  results$demand_served[i] <- demand_result$served
  results$demand_unserved[i] <- demand_result$unserved
  
  if (i %% 10 == 0) {
    print(paste("Completed simulation", i))
  }
}
results <- results %>%
  mutate(
    even_service_rate = even_served / total_requests,
    demand_service_rate = demand_served / total_requests,
    difference = demand_served - even_served
  )

head(results)
stopifnot(
  nrow(results) == n_sims,
  all(results$even_served + results$even_unserved ==
        results$total_requests),
  all(results$demand_served + results$demand_unserved ==
        results$total_requests)
)

print("Simulation checks passed")
mean(results$even_served)
mean(results$demand_served)

mean(results$even_unserved)
mean(results$demand_unserved)

mean(results$difference)
sd(results$difference)

mean(results$difference > 0)
t.test(results$difference, mu = 0)
summary_table <- data.frame(
  placement = c("Even", "Demand-based"),
  mean_served = c(
    mean(results$even_served),
    mean(results$demand_served)
  ),
  mean_unserved = c(
    mean(results$even_unserved),
    mean(results$demand_unserved)
  ),
  mean_service_rate = c(
    mean(results$even_service_rate),
    mean(results$demand_service_rate)
  )
)

print(summary_table)
summary_table <- data.frame(
  placement = c("Even", "Demand-based"),
  mean_served = c(
    mean(results$even_served),
    mean(results$demand_served)
  ),
  mean_unserved = c(
    mean(results$even_unserved),
    mean(results$demand_unserved)
  ),
  mean_service_rate = c(
    mean(results$even_service_rate),
    mean(results$demand_service_rate)
  )
)

print(summary_table)
library(ggplot2)
library(tidyr)

placement_long <- comparison %>%
  pivot_longer(
    cols = c(even, demand),
    names_to = "placement",
    values_to = "bikes"
  )

p1 <- ggplot(
  placement_long,
  aes(x = station, y = bikes, fill = placement)
) +
  geom_col(position = "dodge") +
  labs(
    title = " initial Bike Allocation by Station",
    x = "Station",
    y = " # of Bikes",
    fill = "Placement"
  ) +
  theme_minimal()

print(p1)

p2 <- ggplot(results, aes(x = difference)) +
  geom_histogram(
    binwidth = 5,
    fill = "steelblue",
    color = "white"
  ) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "red"
  ) +
  labs(
    title = "under a demand-based Placement",
    x = "additional requests served",
    y = "Simulated Days"
  ) +
  theme_minimal()

print(p2)

served_long <- results %>%
  pivot_longer(
    cols = c(even_served, demand_served),
    names_to = "placement",
    values_to = "served"
  )

p3 <- ggplot(
  served_long,
  aes(x = placement, y = served, fill = placement)
) +
  geom_boxplot() +
  labs(
    title = "daily requests served by placement",
    x = "placement method",
    y = "requests Served"
  ) +
  theme_minimal()

print(p3)

ggsave("results/initial_placements.png",
       plot = p1, width = 9, height = 5)

ggsave("results/paired_differences.png",
       plot = p2, width = 7, height = 5)

ggsave("results/served_requests.png",
       plot = p3, width = 7, height = 5)