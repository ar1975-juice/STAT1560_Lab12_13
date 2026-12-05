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