# STAT1560_Lab12_13
bike share simulation continued
I utilized the bike share data to estimate demand and test the
efficacy of different starting placements for bikes. In this case, the
comparison was between an even allocation and a demand based allocation model,
testing with 100 bikes across the 20 stations over 200 simulated days.
estimate_arrival_rates(): Estimates hourly origin–destination demand, adjusting
for bike availability.

Required packages:
- dplyr
- lubridate
- ggplot2
- tidyr
- knitr

Main functions:
simulate_arrivals(): Simulates customer requests using independen poisson 
processes
even_placement(): Distributes bikes evenly across stations
demand_placement(): Allocates bikes proportionally to estimated demand
evaluate_placement(): Tracks station inventories and calculates requests

Run tests using test_bikes.R and analysis with run_analysis.R

Results
Across the 200 simulated days, there was an average of 860.39 requests/day
with the demand-based model, versus 836.49 requests/day with the even placement.
Demand based provided better performance on 99.5% of simulated days (23.9 
additional requests/day on ave.).