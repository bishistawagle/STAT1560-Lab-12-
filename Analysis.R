source("bikes_functions.R")

library(dplyr)
library(tidyverse)
library(lubridate)
library(testthat)

fleet <- 100
recommend <- FALSE

est <- estimate_arrival_rates(
  "/Users/bishistawagle/Local/STAT1560/Data/sample_bike.csv", 
  "2022-02-15 18:15:12.225087", "2022-02-22 00:00:03.11641")

sim <- simulate_arrivals(est, "2022-02-15", 
                         "2022-02-16")
placement_1 <- placement(est, fleet)
even <- even_placement(est, fleet)

eval <- evaluate_placement(placement_1, sim)
eval_even <- evaluate_placement(even, sim)
eval$eval_results
eval_even$eval_results

sim_100 <- simulate_arrivals(est, "2026-01-01", "2026-04-10")
placement_100 <- placement(est, fleet)
even_100 <- even_placement(est, fleet)

eval_100 <- evaluate_placement(placement_100, sim_100)
eval_even_100 <- evaluate_placement(even_100, sim_100)
eval_100$eval_results
eval_even_100$eval_results

if (eval_100$eval_results$percent_served > 
    eval_even_100$eval_results$percent_served) {
  recommend <- TRUE
  data.frame(placement = c("Even", "With Demand"),
             percent_served = c(eval_even_100$eval_results$percent_served, 
                                eval_100$eval_results$percent_served))
}


