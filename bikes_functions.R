#' Estimating the rate of user requests to travel from origin station to
#' destination station during a particular hour of the day.
#' 
#' @description This function estimates the rate of user requests to travel from
#' a particular station to another at a particular hour of the day, taking into
#' account unavailability of bikes at stations.
#' 
#' @param data the dataset that has the departure and arrival information of
#' the bikes
#' @param window_start the day and time from which we want to start our estimation
#' @param window_end the day and time at which we want to end our estimation
#' @return a data frame with origin station, destination station, hour of the day,
#' observed rate, availability and the (demand-adjusted) final rate as columns.
#' More details in the README.

estimate_arrival_rates <- function(data, window_start, window_end) {
  data <- read.csv(data)
  data$end_station <- as.character(data$end_station)
  data$start_time <- as.POSIXct(data$start_time)
  data$end_time <- as.POSIXct(data$end_time)
  
  data <- data %>%
    mutate(event_type = ifelse(start_station == "R" | 
                                 end_station == "R", "R", "C"))
  
  event_table <- data %>%
    select(c("X", "start_station", "end_station", "start_time", "end_time", 
             "event_type")) %>%
    pivot_longer(cols = 
                   c("start_station", "end_station", "start_time", "end_time"), 
                 names_to = c("start_or_end", ".value"), names_sep = "_") %>%
    filter(!(event_type == "R" & station == "R"))
  
  for (i in 1:nrow(event_table)){
    if (event_table$start_or_end[i] == "end") {
      event_table$inventory_change[i] = 1
    } else {
      event_table$inventory_change[i] = -1
    }  
  }
  
  event_table <- event_table %>%
    mutate(order = case_when(
      (event_type == "R" & inventory_change == 1) ~ 1,
      (event_type == "C" & inventory_change == -1) ~ 2,
      (event_type == "C" & inventory_change == 1) ~ 3,
      (event_type == "R" & inventory_change == -1) ~ 4)) %>%
    arrange(time, order, X) %>%
    select(station, time, inventory_change, event_type)
  
  inventory_table <- data.frame()
  
  for (station in unique(event_table$station)) {
    station_working_df <- event_table[event_table$station == station, ]
    inventory_counter <- 0
    station_working_df$cumulative_inventory <- numeric(nrow(station_working_df))
    
    for (j in 1:nrow(station_working_df)){
      if (station_working_df$inventory_change[j] == 1) {
        inventory_counter <- inventory_counter + 1
      } else {
        inventory_counter <- inventory_counter - 1
      }
      station_working_df$cumulative_inventory[j] <- inventory_counter
    }
    inventory_table <- rbind(inventory_table, station_working_df)
  }
  
  observed_table <- data %>%
    filter(event_type == "C",
           start_time >= window_start,
           start_time < window_end) %>%
    mutate(hour = hour(start_time)) %>%
    group_by(start_station, end_station, hour) %>%
    summarise(observed_rate = 
                n()/(as.numeric(difftime(window_end, window_start, 
                                         units = "hours")))) %>%
    ungroup()
  observed_table
  
  availability_df <- inventory_table %>%
    filter(time >= window_start, time < window_end) %>%
    group_by(station) %>%
    arrange(time) %>%
    mutate(time_interval = 
             ifelse(is.na(lead(time)), 
                    as.numeric(difftime(window_end, time, units = "secs")), 
                    as.numeric(difftime(lead(time), time, "secs")))) %>%
    mutate(unavailable_time = ifelse(cumulative_inventory <= 0, 
                                     time_interval, 0)) %>%
    summarise(total_unavailable_time = sum(unavailable_time)) %>%
    mutate(average_availability = 1 - 
             (total_unavailable_time/(as.numeric(
               difftime(window_end, window_start, units = "secs"))))) %>%
    select(station, average_availability)
  availability_df
  
  final_df <- observed_table %>%
    left_join(availability_df, by = c("start_station" = "station")) %>%
    mutate(rate = ifelse(average_availability == 0, NA, 
                         observed_rate/average_availability)) %>%
    rename(origin = start_station,
           destination = end_station,
           availability = average_availability)
  
  final_df
}

#' Simulating customer arrival times
#' 
#' @description In the previous function, we estimate the model for the rate of 
#' user requests from one station to another. Now, we simulate the system which
#' means to simulate the arrivals of people from one station to another.
#' @param rates the dataframe containing the estimated arrival rates for each
#' origin-destination pair. This is returned by the function above.
#' @param start_time the day and time from which we want to start our
#' simulation.
#' @param end_time the day and time at which we want to end out simulation.
#' @return a sorted data frame with the origin station, destination station, and the
#' arrival time of each simulated arrival.
#' More details in README.

simulate_arrivals <- function(rates, start_time, end_time) {
  arrival_table <- data.frame(origin = character(), destination = character(),
                              arrival_time = as.POSIXct(character()))
  odpairs <- unique(rates[, c("origin", "destination")])
  start_time <- as.POSIXct(start_time)
  end_time <- as.POSIXct(end_time)
  
  for (i in 1:nrow(odpairs)) {
    origin_station <- odpairs$origin[i]
    destination_station <- odpairs$destination[i]
    pair_rate <- rates %>%
      filter(origin == origin_station & destination == destination_station)
    
    M <- max(pair_rate$rate)
    if (M == 0) {
      next
    }
    candidate_list <- c()
    candidate_time <- start_time
    
    while(candidate_time < end_time) {
      waiting_time <- rexp(1,rate = M)
      candidate_time <- candidate_time + waiting_time * 3600
      if(candidate_time < end_time) {
        candidate_list <- c(candidate_list, candidate_time)
      }
    }
    
    for (j in 1:length(candidate_list)) {
      u <- candidate_list[j]
      h <- hour(u)
      hourly_rate <- pair_rate$rate[pair_rate$hour == h]
      
      if (length(hourly_rate) == 0) {
        hourly_rate <- 0
      }
      
      accept_prob <- hourly_rate/M
      U <- runif(1, min = 0, max = 1)
      if (U < accept_prob) {
        arrival_table <- rbind(arrival_table,
                               data.frame(origin = origin_station, 
                                          destination = destination_station, 
                                          arrival_time = as.POSIXct(u)))
      }
    }
  }
  arrival_table <- arrival_table %>%
    arrange(arrival_time)
  return(arrival_table)
}

#' Evenly dividing a certain number of bikes into stations
#' 
#' @description This function divides the total fleet of bikes into the stations
#' that are included in the rates dataframe.
#' 
#' @param rates the table that has the estimated rates/demand from one station 
#' to another at a given hour of the day.
#' @param fleet_size the total number of bikes to be allocated.
#' @return a data frame with station and number of bikes to be allocated in that
#' station. Basically, the placement recommendation with even division/allocation
#' of bikes.
#' @details I initially just did fleet_size/length(stations) however that gave
#' decimals. So I changed that and implemented this method where one bike is
#' allocated sequentially according to the order that they are in the rates table.
#' This means that all stations will have at least equal number of bikes and some
#' might have one more.

even_placement <- function(rates, fleet_size) {
  all_station <- c(rates$origin, rates$destination)
  stations <- unique(all_station)
  evenly_divided <- rep(0, length(stations))
  bikes_left <- fleet_size
  
  while (bikes_left > 0) {
    for (i in 1:length(stations)) {
      if (bikes_left > 0) {
        evenly_divided[i] <- evenly_divided[i] + 1
        bikes_left = bikes_left - 1
      }
    }
  }
  even_placement <- data.frame(station = stations, 
                               bikes_allocation = evenly_divided)
  return(even_placement)
}

#' Placement of bikes in stations according to demand
#' 
#' @description This function divides the total fleet of bikes into the stations
#' that are included in the rates dataframe according to the demand,
#' 
#' @param rates the table that has the estimated rates/demand from one station 
#' to another at a given hour of the day.
#' @param fleet_size the total number of bikes to be allocated.
#' @return a data frame with station and number of bikes to be allocated in that
#' station. Basically, the placement recommendation with even division/allocation
#' of bikes.
#' @details This function looks at the fraction of total demand in that station
#' and multiplies the fleet size by that fraction. Therefore, a station with
#' high proportion of demand will get a high proportion of the bikes.

placement <- function(rates, fleet_size) {
  all_station <- c(rates$origin, rates$destination)
  stations <- unique(all_station)
  demand_placement <- data.frame(station = stations, bikes_allocation = 
                                   rep(0, length(stations)))
  for (i in 1:nrow(rates)) {
    if (is.na(rates$rate[i])) {
      other_origin_rates <- rates$rate[rates$origin == rates$origin[i]]
      rates$rate[i] <- max(other_origin_rates, na.rm = TRUE)
    }
  }
  total_demand <- sum(rates$rate)
  
  for (i in 1:length(stations)) {
    demand <- rates %>%
      filter(origin == stations[i]) %>%
      summarise(total_station_demand = sum(rate, na.rm = TRUE))
    
    demand_placement$bikes_allocation[i] <- 
      fleet_size * (demand$total_station_demand/total_demand)
  }
  
  demand_placement$bikes_allocation <-
    round_helper(demand_placement$bikes_allocation, fleet_size)
  
  return(demand_placement = demand_placement)
}

#' Evaluating placement of bikes in stations
#' 
#' @description This function evaluates the placement of bikes in different
#' stations
#' 
#' @param placement the placement recommendation data frame that we want to see
#' how well it performs.
#' @param arrivals the simulated arrivals for which we want to evaluate how well
#' the placement performs.
#' @return a list with (i) a data frame with the percentage of requests served
#' and (ii) a data frame with the final placement of bikes after the simulated
#' trips.
#' @details This function gives the metric 'percentage of requests served' which
#' allows us to compare different placements.

evaluate_placement <- function(placement, arrivals) {
  bikes <- placement
  served <- 0
  unserved <- 0
  
  for (i in 1:nrow(arrivals)) {
    for (j in 1:length(bikes$station)) {
      if (bikes$station[j] == arrivals$origin[i]) {
        origin <- j
      }
      if (bikes$station[j] == arrivals$destination[i]) {
        destination <- j
      }
    }
    if (bikes$bikes_allocation[origin] > 0) {
      bikes$bikes_allocation[origin] <- bikes$bikes_allocation[origin] - 1
      bikes$bikes_allocation[destination] <- bikes$bikes_allocation[destination] + 1
      served <- served + 1
    } else {
      unserved <- unserved + 1
    }
  }
  eval_results <- data.frame(total_requests = nrow(arrivals), 
                             served = served, unserved = unserved, 
                             percent_served = (served/nrow(arrivals)) * 100)
  return(list(eval_results = eval_results, final_placement = bikes))
}

#' Helper function to ensure integer number of bikes
#' 
#' @description This function ensures that all stations have an integer number
#' of bikes
#' 
#' @param bikes_decimal the non-integer number of bikes
#' @param n the total number of bikes (that the integers should add up to)
#' @return bikes_integer which is the best possible integer number of bikes 
#' @details Basically, it looks at the integer below the actual number and then
#' gives the additional bikes to the station with the highest demand which is 
#' characterized by the non-integer allocation. 
#' Basically, the ones with higher number of non-integer bikes sequentially get 
#' one more bike until all stations have integer number of bikes. 

round_helper <- function(bikes_decimal, n) {
  bikes_integer <- floor(bikes_decimal)
  remainder <- n - sum(bikes_integer)
  busy <- bikes_decimal
  
  while(remainder > 0) {
    busiest <- which.max(busy)
    bikes_integer[busiest] <- bikes_integer[busiest] + 1
    busy[busiest] <- busy[busiest] - 1
    remainder = remainder - 1
  }
  bikes_integer
}