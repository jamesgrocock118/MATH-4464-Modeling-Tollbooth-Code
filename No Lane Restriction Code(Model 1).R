L <- 5
lamda_per_lane <- 0.094
ratedrop <- 0.8
c_values <- L:(2 * L)

simulate_tollbooths <- function(c, L) {
  
  # Temporary values for testing; times are in minutes
  lambda <- lamda_per_lane*L
  mu <- 10
  delta_t <- 1
  
  cur_time <- 0
  period <- 3600
  
  #set arrival and vehicle time to 0
  total_arrivals <- 0
  total_vehicle_time <- 0
  queues <- numeric(c)
  
  #service time
  p_service <- 1 - exp(-delta_t / mu)
  
  merge_area <- 0
  congestion_capacity <- 2*L  # Congestion threshold, not a hard capacity
  regular_rate <- 0.155
  congested_rate <- ratedrop*regular_rate
  
  #continues until arrivals stop AND all vehicles have exited
  while (cur_time < period || sum(queues) > 0 || merge_area > 0) {
    
    # Generate arrivals only during the arrival period
    if (cur_time < period) {
      arrivals <- rpois(1, lambda * delta_t)
    } else {
      arrivals <- 0
    }
    
    total_arrivals <- total_arrivals + arrivals
    
    # Assign each arrival to a shortest queue
    for (i in seq_len(arrivals)) {
      shortest_q <- which(queues == min(queues))
      chosen_q <- shortest_q[sample.int(length(shortest_q), 1)]
      
      queues[chosen_q] <- queues[chosen_q] + 1
    }
    
    # Check for service completion at each booth
    for (j in seq_len(c)) {
      if (queues[j] > 0) {
        paid <- rbinom(1, size = 1, prob = p_service)
        
        if (paid == 1) {
          queues[j] <- queues[j] - 1
          merge_area <- merge_area + 1
        }
      }
    }
    
    # Check for an exit only when the merge area is occupied
    if (merge_area > 0) {
      
      if (merge_area <= congestion_capacity) {
        exit_rate <- regular_rate
      } else {
        exit_rate <- congested_rate
      }
      
      p_exit <- 1 - exp(-exit_rate * delta_t)
      
      exited <- rbinom(1, size = min(merge_area,L), prob = p_exit)
      
      merge_area <- merge_area - exited
      }
    
    
    # Approximate vehicle-minutes of waiting delay for this time step
    total_vehicle_time <- total_vehicle_time +
      (sum(pmax(queues-1,0)) + max(merge_area-L,0)) * delta_t
    
    # Advance time inside the while loop
    cur_time <- cur_time + delta_t
  }
  
  # Return one average time for this simulation run
  if (total_arrivals == 0) {
    return(NA_real_)
  }
  
  return(total_vehicle_time / total_arrivals)
}

# Number of simulation runs for each booth count
n <- 100
average_times <- numeric(length(c_values))

for (i in seq_along(c_values)) {
  
  c <- c_values[i]
  run_times <- numeric(n)
  
  for (run in seq_len(n)) {
    run_times[run] <- simulate_tollbooths(c, L)
  }
  
  average_times[i] <- mean(run_times, na.rm = TRUE)
}

results <- data.frame(
  tollbooths = c_values,
  average_delay = average_times
)

print(results)
cat(paste(sprintf("%.1f", results$average_delay), collapse = ","), "\n")



