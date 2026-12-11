L <- 5
lamda_per_lane <- 0.094
ratedrop <- 0.8
c_values <- L:(3 * L)

simulate_tollbooths <- function(c, L, max_lane_change = 2) {
  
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
  merge_area<- numeric(c)
  
  #service time
  p_service <- 1 - exp(-delta_t / mu)
  

  congestion_capacity <- 2*L  # Congestion threshold, not a hard capacity
  regular_rate <- 0.155
  congested_rate <- ratedrop*regular_rate
  
  starting_lane <- 1+floor((seq_len(c)-0.5)*L/c)
  
  #continues until arrivals stop AND all vehicles have exited
  while (cur_time < period || any(queues> 0)  || any(merge_area > 0)) {
    
    # Generate arrivals only during the arrival period
    if (cur_time < period) {
      arrivals <- rpois(1, lambda * delta_t)
    } else {
      arrivals <- 0
    }
    
    total_arrivals <- total_arrivals + arrivals
    
    # Assign each arrival to a shortest queue
    for (i in seq_len(arrivals)) {
      incoming_lane <- sample.int(L,size=1)
      eligible_booths <- which(abs(starting_lane - incoming_lane) <= 2)
      shortest_q <- eligible_booths[queues[eligible_booths]== min(queues[eligible_booths])]
      chosen_q <- shortest_q[sample.int(length(shortest_q),size=1)]
      queues[chosen_q] <- queues[chosen_q] + 1
    }
    
    # Check for service completion at each booth
    for (j in seq_len(c)) {
      if (queues[j] > 0) {
        paid <- rbinom(1, size = 1, prob = p_service)
        
        if (paid == 1) {
          queues[j] <- queues[j] - 1
          merge_area[j] <- merge_area[j]+1
         
        }
      }
    }
    
    # Check for an exit only when the merge area is occupied
    if (any(merge_area > 0)) {
      exit_rate <- regular_rate
      if (sum(merge_area) >= congestion_capacity) {
        exit_rate <- congested_rate
      }
      
      p_exit <- 1 - exp(-exit_rate * delta_t)
      attempted <- rep(FALSE,c)
    
    
      for (lane in sample.int(L)){
        eligible_booths <- which(merge_area > 0 & !attempted &
                                 abs(starting_lane - lane) <= max_lane_change
      )
      if (length(eligible_booths) > 0){
        j <- eligible_booths[sample.int(length(eligible_booths),1)]
        attempted[j] <- TRUE
        
        exited <- rbinom(1,size=1,prob=p_exit)
        merge_area[j] <- merge_area[j] - exited
        }
      }
    }
    
    # Approximate vehicle-minutes of waiting delay for this time step
    total_vehicle_time <- total_vehicle_time +
      (sum(pmax(queues-1,0)) + sum(merge_area)) * delta_t
      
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
n <- 25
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
