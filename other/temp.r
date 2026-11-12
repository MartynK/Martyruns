# re-written the ddx solution for ODE with the help of chatGPT
# Implemented parallel computing for the individual solutions
# Planning on impementing nls()

library(dplyr)
library(deSolve)
library(ggplot2)
library(doParallel)
library(minpack.lm)

model <- function(time, state, parameters, speeds) {
  # Unpack state variables and parameters
  c_musc <- state[1]
  c_blood <- state[2]
  hr <- state[3]
  
  v_blood <- parameters["v_blood"]
  k_el    <- parameters["k_el"]
  k_heart <- parameters["k_heart"]
  v_beat  <- parameters["v_beat"]
  
  # Import time series type of parameter
  speed_function <- approxfun(times, speeds, rule = 2)
  speed <- speed_function(time)
  
  #print( c(time, speed, c_blood))
  
  # Calculate the change in the volume exchanged between compartments
  v_change <- v_beat * hr
  
  # Define the system of ODEs
  dc_musc_dt  <- (speed - (c_musc - c_blood) * v_change)
  dc_blood_dt <- (c_musc * v_change)/v_blood - k_el * c_blood
  dhr_dt      <- k_heart * dc_blood_dt
  
  # Insert a constraint in case stuff gets hairy
  if (hr + dhr_dt > 300) { dhr_dt <- 0}
  
  
  # Return the derivatives as a list
  return(list(c(dc_musc_dt, dc_blood_dt, dhr_dt)))
}

# Define the run_simulation function
run_bare_simulation <- function(
    speed_vec,
    start_time_scaled,
    Time,
    
    v_blood, 
    k_el, 
    k_heart, 
    v_beat, 
    k_gen,
    k_gen_exp,
    verbose = FALSE) {
  
  sessions <- unique(start_time_scaled) %>% sort()
  data_sim <- data.frame( id = 1:length(speed_vec),
                          speed = speed_vec * k_gen ^k_gen_exp,
                          Time = Time,
                          start_time_scaled = start_time_scaled)
  
  parameters <- c(v_blood = v_blood, k_el = k_el, 
                  k_heart = k_heart, 
                  v_beat = v_beat / 100, # conditioning 
                  k_gen = k_gen
  )
  
  results <- foreach(
    i = 1:length(sessions),
    .verbose = FALSE,
    .combine = 'rbind',
    .export = c("model", "data_sim", "sessions"),
    .errorhandling = 'pass',
    .inorder = TRUE,
    .packages = c("deSolve", "dplyr")
  ) %dopar% {
    tryCatch({
    
      # # Add this line to print the session number
      # cat("Running for session:", i, "\n")
    
      data_solve <- data_sim[data_sim$start_time_scaled == sessions[i],]
      speeds <- data_solve$speed
      times  <- data_solve$Time %>% as.numeric
      
      # # Add these lines to print the sizes of times and speeds vectors
      # cat("Session:", sessions[i], " - Size of times:", length(times), " - Size of speeds:", length(speeds), "\n")
      
      
      initial_conditions <- c(c_musc = 30, c_blood = 50
                              , hr = 140 # HARD CODED
      )
      
      result <- ode(y = initial_conditions, times = times, func = model, parms = parameters, 
                    method = "adams",
                    speeds = speeds
      ) %>%
        as.data.frame() %>%
        `colnames<-`(c("time", "c_musc", "c_blood", "hr_pred")) %>%
        select( !("time")) %>%
        bind_cols( data_solve, .)
      
      return(result)
   }
  ,error = function(e) {
      # motherf... could not solve the problem. returning bogus results representing a huge ERRROR
      data.frame(c_musc = rep(100,length(times)),
                 c_blood = rep(100,length(times)),
                 hr_pred = rep(1.5, length(times))) %>%
        `colnames<-`(c("c_musc", "c_blood", "hr_pred")) %>%
        bind_cols( data_solve, .)
      })
  }
  
  if (verbose == FALSE) {
    return(results$hr_pred)
  } else {
    return(results)
  }
}


# Prepare cluster
n.cores <- parallel::detectCores() - 2

#create the cluster
my.cluster <- parallel::makeCluster(n.cores
                                    , type = "PSOCK")

#register it to be used by %dopar%
doParallel::registerDoParallel(cl = my.cluster)

# Load sample session data
load("d_as_in_data.rdata")
set.seed(2)
data_all <- e %>%
  mutate(start_time_scaled = as.numeric(difftime(
    start_time_dat,
    min(start_time_dat),
    units = "days"
  )) /
    as.numeric(difftime(max(start_time_dat),
                        min(start_time_dat),
                        units = "days"
    ))) %>%
  filter(start_time_fac %in% sample(unique(start_time_fac), 50)
  ) %>%
  select(hr, speed, Time, start_time_fac, start_time_scaled) %>%
  filter(complete.cases(.))



pr_hand <- run_bare_simulation(data_all$speed,data_all$start_time_scaled,data_all$Time,
                               .444,.7533,.1909,.1448,1.765,1.04, verbose = TRUE)



pr_hand <- pr_hand %>% mutate(uniq = paste0(Time,start_time_scaled))
data_all <- data_all %>% mutate( uniq = paste0(Time,start_time_scaled))

d <- left_join( data_all, pr_hand, by = "uniq")
d$has_NA <- apply(d, 1, function(x) anyNA(x))

d %>%
  ggplot( aes( x = start_time_scaled.x, y = has_NA, color = start_time_fac)) +
  theme_minimal() +
  geom_point(alpha = .2)

d %>% group_by( start_time_fac) %>% filter( has_NA == TRUE) %>% slice(1) %>% .$start_time_fac

plot( d$Time.x[d$start_time_fac == 1491245127], d$speed.x[d$start_time_fac == 1491245127])
