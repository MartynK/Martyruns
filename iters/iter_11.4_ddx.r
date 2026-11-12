# re-written the ddx solution for ODE with the help of chatGPT
# Implemented parallel computing for the individual solutions
# Planning on impementing nls()

library(dplyr)
library(deSolve)
library(ggplot2)
library(doParallel)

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
  
  parameters <- c(v_blood = v_blood, 
                  k_el = k_el, 
                  k_heart = k_heart, 
                  v_beat = v_beat / 100, # conditioning 
                  k_gen = k_gen
  )
  
  results <- foreach(
    i = 1:length(sessions),
    .verbose = FALSE,
    .combine = 'rbind',
    .export = c("model", "data_sim", "sessions", "parameters"),
    .errorhandling = 'pass',
    .inorder = TRUE,
    .packages = c("deSolve", "dplyr")
  ) %dopar% {
    tryCatch({
      data_solve <- data_sim[data_sim$start_time_scaled == sessions[i],]
      speeds <- data_solve$speed
      times  <- data_solve$Time %>% as.numeric
      
      initial_conditions <- c(c_musc = 100, c_blood = 100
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
    }, error = function(e) {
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

n.cores <- parallel::detectCores() - 2 # 12 logical cores - 2 for other stuff

#create the cluster
my.cluster <- parallel::makeCluster(
  3 # n.cores, 
  ,type = "PSOCK"
)

#check cluster definition (optional)
print(my.cluster)

#register it to be used by %dopar%
doParallel::registerDoParallel(cl = my.cluster)

#check if it is registered (optional)
foreach::getDoParRegistered()

foreach::getDoParWorkers()


# loading a sample session data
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
  filter(actual_run == TRUE) %>%
  filter(start_time_fac %in% sample(unique(start_time_fac), 9)) %>%
  select(hr, speed, Time, start_time_fac, start_time_scaled) %>%
  filter(complete.cases(.))

sessions <- unique( data_all$start_time_fac)


parameters <- c(
  v_blood = .4435499,
  k_el = .7523419,
  k_heart = .1919063,
  v_beat = .1449444,
  k_gen = 1.778344,
  k_gen_exp = 1.0509491
                )

results <- run_bare_simulation(data_all$speed,
                               data_all$start_time_scaled,
                               data_all$Time,
                               parameters[["v_blood"]],
                               parameters[["k_el"]],
                               parameters[["k_heart"]],
                               parameters[["v_beat"]],
                               parameters[["k_gen"]],
                               parameters[["k_gen_exp"]], 
                               verbose = TRUE)

parallel::stopCluster(my.cluster)


results$hr <- data_all$hr
results <- results %>% mutate(resid = hr - hr_pred)
results$start_time_fac <- data_all$start_time_fac

cor( results$hr, results$hr_pred)
hist(results$resid,breaks = 50)
plot( results$hr, results$hr_pred, type = 'l')

# Plot the results (example)
ggplot(results, aes(x = Time)) +
  geom_line(aes(y = c_musc/3, color = "Muscle")) +
  geom_line(aes(y = c_blood/3, color = "Blood")) +
  geom_line(aes(y = hr_pred, color = "Heart Rate")) +
  geom_point(aes(y = speed*3, color = "Speed", alpha = .5)) +
  geom_line(aes(y = hr, color = "Orig_hr")) +
  scale_y_continuous(limits = c(0,220)) +
  labs(title = "Metabolite Compartment Model",
       x = "Time",
       y = "Concentration/Heart Rate",
       color = "Variable") +
  theme_minimal() +
  facet_wrap( facets="start_time_fac", scale = "free_x")


