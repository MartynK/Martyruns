# re-written the ddx solution for ODE with the help of chatGPT

library(dplyr)
library(deSolve)
library(ggplot2)

model <- function(time, state, parameters, speeds) {
  # Unpack state variables and parameters
  c_musc <- state[1]
  c_blood <- state[2]
  hr <- state[3]
  
  v_muscle <- parameters["v_muscle"]
  v_blood <- parameters["v_blood"]
  k_el    <- parameters["k_el"]
  k_heart <- parameters["k_heart"]
  v_beat  <- parameters["v_beat"]
  k_gen   <- parameters["k_gen"]
  
  # Import time series type of parameter
  speed_function <- approxfun(times, speeds, rule = 2)
  speed <- speed_function(time)
  
  #print( c(time, speed, c_blood))
  
  # Insert a constraint in case stuff gets hairy
  if (hr > 300) { hr <- 300}
  
  # Calculate the change in the volume exchanged between compartments
  v_change <- v_beat * hr
  
  # Define the system of ODEs
  dc_musc_dt  <- (k_gen * speed - c_musc * v_change) / v_muscle
  dc_blood_dt <- (c_musc * v_change - k_el * c_blood * v_blood) / v_blood
  dhr_dt      <- k_heart * (dc_blood_dt / v_blood)

  # Return the derivatives as a list
  return(list(c(dc_musc_dt, dc_blood_dt, dhr_dt)))
}

# loading a sample session data
load("d_as_in_data.rdata")
set.seed(1234)
d_act <- e %>%
  mutate(start_time_scaled = as.numeric(difftime(
    start_time_dat,
    min(start_time_dat),
    units = "days"
  )) /
    as.numeric(difftime(max(start_time_dat),
                        min(start_time_dat),
                        units = "days"
    ))) %>%
  filter(start_time_fac %in% sample(unique(start_time_fac), 2)) %>%
  select(hr, speed, Time, start_time_fac, start_time_scaled) %>%
  filter(complete.cases(.))


# Example initial conditions, parameters, and time sequence
initial_conditions <- c(c_musc = 20, c_blood = 50, hr = d_act$hr[1])

parameters <- c(v_muscle = 60, v_blood = 10, k_el = 0.9, 
                k_heart = 8, v_beat = .5, k_gen = 100)

# Example speeds vector
speeds <- d_act$speed
times  <- d_act$Time %>% as.numeric



# Solve the ODEs
microbenchmark::microbenchmark(times = 1, {
  result <- ode(y = initial_conditions, times = times, func = model, parms = parameters, 
                method = "adams", # "adams" is the fastest in the usual range
                speeds = speeds # other parameter passed to the problem
                )
})

# Plot the results (example)
result_df <- as.data.frame(result)
colnames(result_df) <- c("time", "c_musc", "c_blood", "hr")
result_df$speed <- speeds
result_df$hr_orig <- d_act$hr

ggplot(result_df, aes(time)) +
  geom_line(aes(y = c_musc/10, color = "Muscle")) +
  geom_line(aes(y = c_blood, color = "Blood")) +
  geom_line(aes(y = hr, color = "Heart Rate")) +
  geom_point(aes(y = speed*10, color = "Speed")) +
  geom_point(aes(y = hr_orig, color = "Orig_hr")) +
  labs(title = "Metabolite Compartment Model",
       x = "Time",
       y = "Concentration/Heart Rate",
       color = "Variable") +
  theme_minimal()

