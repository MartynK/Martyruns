# re-written the ddx solution for ODE with the help of chatGPT
# Implemented parallel computing for the individual solutions
# Impementing nlmer()... not (reqs. gradient)

library(dplyr)
library(deSolve)
library(ggplot2)
library(doParallel)
library(minpack.lm)
library(nlme)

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
  
  # Insert a constraint in case stuff gets hairy
  if (hr > 300) { hr <- 300}
  
  # Calculate the change in the volume exchanged between compartments
  v_change <- v_beat * hr
  
  # Define the system of ODEs
  dc_musc_dt  <- (speed - (c_musc - c_blood) * v_change)
  dc_blood_dt <- (c_musc * v_change)/v_blood - k_el * c_blood
  dhr_dt      <- k_heart * dc_blood_dt
  
  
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
    k_gen_exp
    ) {
  
  sessions <- unique(start_time_scaled) %>% sort()
  data_sim <- data.frame( id = 1:length(speed_vec),
                          speed = speed_vec * k_gen ^ k_gen_exp,
                          Time = Time,
                          start_time_scaled = start_time_scaled)
  
  parameters <- c(v_blood = v_blood[1], k_el = k_el[1], 
                  k_heart = k_heart[1], 
                  v_beat = v_beat[1] / 100, # conditioning 
                  k_gen = k_gen[1]
  )
  
  results <- foreach(
    i = 1:length(sessions),
    .verbose = FALSE,
    .combine = 'rbind',
    .export = c("model", "data_sim", "sessions","parameters"),
    .errorhandling = 'pass',
    .inorder = TRUE,
    .packages = c("deSolve", "dplyr")
  ) %dopar% {
    tryCatch({
      data_solve <- data_sim[data_sim$start_time_scaled == sessions[i],]
      speeds <- data_solve$speed
      times  <- data_solve$Time %>% as.numeric
      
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
    }, error = function(e) {
      message(sprintf("Error for session %s: %s", sessions[i], e$message))
      return(NULL)
    })
  }
  
  return(results$hr_pred)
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
    )),
  Time = as.numeric(Time) # failed attempt...
  ) %>%
  filter(start_time_fac %in% sample(unique(start_time_fac), 6)) %>%
  select(hr, speed, Time, start_time_fac, start_time_scaled) %>%
  filter(complete.cases(.))



# Fit the nonlinear regression model
fit <- nlme(hr ~ run_bare_simulation(
  speed_vec = speed,
  start_time_scaled = start_time_scaled,
  Time = Time,
  v_blood = v_blood,
  k_el = k_el,
  k_heart = k_heart,
  v_beat = v_beat,
  k_gen = k_gen,
  k_gen_exp = k_gen_exp
),
fixed = v_blood + k_el + k_heart + v_beat + k_gen + k_gen_exp ~ 1,
random = k_gen ~ 1| start_time_fac,
verbose = TRUE,
method = "REML",
data = data_all %>% group_by( start_time_fac),
start = c(
  v_blood = .4436075,
  k_el = .7517746,
  k_heart = .1941423,
  v_beat = .1457062,
  k_gen = 1.7615386,
  k_gen_exp = 1.0258874
),
control = nlmeControl()
)


# View the summary of the model
summary(fit)

# Stop the cluster
parallel::stopCluster(my.cluster)


# # Call the run_simulation function with data_all and parameters
# results <- run_simulation(data_all)

data_all$pred <- predict(fit)

plot(data_all$hr,data_all$pred)
abline(a=0,b=1)
cor(data_all$hr,data_all$pred)


# Plot the results (example)
ggplot(data_all, aes(x = Time)) +
  geom_line(aes(y = pred, color = "Heart Rate")) +
  geom_point(aes(y = speed*10, color = "Speed")) +
  geom_line(aes(y = hr, color = "Orig_hr")) +
  labs(title = "Metabolite Compartment Model",
       x = "Time",
       y = "Concentration/Heart Rate",
       color = "Variable") +
  theme_minimal() +
  facet_wrap( facets="start_time_fac", scale = "free_x")
