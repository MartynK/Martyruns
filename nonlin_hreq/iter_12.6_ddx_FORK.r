library(nloptr)
library(dplyr)
library(deSolve)
library(ggplot2)
library(doParallel)
library(splines)

custom_curve <- function( xmin = 0, 
                          xmax = 1,
                          x_in = seq(0,1, length.out = 10),
                          df = 3,
                          custom_coefs = c(100, 0.5, 1.3,0.7)) {
  
  dat_simp <- data.frame(
    x = seq(0,1,length.out=5))
  dat_simp$y <- (dat_simp$x * 0.1)^2
  
  mod <- lm( y ~ ns(x,df=df), data = dat_simp)
  
  mod$coefficients <- custom_coefs
  
  return(predict(mod, newdata = data.frame( x = x_in)))
  
}

model <- function(time, state, parameters, speeds, times_series, hr_eq) {
  # Unpack state variables and parameters
  hr <- state[1]
  
  r <- parameters$r # "Responsiveness" for HR change; hr moves r% to hr_expected
  c <- parameters$c # Constant for the limit of hr change
  
  # Import time series type of parameter
  speed_function <- approxfun(times_series, speeds, rule = 2)
  speed <- speed_function(time)
  hr_eq_function <- approxfun(times_series, hr_eq, rule = 2)
  hr_eq_act <- hr_eq_function(time)
  
  #print( c(time, speed, c_blood))
  
  # Define the system of ODEs
  dhr_dt  <- (hr_eq_act - hr) * r
  dhr_dt <- tanh(1/c*dhr_dt)*c
  
  
  # Return the derivatives as a list
  return(list(dhr_dt))
}

# Define the run_simulation function
run_bare_simulation <- function(
    data_all = data_all,
    parameters = parameters) {
  
  data_all <- data_all %>% 
    mutate( Time = as.numeric(Time))
  
  
  
  initial_conditions <- c(hr = 150)
  
  result <- ode(y = initial_conditions, 
                times = data_all$Time, 
                times_series = data_all$Time, # has to be passed explicitly
                func = model, 
                parms = parameters, 
                method = "adams",
                #hmin = .1,
                #rtol = 1,
                speeds = data_all$speed,
                hr_eq = data_all$hr_eq
  ) %>%
    as.data.frame() %>%
    `colnames<-`(c("time", "hr_pred")) %>%
    select( !("time")) %>%
    bind_cols( data_all, .)
  
  return(result)
}


run_multiple_simulations <- function(data_all = data_all,
                                     r ,#= r_investigated/10, 
                                     c ,#= r_investigated,
                                     c1 ,#= 100,#coef_1*100, 
                                     c2 ,#= 100,#coef_3*100, 
                                     c3 #= 100#coef_3*100
) {
  
  parameters <- c(
    r = r,#parameters["r"], 
    c = c,#parameters["c"],
    list(coefs = c(c1,c2,c3)
         # c(parameters["c1"], 
         #         parameters["c2"], 
         #         parameters["c3"])
    )
  )
  
  names(parameters)[1:2] <- c("r","c")
  
  data_sessions <- data_all %>%
    filter( is.na(hr) == FALSE,
            is.na(speed) == FALSE) %>%
    group_by( start_time_fac) %>%
    mutate( mintime = Time %>% as.numeric %>% min(na.rm=TRUE),
            maxtime = Time %>% as.numeric %>% max(na.rm=TRUE)
    ) %>%
    slice(1)
  
  for ( i in 1:nrow(data_sessions)) {
    
    data_actual <- data_all %>%
      filter( start_time_fac == 
                data_sessions$start_time_fac[i])
    
    speed_function <- approxfun( data_actual$Time %>%
                                   as.numeric(), 
                                 data_actual$speed, rule = 2)
    
    
    data_sim. <- expand.grid(
      Time = seq(data_sessions[i,]$mintime,
                 data_sessions[i,]$maxtime,
                 by = 1), # ADDS MISSING SECONDS
      start_time_fac = data_sessions$start_time_fac[i]) %>%
      mutate( speed = Time %>% speed_function(),
              id = 1:n(),
              hr_eq = custom_curve(x_in = (speed-4)/8,
                                   df = length(parameters$coef)-1,
                                   custom_coefs = parameters$coef)) %>%
      left_join(., data_all %>% 
                  select(hr, Time, start_time_fac) %>% 
                  mutate(Time = as.numeric(Time)), 
                by = c("Time","start_time_fac"))
    if ( i == 1) {
      data_sim <- data_sim.
    } else {
      data_sim <- rbind(data_sim,data_sim.)
    }
  }
  
  # TRANSFORM PARAMETERS AS A FUNCTION OF TIME HERE
  
  results <- foreach(
    i = 1:nrow(data_sessions),
    .verbose = FALSE,
    .combine = 'rbind',
    .export = c("model", "data_sim", "parameters"),
    .errorhandling = 'pass',
    .inorder = TRUE,
    .packages = c("deSolve", "dplyr")
  ) %dopar% {
    data_solve <- data_sim[data_sim$start_time_fac == 
                             data_sessions$start_time_fac[i],]
    
    initial_conditions <- c(hr = data_solve$hr[1])
    
    result <- run_bare_simulation(data_all = data_solve,
                                  parameters = parameters)
    
    result_bare <-
      result %>% 
      filter( Time %in% data_all$Time) %>% 
      .$hr_pred
    names(result_bare) <- "hr"
    
    return(result_bare)
  }
  return(results)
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
  filter(start_time_fac %in% sample(unique(start_time_fac), 1)) %>%
  select(hr, speed, Time, start_time_fac, start_time_scaled) %>%
  filter(complete.cases(.))





# Define the objective function to minimize
objective <- function(x) {
  r <- x[1]
  c <- x[2]
  c1 <- x[3]
  c2 <- x[4]
  c3 <- x[5]
  
  hrs <- run_multiple_simulations(
    data_all = data_all,
    r = r,
    c = c,
    c1 = c1,
    c2 = c2,
    c3 = c3
  )
  
  sum((hrs - data_all$hr)^2)
}

# Define the parameter bounds
lower_bounds <- c(0.01,0.1,30,60,60)  # Lower bound for 'c'
upper_bounds <- c(1,1,220,200,200)    # Upper bound for 'c'

# Define the optimization problem
problem <- nloptr(
  x0 = c(0.105,0.303,139,80,104),                # Initial guess for 'c'
  eval_f = objective,         # Objective function to minimize
  lb = lower_bounds,          # Lower bounds for the parameters
  ub = upper_bounds,          # Upper bounds for the parameters
  opts = list(
    algorithm = "NLOPT_GN_MLSL",  # Optimization algorithm (e.g., COBYLA)
    maxeval = 50,                   # Maximum number of function evaluations
    ftol_rel = 1e-6,                  # Relative function tolerance for convergence
    print_level = 3,
    local_opts = list(algorithm = "NLOPT_LN_BOBYQA")
  )
)



# Perform the optimization
result <- problem


# Extract the optimized parameter value
optimal_r <- result$solution[1]
optimal_c <- result$solution[2]
optimal_c1 <- result$solution[3]
optimal_c2 <- result$solution[4]
optimal_c3 <- result$solution[5]

# Print the optimization result
print(result)

# Plot the results
plot(data_all$Time, data_all$hr)
hrs <- run_multiple_simulations(
  data_all = data_all,
  r = optimal_r,
  c = optimal_c,
  c1 = optimal_c1,
  c2 = optimal_c2,
  c3 = optimal_c3
)
points(data_all$Time, hrs, col = "red")

cor( data_all$hr, hrs)
cor( data_all$hr, hrs)^2

