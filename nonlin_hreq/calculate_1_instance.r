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
  hr      <- state[1]
  fatigue <- state[2]
  
  
  par_agn_ch <- parameters$par_agn_ch
  par_fat_1  <- parameters$par_fat_1
  par_fat_2  <- parameters$par_fat_2
  par_scale_agn  <- parameters$par_scale_agn
  par_scale_fat  <- parameters$par_scale_fat

  
  # Import time series type of parameter
  speed_function <- approxfun(times_series, speeds, rule = 2)
  speed <- speed_function(time)
  hr_eq_function <- approxfun(times_series, hr_eq, rule = 2)
  hr_eq_act <- hr_eq_function(time)

  # Define the system of ODEs
  agn_change <- tanh((hr_eq_act - hr)/par_agn_ch)
  fatigue_dt <- max( tanh(fatigue+agn_change*par_fat_1),par_fat_2) - fatigue
  hr_dt      <- agn_change * par_scale_agn + fatigue_dt * par_scale_fat

  
  # Return the derivatives as a list
  return(list(c(hr_dt,fatigue_dt)))
}

# Define the run_simulation function
run_bare_simulation <- function(
    data_all = data_all,
    parameters = parameters) {
  
  data_all <- data_all %>% 
    mutate( Time = as.numeric(Time))
  
  initial_conditions <- c(hr = data_all$hr[1],
                          fatigue = 0)
  
  result <- ode(y = initial_conditions, 
                times = data_all$Time, 
                times_series = data_all$Time, # has to be passed explicitly
                func = model, 
                parms = parameters, 
                method = "adams",
                rtol = 1e-02, # default 1e-6, but perf.increase and good enough
                atol = 1e-02, # default 1e-6, but perf.increase and good enough
                #hmin = 1e-02,
                speeds = data_all$speed,
                hr_eq = data_all$hr_eq
  ) %>%
    as.data.frame() %>%
    `colnames<-`(c("time", "hr_pred","fatigue_pred")) %>%
    select( !("time")) %>%
    bind_cols( data_all, .)
  
  return(result)
}

#####################


# loading a sample session data
load("d_as_in_data.rdata")
set.seed(2)
#set.seed(3)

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


# Define the function to return the predicted df.
return_the_predictions <- function(x, data_all = data_all) {

  # Converting time to a sane number.
  # 'hms' type is typeof()="double" so doing this every time
  data_all <- data_all %>% mutate( Time = as.numeric(Time))

  # Constructing the "parameters" var to be passed from the 'x' vector given
  parameters <- c(
    par_agn_ch=x[1],
    par_fat_1=x[2],
    par_fat_2=x[3],
    par_scale_agn=x[4],
    par_scale_fat=x[5],
    list(coefs = c(x[6],x[7],x[8])
    )
  )
  
  # linear interpolation for missing seconds (to be constructed)
  speed_function <- approxfun( data_all$Time, 
                               data_all$speed, rule = 2)
  
  # Constructing a df. with every second with interpolated speed and 'hr_eq'
  data_sim <- expand.grid(
    Time = seq(min(data_all$Time,na.rm=TRUE),
               max(data_all$Time,na.rm=TRUE),
               by = 1), # ADDS MISSING SECONDS
    start_time_fac = data_all$start_time_fac[1]) %>%
    mutate( speed = Time %>% speed_function(),
            id = 1:n(),
            hr_eq = custom_curve(x_in = speed/12,
                                 df = length(parameters$coef)-1,
                                 custom_coefs = parameters$coef)) %>%
    # Left joining the actual hr-s
    left_join(., data_all %>% 
                select(hr, Time, start_time_fac) %>% 
                mutate(Time = as.numeric(Time)), 
              by = c("Time","start_time_fac"))
  
  # Running the calculation step
  hrs <- run_bare_simulation(
    data_all = data_sim,
    parameters = parameters
  )
  
  return(hrs)
}

objective <- function(x, data_all = data_all, quiet = FALSE) {
  
  
  hrs <- return_the_predictions(x, data_all = data_all)
  
  # Omitting the extra calculated seconds for calculation of the deviance
  hrs_bare <-
    hrs %>% 
    filter( Time %in% data_all$Time) %>% 
    .$hr_pred
  
  # Calculating the deviance
  dev <- sum((hrs_bare - data_all$hr)^2)
  
  # parsing the results *into the parent environment!*
  if (quiet == FALSE) {
    
    if (exists("training_history") == TRUE) {
      training_history <<- rbind(training_history,
                                 c(dev,x))
    } else {
      training_history <<- c(dev,x)
    }

  }
  
  # returning the deviance
  return(dev)
  
}


# Define the parameter bounds
lower_bounds <- c(100,    0,  -.2,   0,  0,     60,100,50)  # Lower bound for 'c'
upper_bounds <- c(600,   20,  0.1,  20,  2,     60,210,120) # Upper bound for 'c'
start_vec    <- c(333,  1.47,-0.04, 6.8,0.2,     60,180,80)


# Define the optimization problem & solving it
# microbenchmark: ~21'' for 20 iterations for a chunk length of 1440
microbenchmark::microbenchmark({
  optimization <- nloptr(
    x0 = start_vec,                # Initial guess for 'c'
    eval_f = objective,         # Objective function to minimize
    data_all = data_all,
    quiet = FALSE,
    lb = lower_bounds,          # Lower bounds for the parameters
    ub = upper_bounds,          # Upper bounds for the parameters
    opts = list(
      algorithm = "NLOPT_GN_MLSL",  # Optimization algorithm (e.g., COBYLA)
      maxeval = 500,             # Maximum number of function evaluations
      ftol_rel = 1e-2,            # Relative function tolerance for convergence
      print_level = 3,
      local_opts = list(algorithm = "NLOPT_LN_BOBYQA")
    )
  )
}, times = 1)


# Print the optimization result
print(optimization)

# Plot the results
plot(data_all$Time, data_all$hr,ylim=c(0,220))
hrs <- return_the_predictions(
  data_all = data_all,
  x = optimization$solution#start_vec#
)
points(hrs$Time, hrs$hr_pred, col = "red")
#points(hrs$Time, hrs$hr_eq, col = "blue")

cor( hrs$hr, hrs$hr_pred, use = "pairwise.complete.obs")
cor( hrs$hr, hrs$hr_pred, use = "pairwise.complete.obs")^2

plot(res$fatigue_pred)

# # "training history" should have all the goodies
# training_history <- as.data.frame(training_history) %>%
#   .[3:nrow(training_history),]
# 
# mod <- lm(V1~.,training_history)
# summary(mod)
# plot(mod,1)
# # mod %>% effects::predictorEffects() %>% plot()
# 
# #save(training_history,file = here::here("nonlin_hreq","training history","tr_history.Rdata"))