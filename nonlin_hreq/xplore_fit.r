library(manipulate)
library(ggplot2)
library(dplyr)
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

load(here::here("nonlin_hreq","training history", "compiled","results.Rdata"))

load(here::here("nonlin_hreq","training history", "compiled","best_guesses.Rdata"))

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
  select(hr, speed, Time, start_time_fac, start_time_scaled) %>%
  filter(complete.cases(.)) %>%
  mutate(stf = forcats::fct_drop(start_time_fac))


model <- function(time, state, parameters, speeds, times_series, hr_eq) {
  # Unpack state variables and parameters
  hr <- state[1]
  
  r <- parameters$r # "Responsiveness" for HR change; hr moves r% to hr_expected
  # should be 0.01 - 0.025 - 0.05
  c <- parameters$c # Constant for the limit of hr change (0.66-1)
  f <- parameters$f # Constant for hr elevation ~ time (fatigue, ~10bpm/h)
  
  # Import time series type of parameter
  speed_function <- approxfun(times_series, speeds, rule = 2)
  speed <- speed_function(time)
  hr_eq_function <- approxfun(times_series, hr_eq, rule = 2)
  hr_eq_act <- hr_eq_function(time)
  
  #print( c(time, speed, c_blood))
  
  # Define the system of ODEs
  dhr_dt  <- (hr_eq_act - hr) * r
  dhr_dt <- tanh(1/c*dhr_dt)*c + f
  
  
  # Return the derivatives as a list
  return(list(dhr_dt))
}

# Define the run_simulation function
run_bare_simulation <- function(
    data_all = data_all,
    parameters = parameters) {
  
  data_all <- data_all %>% 
    mutate( Time = as.numeric(Time))
  
  initial_conditions <- c(hr = data_all$hr[1])
  
  result <- ode(y = initial_conditions, 
                times = data_all$Time, 
                times_series = data_all$Time, # has to be passed explicitly
                func = model, 
                parms = parameters, 
                method = "adams",
                rtol = 1e-04, # default 1e-6, but perf.increase and good enough
                atol = 1e-04, # default 1e-6, but perf.increase and good enough
                #hmin = 1e-02,
                speeds = data_all$speed,
                hr_eq = data_all$hr_eq
  ) %>%
    as.data.frame() %>%
    `colnames<-`(c("time", "hr_pred")) %>%
    select( !("time")) %>%
    bind_cols( data_all, .)
  
  return(result)
}

# Define the function to return the predicted df.
return_the_predictions <- function(x, data_all = data_all) {
  
  # Converting time to a sane number.
  # 'hms' type is typeof()="double" so doing this every time
  data_all <- data_all %>% mutate( Time = as.numeric(Time))
  
  # Constructing the "parameters" var to be passed from the 'x' vector given
  parameters <- c(
    r = x[1],
    c = x[2],
    f = x[3]/3600,
    list(coefs = c(x[4],x[5],x[6])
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
            hr_eq = custom_curve(x_in = (speed)/12, # starts from standing (speed=0)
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


pb <- txtProgressBar()
for(i in 1:nrow(best_guesses)) {
  #i <- 1
  act_pars <- best_guesses[i,c(2,3,4,7,8)]
  act_pars <- as.numeric(as.character(c(act_pars[1:3],60,act_pars[4:5])))
  
  partial_result <- 
    return_the_predictions(act_pars, 
           data_all %>% 
             filter(start_time_fac == best_guesses$start_time_fac[i]))
  
  partial_result$id <- 1:nrow(partial_result)
  
  if (i == 1) {
    complete_results <- partial_result
  } else {
    complete_results <- bind_rows( complete_results,
                                   partial_result)    
  }
  setTxtProgressBar(pb, i/nrow(best_guesses))
}
close(pb)

cors <- rep(NA,nrow(best_guesses))
for(i in 1:nrow(best_guesses)) {
  act_res <- complete_results %>% filter(start_time_fac == best_guesses$start_time_fac[i])
  cors[i] <- cor(act_res$hr,act_res$hr_eq,use="pairwise.complete.obs")^2
}
hist(cors,breaks=70)


# complete_results %>%
#   ggplot(aes(x=Time,y=hr)) +
#   theme_bw() +
#   geom_line(mapping=aes(y=hr_eq),color="blue") +
#   geom_point() +
#   geom_point(mapping=aes(y=hr_pred),color="red")

