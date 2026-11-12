# re-written the ddx solution for ODE with the help of chatGPT
# Implemented parallel computing for the individual solutions
# Planning on impementing nls()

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
  ) %do% {
    data_solve <- data_sim[data_sim$start_time_fac == 
                             data_sessions$start_time_fac[i],]

    initial_conditions <- c(hr = data_solve$hr[1])
    
    result <- run_bare_simulation(data_all = data_solve,
                                  parameters = parameters)
    
    result_bare <-
      result %>% 
       filter( Time %in% data_all$Time) %>% 
        .$hr_pred
      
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


parameters <- c(
  r = .06, 
  c = 0.9,
  list(coefs = c(115, 130, 100))
)


# Fit the nonlinear regression model
fit <- nls(hr ~ run_multiple_simulations(
  data_all = data_all,
     r = 0.05,
     c = c_investigated,
     c1 = 130,#coef_1*100,
     c2 = 100,#coef_3*100,
     c3 = 100#coef_3*100

),
data = data_all,
start =
  c(
    c_investigated = .3#,
    #c_investigated = .2,
    #coef_1 = 1.25,
    #coef_2 = 1.30,
    #coef_3 = 1.00
  ),
trace = TRUE,
algorithm = "port",
control = nls.control(warnOnly = TRUE,
                      maxiter = 200,
                      tol = 1e-05
                      ,minFactor = 1/(4096*16)
                      #,nDcentral = TRUE
),
# control = nls.lm.control(warnOnly = TRUE,
#                       maxiter = 200,
#                       tol = 1e-03
#
# ),
lower =
  c(
    c_investigated = .1#,
    #c_investigated = .1,
    #coef_1 = .30,
    #coef_2 = .30,
    #coef_3 = .30
  ),
upper =
  c(
    c_investigated = 1#,
    #c_investigated = 2.6,
    #coef_1 = 300,
    #coef_2 = 3.00,
    #coef_3 = 3.00
  ),
)

#View the summary of the model
summary(fit)


parallel::stopCluster(my.cluster)


len <- 13
devs <- data.frame( r = seq(0.001,.6, length.out = len),
                    dev = rep(NA,len)
                    )
pb <- txtProgressBar()
for ( i in 1:nrow(devs)) {
  
  hrs <- run_multiple_simulations( 
    data_all = data_all,
    r = 0.05, 
    c = devs$r[i],
    c1 = 130,#coef_1*100, 
    c2 = 100,#coef_3*100, 
    c3 = 100#coef_3*100
  )
  
  plot(data_all$Time,data_all$hr)
  points(data_all$Time,hrs,col="red")
    
  devs$dev[i] <- 
    sum((hrs - data_all$hr)^2)
  setTxtProgressBar(pb, i/len)

}
close(pb)

plot( devs$r, devs$dev)

besthr <- 
run_multiple_simulations( 
  data_all = data_all,
  r = 0.01/10, 
  c = 0.01,
  c1 = 100,#coef_1*100, 
  c2 = 100,#coef_3*100, 
  c3 = 100#coef_3*100
)

plot(data_all$Time,data_all$hr)
points(data_all$Time,besthr,col="red")

# results <- results %>% mutate(resid = hr - hr_pred)
# 
# 
# cor( results$hr, results$hr_pred, use = "pairwise.complete.obs")
# mean(results$resid,breaks = 50,na.rm=TRUE)
# hist(results$resid,breaks = 50)
# plot( results$hr, results$hr_pred, type = 'l')
# 
# # Plot the results (example)
# ggplot(results, aes(x = Time)) +
#   #geom_line(aes(y = a_pred, color = "Fatigue")) +
#   geom_line(aes(y = hr_pred, color = "Heart Rate")) +
#   geom_point(aes(y = speed, color = "Speed", alpha = .5)) +
#   geom_line(aes(y = hr, color = "Orig_hr")) +
#   scale_y_continuous(limits = c(0,220)) +
#   labs(title = "Metabolite Compartment Model",
#        x = "Time",
#        y = "Concentration/Heart Rate",
#        color = "Variable") +
#   theme_minimal() +
#   facet_wrap( facets="start_time_fac", scale = "free_x")
# 
# 
