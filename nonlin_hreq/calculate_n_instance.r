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

objective <- function(x, data_all, quiet = FALSE) {
  
  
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

#####################

n.cores <- parallel::detectCores() - 2 # 12 logical cores - 2 for other stuff

#create the cluster
my.cluster <- parallel::makeCluster(
  9 # n.cores, 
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
#set.seed(2)
set.seed(3)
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

table(data_all$stf)

# load(here::here("nonlin_hreq","training history",
#                 "compiled","results.Rdata"))

load( file = here::here("nonlin_hreq",
                        "training history",
                        "compiled",
                        "best_guesses.Rdata"))

ITER_CRITICAL <- 3000

data_sessions <- data_all %>% 
  group_by(start_time_fac) %>% 
  slice(1) %>% 
  left_join(.,y=best_guesses %>% 
                  dplyr::select(start_time_fac, iters), 
            by="start_time_fac") %>%
  mutate( iters = iters + rnorm(n())) %>%
  rowwise %>%
  mutate( iters  = ifelse(is.na(iters)== TRUE,rnorm(1),iters)) %>%
  arrange(iters) %>%
  filter(iters < ITER_CRITICAL - 4) %>%
  .$start_time_fac


# Define the parameter bounds
lower_bounds <- c(0.001,0.6, 0,60,100,0)  # Lower bound for 'c'
upper_bounds <- c( 0.05,  1,10,60,300,180)    # Upper bound for 'c'

results <- foreach(
  i = 1:length(data_sessions),
  .verbose = TRUE,
  #.combine = 'rbind',
  .export = c("custom_curve","model", "run_bare_simulation",
              "return_the_predictions","objective",
              "data_all","lower_bounds","upper_bounds"),
  .errorhandling = 'pass',
  .inorder = FALSE,
  .packages = c("deSolve", "dplyr","splines","nloptr")
) %dopar% {
 data_local <- data_all %>% filter(start_time_fac == data_sessions[i])
 
 best_guess <- c(0.005,0.85,6,60,185,100)
 if( nrow(
       best_guesses[
         best_guesses$start_time_fac == as.numeric(data_sessions[i]),]) > 0) {
   best_guess <- best_guesses[best_guesses$start_time_fac == as.numeric(data_sessions[i]),
                              c(2:4,60,7:8)]
 }
 
 # Define the optimization problem & solving it
 # microbenchmark: ~21'' for 20 iterations for a chunk length of 1440
 optimization <- nloptr(
   x0 = best_guess,            # Initial guess for 'c'
   eval_f = objective,         # Objective function to minimize
   data_all = data_local,
   quiet = FALSE,
   lb = lower_bounds,          # Lower bounds for the parameters
   ub = upper_bounds,          # Upper bounds for the parameters
   opts = list(
     algorithm = "NLOPT_GN_MLSL",  # Optimization algorithm (e.g., COBYLA)
     maxeval = ITER_CRITICAL,             # Maximum number of function evaluations
     ftol_rel = 1e-3,            # Relative function tolerance for convergence
     print_level = 0,
     local_opts = list(algorithm = "NLOPT_LN_BOBYQA")
   )
 )
 
 res <- list(
   start_time_fac = data_sessions[i],
   optimization = optimization,
   training_history = training_history
 )
 
 # Save result to file
 saveRDS(res, file = 
           here::here("nonlin_hreq","training history",
           paste0("iter", i, ".rds")))
 
 return(res)
   
}


for (i in 1:length(results)) {

  if (i == 1) {
    resmat <- c(results[[i]][2]$optimization$solution,
                results[[i]][2]$optimization$objective,
                as.numeric(as.character(results[[i]][1]$start_time_fac)))

  }  else {
    resmat <- rbind(resmat,
                    c(results[[i]][2]$optimization$solution,
                      results[[i]][2]$optimization$objective,
                      as.numeric(as.character(results[[i]][1]$start_time_fac))))
  }
}
resmat <- as.data.frame(resmat)

# plot_ggpairs <-
#   resmat %>%
#   GGally::ggpairs( .,
#                    aes(color = as.factor(V8), alpha = 0.5),
#                    columns = 1:2,
#                    upper = list(continuous = GGally::wrap("cor", size = 3)),
#                    diag =  list(continuous = "blankDiag"),
#                    lower = list(continuous = GGally::wrap( "smooth",
#                                                            se = FALSE,
#                                                            method = "lm")),
#                    progress = FALSE) +
#   theme_bw()
# 
# plot_ggpairs

pb <- txtProgressBar()
for (i in 1:length(results)) {
  data_act <- data_all %>% 
    filter(start_time_fac == results[[i]][1]$start_time_fac) %>%
    mutate(Time = as.numeric(Time))
  
  restable <- return_the_predictions(
    data_all = data_act,
    x = as.numeric(as.character(resmat[i,1:(ncol(resmat)-1)]))
  )
  
  data_act <- left_join(data_act, 
                        restable %>% 
                          dplyr::select(c(Time, hr_pred)),
                        by="Time")
  
  if (i == 1) {
    data_out <- data_act
  } else {
    data_out <- bind_rows( data_out, data_act)
  }
  setTxtProgressBar(pb, i/nrow(resmat))
}
close(pb)

cor(data_out$hr,data_out$hr_pred, use = "pairwise.complete.obs")
cor(data_out$hr,data_out$hr_pred, use = "pairwise.complete.obs")^2
plot(data_out$hr,data_out$hr_pred)


data_out %>%
  ggplot(aes(x=Time,y=hr)) +
    theme_bw() +
    geom_point() +
    geom_point(mapping=aes(y=hr_pred),color = "red") +
    facet_wrap(facets="start_time_scaled",scales="free_x")


# Visualizing the iter No./error
iters <- data.frame(chunk = "",
                    iter = NA,
                    err = NA)

for (j in 1:length(results)) {
  chunk <- j
  n_iter <- length(results[[chunk]][["training_history"]][,1]) # -2 first row 3x times
  bestiter <- rep(results[[chunk]][["training_history"]][1,1], n_iter)
  for (i in 2:n_iter) {
    bestiter[i] <- min( bestiter[i-1], results[[chunk]][["training_history"]][i,1])
  }
  iters <- bind_rows( iters, data.frame(chunk = rep(results[[chunk]][["start_time_fac"]],length(bestiter)),
                                         iter = 1:length(bestiter),
                                         err = bestiter))
  
}

iters %>%
  ggplot( aes(x = (iter), y = log(err))) +
    theme_bw() +
    geom_line(mapping = aes(group = chunk, color = chunk)) +
    geom_smooth() +
    scale_x_continuous(breaks=c(100,500,1500,2000,2500,5000,8000,10000))


# Loads the saved results, updates *with new ones* and saves again
try( silent = TRUE,
  load(file = here::here("nonlin_hreq","training history","results.Rdata"))
)
results <- append(results, results2)
unique_list_items <- data.frame( item_no = 1:length(results),
                                 digests = "")
for (i in 1:nrow(unique_list_items)) {
  
  unique_list_items$digests[i] <- paste0( digest::digest(results[[i]][1],"md5"),
                                          "-",
                                          digest::digest(results[[i]][3],"md5"))
  
}
unique_list_items  <- unique_list_items %>% distinct( digests,.keep_all = TRUE)
results2 <- results[unique_list_items$item_no]


