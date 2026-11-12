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

# Define the tricube weighting function
tricube_mod <- function(x) {
  weight <- (1 - abs(x)^3)^3
  ifelse(weight < 0.1, 0.1, weight)
}
Tricube_mod <- Vectorize(tricube_mod)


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

load(here::here("nonlin_hreq","training history", "compiled","results.Rdata"))

load(here::here("nonlin_hreq","training history", "compiled","best_guesses.Rdata"))

for (i in 1:nrow(best_guesses)) {
  #i <- 41
  res_coefs <- as.numeric(as.character(c(60,best_guesses[i,7:8])))
  
  guessed_curve <- data.frame( y =
                                 custom_curve(x_in = seq(0,1, length.out = 1000),
                                              df = 2,
                                              custom_coefs = res_coefs))
  
  guessed_curve$x <- seq(0,12,length.out = nrow(guessed_curve))
  guessed_curve$start_time_fac <- best_guesses$start_time_fac[i]
  
  limits <- 
    data_all %>% 
    filter( start_time_fac == best_guesses$start_time_fac[i]) %>% 
    .$speed %>%
    quantile(probs=c(0.05,0.95))
  
  guessed_curve <- guessed_curve %>% filter( x <= limits[2],
                                             x >= limits[1])
  
  if (i == 1) {
    all_guessed_curves <- guessed_curve
  } else {
    all_guessed_curves <- bind_rows( all_guessed_curves, guessed_curve)
  }
}

all_guessed_curves <- all_guessed_curves %>%
  dplyr::rename("hr_eq" = y,
                "speed" = x) %>%
  left_join(., y = data_all %>% 
                    dplyr::select(start_time_fac,start_time_scaled) %>%
                    group_by( start_time_fac) %>%
                    slice(1),
               by = "start_time_fac")


all_guessed_curves %>%
  ggplot(aes(x = speed, y = hr_eq, 
             color = start_time_scaled, group = start_time_fac)) +
   theme_bw() +
   geom_line()


TIME_OF_INTEREST <- 0.98
SCALE_WINDOW     <- 0.1 # this period is treated as a 'distance' of 1, weight decays to 10%

times_of_interest <- seq(0,1,length.out = 21)

for (i in 1:length(times_of_interest)) {

  all_guessed_curves <- all_guessed_curves %>%
    mutate( weight = Tricube_mod(abs(times_of_interest[i] - start_time_scaled)/SCALE_WINDOW))
  
  mod <- lm( hr_eq ~ ns(speed,df=3), 
             data = all_guessed_curves, 
             weights = all_guessed_curves$weight)
  
  pr <- expand.grid( speed = seq(0,12,length.out = 1000),
                     start_time_scaled = times_of_interest[i])
  pr$pr <- predict(mod, newdata = pr)
  
  evaled_speeds <- all_guessed_curves %>% 
     filter( weight > 0.1) %>% 
     .$speed %>% summary() %>% 
     .[c(1,6)]
  if( is.na(evaled_speeds[1]) == TRUE) {
    evaled_speeds <- c(0,0)
  }
  
  pr$speed_recorded <- sapply(1:nrow(pr), function(x){
    if(pr$speed[x] >= evaled_speeds[1] &  pr$speed[x] <= evaled_speeds[2]){
      TRUE
    } else {
      FALSE
    }
  })
  
  if ( i == 1) {
    pr_out <- pr
  } else {
    pr_out <- bind_rows( pr_out, pr)
  }

}

pr_out %>%
  filter(speed_recorded == TRUE) %>%
  ggplot( aes( x = speed, y = pr, color = start_time_scaled,
               group = start_time_scaled)) +
    theme_bw() +
    geom_line(alpha = 1,linewidth = .75)


  