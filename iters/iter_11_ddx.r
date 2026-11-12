# Mucking around with differential equation based solutions

library(dplyr)
library(splines)


make_custom_spline <- function( p1 = 0,
                                p2 = 0,
                                p3 = 0) {
  
  
  x <- seq(0,1,length.out = 100)
  y <- -5+1*x+4*x*x+-.03*x*x*x
  
  # making an 'lm' model with a spline
  sp <- lm(y~ns(x,df=2))
  
  
  # *butchering* poor spline and replacing its coefficients
  sp$coefficients[1] <- p1
  sp$coefficients[2] <- p2
  sp$coefficients[3] <- p3
  
  return(sp)
}


step_forward_model <- function( 
    v_musc       = 10, # (imaginary) volume of the muscles                    *
    v_blood      = 5,  # (imaginary) volume of the blood                      *
    v_beat       = .05,  # volume of a heart beat
    c_musc       = 0,   # conc. of nutrients in the 'fjul pool' in 'muscle'
    c_blood      = 0,   # conc. of metabolites in blood
    a_speed      = 50,   # amount of nutrients consumed per work              *
    k_heart      = 2.5,  # 'changability' of the heart rate getting tougher   *
    k_heart_slow = 1.8,    # 'changability' of the heart rate getting easier  *
    k_el         = .7,   # rate of eliminiation                               *
    hr     = 60,
    speed  = 6
 ) {
  
  v_change <- v_beat * hr
  
  c_musc <- (c_musc * v_musc +    # ennyi van benne
            c_blood * v_change + # ennyi jön be
            a_speed * speed       # ennyi keletkezik
            ) / v_musc 
  c_musc <- (c_musc * v_musc -  # ennyi van benne
               v_change * c_musc # ennyi megy kki
             ) / v_musc
  
  c_blood_old <- c_blood
  c_blood <- (c_blood * v_blood  + # ennyi van benne
              c_musc  * v_change   # ennyi jön be
              ) * ( 1 - k_el) /    # ekkora hányada eliminiálódik
              v_blood              # ekkora volumenben
             
  
  
  ch_conc <- (c_blood - c_blood_old)
  hr <- hr + ch_conc * k_heart
  # hr <- ifelse(ch_conc > 0, hr + ch_conc * k_heart, 
  #                             hr + ch_conc * k_heart_slow)
  
  
  return( list(
    c_musc = c_musc,
    c_blood  = c_blood,
    hr = hr
  ))
}

ddx_model <- function(
    v_musc       = 10, # (imaginary) volume of the muscles                    *
    v_blood      = 5,  # (imaginary) volume of the blood                      *
    v_beat       = .05,  # volume of a heart beat
    a_speed      = 50,   # amount of nutrients consumed per work              *
    k_heart      = 2.5,  # 'changability' of the heart rate getting tougher   *
    k_heart_slow = 1.8,    # 'changability' of the heart rate getting easier  *
    k_el         = .7,   # rate of eliminiation      
    speed_vec    = c(10,10,10,10),
    start_time_scaled = .5,
    Time         = c(0,1,2,0),
    k_el_spline_p2 = 0,
    k_el_spline_p3 = 0
) {
  k_el_spl <- make_custom_spline(p2 = k_el_spline_p2, p3 = k_el_spline_p3)
  out      <- rep(0,length(speed_vec))
  for (i in 1:length(speed_vec)) {
    
   if (i == 1) {
     newsession = TRUE
     session_date = start_time_scaled[1]
   } else if (start_time_scaled[i] != session_date){
     newsession = TRUE
     session_date = start_time_scaled[i]
   }
    
    
   if ( newsession == TRUE) {
     k_el_session <- min(1,
                      k_el + 
                      predict(k_el_spl, newdata = data.frame( 
                                                    x = start_time_scaled[i])))
     nxt_state <- step_forward_model(
       v_musc       = v_musc, # (imaginary) volume of the muscles                    *
       v_blood      = v_blood,  # (imaginary) volume of the blood                      *
       v_beat       = v_beat,  # volume of a heart beat
       c_musc       = 0,   # conc. of nutrients in the 'fjul pool' in 'muscle'
       c_blood      = 0,   # conc. of metabolites in blood
       a_speed      = a_speed,   # amount of nutrients consumed per work              *
       k_heart      = k_heart,  # 'changability' of the heart rate getting tougher   *
       k_heart_slow = k_heart_slow,  # 'changability' of the heart rate getting easier  *
       k_el         = k_el_session,   # rate of eliminiation   
       speed = speed_vec[i],
       hr = 100 # HARD CODED t0 HR
     )
     out[i] <- nxt_state$hr
   } else {
     nxt_state <- step_forward_model(
       v_musc       = v_musc, # (imaginary) volume of the muscles                    *
       v_blood      = v_blood,  # (imaginary) volume of the blood                      *
       v_beat       = v_beat,  # volume of a heart beat
       c_musc       = nxt_state$c_musc,   # conc. of nutrients in the 'fjul pool' in 'muscle'
       c_blood      = nxt_state$c_blood,   # conc. of metabolites in blood
       a_speed      = a_speed,   # amount of nutrients consumed per work              *
       k_heart      = k_heart,  # 'changability' of the heart rate getting tougher   *
       k_heart_slow = k_heart_slow,  # 'changability' of the heart rate getting easier  *
       k_el         = k_el_session,   # rate of eliminiation  
       speed = speed_vec[i],
       hr = nxt_state$hr
     )
     out[i] <- nxt_state$hr
   }
  
    if (out[i] > 3000 | is.na(out[i]) == TRUE) {
      out[i] <- 3000
    }
  }
  return(out)
}



df_run <- data.frame( 
            speed = sin(seq(0,10,length.out=100))* 5 + 5,
            hr = 60
          )


for (i in 1:100) {
  
  if( i == 1) {
    nxt_step_list <- step_forward_model(speed = df_run$speed[1])    
  } else {
    nxt_step_list <- step_forward_model(
      speed  = df_run$speed[i],
      c_musc = nxt_step_list$c_musc,
      c_blood  = nxt_step_list$c_blood,
      hr     = nxt_step_list$hr
    )
  }
  df_run$hr[i]  <- nxt_step_list$hr
  df_run$c_musc[i] <- nxt_step_list$c_musc
  df_run$c_blood[i]  <- nxt_step_list$c_blood
}

par( mfcol = c(2,2))
plot( df_run$speed, type = 'l')
plot( df_run$hr, type = 'l')
plot( df_run$c_musc, type = 'l')
plot( df_run$c_blood, type = 'l')
par( mfcol = c(1,1))


# ##
# load("d_as_in_data.rdata")
# load("data.rdata")
set.seed(1234567)
d_act <- data %>% #e %>% 
           mutate( start_time_scaled = as.numeric(difftime(
                                                           start_time_dat,
                                                           min(start_time_dat)
                                                      , units = "days"))  /
                     as.numeric(difftime( max(start_time_dat),
                                          min(start_time_dat)
                                     , units = "days"))
                   ) %>%
            filter(start_time_fac %in% sample(unique(start_time_fac),7)
                    ) %>% select( hr,speed,Time, start_time_fac, start_time_scaled) %>%
  filter(complete.cases(.))
d_act$hr_pred <- 0
d_act$start_time_scaled %>% hist

# for (i in 1:nrow(d_act)) {
#   
#   if( i == 1) {
#     nxt_step_list <- step_forward_model(speed = d_act$speed[1])    
#   } else {
#     nxt_step_list <- step_forward_model(
#       speed    = d_act$speed[i],
#       c_musc   = nxt_step_list$c_musc,
#       c_blood  = nxt_step_list$c_blood,
#       hr       = nxt_step_list$hr
#     )
#   }
#   d_act$hr_pred[i]       <- nxt_step_list$hr
#   d_act$c_musc[i]   <- nxt_step_list$c_musc
#   d_act$c_blood[i]  <- nxt_step_list$c_blood
# }
# 
# par( mfcol = c(2,1))
# plot( d_act$hr)
# plot(d_act$hr_pred)
# par( mfcol = c(1,1))

# library(lme4)
# # Fit the nonlinear regression model
# fit <- nlmer(hr ~ ddx_model(speed_vec = speed, 
#                           start_time_scaled = start_time_scaled,
#                           Time = Time,
#                           k_heart_slow = 1,
#                           
#                           v_musc, v_blood, 
#                           v_beat, a_speed, 
#                           k_heart,  k_el, 
#                           k_el_spline_p2,
#                           k_el_spline_p3) ~ 1|start_time_fac, 
#            data = d_act,
#            verbose = .5,
#            start = c(v_musc   = 203, 
#                         v_blood  = 0.32, 
#                         v_beat   = 0.04, 
#                         a_speed  = 25.6, 
#                         k_heart  = 1.957, 
#                         #k_heart_slow = 1.85, 
#                         k_el         = 0.976,
#                         k_el_spline_p2 = 0,
#                         k_el_spline_p3 = 0),
#            control = nlmerControl(optimizer = "bobyqa", tolPwrss = 1e-10,
#                                   optCtrl = list())
# )

# Fit the nonlinear regression model
fit <- nls(hr ~ ddx_model(speed_vec = speed, 
                          start_time_scaled = start_time_scaled,
                          Time = Time,
                          k_heart_slow = 1,
                          
                          v_musc, v_blood, 
                          v_beat, a_speed, 
                          k_heart,  k_el, 
                          k_el_spline_p2,
                          k_el_spline_p3), 
           data = d_act,
           start = list(v_musc   = 203, 
                        v_blood  = 0.32, 
                        v_beat   = 0.04, 
                        a_speed  = 25.6, 
                        k_heart  = 1.957, 
                        #k_heart_slow = 1.85, 
                        k_el         = 0.976,
                        k_el_spline_p2 = 0,
                        k_el_spline_p3 = 0),
           trace = TRUE,
           algorithm = "port",
           control = nls.control(warnOnly = TRUE,
                                 maxiter = 200,
                                 tol = 1e-03,
                                 minFactor = 1/2048),
           lower = list(v_musc   = 1, 
                        v_blood  = .02, 
                        v_beat   = 0.0001, 
                        a_speed  = 1, 
                        k_heart  = .1, 
                        #k_heart_slow = .1, 
                        k_el         = 0.1,
                        k_el_spline_p2 = -.1,
                        k_el_spline_p3 = -.1
                        ),
           upper = list(v_musc   = 500, 
                        v_blood  = 10, 
                        v_beat   = 0.5, 
                        a_speed  = 200, 
                        k_heart  = 5, 
                        #k_heart_slow = 5, 
                        k_el         = 1,
                        k_el_spline_p2 = .1,
                        k_el_spline_p3 = .1)
           )

# View the summary of the model
summary(fit)

d_act$pred <- predict(fit, newdata = d_act)

cor( d_act$hr, d_act$pred) ^2

d_act %>%
  ggplot( aes( x = Time, y = pred)) +
    theme_bw() +
    geom_point(color = "red") +
    geom_point( mapping = aes(y = hr), color = "blue") +
    geom_point( mapping = aes(y = speed * 10), color = "green") +
    facet_wrap( "start_time_fac")



