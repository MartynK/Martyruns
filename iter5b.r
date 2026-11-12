library(ggplot2)
library(splines)
library(nlme)
library(dplyr)

#######

# Equidistant knots are preferred: https://scholarship.claremont.edu/cgi/viewcontent.cgi?article=3656&context=cmc_theses

#source(file = "preproc_v3.r")
load("data.rdata")

#data_act <- data_act[ 1:2000,]

library(tcltk)
win1 <- tktoplevel()
butStop <- tkbutton(win1, text = "Stop",
                    command = function() {
                      assign("stoploop", TRUE, envir=.GlobalEnv)
                      tkdestroy(win1)
                    })
tkgrid(butStop)






stoploop <- FALSE
first_line <- TRUE
crossval_val <- 0
pb <- txtProgressBar()

while(!stoploop) {

  crossval_val <- crossval_val + 1
  
  if ( crossval_val == 1) {
    act <- data.frame( crossval_chunk = crossval_val,
                        df_speed = rbinom(1, 20, .12) + 1,
                        interact = ifelse( runif(1,0,1) > .1, TRUE, FALSE), #!
                        df_start = runif(1,1,70) %>% round(),
                        df_cad   = rbinom(1, 20, .12),
                        df_elaps = rbinom(1, 20, .12),
                        train_rmse = NA,
                        test_rmse = NA,
                        BIC       = NA,
                        VIF_max   = NA)
  } else {
    act$crossval_chunk <- crossval_val
  }
  
  if ( act$interact == "nonono") { #!!!
    corr <- corARMA(form = ~chunkno|start_time, p=2,q=2)
  } else {
    corr <- NULL
  }
  
  a <-  paste0( "hr.chunk ~  ns( speed.chunk, df = ", 
                act$df_speed,
                ") ", 
                ifelse( act$interact == FALSE, "+","*"),
                "ns( start_time_scaled, df = ", 
                act$df_start, ")")
  
  b <- ifelse( act$df_cad > 0, paste0("+ ns( cad.chunk, df = ",  act$df_cad , ") ", collapse = ""), "")
  
  c <- ifelse( act$df_elaps > 0, paste0("+ ns( time_num, df = ",  act$df_elaps , ") ", collapse = ""), "")
  
  form <- paste0( a, b, c, collapse = "") %>% as.formula()
  
  if ( crossval_val == 1 )  {
    data_act$set <- data_act %>% nrow() %>% sample( 1:5, replace = TRUE, size = .) # works for i == 1 (!)   
  } else if ( crossval_val == 5) {
    crossval_val <- 0
  }

  
  train <- data_act %>% filter( set != act$crossval_chunk, actual_run == TRUE)
  test  <- data_act %>% filter( set == act$crossval_chunk, actual_run == TRUE)
  
  succ <- FALSE
  
  if ( first_line == TRUE) {
    out <- act[0,]
    first_line <- FALSE
  }
  
  tryCatch({
    
    mod <- lme( form
                 , data = train
                 , random = ~1|start_time
                 , na.action = "na.omit"
                 , correlation = corr
    )
    succ <- TRUE
    tr <- residuals(mod) %>% abs() %>% mean() #%>% sqrt() #MAD!!
    ts <- (  test$ hr.chunk -
             predict(mod, newdata = test)) %>% abs() %>% mean() #%>% sqrt() #MAD!!
    
    if ( succ == TRUE) {
    act[1,7:10] <- c( train_rmse = tr,
                   test_rmse = ts,
                   BIC       = BIC(mod),
                   VIF_max   = car::vif(mod) %>% .[,3] %>% max)
    out <- rbind( out, act)
    
    }
  },
  finally = next)
  
}

out$id <- 1:nrow(out)



load(file = "iter5bout.rdata")

out <- out %>%
  group_by( df_speed,interact,df_start,df_cad,df_elaps) %>%
  mutate(avgtest = mean(test_rmse,na.rm=TRUE),
         run = max( out_save$run) + 1)

out_backup <- out
out_save   <- rbind( out_save, out)

save(out_save, file = "iter5bout.rdata")

out_save_chunk <- out_save %>%
  group_by( df_speed,interact,df_start,df_cad,df_elaps) %>%
  mutate(avgtest = mean(test_rmse,na.rm=TRUE),
         avgtrain = mean(train_rmse,na.rm=TRUE),
         avgbic = mean(BIC,na.rm=TRUE)
  ) %>%
  slice(1)

out_save_chunk %>%
  .$avgtest %>%
  hist(breaks = 40)


out_save %>%
  #filter( interact == FALSE) %>%
  group_by( df_speed) %>%
  mutate(avgtest = mean(test_rmse)) %>% #View()
  ggplot( aes(x = df_speed,
              y = test_rmse,
              color = interact)) +
  theme_bw() +
  geom_point( ) +
  geom_smooth(span = 1.209) +
  geom_point(aes( y=avgtest), color = "black")

