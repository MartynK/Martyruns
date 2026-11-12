library(ggplot2)
library(splines)
library(nlme)
library(dplyr)

#######

# Equidistant knots are preferred: https://scholarship.claremont.edu/cgi/viewcontent.cgi?article=3656&context=cmc_theses

#source(file = "preproc_v3.r")
load("data.rdata")

#data_act <- data_act[ 1:2000,]


out <- expand.grid( crossval_chunk = 1:5, # has to be first!
                    df_speed = 1:2,
                    interact = c(TRUE),
                    df_start = c(2,10,20,30),
                    df_cad   = 2,
                    df_elaps = 3,
                    train_rmse = NA,
                    test_rmse = NA,
                    BIC       = NA,
                    VIF_max   = NA)

pb <- txtProgressBar()

for (i in 1:nrow(out)) {
  
  if ( out$interact[i] == TRUE) { 
    corr <- corARMA(form = ~chunkno|start_time, p=2,q=2)
  } else {
    corr <- NULL  
  }
  
  form <-  paste0( "hr.chunk ~ 
                      ns( speed.chunk, df = ", out$df_speed[i] ,"2) ", ifelse( out$interact[i] == FALSE, "+","*"),
                      "ns( start_time_scaled, df = ", out$df_start[i], ")", 
                      ifelse( out$df_cad[i] > 0, c("+ ns( cad.chunk, df = ",  out$df_cad[i] , ") "), ""),
                      "+ ns( time_num, df = ",  out$df_elaps[i] , ")",
                    collapse = "") %>% as.formula()
  
  if ( out$crossval_chunk[i] == 1 )  {
    data_act$set <- data_act %>% nrow() %>% sample( 1:5, replace = TRUE, size = .) # works for i == 1 (!)   
  }

  
  train <- data_act %>% filter( set != out$crossval_chunk[i], actual_run == TRUE)
  test  <- data_act %>% filter( set == out$crossval_chunk[i], actual_run == TRUE)
  
  succ <- FALSE
  
  tryCatch({
    
    mod <- lme( form
                 , data = train
                 , random = ~1|start_time
                 , na.action = "na.omit"
                 , correlation = corr
    )
    succ <- TRUE
    tr <- residuals(mod)^2 %>% mean() %>% sqrt()
    ts <- (  test$ hr.chunk -
             predict(mod, newdata = test))^2 %>%
           mean() %>% sqrt()
    if ( succ == TRUE) {
    out[i,7:10] <- c( train_rmse = tr,
                   test_rmse = ts,
                   BIC       = BIC(mod),
                   VIF_max   = car::vif(mod) %>% .[,3] %>% max)
    
    }
    setTxtProgressBar(pb, i/nrow(out))
  },
  finally = next)
  
  
}
close(pb)


load(file = "iter5out.rdata")
out_backup <- out
out        <- out %>% mutate( run = max( out_save$run) + 1)
out_save   <- rbind( out_save, out)

save(out_save, file = "iter5out.rdata")

oouts <- out_save %>%
  #filter( interact == FALSE) %>%
  group_by( df_speed,interact,df_start,df_cad,df_elaps) %>%
  mutate(avgtest = mean(test_rmse,na.rm=TRUE))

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






