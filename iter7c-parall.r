library(ggplot2)
library(splines)
library(nlme)
library(dplyr)
library(doParallel)
library(tcltk)

#######

# Equidistant knots are preferred: https://scholarship.claremont.edu/cgi/viewcontent.cgi?article=3656&context=cmc_theses

#source(file = "preproc_v3.r")
load("data.rdata")

data_act <- data_act[ sample(1:nrow(data_act),4000),] #!!!

NEWSESSION <- TRUE # !!!!!!!
#NEWSESSION <- FALSE # !!!!!!!

win1 <- tktoplevel()
butStop <- tkbutton(win1, text = "Stop",
                    command = function() {
                      assign("stoploop", TRUE, envir=.GlobalEnv)
                      tkdestroy(win1)
                    })
tkgrid(butStop)

n.cores <- parallel::detectCores() - 2 # 12 logical cores - 2 for other stuff

#create the cluster
my.cluster <- parallel::makeCluster(
  n.cores, 
  type = "PSOCK"
)

#check cluster definition (optional)
print(my.cluster)

#register it to be used by %dopar%
doParallel::registerDoParallel(cl = my.cluster)

#check if it is registered (optional)
foreach::getDoParRegistered()

foreach::getDoParWorkers()

try(rm(out))

k_fold <- 10
stoploop <- FALSE

#(rbinom(1000, 40, .05) * runif(1000,0,2)) %>% round %>% hist(breaks=30)

while(!stoploop) {

  act <- data.frame( crossval_chunk = 1:k_fold,
                     df_speed = rbinom(1, 20, .20)  %>% rep(times=k_fold) + 1,
                     df_start = runif(1,1,90) %>% round()  %>% rep(times=k_fold),
                     df_interact = (rbinom(1, 20, .02) * runif(1,0,2)) %>% 
                                      round %>% rep(times=k_fold),
                     df_cad   = rbinom(1, 20, .22)  %>% rep(times=k_fold),
                     df_elaps = rbinom(1, 20, .22)  %>% rep(times=k_fold),
                     train_rmse = NA  %>% rep(times=k_fold),
                     test_rmse = NA  %>% rep(times=k_fold),
                     BIC       = NA  %>% rep(times=k_fold),
                     VIF_max   = NA  %>% rep(times=k_fold))
  
  
  
  data_act$set <- data_act %>% nrow() %>% sample( 1:k_fold, replace = TRUE, size = .) # works for i == 1 (!)   
  
  i <- 1 #!!
  if ( 1 ==0 ){ #act$interact[i] == "nonono") { #!!!
    corr <- corARMA(form = ~chunkno|start_time, p=2,q=2)
  } else {
    corr <- NULL
  }
    
  a <-  paste0( "hr_con_shift ~  ns( speed_con_corr, df = ", 
                act$df_speed[i],
                ") + ns( start_time_scaled, df = ", 
                act$df_start[i], 
                ")",
                "+ ns( I(start_time_scaled * speed_con_corr), df = ",
                act$df_interact[i], ")",
                collapse = "")
  
  b <- ifelse( act$df_cad[i] > 0, paste0("+ ns( cad_con, df = ",  act$df_cad[i] , ") ", collapse = ""), "")
  
  c <- ifelse( act$df_elaps[i] > 0, paste0("+ ns( time_num_con, df = ",  act$df_elaps[i] , ") ", collapse = ""), "")
  
  form <- paste0( a, b, c, collapse = "") %>% as.formula()
  
  mods <- foreach(
    i = 1:k_fold
    ,.verbose = TRUE
    #,.combine = 'rbind'
    #,.export = c("form")
    ,.errorhandling = 'remove'
    ,.inorder=FALSE
    ,.packages= c("dplyr","splines","nlme")
  ) %dopar% {
    train <- data_act %>% filter( set != act$crossval_chunk[i], actual_run == TRUE)
    test  <- data_act %>% filter( set == act$crossval_chunk[i], actual_run == TRUE)
    mod <- lme( form
                  , data = train
                  , random = ~1|start_time_fac
                  , na.action = "na.omit"
                  , correlation = corr
    )
    return( list(mod = mod,
                 test = test))
  }
  
  gooditers <- min(k_fold, length(mods))

  if (gooditers > 0) {
    act[1:gooditers,7:10] <- c( train_rmse = sapply( 1:gooditers, function(x) {residuals(mods[[x]]$mod) %>% abs() %>% mean()}), #%>% sqrt() #MAD!!
                      test_rmse = sapply(1:gooditers, function(x) {(mods[[x]]$test$hr_con_shift -
                                                                      predict(mods[[x]]$mod, newdata = mods[[x]]$test)) %>% abs() %>% mean()}), #%>% sqrt() #MAD!!
                      BIC       = sapply(1:gooditers, function(x) {BIC(mods[[x]]$mod)}),
                      VIF_max   = sapply(1:gooditers, function(x) {car::vif(mods[[x]]$mod) %>% .[,3] %>% max}))
  }
  
  if (exists("out") == FALSE) {
    out <- act
  } else {
    out <- rbind( out, act)
  }

  #stoploop <- TRUE
  
}

stopCluster(my.cluster)


out$id <- 1:nrow(out)

out <- out %>%
  group_by( df_speed,df_interact,df_start,df_cad,df_elaps) %>%
  mutate(avgtest = mean(test_rmse,na.rm=TRUE))

if (NEWSESSION == TRUE) {
  out <- out %>%
    group_by( df_speed,df_interact,df_start,df_cad,df_elaps) %>%
    mutate(run = 1)
  out_save <- out
} else {
  load(file = "iter6.rdata")
  out <- out %>%
    group_by( df_speed,df_interact,df_start,df_cad,df_elaps) %>%
    mutate(avgtest = mean(test_rmse,na.rm=TRUE),
           run = max( out_save$run) + 1)
  out_backup <- out
  out_save   <- rbind( out_save, out)
}

save(out_save, file = "iter6.rdata")

out_save_chunk <- out_save %>%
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
  #mutate(avgtest = mean(test_rmse)) %>% #View() 
  ggplot( aes(x = df_start,
              y = test_rmse,
              color = df_interact)) +
  theme_bw() +
  geom_point( alpha=.5) +
  geom_smooth(span = 1.0,se=FALSE,alpha=.4) +
  geom_point(aes( y=avgtest), color = "black", pch = 19,size=.3) +
  facet_grid(facets=c("df_speed")) #+
  #scale_y_continuous(limits=c(3,4))

