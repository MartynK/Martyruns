library(ggplot2)
library(splines)
library(nlme)
library(dplyr)
library(doParallel)
library(tcltk)

#######

# Equidistant knots are preferred: https://scholarship.claremont.edu/cgi/viewcontent.cgi?article=3656&context=cmc_theses

#source(file = "preproc_v3.r")
load("iter8.rdata")

e <- e %>%
  mutate(temp = ifelse( is.na(temp) == TRUE, mean(temp,na.rm=TRUE),temp))

#e <- e[ sample(1:nrow(e),1500),] #!!!

#NEWSESSION <- TRUE # !!!!!!!
NEWSESSION <- FALSE # !!!!!!!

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
                     df_speed = rbinom(1, 13, .35)  %>% rep(times=k_fold) + 1,
                     df_start = runif(1,1,20) %>% round()  %>% rep(times=k_fold),
                     df_interact = rbinom(1, 1, .5) %>% rep(times=k_fold),
                     df_tim   = rbinom(1, 25, .2)  %>% rep(times=k_fold),
                     df_temp  = rbinom(1, 4, .15)  %>% rep(times=k_fold),
                     train_rmse = NA  %>% rep(times=k_fold),
                     test_rmse = NA  %>% rep(times=k_fold),
                     BIC       = NA  %>% rep(times=k_fold),
                     VIF_max   = NA  %>% rep(times=k_fold))
  
  
  
  e$set <- e %>% nrow() %>% sample( 1:k_fold, replace = TRUE, size = .) # works for i == 1 (!)   
  
  i <- 1 #!!
  if ( 1 ==1 ){ #act$interact[i] == "nonono") { #!!!
    corr <- corARMA(p=1,q=2,
                    form = ~ time_rank|start_time_fac
                    , value = c(.89,-.14,-.19))
  } else {
    corr <- NULL
  }
    
  a <-  paste0( "hr_lead_18 ~  ns( speed, df = ", 
                act$df_speed[i],", Boundary.knots=c(4,9.5)",
                ifelse( act$df_interact[i] > 0, ") + ", ") * "),
                "ns( start_time_scaled, df = ", 
                act$df_start[i], ")",
                collapse = "")
  
  b <- ifelse( act$df_tim[i] > 0, paste0("+ ns( time_rank, df = ",  act$df_tim[i] , ") ", collapse = ""), "")
  
  c <- ifelse( act$df_temp[i] > 0, paste0("+ ns( temp, df = ",  act$df_temp[i] , ") ", collapse = ""), "")
  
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
    train <- e %>% filter( set != act$crossval_chunk[i], actual_run == TRUE)
    test  <- e %>% filter( set == act$crossval_chunk[i], actual_run == TRUE)
    mod <- lme( form
                  , data = train
                  , random = ~1|start_time_fac
                  , na.action = "na.omit"
                  #, correlation = corr
    )
    return( list(mod = mod,
                 test = test))
  }
  
  gooditers <- min(k_fold, length(mods))

  if (gooditers > 0) {
    act[1:gooditers,7:10] <- c( train_rmse = sapply( 1:gooditers, function(x) {residuals(mods[[x]]$mod) %>% abs() %>% mean()}), #%>% sqrt() #MAD!!
                      test_rmse = sapply(1:gooditers, function(x) {(mods[[x]]$test$hr_lead_18 -
                                                                      predict(mods[[x]]$mod, newdata = mods[[x]]$test)) %>% abs() %>% mean(na.rm=TRUE)}), #%>% sqrt() #MAD!!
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
  group_by( df_speed,df_interact,df_start,df_tim,df_temp) %>%
  mutate(avgtest = mean(test_rmse,na.rm=TRUE))

if (NEWSESSION == TRUE) {
  out <- out %>%
    mutate(run = 1)
  out_save <- out
} else {
  load(file = "iter6.rdata")
  out <- out %>%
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

plot(out_save$train_rmse,out_save$test_rmse)
abline(0,1)

out_save %>%
  #filter( interact == FALSE) %>%
  group_by( df_speed) %>%
  #mutate(avgtest = mean(test_rmse)) %>% #View() 
  ggplot( aes(x = df_start,
              y = test_rmse,
              group = df_interact,
              color = df_temp)) +
  theme_bw() +
  geom_point( alpha=.5) +
  geom_smooth(span = 1.0,se=FALSE,alpha=.4) +
  geom_point(aes( y=avgtest), color = "red", pch = 19,size=1.3) +
  facet_grid(facets=c("df_speed","df_interact")) #+
  #scale_y_continuous(limits=c(3,4))

