library(ggplot2)
library(splines)
library(nlme)
library(dplyr)
library(doParallel)
library(tcltk)
library(GGally)

#######

# Equidistant knots are preferred: https://scholarship.claremont.edu/cgi/viewcontent.cgi?article=3656&context=cmc_theses

#source(file = "preproc_v3.r")
load("d_as_in_data.rdata")

#set.seed(12345)
e <- e[ sample(1:nrow(e),5000),] #!!!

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
g <- e # sorry...

#(rbinom(1000, 40, .05) * runif(1000,0,2)) %>% round %>% hist(breaks=30)

while(!stoploop) {

  act <- data.frame( crossval_chunk = 1:k_fold,
                     df_speed = rbinom(1, 1, .0)  %>% rep(times=k_fold) + 1,
                     df_start = runif(1,1,140) %>% round()  %>% rep(times=k_fold),
                     df_interact = rbinom(1, 1, .5) %>% rep(times=k_fold),
                     df_tim   = runif(1, 0, 6)  %>% floor %>% rep(times=k_fold),
                     df_temp  = #runif(1, 0, 2) %>% floor() 
                        0 %>%  
                        rep(times=k_fold),
                     df_90sec = #rbinom(1, 4, .4)  
                        1 %>% 
                          rep(times=k_fold),
                     train_rmse = NA  %>% rep(times=k_fold),
                     test_rmse = NA  %>% rep(times=k_fold),
                     train_cor = NA  %>% rep(times=k_fold),
                     test_cor = NA  %>% rep(times=k_fold),
                     BIC       = NA  %>% rep(times=k_fold),
                     VIF_max   = NA  %>% rep(times=k_fold))
  
  chunks <- data.frame( start_time_fac = e$start_time_fac %>% unique)
  chunks$set <- sample( 1:k_fold, replace = TRUE, size = nrow(chunks))
  
  e <- g %>% 
    left_join( ., y = chunks, by = "start_time_fac", duffix = c("",""))
  
  i <- 1 #!!

  a <-  paste0( "hr_lead_18 ~  ns( speed, df = ", 
                act$df_speed[i],", Boundary.knots=c(4,11)",
                ifelse( act$df_interact[i] > 0, ") + ", ") * "),
                "ns( start_time_scaled, df = ", 
                act$df_start[i], ")",
                collapse = "")
  
  b <- ifelse( act$df_tim[i] > 0, paste0("+ ns( time_rank, df = ",  act$df_tim[i] , ",Boundary.knots=c(2,115)) ", collapse = ""), "")
  
  c <- ifelse( act$df_temp[i] > 0, paste0("+ ns( temp, df = ",  act$df_temp[i] , ") ", collapse = ""), "")
  d <- ifelse( act$df_90sec[i] > 0, paste0("+ ns( dist.90, df = ",  act$df_90sec[i] , ",Boundary.knots=c(125,240)) ", collapse = ""), "")
  
  form <- paste0( a, b, 
                  c, d,
                  collapse = "") %>% as.formula()
  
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
                  , random = ~ 1 + speed | start_time_fac
                  , na.action = "na.omit"
                  #, correlation = corr
    )
    return( list(mod = mod,
                 test = test))
  }
  
  gooditers <- min(k_fold, length(mods))

  get_test_residuals <- function( x = 1,  mods. = mods, data = test) {
    # helper function to dredge out residuals given the missing data
    # Placed here for continuity
    
    test_nomissing <- data %>%
                         select( hr_lead_18, speed, start_time_scaled,
                                 dist.90, time_rank, temp) %>%
                         na.omit
    
    
    
    
    res_test <- list( "hr" = test_nomissing$hr_lead_18,
                      "pred" = 
                                predict(mods.[[x]]$mod, 
                                      newdata = test_nomissing, 
                                      level = 0, # population means for lme
                                      )
    )
    
    res_test[["residual"]] <- res_test[["hr"]] - res_test[["pred"]]
                              
    return( res_test)
  }
  
  
  if (gooditers > 0) {
    act[1:gooditers,8:13] <- c( 
                      train_rmse = sapply( 1:gooditers, 
                                             function(x) {
                                               residuals(mods[[x]]$mod) %>% 
                                                           abs() %>% 
                                                           mean()
                                               }), #%>% sqrt() #MAD!!
                      test_rmse  = sapply(1:gooditers, 
                                             function(x) { 
                                               get_test_residuals(x, 
                                                  data = mods[[x]]$test)[["residual"]] %>% 
                                               abs() %>% mean(na.rm=TRUE)}), #%>% sqrt() #MAD!!
                      train_corr = sapply( 1:gooditers, 
                                             function(x) {
                                               cor( predict(mods[[x]]$mod), 
                                                    predict(mods[[x]]$mod) + 
                                                      residuals(mods[[x]]$mod))
                                               }),
                      test_corr = sapply(1:gooditers, 
                                             function(x) { 
                                               cor( get_test_residuals(x, data = mods[[x]]$test)[["hr"]], 
                                                    get_test_residuals(x, data = mods[[x]]$test)[["pred"]], 
                                                      use = "pairwise") 
                                               }),
                      BIC       = sapply(1:gooditers, 
                                         function(x) {
                                           BIC(mods[[x]]$mod)
                                           }),
                      VIF_max   = sapply(1:gooditers, 
                                         function(x) {
                                           car::vif(mods[[x]]$mod) %>% 
                                             .[,3] %>% 
                                             max
                                           })
                      )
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
  mutate( iter = ceiling( id / 10)) %>%
  group_by( iter) %>%
  mutate(avgtest = mean(test_rmse,na.rm=TRUE))

if (NEWSESSION == TRUE) {
  out <- out %>%
    mutate(run = 1)
  out_save <- out
} else {
  load(file = "iter8c2.rdata")
  out <- out %>%
    mutate(avgtest = mean(test_rmse,na.rm=TRUE),
           run = max( out_save$run) + 1)
  out_backup <- out
  out_save   <- rbind( out_save, out)
}

save(out_save, file = "iter8c2.rdata")

out_save <- out_save %>%
  ungroup() %>%
  mutate( iter_total = paste0( run, "-", iter)) %>%
  group_by( iter_total) %>%
    mutate(
    avgtest = mean(test_rmse,na.rm=TRUE),
    avgtrain = mean(train_rmse,na.rm=TRUE),
    avgtest_cor = mean(test_cor,na.rm=TRUE),
    avgtrain_cor = mean(train_cor,na.rm=TRUE),
    avgbic = mean(BIC,na.rm=TRUE)
  )

out_save_chunk <- out_save %>%
  group_by( iter_total) %>%
  #per group!
  slice(1)

out_save_chunk %>%
  .$avgtest %>%
  hist(breaks = 40)

plot(out_save$train_rmse,out_save$test_rmse)
abline(0,1)

out_save %>%
  filter( df_start < 57,
          df_start > 37) %>%
  group_by( df_interact) %>%
  #mutate(avgtest = mean(test_rmse)) %>% #View()
  ggplot( aes(x = df_start,
              y = test_rmse,
              group = df_interact,
              color = test_cor)) +
  theme_bw() +
  geom_point( alpha=.5) +
  geom_smooth(span = .51,se=FALSE,alpha=.4, method = "loess", color = "salmon4") +
  geom_point(aes( y=avgtest_cor), color = "red", pch = 19,size=1.3) +
  facet_grid(facets=c("df_speed","df_interact")) +
  scale_x_continuous(breaks= c(0,20,40,60,70,80,100,120,140,150))



out_save %>%
  ungroup %>%
  select( df_speed, df_start, df_interact, 
          df_tim, df_temp,df_90sec,
          train_cor,test_cor, run,
          BIC) %>%
  # GGally::
  ggpairs( aes(alpha = .075, color = as.factor(df_interact)) 
           , upper = list( continous = wrap( "cor",size = 2))
           , lower = list(continuous = wrap( "smooth", se = FALSE, 
                                             method = "loess", 
                                             color = "salmon4"))
  ) +
  theme_bw()
  
 
pic2 <- out_save %>%
  filter( df_temp == 0) %>%
  filter( df_start < 57,
          df_start > 37) %>%
  ungroup %>%
  select( df_interact, 
          df_tim, df_90sec,
          train_cor,test_cor, run,
          BIC) %>%
  # GGally::
  ggpairs( aes(alpha = .075, color = as.factor(df_interact)) 
           , upper = list( continous = wrap( "cor",size = 2))
           , lower = list(continuous = wrap( "smooth", se = FALSE, 
                                             method = "loess", 
                                             color = "salmon4"))
  ) +
  theme_bw()
pic2$plots       <- pic2$plots[41:48]
pic2$yAxisLabels <- rep( pic2$yAxisLabels[6],8)
pic2

# df_start := 47 ( 3 month mesocycles)
# df_tim := 4 (marginally better for both interact and no interact)
# df_90sec := 1 for clarity

 