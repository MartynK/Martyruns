library(dplyr)
library(splines)
library(lubridate)
library(readr)

preproc_file <- function(fname) {
  require(lubridate)  
  
  data_pr <- read_csv(fname, skip = 2)
  
  session_time <- read_csv(fname, skip = 0, n_max = 1)[1,3:4] 
  
  session_time <-  dmy(session_time[[1]]) %>% 
                         as_datetime() + session_time[[2]]
  
  data_pr <- data_pr %>%
    select( -`Sample rate`,
            -`Power (W)`,
            -`Temperatures (C)`,
            -`X12`,
            -`Pace (min/km)`) %>%
    rename( "hr" = `HR (bpm)`,
            "speed" = `Speed (km/h)`,
            "stride" = `Stride length (m)`,
            "dist" = `Distances (m)`,
            "cad" = `Cadence`,
            "alt" = `Altitude (m)`) %>%
    mutate( time_num = Time %>% as.numeric(),
            stride = speed / cad,
            hr.lead.17 = lead(hr,17),
            cad.lead.10 = lead(cad,10),
            start_time = session_time)
  
  
  lag_cor <- function(x, variab = "hr", variab_a = "speed", dir = lead) {
    data_pr %>%
      select( variab_a, variab) %>%
      mutate( y = dir(data_pr %>% select(all_of(variab)) , x)) %>%
      cor(., use = "complete.obs") %>%
      .[1,3]
  }
  
  #sapply( 0:30, "lag_cor") %>% plot(.,type = 'l')
  #sapply( 0:30, FUN = function(x) {lag_cor(x,"cad","hr.lead.17",lag)}) %>% plot(.,type = 'l') 
  # #cadence: lag of 7 compared to HR.lead, which is lagged 17, so.... 10
  
  
  data_pr$dist.90 <- sapply( 1:nrow(data_pr), function(x){
    if (x <= 90) {
      return(0)
    } else {
      return(data_pr$dist[x] - data_pr$dist[x-90])
    }
  })
  data_pr$speed.90 <- data_pr$dist.90 / 90 * 3.6
  
  #hist(data_pr$speed.90,breaks =300)
  
  data_pr$actual_run <- TRUE
  data_pr$actual_run[1:90] <- FALSE
  #data_pr$actual_run[dat_pr$speed.90<3] <- FALSE
  
  data_pr$actual_run <- sapply(1:nrow(data_pr), function(x){
    if ( data_pr$actual_run[x] == FALSE) {
      return(FALSE)
    } else {
      if ( min(data_pr$speed.90[x:min((x+90),nrow(data_pr))]) < 3.5) {
        return( FALSE)
      } else {
        return(TRUE)
      }
    }
  })
  
  # par(mfcol=c(3,1))
  # plot(data_pr$speed)
  # plot(data_pr$speed.90)
  # plot(data_pr$actual_run, type = 'l')
  # par(mfcol=c(1,1))
  
  return(data_pr)
}

filez <- list.files("~/Onedrive/-/Dinamikus Kiválóság Menedzsment - General/Stats, R/R/Martyruns/data")


for (i in 1:length(filez)) {
  if (i == 1){
    data <- paste0("data/",filez[i]) %>% 
              preproc_file() 
  } else {
    data <- paste0("data/",filez[i]) %>% 
      preproc_file() %>%
          rbind(data, .)
  }
}

data <- data %>%
           mutate( start_time = start_time %>% as.numeric(),
                   start_time_fac = start_time %>% as.factor()) %>%
           filter( actual_run == TRUE)

lag_cor <- function(x, variab = "hr", variab_a = "speed", dir = lead) {
  data %>%
    select( variab_a, variab) %>%
    mutate( y = dir(data %>% select(all_of(variab)) , x)) %>%
    cor(., use = "complete.obs") %>%
    .[1,3]
}

#sapply( 0:30, "lag_cor") %>% plot(.,type = 'l')
sapply( 0:5, FUN = function(x) {lag_cor(x,"hr","speed.90",lag)}) %>% plot(.,type = 'l') 
# #cadence: lag of 7 compared to HR.lead, which is lagged 17, so.... 10

#set.seed(1234)
#data <- data[ sample(1:nrow(data))[1:7000] %>% sort() ,]

library(microbenchmark)

microbenchmark({
  mod1 <- gls( hr.chunk ~ 
                (ns( speed.chunk, df = 2) *
                 #start_time_fac) +
                ns( start_time, df = 4))
                #+ ns( cad.lead.10, df = 2)
                + ns( time_num, df = 3)
                #+ ns( speed, df = 2) 
              , data = data[data$actual_run==TRUE,]
              , na.action = "na.omit"
              , weights = varPower( fixed = TRUE)
              # , correlation = corGaus(.9,
              #                        form = ~time_num|start_time,
              #                        fixed = TRUE,
              #                        nugget = FALSE,
              #                        #metric = "manhattan"
              #                        )
              , correlation = corSpher(#.9,
                                      form = ~time_num|start_time,
                                      fixed = TRUE
              )
)}, times = 1)

#Variogram(mod1) %>% plot()

BIC(mod1)
plot(mod1)

summary(mod1)
acf(residuals(mod1),lag.max = 100)

mod1 %>% 
  effects::predictorEffects(., 
                            #partial.residuals = TRUE
  ) %>% 
  plot()
  
  mod1 %>% 
    effects::predictorEffect("speed.chunk", ., 
                             focal.levels = 30,
                             xlevels = list(start_time = c( min(data$start_time),
                                                            median(data$start_time),
                                                            max(data$start_time)))) %>% 
    plot( lines=list(multiline=TRUE))
  
  
  car::vif(mod1)
  anova(mod1)
